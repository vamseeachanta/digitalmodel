"""Five hand checks of the S-lay beam model against closed forms and a published case."""

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.installation.pipelay.ils.closed_form import (
    overbend_end_curvature,
    sagbend_end_curvature,
)
from digitalmodel.installation.pipelay.ils.model import InLineStructure, SlayCase, SlayModel
from digitalmodel.installation.pipelay.ils.section import PipeSection

# Round synthetic inputs: elastic 16 in pipe, w = 900 N/m, 105 m drop, T = 600 kN.
PIPE = PipeSection(0.4064, 0.0191, 450e6, hardening_exponent=None)
ILS = InLineStructure(6.0, 60e3, PIPE.bending_stiffness_nm2 / 0.4)
CASE = SlayCase(PIPE, 900.0, 100.0, 5.0, 150.0, 600e3, ILS)


@pytest.fixture(scope="module")
def pipe_only():
    model = SlayModel(CASE)
    return model, *model.solve()


def test_1_natural_catenary(pipe_only):
    """H = T - w*h = 600 - 0.9*105 = 505.5 kN; a = H/w = 561.7 m.

    The suspended length from lift-off is a*tan(phi); bending stiffness only
    shifts the ends by about one bending length, so the mid-span slope and
    height follow the catenary y = a*(cosh(x/a) - 1).
    """
    model, mesh, state = pipe_only
    assert state.axial[-1] == pytest.approx(505.5e3, rel=1e-3)
    a = 505.5e3 / 900.0
    free = (state.y > 15) & (state.y < 50)
    slope = np.tan(state.theta[free])
    # tan(theta) = -s/a and y = a*(sec(theta) - 1) hold at every free point, up to
    # a near-constant shift from bending stiffness; 0.05 m is 0.1 % of the height.
    height = a * (np.sqrt(1 + slope**2) - 1)
    assert np.allclose(state.y[free] - height, (state.y[free] - height).mean(), atol=0.05)
    s = mesh.s[free]
    assert np.polyfit(s, slope, 1)[0] == pytest.approx(1 / a, rel=2e-3)


def test_2_overbend_strain_on_the_stinger(pipe_only):
    """D/(2R) = 0.4064/300 = 0.1355 % where the pipe follows the arc."""
    model, mesh, state = pipe_only
    strain = -model.strains(state)
    on_arc = (mesh.s > 25) & (mesh.s < 40)
    assert strain[on_arc].mean() == pytest.approx(0.4064 / 300, rel=0.01)


def test_3_structure_resting_on_the_stinger():
    """Beam on an arc with a straight rigid body: both ends strained alike."""
    long_arc = replace(CASE, water_depth_m=300.0, tension_n=900e3)
    result = SlayModel(long_arc).position(45.0)
    expected = PIPE.outer_diameter_m / 2 * overbend_end_curvature(
        tension_n=900e3 - 900.0 * 150 * (1 - math.cos(0.3)),
        normal_weight_n_per_m=900.0 * math.cos(0.3),
        bending_stiffness_nm2=PIPE.bending_stiffness_nm2, stinger_radius_m=150.0,
        structure_length_m=6.0, end_flexibility_m=0.4)
    assert expected > 1.5 * 0.4064 / 300  # the structure nearly doubles the strain
    assert result.hog_strain == pytest.approx(expected, rel=0.03)


def test_4_heavy_structure_in_the_sagbend():
    """(W/2H + lambda*w/H)/(lambda + c) with lambda = sqrt(EI/H) = 14.1 m.

    The formula has no seabed, so the structure hangs a few metres above it.
    """
    model = SlayModel(CASE)
    lam = math.sqrt(PIPE.bending_stiffness_nm2 / 505.5e3)
    by_hand = 0.4064 / 2 * (60.0 / (2 * 505.5) + lam * 0.9 / 505.5) / (lam + 0.4)
    formula = 0.4064 / 2 * sagbend_end_curvature(
        horizontal_tension_n=505.5e3, submerged_weight_n_per_m=900.0,
        bending_stiffness_nm2=PIPE.bending_stiffness_nm2, structure_weight_n=60e3,
        end_flexibility_m=0.4)
    assert formula == pytest.approx(by_hand, rel=1e-12)
    result = model.position(model.touchdown - 80.0)
    assert 1.0 < result.centre_height_m < 6.0
    assert result.sag_strain == pytest.approx(by_hand, rel=0.03)


def test_5_published_s_lay_example():
    """Ivic, Canadija and Druzeta (2014), Engineering Review 34(3), section 5.

    16 in pipe, T = 444.8 kN, depth 91.44 m, w = 1359 N/m submerged plus
    2092.26 N/m in air. Figure 16 plots OFFPIPE and Abaqus results, read here to
    about 5 %: largest sagbend moment 250 kNm, steepest slope 35 deg, axial
    force on the seabed 300 kN, moment on the stinger 250-380 kNm.

    The firing line is taken 6 m above the sea. The text says 24.442 m, but the
    plotted profile starts at 6 m and so does the axial balance:
    (444.8 - 300 - 1.359*91.44)/(1.359 + 2.092) = 5.95 m.
    """
    pipe = PipeSection(0.4064, 0.0127, 450e6, 196.5e9, None)
    case = SlayCase(pipe, 1359.0, 91.44, 6.0, 195.072, 444.8e3,
                    weight_in_air_n_per_m=1359.0 + 2092.26, roller_spacing_m=9.144)
    _, state = SlayModel(case).solve()
    moment = np.concatenate([state.moment_start, state.moment_end[-1:]])
    assert moment.max() / 1e3 == pytest.approx(250, rel=0.05)
    assert math.degrees(state.theta.min()) == pytest.approx(-35, abs=1.0)
    assert state.axial[-1] / 1e3 == pytest.approx(300, rel=0.01)
    assert 250 < -moment.min() / 1e3 < 400
