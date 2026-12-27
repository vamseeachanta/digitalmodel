"""fowt_flexible_body mass combination and tower deflection, module report revision AA (issue 7105).

H30a combines two synthetic parts by the parallel-axis theorem: 2 kg at the
origin with a unit inertia and 6 kg at (4, 4, 0) m with none. The centre is
(3, 3, 0) m and the inertia about it is

    I = I_1 + sum m_i (|d_i|^2 E - d_i d_i^T)
      = [[25, -24, 0], [-24, 25, 0], [0, 0, 49]] kg m2.

H30b loads a synthetic uniform cantilever tower (L 100 m, EI 1.0e12 N m2,
1,000 kg/m, RNA 100 t at the tower top) with the hull pitched 30 deg. Gravity
in hull axes has the lateral part g sin 30 deg, so the tower carries the
uniform load q = 1,000 g / 2 and the tip load P = 100,000 g / 2, and the
Euler-Bernoulli cantilever (EI w'' = M(z) integrated twice with w = w' = 0
at the base) gives

    delta = q L^4 / (8 EI) + P L^3 / (3 EI) = 0.224736 m,
    theta = q L^3 / (6 EI) + P L^2 / (2 EI) = 3.268883e-3 rad.

F42: ``combine_mass_properties`` returned a NaN, infinite or negative mass and
centre without a note (a NaN, infinite, boolean or negative part mass, a part
mass sum of zero, an infinite centre) and raised ZeroDivisionError on an empty
list. F43: ``tower_top_deflection`` returned zero deflection for a negative
``steps_per_section``, raised ZeroDivisionError for zero, read ``True`` as one
step and as a 1 rad hull rotation, and returned NaN for a NaN rotation. Each is
now refused with ValueError naming the input.
"""

import copy
import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_flexible_body import (
    combine_mass_properties,
    flexible_mass_properties,
    tower_top_deflection,
)
from digitalmodel.floating_wind.iea15_orcaflex_spec import build_flexible_spec, load_sources
from digitalmodel.solvers.orcaflex.modular_generator.schema.fowt import FowtSpec

G = 9.80665
LENGTH, EI, MU, RNA_MASS = 100.0, 1.0e12, 1000.0, 1.0e5  # m, N m2, kg/m, kg (synthetic)
ZERO = np.zeros((3, 3))


@pytest.fixture(scope="module")
def spec():
    fowt = copy.deepcopy(build_flexible_spec(*load_sources())["fowt"])
    fowt["tower"]["sections"] = [{"length": LENGTH, "outer_diameter": 8.0,
                                  "mass_per_length": MU / 1000.0,
                                  "bending_stiffness": EI / 1000.0,
                                  "axial_stiffness": 1.0e8, "torsional_stiffness": 1.0e9,
                                  "poisson_ratio": 0.3}]  # synthetic, kN and te units
    fowt["rna"]["mass"] = RNA_MASS / 1000.0
    fowt["rna"]["centre_of_mass_from_tower_top"] = [0.0, 0.0, 0.0]
    return FowtSpec(**fowt)


def test_h30a_parallel_axis_combination():
    mass, centre, inertia = combine_mass_properties(
        [(2.0, (0.0, 0.0, 0.0), np.eye(3)), (6.0, (4.0, 4.0, 0.0), ZERO)])
    assert mass == 8.0
    np.testing.assert_allclose(centre, [3.0, 3.0, 0.0], rtol=0, atol=1e-12)
    np.testing.assert_allclose(inertia, [[25.0, -24.0, 0.0], [-24.0, 25.0, 0.0],
                                         [0.0, 0.0, 49.0]], rtol=0, atol=1e-12)


def test_h30b_pitched_uniform_cantilever(spec):
    q, p = MU * G * 0.5, RNA_MASS * G * 0.5
    delta = q * LENGTH ** 4 / (8 * EI) + p * LENGTH ** 3 / (3 * EI)
    theta = q * LENGTH ** 3 / (6 * EI) + p * LENGTH ** 2 / (2 * EI)
    assert delta == pytest.approx(0.224736, abs=5e-7)
    assert theta == pytest.approx(3.268883e-3, abs=5e-10)
    result = tower_top_deflection(spec, (0.0, math.radians(30.0), 0.0), steps_per_section=400)
    assert result["top_displacement_x"] == pytest.approx(delta, rel=1e-3)
    assert result["top_rotation_about_y"] == pytest.approx(theta, rel=1e-3)
    assert abs(result["top_displacement_y"]) < 1e-12
    rolled = tower_top_deflection(spec, (math.radians(30.0), 0.0, 0.0), steps_per_section=400)
    assert rolled["top_displacement_y"] == pytest.approx(-delta, rel=1e-3)
    assert rolled["top_rotation_about_x"] == pytest.approx(theta, rel=1e-3)


def test_tower_mass_is_thin_walled_tube(spec):
    """The tower part of the flexible body is m = mu L at mid-height, D^2/8 radial."""
    mass, _, _ = flexible_mass_properties(spec)
    expected = spec.hull.mass * 1000.0 + MU * LENGTH + RNA_MASS
    assert mass == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("parts", [
    [],
    [(math.nan, (0.0, 0.0, 0.0), ZERO)],
    [(math.inf, (0.0, 0.0, 0.0), ZERO)],
    [(True, (0.0, 0.0, 0.0), ZERO)],
    [(-2.0, (0.0, 0.0, 0.0), ZERO)],
    [(0.0, (0.0, 0.0, 0.0), ZERO)],
    [(2.0, (0.0, 0.0, math.inf), ZERO)],
    [(2.0, (0.0, 0.0), ZERO)],
    [(2.0, (0.0, 0.0, 0.0), np.eye(2))],
    [(2.0, (0.0, 0.0, 0.0), np.full((3, 3), math.nan))],
], ids=["empty", "nan", "inf", "bool", "negative", "zero-total", "inf-centre",
        "short-centre", "short-inertia", "nan-inertia"])
def test_f42_combine_refuses(parts):
    with pytest.raises(ValueError):
        combine_mass_properties(parts)


def test_f42_zero_mass_part_is_kept():
    mass, centre, _ = combine_mass_properties(
        [(2.0, (1.0, 0.0, 0.0), ZERO), (0.0, (9.0, 0.0, 0.0), ZERO)])
    assert mass == 2.0
    np.testing.assert_allclose(centre, [1.0, 0.0, 0.0])


@pytest.mark.parametrize("steps", [np.timedelta64(1, "ns"), np.timedelta64("NaT"),
                                   0, -3, True, np.True_, 2.5],
                         ids=["duration", "nat", "zero", "negative", "bool", "numpy-bool", "fraction"])
def test_f43_refuses_step_count(spec, steps):
    with pytest.raises(ValueError, match="steps_per_section"):
        tower_top_deflection(spec, steps_per_section=steps)


@pytest.mark.parametrize("rotation", [(math.nan, 0.0, 0.0), (0.0, math.inf, 0.0),
                                      (True, 0.0, 0.0), (0.0, 0.0)],
                         ids=["nan", "inf", "bool", "short"])
def test_f43_refuses_hull_rotation(spec, rotation):
    with pytest.raises(ValueError, match="hull_rotation"):
        tower_top_deflection(spec, rotation)


def test_f43_numpy_integer_step_count_accepted(spec):
    assert tower_top_deflection(spec, steps_per_section=np.int64(50)) == \
        tower_top_deflection(spec, steps_per_section=50)


def test_f43_boolean_rotation_message_names_booleans(spec):
    with pytest.raises(ValueError, match="not booleans"):
        tower_top_deflection(spec, (True, 0.0, 0.0))


def test_one_step_includes_distributed_load_and_tip_force(spec):
    tower = copy.deepcopy(spec)
    tower.gravity = 9.81
    tower.tower.sections[0].mass_per_length = 5
    tower.rna.mass = 500
    angle = math.radians(5)
    expected = 9.81 * math.sin(angle) * (500 * 100**3 / 3 + 5 * 100**4 / 8) / 1e9
    result = tower_top_deflection(tower, (0, angle, 0), steps_per_section=1)
    assert result["top_displacement_x"] == pytest.approx(expected, rel=1e-12)
