"""Synthetic cases for drag, limiting geometry and extreme-fibre stress."""

from unittest.mock import MagicMock

import numpy as np
import pytest
import yaml

from digitalmodel.structural.parachute import chute_assessment as chute
from digitalmodel.structural.parachute import freecad_frame_builder as cad
from digitalmodel.structural.parachute.deployment import DeploymentInputs
from digitalmodel.structural.parachute.deployment_checks import Hardware
from digitalmodel.structural.parachute.frame_geometry_3d import build_gt1r_frame_3d
from digitalmodel.structural.parachute.frame_model import build_gt1r_frame, tube_section_properties
from digitalmodel.structural.parachute.frame_solver import solve_frame
from digitalmodel.structural.parachute.member_check import (
    check_all_members, pin_shear_check, von_mises_tube,
)


def test_canopy_diameter():
    with pytest.raises(ValueError, match="single_diameter_ft"):
        DeploymentInputs(single_diameter_ft=True)


@pytest.mark.parametrize("fixed", [[], [6]])
def test_missing_restraint(fixed):
    frame = build_gt1r_frame()
    if fixed:
        frame.nodes[6] = (10, 10)
    with pytest.raises(ValueError, match="unrestrained"):
        solve_frame(frame.nodes, frame.members, fixed, {5: (0, -4000, 0)}, 29_700_000)


def test_mixed_export():
    def cases(d):
        return chute.assess_all_load_cases(3600, 12, 1.4, 1.5, .002378, dual_chute_diameter_ft=d)

    data = yaml.safe_load(chute.export_results_yaml(3600, cases(8)[:2] + cases(10)[2:]))
    assert data["governing_case_id"] == 3
    assert data["governing_force_lbs"] == 52730.7  # single force * 2 (10/12)^2
    assert [c["is_governing"] for c in data["load_cases"]] == [False, False, True]


def history(tau):
    return chute.simulate_deployment_transient(
        250, 3600, 12, 1.4, 1.5, .002378, 25, .35, 1, .1, inflation_time_constant_s=tau
    )


def test_quadratic_drag():
    # NASA Glenn drag equation, constant k = rho Cd A / 2, m dv/dt = -kv².
    result = history(0)
    assert result.total_drag_lbs[-1] == pytest.approx(10250.70, abs=.01)
    assert result.vehicle_speed_mph[-1] == pytest.approx(128.03, abs=.01)
    assert result.impulse_lbf_s == pytest.approx(
        3600 / 32.174 * (250 - result.vehicle_speed_mph[-1]) * 22 / 15
    )


@pytest.mark.parametrize("field", ["bolt_pitch_in", "bolt_row_spacing_in"])
def test_bolt_overlap(field):
    with pytest.raises(ValueError, match="bolt"):
        Hardware(**{field: .25})  # 8/25.4 > 0.25 in


@pytest.mark.parametrize("lift", [3600, 4000])
def test_liftoff(lift):
    traction = chute.calculate_tire_traction(3600, lift, 0, .8)
    assert traction.friction_capacity_lbs == 0
    assert traction.liftoff_risk


@pytest.mark.parametrize("tau", [float("nan"), -.35])
def test_inflation(tau):
    with pytest.raises(ValueError, match="inflation"):
        history(tau)


def test_bend_chord():
    with pytest.raises(ValueError, match="bend_clr"):
        build_gt1r_frame_3d(bend_clr=4)  # 2R < sqrt(66)


def test_freecad_mm(monkeypatch):
    # FreeCAD internal length unit is mm. Capture the first cylinder pair.
    class Vector(np.ndarray):
        def __new__(cls, *coords):
            return np.array(coords).view(cls)

        @property
        def Length(self):
            return np.linalg.norm(self)

    part = MagicMock()
    monkeypatch.setattr(cad, "FREECAD_AVAILABLE", True)
    monkeypatch.setattr(cad, "FreeCAD", MagicMock(Vector=Vector), raising=False)
    monkeypatch.setattr(cad, "Part", part, raising=False)
    geo = build_gt1r_frame_3d()
    geo.members = geo.members[:1]
    cad.build_freecad_model(geo)
    outer, inner = part.makeCylinder.call_args_list
    assert outer.args[:2] == pytest.approx((44.45 / 2, 82.55))
    assert outer.args[0] - inner.args[0] == pytest.approx(3.048)
    assert part.makeSphere.call_args.args[0] == pytest.approx(12.7)


def test_opposite_fibre():
    assert von_mises_tube(-20000, 20000, 0) == 40000


def test_missing_end_action():
    forces = dict(id=1, axial_i=1000, axial_j=-1000, shear_i=0, shear_j=0,
                  moment_i=0, moment_j=float("nan"))
    with pytest.raises(ValueError, match="moment_j"):
        check_all_members([forces], tube_section_properties(1.75, .12), {"fy_psi": 63000})


def test_pin_planes():
    assert pin_shear_check(9000, .5, 2, 20000)["unity"] == pytest.approx(1.14592, abs=.00001)
    with pytest.raises(ValueError, match="n_shear_planes"):
        pin_shear_check(9000, .5, 3, 20000)
