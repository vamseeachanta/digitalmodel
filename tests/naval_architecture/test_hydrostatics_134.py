"""Independent box geometry, inclining and manoeuvring regressions."""

import math
from importlib import resources

import numpy as np
import pytest
import yaml

from digitalmodel.naval_architecture import (
    inclining_experiment as inc,
    kcs_geometry as kg,
    kcs_holtrop_inputs as sections,
    loading_computer as lc,
    maneuverability as ma,
    maneuvering_envelope as me,
    maneuvering_envelope_workflow as workflow,
)
from digitalmodel.naval_architecture.compartment_flooding import box_body
from digitalmodel.naval_architecture.joining_alignment import FloatingPart
from digitalmodel.naval_architecture.mass_properties import BodyInput
from digitalmodel.naval_architecture.mesh_hydrostatics import (
    TriMesh,
    compute_hydrostatics,
)
from digitalmodel.naval_architecture.mesh_resistance import FlowConditions


def test_roundoff_is_not_a_port_shift():
    obs = [
        inc.Observation((inc.Shift(4, x),), (inc.Pendulum(5, mm / 1000),))
        for x, mm in [(0, 0), (6.3, 126), (-4.2, 42), (-2.1, 0)]
    ]
    fit = inc.fit_inclining(obs, max_heel_deg=3)
    assert fit.moments_t_m == pytest.approx([0, 25.2, 8.4, 0])
    assert not fit.passed


def reduce_test(km=5, **kwargs):
    marks = inc.DraftPair(3, 3)
    obs = [
        inc.Observation((inc.Shift(10, x),), (inc.Pendulum(5, d),))
        for x, d in [(0, 0), (1, 0.05), (-2, -0.05)]
    ]
    return inc.reduce_inclining(
        inc.DraftSurvey(50, marks, marks, 1),
        inc.TrimmedHydrostatics(1000, km, 25, 2),
        obs,
        max_heel_deg=3,
        **kwargs,
    ).lightship


def test_single_use_corrections():
    item = inc.WeightItem("ballast", 100, 1, 20, 100)
    ship = reduce_test(deduct=iter([item]))
    assert ship.displacement_t == 900
    assert ship.vcg_m == pytest.approx((3900 - 100) / 900)
    moved = reduce_test(relocate=iter([inc.Relocation(item, 3, 20)]))
    assert moved.vcg_m == pytest.approx(4.1)


@pytest.mark.parametrize("km", [1.5, 2])
def test_positive_metacentric_radius(km):
    with pytest.raises(ValueError):
        reduce_test(km)


def test_dry_join():
    with pytest.raises(ValueError):
        FloatingPart(-1, -1, 30, 30)


def pontoon(y=0):
    box = box_body((0, 10), (y - 2, y + 2), (-3, 1))
    return box.vertices[box.faces].tolist()


def test_opposite_windings():
    tris = kg.orient_consistently(pontoon() + [t[::-1] for t in pontoon(8)])
    assert kg.enclosed_volume(tris) == pytest.approx(240)
    assert sections.waterplane(tris)["area_m2"] == pytest.approx(80)


def test_no_wetted_cap():
    assert kg.wetted_surface_area(pontoon(), 1) == pytest.approx(40 + 28 * 4)


def test_forward_section():
    cut = sections.section(pontoon(), 0)
    assert cut["area_m2"] == pytest.approx(12)
    assert cut["centroid_z_m"] == pytest.approx(-1.5)


@pytest.mark.parametrize(
    "fn,args",
    [
        (kg.enclosed_volume, (math.nan,)),
        (kg.wetted_surface_area, (math.nan,)),
        (sections.section, (2, math.nan)),
        (sections.section, (math.nan,)),
        (sections.waterplane, (True,)),
    ],
)
def test_invalid_cut(fn, args):
    with pytest.raises(ValueError):
        fn(pontoon(), *args)


def test_flooding_remaining_area():
    hull = lc.BoxHull(100, 20, 4.9)
    eq = lc.solve_equilibrium(hull, [lc.WeightItem("ship", 8000, 50, 3)], 1)
    damage = lc.damage_stability(hull, eq, lc.DamageCase("mid", 20, 50, 1), 1)
    assert damage.damaged_draft_m == pytest.approx(8000 / (80 * 20))
    assert damage.screening_status == "fail"
    with pytest.raises(ValueError):
        lc.damage_stability(hull, eq, lc.DamageCase("all", 100, 50, 1), 1)


def test_between_station_blocks():
    hull = lc.BoxHull(100, 20, 8)
    items = [lc.WeightItem("ship", 4000, 50, 3, 100)]
    items += [lc.WeightItem("block", 100, x, 3, 0.4) for x in (49.25, 50.75)]
    strength = lc.longitudinal_strength(
        hull, items, lc.solve_equilibrium(hull, items, 1), allowable_bending_t_m=2000
    )
    assert strength.bending_moment_t_m[100] == pytest.approx(2 * 50**2 / 2 - 100 * 0.75)
    assert strength.max_bending_t_m == pytest.approx(49.5**2 - 100 * 0.25)
    assert strength.screening_status == "fail"


def equilibrium(x, kg_m):
    return lc.solve_equilibrium(
        lc.BoxHull(100, 10, 10), [lc.WeightItem("ship", 5000, x, kg_m, 80)], 1
    )


def test_trim_limits():
    result = lc.intact_stability(equilibrium(54, 3), 40, downflooding_angle_deg=45)
    assert result.wall_sided_limit_deg == pytest.approx(37.21, abs=0.01)
    assert result.screening_status != "pass"
    with pytest.raises(ValueError):
        lc.solve_equilibrium(
            lc.BoxHull(100, 10, 6), [lc.WeightItem("ship", 5000, 54, 3, 80)], 1
        )


def test_scribanti_integral():
    result = lc.intact_stability(equilibrium(50, 3.9), 40, 10, 45)
    off_grid = lc.intact_stability(equilibrium(50, 3.9), 40, 12, 45)
    assert off_grid.area_0_40_m_rad == pytest.approx(result.area_0_40_m_rad)
    c = math.cos(math.pi / 6)
    assert result.area_0_30_m_rad == pytest.approx(
        4 / 15 * (1 - c) + 5 / 6 * (1 / c + c - 2)
    )
    assert result.screening_status == "fail"


def test_clarke_mass_term():
    d = me.clarke_derivatives(200, 32, 10, 0.8)
    args = [d[k] for k in ("Yv", "Nr", "Nv", "Yr", "m")]
    assert ma.directional_stability_criterion(*args) == pytest.approx(
        -0.000011271, abs=1e-10
    )
    assert not ma.is_directionally_stable(*args)


def test_lateral_projection():
    args = dict(
        wind_speed_m_s=15,
        windage_area_m2=2000,
        rudder_effective_area_m2=20,
        rudder_span_m=5,
    )
    assert me.threshold_speed_for_steerage(**args) == pytest.approx(3.76713, abs=1e-5)
    with pytest.raises(ValueError):
        me.threshold_speed_for_steerage(**args, rudder_angle_deg=90)
    moment = me.engine_off_rudder_yaw_moment(
        current_speed_m_s=2,
        rudder_area_m2=20,
        rudder_span_m=5,
        rudder_angle_deg=35,
        lever_arm_m=80,
    )
    assert moment == pytest.approx(4.97206e6, abs=5)


def test_no_rudder():
    args = dict(
        ship_speed_m_s=2,
        shaft_speed_rev_s=2,
        vessel=me.VesselPropulsion(5, (0.3, -0.2), 0.2, 0.2, 0.5),
        rudder=me.RudderGeometry(0, 1.25, 80),
    )
    with pytest.raises(ValueError):
        me.rudder_angle_to_hold_heading(**args, current_yaw_moment_Nm=1e6)
    with pytest.raises(ValueError):
        me.critical_current_speed_for_heading(**args, CXYc=0.05, lbp_m=200, draft_m=10)


def test_boolean_advance():
    with pytest.raises(ValueError):
        me.imo_turning_compliance(True, 950, 200, water_depth_m=60, draft_m=10)
    with pytest.raises(ValueError):
        me.imo_turning_compliance(720, 950, 200, water_depth_m=60, draft_m=True)


@pytest.fixture
def trial():
    data = resources.files("digitalmodel.naval_architecture.data")
    config = yaml.safe_load(
        data.joinpath("maneuvering_envelope_typical_ship.yml").read_text()
    )
    payload = config["naval_arch"]["maneuvering_envelope"]
    payload["environment"]["water_depth_m"] = 60
    return payload


@pytest.mark.parametrize(
    "path,bad",
    [
        (("imo", "rudder_angle_deg"), 350),
        (("sweep", "current_speeds", "values"), "10"),
        (("imo", "advance_m"), True),
        (("loading_conditions", 1, "Cb"), 82),
    ],
)
def test_invalid_trial_input(trial, path, bad):
    target = trial
    for key in path[:-1]:
        target = target[key]
    target[path[-1]] = bad
    with pytest.raises(ValueError):
        workflow.validate_maneuvering_envelope_input(trial)


def test_ballast_first(trial):
    trial["loading_conditions"].reverse()
    trial["environment"]["water_depth_m"] = 34
    with pytest.raises(ValueError):
        workflow.run_maneuvering_envelope_sweep(
            workflow.validate_maneuvering_envelope_input(trial)
        )


def test_packaged_rows():
    config = workflow.load_packaged_maneuvering_envelope_yaml()
    assert len(workflow.run_maneuvering_envelope_sweep(config)["rows"]) == 10


def test_shared_bulkhead():
    a, b = [box_body((x, x + 10), (-3, 3), (0, 4)) for x in (-10, 0)]
    with pytest.raises(ValueError):
        mesh = TriMesh(
            np.vstack([a.vertices, b.vertices]),
            np.vstack([a.faces, b.faces + 8]),
            units="m",
            axes=("forward", "port", "up"),
        )
        compute_hydrostatics(mesh, 2)


def test_boolean_draft():
    b = box_body((0, 20), (-3, 3), (0, 4))
    mesh = TriMesh(b.vertices, b.faces, units="m", axes=("forward", "port", "up"))
    with pytest.raises(ValueError):
        compute_hydrostatics(mesh, True)


def test_boolean_density():
    with pytest.raises(ValueError):
        FlowConditions(5, True, 1e-6, 9.81, 2, 0, None, "calm", "smooth", "absent")


def test_text_centre():
    with pytest.raises(ValueError):
        BodyInput(1000, "100", 2, 2, 2)
