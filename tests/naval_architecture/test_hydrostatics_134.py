"""Independent box geometry, inclining and manoeuvring regressions."""

import math
from dataclasses import replace
from datetime import datetime, timedelta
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


@pytest.mark.parametrize("require_volume", [False, True])
def test_opposite_windings(require_volume):
    # Each pontoon is 10 x 4 x 3 m below z = 0: 120 m³ each, 240 m³ together.
    tris = kg.orient_consistently(
        pontoon() + [t[::-1] for t in pontoon(8)], require_volume=require_volume
    )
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
    # In the first block, V = 2x - 250(x - 49.05). The other peak mirrors it.
    x = 250 * 49.05 / 248
    assert strength.max_bending_t_m == pytest.approx(x**2 - 125 * (x - 49.05)**2)
    assert abs(strength.x_max_bending_m - 50) == pytest.approx(50 - x)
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


@pytest.mark.parametrize("end", [np.int32(29), 39])
def test_short_plot_keeps_fixed_angle_areas(end):
    result = lc.run_loading_computer(dict(
        hull=dict(length_m=100, beam_m=10, depth_m=10),
        weight_items=[dict(name="ship", weight_t=5000, lcg_m=50, vcg_m=3, length_m=80)],
        water_density_t_m3=1, max_heel_deg=end, heel_step_deg=np.int32(5),
        downflooding_angle_deg=np.int32(45),
    ))["intact_stability"]
    assert result["angles_deg"][-1] == end
    assert result["imo_check"]["status"] == "not_evaluated"
    # T = 5, BM = 100/60, GM = 5/2 + 5/3 - 3. Independently integrate
    # the assumed wall-sided arm by midpoint quadrature in radians.
    for angle in (30, 40):
        step = math.radians(angle) / 10000
        phi = (np.arange(10000) + 0.5) * step
        area = step * np.sum((7/6 + 5/6 * np.tan(phi)**2) * np.sin(phi))
        assert result[f"area_0_{angle}_m_rad"] == pytest.approx(area, abs=1e-9)


def test_fixed_areas_require_full_physical_interval():
    eq = equilibrium(50, 3)
    for limited in (lc.intact_stability(equilibrium(54, 3)),
                    lc.intact_stability(eq, downflooding_angle_deg=30)):
        assert limited.area_0_30_m_rad is not None
        assert limited.area_0_40_m_rad is None
    unknown = lc.intact_stability(replace(eq, beam_m=None))
    assert unknown.area_0_30_m_rad is unknown.area_0_40_m_rad is None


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


@pytest.mark.parametrize("lcg,end", [(51, "forward"), (49, "aft")])
def test_flooding_preserves_existing_trim(lcg, end):
    hull = lc.BoxHull(100, 16, 6)
    eq = lc.solve_equilibrium(hull, [lc.WeightItem("ship", 8000, lcg, 6.5, 90)], 1)
    case = lc.DamageCase("mid", 15, 50, 1)
    result = lc.damage_stability(hull, eq, case, 1)
    mean = 8000 / (85 * 16)
    trim = 100 / (2.5 + 100**2 / (12 * 5) - 6.5)
    assert result.damaged_draft_m == pytest.approx(mean)
    # Integrate z over the two buoyant ends, each 42.5 m long.
    moments = 0
    for sign in (-1, 1):
        a, b = mean + sign * trim / 2, mean + sign * trim * 7.5 / 100
        moments += 42.5 * 16 * (a * a + a * b + b * b) / 6
    # KB' keeps the intact T / 2 basis: remove the intact trim term t² / (24 T).
    basis = trim**2 / (24 * 5)
    assert result.damaged_gm_m == pytest.approx(
        moments / 8000 - basis + 16**2 / (12 * mean) - 6.5)
    assert mean < 6 < mean + trim / 2
    assert result.screening_status == "fail"
    assert any(end in note and "6.18973" in note for note in result.notes)
    assert lc.damage_stability(hull, eq, replace(case, length_m=10), 1).screening_status == "pass"


def test_block_peak_between_plot_stations():
    hull = lc.BoxHull(100, 20, 8)
    items = [lc.WeightItem("ship", 4000, 50, 3, 100), lc.WeightItem("block", 100, 50, 3, 6)]
    eq = lc.solve_equilibrium(hull, items, 1)
    for count in (np.int32(20), 21, 3):
        result = lc.longitudinal_strength(hull, items, eq, count, 1150)
        assert len(result.x_m) == count
        assert result.max_bending_t_m == pytest.approx(50**2 / 2 - 50 * 1.5)
        assert result.x_max_bending_m == pytest.approx(50)
        assert result.screening_status == "fail"
        assert abs(result.max_shear_t) == pytest.approx(47)


def test_trimmed_negative_moment_at_zero_shear():
    hull = lc.BoxHull(100, 20, 8)
    items = [lc.WeightItem("ship", 6000, 50, 4, 100), lc.WeightItem("cargo", 400, 95, 4, 10)]
    eq = lc.solve_equilibrium(hull, items, 1)
    # Net load to x=90 is -6.8 + 0.216x, so V vanishes at 6.8/0.108.
    x = 6.8 / 0.108
    result = lc.longitudinal_strength(hull, items, eq, 4, 4490)
    assert result.x_max_bending_m == pytest.approx(x)
    assert result.max_bending_t_m == pytest.approx(-3.4 * x**2 + 0.036 * x**3)
    assert result.screening_status == "fail"


def test_imo_withholds_out_of_range_criteria_only():
    eq = equilibrium(54, 3)
    result = lc.intact_stability(eq, 40, 12, 45)
    imo = result.imo_check
    assert imo["overall_pass"] is False
    assert imo["status"] == result.screening_status == "not_evaluated"
    assert "wall-sided" in imo["reason"]
    area30, area40, interval, arm, peak, gm = imo["criteria"]
    for row in (area40, interval, peak):
        assert (row["pass"], row["value"], row["status"]) == (False, None, "not_evaluated")
    assert all(row["pass"] for row in (area30, arm, gm))
    assert arm["value"] == pytest.approx(round((7 / 6 + 5 / 18) / 2, 3))
    for beam in (None, 100):
        short = lc.intact_stability(replace(eq, beam_m=beam), 40, 12, 45)
        assert all(row["value"] is None for row in short.imo_check["criteria"][:-1])
    failed = lc.intact_stability(replace(eq, gm_t_m=0.1), 40, 12, 45)
    assert failed.imo_check["status"] == failed.screening_status == "fail"
    valid = lc.intact_stability(equilibrium(50, 3), 60, 12, 45)
    assert valid.imo_check["overall_pass"] is True


def test_loadicator_measurements_refuse_invalid_scalars():
    hull = lc.BoxHull(100, 10, 10)
    item = lc.WeightItem("ship", 5000, 50, 3, 80)
    case = lc.DamageCase("mid", 10, 50, 1)
    eq = lc.solve_equilibrium(hull, [item], 1)
    invalid = (
        True, np.bool_(True), np.ma.masked, np.ma.array(4, mask=True),
        math.nan, math.inf, np.timedelta64(4, "D"), np.datetime64("2025-01-01"),
        timedelta(days=4), datetime(2025, 1, 1), 4+0j, "4", "bad",
    )
    for bad in invalid:
        for obj, fields in (
            (hull, ("length_m", "beam_m", "depth_m")),
            (item, ("weight_t", "lcg_m", "vcg_m", "length_m")),
            (case, ("length_m", "x_center_m", "permeability", "breadth_m")),
        ):
            for field in fields:
                with pytest.raises((TypeError, ValueError)):
                    replace(obj, **{field: bad})
        for field in ("max_heel_deg", "step_deg", "downflooding_angle_deg"):
            with pytest.raises((TypeError, ValueError)):
                lc.intact_stability(eq, **{field: bad})
        for field in ("n_stations", "allowable_bending_t_m"):
            with pytest.raises((TypeError, ValueError)):
                lc.longitudinal_strength(hull, [item], eq, **{field: bad})
        with pytest.raises((TypeError, ValueError)):
            lc.damage_stability(hull, eq, case, bad)
        with pytest.raises((TypeError, ValueError)):
            lc.solve_equilibrium(hull, [item], bad)
        with pytest.raises((TypeError, ValueError)):
            lc.intact_stability(replace(eq, trim_m=bad))
    with pytest.raises((TypeError, ValueError)):
        lc.longitudinal_strength(hull, [item], eq, 3.5)


def test_loadicator_settings_preserve_measurement_types():
    settings = dict(
        hull=dict(length_m=np.int32(100), beam_m=10, depth_m=10),
        weight_items=[dict(name="ship", weight_t=5000, lcg_m=50, vcg_m=3)],
    )
    with pytest.raises((TypeError, ValueError)):
        lc.run_loading_computer(dict(settings, heel_step_deg=True))
    with pytest.raises((TypeError, ValueError)):
        lc.run_loading_computer(dict(settings, longitudinal_strength={"n_stations": 3.1}))
    for missing in (None, math.nan, np.ma.masked):
        rows = [dict(settings["weight_items"][0], vcg_m=missing) for _ in range(2)]
        with pytest.raises((TypeError, ValueError)):
            lc.run_loading_computer(dict(settings, weight_items=rows))


def test_short_block_conserves_weight_and_free_end_moment():
    hull = lc.BoxHull(99.9, 20, 8)
    for length in (1e-9, 1e-17, None):
        items = [lc.WeightItem("block", 100, hull.length_m / 2, 3, length)]
        eq = lc.solve_equilibrium(hull, items, 1)
        result = lc.longitudinal_strength(hull, items, eq, 4)
        assert len(result.bending_moment_t_m) == 4
        assert result.max_bending_t_m == pytest.approx(100 * (99.9 - (length or 0)) / 8)
        assert result.shear_end_residual_t == pytest.approx(0, abs=1e-10)
        assert result.moment_end_residual_t_m == pytest.approx(0, abs=1e-9)


def test_loadicator_rechecks_edited_records():
    hull = lc.BoxHull(100, 10, 10)
    item = lc.WeightItem("ship", 5000, 50, 3, 80)
    eq = lc.solve_equilibrium(hull, [item], 1)
    case = lc.DamageCase("mid", 10, 50, 1)
    eq.trim_m = True
    with pytest.raises((TypeError, ValueError)):
        lc.intact_stability(eq)
    with pytest.raises((TypeError, ValueError)):
        lc.damage_stability(hull, eq, case, 1)
    eq.trim_m = 0
    item.weight_t = np.bool_(True)
    with pytest.raises((TypeError, ValueError)):
        lc.longitudinal_strength(hull, [item], eq, 4)


@pytest.mark.parametrize("field,value", [("weight_t", 100), ("lcg_m", 60)])
def test_strength_rejects_stale_equilibrium(field, value):
    """USNA EN400 §6.2. The free ends require balance of mass and first moment."""
    hull = lc.BoxHull(100, 20, 8)
    items = [lc.WeightItem("ship", 4000, 50, 3, 100), lc.WeightItem("cargo", 80, 50, 3)]
    eq = lc.solve_equilibrium(hull, items, 1)
    setattr(items[1], field, np.int32(value))
    with pytest.raises(ValueError, match="equilibrium"):
        lc.longitudinal_strength(hull, items, eq, 201, 1100)

    current = lc.solve_equilibrium(hull, items, 1)
    result = lc.longitudinal_strength(hull, items, current, np.int32(201), 1100)
    assert result.shear_end_residual_t == pytest.approx(0, abs=1e-10)
    assert result.moment_end_residual_t_m == pytest.approx(0, abs=1e-9)
    if field == "weight_t":
        # Uniform lightship cancels. Integrate the triangular shear to midship.
        assert result.max_bending_t_m == pytest.approx(100 * 100 / 8)
        assert result.screening_status == "fail"


@pytest.mark.parametrize("x,immersion,status", [(10, 3.2, "not_evaluated"), (90, 4.8, "fail")])
def test_off_centre_flooding_conserves_displacement(x, immersion, status):
    """USNA EN400 §4.7.1. A linear waterline averages to its midpoint depth."""
    hull = lc.BoxHull(100, 20, 5.9)
    ship = lc.WeightItem("ship", 8000, 50 + 25 / 6, 2, 90)
    eq = lc.solve_equilibrium(hull, [ship], 1)
    assert (eq.draft_m, eq.trim_m) == pytest.approx((4, 2))
    case = lc.DamageCase("end", 20, np.int32(x), 1)
    result = lc.damage_stability(hull, eq, case, 1)
    # The remaining 80 m of waterplane must regain all lost buoyancy.
    assert result.sinkage_m == pytest.approx(20 * 20 * immersion / (80 * 20))
    assert result.damaged_draft_m == pytest.approx(4 + immersion / 4)
    assert result.screening_status == status
    assert any("forward draft" in note for note in result.notes) == (x == 90)


@pytest.mark.parametrize("direction", [1, -1])
def test_flooded_end_negative_gm(direction):
    """USNA EN400 §2.9.5. Integrate the remaining 80 m trapezoid in either direction."""
    hull = lc.BoxHull(100, 20, 10)
    gm_l = 2 + 100**2 / (12 * 4) - 9.2
    ship = lc.WeightItem("ship", 8000, 50 + direction * 2 * gm_l / 100, 9.2, 90)
    case = lc.DamageCase("end", 20, np.int32(50 + direction * 40), 1)
    eq = lc.solve_equilibrium(hull, [ship], 1)
    result = lc.damage_stability(hull, eq, case, np.int32(1))
    assert eq.trim_m == pytest.approx(direction * 2)
    assert result.sinkage_m == pytest.approx(1.2)
    a, b = 4.2, 5.8
    kb = (a * a + a * b + b * b) / (3 * (a + b))
    # Same basis as the intact KB = T / 2: subtract t² / (24 T) = 4 / 96.
    gm = kb - 4 / 96 + 80 * 20**3 / (12 * 8000) - 9.2
    assert gm == pytest.approx(-0.053667, abs=1e-6)
    assert result.damaged_gm_m == pytest.approx(gm)
    assert result.screening_status == "fail"
    assert any("GM <= 0" in note for note in result.notes)

    report = lc.run_loading_computer({
        "hull": vars(hull),
        "weight_items": [vars(ship)],
        "damage_cases": [vars(case)],
        "water_density_t_m3": np.int32(1),
    })
    (flooded,) = report["damage_stability"]
    assert flooded["damaged_gm_m"] == pytest.approx(gm)
    assert flooded["screening_status"] == report["screening_status"] == "fail"


def test_partial_flooding_retains_buoyancy_in_trimmed_compartment():
    hull = lc.BoxHull(100, 20, 10)
    ship = lc.WeightItem("ship", 8000, 40517 / 750, 9.2, 90)
    eq = lc.solve_equilibrium(hull, [ship], 1)
    case = lc.DamageCase("forward", 20, 90, 0.5, np.int32(10))
    # Sinkage 480 / 1900. Drafts at x = 0, 80, 100 are 309, 461, 499 over 95.
    # Integrate the aft 80 m at 20 m beam and the last 20 m at 15 m effective beam.
    kb = (
        1600 * (309**2 + 309 * 461 + 461**2)
        + 300 * (461**2 + 461 * 499 + 499**2)
    ) / (6 * 95**2 * 8000)
    bm = (100 * 20**3 - 0.5 * 20 * 10**3) / (12 * 8000)
    result = lc.damage_stability(hull, eq, case, 1)
    assert result.damaged_gm_m == pytest.approx(kb - 4 / 96 + bm - 9.2)
    assert result.screening_status == "not_evaluated"
    sealed = lc.damage_stability(hull, eq, replace(case, permeability=0), 1)
    assert sealed.damaged_gm_m == pytest.approx(eq.gm_t_m)


@pytest.mark.parametrize("x", [10, 50, 90])
def test_trimmed_negligible_flood_matches_sealed(x):
    """Review r4 point 1: damaged and intact KB share one basis on a trimmed hull."""
    hull = lc.BoxHull(100, 20, 10)
    ship = lc.WeightItem("ship", 8000, 50 + 2 * (2 + 100**2 / 48 - 9.2) / 100, 9.2, 90)
    eq = lc.solve_equilibrium(hull, [ship], 1)
    assert eq.trim_m == pytest.approx(2)
    results = []
    for mu in (0, 1e-9):
        result = lc.damage_stability(hull, eq, lc.DamageCase("tiny", 1, x, mu, 1), 1)
        results.append((result.damaged_gm_m, result.gm_reduction_m))
    (sealed_gm, sealed_cut), (flood_gm, flood_cut) = results
    assert sealed_gm == pytest.approx(eq.gm_t_m, abs=1e-12)
    assert flood_gm == pytest.approx(sealed_gm, abs=1e-8)
    assert flood_cut == pytest.approx(sealed_cut, abs=1e-8)
    assert abs(flood_cut) < 1e-8

    report = lc.run_loading_computer({
        "hull": vars(hull),
        "weight_items": [vars(ship)],
        "damage_cases": [{"name": "tiny", "length_m": 1, "x_center_m": np.int32(x),
                          "permeability": 1e-9, "breadth_m": 1}],
        "water_density_t_m3": 1,
    })
    (row,) = report["damage_stability"]
    assert row["gm_reduction_m"] == pytest.approx(0, abs=1e-8)


def test_null_damage_cases_match_omitted_list():
    settings = dict(
        hull=dict(length_m=100, beam_m=10, depth_m=10),
        weight_items=[dict(name="ship", weight_t=5000, lcg_m=50, vcg_m=3, length_m=80)],
    )
    omitted = lc.run_loading_computer(settings)
    assert omitted["damage_stability"] == []
    assert lc.run_loading_computer(settings | yaml.safe_load("damage_cases:")) == omitted
    for bad in ("", {}, False, np.bool_(False), np.ma.masked, math.nan):
        with pytest.raises((ValueError, TypeError)):
            lc.run_loading_computer(dict(settings, damage_cases=bad))
