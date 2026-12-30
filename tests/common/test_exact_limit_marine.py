"""Exact-limit verdicts of the marine operations, towing, tug and motion forecast checks."""

from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.foam_system.sizing import Citation
from digitalmodel.marine_operations.towing import TowEquipment, check_bollard_pull, optimize_tow
from digitalmodel.marine_ops.fowt_quasi_static import report as fowt
from digitalmodel.marine_ops.installation import four_point_skew as skew
from digitalmodel.marine_ops.installation import go_no_go as gng
from digitalmodel.marine_ops.installation import jtube_pull_in as jtube
from digitalmodel.marine_ops.installation import operability as oper
from digitalmodel.marine_ops.installation import realtime_feedback as rt
from digitalmodel.marine_ops.installation import shore_approach as shore
from digitalmodel.marine_ops.jackup_screening import screen_three_leg_unit
from digitalmodel.marine_ops.marine_engineering import calm_buoy_fatigue as calm
from digitalmodel.motion_forecast.criteria import Criterion
from digitalmodel.motion_forecast.decision import rolling_decision
from digitalmodel.motion_forecast.models import MotionForecast
from digitalmodel.technical_safety import accidental_loads as ship
from digitalmodel.technical_safety.criteria import CitedValue
from digitalmodel.tug import bollard_pull as tug_bp
from digitalmodel.tug import emissions, stability_girting, towline

from tests.common.limit_probe import Probe, assert_exact_limit

EQUIPMENT = TowEquipment(200_000, 0.8, 650_000, 800_000)
PIPE = shore.ShorePipe(0.5, 0.01, youngs_modulus_mpa=200_000)
SEGMENT = shore.RouteSegment(100, 2, 0.25)
CASE_OPEN = {
    "slope_stable": True,
    "cover_m": 2.0,
    "lowering_end_reaction_kn": 1.0,
    "lowering_stress_mpa": 1.0,
}
CASE_HDD = {"required_pull_kn": 50.0, "peak_combined_stress_mpa": 1.0}
TRIANGLE = ((10.0, 0.0), (-5.0, 8.0), (-5.0, -8.0))
EXCURSION = Criterion("test", "T", "gangway_tip_excursion", 1.0, 2.0, "m", 1.0, "", (0.0, 0.0, 0.0))


def _search(**changes):
    inputs = dict(
        equipment=EQUIPMENT,
        horizontal_pull_n=100_000,
        weight_n_m=100,
        lengths_m=[100],
        apex_angles_deg=[60],
        padeye_spacing_m=12,
        min_span_m=90,
        max_sag_m=5,
        minimum_safety_factor=2,
    )
    try:
        return optimize_tow(**(inputs | changes)).apex_angle_deg
    except ValueError:
        return None


def _constant_motion(x):
    t = np.linspace(0, 10, 21)
    dof = {d: np.zeros_like(t) for d in ("surge", "sway", "heave", "roll", "pitch", "yaw")}
    dof["heave"] = np.full_like(t, x)
    return MotionForecast(t=t, dof=dof, origin_time=0.0, horizon=10.0)


def _recommend(**changes):
    inputs = dict(
        surface_disturbance_allowed=True,
        required_cover_m=1.0,
        allowable_stress_mpa=10.0,
        hdd_site_suitable=True,
        available_hdd_pull_kn=100.0,
    )
    return shore.recommend_method(**(inputs | changes))["eligible_methods"]


def _remedies(case_utilisation, solution_utilisation):
    case = {
        "heading": 0.0,
        "sea": "s",
        "state": "intact",
        "governing": {"utilisation": case_utilisation},
        "solution": {
            "length_change": 1.0,
            "governing": {"utilisation": solution_utilisation, "tension": 1e6},
        },
    }
    try:
        return bool(fowt._remedies({"cases": [case]}))
    except ValueError:
        return None


def _gate(value, limit, above_is_safe):
    return gng._check_criterion("c", value, limit, "m", above_is_safe=above_is_safe).state


def _mru(heave=0.0, roll=0.0):
    start = datetime.now() - timedelta(seconds=200)
    machine, buffer = rt.InstallationStateMachine(), rt.MRUBuffer()
    for i in range(10):
        buffer.add(
            rt.MRUReading(
                start + timedelta(seconds=20 * i),
                heave_m=heave * (-1) ** i,
                roll_deg=roll if i == 0 else 0.0,
            )
        )
    return machine.check_criteria(buffer)


def _impact(energy):
    cited = CitedValue(value=14.0, unit="MJ", citation=Citation("Synthetic", "1", "fixture"))
    return ship.ShipImpactResult(None, None, "supply_vessel", cited, energy).within_design_energy


def _bending(peak):
    result = {"peak_bending_stress_mpa": peak}
    return jtube.check_bending(result, jtube.Declared(100.0, "caller"))["status"]


PROBES = [
    Probe(
        "marine_operations.towing.bollard_pull",
        lambda r: (
            check_bollard_pull(continuous_bp_n=1e6, efficiency=0.8, required_pull_n=r).adequate
        ),
        5e5,
        1e6,
        "towing_bollard_pull",
    ),
    Probe(
        "marine_operations.towing.config_optimizer",
        lambda f: _search(minimum_safety_factor=f),
        2.0,
        7.0,
        "tow_safety_factor",
    ),
    Probe(
        "marine_ops.fowt_quasi_static.report", lambda u: _remedies(u, 0.5), 0.5, 2.0, "fowt_case"
    ),
    Probe(
        "marine_ops.fowt_quasi_static.report",
        lambda u: _remedies(2.0, u) is not None,
        0.5,
        1.5,
        "fowt_solution",
    ),
    Probe(
        "marine_ops.installation.four_point_skew",
        lambda x: skew._tilt(np.array([x, 0.0, 0.0]), np.array([0.0, 0.0, 10.0]))[
            "tilt_exceeds_3_deg"
        ],
        0.1,
        2.0,
        "skew_tilt",
    ),
    Probe(
        "marine_ops.installation.go_no_go",
        lambda v: _gate(v, 1.0, True) is not gng.CriterionState.FAIL,
        1.5,
        0.5,
        "go_above_safe",
    ),
    Probe(
        "marine_ops.installation.go_no_go",
        lambda v: _gate(v, 1.0, True) is gng.CriterionState.PASS,
        1.5,
        1.05,
        "go_above_warning",
    ),
    Probe(
        "marine_ops.installation.go_no_go",
        lambda v: _gate(v, 1.0, False) is not gng.CriterionState.FAIL,
        0.5,
        2.0,
        "go_below_limit",
    ),
    Probe(
        "marine_ops.installation.go_no_go",
        lambda v: _gate(v, 1.0, False) is gng.CriterionState.PASS,
        0.5,
        0.95,
        "go_warning",
    ),
    Probe("marine_ops.installation.jtube_pull_in", _bending, 50.0, 150.0, "jtube_bending"),
    Probe(
        "marine_ops.installation.operability",
        lambda r: oper.hs_limit_for_criterion(None, 0.0, lambda hs: r * hs, 2.0, np.array([1.0])),
        1.0,
        3.0,
        "hs_limit",
    ),
    Probe(
        "marine_ops.installation.realtime_feedback",
        lambda h: _mru(heave=h) is not rt.GoNoGoState.NO_GO,
        # +/-h readings: std = h, single-amplitude significant heave 2h (#6249)
        # against the 2.0 m default, so the limit sits at h = 1.0.
        0.1,
        2.0,
        "mru_heave",
    ),
    Probe(
        "marine_ops.installation.realtime_feedback",
        lambda r: _mru(roll=r) is not rt.GoNoGoState.NO_GO,
        0.5,
        5.0,
        "mru_tilt",
    ),
    Probe(
        "marine_ops.installation.shore_approach",
        lambda c: shore.pull_in([SEGMENT], pipe=PIPE, capacity_kn=c)["capacity_status"],
        100.0,
        10.0,
        "pull_in_capacity",
    ),
    Probe(
        "marine_ops.installation.shore_approach",
        lambda f: shore.open_cut(
            PIPE,
            length_m=100,
            depth_m=2,
            bottom_width_m=1,
            side_slope_h_v=2,
            soil_friction_angle_deg=45,
            required_slope_fos=f,
            lowering_span_m=10,
            weight_kn_m=2,
        )["slope_stable"],
        1.5,
        3.0,
        "open_cut_slope",
    ),
    Probe(
        "marine_ops.installation.shore_approach",
        lambda c: _recommend(trench=CASE_OPEN | {"cover_m": c}),
        2.0,
        0.5,
        "recommend_cover",
    ),
    Probe(
        "marine_ops.installation.shore_approach",
        lambda p: _recommend(hdd=CASE_HDD | {"required_pull_kn": p}),
        50.0,
        150.0,
        "recommend_hdd_pull",
    ),
    Probe(
        "marine_ops.installation.shore_approach",
        lambda s: _recommend(hdd=CASE_HDD | {"peak_combined_stress_mpa": s}),
        5.0,
        20.0,
        "recommend_stress",
    ),
    Probe(
        "marine_ops.jackup_screening",
        lambda h: (
            screen_three_leg_unit(
                vertical_load_kn=3000.0,
                supports_m=TRIANGLE,
                moment_x_knm=0.0,
                moment_y_knm=0.0,
                horizontal_force_kn=h,
                preload_per_leg_kn=2000.0,
                sliding_resistance_kn=100.0,
            ).sliding_ok
        ),
        50.0,
        200.0,
        "jackup_sliding",
    ),
    Probe(
        "marine_ops.marine_engineering.calm_buoy_fatigue",
        lambda d: calm.FatigueLifeReport(20.0, 3.0).build({"L1": d})["L1"].design_life_exceeded,
        0.5,
        2.0,
        "calm_damage",
    ),
    Probe(
        "motion_forecast.decision",
        lambda x: rolling_decision(_constant_motion(x), EXCURSION).lead_time_to_caution,
        0.5,
        1.5,
        "forecast_caution",
    ),
    Probe(
        "motion_forecast.decision",
        lambda x: rolling_decision(_constant_motion(x), EXCURSION).lead_time_to_no_go,
        1.5,
        2.5,
        "forecast_limit",
    ),
    Probe("technical_safety.accidental_loads", _impact, 10.0, 20.0, "ship_impact"),
    Probe(
        "tug.bollard_pull",
        lambda bp: tug_bp.escort_force(6.0, 80.0, bp).exceeds_bollard_pull,
        100.0,
        1.0,
        "escort",
    ),
    Probe(
        "tug.emissions",
        lambda n: (
            emissions.fuel_and_emissions(
                5000.0, [emissions.OperatingPhase("a", 0.5, 1.0)], nox_rate_g_per_kwh=n
            ).tier_iii_compliant
        ),
        1.0,
        10.0,
        "tier_iii",
    ),
    Probe(
        "tug.stability_girting",
        lambda a: stability_girting.is_self_righting([(0.0, 0.0), (60.0, 1.0), (120.0, -1.0)], a),
        60.0,
        120.0,
        "self_righting",
    ),
    Probe(
        "tug.towline",
        lambda m: towline.towline_load(50.0, "DNV", 1.0, m).adequate,
        500.0,
        50.0,
        "towline_mbl",
    ),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)


@pytest.mark.parametrize(
    "key, case", [("required_pull_kn", CASE_HDD), ("peak_combined_stress_mpa", CASE_HDD)]
)
def test_zero_lower_bound(key, case):
    """Against a zero limit zero passes and any negative value fails."""
    assert _recommend(hdd=case | {key: 0.0}) == ["hdd"]
    assert _recommend(hdd=case | {key: -1e-6}) == []
