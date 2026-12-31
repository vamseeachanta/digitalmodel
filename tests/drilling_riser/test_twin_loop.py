"""twin E #1377 — the integration + demo loop (end-to-end proof of the twin).

Replays the synthetic demo telemetry track against a rolling metocean stream through the
composed seams and rolls ONE conservative GO/CAUTION/NO-GO verdict per step. Offline,
deterministic, no wiki. The heavy end-to-end replay (which recomputes envelope sweeps per
point) runs once; the conservative-roll-up logic is unit-tested directly (fast).
"""
from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.decision_spine import DISPLAY_LABEL
from digitalmodel.drilling_riser import twin_loop
from digitalmodel.drilling_riser.twin_loop import _roll_verdict, run_twin_loop
from digitalmodel.marine_ops.installation.go_no_go import DecisionState

_FIX = Path(__file__).parent / "fixtures"
_TRACK = json.loads((_FIX / "monitor_demo_track.json").read_text())["records"]
_MET = json.loads((_FIX / "monitor_metocean_track.json").read_text())["records"]


def _point(**over):
    """A minimal composed-point dict for the roll-up unit tests."""
    p = dict(light="OPERABLE", operability_uc=0.5, flexjoint_uc=0.5,
             drift_status="station_held", lead_time_margin_s=None)
    p.update(over)
    return p


# -- conservative worst-of roll-up (fast, no envelope recompute) ----------------

def test_all_clear_is_go():
    st, _ = _roll_verdict(_point(), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.GO


def test_inoperable_is_no_go():
    st, _ = _roll_verdict(_point(light="INOPERABLE", operability_uc=1.4), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.NO_GO


def test_none_operability_fails_closed_without_crashing():
    # out-of-range operability -> light ESCALATE, uc None. Must NOT call _classify(None).
    st, _ = _roll_verdict(_point(light="ESCALATE", operability_uc=None), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.NO_GO


def test_escalate_with_value_is_at_least_caution_not_go():
    st, _ = _roll_verdict(_point(light="ESCALATE", operability_uc=0.98), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.MARGINAL  # never a clean GO


def test_seastate_domain_guard_forces_no_go_above_ceiling():
    # everything else clear, but a rolling Hs beyond the static-screen ceiling is out of domain
    st, _ = _roll_verdict(_point(), wave_hs_m=1.6, hs_ceiling_m=1.0)
    assert st is DecisionState.NO_GO


def test_nan_seastate_fails_closed():
    # a dropped / NaN metocean sample must NOT bypass the domain guard (NaN > ceiling is
    # False) — it fails closed to NO-GO rather than being silently trusted as in-domain
    st, _ = _roll_verdict(_point(), wave_hs_m=float("nan"), hs_ceiling_m=1.0)
    assert st is DecisionState.NO_GO


def test_seastate_guard_tolerance_is_1e_9_m_as_documented():
    # the module text states the guard trips only more than 1e-9 m above the ceiling
    assert _roll_verdict(_point(), wave_hs_m=1.0000000005, hs_ceiling_m=1.0)[0] is DecisionState.GO
    limit = 1.0 + 1e-9
    assert _roll_verdict(_point(), wave_hs_m=limit, hs_ceiling_m=1.0)[0] is DecisionState.GO
    above = np.nextafter(limit, np.inf)
    assert _roll_verdict(_point(), wave_hs_m=above, hs_ceiling_m=1.0)[0] is DecisionState.NO_GO
    assert _roll_verdict(_point(), wave_hs_m=1.0000000011, hs_ceiling_m=1.0)[0] is DecisionState.NO_GO
    assert _roll_verdict(_point(), wave_hs_m=1.0000001, hs_ceiling_m=1.0)[0] is DecisionState.NO_GO
    assert _roll_verdict(_point(), wave_hs_m=float("inf"), hs_ceiling_m=1.0)[0] is DecisionState.NO_GO
    # NumPy scalars are accepted like floats
    assert _roll_verdict(_point(), wave_hs_m=np.int32(1), hs_ceiling_m=1.0)[0] is DecisionState.GO
    assert _roll_verdict(_point(), wave_hs_m=np.int32(2), hs_ceiling_m=1.0)[0] is DecisionState.NO_GO
    with pytest.raises(TypeError):
        _roll_verdict(_point(), wave_hs_m=None, hs_ceiling_m=1.0)


@pytest.mark.parametrize(
    "met, exc",
    [({}, KeyError), ({"wave_hs_m": None}, TypeError),
     ({"wave_hs_m": float("nan")}, ValueError), ({"wave_hs_m": float("inf")}, ValueError)],
    ids=["absent", "null", "nan", "inf"],
)
def test_run_twin_loop_raises_for_a_bad_hs_as_documented(met, exc):
    # the module text states run_twin_loop returns no verdict for these inputs
    record = {**_MET[0], **met} if met else {}
    with pytest.raises(exc):
        run_twin_loop([record], _TRACK[:1])


def test_drift_off_is_magnitude_gated():
    # an OPEN EDS window is CAUTION ...
    st, _ = _roll_verdict(_point(drift_status="drift_off", lead_time_margin_s=120.0), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.MARGINAL
    # ... a non-positive window (cannot disconnect in time) is NO-GO, not CAUTION
    st, _ = _roll_verdict(_point(drift_status="drift_off", lead_time_margin_s=-5.0), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.NO_GO
    st, _ = _roll_verdict(_point(drift_status="escalate"), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.NO_GO
    # ... and a drift-off with NO reported EDS margin fails closed (never a trusted CAUTION)
    st, _ = _roll_verdict(_point(drift_status="drift_off", lead_time_margin_s=None), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.NO_GO


def test_flexjoint_decision_uc_gates_the_verdict():
    st, _ = _roll_verdict(_point(flexjoint_uc=1.2), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.NO_GO
    st, _ = _roll_verdict(_point(flexjoint_uc=0.95), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert st is DecisionState.MARGINAL


def test_lead_time_is_the_drift_off_physics_margin():
    st, lead = _roll_verdict(_point(drift_status="drift_off", lead_time_margin_s=90.0), wave_hs_m=0.8, hs_ceiling_m=1.0)
    assert lead == 90.0  # the physics EDS margin, not a retrospective crossing


# -- end-to-end replay (the proof; slow — recomputes envelope sweeps) -----------

@pytest.fixture(scope="module")
def loop():
    return run_twin_loop(_MET, _TRACK)


def test_loop_covers_the_track(loop):
    assert len(loop) == len(_TRACK)
    for p in loop:
        assert p["go_no_go"] in ("GO", "CAUTION", "NO-GO")
        assert "lead_time_s" in p


def test_half_knot_current_alone_exceeds_the_angle_limit(loop):
    # #4860: with tension falling from 3.0 MN at the top to 0.6 MN at the lower
    # flex joint (1,600 N/m apparent weight of the generic rsu_a stack-up), a
    # 0.5 m/s current alone gives a lower flex-joint angle above the 2 deg mean
    # limit: the watch circle is zero and every step of the committed metocean
    # track is NO-GO. At constant tension the calm steps were CAUTION.
    assert [p["go_no_go"] for p in loop] == ["NO-GO"] * len(loop)
    assert all(p["r_watch_m"] == 0.0 and p["flexjoint_uc"] > 2.0 for p in loop)


@pytest.fixture(scope="module")
def still_water_loop():
    """The committed track with no current: the rolling transition stays observable (#4860)."""
    return run_twin_loop([{**m, "current_speed_mps": 0.0} for m in _MET], _TRACK)


def test_rolling_transition_caution_to_nogo_and_back(still_water_loop):
    loop = still_water_loop
    # NOTE: under the twin-C zero-thrust-credit screen (drift_off_config.yml
    # ``thrust_efficiency: 0.0`` — a scalar DPState cannot be shown to OPPOSE the
    # drift, so surviving thrust is reported as a margin, never credited), the
    # drift gauge can never say station_held with the default config. The composed
    # verdict is therefore CAUTION at best — GO is deliberately unreachable in the
    # served demo. This matches the committed monitor artifact and the reviewed
    # twin-C conservatism; do NOT "fix" it by crediting thrust in the served loop.
    labels = [p["go_no_go"] for p in loop]
    assert labels[0] == "CAUTION", labels            # calm: best achievable verdict
    assert "GO" not in labels, labels                # GO unreachable under zero credit
    assert "NO-GO" in labels, labels                 # the drift-off / high-sea excursion
    # the vessel recovers by the end of the drift-then-recover scenario
    assert labels[-1] == "CAUTION", labels
    # the peak-sea step (Hs 2.0 > ceiling, index 5) must be NO-GO (seastate-domain guard)
    assert labels[5] == "NO-GO", labels


def test_missing_timestamps_preserve_the_remaining_replay():
    # The demo track has five-minute intervals. Only 00:05 and 00:15 are dated.
    track = [dict(_TRACK[0], timestamp=None), _TRACK[1], dict(_TRACK[2], timestamp=None), _TRACK[3]]
    calm = dict(_MET[0], current_speed_mps=0.0, wave_hs_m=0.8)
    points = run_twin_loop([calm] * len(track), track)
    assert [point["t"] for point in points] == [None, 0, None, 600]
    assert [point["offset_m"] for point in points] == [rec["vessel_offset_m"] for rec in track]
    assert points[0]["go_no_go"] == points[2]["go_no_go"] == "NO-GO"


def test_missing_offset_drops_its_weather_before_the_first_dated_point():
    track = [
        dict(_TRACK[0], vessel_offset_m=None),
        dict(_TRACK[1], vessel_offset_m=np.int32(0), timestamp=None),
        dict(_TRACK[2], vessel_offset_m=0),
    ]
    weather = [dict(m, current_speed_mps=speed, wave_hs_m=0.8)
               for m, speed in zip(_MET, (0, np.int32(0), 0.5))]
    undated, dated = run_twin_loop(iter(weather), iter(track))
    assert (undated["t"], undated["go_no_go"], undated["flexjoint_uc"]) == (None, "NO-GO", 0)
    assert dated["t"] == 0
    assert dated["go_no_go"] == "NO-GO"
    # At 0.5 m/s the corrected angle is 4.792981573 degrees against a 2 degree
    # limit. The watch radius is zero, leaving 0 s for the 60 s disconnect.
    assert dated["flexjoint_uc"] == round(4.792981573 / 2, 6)
    assert dated["lead_time_s"] == -60


def test_undated_offsets_without_station_keeping_data_get_no_thrust_credit():
    track = [{"vessel_offset_m": np.int32(0)}] * 2
    points = run_twin_loop(_MET[:2], track)
    explicit_zero = [dict(rec, total_available_thrust_kn=0) for rec in track]
    assert points == run_twin_loop(_MET[:2], explicit_zero)
    assert [(p["t"], p["go_no_go"]) for p in points] == [(None, "NO-GO")] * 2


def test_absent_offset_between_dated_points_drops_only_its_weather():
    calm = dict(_MET[0], current_speed_mps=0)
    first, last = run_twin_loop([calm, _MET[1], calm], [_TRACK[0], {}, _TRACK[2]])
    assert [first["t"], last["t"]] == [0, 600]
    assert last["go_no_go"] == "CAUTION"


@pytest.mark.parametrize("field", [
    "vessel_offset_m", "top_tension_kn", "thrusters_online", "total_available_thrust_kn",
    "total_commanded_thrust_kn", "vessel_heading_deg", "flexjoint_angle_upper_deg",
    "flexjoint_angle_lower_deg", "current_speed_mps", "wave_tp_s", "wind_speed_mps",
])
def test_replay_rejects_boolean_channels_before_numeric_conversion(field):
    met, rec = _MET[0].copy(), _TRACK[0].copy()
    channel = met if field in met else rec
    channel[field] = np.bool_(True)
    with pytest.raises(TypeError, match=field):
        run_twin_loop([met], [rec])


def test_replay_rejects_duration_as_height_ceiling():
    with pytest.raises(TypeError, match="hs_ceiling_m"):
        run_twin_loop(_MET[:1], _TRACK[:1], hs_ceiling_m=np.timedelta64(1, "s"))


def test_replay_rejects_fractional_thruster_count():
    with pytest.raises(ValueError, match="thrusters_online"):
        run_twin_loop(_MET[:1], [dict(_TRACK[0], thrusters_online=1.5)])


def test_loop_is_deterministic(loop):
    again = run_twin_loop(_MET, _TRACK)
    assert [p["go_no_go"] for p in again] == [p["go_no_go"] for p in loop]
    assert again == loop


def test_verdict_is_worst_of_the_served_gauges(loop):
    # composition fidelity: the served verdict equals the roll-up of the served gauges
    for p, met in zip(loop, _MET):
        expect, _ = _roll_verdict(p, wave_hs_m=float(met["wave_hs_m"]),
                                  hs_ceiling_m=twin_loop.STATIC_SCREEN_HS_CEILING_M)
        assert p["go_no_go"] == DISPLAY_LABEL[expect]

@pytest.mark.parametrize("field,bad", [
    ("wave_hs_m", -1), ("wave_hs_m", True), ("hs_ceiling_m", float("nan")),
    ("hs_ceiling_m", float("inf")), ("hs_ceiling_m", True), ("hs_ceiling_m", -1e-10),
])
def test_invalid_seastate_cannot_clear_the_guard(field, bad):
    args = {"wave_hs_m": 0.0, "hs_ceiling_m": 1.0, field: bad}
    assert _roll_verdict(_point(), **args)[0] is DecisionState.NO_GO


@pytest.mark.parametrize("bad", [True, "0.5"])
def test_replay_does_not_coerce_wave_height(bad):
    with pytest.raises(TypeError, match="wave_hs_m"):
        run_twin_loop([{**_MET[0], "wave_hs_m": bad}], _TRACK[:1])


@pytest.mark.parametrize("fields", [
    {"operability_uc": None}, {"operability_uc": float("nan")}, {"operability_uc": 1.2},
    {"operability_uc": -1}, {"flexjoint_uc": False}, {"flexjoint_uc": -1},
    {"drift_status": "drift_off", "lead_time_margin_s": float("inf")},
    {"drift_status": "drift_off", "lead_time_margin_s": True},
])
def test_invalid_gauge_cannot_clear_verdict(fields):
    assert _roll_verdict(_point(**fields), wave_hs_m=0, hs_ceiling_m=1)[0] is DecisionState.NO_GO


_OPTIONAL_CHANNELS = (
    "vessel_heading_deg", "top_tension_kn", "thrusters_online", "total_available_thrust_kn",
    "total_commanded_thrust_kn", "flexjoint_angle_upper_deg", "flexjoint_angle_lower_deg",
)


@pytest.mark.parametrize("field", _OPTIONAL_CHANNELS)
def test_null_optional_channel_is_a_missing_reading(field):
    calm = dict(_MET[0], current_speed_mps=0, wave_hs_m=0.8)
    nulled = run_twin_loop([calm] * 2, [dict(_TRACK[0], **{field: None}), _TRACK[1]])
    omitted = run_twin_loop([calm] * 2, [{k: v for k, v in _TRACK[0].items() if k != field}, _TRACK[1]])
    assert nulled == omitted
    assert [p["t"] for p in nulled] == [0, 300]


def test_measured_tension_without_station_keeping_data_is_screened_directly():
    # The rsu_a stack weighs 1.6 kN/m x 1,500 m = 2,400 kN, so a measured
    # 2,500 kN top tension leaves 100 kN at the lower joint. The direct envelope
    # there gives utilisation 1.402941 and a 7.5 m watch radius. The vessel at
    # 15 m is already outside it, leaving -60 s for the 60 s disconnect.
    calm = dict(_MET[0], current_speed_mps=0)
    rec = {"timestamp": _TRACK[0]["timestamp"], "vessel_offset_m": 15, "top_tension_kn": np.int32(2500)}
    (point,) = run_twin_loop([calm], [rec])
    assert (point["go_no_go"], point["lead_time_s"]) == ("NO-GO", -60)
    assert (point["operability_uc"], point["r_watch_m"]) == (1.402941, 7.5)


@pytest.mark.parametrize("tension_kn", [2400, 0])
def test_slack_lower_joint_is_no_go_and_keeps_the_replay(tension_kn):
    calm = dict(_MET[0], current_speed_mps=0)
    slack = {"timestamp": _TRACK[0]["timestamp"], "vessel_offset_m": 0, "top_tension_kn": tension_kn}
    first, second = run_twin_loop([calm] * 2, [slack, _TRACK[1]])
    assert (first["go_no_go"], first["light"], first["flexjoint_uc"]) == ("NO-GO", "INOPERABLE", None)
    assert (second["t"], second["go_no_go"]) == (300, "CAUTION")


def test_measured_angle_above_the_maximum_is_no_go():
    # 6 deg measured against the 4 deg configured maximum: 6 / 4 = 1.5.
    calm = dict(_MET[0], current_speed_mps=0)
    rec = {"timestamp": _TRACK[0]["timestamp"], "vessel_offset_m": 0, "flexjoint_angle_upper_deg": np.int32(-6)}
    (point,) = run_twin_loop([calm], [rec])
    assert (point["measured_angle_uc"], point["go_no_go"]) == (1.5, "NO-GO")
    (at_limit,) = run_twin_loop([calm], [dict(rec, flexjoint_angle_upper_deg=4)])
    assert (at_limit["measured_angle_uc"], at_limit["go_no_go"]) == (1.0, "CAUTION")


@pytest.mark.parametrize("bad", [float("nan"), np.timedelta64(1, "s"), "4", complex(1, 0)])
def test_replay_refuses_a_damaged_angle_reading(bad):
    with pytest.raises((TypeError, ValueError), match="flexjoint_angle_upper_deg"):
        run_twin_loop(_MET[:1], [dict(_TRACK[0], flexjoint_angle_upper_deg=bad)])


@pytest.mark.parametrize("bad", [None, float("nan"), True, -0.5])
def test_invalid_measured_angle_gauge_is_no_go(bad):
    assert _roll_verdict(_point(measured_angle_uc=bad), wave_hs_m=0, hs_ceiling_m=1)[0] is DecisionState.NO_GO
