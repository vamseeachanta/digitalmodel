"""Golden cases for the lift operability screen (#7825).

The four case tables are built from the synthetic base model and the
perturbations in issue #7825; expected allowable Hs values come from the
corrected workbook method stated there.
"""

from __future__ import annotations

import math
from dataclasses import replace
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.lift_case_screen import (
    LiftLimits,
    hs_from_hmax,
    screen_lift_cases,
)

G = 9.81
HS = [0.25, 0.5, 0.75, 1.0, 1.25, 1.5, 1.75, 2.0]
HEADINGS = [75.0, 90.0, 105.0]
TPS = [6.0, 8.0, 10.0]
F_TP = dict(zip(TPS, [1.0, 1.1, 0.9]))
F_HD = dict(zip(HEADINGS, [0.95, 1.0, 1.05]))
STATICS_TE = {"sling1": 9.0, "sling2": 9.0, "sling3": 4.0, "sling4": 4.0, "sling5": 4.0,
              "hook": 30.0, "tip": 32.0}
LIMITS = LiftLimits(
    sling_swl_te={"sling1": 12.0, "sling2": 12.0, "sling3": 6.0, "sling4": 6.0, "sling5": 6.0},
    hook_capacity_te=45.0,
    crane_swl_te=40.0,
    hoist_factor=1.25,
    daf_max=1.4,
    daf_max_per_item={"sling4": 100.0},
    off_lead_deg=3.0,
    side_lead_deg=3.0,
    landing_speed_m_s=0.6,
    lowering_speed_m_s=0.05,
)


def _base_case(hs, heading, tp):
    f = F_TP[tp] * F_HD[heading]
    a = 0.10 * hs * f
    tension = {}
    for item, t0 in STATICS_TE.items():
        if item.startswith("sling"):
            tension[item] = {"min": [t0 * (1 - a) * G, t0 * (1 - 0.98 * a) * G],
                             "max": [t0 * (1 + a) * G, t0 * (1 + 0.98 * a) * G]}
        else:
            tension[item] = {"min": [t0 * (1 - a) * G], "max": [t0 * (1 + a) * G]}
    return {
        "hs": hs, "tp": tp, "heading": heading, "tension_kn": tension,
        "off_lead_deg": [-0.4 * hs * f, 0.4 * hs * f],
        "side_lead_deg": [-0.5 * hs * f, 0.5 * hs * f],
        "velocity_m_s": [-0.15 * hs * f, 0.15 * hs * f],
    }


def _table(perturb=()):
    cases = {(hs, hd, tp): _base_case(hs, hd, tp) for hs in HS for hd in HEADINGS for tp in TPS}
    for (hs, hd, tp), path, value in perturb:
        case = cases[(hs, hd, tp)]
        if path[0] == "tension_kn":
            _, item, bound, end = path
            case["tension_kn"][item][bound][end] = value * G
        else:
            key, idx = path
            case[key][idx] = value
    return list(cases.values())


STATICS_KN = {k: v * G for k, v in STATICS_TE.items()}

PERTURB = {
    1: (),
    2: (
        *(((hs, 90.0, 6.0), ("tension_kn", "hook", "max", 0), 43.5) for hs in (1.5, 1.75, 2.0)),
        ((1.0, 105.0, 8.0), ("tension_kn", "sling1", "max", 1), 12.3),
        ((0.75, 75.0, 10.0), ("velocity_m_s", 0), -0.6),
        ((1.5, 90.0, 10.0), ("off_lead_deg", 1), 3.5),
    ),
    3: (
        ((0.75, 90.0, 6.0), ("tension_kn", "tip", "max", 0), 46.4),
        ((0.5, 75.0, 8.0), ("tension_kn", "hook", "max", 0), 43.0),
        ((1.25, 105.0, 10.0), ("tension_kn", "sling2", "min", 0), 0.8),
    ),
    4: (
        ((1.0, 90.0, 6.0), ("off_lead_deg", 1), 3.2),
        ((1.25, 75.0, 8.0), ("side_lead_deg", 0), -3.4),
        ((2.0, 105.0, 10.0), ("off_lead_deg", 0), -3.5),
    ),
}

# case -> Tp -> (overall allowable Hs, governing checks); None = all checks capped
EXPECTED = {
    1: {6.0: (2.0, None), 8.0: (2.0, None), 10.0: (2.0, None)},
    2: {6.0: (1.25, ("hook_overload",)), 8.0: (0.75, ("sling1_overload",)),
        10.0: (0.5, ("landing",))},
    3: {6.0: (0.5, ("tip_overload",)), 8.0: (0.0, ("hook_overload",)),
        10.0: (1.0, ("sling2_slack",))},
    4: {6.0: (0.75, ("off_lead",)), 8.0: (1.0, ("side_lead",)), 10.0: (1.75, ("off_lead",))},
}
# per-check values below 2.0; every other check is 2.0 and capped
BELOW_TOP = {
    2: {6.0: {"hook_overload": 1.25}, 8.0: {"sling1_overload": 0.75},
        10.0: {"landing": 0.5, "off_lead": 1.25}},
    3: {6.0: {"tip_overload": 0.5}, 8.0: {"hook_overload": 0.0}, 10.0: {"sling2_slack": 1.0}},
    4: {6.0: {"off_lead": 0.75}, 8.0: {"side_lead": 1.0}, 10.0: {"off_lead": 1.75}},
}


@pytest.mark.parametrize("case_no", [1, 2, 3, 4])
def test_golden_allowable_hs(case_no):
    result = screen_lift_cases(_table(PERTURB[case_no]), STATICS_KN, LIMITS)
    for tp, (hs_allow, governing) in EXPECTED[case_no].items():
        group = result.groups[(tp,)]
        assert group.allowable_hs == pytest.approx(hs_allow, abs=1e-12)
        if governing is None:
            assert group.capped
            assert group.governing == ("all",)
        else:
            assert not group.capped
            assert group.governing == governing
        below = BELOW_TOP.get(case_no, {}).get(tp, {})
        for name, check in group.per_check.items():
            if name in below:
                assert check.allowable_hs == pytest.approx(below[name], abs=1e-12), name
                assert not check.capped
            else:
                assert check.allowable_hs == 2.0, name
                assert check.capped, name


def test_slack_is_in_the_overall_table():
    group = screen_lift_cases(_table(PERTURB[3]), STATICS_KN, LIMITS).groups[(10.0,)]
    assert "sling2_slack" in group.per_check
    assert group.allowable_hs == 1.0


def test_spot_daf_and_utilisation():
    result = screen_lift_cases(_table(PERTURB[2]), STATICS_KN, LIMITS)
    row = result.case(1.5, 6.0, 90.0)
    hook = row.checks["hook_overload"]
    assert hook.limit == pytest.approx(42.0, rel=1e-9)
    assert hook.limit_basis == "daf"
    assert hook.daf == pytest.approx(1.45, abs=1e-6)
    assert hook.utilisation == pytest.approx(1.035714, abs=1e-6)
    assert not hook.passed

    result = screen_lift_cases(_table(), STATICS_KN, LIMITS)
    row = result.case(2.0, 8.0, 105.0)
    assert row.checks["hook_overload"].demand == pytest.approx(36.93, abs=1e-6)
    assert row.checks["hook_overload"].daf == pytest.approx(1.231, abs=1e-6)
    sling3 = row.checks["sling3_overload"]
    assert sling3.demand == pytest.approx(4.924, abs=1e-6)
    assert sling3.limit == pytest.approx(5.6, abs=1e-6)
    # sling 4 carries a per-item DAF of 100, so its SWL governs
    assert row.checks["sling4_overload"].limit == pytest.approx(6.0, abs=1e-12)
    assert row.checks["sling4_overload"].limit_basis == "capacity"


def test_sling1_swl_governs_case2_tp8():
    result = screen_lift_cases(_table(PERTURB[2]), STATICS_KN, LIMITS)
    check = result.case(1.0, 8.0, 105.0).checks["sling1_overload"]
    assert check.limit_basis == "capacity"
    assert check.limit == 12.0


def test_group_by_tp_and_heading():
    result = screen_lift_cases(_table(PERTURB[2]), STATICS_KN, LIMITS, group_by=("tp", "heading"))
    assert result.groups[(6.0, 90.0)].allowable_hs == 1.25
    assert result.groups[(6.0, 75.0)].allowable_hs == 2.0
    assert result.groups[(6.0, 105.0)].allowable_hs == 2.0
    assert result.groups[(6.0, 75.0)].capped


def test_missing_case_stops_the_walk():
    cases = [c for c in _table() if not (c["hs"] == 1.5 and c["tp"] == 8.0 and c["heading"] == 75.0)]
    result = screen_lift_cases(cases, STATICS_KN, LIMITS)
    group = result.groups[(8.0,)]
    assert group.allowable_hs == 1.25
    assert not group.capped
    assert result.groups[(6.0,)].allowable_hs == 2.0


def test_refuses_empty_and_duplicate_tables():
    with pytest.raises(ValueError, match="empty"):
        screen_lift_cases([], STATICS_KN, LIMITS)
    cases = _table()
    cases.append(_base_case(0.25, 75.0, 6.0))
    with pytest.raises(ValueError, match="duplicate"):
        screen_lift_cases(cases, STATICS_KN, LIMITS)


def test_refuses_non_finite_and_missing_inputs():
    cases = _table()
    cases[0]["off_lead_deg"][1] = math.nan
    with pytest.raises(ValueError, match="off_lead_deg"):
        screen_lift_cases(cases, STATICS_KN, LIMITS)
    with pytest.raises(ValueError, match="statics"):
        screen_lift_cases(_table(), {k: v for k, v in STATICS_KN.items() if k != "hook"}, LIMITS)
    with pytest.raises(ValueError, match="group_by"):
        screen_lift_cases(_table(), STATICS_KN, LIMITS, group_by=("hs",))


def test_hs_from_hmax():
    assert hs_from_hmax(1.86) == pytest.approx(1.0)
    assert hs_from_hmax(2.0, ratio=2.0) == 1.0
    with pytest.raises(ValueError):
        hs_from_hmax(-1.0)


@pytest.mark.parametrize("field, value", [
    ("sling_swl_te", {**LIMITS.sling_swl_te, "sling1": math.nan}),
    ("hook_capacity_te", math.nan), ("crane_swl_te", math.inf),
    ("hoist_factor", 0), ("daf_max", math.nan),
    ("daf_max_per_item", {"sling4": math.nan}), ("daf_max_per_item", {"typo": 1.1}),
    ("g", 0), ("off_lead_deg", 0), ("side_lead_deg", 0),
    ("landing_speed_m_s", 0), ("lowering_speed_m_s", -0.1), ("velocity_reduction", 0),
])
def test_invalid_limits_cannot_hide_case2_overloads(field, value):
    with pytest.raises(ValueError, match=field):
        screen_lift_cases(_table(PERTURB[2]), STATICS_KN, replace(LIMITS, **{field: value}))


def test_case2_requires_both_sling_ends():
    cases = _table(PERTURB[2])
    row = next(c for c in cases if (c["hs"], c["tp"], c["heading"]) == (1, 8, 105))
    sling = row["tension_kn"]["sling1"]
    assert sling["max"].pop() == pytest.approx(12.3 * G)
    with pytest.raises(ValueError, match="sling1"):
        screen_lift_cases(cases, STATICS_KN, LIMITS)
    sling["min"].pop()
    with pytest.raises(ValueError, match="sling1"):
        screen_lift_cases(cases, STATICS_KN, LIMITS)


def test_case2_cannot_drop_a_sling_from_the_screen():
    swls = dict(LIMITS.sling_swl_te)
    del swls["sling1"]
    limits = replace(LIMITS, sling_swl_te=swls)
    for statics in (STATICS_KN, {k: v for k, v in STATICS_KN.items() if k != "sling1"}):
        with pytest.raises(ValueError, match="sling1"):
            screen_lift_cases(_table(PERTURB[2]), statics, limits)


@pytest.mark.parametrize("end", [0, 1])
def test_slack_passes_at_ten_percent_of_static(end):
    # DNV-RP-H103 (Feb 2014) §4.4.3.3 applied to #7825 case 1.
    # 9 - 0.9 * 9 = 0.9 te, or 0.9 * 9.81 = 8.829 kN.
    cases = _table([((1, 105, 8), ("tension_kn", "sling1", "min", end), 0.9)])
    result = screen_lift_cases(cases, STATICS_KN, LIMITS)
    check = result.case(1, 8, 105).checks["sling1_slack"]
    assert check.demand * G == pytest.approx(8.829)
    assert check.utilisation == pytest.approx(1)
    assert check.passed
    group = result.groups[(8,)]
    assert group.per_check["sling1_slack"].first_failure_hs is None
    assert group.allowable_hs == 2.0
    assert group.capped


def test_slack_uses_the_shared_relative_tolerance_for_a_minimum():
    for offset, passes in [(-2e-9, False), (-5e-10, True), (2e-9, True)]:
        cases = _table([((1, 105, 8), ("tension_kn", "sling1", "min", 0), 0.9 * (1 + offset))])
        result = screen_lift_cases(cases, STATICS_KN, LIMITS)
        assert result.case(1, 8, 105).checks["sling1_slack"].passed is passes
        assert result.groups[(8,)].allowable_hs == (2.0 if passes else 0.75)


def test_zero_slack_ratio_accepts_zero_but_rejects_negative_tension():
    case = _base_case(1, 105, 8)
    for tension, passes in [(0, True), (-1, False)]:
        case["tension_kn"]["hook"]["min"] = [tension]
        result = screen_lift_cases([case], STATICS_KN, LIMITS, slack_ratio=0)
        check = result.cases[0].checks["hook_slack"]
        assert check.passed is passes
        assert check.utilisation == math.inf


def test_numpy_integer_limits_do_not_overflow_before_the_tip_check():
    case = _base_case(np.int64(1), np.uint16(105), np.int32(8))
    case["tension_kn"]["sling1"]["min"] = np.array([10, 11], dtype=np.int16)
    limits = replace(LIMITS, crane_swl_te=np.int8(80), hoist_factor=np.int8(2))
    result = screen_lift_cases([case], STATICS_KN, limits)
    tip = result.case(1, 8, 105).checks["tip_overload"]
    # min(80 * 2, 1.4 * 32) = 44.8 te
    assert tip.limit == pytest.approx(44.8)
    assert tip.passed
    assert result.groups[(8,)].capped


BAD_NUMBERS = (
    True, np.bool_(True), np.ma.masked, math.nan, math.inf, None,
    timedelta(seconds=1), datetime(2020, 1, 1), np.timedelta64(1, "ns"),
    np.datetime64(1, "ns"), 1 + 2j, np.complex128(1), "1", "1 kN",
)


@pytest.mark.parametrize("key", ["hmax", "ratio"])
def test_hs_from_hmax_requires_real_inputs(key):
    for bad in BAD_NUMBERS:
        values = {"hmax": 2, "ratio": 2, key: bad}
        with pytest.raises((TypeError, ValueError), match=key):
            hs_from_hmax(**values)


@pytest.mark.parametrize("key", ["hs", "tp", "heading", "statics"])
def test_case_and_static_scalars_must_be_real(key):
    case = _base_case(1, 105, 8)
    statics = dict(STATICS_KN)
    for bad in BAD_NUMBERS:
        if key == "statics":
            statics["sling1"] = bad
        else:
            case[key] = bad
        with pytest.raises((TypeError, ValueError), match=key):
            screen_lift_cases([case], statics, LIMITS)


@pytest.mark.parametrize("force, gravity", [(math.ulp(0.0), G), (1e308, 0.1)])
def test_static_tension_must_remain_finite_and_positive_in_te(force, gravity):
    statics = {**STATICS_KN, "sling1": force}
    with pytest.raises(ValueError, match="statics sling1"):
        screen_lift_cases([_base_case(1, 105, 8)], statics, replace(LIMITS, g=gravity))


@pytest.mark.parametrize("key, bad", [("hs", -1), ("tp", 0)])
def test_wave_height_is_nonnegative_and_peak_period_positive(key, bad):
    case = _base_case(1, 105, 8)
    case[key] = bad
    with pytest.raises(ValueError, match=key):
        screen_lift_cases([case], STATICS_KN, LIMITS)


@pytest.mark.parametrize("key", ["velocity_m_s", "off_lead_deg", "side_lead_deg", "sling1"])
def test_extrema_require_flat_real_arrays(key):
    case = _base_case(1, 105, 8)
    for values in (
        *([bad, 2] for bad in BAD_NUMBERS),
        np.ma.array([1, 2], mask=[False, True]), [[1], [2]], "12", b"12", bytearray(b"12"),
        {1: 2, 2: 3},
    ):
        if key == "sling1":
            case["tension_kn"][key]["min"] = values
        else:
            case[key] = values
        with pytest.raises(ValueError, match=key):
            screen_lift_cases([case], STATICS_KN, LIMITS)


@pytest.mark.parametrize("key", [
    "hs", "tp", "heading", "tension_kn", "velocity_m_s", "off_lead_deg", "side_lead_deg",
])
def test_missing_column_or_none_names_the_field(key):
    cases = _table()
    for case in cases:
        del case[key]
    with pytest.raises(ValueError, match=key):
        screen_lift_cases(cases, STATICS_KN, LIMITS)
    for case in cases:
        case[key] = None
    with pytest.raises(ValueError, match=key):
        screen_lift_cases(cases, STATICS_KN, LIMITS)


def test_missing_tension_record_names_the_item():
    case = _base_case(1, 105, 8)
    for ends in (None, {}, {"min": [1, 2]}, {"min": None, "max": [3, 4]}):
        case["tension_kn"]["sling1"] = ends
        with pytest.raises(ValueError, match="sling1"):
            screen_lift_cases([case], STATICS_KN, LIMITS)


def test_sling_names_must_be_nonempty_strings():
    for name in (True, None, "   "):
        case = _base_case(1, 105, 8)
        case["tension_kn"][name] = case["tension_kn"].pop("sling1")
        statics = dict(STATICS_KN)
        statics[name] = statics.pop("sling1")
        swls = dict(LIMITS.sling_swl_te)
        swls[name] = swls.pop("sling1")
        with pytest.raises(ValueError, match="sling_swl_te"):
            screen_lift_cases([case], statics, replace(LIMITS, sling_swl_te=swls))


@pytest.mark.parametrize("key", ["velocity_m_s", "off_lead_deg", "side_lead_deg", "sling1"])
def test_reversed_extrema_are_rejected(key):
    cases = _table(PERTURB[2])
    row = next(c for c in cases if (c["hs"], c["tp"], c["heading"]) == (0.75, 10, 75))
    if key == "sling1":
        sling = row["tension_kn"][key]
        sling["min"][1], sling["max"][1] = sling["max"][1], sling["min"][1]
    else:
        row[key].reverse()
    with pytest.raises(ValueError, match=key):
        screen_lift_cases(cases, STATICS_KN, LIMITS)


def test_text_is_not_two_sling_ends():
    case = _base_case(2, 90, 8)
    case["tension_kn"]["sling3"] = {"min": [5, 5], "max": "99"}
    with pytest.raises(ValueError, match="sling3"):
        screen_lift_cases([case], STATICS_KN, LIMITS)
    case["tension_kn"]["sling3"]["max"] = [99, 99]  # 10.09 t exceeds 6 t
    assert screen_lift_cases([case], STATICS_KN, LIMITS).groups[(8,)].allowable_hs == 0
