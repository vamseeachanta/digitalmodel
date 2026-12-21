"""Fail-closed regressions for issue #3279: RBI adapter, lookup, envelopes, applicability.

Findings A16, A36, A37, A38, A48, A49 and A50. Each test names its finding.
"""

import math
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.applicability import (
    Applicability,
    collect,
    from_details,
    merge,
)
from digitalmodel.asset_integrity.ffs_acceptance_curves import (
    _max_acceptable_length,
    pipe_acceptance_curve,
)
from digitalmodel.asset_integrity.ffs_lookup import (
    build_lookup,
    signature,
    evaluate_pipe_corroded,
    evaluate_plate_metal_loss,
    query_index,
)
from digitalmodel.asset_integrity.rbi_screening import (
    pof_category,
    rbi_rank_register,
    screen_ffs_result,
)


# --- A16: applicability merge / collect / from_details ---------------------
def test_a16_merge_preserves_unflagged_invalid_record():
    merged = merge(Applicability(ok=False))
    assert merged.ok is False
    assert merged.flags and merged.notes


def test_a16_collect_treats_missing_record_as_unknown():
    merged = collect([object()])
    assert merged.ok is False
    assert merged.flags


def test_a16_collect_treats_none_record_as_unknown():
    assert collect([SimpleNamespace(applicability=None)]).ok is False


def test_a16_from_details_missing_key_is_not_within_range():
    rebuilt = from_details({}, flag="X_FLAG")
    assert rebuilt.ok is False
    assert rebuilt.flags


def test_a16_merge_valid_records_unchanged():
    assert merge(Applicability(), None).to_dict() == {"ok": True, "flags": [], "notes": []}


# --- A36: RBI adapter must honour the source FFS disposition ---------------
def _source(**over):
    base = dict(component_id="A36", t_measured_min_in=0.500, t_min_in=0.400,
                rsf=1.0, rsf_a=0.90, remaining_life_yr=10.0, verdict="ACCEPT",
                sufficiency_status="SUFFICIENT", applicability=Applicability())
    base.update(over)
    return SimpleNamespace(**base)


def test_a36_escalated_source_verdict_raises():
    with pytest.raises(ValueError, match="verdict"):
        screen_ffs_result(_source(verdict="ESCALATE"), "C")


def test_a36_failed_source_applicability_raises():
    flagged = Applicability(ok=False, flags=["B31G_DT_GT_0.80"], notes=["d/t"])
    with pytest.raises(ValueError, match="applicability"):
        screen_ffs_result(_source(applicability=flagged), "C")


@pytest.mark.parametrize("field", ["verdict", "sufficiency_status", "applicability"])
def test_a36_missing_source_status_raises(field):
    src = _source()
    delattr(src, field)
    with pytest.raises(ValueError, match=field):
        screen_ffs_result(src, "C")


@pytest.mark.parametrize("over", [{"sufficiency_status": "ESCALATE"},
                                  {"sufficiency_status": "TAKE_MORE"},
                                  {"verdict": "REPAIR"}])
def test_a36_unresolved_source_withholds_scheduling(over):
    res = screen_ffs_result(_source(**over), "C")
    assert res.scheduling_status == "WITHHELD"
    assert res.withheld_reasons
    assert res.governing.startswith("WITHHELD")


def test_a36_eligible_source_is_scheduled():
    res = screen_ffs_result(_source(), "C")
    assert res.scheduling_status == "SCHEDULED" and res.withheld_reasons == []


# --- A37: unknown corrosion trend is not a zero bump -----------------------
@pytest.mark.parametrize("rate", [math.nan, math.inf, -0.1])
def test_a37_invalid_corrosion_rate_raises(rate):
    with pytest.raises(ValueError, match="corrosion_rate"):
        pof_category(rsf=1.0, rsf_a=0.9, corrosion_rate_mm_yr=rate)


def test_a37_omitted_corrosion_rate_reports_unknown_trend():
    _, subs = pof_category(rsf=1.0, rsf_a=0.9)
    assert subs["corrosion_trend_bump"] is None


def test_a37_demonstrated_low_rate_is_zero_bump():
    _, subs = pof_category(rsf=1.0, rsf_a=0.9, corrosion_rate_mm_yr=0.1)
    assert subs["corrosion_trend_bump"] == 0


# --- A38: unmapped consequence class is not silently defaulted -------------
_REGISTER = pd.DataFrame([dict(component="riser", joint_id="J1", measured_avg_wt_mm=20.0,
                               min_required_wt_mm=15.0, corrosion_rate_mm_per_year=0.1)])


def test_a38_unmapped_joint_without_default_raises():
    with pytest.raises(ValueError, match="consequence"):
        rbi_rank_register(_REGISTER)


def test_a38_explicit_default_is_marked_assumed():
    ranked = rbi_rank_register(_REGISTER, default_cof="C")
    assert ranked.loc[0, "cof_basis"] == "ASSUMED_DEFAULT"
    mapped = rbi_rank_register(_REGISTER, cof_by_joint={"J1": "E"})
    assert mapped.loc[0, "cof_basis"] == "MAPPED"


# --- A48: acceptance envelope demand and applicability ---------------------
@pytest.mark.parametrize("maop", [0.0, -5.0, math.nan, math.inf])
def test_a48_invalid_demand_raises(maop):
    with pytest.raises(ValueError, match="maop"):
        pipe_acceptance_curve(12.0, 0.5, "X52", maop_psi=maop, depth_fracs=[0.5])


@pytest.mark.parametrize("fracs", [[0.0], [1.0], [math.nan], [-0.1]])
def test_a48_invalid_depth_fraction_raises(fracs):
    with pytest.raises(ValueError, match="depth"):
        pipe_acceptance_curve(12.0, 0.5, "X52", depth_fracs=fracs)


def test_a48_invalid_search_bound_raises():
    with pytest.raises(ValueError, match="max_length_in"):
        pipe_acceptance_curve(12.0, 0.5, "X52", depth_fracs=[0.5], max_length_in=0.0)


def test_a48_depth_outside_method_applicability_is_not_evaluated():
    c = pipe_acceptance_curve(12.0, 0.5, "X52", maop_psi=1.0, depth_fracs=[0.5, 0.9])
    assert c["max_acceptable_length_in"][1] is None
    assert c["cell_status"] == ["EVALUATED", "NOT_EVALUATED_OUTSIDE_APPLICABILITY"]
    assert c["applicability"][1]["ok"] is False
    assert c["max_acceptable_length_in"][0] > 0


def test_a48_private_length_helper_gives_no_positive_length_outside_applicability():
    assert _max_acceptable_length("b31g", 12.0, 0.5, 0.45, "X52", 1.0, 40.0) == 0.0
    with pytest.raises(ValueError, match="maop"):
        _max_acceptable_length("b31g", 12.0, 0.5, 0.2, "X52", 0.0, 40.0)


# --- A49: lookup key covers the full assessment basis ----------------------
_PIPE = dict(method="modified_b31g", grade="X52", D_in=12.0, t_in=0.5, d_in=0.3, L_in=1.0)


def test_a49_maop_and_safety_factor_change_the_key():
    a = evaluate_pipe_corroded(**_PIPE, maop_psi=100.0)
    b = evaluate_pipe_corroded(**_PIPE, maop_psi=10000.0)
    c = evaluate_pipe_corroded(**_PIPE, maop_psi=100.0, safety_factor=2.0)
    assert len({a["key"], b["key"], c["key"]}) == 3


def test_a49_plate_fca_and_gamma_change_the_key():
    base = dict(grade="AH36", length_mm=2400.0, width_mm=800.0, thickness_mm=16.0,
                sigma_x_mpa=150.0, metal_loss_mm=2.0)
    keys = {evaluate_plate_metal_loss(**base)["key"],
            evaluate_plate_metal_loss(**base, fca_mm=1.0)["key"],
            evaluate_plate_metal_loss(**base, gamma_m=1.3)["key"]}
    assert len(keys) == 3


def test_a49_no_precision_collapse():
    a = evaluate_pipe_corroded(**{**_PIPE, "d_in": 0.3}, maop_psi=100.0)
    b = evaluate_pipe_corroded(**{**_PIPE, "d_in": 0.3 + 1e-8}, maop_psi=100.0)
    assert a["key"] != b["key"]


def test_a49_conflicting_duplicate_key_rejected():
    a = evaluate_pipe_corroded(**_PIPE, maop_psi=100.0)
    b = dict(a, verdict="UNACCEPTABLE", acceptable=False)
    with pytest.raises(ValueError, match="conflict"):
        build_lookup([a, b])
    assert len(build_lookup([a, dict(a)])["index"]) == 1


def test_a49_query_index_matches_full_basis():
    a = evaluate_pipe_corroded(**_PIPE, maop_psi=100.0)
    b = evaluate_pipe_corroded(**_PIPE, maop_psi=10000.0)
    lookup = build_lookup([a, b])
    assert query_index(lookup, "pipe_corroded_strength", **_PIPE,
                       maop_psi=100.0)["verdict"] == a["verdict"]
    assert query_index(lookup, "pipe_corroded_strength", **_PIPE,
                       maop_psi=10000.0)["verdict"] == b["verdict"]


def test_a49_key_accepts_numpy_reals_and_rejects_bool_nonfinite():
    base = {"method": "b31g", "grade": "X52", "D_in": 20.0, "t_in": 0.5,
            "d_in": 0.1, "L_in": 2.0, "maop_psi": 1000.0, "safety_factor": 1.39}
    ref = signature("pipe_corroded_strength", base)
    as_numpy = dict(base, D_in=np.int64(20), t_in=np.float64(0.5),
                    L_in=np.int32(2), maop_psi=np.float32(1000.0))
    assert signature("pipe_corroded_strength", as_numpy) == ref
    assert signature("pipe_corroded_strength", dict(base, L_in=2)) == ref
    for bad in (True, np.bool_(True), float("nan"), np.float64("inf"),
                np.float32("nan"), None, [1.0]):
        with pytest.raises(ValueError):
            signature("pipe_corroded_strength", dict(base, maop_psi=bad))


# --- A50: applicability carried into records, index and export -------------
def test_a50_record_and_index_carry_applicability(tmp_path):
    rec = evaluate_pipe_corroded(method="modified", grade="X52", D_in=12.0, t_in=0.5,
                                 d_in=0.45, L_in=1.0, maop_psi=10.0)
    assert rec["verdict"] == "UNKNOWN" and rec["acceptable"] is None
    assert rec["applicability"]["ok"] is False and rec["applicability"]["flags"]
    lookup = build_lookup([rec])
    entry = lookup["index"][rec["key"]]
    assert entry["applicability_ok"] is False and entry["verdict"] == "UNKNOWN"
    from digitalmodel.asset_integrity.ffs_lookup import write_lookup
    df = pd.read_csv(write_lookup(lookup, tmp_path)["csv"])
    assert "applicability_ok" in df.columns and not bool(df.loc[0, "applicability_ok"])


def test_a50_record_never_accepts_outside_applicability():
    from digitalmodel.asset_integrity.ffs_lookup import _record
    flagged = Applicability(ok=False, flags=["X"], notes=["outside"])
    rec = _record("pipe_corroded_strength",
                  {"method": "b31g", "grade": "X52", "D_in": 12.0, "t_in": 0.5,
                   "d_in": 0.45, "L_in": 1.0, "maop_psi": 10.0, "safety_factor": 1.39},
                  1000.0, "safe_pressure_psi", True, governing="b31g",
                  applicability=flagged)
    assert rec["acceptable"] is None and rec["verdict"] == "UNKNOWN"


def test_a41_dt_exactly_at_limit_is_inside_range():
    """Review of #4965: d = 0.8 t in inches must not be refused by rounding."""
    from digitalmodel.asset_integrity.applicability import check_upper_limit
    from digitalmodel.asset_integrity.corroded_pipe import b31g_original

    t = 0.375
    d = 0.8 * t
    assert d / t > 0.8  # the rounding the guard must tolerate
    assert check_upper_limit(d / t, 0.8, flag="F", quantity="d/t", method="M").ok
    assert not check_upper_limit(0.8001, 0.8, flag="F", quantity="d/t", method="M").ok
    result = b31g_original(12.75, t, d, 2.0, 52000.0, maop_psi=500.0)
    assert result.applicability.ok
    assert result.acceptable is not None
