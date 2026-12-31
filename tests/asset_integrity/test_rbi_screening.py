# ABOUTME: Tests for the qualitative API 580-style RBI screening layer —
# ABOUTME: PoF bands, risk matrix, risk-scaled intervals, synthetic-register ranking.
"""RBI screening tests (issue #1272).

Covers band-edge behaviour, monotonicity (worse condition -> higher PoF ->
higher risk -> shorter interval), 5x5 matrix corners, interval guardrails
(never exceeds the half-life rule nor the code maximum), and an integration
run over the synthetic GML results register (regression-anchored).
"""

from decimal import Decimal
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
    FFSAssessmentResult,
)
from digitalmodel.asset_integrity.inspection_planning import plan_inspection
from digitalmodel.asset_integrity.rbi_screening import (
    NON_RBI_BASELINE_INTERVALS_YR,
    RBI_PHASES,
    RBIParameters,
    RBIScreeningResult,
    cof_category,
    pof_category,
    rbi_rank_register,
    recommend_interval,
    risk_band,
    screen_component,
    screen_ffs_result,
    summarize_ranking,
)

DATA = Path(__file__).parent / "test_data" / "synthetic_riser_inspection"
PARAMS = RBIParameters()

# REGRESSION-ANCHOR: RBI screening of the synthetic GML results register (every row)
# with default practice parameters and default consequence class "C".
# Update deliberately only (parameter or register changes).
ANCHOR_BAND_COUNTS_C = {"LOW": 10, "MEDIUM": 69, "MEDIUM-HIGH": 51, "HIGH": 0}
ANCHOR_POF_COUNTS = {1: 10, 2: 41, 3: 28, 4: 49, 5: 2}
ANCHOR_MIN_INTERVAL_YR = 2.1591  # half-life of the shortest-life scan (J01)


# ---------------------------------------------------------------- CoF mapping
def test_cof_class_letters_map_1_to_5():
    assert [cof_category(c)[0] for c in "ABCDE"] == [1, 2, 3, 4, 5]
    assert cof_category("c") == (3, "C")  # case-insensitive


def test_cof_integer_passthrough_and_validation():
    assert cof_category(4) == (4, "D")
    with pytest.raises(ValueError):
        cof_category("F")
    with pytest.raises(ValueError):
        cof_category(0)
    with pytest.raises(ValueError):
        cof_category(6)


# ------------------------------------------------------------------ PoF bands
def test_pof_rsf_margin_band_edges():
    """Values exactly at an edge land in the better (lower) category."""
    rsf_a = 0.90
    expected = {1.10: 1, 1.05: 2, 1.00: 3, 0.90: 4, 0.899: 5}
    for margin, cat in expected.items():
        got, _ = pof_category(rsf=margin * rsf_a, rsf_a=rsf_a, params=PARAMS)
        assert got == cat, f"margin {margin} -> {got}, expected {cat}"


def test_pof_life_ratio_band_edges():
    """Default reference interval 5 yr => life edges 40/20/10/5 yr."""
    expected = {40.0: 1, 20.0: 2, 10.0: 3, 5.0: 4, 4.99: 5}
    for life, cat in expected.items():
        got, _ = pof_category(remaining_life_yr=life, params=PARAMS)
        assert got == cat, f"life {life} -> {got}, expected {cat}"


def test_pof_takes_most_conservative_subscore():
    # good margin, poor life -> life governs
    cat, subs = pof_category(rsf=1.0, rsf_a=0.9, remaining_life_yr=3.0, params=PARAMS)
    assert subs["rsf_margin"] == 1 and subs["life_ratio"] == 5
    assert cat == 5


def test_pof_corrosion_trend_bump_threshold_and_cap():
    base, _ = pof_category(remaining_life_yr=50.0, corrosion_rate_mm_yr=0.24)
    bumped, subs = pof_category(remaining_life_yr=50.0, corrosion_rate_mm_yr=0.25)
    assert base == 1 and bumped == 2 and subs["corrosion_trend_bump"] == 1
    capped, _ = pof_category(remaining_life_yr=1.0, corrosion_rate_mm_yr=0.5)
    assert capped == 5  # bump never exceeds category 5


def test_pof_requires_at_least_one_condition_input():
    with pytest.raises(ValueError):
        pof_category(corrosion_rate_mm_yr=0.1)
    with pytest.raises(ValueError):
        pof_category(rsf=0.95, rsf_a=None)


def test_pof_monotonic_in_rsf_and_life():
    rsf_grid = [1.0, 0.98, 0.95, 0.92, 0.88, 0.80]
    cats = [pof_category(rsf=r, rsf_a=0.9)[0] for r in rsf_grid]
    assert cats == sorted(cats)  # lower RSF -> PoF never decreases
    life_grid = [100.0, 45.0, 25.0, 12.0, 6.0, 2.0]
    cats = [pof_category(remaining_life_yr=y)[0] for y in life_grid]
    assert cats == sorted(cats)  # shorter life -> PoF never decreases


# ---------------------------------------------------------------- risk matrix
def test_matrix_corners_and_center():
    assert risk_band(1, 1) == (1, "LOW")
    assert risk_band(5, 5) == (25, "HIGH")
    assert risk_band(1, 5) == (5, "MEDIUM")
    assert risk_band(5, 1) == (5, "MEDIUM")
    assert risk_band(3, 3) == (9, "MEDIUM")
    assert risk_band(4, 4) == (16, "HIGH")
    assert risk_band(2, 5) == (10, "MEDIUM-HIGH")
    assert risk_band(5, 3) == (15, "MEDIUM-HIGH")


def test_matrix_symmetric_and_monotonic_in_cof():
    for p in range(1, 6):
        for c in range(1, 6):
            assert risk_band(p, c) == risk_band(c, p)  # symmetric banding
        scores = [risk_band(p, c)[0] for c in range(1, 6)]
        assert scores == sorted(scores)  # higher CoF -> risk never decreases


def test_matrix_rejects_out_of_range():
    with pytest.raises(ValueError):
        risk_band(0, 3)
    with pytest.raises(ValueError):
        risk_band(3, 6)


# --------------------------------------------------------------- intervals
def _plan(current=22.0, required=19.0, rate=0.15, code_max=10.0):
    return plan_inspection(
        current_mm=current,
        required_mm=required,
        code_max_interval_years=code_max,
        corrosion_rate=rate,
    )


def test_interval_scaled_down_by_risk_band():
    plan = _plan()  # remaining life 20 yr -> half-life 10 yr -> code max 10 yr
    intervals = [recommend_interval(b, plan)[0] for b in
                 ("LOW", "MEDIUM", "MEDIUM-HIGH", "HIGH")]
    assert intervals == [10.0, 6.0, 4.0, 2.0]
    assert intervals == sorted(intervals, reverse=True)  # higher risk -> shorter


def test_interval_never_exceeds_half_life_nor_code_max():
    for rate in (0.05, 0.15, 0.4, 1.0):
        plan = _plan(rate=rate)
        for band in ("LOW", "MEDIUM", "MEDIUM-HIGH", "HIGH"):
            interval, _ = recommend_interval(band, plan)
            assert interval <= plan.next_inspection_interval_years
            assert interval <= plan.code_max_interval_years
            if plan.half_life_interval_years is not None:
                assert interval <= plan.half_life_interval_years


def test_interval_half_life_governs_when_shorter_than_band_cap():
    plan = _plan(rate=1.0)  # remaining life 3 yr -> half-life 1.5 yr
    interval, governing = recommend_interval("HIGH", plan)
    assert interval == pytest.approx(1.5)
    assert "half-life" in governing


def test_interval_zero_on_failed_screening():
    plan = _plan(current=19.0, required=19.33)  # at/below t_min
    interval, governing = recommend_interval("LOW", plan)
    assert interval == 0.0
    assert "now" in governing


# --------------------------------------------------------- component screening
def test_screen_component_end_to_end_high_risk():
    res = screen_component(
        "J-1", "E", current_mm=20.2, required_mm=19.33, corrosion_rate_mm_yr=0.253
    )
    assert isinstance(res, RBIScreeningResult)
    assert res.pof_category == 5 and res.cof_category == 5
    assert res.risk_band == "HIGH"
    # half-life (~1.72 yr) is shorter than the 2-yr HIGH cap
    assert res.recommended_interval_yr == pytest.approx(0.87 / 0.253 / 2.0, rel=1e-6)
    assert res.recommended_interval_yr <= 2.0
    assert res.inputs["consequence_class"] == "E"
    assert res.basis and any("API RP 581" in note for note in res.basis)
    assert res.phases == RBI_PHASES
    assert res.to_dict()["risk_band"] == "HIGH"


def test_screen_component_low_risk_allows_code_max():
    res = screen_component(
        "J-2", "A", current_mm=25.0, required_mm=19.33, corrosion_rate_mm_yr=0.05
    )
    assert res.risk_band == "LOW"
    assert res.recommended_interval_yr == PARAMS.code_max_interval_yr


def test_screen_component_zero_corrosion_rate():
    res = screen_component(
        "J-3", "B", current_mm=25.0, required_mm=19.33, corrosion_rate_mm_yr=0.0
    )
    assert res.pof_category == 1
    assert res.inputs["remaining_life_yr"] is None  # not corroding
    assert res.recommended_interval_yr == PARAMS.code_max_interval_yr


def test_screen_component_monotonic_interval_vs_cof():
    intervals = []
    for cls in "ABCDE":
        res = screen_component(
            "J", cls, current_mm=21.0, required_mm=19.33, corrosion_rate_mm_yr=0.1
        )
        intervals.append(res.recommended_interval_yr)
    assert intervals == sorted(intervals, reverse=True)


# ------------------------------------------------------------ FFS result hook
def _ffs_result(**over):
    base = dict(
        component_id="FFS-1",
        assessment_type="GML",
        level_reached=2,
        t_nominal_in=0.875,
        t_min_in=0.761,
        t_measured_min_in=0.820,
        t_measured_avg_in=0.845,
        fca_in=0.0,
        rsf=0.96,
        rsf_a=0.90,
        folias_factor=1.1,
        remaining_life_yr=15.0,
        verdict="ACCEPT",
        rerated_pressure_psi=1480.0,
        sufficiency_status="SUFFICIENT",
    )
    base.update(over)
    return FFSAssessmentResult(**base)


def test_screen_ffs_result_reproduces_remaining_life():
    res = screen_ffs_result(_ffs_result(), "C")
    assert res.inputs["remaining_life_yr"] == pytest.approx(15.0)
    assert res.inputs["rsf"] == pytest.approx(0.96)
    assert res.pof_category == 3  # life ratio 15/5 = 3 -> band edge 2.0
    assert res.risk_score == 9 and res.risk_band == "MEDIUM"


def test_screen_ffs_result_low_rsf_raises_pof():
    ok = screen_ffs_result(_ffs_result(), "C")
    bad = screen_ffs_result(_ffs_result(rsf=0.78), "C")
    assert bad.pof_category > ok.pof_category
    assert bad.risk_score > ok.risk_score
    assert bad.recommended_interval_yr <= ok.recommended_interval_yr


def test_screen_ffs_result_explicit_rate_overrides():
    res = screen_ffs_result(_ffs_result(), "C", corrosion_rate_in_per_yr=0.002)
    assert res.inputs["corrosion_rate_mm_yr"] == pytest.approx(0.002 * 25.4)


# --------------------------------------------------- register integration
@pytest.fixture(scope="module")
def register():
    return pd.read_csv(DATA / "gml_results_register.csv")


def test_register_ranking_regression_anchor(register):
    ranked = rbi_rank_register(register, default_cof="C")
    assert len(ranked) == 130
    summary = summarize_ranking(ranked)
    # REGRESSION-ANCHOR: band counts on the synthetic register with default
    # parameters and default CoF class "C". Update deliberately only.
    assert summary["band_counts"] == ANCHOR_BAND_COUNTS_C
    assert summary["pof_counts"] == ANCHOR_POF_COUNTS
    assert summary["n_rows"] == 130
    assert summary["min_recommended_interval_yr"] == pytest.approx(
        ANCHOR_MIN_INTERVAL_YR, abs=1e-4
    )
    assert summary["phase"] == "risk prioritization"
    assert summary["rbi_phases"] == list(RBI_PHASES)


def test_register_ranking_sorted_most_critical_first(register):
    ranked = rbi_rank_register(register, default_cof="C")
    scores = ranked["risk_score"].tolist()
    assert scores == sorted(scores, reverse=True)
    # the shortest-life joint (J01) ranks in the top rows
    assert "J01" in ranked.head(3)["joint_id"].tolist()


def test_register_intervals_bounded_by_half_life_and_code_max(register):
    ranked = rbi_rank_register(register, default_cof="C")
    assert (ranked["recommended_interval_yr"] <= PARAMS.code_max_interval_yr).all()
    assert (
        ranked["recommended_interval_yr"] <= ranked["half_life_interval_yr"] + 1e-12
    ).all()
    assert (ranked["recommended_interval_yr"] > 0.0).all()  # register all passes


def test_register_cof_overrides_shift_bands(register):
    low = summarize_ranking(rbi_rank_register(register, default_cof="A"))
    high = summarize_ranking(rbi_rank_register(register, default_cof="E"))
    assert low["band_counts"]["HIGH"] == 0
    assert high["band_counts"]["HIGH"] >= 1
    assert high["min_recommended_interval_yr"] <= low["min_recommended_interval_yr"]
    # per-joint override: bump one joint to class E, its rows move up
    ranked = rbi_rank_register(register, cof_by_joint={"J03": "E"}, default_cof="C")
    j03 = ranked[ranked["joint_id"] == "J03"]
    assert (j03["cof_category"] == 5).all()


def test_baseline_heuristics_constant_shape():
    assert set(NON_RBI_BASELINE_INTERVALS_YR) == {
        "rigid_riser", "catenary_riser", "touchdown_zone", "flexible_riser"
    }
    for lo, hi in NON_RBI_BASELINE_INTERVALS_YR.values():
        assert 0 < lo <= hi <= 5.0


@pytest.mark.parametrize(
    ("column", "value"),
    [
        ("joint_id", None),
        ("joint_id", "nan"),  # what rbi_rank_register makes of a missing id
        ("risk_band", None),
        ("recommended_interval_yr", float("nan")),
        ("recommended_interval_yr", float("inf")),
        ("risk_score", float("nan")),
    ],
)
def test_summary_refuses_a_row_it_would_otherwise_skip(register, column, value):
    """#2334: pandas drops these from min() and value_counts() without a word."""
    ranked = rbi_rank_register(register, default_cof="C")
    ranked[column] = ranked[column].astype(object)
    ranked.loc[3, column] = value
    with pytest.raises(ValueError, match=r"invalid rows: \[3\]"):
        summarize_ranking(ranked)


def test_summary_refuses_an_empty_ranking(register):
    with pytest.raises(ValueError, match="no rows"):
        summarize_ranking(rbi_rank_register(register, default_cof="C").iloc[:0])


@pytest.mark.parametrize("bad", [1.9, 5.9, 4.5, float("inf"), float("-inf")])
def test_cof_category_rejects_non_integral_before_truncation(bad):
    # int(1.9) == 1 and int(5.9) == 5 would pass the 1-5 check; int(inf)
    # raises OverflowError, not ValueError.
    with pytest.raises(ValueError, match="consequence category"):
        cof_category(bad)


def test_cof_category_accepts_integral_float_and_numpy():
    assert cof_category(4.0) == (4, "D")
    assert cof_category(np.int32(2)) == (2, "B")


@pytest.mark.parametrize("edges", [(25, 9, 15), (4, 9), (4, 9, 9), (4, float("nan"), 15)])
def test_risk_band_rejects_malformed_edges(edges):
    # (25, 9, 15) would label score 16 LOW.
    with pytest.raises(ValueError, match="risk_band_edges"):
        risk_band(4, 4, RBIParameters(risk_band_edges=edges))


@pytest.mark.parametrize("bad", ["1.0000000000000001", "4.9999999999999999", "5.0000000000000001"])
def test_cof_category_rejects_decimal_fraction_hidden_by_float(bad):
    # float(Decimal("1.0000000000000001")) == 1.0, yet the input is not 1.
    with pytest.raises(ValueError, match="consequence category"):
        cof_category(Decimal(bad))


def test_cof_category_accepts_integral_decimal_and_int64():
    assert cof_category(Decimal("3")) == (3, "C")
    assert cof_category(Decimal("3.000")) == (3, "C")
    assert cof_category(np.int64(5)) == (5, "E")


# --- second reader, round 3 ----------------------------------------------


def test_risk_band_keeps_exact_decimal_edges():
    # 4 x 4 = 16 > 15.9999999999999999 by 1e-16: HIGH. float() rounds the
    # edge to 16.0 and gave MEDIUM-HIGH.
    params = RBIParameters(risk_band_edges=(4, 9, Decimal("15.9999999999999999")))
    assert risk_band(4, 4, params) == (16, "HIGH")
    # 16 <= 16.0000000000000001: MEDIUM-HIGH.
    params = RBIParameters(risk_band_edges=(4, 9, Decimal("16.0000000000000001")))
    assert risk_band(4, 4, params) == (16, "MEDIUM-HIGH")


@pytest.mark.parametrize("bad", [True, np.bool_(True), 1.9, Decimal("1.0000000000000001"),
                                 Decimal("sNaN"), np.array([1])])
@pytest.mark.parametrize("axis", ["pof", "cof"])
def test_matrix_refuses_invalid_category(axis, bad):
    args = {"pof": 3, "cof": 3, axis: bad}
    with pytest.raises(ValueError, match=axis):
        risk_band(**args)


@pytest.mark.parametrize("edges", [b"123", {1, 2, 3}, {4: 0, 9: 0, 15: 0}])
def test_band_edges_require_ordered_numbers(edges):
    # ASCII 49, 50, 51 would put even 5 x 5 = 25 in LOW.
    with pytest.raises(ValueError, match="risk_band_edges"):
        risk_band(5, 5, RBIParameters(risk_band_edges=edges))


def test_decimal_rsf_boundary_governs_interval():
    # 0.99 / 0.90 = 1.10 and (12 - 10) / 0.05 = 40 yr. Both are PoF 1.
    result = screen_component(
        "J", "D", current_mm=12, required_mm=10, corrosion_rate_mm_yr=0.05,
        rsf=0.99, rsf_a=0.90,
    )
    assert (result.risk_score, result.recommended_interval_yr) == (4, 10)
    assert pof_category(rsf=0.945, rsf_a=0.90)[0] == 2  # exactly 1.05
    assert pof_category(rsf=0.944999, rsf_a=0.90)[0] == 3


@pytest.mark.parametrize("inputs", [
    {"remaining_life_yr": float("nan")}, {"remaining_life_yr": -1},
    {"remaining_life_yr": True}, {"remaining_life_yr": float("inf")},
    {"rsf": 1.2, "rsf_a": 0.9}, {"rsf": 1, "rsf_a": 1.1},
    {"remaining_life_yr": 20, "corrosion_rate_mm_yr": False},
])
def test_pof_refuses_invalid_condition(inputs):
    # Level2Engine limits both strength factors to 1. Unbounded life needs zero rate.
    with pytest.raises((TypeError, ValueError)):
        pof_category(**inputs)


@pytest.mark.parametrize("settings", [
    {"life_ratio_edges": ()}, {"life_ratio_edges": (1, 2, 4, 8)},
    {"rsf_margin_edges": (0.9, 1, 1.05, 1.1)}, {"reference_interval_yr": True},
    {"high_corrosion_rate_mm_yr": float("nan")},
    {"band_interval_cap_yr": {"HIGH": 2}},
    {"band_interval_cap_yr": {**PARAMS.band_interval_cap_yr, "LOW": None}},
    {"band_interval_cap_yr": {**PARAMS.band_interval_cap_yr, "HIGH": float("nan")}},
])
def test_bad_policy_cannot_issue_an_interval(settings):
    # (13 - 10) / 0.3 = 10 yr. Default PoF 3 + 1, score 4 * 5, cap 2 yr.
    inputs = dict(current_mm=13, required_mm=10, corrosion_rate_mm_yr=0.3)
    assert screen_component("J", "E", **inputs).recommended_interval_yr == 2
    with pytest.raises((TypeError, ValueError), match=next(iter(settings))):
        screen_component("J", "E", **inputs, params=RBIParameters(**settings))


@pytest.mark.parametrize("cell", [(True, 4), (1.5, 4), (4, True), (4, 1.5)])
def test_matrix_requires_two_whole_categories(cell):
    with pytest.raises((TypeError, ValueError)):
        risk_band(*cell)


@pytest.mark.parametrize("overrides", [
    {"corrosion_rate_in_per_yr": False}, {"rsf": True}, {"t_measured_min_in": True},
    {"remaining_life_yr": True},
    {"decision": {"corrosion_rate_in_per_yr": False}, "remaining_life_yr": float("inf")},
])
def test_ffs_projection_does_not_convert_flags_to_measurements(overrides):
    overrides = overrides.copy()
    rate = overrides.pop("corrosion_rate_in_per_yr", None)
    with pytest.raises((TypeError, ValueError)):
        screen_ffs_result(_ffs_result(**overrides), "D", corrosion_rate_in_per_yr=rate)


def _numeric_register():
    return pd.DataFrame(dict(component=[1], joint_id=[1], measured_avg_wt_mm=[12.0],
                             min_required_wt_mm=[10.0], corrosion_rate_mm_per_year=[0.2]))


def test_numeric_joint_keeps_mapped_consequence():
    # Life = 2 / 0.2 = 10 yr. PoF 3 x E (5) = 15, min(5, 4) = 4 yr.
    row = rbi_rank_register(_numeric_register(), cof_by_joint={"1": "E"}, default_cof="A").iloc[0]
    assert (row.joint_id, row.risk_score, row.recommended_interval_yr) == ("1", 15, 4)


@pytest.mark.parametrize("change", [
    {"corrosion_rate_mm_per_year": False}, {"joint_id": None}, {"joint_id": " "}, {},
])
def test_register_requires_identified_measurements(change):
    frame = _numeric_register()
    with pytest.raises((TypeError, ValueError)):
        rbi_rank_register(frame.assign(**change) if change else frame.iloc[:0], default_cof="A")


def _two_ranks():
    return pd.DataFrame(dict(joint_id=["A", "B"], risk_band=["HIGH", "MEDIUM"],
                             risk_score=["16", "9"], recommended_interval_yr=["2", "10"],
                             pof_category=[4, 3]))


def test_summary_compares_numbers_even_for_csv_text():
    summary = summarize_ranking(_two_ranks())
    assert summary["min_recommended_interval_yr"] == 2
    assert summary["max_risk_score"] == 16


def test_summary_uses_highest_risk_even_after_reordering():
    ranks = _two_ranks().assign(risk_score=[16, 9], recommended_interval_yr=[2, 10])
    assert summarize_ranking(ranks.iloc[::-1])["most_critical"]["joint_id"] == "A"


@pytest.mark.parametrize("change", [
    {"pof_category": [4, None]}, {"pof_category": [4, 2.5]},
    {"risk_score": [16, 26]}, {"recommended_interval_yr": [2, -1]},
    {"recommended_interval_yr": [2, True]},
])
def test_summary_refuses_invalid_counts_or_intervals(change):
    with pytest.raises(ValueError, match="invalid rows"):
        summarize_ranking(_two_ranks().assign(**change))


@pytest.mark.parametrize("base", [True, -1, float("nan")])
def test_invalid_plan_cannot_set_an_interval(base):
    plan = _plan()
    plan.next_inspection_interval_years = base
    with pytest.raises((TypeError, ValueError)):
        recommend_interval("HIGH", plan)


def test_repeated_measurement_column_is_refused():
    # 0.30 mm/yr gives (13 - 10) / 0.3 = 10 yr, score 20 HIGH and 2 yr;
    # keeping the 0.00 copy would give score 5 MEDIUM and 6 yr instead.
    frame = pd.DataFrame(
        [["X", "J", 13.0, 10.0, 0.30, 0.00]],
        columns=["component", "joint_id", "measured_avg_wt_mm", "min_required_wt_mm",
                 "corrosion_rate_mm_per_year", "corrosion_rate_mm_per_year"],
    )
    with pytest.raises(ValueError, match="repeats columns"):
        rbi_rank_register(frame, default_cof="E")
    single = rbi_rank_register(frame.iloc[:, :5], default_cof="E").iloc[0]
    assert (single.risk_score, single.risk_band, single.recommended_interval_yr) == (20, "HIGH", 2)


@pytest.mark.parametrize("interval", [
    pd.to_timedelta([730, 3650], unit="D"), pd.to_datetime(["2026-01-01", "2027-01-01"]),
    pd.Series([pd.Timedelta(days=730), 10], dtype=object), [2 + 0j, 10 + 0j],
])
def test_summary_refuses_temporal_or_complex_intervals(interval):
    with pytest.raises(ValueError):
        summarize_ranking(_two_ranks().assign(recommended_interval_yr=interval))


def test_register_read_as_text_ranks_like_numbers():
    text = pd.read_csv(DATA / "gml_results_register.csv", dtype=str)
    ranked = rbi_rank_register(text, default_cof="C")
    assert len(ranked) == 130
    assert summarize_ranking(ranked)["min_recommended_interval_yr"] == pytest.approx(
        ANCHOR_MIN_INTERVAL_YR, abs=1e-4
    )
    numeric = rbi_rank_register(pd.read_csv(DATA / "gml_results_register.csv"), default_cof="C")
    pd.testing.assert_frame_equal(ranked.drop(columns="scan_location"),
                                  numeric.drop(columns="scan_location"), check_dtype=False)


@pytest.mark.parametrize("rate", [
    "True", "nan", "", " ", "0,2", "1_0", "0x1", None, float("nan"), True, np.bool_(False),
    np.timedelta64(1, "D"), pd.Timedelta(days=1), 0.2 + 0j, "0.2j",
])
def test_register_refuses_flags_gaps_and_malformed_rates(rate):
    frame = _numeric_register().astype(object)
    frame.loc[0, "corrosion_rate_mm_per_year"] = rate
    with pytest.raises((TypeError, ValueError)):
        rbi_rank_register(frame, default_cof="A")


@pytest.mark.parametrize("rate", [np.int32(0), np.float32(0.25), " 0.2 ", "2e-1"])
def test_register_accepts_numpy_and_decimal_text_rates(rate):
    frame = _numeric_register().astype(object)
    frame.loc[0, "corrosion_rate_mm_per_year"] = rate
    row = rbi_rank_register(frame, default_cof="A").iloc[0]
    assert row.corrosion_rate_mm_yr == pytest.approx(float(str(rate).strip()))


@pytest.mark.parametrize("settings", [
    {"rsf": Decimal("0.98999999999999999")},
    {"rsf": 0.99, "params": RBIParameters(
        rsf_margin_edges=(Decimal("1.1000000000000001"), 1.05, 1, 0.9))},
])
def test_strength_margin_just_below_first_edge(settings):
    # Life 40 yr gives 1. Strength below the first edge gives 2 x D = 8.
    result = screen_component("J", "D", current_mm=12, required_mm=10,
                              corrosion_rate_mm_yr=0.05, rsf_a=0.9, **settings)
    assert (result.risk_score, result.recommended_interval_yr) == (8, 6)


def test_strength_outside_unit_interval_before_rounding():
    with pytest.raises(ValueError, match="rsf"):
        pof_category(rsf=Decimal("1.00000000000000001"), rsf_a=0.9)


@pytest.mark.parametrize("current, score, years", [(10.7, 12, 4), (10.699999999999998, 16, 2)])
def test_wall_life_at_and_below_ten_year_edge(current, score, years):
    # (10.700 - 10.000) / 0.07 = 10 yr. PoF 3 x D = 12, min(5, 4) = 4 yr.
    result = screen_component("J", "D", current_mm=current, required_mm=10,
                              corrosion_rate_mm_yr=0.07)
    assert (result.risk_score, result.recommended_interval_yr) == (score, years)


@pytest.mark.parametrize("life, score, years", [(25.4, 12, 4), (25.400000000000002, 8, 6)])
def test_back_calculated_rate_at_and_below_trend_edge(life, score, years):
    # 0.250 in x 25.4 / 25.4 yr = 0.25 mm/yr. Life PoF 2 + 1, times D = 12.
    source = _ffs_result(t_measured_min_in=0.75, t_min_in=0.5, remaining_life_yr=life)
    result = screen_ffs_result(source, "D")
    assert (result.risk_score, result.recommended_interval_yr) == (score, years)


@pytest.mark.parametrize("edges", [{3: 8, 2: 4, 1: 2, 0: 1}, bytes([3, 2, 1, 0])])
def test_probability_edges_cannot_be_keys_or_bytes(edges):
    # Default (13 - 10) / 0.3 = 10 yr, PoF 3 + 1, E gives 20 and 2 yr.
    with pytest.raises(ValueError, match="life_ratio_edges"):
        screen_component("J", "E", current_mm=13, required_mm=10, corrosion_rate_mm_yr=0.3,
                         params=RBIParameters(life_ratio_edges=edges))


@pytest.mark.parametrize("change", [
    {"risk_score": [1, 9]},  # PoF 4 requires a score of 4, 8, 12, 16 or 20.
    {"cof_category": [1, 3]},  # 4 x 1 cannot give the recorded 16.
    {"risk_score": ["16.000000000000001", "9"]},
    {"pof_category": ["4.0000000000000001", "3"]},
    {"recommended_interval_yr": ["-1e-400", "10"]},
])
def test_summary_refuses_impossible_matrix_records(change):
    with pytest.raises(ValueError, match="invalid rows"):
        summarize_ranking(_two_ranks().assign(**change))


def test_register_requires_a_rate_column():
    with pytest.raises(ValueError, match="corrosion_rate_mm_per_year"):
        rbi_rank_register(_numeric_register().drop(columns="corrosion_rate_mm_per_year"),
                          default_cof="D")


def test_summary_requires_unambiguous_columns():
    with pytest.raises(ValueError, match="no rows"):
        summarize_ranking(pd.DataFrame())
    ranks = _two_ranks()
    with pytest.raises(ValueError, match="risk_score"):
        summarize_ranking(pd.concat([ranks, ranks[["risk_score"]]], axis=1))


@pytest.mark.parametrize("rate", ["-1e-400", "1e-400"])
def test_nonzero_register_rate_cannot_establish_unbounded_life(rate):
    with pytest.raises(ValueError, match="corrosion_rate"):
        rbi_rank_register(_numeric_register().assign(corrosion_rate_mm_per_year=rate),
                          default_cof="D")


def test_register_rate_below_trend_threshold():
    # 6.350 mm at just below 0.25 mm/yr gives life >25.4 yr, PoF 2, D, cap 6 yr.
    frame = _numeric_register().assign(measured_avg_wt_mm=16.35,
                                       corrosion_rate_mm_per_year="0.24999999999999999")
    row = rbi_rank_register(frame, default_cof="D").iloc[0]
    assert (row.risk_score, row.recommended_interval_yr) == (8, 6)
