"""
Tests for the weld-fatigue S-N quick-check (DNV-RP-C203), issue #818.

Hand-verified anchors (all in the m=3 region, S > SD, so the single-slope
form  N = a * S^(-m)  applies exactly):

  * Class F in air, log10(a1) = 11.855, m = 3 (DNV-RP-C203 Table 2-1):
        N(90 MPa) = 10^(11.855 - 3*log10(90)) = 982_364 cycles.
  * Two-bin Miner sum at 90 MPa (above) is hand-checked below.
"""

import math

import pandas as pd
import pytest

from digitalmodel.fatigue.weld_fatigue_quickcheck import (
    StressBin,
    weld_fatigue_quickcheck,
    run_from_config,
    result_to_csv,
    result_to_html,
)

LOG_A1_F_AIR = 11.855  # DNV-RP-C203 Table 2-1, class F in air
M = 3.0


def _hand_N(stress: float, log_a: float = LOG_A1_F_AIR, m: float = M) -> float:
    """Allowable cycles in the single-slope region: N = a * S^(-m)."""
    return 10 ** (log_a - m * math.log10(stress))


def test_single_stress_range_N_hand_verified():
    """One 90 MPa bin, class F air: allowable N matches the hand value."""
    res = weld_fatigue_quickcheck(
        [StressBin(90.0, 1.0)],
        weld_class="F",
        environment="air",
        design_life_years=1.0,
        block_years=1.0,
    )
    n_engine = float(res.bins["allowable_cycles"].iloc[0])
    assert n_engine == pytest.approx(982_364.07, rel=1e-5)
    assert n_engine == pytest.approx(_hand_N(90.0), rel=1e-9)


def test_clearly_safe_case_damage_far_below_one():
    """Tiny applied cycles at a low stress -> damage << 1, PASS."""
    res = weld_fatigue_quickcheck(
        [StressBin(50.0, 1.0e3)],
        weld_class="D",
        environment="air",
        design_life_years=25.0,
        block_years=1.0,
    )
    assert res.passed
    assert res.total_damage < 1e-2
    assert res.life_factor > 100.0


def test_failing_case_damage_above_one():
    """Heavy high-stress loading -> damage > 1, FAIL."""
    res = weld_fatigue_quickcheck(
        [StressBin(150.0, 5.0e5)],
        weld_class="G",
        environment="seawater_cp",
        design_life_years=25.0,
        block_years=1.0,
    )
    assert not res.passed
    assert res.pass_fail == "FAIL"
    assert res.total_damage > 1.0


def test_two_bin_histogram_miner_sum_hand_verified():
    """Two bins (both above SD, m=3) -> Miner sum matches hand calc.

    Bins: 120 MPa x 4e4, 90 MPa x 2e5, class F air, 1-yr block & life.
        N(120) = a*120^-3,  N(90) = a*90^-3.
        D = 4e4/N(120) + 2e5/N(90).
    """
    res = weld_fatigue_quickcheck(
        [StressBin(120.0, 4.0e4), StressBin(90.0, 2.0e5)],
        weld_class="F",
        environment="air",
        design_life_years=1.0,
        block_years=1.0,
    )
    n120 = _hand_N(120.0)
    n90 = _hand_N(90.0)
    expected = 4.0e4 / n120 + 2.0e5 / n90
    assert res.total_damage == pytest.approx(expected, rel=1e-9)
    # sanity: the per-bin damages add up to the total.
    assert res.bins["damage"].sum() == pytest.approx(res.total_damage, rel=1e-12)


def test_design_life_extrapolation_scales_linearly():
    """Damage over the design life = block damage * (life/block)."""
    bins = [StressBin(80.0, 1.0e5)]
    one_yr = weld_fatigue_quickcheck(
        bins, weld_class="F", design_life_years=1.0, block_years=1.0
    )
    twenty_five = weld_fatigue_quickcheck(
        bins, weld_class="F", design_life_years=25.0, block_years=1.0
    )
    assert twenty_five.total_damage == pytest.approx(
        25.0 * one_yr.total_damage, rel=1e-12
    )


def test_thickness_correction_applied_above_t_ref():
    """t > t_ref increases applied stress by (t/t_ref)^k -> more damage."""
    bins = [StressBin(100.0, 1.0e5)]
    thin = weld_fatigue_quickcheck(
        bins, weld_class="F", design_life_years=1.0, thickness_mm=25.0
    )
    thick = weld_fatigue_quickcheck(
        bins, weld_class="F", design_life_years=1.0, thickness_mm=40.0
    )
    factor = (40.0 / 25.0) ** 0.25  # class F exponent k=0.25
    assert thick.bins["applied_stress_range"].iloc[0] == pytest.approx(
        100.0 * factor, rel=1e-9
    )
    # damage scales with S^m=3 for a fixed N region: ~factor^3 heavier.
    assert thick.total_damage == pytest.approx(
        thin.total_damage * factor ** 3, rel=1e-6
    )


def test_thickness_no_correction_below_t_ref():
    """t <= t_ref -> no correction (factor capped at 1.0)."""
    bins = [StressBin(100.0, 1.0e5)]
    res = weld_fatigue_quickcheck(
        bins, weld_class="F", design_life_years=1.0, thickness_mm=20.0
    )
    assert res.bins["applied_stress_range"].iloc[0] == pytest.approx(100.0)


def test_dataframe_histogram_input():
    """A DataFrame histogram is accepted and matches the StressBin form."""
    hist = pd.DataFrame({"stress_range": [90.0], "cycles": [1.0e5]})
    via_df = weld_fatigue_quickcheck(hist, weld_class="F", design_life_years=1.0)
    via_bins = weld_fatigue_quickcheck(
        [StressBin(90.0, 1.0e5)], weld_class="F", design_life_years=1.0
    )
    assert via_df.total_damage == pytest.approx(via_bins.total_damage, rel=1e-12)


def test_run_from_config_and_artifacts():
    """The YAML-style config path runs and emits non-empty CSV/HTML."""
    config = {
        "weld_fatigue": {
            "weld_class": "F",
            "environment": "seawater_cp",
            "thickness_mm": 40.0,
            "design_life_years": 25.0,
            "block_years": 1.0,
            "histogram": [
                {"stress_range": 28.0, "cycles": 1.0e5},
                {"stress_range": 16.0, "cycles": 1.0e6},
            ],
        }
    }
    res = run_from_config(config)
    assert res.passed
    csv = result_to_csv(res)
    assert "allowable_cycles" in csv and "damage" in csv
    html = result_to_html(res)
    assert "PASS" in html and "DNV-RP-C203" in html


def test_input_validation():
    with pytest.raises(ValueError):
        weld_fatigue_quickcheck([], weld_class="F")
    with pytest.raises(ValueError):
        weld_fatigue_quickcheck([StressBin(-5.0, 1.0)], weld_class="F")
    with pytest.raises(ValueError):
        weld_fatigue_quickcheck(
            [StressBin(90.0, 1.0)], weld_class="F", design_life_years=0.0
        )


@pytest.mark.parametrize(
    ("weld_class", "k"),
    [
        ("B1", 0.0),
        ("B2", 0.0),
        ("C", 0.15),
        ("C1", 0.15),
        ("C2", 0.15),
        ("D", 0.20),
        ("E", 0.20),
        ("F", 0.25),
        ("W3", 0.25),
    ],
)
def test_thickness_exponent_per_class_matches_table_2_1(weld_class, k):
    """#2165: k per class from DNV-RP-C203 (2011) Table 2-1. E was 0.25
    (table: 0.20); B1-C2 fell back to 0.25 (table: 0 / 0.15).

    E at 40 mm: factor = (40 / 25)^0.20 = 1.0986 (was (40 / 25)^0.25 = 1.1247).
    """
    res = weld_fatigue_quickcheck(
        [StressBin(100.0, 1.0e5)],
        weld_class=weld_class,
        design_life_years=1.0,
        thickness_mm=40.0,
    )
    assert res.thickness_exponent == pytest.approx(k)
    assert res.bins["applied_stress_range"].iloc[0] == pytest.approx(
        100.0 * (40.0 / 25.0) ** k, rel=1e-9
    )


def test_class_d_air_above_knee_is_the_table_value():
    """Class D in air at 100 MPa, above the knee (52.6 MPa), #5433.

    DNV-RP-C203 (2011) Table 2-1: log a1 = 12.164, m1 = 3.
    N = 10^(12.164 - 3 log10(100)) = 10^6.164 = 1_458_814 cycles. The one-knee
    pyLife curve gives 0.1534 % fewer; the quick-check uses the table.
    """
    res = weld_fatigue_quickcheck(
        [StressBin(100.0, 1.0)], weld_class="D", environment="air",
        design_life_years=1.0, block_years=1.0,
    )
    n_engine = float(res.bins["allowable_cycles"].iloc[0])
    assert n_engine == pytest.approx(1_458_814.26, rel=1e-9)


def test_class_d_seawater_cp_below_knee_is_the_table_value():
    """Class D, seawater with CP, at 60 MPa, below the knee, #5433.

    Knee stress 10^((11.764 - 6)/3) = 83.432 MPa. Table 2-2 second segment:
    log a2 = 15.606, m2 = 5, N = 10^(15.606 - 5 log10(60)) = 5_190_913 cycles.
    A knee anchored at (83.432 MPa, 1e6) gave 5.199e6, 0.1536 % longer.
    """
    res = weld_fatigue_quickcheck(
        [StressBin(60.0, 1.0)], weld_class="D", environment="seawater_cp",
        design_life_years=1.0, block_years=1.0,
    )
    n_engine = float(res.bins["allowable_cycles"].iloc[0])
    assert n_engine == pytest.approx(5_190_912.98, rel=1e-9)


def test_low_cycle_guard_only_for_occupied_bins():
    """MCP sn_fatigue_life screen on DNV-RP-C203 Table 2-1, N >= 10,000."""
    weld_fatigue_quickcheck([StressBin(400, 0), StressBin(90, 10)], "G")
    with pytest.raises(ValueError, match="low-cycle"):
        weld_fatigue_quickcheck([StressBin(400, 10)], "G")


def test_low_cycle_check_uses_corrected_stress():
    """C203 Table 2-1, class F. The MCP 10,000-cycle floor applies after correction."""
    hist = [StressBin(390, 1)]
    assert weld_fatigue_quickcheck(hist, "F").bins.iloc[0].allowable_cycles > 10_000
    with pytest.raises(ValueError, match="low-cycle"):
        weld_fatigue_quickcheck(hist, "F", thickness_mm=50)


# --- c124 audit: non-finite inputs gave a false PASS -------------------------

@pytest.mark.parametrize("kw", [
    {"thickness_mm": float("nan")},
    {"thickness_mm": float("inf")},
    {"thickness_mm": -40.0},
    {"t_ref_mm": float("inf")},
    {"t_ref_mm": 0.0},
    {"block_years": float("inf")},
    {"design_life_years": float("nan")},
    {"allowable_damage": float("inf")},
    {"allowable_damage": float("nan")},
    {"allowable_damage": 0.0},
    {"thickness_exponent": float("nan")},
    {"block_years": True},
])
def test_non_finite_or_invalid_inputs_are_refused(kw):
    with pytest.raises((ValueError, TypeError)):
        weld_fatigue_quickcheck([StressBin(40.0, 6e5)], "D", **kw)


def test_thickness_penalty_still_fails_the_thick_weld():
    """Class D in air, 40 MPa x 6e5 cycles a year, t = 100 mm, 25 years.

    Hand check: (100/25)**0.20 = 1.3195, S = 52.78 MPa, N = 10**12.164 / S**3
    = 9.92e6 (below 1e7, so m = 3 applies), D = 25 x 6e5 / 9.92e6 = 1.512.
    """
    result = weld_fatigue_quickcheck([StressBin(40.0, 6e5)], "D", thickness_mm=100.0)
    assert result.total_damage == pytest.approx(1.5118, abs=5e-4)
    assert result.pass_fail == "FAIL"


# --- #6186: below 1e5 allowable cycles the low-cycle cap is not applied -------

_CAP_NOTE = "fewer than 1e5 allowable cycles"
_CROSS_NOTE = "free corrosion can give more life than CP or air"


def _notes(res):
    return " ".join(res.notes)


@pytest.mark.parametrize("environment, n_expected", [
    ("air", 20_749.17), ("seawater_cp", 13_091.84), ("free_corrosion", 21_677.07),
])
def test_b1_below_1e5_cycles_notes_the_uncapped_curve(environment, n_expected):
    """#6186 example: B1, 501.187 MPa, t = 25 mm, one bin.

    DNV-RP-C203 (2011) Tables 2-1 to 2-3: B1 air log a1 15.117, m 4; CP
    14.917, m 4; free corrosion 12.436, m 3. N is unchanged; the result now
    says the Sec. 2.4.4 low-cycle cap is not applied, as the MCP tool does.
    """
    res = weld_fatigue_quickcheck(
        [StressBin(501.187, 1.0)], "B1", environment=environment,
        thickness_mm=25.0, design_life_years=1.0,
    )
    assert float(res.bins["allowable_cycles"].iloc[0]) == pytest.approx(n_expected, rel=1e-6)
    assert _CAP_NOTE in _notes(res)
    assert (_CROSS_NOTE in _notes(res)) == (environment == "free_corrosion")


def test_b2_free_corrosion_below_1e5_notes_the_crossing():
    """B2 free corrosion at 469.08 MPa, where FC/CP is 1.771 (#6186 Table 1)."""
    res = weld_fatigue_quickcheck(
        [StressBin(469.08, 1.0)], "b2", environment="free_corrosion",
        design_life_years=1.0,
    )
    assert float(res.bins["allowable_cycles"].iloc[0]) < 1e5
    assert _CAP_NOTE in _notes(res) and _CROSS_NOTE in _notes(res)


def test_other_class_free_corrosion_below_1e5_has_no_crossing_note():
    """Class D has m = 3 in every environment, so its curves do not cross."""
    res = weld_fatigue_quickcheck(
        [StressBin(200.0, 1.0)], "D", environment="free_corrosion",
        design_life_years=1.0,
    )
    assert float(res.bins["allowable_cycles"].iloc[0]) < 1e5
    assert _CAP_NOTE in _notes(res)
    assert _CROSS_NOTE not in _notes(res)


def test_no_cap_note_at_or_above_1e5_or_for_empty_bins():
    """F in air: 90 MPa gives 982,364 cycles; a zero-cycle 300 MPa bin is ignored."""
    res = weld_fatigue_quickcheck(
        [StressBin(300.0, 0.0), StressBin(90.0, 10.0)], "F", design_life_years=1.0,
    )
    assert float(res.bins["allowable_cycles"].iloc[0]) < 1e5
    assert _CAP_NOTE not in _notes(res)


def test_cap_note_with_numpy_int32_dataframe():
    """int32 columns: F in air, 300 MPa gives 26,524 cycles, below 1e5."""
    import numpy as np

    hist = pd.DataFrame({
        "stress_range": np.array([300, 90], dtype=np.int32),
        "cycles": np.array([5, 1000], dtype=np.int32),
    })
    res = weld_fatigue_quickcheck(hist, "F", design_life_years=1.0)
    assert float(res.bins["allowable_cycles"].iloc[0]) == pytest.approx(26_523.83, rel=1e-6)
    assert _CAP_NOTE in _notes(res)


@pytest.mark.parametrize("hist", [
    pd.DataFrame({"stress_range": [float("nan")], "cycles": [1.0]}),
    pd.DataFrame({"stress_range": [400.0]}),
])
def test_nan_or_missing_column_is_refused_not_noted(hist):
    with pytest.raises(ValueError):
        weld_fatigue_quickcheck(hist, "B1", environment="free_corrosion")
