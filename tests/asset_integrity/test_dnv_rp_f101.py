# ABOUTME: Tests for DNV-RP-F101 corroded-pipe remaining-strength module —
# ABOUTME: hand-calc golden, monotonicity, intact limit, B31G sanity, interaction, validation.
import math
import warnings

import pytest

from digitalmodel.asset_integrity.corroded_pipe import modified_b31g
from digitalmodel.asset_integrity.dnv_rp_f101 import (
    SMTS_PSI,
    dnv_f101_interacting,
    dnv_f101_psf,
    dnv_f101_single_defect,
    epsilon_d_fractile,
    gamma_d_factor,
    gamma_m_factor,
    length_correction_factor,
)

# Reference geometry / material for the hand-calc golden.
D, T, DEPTH, LEN = 30.0, 0.375, 0.15, 8.0
SMTS = 66_700.0  # API 5L X52
# The former silent defaults of dnv_f101_psf, now stated (#5204).
PSF_2015 = {
    "edition": "2015", "safety_class": "very high",
    "measurement_method": "absolute", "std_rel_depth": 0.08,
}


def test_hand_calc_golden():
    """Single-defect capacity matches an independent hand calculation."""
    Q = math.sqrt(1.0 + 0.31 * (LEN / math.sqrt(D * T)) ** 2)
    dt = DEPTH / T  # 0.4
    p_cap = 2.0 * T * SMTS / (D - T) * (1.0 - dt) / (1.0 - dt / Q)
    # Frozen golden numbers:
    assert Q == pytest.approx(1.6623945246407532, rel=1e-12)
    assert dt == pytest.approx(0.4, rel=1e-12)
    assert p_cap == pytest.approx(1334.1940092246919, rel=1e-12)

    res = dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS)
    assert res.Q == pytest.approx(Q, rel=1e-12)
    assert res.d_over_t == pytest.approx(0.4, rel=1e-12)
    assert res.capacity_pressure_psi == pytest.approx(1334.1940092246919, rel=1e-12)
    # Default Part B F = F1 x F2 = 0.9 x 0.72 (#5154).
    assert res.allowable_pressure_psi == pytest.approx(
        0.9 * 0.72 * 1334.1940092246919, rel=1e-12
    )
    assert res.method == "DNV-F101-AS"


def test_smts_table_x52():
    assert SMTS_PSI["X52"] == 66_700.0
    assert SMTS_PSI["X70"] == 82_700.0


def test_deeper_defect_lowers_capacity():
    base = dnv_f101_single_defect(D, T, 0.10, LEN, SMTS).capacity_pressure_psi
    for d in (0.15, 0.20, 0.25, 0.30):
        deeper = dnv_f101_single_defect(D, T, d, LEN, SMTS).capacity_pressure_psi
        assert deeper < base
        base = deeper


def test_longer_defect_lowers_capacity():
    base = dnv_f101_single_defect(D, T, DEPTH, 2.0, SMTS).capacity_pressure_psi
    for L in (4.0, 8.0, 16.0, 32.0):
        longer = dnv_f101_single_defect(D, T, DEPTH, L, SMTS).capacity_pressure_psi
        assert longer < base
        base = longer


def test_zero_defect_gives_intact_capacity():
    res = dnv_f101_single_defect(D, T, 0.0, LEN, SMTS)
    intact = 2.0 * T * SMTS / (D - T)
    assert res.d_over_t == pytest.approx(0.0)
    assert res.capacity_pressure_psi == pytest.approx(intact, rel=1e-12)
    assert res.intact_pressure_psi == pytest.approx(intact, rel=1e-12)


def test_q_increases_with_length():
    q_short = length_correction_factor(D, T, 2.0)
    q_long = length_correction_factor(D, T, 20.0)
    assert q_long > q_short > 1.0


def test_usage_factor_scales_allowable_linearly():
    cap = dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS).capacity_pressure_psi
    for f in (0.50, 0.72, 0.90):
        res = dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS, usage_factor=f)
        assert res.allowable_pressure_psi == pytest.approx(f * cap, rel=1e-12)


def test_maop_acceptance_flag():
    res = dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS, maop_psi=500.0)
    assert res.acceptable is True
    res2 = dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS, maop_psi=5000.0)
    assert res2.acceptable is False


def test_cross_method_sanity_vs_b31g():
    """DNV (uses SMTS) capacity exceeds Modified B31G failure pressure (uses SMYS)."""
    smys = 52_000.0  # X52 SMYS for B31G
    dnv = dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS)
    b31 = modified_b31g(D, T, DEPTH, LEN, smys)
    assert math.isfinite(dnv.capacity_pressure_psi) and dnv.capacity_pressure_psi > 0
    assert math.isfinite(b31.failure_pressure_psi) and b31.failure_pressure_psi > 0
    assert dnv.capacity_pressure_psi > b31.failure_pressure_psi
    # Broadly comparable, within a factor of a few.
    assert dnv.capacity_pressure_psi < 5.0 * b31.failure_pressure_psi


def test_psf_format_more_conservative_than_intact():
    res = dnv_f101_psf(D, T, DEPTH, LEN, SMTS, **PSF_2015)
    assert res.method == "DNV-F101-PSF"
    # PSF allowable is reduced by gamma_m and depth tolerance -> below mean capacity.
    assert 0.0 < res.allowable_pressure_psi < res.capacity_pressure_psi
    assert res.details["d_over_t_star"] > res.d_over_t  # tolerance added


def test_psf_factor_overrides():
    lenient = dnv_f101_psf(D, T, DEPTH, LEN, SMTS, **{**PSF_2015, "gamma_m": 0.90, "std_rel_depth": 0.0})
    strict = dnv_f101_psf(D, T, DEPTH, LEN, SMTS, **{**PSF_2015, "gamma_m": 0.70, "std_rel_depth": 0.15})
    assert lenient.allowable_pressure_psi > strict.allowable_pressure_psi


def test_interacting_defects_le_worst_single():
    """Two close defects merge into a worse composite than either alone."""
    # Gap between the two defects well below 2*sqrt(D*t) ~ 6.7 in.
    defects = [(0.0, 4.0, 0.15), (5.0, 4.0, 0.15)]
    inter = dnv_f101_interacting(D, T, defects, SMTS)
    worst_single = min(
        dnv_f101_single_defect(D, T, 0.15, 4.0, SMTS).capacity_pressure_psi,
        dnv_f101_single_defect(D, T, 0.15, 4.0, SMTS).capacity_pressure_psi,
    )
    assert inter.capacity_pressure_psi <= worst_single
    assert inter.details["governing_kind"] == "composite"


def test_far_apart_defects_do_not_interact():
    """Defects spaced beyond the interaction limit are governed by a single defect."""
    # Gap = 20 in >> 2*sqrt(D*t) ~ 6.7 in.
    defects = [(0.0, 4.0, 0.20), (24.0, 4.0, 0.15)]
    inter = dnv_f101_interacting(D, T, defects, SMTS)
    deepest_single = dnv_f101_single_defect(D, T, 0.20, 4.0, SMTS).capacity_pressure_psi
    assert inter.capacity_pressure_psi == pytest.approx(deepest_single, rel=1e-12)
    assert inter.details["governing_kind"] == "single"


# ---------------------------------------------------------------------------
# DNV-RP-F101 Part-A PSF tables (finding #6) — Table 3-2 / 3-7 / 3-8
# ---------------------------------------------------------------------------
def test_gamma_m_table_values():
    """gamma_m by safety class and sizing method (DNV-RP-F101 Table 3-2)."""
    # relative (e.g. MFL)
    assert gamma_m_factor("low", "relative", edition="2015") == pytest.approx(0.90)
    assert gamma_m_factor("medium", "relative", edition="2015") == pytest.approx(0.85)
    assert gamma_m_factor("high", "relative", edition="2015") == pytest.approx(0.80)
    assert gamma_m_factor("very high", "relative", edition="2015") == pytest.approx(0.76)
    # absolute (e.g. UT)
    assert gamma_m_factor("low", "absolute", edition="2015") == pytest.approx(0.94)
    assert gamma_m_factor("medium", "absolute", edition="2015") == pytest.approx(0.88)
    assert gamma_m_factor("high", "absolute", edition="2015") == pytest.approx(0.82)
    assert gamma_m_factor("very high", "absolute", edition="2015") == pytest.approx(0.77)
    # 'normal' is an October 2010 class, not a 2015 one (#5154)
    with pytest.raises(ValueError, match="2015 edition"):
        gamma_m_factor("normal", "absolute", edition="2015")


def test_gamma_m_invalid_inputs():
    with pytest.raises(ValueError):
        gamma_m_factor("extreme", "relative", edition="2015")
    with pytest.raises(ValueError):
        gamma_m_factor("high", "scanned", edition="2015")


def test_epsilon_d_fractile_self_consistency():
    """epsilon_d ~ 0, 1.0, 2.0 at StD[d/t] = 0.04, 0.08, 0.16 (legacy 1.0 == 0.08)."""
    assert epsilon_d_fractile(0.0) == pytest.approx(0.0)
    assert epsilon_d_fractile(0.04) == pytest.approx(0.0, abs=5e-3)
    assert epsilon_d_fractile(0.08) == pytest.approx(1.0, abs=5e-3)
    assert epsilon_d_fractile(0.16) == pytest.approx(2.0, abs=5e-3)
    # above the calibrated range it is clamped at the 0.16 value
    assert epsilon_d_fractile(0.25) == pytest.approx(epsilon_d_fractile(0.16))


def test_gamma_d_table_values_and_monotonicity():
    """gamma_d rises with StD and with safety class (Table 3-7 points)."""
    assert gamma_d_factor(0.0, "medium", edition="2015") == pytest.approx(1.0)
    # Table 3-7 column at StD = 0.08:
    assert gamma_d_factor(0.08, "low", edition="2015") == pytest.approx(1.20)
    assert gamma_d_factor(0.08, "medium", edition="2015") == pytest.approx(1.27904, abs=1e-5)
    assert gamma_d_factor(0.08, "high", edition="2015") == pytest.approx(1.31776, abs=1e-5)
    assert gamma_d_factor(0.08, "very high", edition="2015") == pytest.approx(1.43488, abs=1e-5)
    # Very-High at StD = 0.16 matches the table point 1.84
    assert gamma_d_factor(0.16, "very high", edition="2015") == pytest.approx(1.84352, abs=1e-5)
    # higher safety class -> larger gamma_d (more conservative)
    assert (
        gamma_d_factor(0.08, "low", edition="2015")
        < gamma_d_factor(0.08, "medium", edition="2015")
        < gamma_d_factor(0.08, "high", edition="2015")
        < gamma_d_factor(0.08, "very high", edition="2015")
    )
    # monotone in StD
    assert gamma_d_factor(0.04, "medium", edition="2015") < gamma_d_factor(0.12, "medium", edition="2015")
    # clamped above 0.16
    assert gamma_d_factor(0.30, "very high", edition="2015") == pytest.approx(
        gamma_d_factor(0.16, "very high", edition="2015")
    )


def test_psf_2015_very_high_golden():
    """PSF for Very-High/absolute/StD=0.08 reproduces gamma_m=0.77 and the
    tabulated gamma_d/epsilon_d.  Behaviour change vs the old scalar defaults
    (gamma_d 1.0 -> 1.43488): allowable 950.59 -> 690.45 psi (more conservative);
    0.77 is the Very-High/absolute entry of Table 3-2, not Normal."""
    res = dnv_f101_psf(D, T, DEPTH, LEN, SMTS, **PSF_2015)
    assert res.details["gamma_m"] == pytest.approx(0.77)
    assert res.details["gamma_d"] == pytest.approx(1.43488, abs=1e-5)
    assert res.details["epsilon_d"] == pytest.approx(1.00312, abs=1e-5)
    assert res.details["safety_class"] == "very high"
    assert res.details["measurement_method"] == "absolute"
    # frozen NEW golden (Very-High tabulated gamma_d):
    assert res.allowable_pressure_psi == pytest.approx(690.4456312148728, rel=1e-10)
    # OLD scalar-default value, for the record (no longer produced):
    assert res.allowable_pressure_psi < 950.5927483767431


def test_psf_higher_safety_class_more_conservative():
    low = dnv_f101_psf(
        D, T, DEPTH, LEN, SMTS, **{**PSF_2015, "safety_class": "low"}
    )
    medium = dnv_f101_psf(
        D, T, DEPTH, LEN, SMTS, **{**PSF_2015, "safety_class": "medium"}
    )
    high = dnv_f101_psf(
        D, T, DEPTH, LEN, SMTS, **{**PSF_2015, "safety_class": "high"}
    )
    vhigh = dnv_f101_psf(
        D, T, DEPTH, LEN, SMTS, **{**PSF_2015, "safety_class": "very high"}
    )
    assert (
        vhigh.allowable_pressure_psi
        < high.allowable_pressure_psi
        < medium.allowable_pressure_psi
        < low.allowable_pressure_psi
    )


def test_psf_relative_vs_absolute_sizing():
    rel = dnv_f101_psf(
        D, T, DEPTH, LEN, SMTS,
        **{**PSF_2015, "safety_class": "high", "measurement_method": "relative"},
    )
    ab = dnv_f101_psf(
        D, T, DEPTH, LEN, SMTS,
        **{**PSF_2015, "safety_class": "high", "measurement_method": "absolute"},
    )
    assert rel.details["gamma_m"] == pytest.approx(0.80)
    assert ab.details["gamma_m"] == pytest.approx(0.82)
    assert rel.allowable_pressure_psi < ab.allowable_pressure_psi


def test_psf_explicit_overrides_bypass_tables():
    res = dnv_f101_psf(
        D,
        T,
        DEPTH,
        LEN,
        SMTS,
        gamma_m=0.90,
        gamma_d=1.0,
        epsilon_d=1.0,
        std_rel_depth=0.08,
    )
    assert res.details["gamma_m"] == pytest.approx(0.90)
    assert res.details["gamma_d"] == pytest.approx(1.0)


def test_psf_std_out_of_range_flag():
    res = dnv_f101_psf(D, T, DEPTH, LEN, SMTS, **{**PSF_2015, "std_rel_depth": 0.25})
    assert res.details["within_applicability"] is False
    assert "StD" in res.details["applicability_note"]


def test_psf_deep_defect_applicability_flag():
    # d/t = 0.32/0.375 = 0.853 > 0.85
    res = dnv_f101_psf(D, T, 0.32, LEN, SMTS, **PSF_2015)
    assert res.details["within_applicability"] is False
    assert "0.85" in res.details["applicability_note"]


# ---------------------------------------------------------------------------
# Interacting-defect area-averaged combined depth (finding #1)
# DNV-RP-F101 Sec. 3.8.2: d_comb = sum(d_i*l_i) / L_comb, L_comb = TOTAL span
# including inter-defect gaps (gaps dilute the average depth).
# ---------------------------------------------------------------------------
def test_interacting_area_averaged_two_defects_golden():
    """Unequal-depth colony: combined depth = area / TOTAL combined length.

    defects [(0,4,0.20),(5,4,0.10)] (gap 1 in < 6.7 in -> interact):
      d_comb = (0.20*4 + 0.10*4) / 9 = 1.2/9 = 0.13333 in, L_comb = 9 in
      OLD (max depth 0.20, L=9) -> governing 1120.40 psi
      NEW (area-avg depth 0.1333) -> governing 1356.49 psi
    """
    defects = [(0.0, 4.0, 0.20), (5.0, 4.0, 0.10)]
    inter = dnv_f101_interacting(D, T, defects, SMTS)
    assert inter.details["governing_kind"] == "composite"
    assert inter.details["comp_depth_in"] == pytest.approx(1.2 / 9.0, rel=1e-12)
    assert inter.details["comp_length_in"] == pytest.approx(9.0, rel=1e-12)
    assert inter.capacity_pressure_psi == pytest.approx(1356.4947867240112, rel=1e-10)
    # strictly less conservative than the old max-depth grouping (1120.40 psi)
    old_max_depth = dnv_f101_single_defect(D, T, 0.20, 9.0, SMTS).capacity_pressure_psi
    assert old_max_depth == pytest.approx(1120.3969410105603, rel=1e-10)
    assert inter.capacity_pressure_psi > old_max_depth


def test_interacting_three_defect_colony_golden():
    """Three interacting defects, area-averaged combined depth.

    defects [(0,4,0.30),(5,4,0.20),(10,4,0.25)] all interact (gaps 1 in):
      governing composite (0..2): area = (0.30+0.20+0.25)*4 = 3.0,
      L_comb = 14 in -> d_comb = 3.0/14 = 0.21429 in -> 934.83 psi.
    """
    defects = [(0.0, 4.0, 0.30), (5.0, 4.0, 0.20), (10.0, 4.0, 0.25)]
    inter = dnv_f101_interacting(D, T, defects, SMTS)
    assert inter.details["governing_kind"] == "composite"
    assert inter.details["governing_members"] == [0, 1, 2]
    assert inter.details["comp_depth_in"] == pytest.approx(3.0 / 14.0, rel=1e-12)
    assert inter.details["comp_length_in"] == pytest.approx(14.0, rel=1e-12)
    assert inter.capacity_pressure_psi == pytest.approx(934.8311372034209, rel=1e-10)


def test_interacting_total_length_denominator_not_member_length():
    """Regression: the denominator is the TOTAL span (incl. gaps), not the sum
    of member defect lengths.  For [(0,4,0.20),(5,4,0.10)] the two differ:
    area/9 (correct) = 0.1333 vs area/8 (wrong) = 0.15."""
    inter = dnv_f101_interacting(D, T, [(0.0, 4.0, 0.20), (5.0, 4.0, 0.10)], SMTS)
    # correct DNV denominator -> 0.1333, NOT the member-length 0.15
    assert inter.details["comp_depth_in"] == pytest.approx(1.2 / 9.0, rel=1e-12)
    assert inter.details["comp_depth_in"] != pytest.approx(0.15, rel=1e-6)


def test_interacting_equal_depth_touching_reduces_to_max():
    """Equal-depth members reduce to the max depth ONLY when touching (gap=0)."""
    # touching: gap = 0 -> L_comb = 8 = sum of lengths -> d_comb = max = 0.15
    touching = dnv_f101_interacting(D, T, [(0.0, 4.0, 0.15), (4.0, 4.0, 0.15)], SMTS)
    assert touching.details["comp_depth_in"] == pytest.approx(0.15, rel=1e-12)
    assert touching.details["comp_length_in"] == pytest.approx(8.0, rel=1e-12)
    # equal-depth single (0.15, 8.0) == hand-calc golden capacity 1334.19
    assert touching.capacity_pressure_psi == pytest.approx(
        1334.1940092246919, rel=1e-10
    )


def test_interacting_equal_depth_with_gap_dilutes():
    """A non-zero gap dilutes even equal-depth members below the member depth."""
    gapped = dnv_f101_interacting(D, T, [(0.0, 4.0, 0.15), (5.0, 4.0, 0.15)], SMTS)
    # 0.15*8 / 9 = 0.13333 < 0.15
    assert gapped.details["comp_depth_in"] == pytest.approx(0.15 * 8 / 9, rel=1e-12)
    assert gapped.details["comp_depth_in"] < 0.15


def test_interacting_default_has_no_deprecation_warning():
    with warnings.catch_warnings():
        warnings.simplefilter("error", DeprecationWarning)
        result = dnv_f101_interacting(
            D, T, [(0.0, 4.0, 0.20), (5.0, 4.0, 0.10)], SMTS
        )
    assert result.details["usage_factor"] == pytest.approx(0.648)


@pytest.mark.parametrize("usage_factor", [0.72, 0.60])
def test_interacting_explicit_usage_factor_warns(usage_factor):
    with pytest.warns(DeprecationWarning, match="usage_factor is a deprecated"):
        result = dnv_f101_interacting(
            D,
            T,
            [(0.0, 4.0, 0.20), (5.0, 4.0, 0.10)],
            SMTS,
            usage_factor=usage_factor,
        )
    assert result.details["usage_factor"] == usage_factor
    assert result.allowable_pressure_psi == pytest.approx(
        usage_factor * result.capacity_pressure_psi, rel=1e-12
    )


def test_interacting_default_applies_f1_times_f2():
    """The colony default is Part B F1 x F2 = 0.9 x 0.72 (#5154)."""
    defects = [(0.0, 4.0, 0.20), (5.0, 4.0, 0.10)]
    default = dnv_f101_interacting(D, T, defects, SMTS, maop_psi=900.0)
    with pytest.warns(DeprecationWarning, match="usage_factor is a deprecated"):
        explicit = dnv_f101_interacting(
            D, T, defects, SMTS, maop_psi=900.0, usage_factor=0.648
        )
    assert default.allowable_pressure_psi == pytest.approx(
        explicit.allowable_pressure_psi, rel=1e-12
    )
    assert default.details["usage_factor"] == pytest.approx(0.648)
    assert default.allowable_pressure_psi == pytest.approx(
        0.648 * 1356.4947867240112, rel=1e-10
    )


def test_interacting_applicability_flag_surfaced():
    inter = dnv_f101_interacting(D, T, [(0.0, 4.0, 0.20), (5.0, 4.0, 0.10)], SMTS)
    assert inter.details["within_applicability"] is True


def test_input_validation():
    with pytest.raises(ValueError):
        dnv_f101_single_defect(30.0, 0.375, 0.5, 8.0, SMTS)  # d > t
    with pytest.raises(ValueError):
        dnv_f101_single_defect(0.375, 30.0, 0.15, 8.0, SMTS)  # t > D
    with pytest.raises(ValueError):
        dnv_f101_single_defect(30.0, 0.375, -0.1, 8.0, SMTS)  # d < 0
    with pytest.raises(ValueError):
        dnv_f101_single_defect(30.0, 0.375, 0.15, -1.0, SMTS)  # L < 0
    with pytest.raises(ValueError):
        dnv_f101_interacting(30.0, 0.375, [], SMTS)  # empty colony


def test_part_b_explicit_factors_and_legacy_validation_record():
    """The committed reference capacity and legacy total-F pressure stay fixed."""
    legacy = dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS, usage_factor=0.72)
    assert legacy.Q == pytest.approx(1.6623945246407532, rel=1e-12)
    assert legacy.capacity_pressure_psi == pytest.approx(1334.1940092246919, rel=1e-12)
    assert legacy.allowable_pressure_psi == pytest.approx(960.6196866417781, rel=1e-12)
    part_b = dnv_f101_single_defect(
        D, T, DEPTH, LEN, SMTS, modelling_factor=0.9, operational_usage_factor=0.72
    )
    assert part_b.allowable_pressure_psi == pytest.approx(
        0.9 * 0.72 * legacy.capacity_pressure_psi, rel=1e-12
    )
    assert part_b.details["total_usage_factor"] == pytest.approx(0.648)
    assert part_b.details["modelling_factor"] == 0.9
    assert part_b.details["operational_usage_factor"] == 0.72


@pytest.mark.parametrize("factor", [-1, 0, 1.01, float("nan"), float("inf")])
def test_part_b_rejects_invalid_f2(factor):
    with pytest.raises(ValueError, match="operational_usage_factor"):
        dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS, operational_usage_factor=factor)


def test_part_b_rejects_ambiguous_factor_arguments():
    with pytest.raises(ValueError, match="total F.*F2"):
        dnv_f101_single_defect(
            D, T, DEPTH, LEN, SMTS, usage_factor=0.72, operational_usage_factor=0.72
        )


@pytest.mark.parametrize("alias", [None, 0.72])
def test_part_b_f1_requires_explicit_f2(alias):
    with pytest.raises(
        ValueError, match="modelling_factor requires operational_usage_factor"
    ):
        dnv_f101_single_defect(
            D, T, DEPTH, LEN, SMTS, usage_factor=alias, modelling_factor=0.9
        )


@pytest.mark.parametrize("factor", [-1, 0, 1.01, float("nan"), True])
def test_part_b_rejects_invalid_f1(factor):
    with pytest.raises(ValueError, match="modelling_factor"):
        dnv_f101_single_defect(
            D,
            T,
            DEPTH,
            LEN,
            SMTS,
            modelling_factor=factor,
            operational_usage_factor=0.72,
        )


def test_legacy_alias_emits_deprecation_warning():
    with pytest.warns(DeprecationWarning, match="deprecated total F alias"):
        dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS, usage_factor=0.72)


def test_omitted_legacy_alias_does_not_warn():
    import warnings

    with warnings.catch_warnings():
        warnings.simplefilter("error", DeprecationWarning)
        result = dnv_f101_single_defect(D, T, DEPTH, LEN, SMTS)
    # 0.9 x 0.72 x capacity (#5154); 960.62 psi with the former F = 0.72
    assert result.allowable_pressure_psi == pytest.approx(
        0.648 * 1334.1940092246919, rel=1e-12
    )


# ---------------------------------------------------------------------------
# #5154: Part B default applies F1 = 0.9; edition named; 'normal' refused
# ---------------------------------------------------------------------------
def test_part_b_example6_october_2010():
    """DNV-RP-F101 (October 2010) Appendix B, B.1.1 Example 6 (mm, N/mm2).

    Inputs: D = 812.8 mm, t = 19.10 mm, SMTS = 530.9 N/mm2 (X65),
    L = 203.2 mm, d = 13.4 mm.  Published: Q = 1.350, failure pressure
    15.87 N/mm2, safe working pressure (0.9)(0.72)(15.87) = 10.28 N/mm2.
    """
    res = dnv_f101_single_defect(812.8, 19.10, 13.4, 203.2, 530.9)
    assert res.Q == pytest.approx(1.350, abs=0.001)
    assert res.capacity_pressure_psi == pytest.approx(15.87, abs=0.005)
    assert res.allowable_pressure_psi == pytest.approx(10.28, abs=0.005)
    assert res.details["total_usage_factor"] == pytest.approx(0.648)
    assert res.details["modelling_factor"] == 0.9
    assert res.details["operational_usage_factor"] == 0.72
    assert res.details["operational_usage_factor_basis"].startswith("default")
    assert "October 2010" in res.details["part_b_basis"]


def test_part_b_default_equals_explicit_f1_f2_issue_case():
    """Issue #5154 case: 508 x 22.2 mm, SMTS 531 MPa, d 8.88 mm, L 200 mm.

    Part B with F2 = 0.72 gives 26.06 MPa; the former default gave 28.96 MPa.
    """
    default = dnv_f101_single_defect(508.0, 22.2, 8.88, 200.0, 531.0)
    explicit = dnv_f101_single_defect(
        508.0, 22.2, 8.88, 200.0, 531.0,
        modelling_factor=0.9, operational_usage_factor=0.72,
    )
    assert default.allowable_pressure_psi == pytest.approx(26.06, abs=0.005)
    assert default.allowable_pressure_psi == pytest.approx(
        explicit.allowable_pressure_psi, rel=1e-12
    )
    assert explicit.details["operational_usage_factor_basis"] == "given"
    assert default.capacity_pressure_psi * 0.72 == pytest.approx(28.96, abs=0.005)


def test_psf_result_names_table_edition():
    res = dnv_f101_psf(
        D, T, DEPTH, LEN, SMTS, maop_psi=100.0, **{**PSF_2015, "safety_class": "medium"}
    )
    assert "January 2015" in res.details["psf_table_edition"]
    assert res.code_reference == "DNV-RP-F101 (2015)"
    # Well above the MAOP, but the 2015 factors are unchecked: no pass.
    assert res.allowable_pressure_psi > 100.0
    assert res.acceptable is None
    assert res.details["acceptance_status"] == "not_evaluated_factors_not_checked"
    below = dnv_f101_psf(D, T, DEPTH, LEN, SMTS, maop_psi=5000.0, **PSF_2015)
    assert below.acceptable is False


def test_psf_refuses_a_class_of_the_other_edition():
    with pytest.raises(ValueError, match="normal"):
        dnv_f101_psf(D, T, DEPTH, LEN, SMTS, **{**PSF_2015, "safety_class": "normal"})
    with pytest.raises(ValueError, match="Normal"):
        gamma_d_factor(0.08, "Normal", edition="2015")
    with pytest.raises(ValueError, match="medium"):
        gamma_m_factor("medium", "relative", edition="2010")


# ---------------------------------------------------------------------------
# #5204: October 2010 factors selectable; nothing assumed
# ---------------------------------------------------------------------------
@pytest.mark.parametrize(
    "safety_class, gamma_m, table_3_7_gamma_d, table_3_7, table_3_8",
    # Hand calculation, 508 x 22.2 mm, SMTS 531 MPa, d 8.88 mm, L 200 mm:
    #   Q = sqrt(1 + 0.31 x 200^2 / (508 x 22.2)) = 1.4490
    #   2 t f_u / (D - t) = 2 x 22.2 x 531 / 485.8 = 48.531 MPa
    # Table 3-7 at StD 0.08, eps_d = 1.0, so (d/t)* = 0.48:
    #   normal: 0.74 x 48.531 x (1 - 1.28 x 0.48) / (1 - 1.28 x 0.48 / Q) = 24.04 MPa
    #   high:   0.70 x 48.531 x (1 - 1.32 x 0.48) / (1 - 1.32 x 0.48 / Q) = 22.12 MPa
    # The Table 3-8 curve fit (1.2790, 1.3178, eps_d 1.0031) gives 24.05 and 22.14.
    [("normal", 0.74, 1.28, 24.04, 24.05), ("high", 0.70, 1.32, 22.12, 22.14)],
)
def test_psf_october_2010_issue_case(
    safety_class, gamma_m, table_3_7_gamma_d, table_3_7, table_3_8
):
    case = dict(
        maop_psi=20.0, edition="2010", safety_class=safety_class,
        measurement_method="relative", std_rel_depth=0.08,
    )
    res = dnv_f101_psf(508.0, 22.2, 8.88, 200.0, 531.0, **case)
    assert res.details["gamma_m"] == gamma_m
    assert res.allowable_pressure_psi == pytest.approx(table_3_8, abs=0.005)
    assert res.acceptable is True
    assert res.code_reference == "DNV-RP-F101 (2010)"
    assert "October 2010" in res.details["psf_table_edition"]
    points = dnv_f101_psf(
        508.0, 22.2, 8.88, 200.0, 531.0, gamma_d=table_3_7_gamma_d, epsilon_d=1.0, **case
    )
    assert points.allowable_pressure_psi == pytest.approx(table_3_7, abs=0.005)


def test_october_2010_tables():
    """Table 3-2, and Table 3-8 at the Table 3-7 points (two decimals)."""
    table = {
        "low": (0.79, 0.82, (1.00, 1.16, 1.20, 1.20)),
        "normal": (0.74, 0.77, (1.00, 1.16, 1.28, 1.38)),
        "high": (0.70, 0.72, (1.00, 1.16, 1.32, 1.58)),
    }
    for sc, (relative, absolute, gamma_d) in table.items():
        assert gamma_m_factor(sc, "relative", edition="2010") == relative
        assert gamma_m_factor(sc, "absolute", edition="2010") == absolute
        for std, value in zip((0.0, 0.04, 0.08, 0.16), gamma_d):
            assert gamma_d_factor(std, sc, edition="2010") == pytest.approx(value, abs=0.0055)


@pytest.mark.parametrize("missing", ["edition", "safety_class", "measurement_method"])
def test_psf_refuses_an_unstated_input(missing):
    stated = {**PSF_2015, "edition": "2010", "safety_class": "high"}
    del stated[missing]
    with pytest.raises(ValueError, match=missing):
        dnv_f101_psf(D, T, DEPTH, LEN, SMTS, **stated)


def test_psf_refuses_an_unstated_sizing_deviation():
    with pytest.raises(TypeError, match="std_rel_depth"):
        dnv_f101_psf(
            D, T, DEPTH, LEN, SMTS, edition="2010", safety_class="high",
            measurement_method="relative",
        )


def test_psf_caller_factors_need_no_edition():
    res = dnv_f101_psf(
        D, T, DEPTH, LEN, SMTS, gamma_m=0.7, gamma_d=1.3, epsilon_d=1.0, std_rel_depth=0.08
    )
    assert res.details["factors_from_table"] == []
    assert "caller" in res.details["psf_table_edition"]
    assert res.details["safety_class"] is None


# ---------------------------------------------------------------------------
# DNV-RP-F101 (October 2010) Sec. 2.6 (temperature) and Sec. 1.8 (grade)
# ---------------------------------------------------------------------------
def test_strength_reduction_above_50_degc_hand_value():
    """X52 reference pipe with a 4351 psi (30 MPa) reduction.

    Q = sqrt(1 + 0.31 x 64 / 11.25) = 1.66239; f_u = 66700 - 4351 = 62349 psi;
    2 x 0.375 x 62349 / 29.625 x 0.6 / (1 - 0.4 / 1.66239) = 1247.16 psi.
    Without the reduction the capacity is 1334.19 psi.
    """
    hot = dnv_f101_single_defect(
        30.0, 0.375, 0.15, 8.0, 66_700.0, temperature_c=100.0, smts_derating_psi=4351.0)
    assert hot.capacity_pressure_psi == pytest.approx(1247.16, abs=0.01)
    assert hot.details["f_u_psi"] == 62_349.0
    at_50 = dnv_f101_single_defect(30.0, 0.375, 0.15, 8.0, 66_700.0, temperature_c=50.0)
    assert at_50.capacity_pressure_psi == pytest.approx(1334.19, abs=0.01)


@pytest.mark.parametrize("temperature, reduction", [
    (51.0, None), (80.0, 0.0), (80.0, -1.0), (20.0, 70_000.0), (float("nan"), None),
])
def test_temperature_without_valid_reduction_raises(temperature, reduction):
    with pytest.raises(ValueError):
        dnv_f101_single_defect(
            30.0, 0.375, 0.15, 8.0, 66_700.0,
            temperature_c=temperature, smts_derating_psi=reduction)


def test_grade_above_x80_is_flagged_and_not_accepted():
    x80 = dnv_f101_single_defect(30.0, 0.375, 0.15, 8.0, 90_600.0, maop_psi=500.0)
    x100 = dnv_f101_single_defect(30.0, 0.375, 0.15, 8.0, 110_200.0, maop_psi=500.0)
    assert x80.applicability.ok and x80.acceptable is True
    assert x100.applicability.flags == ["DNV_F101_SMTS_GT_X80"]
    assert x100.acceptable is None

# ---------------------------------------------------------------------------
# #6250: a wall of half the diameter or more leaves no bore (D - 2t <= 0)
# ---------------------------------------------------------------------------
import numpy as np  # noqa: E402  (kept here so pinned line ranges above hold)


def _assess_each_way(D_in, t_in):
    """Call the three public assessments that share the geometry check."""
    dnv_f101_single_defect(D_in, t_in, 0.1, 2.0, 70_000.0)
    dnv_f101_psf(D_in, t_in, 0.1, 2.0, 70_000.0, **PSF_2015)
    dnv_f101_interacting(D_in, t_in, [(0.0, 2.0, 0.1)], 70_000.0)


@pytest.mark.parametrize("D_in, t_in", [
    (1.0, 0.6),  # issue case: bore D - 2t = -0.2 in
    (1.0, 0.5),  # zero bore, D = 2t (issue comment)
    (np.int32(2), np.int32(1)),  # NumPy integers, D = 2t
    (np.float64(1.0), np.float32(0.75)),
])
def test_wall_of_half_the_diameter_or_more_is_refused(D_in, t_in):
    with pytest.raises(ValueError, match="2t < D"):
        _assess_each_way(D_in, t_in)


def test_issue_6250_single_defect_case_is_refused():
    # Before the fix this returned 193,407.217 psi (intact 210,000 psi).
    with pytest.raises(ValueError, match="no pipe bore"):
        dnv_f101_single_defect(1.0, 0.6, 0.1, 2.0, 70_000.0)


def test_wall_just_under_half_the_diameter_is_assessed():
    # D = 1.0 in, t = 0.49 in: sqrt(D t) = 0.7, Q = sqrt(1 + 0.31 x (2 / 0.7)^2)
    # = 1.878992; intact 2 x 0.49 x 70,000 / 0.51 = 134,509.804 psi;
    # capacity 134,509.804 x (1 - 0.1 / 0.49) / (1 - 0.1 / (0.49 Q)) = 120,103.542 psi.
    res = dnv_f101_single_defect(1.0, 0.49, 0.1, 2.0, 70_000.0)
    assert res.capacity_pressure_psi == pytest.approx(120_103.542, abs=0.01)
    _assess_each_way(1.0, 0.49)


@pytest.mark.parametrize("D_in, t_in", [(float("nan"), 0.5), (1.0, float("nan"))])
def test_nan_geometry_is_still_refused(D_in, t_in):
    with pytest.raises(ValueError, match="finite"):
        _assess_each_way(D_in, t_in)


@pytest.mark.parametrize("od, wall", [(0, .5), (-20, -.5), (1, .5), (True, .25), (20, math.nan)])
def test_standalone_factors_require_pipe_geometry(od, wall):
    from digitalmodel.asset_integrity.dnv_rp_f101 import interaction_spacing_limit

    # Q² = 1 + .31 * 100 / 10, interaction distance = 2 sqrt(10) in.
    assert length_correction_factor(20, .5, 10) == pytest.approx(math.sqrt(4.1))
    assert interaction_spacing_limit(20, .5) == pytest.approx(2 * math.sqrt(10))
    with pytest.raises(ValueError, match="geometry"):
        length_correction_factor(od, wall, 10)
    with pytest.raises(ValueError, match="geometry"):
        interaction_spacing_limit(od, wall)


@pytest.mark.parametrize("value", [math.nan, False, None, "", -.1])
def test_factored_depth_requires_a_nonnegative_ratio(value):
    from digitalmodel.asset_integrity.dnv_rp_f101 import factored_depth_at_limit

    with pytest.raises(ValueError, match="factored_depth"):
        factored_depth_at_limit(value)


@pytest.mark.parametrize("defect", [(0, 10, False), (0, 10, None), (0, 10, ""), None])
def test_invalid_colony_member_does_not_become_intact_pipe(defect):
    with pytest.raises(ValueError, match="defect"):
        dnv_f101_interacting(20, .5, [defect], 77500, maop_psi=2000)


def test_dnv_geometry_product_does_not_wrap_at_256():
    from digitalmodel.asset_integrity.dnv_rp_f101 import interaction_spacing_limit

    # D*t = 288 in², not the uint8 product 32. Q² = 1 + .31*400/288.
    od, wall = np.uint8(72), np.uint8(4)
    result = dnv_f101_single_defect(od, wall, 1.5, 20, 77500, maop_psi=5000)
    assert result.Q == pytest.approx(math.sqrt(1 + .31 * 400 / 288))
    assert interaction_spacing_limit(od, wall) == pytest.approx(2 * math.sqrt(288))
    assert result.allowable_pressure_psi == pytest.approx(5379.180862)
    assert result.acceptable


@pytest.mark.parametrize("assess, factors", [
    (dnv_f101_single_defect, {}),
    (dnv_f101_psf, dict(std_rel_depth=0, gamma_m=.648, gamma_d=1, epsilon_d=0)),
])
def test_narrow_depth_ratio_does_not_pass_at_829_psi(assess, factors):
    # Hand calculation with the actual stored depth, 901/4096 in.
    # d/t = 901/1536, Q² = 1 + 31/7.5. Both formats use 0.648 here.
    result = assess(20, np.float16(.375), np.float16(.22), 10, 60000,
                    maop_psi=829, **factors)
    assert result.allowable_pressure_psi == pytest.approx(828.8657160646)
    assert result.acceptable is False


def test_invalid_temperature_cannot_bypass_derating():
    # -999 degC is -725.85 K. A missing-data sentinel cannot prove a pass.
    with pytest.raises(ValueError, match="temperature_c"):
        dnv_f101_single_defect(20, .5, .25, 10, 77500,
                               temperature_c=-999, maop_psi=1500)


@pytest.mark.parametrize("start", [0, 5])
def test_colony_cannot_sum_overlapping_loss_areas(start):
    # Two 10 in x 0.1 in rectangles would count 2 in² over a union
    # containing only (10 + start) * 0.1 in² of uniform loss.
    with pytest.raises(ValueError, match="overlap"):
        dnv_f101_interacting(20, .5, [(0, 10, .1), (start, 10, .1)], 77500)
