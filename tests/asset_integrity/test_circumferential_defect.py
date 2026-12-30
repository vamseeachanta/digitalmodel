# ABOUTME: Tests for circumferential / combined-loading metal-loss FFS — API 579-1
# ABOUTME: Part 5 longitudinal RSF + circumferential net-section golden values; DNV combined loading H1.
import math
from datetime import datetime, timedelta
from decimal import Decimal
from pathlib import Path

import numpy as np

import pytest
import yaml

from digitalmodel.asset_integrity.circumferential_defect import (
    DNV_F101_COMBINED_GEOMETRY_FLAG,
    DNV_F101_COMPRESSION_LIMIT_FLAG,
    DNV_F101_H1_DENOMINATOR_FLAG,
    DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG,
    api579_part5_circumferential_netsection,
    api579_part5_longitudinal_rsf,
    dnv_f101_combined_loading,
    part5_folias_mt,
    part5_shell_parameter,
)
from digitalmodel.asset_integrity.dnv_rp_f101 import (
    DNV_F101_FACTORED_DEPTH_FLAG,
    FACTORED_DEPTH_LIMIT_TOL,
    dnv_f101_psf,
    factored_depth_at_limit,
)


# ===========================================================================
# 1) Part 5 longitudinal LTA regression, checked against repository fixtures.
#    D=39, Tc=0.5, s=6, tmm=0.30 (Rt=0.60)
#    The former extra square root gave RSF=0.890724 and MAWP_r=989.69 psi.
# ===========================================================================
def test_part5_longitudinal_rsf_golden():
    res = api579_part5_longitudinal_rsf(D=39.0, Tc=0.5, s=6.0, tmm=0.30)
    assert res.shell_parameter == pytest.approx(1.746, abs=5e-4)
    assert res.folias_Mt == pytest.approx(1.501909, abs=5e-7)
    assert res.Rt == pytest.approx(0.60, rel=1e-12)
    assert res.rsf == pytest.approx(0.817804, abs=5e-7)
    assert res.acceptable is False
    assert res.method == "API579-Part5-longitudinal"


def test_part5_longitudinal_mawp_reduction_golden():
    res = api579_part5_longitudinal_rsf(
        D=39.0, Tc=0.5, s=6.0, tmm=0.30, MAWP_psi=1000.0
    )
    assert res.mawp_reduced_psi == pytest.approx(908.67, abs=0.005)
    assert res.mawp_reduced_psi == pytest.approx(
        res.mawp_psi * res.rsf / 0.90, rel=1e-12
    )


def test_part5_shell_parameter_golden():
    lam = part5_shell_parameter(D=39.0, Tc=0.5, s=6.0)
    assert lam == pytest.approx(1.285 * 6.0 / math.sqrt(39.0 * 0.5), rel=1e-12)
    assert lam == pytest.approx(1.746, abs=5e-4)


def test_part5_folias_mt_unit_at_zero():
    assert part5_folias_mt(0.0) == pytest.approx(1.0010, rel=1e-12)


def _cylinder_lookup_knots():
    table = yaml.safe_load(
        (Path(__file__).parent / "test_data/API579.yml").read_text(encoding="utf-8")
    )["API579Parameters"]["FoliasFactor"]
    return list(zip(table["FlawParameter"], table["Mt"]["Cylindrical"], strict=True))


@pytest.mark.parametrize("lam, mt", _cylinder_lookup_knots())
def test_part5_folias_mt_cylinder_lookup(lam, mt):
    # All rounded repository cylinder knots; half the last decimal is allowed.
    assert part5_folias_mt(lam) == pytest.approx(mt, abs=0.0005)


def test_part5_folias_mt_tracks_closed_form():
    """Diagnostic magnitude band, not source validation.

    The approximation sqrt(1 + 0.48 * lambda**2) differs by up to 14.3%
    (rounded upward) over the sampled interval; 15% is a diagnostic envelope.
    It is not an engineering accuracy tolerance or a source-qualified factor.
    """
    for step in range(5, 51):
        lam = step / 10
        reference = math.sqrt(1 + 0.48 * lam**2)
        assert part5_folias_mt(lam) == pytest.approx(reference, rel=0.15)


def test_part5_folias_mt_trend_through_implementation_cutoff():
    # Independent decimal sums are recorded in the validation note.
    # This trend and endpoint check does not qualify the upper interval.
    # The negative linear coefficient causes a small dip near lambda=0.025.
    low = part5_folias_mt(0.025)
    assert low == pytest.approx(1.00082544, abs=5e-9)
    assert low < part5_folias_mt(0.0) < part5_folias_mt(0.05)
    values = [part5_folias_mt(step / 40) for step in range(1, 801)]
    assert all(a < b for a, b in zip(values, values[1:]))
    assert values[-1] == pytest.approx(24.0275, abs=1e-6)


def test_part5_longitudinal_rsf_matches_worked_lta():
    # api579_lta.yaml has lambda=2, Rt=0.75. The old RSF of 0.933456 passed.
    res = api579_part5_longitudinal_rsf(
        D=16, Tc=1, s=8 / 1.285, tmm=0.75, MAWP_psi=2539
    )
    assert res.rsf == pytest.approx(0.887, abs=0.0005)
    assert res.acceptable is False
    # Full polynomial precision; rounded fixture Mt gives 2502.50 psi instead.
    assert res.mawp_reduced_psi == pytest.approx(2502.47, abs=0.005)


def test_worked_lta_fixture_retains_unrounded_rsf_for_pressure():
    fixture = yaml.safe_load(
        (Path(__file__).parents[1] / "fixtures/test_vectors/structural/api579_lta.yaml")
        .read_text(encoding="utf-8")
    )
    (case,) = [
        case for case in fixture["worked_examples"]
        if case["description"].startswith("LML MAWPr with Folias factor")
    ]
    inputs, outputs = case["inputs"], case["outputs"]
    # The fixture uses rounded table Mt, not the full polynomial.
    rsf = inputs["Rt"] / (1 - (1 - inputs["Rt"]) / outputs["Mt"])
    assert outputs["RSF"] == pytest.approx(rsf, abs=0.0005)
    assert outputs["MAWPr"] == pytest.approx(
        inputs["MAWP"] * rsf / inputs["RSFa"], abs=0.005
    )


def test_part5_rsf_accepts_shallow_flaw():
    # Shallow flaw (Rt high) should pass RSF_a = 0.90.
    res = api579_part5_longitudinal_rsf(D=39.0, Tc=0.5, s=6.0, tmm=0.47)
    assert res.Rt == pytest.approx(0.94, rel=1e-12)
    assert res.rsf >= 0.90
    assert res.acceptable is True
    assert res.mawp_reduced_psi is None


def test_part5_rt_uses_fca():
    res = api579_part5_longitudinal_rsf(D=39.0, Tc=0.5, s=6.0, tmm=0.30, FCA=0.05)
    assert res.Rt == pytest.approx((0.30 - 0.05) / 0.5, rel=1e-12)


def test_part5_lambda_validity_limit():
    with pytest.raises(ValueError):
        part5_folias_mt(-0.0001)
    with pytest.raises(ValueError):
        part5_folias_mt(20.0001)
    # A flaw long enough to exceed lambda=20 should raise on RSF as well.
    with pytest.raises(ValueError):
        api579_part5_longitudinal_rsf(D=39.0, Tc=0.5, s=80.0, tmm=0.30)


# ===========================================================================
# 2) API 579-1 Part 5 circumferential extent — net-section membrane RSF
#    d/t=0.40, 90deg arc (c=31.0 in, Dm=39.5) -> RSF_circ = 0.9001
# ===========================================================================
def test_circumferential_netsection_golden():
    # d/t = 0.40 -> with t=0.5, d=0.20.
    res = api579_part5_circumferential_netsection(
        Dm=39.5, t=0.5, d=0.20, c=31.0, sigma_flow_psi=50_000.0
    )
    assert res.rsf_netsection == pytest.approx(0.9001, abs=5e-4)
    assert res.details["d_over_t"] == pytest.approx(0.40, rel=1e-12)
    assert res.allowable_axial_stress_psi == pytest.approx(0.9001 * 50_000.0, abs=30.0)
    assert res.method == "API579-Part5-circumferential-net-section"
    assert "net-section membrane" in res.details["solution_type"]


def test_circumferential_netsection_formula():
    Dm, t, d, c = 39.5, 0.5, 0.20, 31.0
    expect = 1.0 - (d / t) * (c / (math.pi * Dm))
    res = api579_part5_circumferential_netsection(
        Dm=Dm, t=t, d=d, c=c, sigma_flow_psi=1.0
    )
    assert res.rsf_netsection == pytest.approx(expect, rel=1e-12)


def test_circumferential_full_circumference_depth_limit():
    # c = full circumference, d/t=0.40 -> RSF = 1 - 0.40 = 0.60.
    Dm, t, d = 39.5, 0.5, 0.20
    res = api579_part5_circumferential_netsection(
        Dm=Dm, t=t, d=d, c=math.pi * Dm, sigma_flow_psi=1.0
    )
    assert res.rsf_netsection == pytest.approx(0.60, rel=1e-9)


def test_circumferential_zero_depth_is_full_strength():
    res = api579_part5_circumferential_netsection(
        Dm=39.5, t=0.5, d=0.0, c=31.0, sigma_flow_psi=50_000.0
    )
    assert res.rsf_netsection == pytest.approx(1.0, rel=1e-12)
    assert res.allowable_axial_stress_psi == pytest.approx(50_000.0, rel=1e-12)


def test_circumferential_level1_screen_flag():
    # Screen c <= 2 s (E_L/E_C); seamless E_L=E_C=1.
    ok = api579_part5_circumferential_netsection(
        Dm=39.5, t=0.5, d=0.20, c=31.0, sigma_flow_psi=1.0, s=20.0
    )
    assert ok.level1_screen_ok is True  # 31.0 <= 40.0
    fail = api579_part5_circumferential_netsection(
        Dm=39.5, t=0.5, d=0.20, c=31.0, sigma_flow_psi=1.0, s=10.0
    )
    assert fail.level1_screen_ok is False  # 31.0 > 20.0
    none = api579_part5_circumferential_netsection(
        Dm=39.5, t=0.5, d=0.20, c=31.0, sigma_flow_psi=1.0
    )
    assert none.level1_screen_ok is None


def test_circumferential_deeper_lowers_rsf():
    prev = 1.1
    for d in (0.05, 0.10, 0.20, 0.40, 0.49):
        res = api579_part5_circumferential_netsection(
            Dm=39.5, t=0.5, d=d, c=31.0, sigma_flow_psi=1.0
        )
        assert res.rsf_netsection < prev
        prev = res.rsf_netsection


def test_circumferential_validation():
    with pytest.raises(ValueError):
        api579_part5_circumferential_netsection(
            Dm=39.5, t=0.5, d=0.6, c=31.0, sigma_flow_psi=1.0
        )  # d > t
    with pytest.raises(ValueError):
        api579_part5_circumferential_netsection(
            Dm=39.5, t=0.5, d=0.2, c=200.0, sigma_flow_psi=1.0
        )  # c > circumference
    with pytest.raises(ValueError):
        api579_part5_circumferential_netsection(
            Dm=-1.0, t=0.5, d=0.2, c=31.0, sigma_flow_psi=1.0
        )  # Dm <= 0


# ===========================================================================
# 3) DNV-RP-F101 (October 2010) Sec. 4.3 combined loading (Part A, H1)
# ===========================================================================
MPA_TO_PSI = 145.0377377  # NIST SP 811 Appendix B.8
MM = 1.0 / 25.4
PSI_TO_BAR = 10.0 / MPA_TO_PSI

# DNV Sesam RP-F101 user manual v1.0, Part A "combined loading" case,
# figures 1, 2 and 6 (PDF pp. 6, 8, 14).  Inputs as published (not rounded
# outputs): D 812.8, t 19.1, d 4.78, L 200, c 50.00 mm; StD[d/t] 0.078,
# epsilon_d 0.964, gamma_m 0.85, gamma_d 1.275, xi 0.85, sigma_L -190 MPa.
# Design strength f_u = (530.90 - 15.00) x 0.960 = 495.264 MPa, computed at
# full precision (the manual displays 495.26).  Printed results:
# 171.6 bar pressure only, 163.31 bar combined.
SESAM_FU_MPA = (530.90 - 15.00) * 0.960
SESAM = dict(
    D=812.8 * MM,
    t=19.1 * MM,
    d=4.78 * MM,
    L=200.0 * MM,
    c=50.00 * MM,
    smts_psi=SESAM_FU_MPA * MPA_TO_PSI,
    sigma_L_psi=-190.0 * MPA_TO_PSI,
    xi=0.85,
    std_rel_depth=0.078,
    gamma_m=0.85,
    gamma_d=1.275,
    epsilon_d=0.964,
)
SESAM_P_CORR_BAR = 171.64228  # this code, published inputs
SESAM_P_COMB_BAR = 163.30600


def test_sesam_inputs_are_the_published_ones():
    r = dnv_f101_combined_loading(**SESAM)
    assert SESAM_FU_MPA == pytest.approx(495.264, abs=1e-9)
    assert r.details["d_over_t"] == pytest.approx(0.25026178, abs=1e-8)
    assert r.theta == pytest.approx(0.01958107, abs=1e-8)
    assert r.details["d_over_t_star"] == pytest.approx(0.32545378, abs=1e-8)
    assert r.A_r == pytest.approx(1 - 0.25026178 * 0.01958107, abs=1e-8)


def test_sesam_pins_both_published_pressures():
    r = dnv_f101_combined_loading(**SESAM)
    p_corr_bar = r.p_corr_psi * PSI_TO_BAR
    p_comb_bar = r.p_corr_comp_psi * PSI_TO_BAR
    # At the manual's printed precision.
    assert round(p_corr_bar, 1) == 171.6
    assert round(p_comb_bar, 2) == 163.31
    # And the full values, so a drift inside the printed rounding is caught.
    assert p_corr_bar == pytest.approx(SESAM_P_CORR_BAR, abs=5e-5)
    assert p_comb_bar == pytest.approx(SESAM_P_COMB_BAR, abs=5e-5)
    assert r.allowable_pressure_psi == r.p_corr_comp_psi
    assert r.governing == "longitudinal_compression"
    # Unrounded H1 is 0.951432; the printed pressures give 0.951690.
    assert r.H1 == pytest.approx(0.9514322, abs=1e-7)


def test_sesam_displayed_strength_precision_is_documented():
    # With the displayed 495.26 MPa the combined value rounds to 163.30, not
    # the printed 163.31: the published result uses the unrounded strength.
    r = dnv_f101_combined_loading(**{**SESAM, "smts_psi": 495.26 * MPA_TO_PSI})
    assert r.p_corr_psi * PSI_TO_BAR == pytest.approx(171.64089, abs=5e-5)
    assert r.p_corr_comp_psi * PSI_TO_BAR == pytest.approx(163.30358, abs=5e-5)


def test_combined_loading_h1_hand_value():
    # Hand calculation of the published Sesam case (mm, MPa):
    # (d/t)* = 4.78/19.1 + 0.964*0.078 = 0.32545378
    # Q = sqrt(1 + 0.31 (200/sqrt(812.8*19.1))^2) = 1.34117057
    # A_r = 1 - 0.25026178 * 0.01958107
    dt = 4.78 / 19.1
    dt_star = dt + 0.964 * 0.078
    theta = 50.0 / (math.pi * 812.8)
    A_r = 1 - dt * theta
    Q = math.sqrt(1 + 0.31 * (200 / math.sqrt(812.8 * 19.1)) ** 2)
    R = (1 - 1.275 * dt_star) / (1 - 1.275 * dt_star / Q)
    num = 1 - 190 / (0.85 * SESAM_FU_MPA * A_r)
    den = 1 - 0.85 / (2 * 0.85 * A_r) * R
    assert Q == pytest.approx(1.34117057, abs=1e-8)
    r = dnv_f101_combined_loading(**SESAM)
    assert r.H1 == pytest.approx(num / den, rel=1e-9)
    assert r.details["H1_numerator"] == pytest.approx(num, rel=1e-9)
    assert r.details["H1_denominator"] == pytest.approx(den, rel=1e-9)


def test_combined_loading_pressure_only_base_is_part_a_psf():
    r = dnv_f101_combined_loading(**SESAM)
    psf = dnv_f101_psf(
        SESAM["D"], SESAM["t"], SESAM["d"], SESAM["L"], SESAM["smts_psi"],
        std_rel_depth=0.078, gamma_m=0.85, gamma_d=1.275, epsilon_d=0.964,
    )
    assert r.p_corr_psi == pytest.approx(psf.allowable_pressure_psi, rel=1e-12)


def test_combined_loading_tensile_stress_has_no_reduction():
    r = dnv_f101_combined_loading(**{**SESAM, "sigma_L_psi": 10_000.0})
    assert r.H1 == 1.0
    assert r.p_corr_comp_psi == pytest.approx(r.p_corr_psi)
    assert r.allowable_pressure_psi == pytest.approx(r.p_corr_psi)
    assert r.governing == "pressure_only"


def test_combined_loading_small_compression_never_raises_allowable():
    # H1 > 1 at small compression; the pressure-only allowable still governs.
    r = dnv_f101_combined_loading(**{**SESAM, "sigma_L_psi": -1000.0})
    assert r.H1 > 1.0
    assert r.allowable_pressure_psi == pytest.approx(r.p_corr_psi)
    assert r.governing == "pressure_only"


# --- DNV-RP-F101 (October 2010) Appendix A Example 3 (Sec. 4.3) ------------
# Inputs as printed: D 219.0 mm, t 14.5 mm, SMTS 455.1 N/mm2, L 200.0 mm,
# c 100.0 mm, d/t 0.62, sigma_L -200 N/mm2, StD 0.08, gamma_m 0.74,
# gamma_d 1.28, epsilon_d 1.0, xi 0.85.  Printed: theta 0.1453, A_r 0.9098,
# Q 2.2147, p_corr 8.34, H1 0.4711, p_corr,comp 3.93 N/mm2 (39.3 bar).
EX3 = dict(
    D=219.0 * MM, t=14.5 * MM, d=0.62 * 14.5 * MM, L=200.0 * MM, c=100.0 * MM,
    smts_psi=455.1 * MPA_TO_PSI, sigma_L_psi=-200.0 * MPA_TO_PSI, xi=0.85,
    std_rel_depth=0.08, gamma_m=0.74, gamma_d=1.28, epsilon_d=1.0,
)


def test_dnv_2010_example_3_published_values():
    r = dnv_f101_combined_loading(**EX3)
    assert round(r.theta, 4) == 0.1453
    # Unrounded A_r is 0.909885; the RP prints 0.9098 (truncated).
    assert r.A_r == pytest.approx(0.909885, abs=5e-7)
    assert round(r.details["Q"], 4) == 2.2147
    assert round(r.p_corr_psi / MPA_TO_PSI, 2) == 8.34
    assert round(r.H1, 4) == 0.4711
    assert round(r.p_corr_comp_psi / MPA_TO_PSI, 2) == 3.93
    assert r.governing == "longitudinal_compression"
    assert "October 2010) Sec. 4.3" in r.code_reference


def test_dnv_2010_example_3_downrating_is_a_failure():
    # Example 3: 3.93 N/mm2 is below the 150 bar MAOP, so the line is downrated.
    r = dnv_f101_combined_loading(**EX3, maop_psi=15.0 * MPA_TO_PSI)
    assert r.acceptable is False
    assert r.details["acceptance_status"] == "fails_computed_allowable"


def test_combined_loading_reports_a_pass_on_a_checked_basis():
    r = dnv_f101_combined_loading(**EX3, maop_psi=3.9 * MPA_TO_PSI)
    assert r.acceptable is True
    assert r.details["acceptance_status"] == "evaluated"
    assert r.applicability.ok is True
    assert "DNV_F101_COMBINED_H1_UNVERIFIED" not in r.applicability.flags


def test_combined_loading_shortfall_is_still_a_failure():
    r = dnv_f101_combined_loading(**SESAM, maop_psi=2400.0)
    assert r.allowable_pressure_psi < 2400.0 < r.p_corr_psi
    assert r.acceptable is False
    assert r.details["acceptance_status"] == "fails_computed_allowable"


def _table_kwargs():
    return {k: v for k, v in SESAM.items() if k not in ("gamma_m", "gamma_d", "epsilon_d")}


def test_combined_loading_passes_with_checked_2010_tables():
    r = dnv_f101_combined_loading(
        **_table_kwargs(), maop_psi=1000.0, edition="2010",
        safety_class="normal", measurement_method="relative",
    )
    assert r.allowable_pressure_psi > 1000.0
    assert r.acceptable is True


def test_combined_loading_no_pass_with_unchecked_2015_tables():
    r = dnv_f101_combined_loading(
        **_table_kwargs(), maop_psi=1000.0, edition="2015",
        safety_class="medium", measurement_method="relative",
    )
    assert r.allowable_pressure_psi > 1000.0
    assert r.acceptable is None
    assert r.details["acceptance_status"] == "not_evaluated_factors_not_checked"


def test_combined_loading_keeps_the_factor_basis():
    caller = dnv_f101_combined_loading(**SESAM)
    assert caller.code_reference.startswith(
        "DNV-RP-F101 Part A, factors given by the caller; ")
    assert "January 2015" not in caller.code_reference
    kwargs = {k: v for k, v in SESAM.items()
              if k not in ("gamma_m", "gamma_d", "epsilon_d")}
    r2010 = dnv_f101_combined_loading(
        **kwargs, edition="2010", safety_class="normal", measurement_method="relative",
    )
    assert r2010.code_reference.startswith("DNV-RP-F101 (2010); ")
    assert r2010.details["psf_table_edition"].startswith("DNV-RP-F101 (October 2010)")
    assert r2010.code_reference.endswith("H1 per DNV-RP-F101 (October 2010) Sec. 4.3")


# --- factored depth: guarded before any division ---------------------------
# Review case: Sesam geometry, d = 0.80 t, L = 60 mm, sigma_L -10 MPa,
# MAOP 4,000 psi.  gamma_d (d/t)* = 1.115625 > Q = 1.0353195; before the guard
# both PSF terms were negative and the result was 4,380.47 psi, a pass, for a
# pipe whose unfactored intact capacity is 3,457.17 psi.
DEEP = dict(
    D=812.8 * MM, t=19.1 * MM, d=0.80 * 19.1 * MM, L=60.0 * MM,
    c=0.02 * math.pi * 812.8 * MM, smts_psi=495.26 * MPA_TO_PSI,
    sigma_L_psi=-10.0 * MPA_TO_PSI, xi=0.85, std_rel_depth=0.075,
    gamma_m=0.85, gamma_d=1.275, epsilon_d=1.0,
)


def test_factored_depth_beyond_singularity_is_no_capacity():
    r = dnv_f101_combined_loading(**DEEP, maop_psi=4000.0)
    assert r.details["factored_depth"] == pytest.approx(1.115625)
    assert r.details["Q"] == pytest.approx(1.0353195, abs=1e-7)
    assert r.details["factored_depth"] > r.details["Q"]
    assert r.p_corr_psi == 0.0
    assert r.allowable_pressure_psi == 0.0
    assert r.H1 == 0.0
    assert r.governing == "factored_depth_limit"
    assert r.acceptable is False
    assert DNV_F101_FACTORED_DEPTH_FLAG in r.applicability.flags
    assert DNV_F101_COMPRESSION_LIMIT_FLAG not in r.applicability.flags


def test_factored_depth_guard_in_the_pressure_only_helper():
    psf = dnv_f101_psf(
        DEEP["D"], DEEP["t"], DEEP["d"], DEEP["L"], DEEP["smts_psi"],
        maop_psi=4000.0, std_rel_depth=0.075, gamma_m=0.85, gamma_d=1.275,
        epsilon_d=1.0,
    )
    assert psf.allowable_pressure_psi == 0.0
    assert psf.acceptable is False
    assert DNV_F101_FACTORED_DEPTH_FLAG in psf.applicability.flags


def test_factored_depth_exactly_one_is_no_capacity():
    # t 0.5, d 0.4, no sizing allowance, gamma_d 1.25: gamma_d (d/t)* == 1.
    kw = dict(D=20.0, t=0.5, d=0.4, L=4.0, smts_psi=70_000.0, std_rel_depth=0.0,
              gamma_m=0.85, gamma_d=1.25, epsilon_d=0.0)
    psf = dnv_f101_psf(**kw, maop_psi=100.0)
    assert psf.details["factored_depth"] == 1.0
    assert psf.allowable_pressure_psi == 0.0
    assert psf.acceptable is False
    assert DNV_F101_FACTORED_DEPTH_FLAG in psf.applicability.flags
    r = dnv_f101_combined_loading(
        **{k: v for k, v in kw.items() if k != "smts_psi"}, smts_psi=70_000.0,
        c=1.0, sigma_L_psi=-1000.0, xi=0.85,
    )
    assert r.governing == "factored_depth_limit"
    assert r.allowable_pressure_psi == 0.0


# #5749 review: with gamma_d = 1 the adjusted depth (d/t)* = d/t + epsilon_d
# StD reaches 1 while every input is inside the helper's limits.  The old
# 0.999 clip ran before the guard, so 0.85 x (70,000 / 19.5) x 0.001 /
# (1 - 0.999 / Q) = 1,884.90 psi was returned with no depth flag and a pass
# at 1,000 psi.  d/t 0.80, StD 0.10: epsilon_d 2.0 gives (d/t)* = 1.00 and
# 2.1 gives 1.01.
GAMMA_D_ONE = dict(D=20.0, t=0.5, d=0.4, L=0.2, smts_psi=70_000.0, maop_psi=1000.0,
                   std_rel_depth=0.10, gamma_m=0.85, gamma_d=1.0)


@pytest.mark.parametrize("epsilon_d, adjusted", [(2.0, 1.00), (2.1, 1.01)])
def test_unit_depth_factor_at_and_above_full_depth_is_no_capacity(epsilon_d, adjusted):
    psf = dnv_f101_psf(**GAMMA_D_ONE, epsilon_d=epsilon_d)
    assert psf.details["d_over_t_star"] == pytest.approx(adjusted, abs=1e-12)
    assert psf.details["factored_depth"] >= 1.0
    assert psf.allowable_pressure_psi == 0.0
    assert DNV_F101_FACTORED_DEPTH_FLAG in psf.applicability.flags
    assert psf.acceptable is False


@pytest.mark.parametrize("epsilon_d", [2.0, 2.1])
def test_unit_depth_factor_at_and_above_full_depth_combined(epsilon_d):
    r = dnv_f101_combined_loading(
        **GAMMA_D_ONE, epsilon_d=epsilon_d, c=0.1, sigma_L_psi=-1000.0, xi=0.85)
    assert r.details["factored_depth"] >= 1.0
    assert r.p_corr_psi == 0.0
    assert r.allowable_pressure_psi == 0.0
    assert r.H1 == 0.0
    assert r.governing == "factored_depth_limit"
    assert DNV_F101_FACTORED_DEPTH_FLAG in r.applicability.flags
    assert r.acceptable is False


def test_unit_depth_factor_just_below_full_depth_keeps_a_capacity():
    # (d/t)* = 0.9995 was clipped to 0.999 before the guard; it is now used as
    # calculated, so the allowable follows the formula at 0.9995.
    psf = dnv_f101_psf(**GAMMA_D_ONE, epsilon_d=1.995)
    fd = psf.details["factored_depth"]
    assert fd == pytest.approx(0.9995, abs=1e-12)
    intact = 2 * 0.5 * 70_000.0 / (20.0 - 0.5)
    expected = 0.85 * intact * (1 - fd) / (1 - fd / psf.Q)
    assert psf.allowable_pressure_psi == pytest.approx(expected, rel=1e-12)
    assert psf.allowable_pressure_psi > 0.0
    assert DNV_F101_FACTORED_DEPTH_FLAG not in psf.applicability.flags


# #5749 round 3: a decimal adjusted depth of 1 rounds below 1 in binary.
# 0.3/0.4 + 2 x 0.125 evaluates to 0.9999999999999999, so a strict ">= 1"
# test returned 2,428.57 psi with no depth flag and a pass at 1,000 psi.
# Both paths now share factored_depth_at_limit (tolerance 1e-9).
ROUNDOFF_AT_ONE = dict(D=20.0, t=0.4, d=0.3, L=1e-9, smts_psi=70_000.0,
                       maop_psi=1000.0, std_rel_depth=0.125, gamma_m=0.85,
                       gamma_d=1.0, epsilon_d=2.0)


def test_adjusted_depth_rounding_below_one_is_no_capacity():
    psf = dnv_f101_psf(**ROUNDOFF_AT_ONE)
    assert psf.details["factored_depth"] < 1.0  # the roundoff this guards
    assert psf.details["factored_depth"] == pytest.approx(1.0, abs=1e-15)
    assert psf.allowable_pressure_psi == 0.0
    assert DNV_F101_FACTORED_DEPTH_FLAG in psf.applicability.flags
    assert psf.acceptable is False


def test_adjusted_depth_rounding_below_one_is_no_capacity_combined():
    r = dnv_f101_combined_loading(
        **ROUNDOFF_AT_ONE, c=5e-10, sigma_L_psi=-1000.0, xi=0.85)
    assert r.details["factored_depth"] < 1.0
    assert r.p_corr_psi == 0.0
    assert r.allowable_pressure_psi == 0.0
    assert r.H1 == 0.0
    assert r.governing == "factored_depth_limit"
    assert DNV_F101_FACTORED_DEPTH_FLAG in r.applicability.flags
    assert r.acceptable is False


def test_factored_depth_limit_tolerance_is_one_shared_decision():
    assert factored_depth_at_limit(1.0)
    assert factored_depth_at_limit(1.0 - FACTORED_DEPTH_LIMIT_TOL)
    assert factored_depth_at_limit(0.9999999999999999)
    assert not factored_depth_at_limit(1.0 - 1e-6)
    assert not factored_depth_at_limit(0.9995)


def test_factored_depth_at_the_singularity_does_not_divide():
    # Q -> 1 for a very short defect, so gamma_d (d/t)* == Q == 1 here:
    # the old helper divided 0 by 0.
    kw = dict(D=20.0, t=0.5, d=0.4, L=1e-9, smts_psi=70_000.0, std_rel_depth=0.0,
              gamma_m=0.85, gamma_d=1.25, epsilon_d=0.0)
    psf = dnv_f101_psf(**kw)
    assert psf.Q == pytest.approx(1.0, abs=1e-12)
    assert psf.allowable_pressure_psi == 0.0


def test_factored_depth_just_below_one_keeps_a_capacity():
    kw = dict(D=20.0, t=0.5, d=0.4 * (1 - 1e-6), L=4.0, smts_psi=70_000.0,
              std_rel_depth=0.0, gamma_m=0.85, gamma_d=1.25, epsilon_d=0.0)
    psf = dnv_f101_psf(**kw)
    assert psf.details["factored_depth"] < 1.0
    assert psf.allowable_pressure_psi > 0.0
    assert DNV_F101_FACTORED_DEPTH_FLAG not in psf.applicability.flags


@pytest.mark.parametrize("d_over_t", [0.0, 0.1, 0.25, 0.5, 0.7, 0.75, 0.8, 0.85, 0.9, 1.0])
@pytest.mark.parametrize("L_mm", [1.0, 60.0, 200.0, 2000.0])
@pytest.mark.parametrize("sigma_mpa", [10.0, -1.0, -10.0, -190.0, -400.0])
def test_combined_allowable_never_exceeds_the_unfactored_capacity(d_over_t, L_mm, sigma_mpa):
    r = dnv_f101_combined_loading(
        **{**SESAM, "d": d_over_t * SESAM["t"], "L": L_mm * MM,
           "sigma_L_psi": sigma_mpa * MPA_TO_PSI},
    )
    psf = dnv_f101_psf(
        SESAM["D"], SESAM["t"], d_over_t * SESAM["t"], L_mm * MM, SESAM["smts_psi"],
        std_rel_depth=0.078, gamma_m=0.85, gamma_d=1.275, epsilon_d=0.964,
    )
    intact = 2 * SESAM["t"] * SESAM["smts_psi"] / (SESAM["D"] - SESAM["t"])
    assert 0.0 <= r.allowable_pressure_psi <= r.p_corr_psi
    assert r.p_corr_psi <= 0.85 * intact
    assert r.allowable_pressure_psi <= psf.capacity_pressure_psi


# --- compression limit, denominator and geometry are separate outcomes -----
def _compression_limit_psi():
    r = dnv_f101_combined_loading(**SESAM)
    return SESAM["xi"] * SESAM["smts_psi"] * r.A_r


# Area ratio from the published dimensions, independent of the code:
# A_r = 1 - (4.78 / 19.1) x 50.00 / (pi x 812.8) = 0.99509961.
SESAM_A_R = 1.0 - (4.78 / 19.1) * 50.00 / (math.pi * 812.8)
SESAM_COMPRESSION_LIMIT_MPA = 418.91146  # 0.85 x 495.264 x A_r
SESAM_COMPRESSION_LIMIT_XI030_MPA = 147.85110  # 0.30 x 495.264 x A_r


def test_compression_limits_against_published_dimensions():
    assert SESAM_A_R == pytest.approx(0.99509961, abs=5e-9)
    assert 0.85 * 495.264 * SESAM_A_R == pytest.approx(
        SESAM_COMPRESSION_LIMIT_MPA, abs=5e-6)
    assert 0.30 * 495.264 * SESAM_A_R == pytest.approx(
        SESAM_COMPRESSION_LIMIT_XI030_MPA, abs=5e-6)
    r = dnv_f101_combined_loading(**SESAM)
    assert r.A_r == pytest.approx(SESAM_A_R, rel=1e-12)
    assert _compression_limit_psi() / MPA_TO_PSI == pytest.approx(
        SESAM_COMPRESSION_LIMIT_MPA, abs=5e-6)


def test_compression_exactly_at_the_limit_has_its_own_flag():
    limit = _compression_limit_psi()
    r = dnv_f101_combined_loading(**{**SESAM, "sigma_L_psi": -limit}, maop_psi=100.0)
    assert r.details["H1_numerator"] == 0.0
    assert r.H1 == 0.0
    assert r.allowable_pressure_psi == 0.0
    assert r.acceptable is False
    assert r.governing == "compression_limit"
    assert DNV_F101_COMPRESSION_LIMIT_FLAG in r.applicability.flags
    assert DNV_F101_H1_DENOMINATOR_FLAG not in r.applicability.flags
    # The limit for this case is 418.91146 MPa compression (published dimensions).
    assert limit / MPA_TO_PSI == pytest.approx(SESAM_COMPRESSION_LIMIT_MPA, abs=5e-6)


def test_compression_just_inside_the_limit_keeps_a_capacity():
    r = dnv_f101_combined_loading(
        **{**SESAM, "sigma_L_psi": -0.999 * _compression_limit_psi()})
    assert 0.0 < r.H1 < 0.01
    assert r.governing == "longitudinal_compression"
    assert DNV_F101_COMPRESSION_LIMIT_FLAG not in r.applicability.flags


def test_compression_beyond_the_limit_fails_closed():
    r = dnv_f101_combined_loading(
        **{**SESAM, "sigma_L_psi": -1.5 * _compression_limit_psi()}, maop_psi=100.0)
    assert r.governing == "compression_limit"
    assert r.acceptable is False
    assert DNV_F101_COMPRESSION_LIMIT_FLAG in r.applicability.flags


def _denominator_zero_xi():
    r = dnv_f101_combined_loading(**SESAM)
    fd, Q = r.details["factored_depth"], r.details["Q"]
    ratio = (1 - fd) / (1 - fd / Q)
    return 0.85 * ratio / (2 * r.A_r)  # gamma_m R / (2 A_r)


def test_low_xi_denominator_is_not_reported_as_overload():
    # Review case: xi 0.30, sigma_L -1 MPa.  Denominator -0.20604 with the
    # published inputs (-0.20660 with the old rounded fixture); the
    # compression limit is xi f_u A_r = 147.85110 MPa, far from -1 MPa.
    r = dnv_f101_combined_loading(
        **{**SESAM, "xi": 0.30, "sigma_L_psi": -1.0 * MPA_TO_PSI}, maop_psi=100.0)
    assert 0.30 * SESAM["smts_psi"] * r.A_r / MPA_TO_PSI == pytest.approx(
        SESAM_COMPRESSION_LIMIT_XI030_MPA, abs=5e-6)
    assert r.details["H1_denominator"] == pytest.approx(-0.20604, abs=5e-5)
    assert r.details["H1_numerator"] > 0.0
    assert r.governing == "h1_denominator"
    assert DNV_F101_H1_DENOMINATOR_FLAG in r.applicability.flags
    assert DNV_F101_COMPRESSION_LIMIT_FLAG not in r.applicability.flags
    assert r.allowable_pressure_psi == 0.0
    assert r.acceptable is False


def test_denominator_limit_either_side():
    xi0 = _denominator_zero_xi()
    below = dnv_f101_combined_loading(
        **{**SESAM, "xi": xi0 * (1 - 1e-9), "sigma_L_psi": -1.0 * MPA_TO_PSI})
    assert below.governing == "h1_denominator"
    assert DNV_F101_H1_DENOMINATOR_FLAG in below.applicability.flags
    above = dnv_f101_combined_loading(
        **{**SESAM, "xi": xi0 * (1 + 1e-6), "sigma_L_psi": -1.0 * MPA_TO_PSI})
    assert above.details["H1_denominator"] > 0.0
    assert DNV_F101_H1_DENOMINATOR_FLAG not in above.applicability.flags
    # H1 is large here; the pressure-only allowable still caps the result.
    assert above.allowable_pressure_psi == pytest.approx(above.p_corr_psi)


def test_no_remaining_section_is_invalid_geometry():
    with pytest.raises(ValueError, match="no remaining cross-section"):
        dnv_f101_combined_loading(
            **{**SESAM, "d": SESAM["t"], "c": math.pi * SESAM["D"]})


def test_width_greater_than_length_is_flagged():
    wide = dnv_f101_combined_loading(**{**SESAM, "c": 1.01 * SESAM["L"]}, maop_psi=100.0)
    assert DNV_F101_COMBINED_GEOMETRY_FLAG in wide.applicability.flags
    assert wide.acceptable is None
    equal = dnv_f101_combined_loading(**{**SESAM, "c": SESAM["L"]})
    assert DNV_F101_COMBINED_GEOMETRY_FLAG not in equal.applicability.flags


@pytest.mark.parametrize(
    "override",
    [{"xi": 0.0}, {"xi": 1.2}, {"xi": float("nan")}, {"c": -1.0}, {"c": 1e4},
     {"sigma_L_psi": float("inf")}],
)
def test_combined_loading_refuses_bad_inputs(override):
    with pytest.raises(ValueError):
        dnv_f101_combined_loading(**{**SESAM, **override})


def test_combined_loading_requires_xi():
    kwargs = {k: v for k, v in SESAM.items() if k != "xi"}
    with pytest.raises(TypeError):
        dnv_f101_combined_loading(**kwargs)


NON_REAL = [True, np.bool_(True), None, "1.0", "abc", complex(1.0, 0.0),
            timedelta(days=1), datetime(2026, 1, 1), np.ma.masked]
INPUTS = ["D", "t", "d", "L", "c", "smts_psi", "sigma_L_psi", "xi", "std_rel_depth"]


@pytest.mark.parametrize("name", INPUTS + ["maop_psi"])
@pytest.mark.parametrize("bad", NON_REAL, ids=repr)
def test_combined_loading_refuses_non_real_inputs(name, bad):
    if name == "maop_psi" and bad is None:
        return  # None means no MAOP given
    with pytest.raises(TypeError, match=name):
        dnv_f101_combined_loading(**{**SESAM, name: bad})


@pytest.mark.parametrize("name", INPUTS + ["maop_psi"])
def test_combined_loading_refuses_nan(name):
    with pytest.raises(ValueError, match=name):
        dnv_f101_combined_loading(**{**SESAM, name: float("nan")})


def test_combined_loading_accepts_numpy_scalars():
    ints = dict(D=np.int32(32), t=np.int64(1), d=np.int32(0), L=np.int32(8),
                c=np.int32(2), smts_psi=np.int32(70_000), sigma_L_psi=np.int32(-5_000))
    r = dnv_f101_combined_loading(**ints, xi=np.float32(0.85), std_rel_depth=0.08,
                                  gamma_m=0.74, gamma_d=1.28, epsilon_d=1.0)
    py = dnv_f101_combined_loading(D=32.0, t=1.0, d=0.0, L=8.0, c=2.0, smts_psi=70_000.0,
                                   sigma_L_psi=-5_000.0, xi=float(np.float32(0.85)),
                                   std_rel_depth=0.08, gamma_m=0.74, gamma_d=1.28,
                                   epsilon_d=1.0)
    assert r.allowable_pressure_psi == py.allowable_pressure_psi


# --- Tensile longitudinal stress is outside the 2010 RP (review round 2) ----
# Sec. 1.7 (p.6): combined pressure and tensile longitudinal (or bending) loads
# are outside the scope of the RP; Sec. 8.3 refers to other documents.  The
# pressure-only value is kept, but no pass is reported.  EX3 p_corr is
# 8.34153 N/mm2, above the 8.0 N/mm2 MAOP used here.
@pytest.mark.parametrize("sigma_mpa", [300.0, 5000.0, 5e-324])
def test_tensile_longitudinal_stress_is_not_a_pass(sigma_mpa):
    r = dnv_f101_combined_loading(
        **{**EX3, "sigma_L_psi": sigma_mpa * MPA_TO_PSI}, maop_psi=8.0 * MPA_TO_PSI)
    assert r.H1 == 1.0
    assert r.allowable_pressure_psi == r.p_corr_psi
    assert r.p_corr_psi / MPA_TO_PSI == pytest.approx(8.34153, abs=5e-6)
    assert DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG in r.applicability.flags
    i = r.applicability.flags.index(DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG)
    assert "Sec. 1.7" in r.applicability.notes[i]
    assert r.acceptable is None
    assert r.details["acceptance_status"] == "not_evaluated_outside_applicability"


def test_tensile_longitudinal_stress_with_2010_tables_is_not_a_pass():
    r = dnv_f101_combined_loading(
        **{**_table_kwargs(), "sigma_L_psi": 300.0 * MPA_TO_PSI}, maop_psi=1000.0,
        edition="2010", safety_class="normal", measurement_method="relative",
    )
    assert r.allowable_pressure_psi > 1000.0
    assert r.acceptable is None
    assert DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG in r.applicability.flags


def test_tensile_longitudinal_stress_shortfall_is_still_a_failure():
    r = dnv_f101_combined_loading(
        **{**EX3, "sigma_L_psi": 300.0 * MPA_TO_PSI}, maop_psi=9.0 * MPA_TO_PSI)
    assert r.acceptable is False
    assert r.details["acceptance_status"] == "fails_computed_allowable"


@pytest.mark.parametrize("zero", [0.0, -0.0, 0, np.int32(0), np.float64(-0.0)])
def test_zero_longitudinal_stress_is_the_pressure_only_pass(zero):
    r = dnv_f101_combined_loading(**{**EX3, "sigma_L_psi": zero}, maop_psi=8.0 * MPA_TO_PSI)
    assert r.H1 == 1.0
    assert DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG not in r.applicability.flags
    assert r.acceptable is True


def test_tensile_numpy_integer_stress_is_not_a_pass():
    r = dnv_f101_combined_loading(
        **{**EX3, "sigma_L_psi": np.int32(40_000)}, maop_psi=8.0 * MPA_TO_PSI)
    assert r.acceptable is None
    assert DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG in r.applicability.flags


@pytest.mark.parametrize("bad", [np.timedelta64(1, "D"), np.datetime64("2026-01-01")])
def test_numpy_time_values_are_refused_for_sigma_L(bad):
    with pytest.raises(TypeError, match="sigma_L_psi"):
        dnv_f101_combined_loading(**{**EX3, "sigma_L_psi": bad})


@pytest.mark.parametrize("name", ["sigma_L_psi", "d", "L", "c", "std_rel_depth", "epsilon_d"])
def test_combined_rejects_underflow_to_zero(name):
    # A positive stress must never become a zero-stress pass. A negative
    # depth, length or sizing input must never become a valid zero.
    tiny = Decimal("1e-1000")
    value = tiny if name == "sigma_L_psi" else -tiny
    inputs = dict(EX3, d=0, c=0) if name == "L" else EX3
    with pytest.raises(ValueError, match=name):
        dnv_f101_combined_loading(**{**inputs, name: value}, maop_psi=100.0)


@pytest.mark.parametrize("geometry", [
    dict(D=1e306, t=1e305, L=1e305, c=1e304),  # infinite intact pressure
    dict(D=1e160, t=1e159, d=5e158, L=1e160),  # D*t overflows, Q collapses to 1
    dict(D=1e-160, t=1e-166, d=0, c=0),  # D*t rounds to zero
    dict(L=1e308),  # squared length ratio overflows
    dict(smts_psi=5e-324, xi=0.1),  # zero compression divisor
    dict(D=10, t=1, d=0.8, L=32, c=10 * math.pi, gamma_d=1, epsilon_d=0, xi=5e-324),
])
def test_combined_rejects_unrepresentable_intermediates(geometry):
    with pytest.raises(ValueError):
        dnv_f101_combined_loading(**{**EX3, **geometry}, maop_psi=100.0)


def test_combined_exact_h1_denominator_limit_cannot_pass():
    # Sec. 4.3 synthetic boundary. Q = 2, R = 2/3, A_r = 1.
    # 1 - 0.60 / (2 * 0.20) * (2/3) = 0, rounded to +2.22e-16.
    r = dnv_f101_combined_loading(
        31, 3, 1.5, 30, 0, 70000, -1, xi=0.20, std_rel_depth=0,
        gamma_m=0.60, gamma_d=1, epsilon_d=0, maop_psi=100,
    )
    assert r.allowable_pressure_psi == 0
    assert r.acceptable is False
    assert DNV_F101_H1_DENOMINATOR_FLAG in r.applicability.flags


def test_combined_exact_compression_limit_cannot_pass():
    # A_r = 1, xi * f_u = 0.81 * 70000 = 56700 psi exactly in decimal.
    r = dnv_f101_combined_loading(
        31, 3, 1.5, 30, 0, 70000, -56700, xi=0.81, std_rel_depth=0,
        gamma_m=0.74, gamma_d=1, epsilon_d=0, maop_psi=1e-14,
    )
    assert r.allowable_pressure_psi == 0
    assert r.acceptable is False
    assert DNV_F101_COMPRESSION_LIMIT_FLAG in r.applicability.flags


def test_tensile_scope_flag_survives_zero_pressure_capacity():
    r = dnv_f101_combined_loading(
        **GAMMA_D_ONE, epsilon_d=2.0, c=0.1, sigma_L_psi=1.0, xi=0.85)
    assert r.governing == "factored_depth_limit"
    assert r.acceptable is False
    assert DNV_F101_FACTORED_DEPTH_FLAG in r.applicability.flags
    assert DNV_F101_TENSILE_OUT_OF_SCOPE_FLAG in r.applicability.flags


@pytest.mark.parametrize("bad", [True, None, "1", math.nan])
def test_part5_folias_requires_finite_lambda(bad):
    with pytest.raises((TypeError, ValueError), match="lambda"):
        part5_folias_mt(bad)


@pytest.mark.parametrize("bad", [True, None, "1", math.nan, math.inf])
def test_part5_shell_parameter_requires_finite_length(bad):
    with pytest.raises((TypeError, ValueError), match="^s "):
        part5_shell_parameter(12, 0.5, bad)


def test_shell_parameter_product_does_not_wrap():
    lam = part5_shell_parameter(np.uint8(90), np.uint8(3), 10)
    assert lam == pytest.approx(12.85 / math.sqrt(270))


def test_unsigned_consumed_ligament_cannot_pass():
    # 1 - 2 = -1 in, not 255 in.
    with pytest.raises(ValueError, match="ligament"):
        api579_part5_longitudinal_rsf(12, 1, 5, np.uint8(1), FCA=np.uint8(2))


def test_mean_diameter_must_leave_a_bore():
    # Inside diameter = Dm - t = 0.
    with pytest.raises(ValueError, match="geometry"):
        api579_part5_circumferential_netsection(1, 1, 0.2, 1, 50000, s=1)


def test_longitudinal_rsf_keeps_precision_at_acceptance_limit():
    # Same cylinder as the golden case, Rt = 0.375/0.500 = 0.75.
    result = api579_part5_longitudinal_rsf(39, np.float16(0.5), 6, 0.375, MAWP_psi=1000)
    rsf = 0.75 / (1 - 0.25 / 1.5019089591652444)
    assert result.acceptable is False
    assert result.rsf == pytest.approx(rsf, rel=1e-12)
    assert result.mawp_reduced_psi == pytest.approx(1000 * rsf / 0.90)


def test_netsection_lost_fraction_preserves_remaining_wall():
    # Full circumference, d/t = (191/256)/(192/256), leaving 1/192.
    result = api579_part5_circumferential_netsection(
        10, np.float16(0.75), np.float16(191 / 256), 10 * math.pi, 60000, s=16
    )
    assert result.allowable_axial_stress_psi == pytest.approx(60000 / 192)


def test_netsection_flow_stress_does_not_overflow_with_half_precision_diameter():
    result = api579_part5_circumferential_netsection(np.float16(10), 0.5, 0.25, 15, 80000, s=8)
    # Lost fraction = (0.25/0.5) * 15/(10 pi) = 0.75/pi.
    assert result.allowable_axial_stress_psi == pytest.approx(80000 * (1 - 0.75 / math.pi))


def test_extent_screen_keeps_width_above_half_precision_limit():
    # 2 * 3 * (7/8) / (3/4) = 7 in, less than the measured width.
    result = api579_part5_circumferential_netsection(
        10, 0.5, 0.25, 7.001, 60000, s=3, E_L=np.float16(0.875), E_C=np.float16(0.75)
    )
    assert result.level1_screen_ok is False


def test_part5_rejects_duration_as_pressure():
    with pytest.raises(ValueError, match="MAWP_psi"):
        api579_part5_longitudinal_rsf(39, 0.5, 6, 0.47, MAWP_psi=np.timedelta64(1000, "ns"))


def test_part5_rejects_duration_as_stress():
    with pytest.raises(ValueError, match="sigma_flow_psi"):
        api579_part5_circumferential_netsection(10, 0.5, 0.25, 15, np.timedelta64(80000, "ns"), s=8)
