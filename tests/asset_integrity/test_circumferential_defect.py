# ABOUTME: Tests for circumferential / combined-loading metal-loss FFS — API 579-1
# ABOUTME: Part 5 longitudinal RSF + circumferential net-section golden values; DNV combined loading H1.
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.asset_integrity.circumferential_defect import (
    api579_part5_circumferential_netsection,
    api579_part5_longitudinal_rsf,
    dnv_f101_combined_loading,
    part5_folias_mt,
    part5_shell_parameter,
)
from digitalmodel.asset_integrity.dnv_rp_f101 import dnv_f101_psf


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
# 3) DNV-RP-F101 Sec. 3.7.4 combined loading (Part A, H1)
# ===========================================================================
MPA_TO_PSI = 145.0377377
# DNV Sesam RP-F101 user manual, Part A "combined loading" example: 171.6 bar
# pressure-only reduced to 163.31 bar at sigma_L = -190 MPa, i.e. H1 = 0.9517.
# Geometry D 812.8 mm, t 19.1 mm, d/t 0.25, L 200 mm, theta = 0.02,
# gamma_m 0.85, gamma_d 1.275, f_u 495.26 MPa, (d/t)* = 0.325.
SESAM = dict(
    D=812.8 / 25.4,
    t=19.1 / 25.4,
    d=0.25 * 19.1 / 25.4,
    L=200.0 / 25.4,
    c=0.02 * math.pi * 812.8 / 25.4,
    smts_psi=495.26 * MPA_TO_PSI,
    sigma_L_psi=-190.0 * MPA_TO_PSI,
    xi=0.85,
    std_rel_depth=0.075,
    gamma_m=0.85,
    gamma_d=1.275,
    epsilon_d=1.0,
)


def test_combined_loading_h1_matches_sesam_worked_example():
    r = dnv_f101_combined_loading(**SESAM)
    assert r.theta == pytest.approx(0.02)
    assert r.A_r == pytest.approx(1 - 0.25 * 0.02)
    assert r.details["d_over_t_star"] == pytest.approx(0.325)
    # Published: 163.31 / 171.6 = 0.95169 (both pressures rounded).
    assert r.H1 == pytest.approx(163.31 / 171.6, abs=5e-4)
    assert r.governing == "longitudinal_compression"
    assert r.allowable_pressure_psi == pytest.approx(r.p_corr_psi * r.H1)


def test_combined_loading_h1_hand_value():
    # Hand calculation of the Sesam case:
    # Q = sqrt(1 + 0.31 (200/sqrt(812.8*19.1))^2) = 1.341171
    # R = (1 - 1.275*0.325)/(1 - 1.275*0.325/Q) = 0.585625/0.691035 = 0.847461
    # num = 1 - 190/(0.85*495.26*0.995) = 0.546394
    # den = 1 - 0.85/(2*0.85*0.995) * R = 0.574140
    # H1 = 0.951674
    Q = math.sqrt(1 + 0.31 * (200 / math.sqrt(812.8 * 19.1)) ** 2)
    R = (1 - 1.275 * 0.325) / (1 - 1.275 * 0.325 / Q)
    num = 1 - 190 / (0.85 * 495.26 * 0.995)
    den = 1 - 0.85 / (2 * 0.85 * 0.995) * R
    assert num / den == pytest.approx(0.951674, abs=2e-6)
    assert dnv_f101_combined_loading(**SESAM).H1 == pytest.approx(num / den, rel=1e-9)


def test_combined_loading_pressure_only_base_is_part_a_psf():
    r = dnv_f101_combined_loading(**SESAM)
    psf = dnv_f101_psf(
        SESAM["D"], SESAM["t"], SESAM["d"], SESAM["L"], SESAM["smts_psi"],
        std_rel_depth=0.075, gamma_m=0.85, gamma_d=1.275, epsilon_d=1.0,
    )
    assert r.p_corr_psi == pytest.approx(psf.allowable_pressure_psi)
    # 171.7 bar at this geometry (the manual prints 171.6).
    assert r.p_corr_psi / MPA_TO_PSI * 10 == pytest.approx(171.71, abs=0.01)


def test_combined_loading_tensile_stress_has_no_reduction():
    r = dnv_f101_combined_loading(**{**SESAM, "sigma_L_psi": 10_000.0})
    assert r.H1 == 1.0
    assert r.allowable_pressure_psi == pytest.approx(r.p_corr_psi)
    assert r.governing == "pressure_only"


def test_combined_loading_small_compression_never_raises_allowable():
    # H1 > 1 at small compression; the pressure-only allowable still governs.
    r = dnv_f101_combined_loading(**{**SESAM, "sigma_L_psi": -1000.0})
    assert r.H1 > 1.0
    assert r.allowable_pressure_psi == pytest.approx(r.p_corr_psi)
    assert r.governing == "pressure_only"


def test_combined_loading_compression_beyond_limit_fails_closed():
    limit = 0.85 * SESAM["smts_psi"] * (1 - 0.25 * 0.02)
    r = dnv_f101_combined_loading(
        **{**SESAM, "sigma_L_psi": -1.01 * limit}, maop_psi=100.0
    )
    assert r.H1 == 0.0
    assert r.allowable_pressure_psi == 0.0
    assert r.acceptable is False
    assert r.governing == "compression_limit"
    assert r.applicability.flags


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


def test_combined_loading_maop_verdict():
    r = dnv_f101_combined_loading(**SESAM, maop_psi=2000.0)
    assert r.allowable_pressure_psi > 2000.0
    assert r.acceptable is True
    r = dnv_f101_combined_loading(**SESAM, maop_psi=2400.0)
    assert r.allowable_pressure_psi < 2400.0 < r.p_corr_psi
    assert r.acceptable is False