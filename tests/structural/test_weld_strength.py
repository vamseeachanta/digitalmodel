"""Weld strength checks against hand calculations and one public example."""

import math

import numpy as np
import pytest

from digitalmodel.structural.weld_strength import (
    AWS_COEFFICIENTS,
    EN_BETA_W,
    WeldGeometry,
    WeldLoads,
    aws_d11_asd,
    aws_d11_lrfd,
    en1993_directional,
    en1993_directional_stress_check,
    weld_strength,
)

KSI = 6.894757
KIP_PER_IN = 175.126836  # N/mm
E70 = 70 * KSI


def test_aws_longitudinal_fillet_strength_per_sixteenth():
    """Hand: 1/16 in leg, 1 in long, E70, on the throat 0.70711/16 in.

    ASD  0.30 x 70 x 0.04419 = 0.928 kip/in
    LRFD 0.75 x 0.60 x 70 x 0.04419 = 1.392 kip/in
    """
    g = WeldGeometry("fillet", 25.4 / 16, 254.0)
    load = WeldLoads(parallel_kn=1.0)
    asd = aws_d11_asd(g, load, E70).capacity_kn * 1e3 / 254.0 / KIP_PER_IN
    lrfd = aws_d11_lrfd(g, load, E70).capacity_kn * 1e3 / 254.0 / KIP_PER_IN
    assert asd == pytest.approx(0.928, abs=5e-4)
    assert lrfd == pytest.approx(1.392, abs=5e-4)


def test_aws_double_fillet_hand_calculation():
    """Two 8 mm fillets, 200 mm long, 200 kN, F_EXX = 480 MPa.

    throat 8/sqrt(2) = 5.657 mm, area 2 x 200 x 5.657 = 2262.7 mm2
    stress 200e3/2262.7 = 88.39 MPa, allowable 0.30 x 480 = 144 MPa
    """
    g = WeldGeometry("fillet", 8.0, 200.0, 2)
    r = aws_d11_asd(g, WeldLoads(parallel_kn=200.0), 480.0)
    assert r.demand_mpa == pytest.approx(88.39, abs=0.01)
    assert r.resistance_mpa == pytest.approx(144.0)
    assert r.utilization == pytest.approx(0.6138, abs=1e-4)
    assert r.capacity_kn == pytest.approx(325.8, abs=0.1)
    assert r.status == "PASS"


@pytest.mark.parametrize(
    "par, trans, factor",
    [(1.0, 0.0, 1.0), (1.0, 1.0, 1.0 + 0.5 * math.sin(math.pi / 4) ** 1.5), (0.0, 1.0, 1.5)],
)
def test_aws_directional_increase(par, trans, factor):
    """Clause 2.14.4: 1.0 + 0.50 sin^1.5(theta) at 0, 45 and 90 degrees."""
    g = WeldGeometry("fillet", 8.0, 200.0, 2)
    load = WeldLoads(parallel_kn=100 * par, transverse_kn=100 * trans)
    plain = aws_d11_asd(g, load, 480.0)
    raised = aws_d11_asd(g, load, 480.0, directional_increase=True)
    assert raised.capacity_kn / plain.capacity_kn == pytest.approx(factor)


def test_aws_directional_increase_rejected_with_moment():
    g = WeldGeometry("fillet", 8.0, 200.0, 2)
    with pytest.raises(ValueError, match="2.14.4"):
        aws_d11_asd(g, WeldLoads(normal_kn=1, moment_knm=1), 480.0, directional_increase=True)


def test_aws_short_fillet_effective_size():
    """Clause 2.4.2.3: 20 mm long, 8 mm leg -> effective leg 5 mm."""
    r = aws_d11_asd(WeldGeometry("fillet", 8.0, 20.0), WeldLoads(parallel_kn=5.0), 480.0)
    assert r.details["throat_mm"] == pytest.approx(5.0 / math.sqrt(2))
    assert any("2.4.2.3" in w for w in r.warnings)


@pytest.mark.parametrize(
    "load, asd_mpa, lrfd_mpa",
    [
        # F_EXX = 480, F_y = 250. ASD min(0.30x480=144, 0.60x250=150) = 144;
        # LRFD min(0.80x0.60x480=230.4, 0.90x250=225) = 225
        (WeldLoads(normal_kn=100), 144.0, 225.0),
        # ASD min(0.50x480=240, 0.60x250=150) = 150; LRFD 0.90x250 = 225
        (WeldLoads(normal_kn=-100), 150.0, 225.0),
        # ASD min(0.30x480=144, 0.40x250=100) = 100; LRFD 0.75x0.60x480 = 216
        (WeldLoads(parallel_kn=100), 100.0, 216.0),
    ],
)
def test_aws_pjp_resistances(load, asd_mpa, lrfd_mpa):
    g = WeldGeometry("pjp_groove", 10.0, 300.0)
    asd = aws_d11_asd(g, load, 480.0, 250.0)
    lrfd = aws_d11_lrfd(g, load, 480.0, 250.0)
    assert asd.demand_mpa == pytest.approx(100e3 / 3000)
    assert asd.resistance_mpa == pytest.approx(asd_mpa)
    assert lrfd.resistance_mpa == pytest.approx(lrfd_mpa)


def test_aws_pjp_combined_is_root_sum_of_squares():
    g = WeldGeometry("pjp_groove", 10.0, 300.0)
    r = aws_d11_asd(g, WeldLoads(normal_kn=100, parallel_kn=100), 480.0, 250.0)
    # 33.33 MPa each: hypot(33.33/144, 33.33/100) = 0.4059
    assert r.utilization == pytest.approx(0.4059, abs=1e-4)
    assert any("engineering assumption" in w for w in r.warnings)


def test_aws_pjp_needs_base_metal_yield():
    with pytest.raises(ValueError, match="fy_base_mpa"):
        aws_d11_asd(WeldGeometry("pjp_groove", 10, 300), WeldLoads(normal_kn=1), 480.0)


def test_en_directional_public_example():
    """Politehnica University of Timisoara, 'Application 6', Part 2
    (www.ct.upt.ro/studenti/cursuri/neagu/Application6.pdf).

    Two welds a = 10 mm, l = 500 mm, S355 with f_u = 520 MPa, N = 100 kN,
    M = 180 kNm. The example evaluates tau_par with 12 000 daN (120 kN), puts
    N and M on sigma_perp and reports 2161 + 100 = 2261 daN/cm2, an equivalent
    stress of 2271 daN/cm2 and a limit of 4622 daN/cm2. Stresses normal to the
    throat correspond to the pjp_groove geometry here.

    The example's second limit is f_u/gamma_M2 = 416 MPa. Expression (4.1) of the
    amended standard has 0.9 f_u/gamma_M2 = 374.4 MPa, which is used here.
    """
    g = WeldGeometry("pjp_groove", 10.0, 500.0, 2)
    load = WeldLoads(parallel_kn=120.0, normal_kn=100.0, moment_knm=180.0)
    r = en1993_directional(g, load, 520.0, "S355", deduct_end_craters=False)
    assert r.details["sigma_perp_mpa"] == pytest.approx(226.1, abs=0.15)
    assert r.details["tau_parallel_mpa"] == pytest.approx(12.0)
    parts = en1993_directional_stress_check(226.1, 0.0, 12.0, 520.0, 0.9)
    (eq, limit), (sigma, sigma_limit) = parts.values()
    assert eq == pytest.approx(227.1, abs=0.1)
    assert limit == pytest.approx(462.2, abs=0.1)
    assert sigma_limit == pytest.approx(374.4)
    # 226/374.4 exceeds 227/462.2, so the second criterion governs
    assert r.utilization == pytest.approx(226.0 / 374.4, abs=1e-6)


def test_en_transverse_fillet_against_longitudinal():
    """Hand, 45 degree throat: sigma_perp = tau_perp = P/(sqrt(2) a l), so the
    equivalent stress is sqrt(2) P/(a l) against sqrt(3) P/(a l) for a
    longitudinal load. Capacity ratio sqrt(3/2) = 1.2247."""
    g = WeldGeometry("fillet", 8.0, 200.0, 2)
    long = en1993_directional(g, WeldLoads(parallel_kn=100), 490.0, "S355")
    for load in (WeldLoads(transverse_kn=100), WeldLoads(normal_kn=100)):
        trans = en1993_directional(g, load, 490.0, "S355")
        assert trans.capacity_kn / long.capacity_kn == pytest.approx(math.sqrt(1.5))


def test_en_longitudinal_fillet_hand_calculation():
    """a = 5.657 mm, l_eff = 200 - 2a = 188.69 mm, two welds, 200 kN.

    tau_par = 200e3/(2 x 188.69 x 5.657) = 93.69 MPa, x sqrt(3) = 162.27 MPa
    limit 490/(0.9 x 1.25) = 435.56 MPa, utilization 0.3726
    """
    g = WeldGeometry("fillet", 8.0, 200.0, 2)
    r = en1993_directional(g, WeldLoads(parallel_kn=200), 490.0, "S355")
    assert r.demand_mpa == pytest.approx(162.27, abs=0.02)
    assert r.utilization == pytest.approx(0.3726, abs=1e-4)


def test_en_combined_fillet_checks_both_sides_of_the_plate():
    """Normal and transverse loads both positive or opposite give one result."""
    g = WeldGeometry("fillet", 8.0, 200.0, 2)
    a = en1993_directional(g, WeldLoads(normal_kn=80, transverse_kn=50), 490, "S355")
    b = en1993_directional(g, WeldLoads(normal_kn=80, transverse_kn=-50), 490, "S355")
    assert a.utilization == pytest.approx(b.utilization)


def test_en_single_fillet_takes_the_loaded_side_from_the_transverse_sign():
    """Single 8 mm fillet, 200 mm long, f_u 490, S355, N = 220 kN, T = +/-220 kN.

    Hand: a = 8/sqrt(2) = 5.657 mm; l_eff = 200 - 2a = 188.686 mm;
    N/l = T/l = 220e3/188.686 = 1165.96 N/mm. Limits: f_u/(beta_w gamma_M2)
    = 490/(0.9 x 1.25) = 435.56 MPa; 0.9 f_u/gamma_M2 = 352.80 MPa.
    T > 0 points to the fillet side: sigma = 0, tau = 2 x 1165.96/sqrt(2)/a
    = 291.50 MPa; equivalent = sqrt(3) x 291.50 = 504.89 MPa; u = 1.1592.
    T < 0: sigma = 291.50 MPa, tau = 0; first criterion 291.50/435.56 = 0.6693,
    second 291.50/352.80 = 0.8262, which governs.
    """
    g = WeldGeometry("fillet", 8.0, 200.0, 1)
    pos = en1993_directional(g, WeldLoads(normal_kn=220, transverse_kn=220), 490, "S355")
    neg = en1993_directional(g, WeldLoads(normal_kn=220, transverse_kn=-220), 490, "S355")
    assert pos.utilization == pytest.approx(1.1592, abs=1e-4)
    assert pos.governing.startswith("equivalent")
    assert pos.details["sigma_perp_mpa"] == pytest.approx(0.0, abs=1e-9)
    assert neg.utilization == pytest.approx(0.8262, abs=1e-4)
    assert neg.governing.startswith("sigma_perp")
    assert neg.details["tau_perp_mpa"] == pytest.approx(0.0, abs=1e-9)
    pair = en1993_directional(
        WeldGeometry("fillet", 8.0, 200.0, 2),
        WeldLoads(normal_kn=440, transverse_kn=-440), 490, "S355",
    )
    assert pair.utilization == pytest.approx(pos.utilization)


@pytest.mark.parametrize(
    "size, length, clause", [(8.0, 40.0, "4.5.1"), (4.0, 200.0, "4.5.2")]
)
def test_en_minimum_dimensions(size, length, clause):
    with pytest.raises(ValueError, match=clause):
        en1993_directional(
            WeldGeometry("fillet", size, length), WeldLoads(parallel_kn=1), 490, "S355"
        )


def test_en_unknown_grade_needs_beta_w():
    g, load = WeldGeometry("fillet", 8, 200), WeldLoads(parallel_kn=1)
    with pytest.raises(ValueError, match="beta_w"):
        en1993_directional(g, load, 700, "S690")
    assert en1993_directional(g, load, 700, beta_w=1.0).status == "PASS"


def test_weld_strength_reports_every_code_with_references():
    out = weld_strength(
        WeldGeometry("fillet", 8.0, 200.0, 2), WeldLoads(parallel_kn=200.0),
        fexx_mpa=480.0, fu_base_mpa=490.0, steel_grade="S355",
        lrfd_load_factor=1.5, en_load_factor=1.4,
    )
    assert set(out) == {"aws_d11_asd", "aws_d11_lrfd", "en1993_1_8"}
    # 0.45/0.30 = 1.5 cancels the LRFD load factor of 1.5
    assert out["aws_d11_lrfd"].utilization == pytest.approx(out["aws_d11_asd"].utilization)
    assert out["en1993_1_8"].utilization == pytest.approx(1.4 * 0.3726, abs=2e-4)
    for check in out.values():
        assert check.references
        assert check.to_dict()["load_multiplier"] == pytest.approx(1 / check.utilization)


def test_every_coefficient_has_locator_and_status():
    for c in (*AWS_COEFFICIENTS.values(), *EN_BETA_W.values()):
        assert "Table" in c.reference or "clause" in c.reference
        assert "to verify" in c.status


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf])
def test_invalid_geometry_rejected(bad):
    with pytest.raises(ValueError):
        WeldGeometry("fillet", bad, 100.0)


def test_zero_load_rejected():
    with pytest.raises(ValueError, match="non-zero"):
        WeldLoads()


@pytest.mark.parametrize("bad", [np.True_, np.array(2), np.array(1.0), 2.0 + 0j])
def test_n_welds_refuses_numpy_booleans_and_arrays(bad):
    with pytest.raises(ValueError, match="n_welds"):
        WeldGeometry("fillet", 6.0, 100.0, n_welds=bad)


def test_numpy_integer_dimensions_accepted():
    g = WeldGeometry("fillet", np.int32(6), np.int32(100), n_welds=np.int32(2))
    assert g.throat_mm == pytest.approx(6 / math.sqrt(2))


@pytest.mark.parametrize("bad", [True, np.True_, np.array(6.0)])
def test_dimensions_refuse_booleans_and_arrays(bad):
    with pytest.raises(TypeError):
        WeldGeometry("fillet", bad, 100.0)


@pytest.mark.parametrize("bad", [True, np.True_, np.array(1.0)])
def test_loads_refuse_booleans_and_arrays(bad):
    with pytest.raises(TypeError):
        WeldLoads(parallel_kn=bad)
