"""Hand-worked checks of the pipe girth-weld SCF functions (DNV-RP-C203 / BS 7910 forms)."""
import math

import pytest

from digitalmodel.fatigue import pipe_weld_scf as P


def test_misalignment_parts():
    assert P.wall_thickness_eccentricity(22.0, 18.0) == pytest.approx(2.0)
    assert P.fit_up_ovality_eccentricity(1, 1.5) == pytest.approx(3.0)
    assert P.fit_up_ovality_eccentricity(2, 1.5) == pytest.approx(1.5)
    assert P.fit_up_ovality_eccentricity(3, 1.5) == pytest.approx(0.75)
    assert P.fit_up_ovality_eccentricity(4, hi_lo=1.2) == pytest.approx(1.2)
    assert P.total_misalignment(3.0, 4.0) == 7.0
    assert P.total_misalignment(3.0, 4.0, "srss") == pytest.approx(5.0)
    assert P.max_misalignment_for_f1_curve(10.0) == pytest.approx(1.5)
    assert P.max_misalignment_for_f1_curve(30.0) == 3.0
    assert P.max_hi_lo_dnv_os_f101(10.0) == 1.3
    assert P.max_hi_lo_dnv_os_f101(15.0) == pytest.approx(1.5)
    assert P.max_hi_lo_dnv_os_f101(25.0) == 2.0


def test_misalignment_scfs():
    # equal walls: 1 + 2.6 * 0.1 / 1.7
    assert P.scf_girth_weld_connelly_zettlemoyer(2.0, 20.0, 20.0) == pytest.approx(1 + 0.26 / 1.7)
    assert P.scf_girth_weld_connelly_zettlemoyer_nominal(2.0, 20.0, 20.0, 22.0) == pytest.approx(1.1 * (1 + 0.26 / 1.7))
    # 1 + 6 * 0.1 / 0.91 / 2
    assert P.scf_girth_weld_bs7910(2.0, 20.0, 20.0) == pytest.approx(1 + 0.6 / 0.91 / 2)
    # docstring example of DNV-RP-C203 eq. (2.10.1)
    assert P.scf_girth_weld_one_side_dnv(2.0, 20.0, 500.0) == pytest.approx(1 + 0.3 * math.exp(-0.2))


def test_thickness_transition():
    # D/t = 100: beta = 1.5 - 1/2 + 3/4 = 1.75
    assert P.thickness_transition_beta(1000.0, 10.0) == pytest.approx(1.75)
    scf = P.scf_girth_weld_thickness_transition(1.0, 10.0, 10.0, 1000.0, 0.0)
    assert scf == pytest.approx(1 + 6 * 0.1 / 2)  # L = 0: no decay
    alpha = 1.82 * 10.0 / 2.0 / math.sqrt(1000 * 10)
    assert P.scf_girth_weld_thickness_transition(1.0, 10.0, 10.0, 1000.0, 10.0) == pytest.approx(1 + 0.3 * math.exp(-alpha))
    assert P.scf_weld_root_from_cap(1.3, 5.0, 10.0) == pytest.approx(1.15)


def test_wall_split_of_scf():
    # pure bending: inner/outer nominal ratio (D - 2t)/D
    assert P.inner_to_outer_nominal_stress_ratio(500.0, 25.0, 0.0) == pytest.approx(0.9)
    assert P.inner_to_outer_nominal_stress_ratio(500.0, 25.0, 1.0) == pytest.approx(1.0)
    assert P.inner_to_outer_nominal_stress_ratio(500.0, 25.0, 0.5) == pytest.approx(0.95)
    so, si = P.misalignment_wall_scfs(1.2, 20.0, 20.0, 20.0, 1.0)
    assert so == pytest.approx(1.2)
    assert si == pytest.approx(1.2)
    with pytest.raises(ValueError):
        P.inner_to_outer_nominal_stress_ratio(500.0, 25.0, 1.5)


def test_ring_cone_profiling_and_roughness():
    assert P.ring_stiffener_area_diaphragm(100.0, 7.0, 0.3) == pytest.approx(1000.0)
    t, d, area = 10.0, 210.0, 1.56 * 10 * math.sqrt(100 * 10)
    # alpha = 1 + 1.56 t sqrt(r t) / A = 2 when A equals the numerator
    assert P.scf_ring_stiffener(d, t, area, "outside") == pytest.approx(1.27)
    assert P.scf_ring_stiffener(d, t, area, "inside") == pytest.approx(0.73)
    # an inside ring must stay short of the inner radius D/2 - t = 95 mm
    assert P.check_inside_stiffener_height(d, t, 94.9) is None
    for height in (95.0, 120.0):
        with pytest.raises(ValueError):
            P.check_inside_stiffener_height(d, t, height)
    a, b = P.weld_profiling_factors(16.0, 16.0, 45.0)
    assert (a, b) == pytest.approx((0.64, 0.73))
    # Rz = 10 um, so ln Rz = 2.302585 and both exponents (0.64, 0.53) matter
    lz = math.log(10.0)
    fs = P.surface_finish_factor_en13445(10.0, 500.0)
    assert fs == pytest.approx(1 - 0.056 * lz**0.64 * math.log(500.0) + 0.289 * lz**0.53)
    assert fs == pytest.approx(0.856149, abs=1e-6)
    assert fs != pytest.approx(1 - 0.056 * lz * math.log(500.0) + 0.289 * lz, abs=1e-3)
    assert P.scf_surface_roughness(10.0, 500.0) == pytest.approx(1 / fs)
    # pipe-to-cone junction: t = t_c = 10, D_j = 500, 30 deg
    term = 0.6 * 10 * math.sqrt(500 * 20) * math.tan(math.radians(30))
    assert P.scf_conical_transition(500.0, 10.0, 10.0, 30.0) == pytest.approx((1 + term / 100, 1 + term / 100))


def test_profiling_weights_membrane_and_bending_separately():
    # DNV-RP-C203 (2011) eq. (7.2.1): alpha on membrane, beta on bending, then add
    a, b = P.weld_profiling_factors(16.0, 16.0, 45.0)
    sigma = P.profiled_hot_spot_stress(50.0, 50.0, a, b)
    assert sigma == pytest.approx(a * 50 + b * 50)
    assert sigma == pytest.approx(68.5, abs=0.05)
    assert sigma != pytest.approx(a * b * 100.0, abs=1.0)  # product would give 46.72 MPa
    assert 0.64 * 0.73 * 100.0 == pytest.approx(46.72)
    # pure membrane uses alpha only, pure bending beta only
    assert P.profiled_hot_spot_stress(100.0, 0.0, 0.64, 0.73) == pytest.approx(64.0)
    assert P.profiled_hot_spot_stress(0.0, 100.0, 0.64, 0.73) == pytest.approx(73.0)
    # opposite-sign bending reduces the sum
    assert P.profiled_hot_spot_stress(50.0, -50.0, 0.64, 0.73) == pytest.approx(-4.5)
