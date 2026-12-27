"""Report revision F of drilling_riser: landing_string and oilfield_weight_buildup (#7102).

Synthetic inputs chosen for clean hand arithmetic; not a design. F14: the
oilfield conversion, tension and pressure helpers returned NaN, inf or a
negative density with no error.
"""

import math

import pytest

from digitalmodel.drilling_riser import landing_string as ls
from digitalmodel.drilling_riser import oilfield_weight_buildup as ow

NAN, INF = float("nan"), float("inf")


def _q(value, unit):
    return ls.Quantity(value, unit, "assumed", "synthetic report input")


def _case(overpull_n=0.0):
    pipe = ls.StringSection("pipe", _q(0.2, "m"), _q(0.02, "m"), _q(1000.0, "m"),
                            _q(7850.0, "kg/m3"), _q(2.0e11, "Pa"))
    return ls.LandingStringCase(
        sections=(pipe,), payload=ls.Payload(_q(100000.0, "N"), "effective"),
        internal_fluid_density=_q(1000.0, "kg/m3"), external_fluid_density=_q(1000.0, "kg/m3"),
        internal_surface_pressure=_q(0.0, "Pa"), overpull=_q(overpull_n, "N"),
        gravity=_q(10.0, "m/s2"))


def test_landing_string_single_section_by_hand():
    # A_o = pi 0.2^2 / 4 = 0.0314159 m2; A_i = pi 0.16^2 / 4 = 0.0201062 m2;
    # A_s = 0.0113097 m2. Equal fluids: w_e = g A_s (rho_s - rho) = 10 x 0.0113097
    # x 6850 = 774.71 N/m. Te_top = 1e5 + 774.71 x 1000 = 874,712 N.
    a_o, a_i = math.pi * 0.04 / 4, math.pi * 0.0256 / 4
    a_s = a_o - a_i
    w_e = 10.0 * a_s * 6850.0
    r = ls.analyse_landing_string(_case())
    s = r.sections[0]
    assert s.effective_tension_top_n == pytest.approx(1.0e5 + w_e * 1000.0, rel=1e-12)
    assert s.effective_tension_bottom_n == pytest.approx(1.0e5, rel=1e-12)
    # Tw = Te - p_o A_o + p_i A_i with p = rho g z: bottom 1e5 - 1e7 x A_s.
    tw_bot = 1.0e5 - 1000.0 * 10.0 * 1000.0 * a_s
    tw_top = 1.0e5 + w_e * 1000.0
    assert s.wall_tension_bottom_n == pytest.approx(tw_bot, rel=1e-12)
    assert s.wall_tension_top_n == pytest.approx(tw_top, rel=1e-12)
    assert r.hook_load_n == pytest.approx(tw_top, rel=1e-12)
    # Stretch = (Tw_top + Tw_bot) / 2 x L / (E A_s).
    assert r.axial_stretch_m == pytest.approx((tw_top + tw_bot) / 2 * 1000.0 / (2.0e11 * a_s), rel=1e-12)
    # Overpull at the bottom raises every force by the same amount.
    r2 = ls.analyse_landing_string(_case(50000.0))
    assert r2.hook_load_n - r.hook_load_n == pytest.approx(50000.0, rel=1e-12)


def test_bore_stress_by_hand():
    # b = 0.1 m, a = 0.08 m, p_i = 10 MPa, p_o = 0: hoop = p_i (a^2 + b^2) / (b^2 - a^2)
    # = 10 x 0.0164 / 0.0036 = 45.556 MPa; radial = -10 MPa.
    r = ls.bore_stress(0.2, 0.02, 50.0e6, 10.0e6, 0.0, 400.0e6, 0.8)
    hoop = 10.0e6 * 0.0164 / 0.0036
    assert r.hoop_pa == pytest.approx(hoop, rel=1e-12)
    vm = math.sqrt(((50e6 - hoop) ** 2 + (hoop + 10e6) ** 2 + (-10e6 - 50e6) ** 2) / 2)
    assert r.von_mises_pa == pytest.approx(vm, rel=1e-12)
    assert r.utilisation == pytest.approx(vm / 320.0e6, rel=1e-12)


def test_oilfield_tally_by_hand():
    # 21 in OD, 19.5 in ID: A = pi/4 (441 - 380.25) = 47.713 in2; w = A / 144 x 490.
    area = ow.annulus_area(21.0, 19.5)
    assert area == pytest.approx(math.pi / 4 * 60.75, rel=1e-12)
    assert ow.steel_weight_per_foot(area) == pytest.approx(area / 144 * 490, rel=1e-12)
    # Wet weight 500,000 lb x 1.25 = 625,000 lb; uplift -400,000 on gross 800,000 = 0.5.
    assert ow.top_tension(500000.0, 1.25) == pytest.approx(625000.0)
    assert ow.buoyancy_compensation(-400000.0, 800000.0) == pytest.approx(0.5)
    # 5000 ft seawater: 5000 x 64 / 144 = 2222.2 psi.
    assert ow.hydrostatic_head_pressure(5000.0, ow.SEAWATER_GRADIENT_PSI_FT) == pytest.approx(
        5000.0 * 64.0 / 144.0, rel=1e-12)
    # 12 ppg mud: 12 x 1728 / 231 / 144 = 0.62338 psi/ft.
    assert ow.gradient_from_ppg(12.0) == pytest.approx(12.0 * 1728 / 231 / 144, rel=1e-12)


@pytest.mark.parametrize("call", [
    lambda: ow.ppg_from_lb_ft3(NAN),
    lambda: ow.ppg_from_lb_ft3(-64.0),
    lambda: ow.gradient_from_lb_ft3(INF),
    lambda: ow.gradient_from_lb_ft3(-64.0),
    lambda: ow.gradient_from_ppg(NAN),
    lambda: ow.gradient_from_ppg(-12.0),
    lambda: ow.top_tension(NAN, 1.3),
    lambda: ow.top_tension(100.0, INF),
    lambda: ow.top_tension(100.0, -1.3),
    lambda: ow.buoyancy_compensation(1.0, NAN),
    lambda: ow.buoyancy_compensation(INF, 100.0),
    lambda: ow.shut_in_surface_pressure(5000.0, NAN, 0.1),
    lambda: ow.shut_in_surface_pressure(5000.0, -10000.0, 0.1),
    lambda: ow.shut_in_surface_pressure(5000.0, 10000.0, -0.1),
    lambda: ow.hydrostatic_head_pressure(-100.0, 0.44),
    lambda: ow.hydrostatic_head_pressure(100.0, NAN),
    lambda: ow.hydrostatic_head_pressure(100.0, 0.44, -1.0),
    lambda: ow.steel_weight_per_foot(1.0e308),
    lambda: ow.top_tension(1.0e308, 10.0),
])
def test_f14_non_finite_or_negative_inputs_are_refused(call):
    with pytest.raises(ValueError):
        call()
