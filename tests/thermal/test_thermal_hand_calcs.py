"""Hand calculations behind the heat-transfer CFD cases."""

import math

import pytest

from digitalmodel.thermal import cold_plate, datacenter, iso8861, natick


class TestIso8861:
    def test_typical_engine_room_flows(self):
        r = iso8861.ventilation(iso8861.typical_engine_room())
        assert r.heat_kw == pytest.approx(253.83, abs=0.01)
        # q_c: 9000 kW x 0.0023 + 2 x 1041.7 kW x 0.0020, over rho = 22.006 m3/s
        assert r.q_combustion_m3s == pytest.approx((20.7 + 2 * 2.08333) / 1.13, rel=1e-4)
        # ISO 8861 cl. 5.3: q_h = Phi / (rho c dT) - 0.4 (q_dp + q_dg) - q_b
        # = 17.794 - 0.4 x 22.006 = 8.991 m3/s (issue #6274)
        assert r.q_heat_gross_m3s == pytest.approx(253.833 / (1.13 * 1.01 * 12.5), rel=1e-4)
        assert r.q_heat_deduction_m3s == pytest.approx(0.4 * 22.006, rel=1e-4)
        assert r.q_heat_m3s == pytest.approx(8.991, abs=1e-3)
        # q = max(q_c + q_h, 1.5 q_c) = max(30.997, 33.009) = 33.009 m3/s
        assert r.governing == "1.5 q_c"
        assert r.q_total_m3s == pytest.approx(33.009, abs=1e-3)
        assert r.mixed_rise_k(True) < 12.5

    def test_heat_evacuation_worked_example(self):
        # One four-stroke genset, Phi = 300 kW, P = 2000 kW, m_ad = 0.0020 kg/(kW s).
        # q_c = 4 / 1.13 = 3.539823; q_h = 300 / (1.13 x 1.01 x 12.5) - 0.4 q_c
        # = 21.028652 - 1.415929 = 19.612722; q = 23.152545 m3/s. Same form as
        # Inventions 7(3) 78 (2022) eqs. 2-5, stated there as per ISO 8861.
        src = [iso8861.HeatSource("genset", 300.0, 2000.0, iso8861.M_AD_FOUR_STROKE)]
        r = iso8861.ventilation(src)
        assert r.q_heat_m3s == pytest.approx(19.612722, rel=1e-6)
        assert r.governing == "q_c + q_h"
        assert r.q_total_m3s == pytest.approx(23.15254534, rel=1e-9)
        assert r.mixed_rise_k(False) == pytest.approx(300 / (19.612722 * 1.13 * 1.01), rel=1e-6)

    def test_boiler_combustion_air_deducted_in_full(self):
        # q_b enters the deduction at 1.0, engines at 0.4: 1.0 kg/s -> 1/1.13 m3/s.
        boiler = iso8861.HeatSource("boiler", 100.0, 500.0, 0.002, boiler=True)
        r = iso8861.ventilation([boiler])
        assert r.q_heat_deduction_m3s == pytest.approx(1.0 / 1.13)
        assert r.q_heat_m3s == pytest.approx(100 / (1.13 * 1.01 * 12.5) - 1.0 / 1.13)

    def test_heat_evacuation_floored_at_zero(self):
        src = [iso8861.HeatSource("me", 1.0, 10000.0, iso8861.M_AD_TWO_STROKE)]
        r = iso8861.ventilation(src)
        assert r.q_heat_gross_m3s < r.q_heat_deduction_m3s
        assert r.q_heat_m3s == 0.0

    def test_one_and_half_combustion_governs_for_low_heat(self):
        src = [iso8861.HeatSource("me", 1.0, 10000.0, iso8861.M_AD_TWO_STROKE)]
        r = iso8861.ventilation(src)
        assert r.governing == "1.5 q_c"
        assert r.q_total_m3s == pytest.approx(1.5 * r.q_combustion_m3s)

    def test_generator_loss(self):
        s = iso8861.HeatSource("g", 0.0, generator_kwe=1000.0, generator_eta=0.96)
        assert s.generator_loss_kw == pytest.approx(41.667, abs=1e-3)

    def test_rejects_bad_inputs(self):
        with pytest.raises(ValueError):
            iso8861.ventilation([], dt=0)


class TestDatacenter:
    def test_rack_flow(self):
        assert datacenter.rack_mass_flow(40e3, 15.0) == pytest.approx(40e3 / (1006 * 15))

    def test_rci_perfect_and_penalised(self):
        assert datacenter.rci([20, 22, 25]) == (100.0, 100.0)
        hi, lo = datacenter.rci([27.0, 32.0])  # one at the allowable limit
        assert hi == pytest.approx(50.0)
        assert lo == 100.0

    @pytest.mark.parametrize("inlets", [[float("nan")] * 4, [20.0, float("nan"), 30.0],
                                        [20.0, float("inf")]])
    def test_rci_refuses_non_finite_inlets(self, inlets):
        # Before #7116 four NaN readings scored (100.0, 100.0): a missing sensor read as compliant.
        with pytest.raises(ValueError, match="finite"):
            datacenter.rci(inlets)

    def test_rti_and_return(self):
        d = datacenter.RowDesign(10, 40.0, 0.0, 15.0, 20.0, 1.1)
        assert d.return_c == pytest.approx(20 + 15 / 1.1)
        assert d.rti_hand == pytest.approx(100 / 1.1)

    def test_liquid_share_reduces_air(self):
        d = datacenter.RowDesign(10, 100.0, 0.8, 15.0, 20.0, 1.1)
        assert d.rack_air_w == pytest.approx(20e3)

    def test_classify(self):
        assert datacenter.classify(25) == "recommended"
        assert datacenter.classify(30) == "A1 allowable"
        assert datacenter.classify(34) == "A2 allowable"
        assert datacenter.classify(40) == "outside A2"


class TestColdPlate:
    def test_shah_london_limits(self):
        assert cold_plate.fre_rect(1.0) == pytest.approx(14.23, abs=0.05)
        assert cold_plate.fre_rect(1e-9) == pytest.approx(24.0)
        assert cold_plate.nu_h1_rect(1e-9) == pytest.approx(8.235)
        assert cold_plate.nu_h1_rect(1.0) == pytest.approx(3.61, abs=0.05)

    def test_spreading_vanishes_for_full_source(self):
        avg, mx = cold_plate.spreading_resistance(0.02, 0.02, 0.002, 390.0, 1e4)
        assert avg == pytest.approx(0.0, abs=1e-12)
        assert mx == pytest.approx(0.0, abs=1e-6)

    def test_network_consistency(self):
        n = cold_plate.ColdPlate().network()
        r = n["resistance_k_w"]
        assert n["flow"]["re"] < 2300  # laminar
        assert r["junction_to_inlet"] == pytest.approx(r["die"] + r["case_to_inlet"])
        s = n["summary"]
        assert s["t_junction_max_c"] > s["t_junction_avg_c"] > s["t_case_avg_c"] > s["t_out_c"]
        # energy balance on the coolant
        assert (s["t_out_c"] - 30.0) * 1.5 / 60000 * 995 * 4178 == pytest.approx(700.0, rel=1e-9)

    def test_resistance_independent_of_power(self):
        a = cold_plate.ColdPlate(power_w=700).network()["summary"]["r_ja_k_w"]
        b = cold_plate.ColdPlate(power_w=1000).network()["summary"]["r_ja_k_w"]
        assert a == pytest.approx(b)


class TestNatick:
    def test_vessel_area(self):
        v = natick.Vessel()
        cyl = 2 * math.pi * 1.4 * 10.2
        assert cyl < v.area < cyl + 2 * 2 * math.pi * 1.4**2  # caps between disc and hemisphere
        assert natick.spheroid_cap_area(1.0, 1.4) > math.pi * 1.4**2
        # The band above also holds for flat disc caps (102.04 m2). Hand
        # value, oblate spheroid of equatorial radius 1.4 m and polar
        # semi-axis 1.0 m: S = 2 pi b^2 [1 + (1 - e^2)/e atanh(e)],
        # e = sqrt(1 - 1/1.96) = 0.699854, atanh(e) = 0.867015, half S
        # = 10.04949 m2. Total = 2 pi 1.4 * 10.2 + 2 * 10.04949
        # = 89.72389 + 20.09897 = 109.82286 m2.
        assert natick.spheroid_cap_area(1.0, 1.4) == pytest.approx(10.0494852, rel=1e-7)
        assert v.area == pytest.approx(109.8228565, rel=1e-8)

    def test_energy_balance(self):
        r = natick.NatickNetwork().solve()
        assert r["q_hx_w"] + r["q_hull_w"] == pytest.approx(240e3)
        assert 0 < r["hull_share"] < 0.05
        assert r["t_hot_aisle_c"] - r["t_cold_aisle_c"] == pytest.approx(12.0)

    def test_cold_aisle_tracks_seawater(self):
        a = natick.NatickNetwork(t_sw_c=7.0).solve()["t_cold_aisle_c"]
        b = natick.NatickNetwork(t_sw_c=13.0).solve()["t_cold_aisle_c"]
        assert b - a == pytest.approx(6.0)

    def test_external_h_scales_with_velocity(self):
        h1 = natick.h_external_axial(0.25, 12.2)
        h2 = natick.h_external_axial(0.5, 12.2)
        assert h2 / h1 == pytest.approx(2**0.8)
        # The ratio only checks the 0.8 exponent. Hand value from the
        # docstring formula: nu = 1.39e-3/1027 = 1.353457e-6 m2/s,
        # Pr = 1.39e-3*3990/0.58 = 9.56224, Re_L = 0.25*12.2/nu = 2.253489e6,
        # h(L) = 0.0308 Re^0.8 Pr^(1/3) k/L = 375.627 W/m2K, mean = 1.2 h(L)
        # = 450.752 W/m2K.
        assert h1 == pytest.approx(450.7520865, rel=1e-8)


@pytest.mark.parametrize("rec, allow", [
    ((18, 27), (15, 25)), ((18, 27), (18, 32)), ((18, 27), (15, 27)),
    ((27, 18), (15, 32)), ((18, math.nan), (15, 32)), ((18, 27), (-math.inf, 32)),
])
def test_rci_requires_nested_limits(rec, allow):
    # Herrlin RCI_HI at 34 C for the A2 range = 100 (1 - 7/8).
    assert datacenter.rci([34], allow=(10, 35)) == (12.5, 100.0)
    with pytest.raises(ValueError, match="range"):
        datacenter.rci([34], rec, allow)


def test_fully_liquid_row_has_no_air_return():
    row = datacenter.RowDesign(1, 100, 1, 15, 20, 1.1)
    assert row.rack_air_w == row.rack_kg_s == 0
    with pytest.raises(ValueError, match="air flow"):
        row.as_dict()
