"""Synthetic thermal screens with independent energy and geometry balances."""

import math
import unittest

from digitalmodel.thermal.cold_plate import ColdPlate
from digitalmodel.thermal.datacenter import RowDesign
from digitalmodel.thermal.fire_water_demand_screen import fire_water_demand_screen
from digitalmodel.thermal.iso8861 import HeatSource, ventilation
from digitalmodel.thermal.liquid_cooling import coolant_flow, log_mean_temperature_difference
from digitalmodel.thermal.liquid_cooling_loop import ashrae_liquid_class, liquid_cooling_loop_screen
from digitalmodel.thermal.natick import NatickNetwork
from digitalmodel.thermal.package_thermal import package_thermal_resistance_stack, package_warpage_screen
from digitalmodel.thermal.rack_thermal_budget import rack_thermal_budget


class ThermalChecks(unittest.TestCase):
    def test_design_area_flow(self):
        # OH2 design demand 0.20 * 1500 gpm, before any hydraulic overage.
        with self.assertRaisesRegex(ValueError, "sprinkler_flow_gpm"):
            fire_water_demand_screen("ordinary_2", sprinkler_flow_gpm=299)
        self.assertEqual(fire_water_demand_screen("ordinary_2", sprinkler_flow_gpm=300)["tank_volume_gal"], 49500)

    def test_minimum_k(self):
        # UFC 3-600-01 Change 6 Table 9-3. At K=8, p=(20/8)^2.
        args = dict(criteria="ufc_3_600_01", ceiling_height_ft=20, sprinkler_coverage_ft2=100)
        with self.assertRaisesRegex(ValueError, "sprinkler_k"):
            fire_water_demand_screen("ordinary_2", sprinkler_k=5.6, **args)
        r = fire_water_demand_screen("ordinary_2", sprinkler_k=8, **args)
        self.assertEqual(r["end_sprinkler_pressure_psi"], 6.25)

    def test_engine_air(self):
        with self.assertRaisesRegex(ValueError, "m_ad"):
            ventilation([HeatSource("engine", 108, 9000)])
        r = ventilation([HeatSource("engine", 108, 9000, .0023)])
        self.assertAlmostEqual(r.q_total_m3s, 1.5 * 9000 * .0023 / 1.13)

    def test_generator_loss(self):
        for eta in (0, 96, True, math.nan):
            with self.subTest(eta=eta), self.assertRaises((ValueError, TypeError)):
                ventilation([HeatSource("gen", 40, 1000, .002, 960, eta)])
        r = ventilation([HeatSource("gen", 40, 1000, .002, 960, .96)])
        self.assertAlmostEqual(r.heat_kw, 40 + 960 * .04 / .96)

    def test_mixed_inlet(self):
        r = RowDesign(10, 10, 0, 12, 22, .5).as_dict()
        self.assertEqual(r["rack_exhaust_c_hand"], 22 + 12 / .5)
        self.assertEqual(r["server_inlet_c_hand"], 34)

    def test_laminar_limit(self):
        # rho V Dh / mu = 995 * 4.63 * .001 / .00075, above 2300.
        with self.assertRaisesRegex(ValueError, "laminar"):
            ColdPlate(flow_lpm=20).network()

    def test_uniform_flux_laminar_plate(self):
        # Re_L=180279, Pr=9.562. Integrating x**.5 gives h_mean = 1.5 h_L.
        r = NatickNetwork(current_m_s=.02).solve()
        self.assertAlmostEqual(r["h_external"], 29.11, places=2)
        self.assertAlmostEqual(r["bounding_all_heat_through_hull"]["hull_outer_rise_k_mean"], 75.06, places=2)

    def test_water_endpoints(self):
        branches = [[dict(length_m=1, diameter_m=.01, roughness_m=0)]]
        for supply, rise in [(-5, 40), (30, 80)]:
            with self.subTest(supply=supply), self.assertRaises(ValueError):
                liquid_cooling_loop_screen(2, "water", supply, rise, branches, [0])

    def test_facility_minimum(self):
        # Thermal Guidelines, fifth edition, Table 3.1.
        self.assertEqual(ashrae_liquid_class(1), "not established")
        self.assertEqual(ashrae_liquid_class(2), "W17")

    def test_wake_balance(self):
        for speed, area, heat in [(.5, 0, 1), (.5, -10, 1), (.5, True, 1),
                                  (math.nan, 10, 1), (.5, 10, math.inf)]:
            with self.subTest(speed=speed, area=area, heat=heat), self.assertRaises((ValueError, TypeError)):
                NatickNetwork(current_m_s=speed).wake_mixed_rise(heat, area)
        self.assertAlmostEqual(NatickNetwork().wake_mixed_rise(240000, 10), 240000 / (1027 * 3990 * .5 * 10))

    def test_absolute_zero(self):
        for check in (lambda: coolant_flow(10000, -999, 35, 4180, 1000),
                      lambda: log_mean_temperature_difference(40, 30, -999, 20),
                      lambda: NatickNetwork(t_sw_c=-999).solve()):
            with self.subTest(check=check), self.assertRaises(ValueError):
                check()

    def test_die_intersection(self):
        r = package_warpage_screen([16, 4], [20, 20], [6, 16, 6], [100]*3, [.5]*3, -100, 50, 1)
        # The centered 4 mm width leaves 8 sqrt(2) mm on each side.
        sag = (1 - math.sqrt(1 - (1.5 * .008 * math.sqrt(2))**2)) / 1.5
        self.assertAlmostEqual(r["warpage"]["substrate"]["warpage_um"], sag * 1e6)
        self.assertEqual(r["limit"]["status"], "exceeds limit")

    def test_package_temperature(self):
        layers = [dict(name="die", thickness_mm=1, conductivity_w_mk=100, area_mm2=100)]
        with self.assertRaisesRegex(ValueError, "ambient"):
            package_thermal_resistance_stack(100, layers, {"rth_k_w": .2}, -999, 85)

    def test_rack_temperatures(self):
        for coolant, air in [(20, -999), (-999, 22)]:
            with self.subTest(coolant=coolant, air=air), self.assertRaises(ValueError):
                rack_thermal_budget(1000, 10, 1, coolant, 20, .8, air, 100,
                                    coolant_density_kg_m3=1000, coolant_cp_j_kg_k=4200)

    def test_rti_source(self):
        r = rack_thermal_budget(1000, 10, 1, 20, 20, .8, 22, 1000, server_air_dt_k=10)
        self.assertAlmostEqual(r["rti_pct"], 35.104, places=3)
        self.assertIn("114(2), 2008", " ".join(r["edition_basis"]))
