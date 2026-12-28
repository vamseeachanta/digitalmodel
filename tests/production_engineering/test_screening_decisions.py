"""Synthetic regression cases for production screening and decision limits."""

import math
import tempfile
import unittest

import numpy as np

from digitalmodel.production_engineering import gas_pvt, gas_well_bhp
from digitalmodel.production_engineering.esp_pump_hydraulics import size_esp
from digitalmodel.production_engineering.gas_compressor import centrifugal_stage_power
from digitalmodel.production_engineering.gigo_detector import GigoDetector
from digitalmodel.production_engineering.ipr_models import (
    CompositeIpr, FetkovichIpr, LinearIpr, ReservoirConditions, VogelIpr,
)
from digitalmodel.production_engineering.marginal_well_economics import (
    Decision, MarginalWellInput, WellCosts, WorkoverCase, evaluate_well,
)
from digitalmodel.production_engineering.nodal_solver import NodalSolver
from digitalmodel.production_engineering.nonlinearity_flags import NonlinearityDetector, NonlinearityFlag
from digitalmodel.production_engineering.reconciliation_workflow import ReconciliationWorkflow
from digitalmodel.production_engineering.test_quality_scorer import (
    ProductionTestQualityScorer, ProductionTestRecord, WellType,
)
from digitalmodel.production_engineering.vlp_correlations import FluidProperties, TubingConfig, vlp_curve
from digitalmodel.production_engineering.workflow import ProductionEngineeringWorkflow


def record(oil=750, water=250, whp=200, separator=100, gas=0):
    return ProductionTestRecord("synthetic", "2026-01-01", WellType.FLOWING, 12,
                                oil, gas, water, whp, separator, 400, oil, oil)


class ProductionChecks(unittest.TestCase):
    def test_curve_below_hydraulic_power(self):
        # DOE pump energy balance. Even 100% conversion needs 66.62 hp.
        with self.assertRaisesRegex(ValueError, "power|efficiency"):
            size_esp(500, 800, 1200, 500, .9, .06, 8, .2, 200, 30, 200, 600)

    def test_submergence(self):
        for level in (1000, 1200):
            with self.subTest(level=level), self.assertRaisesRegex(ValueError, "depth|submer"):
                size_esp(100, level, 1000, 500, .9, .06, 8, .4, 200, 100, 50, 200)

    def test_actual_suction_volume(self):
        # Inlet z1 per Natural Gas Compression Eq. 14.1; base z from molar balance.
        # 212.019 * .809796 / .996738.
        stage = centrifugal_stage_power(20, 80, 1000, 1600, .7, 1.3)
        self.assertAlmostEqual(stage.q_corrected_cfm, 172.254, places=3)
        self.assertAlmostEqual(stage.brake_hp, 629.89, places=2)

    def test_reduced_temperature(self):
        for fn in (gas_pvt.z_brill_beggs, gas_well_bhp._z_brill_beggs):
            for temp in (480, 510.375):
                with self.subTest(fn=fn, temp=temp), self.assertRaises(ValueError):
                    fn(temp, 800, 510.375, 648.125)

    def test_fraction_budget(self):
        for fn, args in [(gas_pvt.pseudo_critical_sour, (1.2,)),
                         (gas_pvt.gas_viscosity_one_atm, (100, 1.2))]:
            with self.subTest(fn=fn), self.assertRaisesRegex(ValueError, "fraction"):
                fn(*args, .6, .5, 0)

    def test_gigo_intersection(self):
        # Independent bisection gives Pwf 2755.412 psi, q = 4(3500 - Pwf).
        ipr = LinearIpr(ReservoirConditions(3500, 1000, 4), 4)
        r = GigoDetector().compare(record(2500, 0), ipr, TubingConfig(6000, 2), FluidProperties(), 200)
        self.assertAlmostEqual(r.model_rate_bopd, 2978.35, places=2)
        self.assertFalse(r.flagged)

    def test_vogel_tangent_and_observation(self):
        # Vogel (1968) Eq. 1, r = 1/2. Tangent at r = 1 differs from the secant.
        res = ReservoirConditions(2000, 2000, .5)
        self.assertIn("tangent", VogelIpr.from_productivity_index.__doc__)
        self.assertIn("from_test_point", VogelIpr.from_productivity_index.__doc__)
        self.assertAlmostEqual(VogelIpr.from_productivity_index(res, .5).flow_rate(1000), 3500 / 9)
        self.assertAlmostEqual(VogelIpr.from_test_point(res, 500, 1000).qmax_bopd, 500 / .7)

    def test_invalid_inflow(self):
        for bad in (0, -1, math.nan, math.inf):
            res = ReservoirConditions(3000, 1000, bad)
            for model, args in [(LinearIpr, (res, bad)), (VogelIpr, (res, bad)),
                                (FetkovichIpr, (res, bad)), (FetkovichIpr, (res, 1, bad)),
                                (CompositeIpr, (res,)), (LinearIpr, (ReservoirConditions(bad, 1, 1), 1))]:
                with self.subTest(model=model, args=args), self.assertRaises(ValueError):
                    model(*args)

    def test_choke_limit(self):
        # Ideal gas proxy, k = 1.4. NASA isentropic relations.
        for sep, critical in [(264, True), (475, False)]:
            flags = NonlinearityDetector().detect(record(0, 0, 500, sep, 500))
            self.assertEqual(NonlinearityFlag.CHOKE_NEAR_CRITICAL in flags, critical)

    def solve(self, **options):
        return NodalSolver().solve(LinearIpr(ReservoirConditions(1100, 400, .01), .01),
                                   TubingConfig(1000, 2.441), FluidProperties(oil_api=10),
                                   0, 0, 100, **options)

    def test_rate_ceiling(self):
        # At 2 BOPD, IPR pressure 900 psi still exceeds VLP 533.334 psi.
        for limit in (2, .01, 0, -1, math.nan, math.inf):
            with self.subTest(limit=limit), self.assertRaises(ValueError):
                self.solve(q_search_max_bopd=limit)

    def test_rate_residual(self):
        ipr = VogelIpr(ReservoirConditions(1000, 1200, 0), 3)
        r = NodalSolver().solve(ipr, TubingConfig(2000, 2.441), FluidProperties(), 0, 200, 200)
        self.assertAlmostEqual(r.q_bopd, 1.652577, places=6)
        self.assertAlmostEqual(r.q_bopd, ipr.flow_rate(r.pwf_psi), places=8)

    def test_quality_domain(self):
        for score in (101, math.nan, True, -1):
            with self.subTest(score=score), self.assertRaises((ValueError, TypeError)):
                self.solve(test_quality_score=score)

    def test_liquid_basis(self):
        ipr = LinearIpr(ReservoirConditions(2887.124, 1000, 1), 1)
        r = ReconciliationWorkflow().run(record(), ipr, TubingConfig(5000, 2.5), FluidProperties())
        self.assertEqual(r.gigo_result.test_rate_bopd, 1000)
        self.assertAlmostEqual(r.gigo_result.model_rate_bopd, 755.603, places=3)
        self.assertAlmostEqual(r.gigo_result.divergence_fraction, .323447, places=6)
        self.assertEqual(r.confidence, "Amber")
        self.assertGreater(r.gigo_result.divergence_fraction, .20)

    def test_oil_calibration_keeps_oil_basis(self):
        ipr = VogelIpr.from_test_point(ReservoirConditions(3000, 3000, 0), 500, 1500)
        r = GigoDetector().compare(record(), ipr, TubingConfig(5000, 2.5), FluidProperties(), 200)
        self.assertEqual(r.test_rate_bopd, 750)
        pressure, = vlp_curve([r.model_rate_bopd / .75], .25, 0, TubingConfig(5000, 2.5),
                              FluidProperties(), 200)
        self.assertAlmostEqual(r.model_rate_bopd, ipr.flow_rate(pressure))

    def test_gas_without_oil_is_refused(self):
        # The traverse carries gas as oil x GOR; with no oil, 1000 Mscf/d would be lost.
        ipr = LinearIpr(ReservoirConditions(3384.405, 1000, 1), 1)
        args = (ipr, TubingConfig(5000, 2.441), FluidProperties(), 200)
        with self.assertRaisesRegex(ValueError, "gas but no oil"):
            GigoDetector().compare(record(0, 1000, 200, 120, 1000), *args)
        # Neither oil nor gas: gas-free water column, matched at 1000 bbl/d.
        r = GigoDetector().compare(record(0, 1000, 200, 120, 0), *args)
        self.assertAlmostEqual(r.model_rate_bopd, 1000, places=2)
        self.assertFalse(r.flagged)

    def test_nodal_oil_basis(self):
        # Oil-calibrated Vogel: traverse at q / (1 - 0.75). Independent bisection
        # gives 596.709 BOPD at 2498.656 psia; liquid read as oil gave 791.41.
        ipr = VogelIpr.from_test_point(ReservoirConditions(3000, 3000, 0), 1500, 1500)
        op = NodalSolver().solve(ipr, TubingConfig(5000, 2), FluidProperties(), .75, 0, 200)
        self.assertAlmostEqual(op.q_bopd, 596.709, places=3)
        self.assertAlmostEqual(op.pwf_psi, 2498.656, places=3)
        pressure, = vlp_curve([op.q_bopd / .25], .75, 0, TubingConfig(5000, 2), FluidProperties(), 200)
        self.assertAlmostEqual(ipr.flowing_pressure(op.q_bopd), pressure, places=6)
        self.assertAlmostEqual(NodalSolver().solve(ipr, TubingConfig(5000, 2), FluidProperties(),
                                                   np.int32(0), 0, 200).q_bopd,
                               NodalSolver().solve(ipr, TubingConfig(5000, 2), FluidProperties(),
                                                   0.0, 0, 200).q_bopd)
        for cut in (1, True, np.bool_(False), math.nan, None, np.timedelta64(1, "D"), 1j, "0.5", 1.5):
            with self.subTest(cut=cut), self.assertRaises((TypeError, ValueError)):
                NodalSolver().solve(ipr, TubingConfig(5000, 2), FluidProperties(), cut, 0, 200)

    def test_static_column(self):
        p, = vlp_curve([0], 0, 500, TubingConfig(5000, 2.5), FluidProperties(), 200)
        self.assertAlmostEqual(p, 200 + 141.5 / 166.5 * 62.4 * 5000 / 144)

    def test_separator_datum(self):
        with self.assertRaisesRegex(ValueError, "separator_pressure"):
            ProductionTestQualityScorer().score(record(separator=-100))

    def test_workflow_measurements(self):
        with tempfile.TemporaryDirectory() as output:
            base = dict(tubing=dict(depth_ft=5000, tubing_id_in=2.5), outputs=dict(directory=output))
            for rates, cut in [("1000", 0), ([], 0), ([True], 0), ([1000], True)]:
                cfg = dict(**base, rates_bopd=rates, surface=dict(watercut=cut, gor_scf_per_bbl=500, whp_psi=200))
                with self.subTest(cfg=cfg), self.assertRaises((ValueError, TypeError)):
                    ProductionEngineeringWorkflow().router(dict(basename="vlp_correlations", vlp_correlations=cfg))
            base.update(reservoir=dict(ipr_model="linear", reservoir_pressure_psi=3000,
                                       bubble_point_psi=500, productivity_index_bopd_psi=0),
                        surface=dict(gor_scf_per_bbl=0, whp_psi=200))
            with self.assertRaises(ValueError):
                ProductionEngineeringWorkflow().router(dict(basename="nodal_analysis", nodal_analysis=base))

    def test_traverse_watercut(self):
        with self.assertRaises((TypeError, ValueError)):
            vlp_curve([1000], True, 500, TubingConfig(5000, 2.5), FluidProperties(), 200)


class EconomicsChecks(unittest.TestCase):
    def well(self, rate=1, fixed=1000, **options):
        return MarginalWellInput("synthetic", rate, WellCosts(fixed, plugging_cost_usd=11000),
                                 oil_price_usd_per_bbl=50, max_horizon_months=12, **options)

    def test_no_producing_month(self):
        costs = WellCosts(1000, shut_in_opex_usd_per_month=500, plugging_cost_usd=50000)
        well = MarginalWellInput("synthetic", .1, costs, oil_price_usd_per_bbl=50,
                                 discount_rate_per_yr=.12, max_horizon_months=12, workover=WorkoverCase(250, .2))
        self.assertEqual(evaluate_well(well).decision, Decision.PLUG_NOW)

    def test_deferral_only(self):
        self.assertAlmostEqual(evaluate_well(self.well()).deferral_value_usd, 11000 - 11000 / 1.1)

    def test_shut_in_comparator(self):
        r = evaluate_well(self.well(fixed=1500, decline_rate_per_yr=.12))
        self.assertEqual(r.decision, Decision.SHUT_IN)
        self.assertAlmostEqual(r.monthly_net_operating_cash_usd, 6.73, places=2)
        self.assertIn("$1,000", r.rationale)
        self.assertNotIn("does not cover", r.rationale)

    def test_boolean_rate(self):
        with self.assertRaises((ValueError, TypeError)):
            self.well(rate=True)
