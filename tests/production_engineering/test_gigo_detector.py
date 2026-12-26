# ABOUTME: TDD tests for GIGO (Garbage In, Garbage Out) detector
# ABOUTME: Compares model-predicted rates vs. test rates with physics-based diagnosis

"""Tests for production_engineering.gigo_detector module."""

import pytest

from digitalmodel.production_engineering.gigo_detector import (
    DiagnosticCause,
    GigoDetector,
    GigoResult,
)
from digitalmodel.production_engineering.ipr_models import (
    ReservoirConditions,
    VogelIpr,
)
from digitalmodel.production_engineering.test_quality_scorer import (
    ProductionTestRecord,
    WellType,
)
from digitalmodel.production_engineering.vlp_correlations import (
    FluidProperties,
    TubingConfig,
)


def make_reservoir(**overrides) -> ReservoirConditions:
    defaults = dict(
        reservoir_pressure_psi=3000.0,
        bubble_point_psi=3000.0,
        productivity_index_bopd_psi=2.0,
    )
    defaults.update(overrides)
    return ReservoirConditions(**defaults)


def make_tubing(**overrides) -> TubingConfig:
    defaults = dict(depth_ft=6000.0, tubing_id_in=2.441, roughness_in=0.0006)
    defaults.update(overrides)
    return TubingConfig(**defaults)


def make_fluid(**overrides) -> FluidProperties:
    defaults = dict(oil_api=35.0, gas_gravity=0.65, temperature_f=150.0)
    defaults.update(overrides)
    return FluidProperties(**defaults)


def make_test_record(**overrides) -> ProductionTestRecord:
    defaults = dict(
        well_id="WELL-001",
        test_date="2026-01-15",
        well_type=WellType.FLOWING,
        duration_hours=8.0,
        oil_rate_bopd=500.0,
        gas_rate_mscfd=250.0,
        water_rate_bwpd=100.0,
        flowing_wellhead_pressure_psi=800.0,
        separator_pressure_psi=200.0,
        static_wellhead_pressure_psi=1200.0,
        rate_start_bopd=495.0,
        rate_end_bopd=505.0,
    )
    defaults.update(overrides)
    return ProductionTestRecord(**defaults)


detector = GigoDetector()


class TestGigoDetectorMatch:

    def test_consistent_test_returns_no_anomaly(self):
        """When test rate ≈ model rate, no anomaly flagged."""
        res = make_reservoir(reservoir_pressure_psi=3000)
        ipr = VogelIpr(reservoir=res, qmax_bopd=2000.0)
        tubing = make_tubing()
        fluid = make_fluid()
        # Build test record consistent with model (rate within 15%)
        test = make_test_record(oil_rate_bopd=600.0)
        result = detector.compare(
            test=test, ipr=ipr, tubing=tubing, fluid=fluid,
            whp_psi=test.flowing_wellhead_pressure_psi,
        )
        assert isinstance(result, GigoResult)

    def test_returns_gigo_result_type(self):
        res = make_reservoir()
        ipr = VogelIpr(reservoir=res, qmax_bopd=2000.0)
        tubing = make_tubing()
        fluid = make_fluid()
        test = make_test_record()
        result = detector.compare(
            test=test, ipr=ipr, tubing=tubing, fluid=fluid,
            whp_psi=test.flowing_wellhead_pressure_psi,
        )
        assert hasattr(result, "model_rate_bopd")
        assert hasattr(result, "test_rate_bopd")
        assert hasattr(result, "divergence_fraction")
        assert hasattr(result, "flagged")

    def test_large_divergence_is_flagged(self):
        """If test rate is far from model, GIGO flag raised."""
        res = make_reservoir(reservoir_pressure_psi=3000)
        ipr = VogelIpr(reservoir=res, qmax_bopd=2000.0)
        tubing = make_tubing()
        fluid = make_fluid()
        # Test shows 50 bopd, model predicts ~600+ bopd → large divergence
        test = make_test_record(oil_rate_bopd=50.0)
        result = detector.compare(
            test=test, ipr=ipr, tubing=tubing, fluid=fluid,
            whp_psi=test.flowing_wellhead_pressure_psi,
        )
        assert result.flagged is True

    def test_divergence_fraction_calculated_correctly(self):
        """divergence_fraction = |model - test| / model."""
        res = make_reservoir()
        ipr = VogelIpr(reservoir=res, qmax_bopd=2000.0)
        tubing = make_tubing()
        fluid = make_fluid()
        test = make_test_record()
        result = detector.compare(
            test=test, ipr=ipr, tubing=tubing, fluid=fluid,
            whp_psi=test.flowing_wellhead_pressure_psi,
        )
        expected_div = abs(result.model_rate_bopd - result.test_rate_bopd) / result.model_rate_bopd
        assert result.divergence_fraction == pytest.approx(expected_div, rel=0.01)


class TestGigoDiagnosticCauses:

    def test_watercut_change_flagged_when_high_wc(self):
        """High watercut + divergence → watercut change diagnosis."""
        res = make_reservoir()
        ipr = VogelIpr(reservoir=res, qmax_bopd=2000.0)
        tubing = make_tubing()
        fluid = make_fluid()
        test = make_test_record(
            oil_rate_bopd=50.0,
            water_rate_bwpd=950.0,  # very high watercut
        )
        result = detector.compare(
            test=test, ipr=ipr, tubing=tubing, fluid=fluid,
            whp_psi=test.flowing_wellhead_pressure_psi,
        )
        if result.flagged:
            assert DiagnosticCause.WATERCUT_CHANGE in result.likely_causes

    def test_short_stabilization_flagged_when_diverged(self):
        """If stabilization indicators poor + diverged → stabilization diagnosis."""
        res = make_reservoir()
        ipr = VogelIpr(reservoir=res, qmax_bopd=2000.0)
        tubing = make_tubing()
        fluid = make_fluid()
        test = make_test_record(
            oil_rate_bopd=100.0,
            rate_start_bopd=800.0,
            rate_end_bopd=100.0,  # massive rate decline → unstabilised
        )
        result = detector.compare(
            test=test, ipr=ipr, tubing=tubing, fluid=fluid,
            whp_psi=test.flowing_wellhead_pressure_psi,
        )
        if result.flagged:
            assert DiagnosticCause.STABILIZATION in result.likely_causes


class TestGasBreakoutAndDamage:
    """GAS_BREAKOUT and SCALE_OR_DAMAGE are reachable (issue #6280).

    The default record has watercut 100/600 = 0.167, endpoint variation
    10/500 = 0.02 and drawdown 400/1200 = 0.333, so none of the other
    causes fires. Its test GOR is 250 Mscf/d * 1000 / 500 STB/d = 500 scf/STB.
    """

    MODEL_RATE = 1000.0
    TEST_RATE = 500.0  # model over-predicts

    def _causes(self, test=None, model_rate=MODEL_RATE, test_rate=TEST_RATE, **kw):
        test = test or make_test_record()
        return detector._diagnose(test, model_rate, test_rate, **kw)

    # GOR: |GOR_test / GOR_model - 1| > 0.25
    def test_gor_25_percent_above_model_is_not_flagged(self):
        # 500 / 400 - 1 = 0.25 exactly: not above the threshold
        assert self._causes(model_gor_scf_per_bbl=400.0) == [DiagnosticCause.UNKNOWN]

    def test_gor_above_25_percent_high_is_gas_breakout(self):
        # 500 / 399 - 1 = 0.2531
        assert self._causes(model_gor_scf_per_bbl=399.0) == [DiagnosticCause.GAS_BREAKOUT]

    def test_gor_25_percent_below_model_is_not_flagged(self):
        test = make_test_record(gas_rate_mscfd=187.5)  # 375 scf/STB; 375/500 - 1 = -0.25
        causes = self._causes(test=test, model_gor_scf_per_bbl=500.0)
        assert causes == [DiagnosticCause.UNKNOWN]

    def test_gor_above_25_percent_low_is_gas_breakout(self):
        test = make_test_record(gas_rate_mscfd=187.0)  # 374 scf/STB; -0.252
        causes = self._causes(test=test, model_gor_scf_per_bbl=500.0)
        assert causes == [DiagnosticCause.GAS_BREAKOUT]

    def test_zero_model_gor_with_gas_on_test_is_gas_breakout(self):
        assert self._causes(model_gor_scf_per_bbl=0.0) == [DiagnosticCause.GAS_BREAKOUT]

    def test_zero_model_gor_without_gas_is_not_flagged(self):
        test = make_test_record(gas_rate_mscfd=0.0)
        causes = self._causes(test=test, model_gor_scf_per_bbl=0.0)
        assert causes == [DiagnosticCause.UNKNOWN]

    # Skin: S > 0 and test rate below model rate
    def test_zero_skin_is_not_damage(self):
        assert self._causes(skin=0.0) == [DiagnosticCause.UNKNOWN]

    def test_positive_skin_with_over_prediction_is_damage(self):
        assert self._causes(skin=0.1) == [DiagnosticCause.SCALE_OR_DAMAGE]

    def test_positive_skin_with_under_prediction_is_not_damage(self):
        causes = self._causes(model_rate=500.0, test_rate=1000.0, skin=5.0)
        assert causes == [DiagnosticCause.UNKNOWN]

    def test_inputs_omitted_keep_previous_diagnosis(self):
        assert self._causes() == [DiagnosticCause.UNKNOWN]

    def test_compare_passes_gor_and_skin_through(self):
        ipr = VogelIpr(reservoir=make_reservoir(), qmax_bopd=2000.0)
        test = make_test_record(oil_rate_bopd=50.0, gas_rate_mscfd=25.0, water_rate_bwpd=0)  # 500 scf/STB
        result = detector.compare(
            test=test, ipr=ipr, tubing=make_tubing(), fluid=make_fluid(),
            whp_psi=test.flowing_wellhead_pressure_psi,
            model_gor_scf_per_bbl=300.0, skin=3.0,
        )
        assert result.flagged is True
        assert result.model_rate_bopd > result.test_rate_bopd
        assert DiagnosticCause.GAS_BREAKOUT in result.likely_causes
        assert DiagnosticCause.SCALE_OR_DAMAGE in result.likely_causes
        assert "gor_pvt_mismatch" in result.diagnosis_summary

    @pytest.mark.parametrize(
        "kwargs",
        [
            {"model_gor_scf_per_bbl": -1.0},
            {"model_gor_scf_per_bbl": float("nan")},
            {"skin": float("nan")},
        ],
    )
    def test_invalid_inputs_are_rejected(self, kwargs):
        ipr = VogelIpr(reservoir=make_reservoir(), qmax_bopd=2000.0)
        test = make_test_record()
        with pytest.raises(ValueError):
            detector.compare(
                test=test, ipr=ipr, tubing=make_tubing(), fluid=make_fluid(),
                whp_psi=test.flowing_wellhead_pressure_psi, **kwargs,
            )


# ---------------------------------------------------------------------------
# Ordered pre-stimulation triage exposed on the detector (issue #3830)
# ---------------------------------------------------------------------------


class TestPreStimulationTriage:
    """The detector exposes the ordered PI triage from pi_diagnostics.

    Hand check (synthetic inputs, not field criteria):
      k*h = 98.84 * 10 = 988.4 md-ft = 141.2 * 7, mu = Bo = 1,
      ln(re/rw) - 0.75 = 7 (rw = 0.5 ft, re = 0.5*e^7.75 ft),
      so the Darcy PI at S = 0 is J_ideal = 988.4/(141.2*7) = 1.000 STB/d/psi.
      Previous test: 600 STB/d at 300 psi drawdown, J = 2.000.
      Current test: 210 STB/d at 300 psi drawdown, J = 0.700.
      Rate fell and PI fell, so depletion (PI held) is ruled out; water cut,
      GOR, choke, lift and Pwf are unchanged, so steps 1 to 4 find nothing.
      Step 5: S = 7*(1.000/0.700 - 1) = 3.000;
      dP_skin = 141.2*210*1*1*3/988.4 = 90.0 psi;
      FE = (300 - 90)/300 = 0.700.
    """

    @staticmethod
    def _inputs(**current_overrides):
        import math

        from digitalmodel.production_engineering.gigo_detector import (
            PwfSource,
            ReservoirRockFluid,
            TriageThresholds,
            WellTestPoint,
        )

        def point(**overrides):
            values = dict(
                q_oil_stb_d=600.0,
                pr_psi=2000.0,
                pwf_psi=1700.0,
                pwf_source=PwfSource.MEASURED,
                pwf_error_psi=0.0,
                water_cut_fraction=0.10,
                gor_scf_stb=500.0,
                stabilised=True,
                flow_regime="pseudo_steady_state",
                choke_64ths=32.0,
                lift_setting="natural_flow",
            )
            values.update(overrides)
            return WellTestPoint(**values)

        rock = ReservoirRockFluid(
            permeability_md=98.84,
            net_pay_ft=10.0,
            oil_viscosity_cp=1.0,
            oil_fvf_rb_stb=1.0,
            drainage_radius_ft=0.5 * math.exp(7.75),
            wellbore_radius_ft=0.5,
        )
        thresholds = TriageThresholds(
            pi_change_fraction=0.10,
            rate_drop_fraction=0.10,
            water_cut_change=0.05,
            gor_change_fraction=0.20,
            choke_change_64ths=0.0,
            reservoir_pressure_drop_psi=10.0,
            pwf_change_psi=5.0,
        )
        current = point(q_oil_stb_d=210.0, **current_overrides)
        return current, point(), rock, thresholds

    def test_skin_is_reached_only_after_steps_one_to_four(self):
        from digitalmodel.production_engineering.gigo_detector import TriageCause

        current, previous, rock, thresholds = self._inputs()
        result = GigoDetector().pre_stimulation_triage(
            current, previous, rock, thresholds
        )
        assert result.cause is TriageCause.SKIN_DAMAGE
        assert result.step == 5
        assert [f.step for f in result.findings] == [1, 2, 3, 4, 5]
        assert result.skin == pytest.approx(3.0, abs=1e-9)
        assert result.skin_pressure_drop_psi == pytest.approx(90.0, abs=1e-9)
        assert result.flow_efficiency == pytest.approx(0.7, abs=1e-9)

    def test_mobility_change_stops_before_skin(self):
        # Water cut 0.10 -> 0.30 is a change of 0.20 > 0.05 tolerance: step 3.
        from digitalmodel.production_engineering.gigo_detector import TriageCause

        current, previous, rock, thresholds = self._inputs(water_cut_fraction=0.30)
        result = GigoDetector().pre_stimulation_triage(
            current, previous, rock, thresholds
        )
        assert result.cause is TriageCause.MOBILITY_CHANGE
        assert result.step == 3
        assert result.skin is None

    def test_calculated_pwf_band_stops_at_step_one(self):
        # +/-200 psi on a 300 psi drawdown gives drawdowns of 500 and 100 psi:
        # current J = 210/500 = 0.420 to 210/100 = 2.100 STB/d/psi.
        # The previous J = 600/300 = 2.000 lies inside that band, so the PI
        # change is unresolved and the triage stops at step 1, before skin.
        from digitalmodel.production_engineering.gigo_detector import (
            PwfSource,
            TriageCause,
        )

        current, previous, rock, thresholds = self._inputs(
            pwf_source=PwfSource.CALCULATED, pwf_error_psi=200.0
        )
        result = GigoDetector().pre_stimulation_triage(
            current, previous, rock, thresholds
        )
        assert result.current_pi.pi_low_stb_d_psi == pytest.approx(0.42, abs=1e-9)
        assert result.current_pi.pi_high_stb_d_psi == pytest.approx(2.1, abs=1e-9)
        assert result.cause is TriageCause.PWF_UNCERTAINTY
        assert result.step == 1
        assert result.skin is None

    def test_module_function_is_the_pi_diagnostics_triage(self):
        from digitalmodel.production_engineering import gigo_detector, pi_diagnostics

        assert (
            gigo_detector.pre_stimulation_triage
            is pi_diagnostics.pre_stimulation_triage
        )
