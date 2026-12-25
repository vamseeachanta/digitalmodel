"""Review finding F27 of the production_engineering module report (#7109).

F27: ``ReconciliationWorkflow`` gave no recommendation for the nonlinearity
flag ``choke_near_critical``. A test whose only flag was that one (separator
500 psi over wellhead 800 psi, ratio 0.625 above the 0.528 rule of
``nonlinearity_flags``) received the closing line "Test data quality is
acceptable. Model and test are consistent. Proceed with nodal analysis
calibration.", which contradicts the raised flag. ``gas_lift_instability``
had no recommendation either; in a run it comes with the scorer's
``gas_lift_unstable`` flag (variation above 0.15 is above 0.10), so only a
direct call of the recommendation step shows it.
"""

from digitalmodel.production_engineering.ipr_models import ReservoirConditions, VogelIpr
from digitalmodel.production_engineering.nonlinearity_flags import NonlinearityFlag
from digitalmodel.production_engineering.reconciliation_workflow import ReconciliationWorkflow
from digitalmodel.production_engineering.test_quality_scorer import (
    ProductionTestRecord,
    WellType,
)
from digitalmodel.production_engineering.vlp_correlations import FluidProperties, TubingConfig

TUBING = TubingConfig(depth_ft=6000.0, tubing_id_in=2.441)
FLUID = FluidProperties()
IPR = VogelIpr(
    reservoir=ReservoirConditions(
        reservoir_pressure_psi=3000.0, bubble_point_psi=3000.0,
        productivity_index_bopd_psi=2.0),
    qmax_bopd=2000.0,
)


def run(separator_psi: float):
    test = ProductionTestRecord(
        well_id="SYNTHETIC-1", test_date="2026-12-25", well_type=WellType.FLOWING,
        duration_hours=8.0, oil_rate_bopd=500.0, gas_rate_mscfd=250.0,
        water_rate_bwpd=100.0, flowing_wellhead_pressure_psi=800.0,
        separator_pressure_psi=separator_psi, static_wellhead_pressure_psi=1200.0,
        rate_start_bopd=495.0, rate_end_bopd=505.0,
    )
    return ReconciliationWorkflow().run(test=test, ipr=IPR, tubing=TUBING, fluid=FLUID)


def test_choke_flag_alone_gets_its_own_recommendation():
    result = run(500.0)
    assert result.nonlinearity_flags == [NonlinearityFlag.CHOKE_NEAR_CRITICAL]
    assert result.qc_score.flags == [] and not result.gigo_result.flagged
    assert len(result.recommendations) == 1
    text = result.recommendations[0]
    assert "0.528" in text and "choke" in text.lower()
    assert "Proceed" not in text


def test_no_flag_text_names_the_checks_without_acceptable():
    result = run(200.0)
    assert result.nonlinearity_flags == [] and result.qc_score.flags == []
    assert not result.gigo_result.flagged
    assert result.recommendations == [
        "No QC, nonlinearity or model-to-test divergence flag was raised. "
        "Proceed with nodal analysis calibration."
    ]


def test_every_nonlinearity_flag_has_a_recommendation():
    wf = ReconciliationWorkflow()
    clean = run(200.0)
    for flag in NonlinearityFlag:
        recs = wf._build_recommendations(clean.qc_score, [flag], clean.gigo_result)
        assert not any("Proceed" in r for r in recs), flag
