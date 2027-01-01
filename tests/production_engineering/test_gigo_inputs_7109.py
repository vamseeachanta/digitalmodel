"""Review findings F22 to F24 of the production_engineering module report (#7109).

F22: ``GigoDetector.compare`` did not check the test record. An infinite
end rate was accepted (the stabilisation rule then compares NaN, False); a
NaN oil rate or a negative water rate was refused only by the VLP traverse,
as a water cut, without naming the field; a static wellhead pressure of 0 psi
raised ZeroDivisionError in the drawdown rule.
F23: a test GOR of 0 scf/bbl (no gas on test) was replaced by 500 scf/bbl in
the VLP traverse, because ``0.0 or 500.0`` is 500.0.
F24: a non-finite model rate from the IPR gave a NaN divergence and no flag.
"""

import math

import pytest

from digitalmodel.production_engineering.gigo_detector import GigoDetector
from digitalmodel.production_engineering.ipr_models import ReservoirConditions, VogelIpr
from digitalmodel.production_engineering.test_quality_scorer import (
    ProductionTestRecord,
    WellType,
)
from digitalmodel.production_engineering.vlp_correlations import (
    FlowConditions,
    FluidProperties,
    TubingConfig,
    simplified_homogeneous_pwf,
)

TUBING = TubingConfig(depth_ft=6000.0, tubing_id_in=2.441, roughness_in=0.0006)
FLUID = FluidProperties(oil_api=35.0, gas_gravity=0.65, temperature_f=150.0)
IPR = VogelIpr(
    reservoir=ReservoirConditions(
        reservoir_pressure_psi=3000.0, bubble_point_psi=3000.0,
        productivity_index_bopd_psi=2.0),
    qmax_bopd=2000.0,
)


def record(**overrides) -> ProductionTestRecord:
    values = dict(
        well_id="SYN-1", test_date="2026-01-15", well_type=WellType.FLOWING,
        duration_hours=8.0, oil_rate_bopd=500.0, gas_rate_mscfd=250.0,
        water_rate_bwpd=100.0, flowing_wellhead_pressure_psi=800.0,
        separator_pressure_psi=200.0, static_wellhead_pressure_psi=1200.0,
        rate_start_bopd=495.0, rate_end_bopd=505.0,
    )
    values.update(overrides)
    return ProductionTestRecord(**values)


def compare(test, ipr=IPR):
    return GigoDetector().compare(test, ipr, TUBING, FLUID, whp_psi=200.0)


@pytest.mark.parametrize("field, value, message", [
    ("oil_rate_bopd", float("nan"), "oil_rate_bopd must be finite"),
    ("water_rate_bwpd", -100.0, "water_rate_bwpd must be nonnegative"),
    ("static_wellhead_pressure_psi", 0.0, "static_wellhead_pressure_psi must be positive"),
    ("rate_end_bopd", float("inf"), "rate_end_bopd must be finite"),
])
def test_f22_invalid_record_is_refused(field, value, message):
    with pytest.raises(ValueError, match=message):
        compare(record(**{field: value}))


def test_f23_zero_test_gor_is_used_as_zero():
    test = record(gas_rate_mscfd=0.0)
    assert test.gor_scf_per_bbl == 0.0
    rate = compare(test).model_rate_bopd
    flow = FlowConditions(q_l_bopd=rate, watercut=100.0 / 600.0, gor_scf_per_bbl=0.0)
    expected = IPR.flow_rate(simplified_homogeneous_pwf(flow, TUBING, FLUID, 200.0))
    assert compare(test).model_rate_bopd == pytest.approx(expected, rel=1e-12)


class _NanIpr:
    def flow_rate(self, pwf_psi: float) -> float:
        return math.nan

    def flowing_pressure(self, q_bopd: float) -> float:
        return math.nan


def test_f24_non_finite_model_rate_is_refused():
    with pytest.raises(ValueError, match="model rate"):
        compare(record(), ipr=_NanIpr())
