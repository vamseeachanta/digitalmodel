"""Review finding F19 of the nonlinearity flag detector (#7109).

F19: ``NonlinearityDetector.detect`` did not check the test record. A NaN or
infinite input compares False with every threshold, so an invalid record was
reported as clean: a NaN duration gave no transient flag, a NaN water rate no
watercut flag, an infinite gas-lift rate no instability flag, and a negative
flowing wellhead pressure skipped the choke check. A text well type raised
KeyError. The detector now refuses such records with the scorer's
``validate_test_record`` (ValueError naming the field).
"""

import math

import pytest

from digitalmodel.production_engineering.nonlinearity_flags import (
    NonlinearityDetector,
    NonlinearityFlag,
)
from digitalmodel.production_engineering.test_quality_scorer import (
    ProductionTestRecord,
    WellType,
)


def _record(**overrides):
    values = dict(
        well_id="W-1",
        test_date="2026-12-25",
        well_type=WellType.FLOWING,
        duration_hours=12.0,
        oil_rate_bopd=1000.0,
        gas_rate_mscfd=1000.0,
        water_rate_bwpd=100.0,
        flowing_wellhead_pressure_psi=800.0,
        separator_pressure_psi=200.0,
        static_wellhead_pressure_psi=1000.0,
    )
    values.update(overrides)
    return ProductionTestRecord(**values)


detector = NonlinearityDetector()


def test_valid_clean_record_still_has_no_flags():
    # 12 h >= 2 x 4 h; GOR 1000 scf/bbl; watercut 100/1100 = 0.091;
    # separator ratio 200/800 = 0.25 <= 0.528.
    assert detector.detect(_record()) == []


def test_valid_record_still_flags_each_condition():
    flags = detector.detect(_record(
        well_type=WellType.GAS_LIFT, duration_hours=10.0,
        oil_rate_bopd=100.0, gas_rate_mscfd=10.0, water_rate_bwpd=900.0,
        separator_pressure_psi=700.0,
        gas_lift_rate_start_mscfd=700.0, gas_lift_rate_end_mscfd=1300.0))
    assert flags == [
        NonlinearityFlag.TRANSIENT_FLOW,
        NonlinearityFlag.SLUG_FLOW_LIKELY,
        NonlinearityFlag.GAS_LIFT_INSTABILITY,
        NonlinearityFlag.CHOKE_NEAR_CRITICAL,
        NonlinearityFlag.HIGH_WATERCUT,
    ]


@pytest.mark.parametrize(
    ("field", "value"),
    [
        ("duration_hours", math.nan),
        ("duration_hours", math.inf),
        ("duration_hours", -1.0),
        ("duration_hours", True),
        ("water_rate_bwpd", math.nan),
        ("oil_rate_bopd", -100.0),
        ("gas_rate_mscfd", math.inf),
        ("flowing_wellhead_pressure_psi", math.nan),
        ("separator_pressure_psi", math.inf),
        ("static_wellhead_pressure_psi", 0.0),
    ],
)
def test_invalid_record_is_refused_not_reported_clean(field, value):
    with pytest.raises(ValueError, match=field):
        detector.detect(_record(**{field: value}))


def test_infinite_gas_lift_rate_is_refused():
    record = _record(well_type=WellType.GAS_LIFT,
                     gas_lift_rate_start_mscfd=1000.0,
                     gas_lift_rate_end_mscfd=math.inf)
    with pytest.raises(ValueError, match="gas_lift_rate_end_mscfd"):
        detector.detect(record)


def test_negative_flowing_pressure_is_refused():
    # validate_test_record only requires a finite FWHP; the detector divides
    # by it, so a value at or below 0 psi is refused here.
    with pytest.raises(ValueError, match="flowing_wellhead_pressure_psi"):
        detector.detect(_record(flowing_wellhead_pressure_psi=-800.0))


def test_text_well_type_is_refused_not_key_error():
    with pytest.raises(ValueError, match="well_type"):
        detector.detect(_record(well_type="flowing"))
