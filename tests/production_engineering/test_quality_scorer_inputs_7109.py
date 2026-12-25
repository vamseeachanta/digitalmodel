"""Review findings F16 and F17 of the production test quality scorer (#7109).

F16: a static wellhead pressure of 0 psi raised ZeroDivisionError in the
drawdown criterion instead of a ValueError naming the input.
F17: invalid records were scored as if they were measurements. An infinite
duration took the full duration credit; a negative static wellhead pressure
took the full drawdown credit; an infinite flowing wellhead pressure took the
full separator credit; a boolean duration was read as 1 h.
"""

import math

import pytest

from digitalmodel.production_engineering.test_quality_scorer import (
    ProductionTestQualityScorer,
    ProductionTestRecord,
    WellType,
)


def _record(**overrides):
    values = dict(
        well_id="W-1",
        test_date="2026-12-25",
        well_type=WellType.FLOWING,
        duration_hours=8.0,
        oil_rate_bopd=1000.0,
        gas_rate_mscfd=500.0,
        water_rate_bwpd=100.0,
        flowing_wellhead_pressure_psi=800.0,
        separator_pressure_psi=500.0,
        static_wellhead_pressure_psi=1000.0,
        rate_start_bopd=1000.0,
        rate_end_bopd=1020.0,
    )
    values.update(overrides)
    return ProductionTestRecord(**values)


scorer = ProductionTestQualityScorer()


def test_valid_record_still_scores_100():
    assert scorer.score(_record()).score == 100.0


def test_zero_static_pressure_is_refused_not_divided_by():
    """F16: 0 psi static WHP raised ZeroDivisionError."""
    with pytest.raises(ValueError, match="static_wellhead_pressure_psi"):
        scorer.score(_record(static_wellhead_pressure_psi=0.0))


@pytest.mark.parametrize(
    "field, value",
    [
        ("duration_hours", math.inf),
        ("duration_hours", math.nan),
        ("duration_hours", -1.0),
        ("duration_hours", True),
        ("static_wellhead_pressure_psi", -100.0),
        ("static_wellhead_pressure_psi", math.nan),
        ("flowing_wellhead_pressure_psi", math.inf),
        ("flowing_wellhead_pressure_psi", math.nan),
        ("separator_pressure_psi", math.nan),
        ("separator_pressure_psi", -math.inf),
        ("oil_rate_bopd", -10.0),
        ("water_rate_bwpd", math.nan),
        ("gas_rate_mscfd", math.inf),
        ("rate_start_bopd", math.nan),
        ("rate_end_bopd", -5.0),
        ("gas_lift_rate_start_mscfd", math.inf),
        ("gas_lift_rate_end_mscfd", -1.0),
        ("oil_rate_bopd", "1000"),
    ],
)
def test_invalid_input_is_refused(field, value):
    """F17: each value was scored; it is now refused with its field name."""
    with pytest.raises(ValueError, match=field):
        scorer.score(_record(**{field: value}))


def test_negative_static_pressure_took_full_drawdown_credit_before():
    """F17 counterexample: static -100 psi, FWHP 50 psi gave drawdown 1.5."""
    with pytest.raises(ValueError, match="static_wellhead_pressure_psi"):
        scorer.score(_record(static_wellhead_pressure_psi=-100.0,
                             flowing_wellhead_pressure_psi=50.0,
                             separator_pressure_psi=10.0))


def test_well_type_must_be_the_enum():
    with pytest.raises(ValueError, match="well_type"):
        scorer.score(_record(well_type="flowing"))


def test_zero_rates_and_duration_stay_scorable():
    """Boundary of F17: nonnegative means zero is accepted, not refused."""
    result = scorer.score(_record(duration_hours=0.0, oil_rate_bopd=0.0,
                                  gas_rate_mscfd=0.0, water_rate_bwpd=0.0,
                                  rate_start_bopd=0.0, rate_end_bopd=0.0))
    # duration 0 < 4 h: 0; zero mean rate: 0; drawdown 20; separator 15; gas lift n/a 10.
    assert result.score == 45.0
