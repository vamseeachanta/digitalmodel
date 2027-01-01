"""Scale and reliability inputs that bypassed validation (#7105 F6, F7).

F6: scale_economics updated the project with model_copy, which does not
validate. A turbine_count of True was read as one turbine and gave
$1,395.62/MWh for the base case; 33.5 turbines were accepted; an infinite
rating gave a NaN LCOE; a zero rating raised ZeroDivisionError.

F7: ReliabilityScenario read failure_rate_reduction=True as 1.0, a 100 %
failure-rate reduction.
"""

import datetime
import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.floating_wind.economics import base_case, compute_lcoe
from digitalmodel.floating_wind.reliability import ReliabilityScenario, lcoe_with_reliability
from digitalmodel.floating_wind.scaling import lcoe_at_scale, scale_economics


@pytest.mark.parametrize(
    "rating, count",
    [(15.0, True), (15.0, 33.5), (math.inf, 33), (math.nan, 33), (0.0, 33),
     (-15.0, 33), (15.0, 0), (True, 33)],
)
def test_invalid_scale_is_refused(rating, count):
    with pytest.raises(ValueError):
        scale_economics(base_case(), turbine_rating_mw=rating, turbine_count=count)


def test_reference_scale_is_still_the_identity():
    base = base_case()
    scaled = lcoe_at_scale(base, turbine_rating_mw=15.0, turbine_count=33)
    assert scaled.lcoe_usd_per_mwh == pytest.approx(
        compute_lcoe(base).lcoe_usd_per_mwh, rel=1e-12)


@pytest.mark.parametrize(
    "field", ["failure_rate_reduction", "failure_related_opex_fraction",
              "base_availability_loss"],
)
@pytest.mark.parametrize("flag", [True, np.True_, np.array(True)], ids=repr)
def test_boolean_reliability_input_is_refused(field, flag):
    values = {"failure_rate_reduction": 0.5, field: flag}
    with pytest.raises(ValueError, match="must be a real scalar"):
        ReliabilityScenario(**values)


# #7324 after-merge read: np.True_ and np.array(True) passed the bool-only
# check and were read as 1.0 (a 100 % reduction, 139.539 $/MWh). Every
# coefficient now goes through economics._checked_number (validate.finite).
_RELIABILITY_FIELDS = ["failure_rate_reduction", "failure_related_opex_fraction",
                       "base_availability_loss"]
_NOT_A_NUMBER = [
    True, False, np.True_, np.False_, np.array(True), np.array(False),
    math.nan, np.float64("nan"), math.inf, -math.inf, None, "0.5", "abc", b"0.5",
    0.5 + 0j, np.complex128(0.5), np.timedelta64(1, "D"), np.datetime64("2020-01-01"),
    datetime.timedelta(days=1), datetime.datetime(2020, 1, 1),
    np.ma.masked_array(0.5, mask=True), np.array([0.5]), [0.5], {},
]


@pytest.mark.parametrize("field", _RELIABILITY_FIELDS)
@pytest.mark.parametrize("value", _NOT_A_NUMBER, ids=repr)
def test_non_number_reliability_input_is_refused(field, value):
    values = {"failure_rate_reduction": 0.5, field: value}
    with pytest.raises(ValueError):
        ReliabilityScenario(**values)


@pytest.mark.parametrize("field", _RELIABILITY_FIELDS)
@pytest.mark.parametrize(
    "value", [0.0, -0.0, 0, 0.5, np.float64(0.5), np.float32(0.5), np.int64(0),
              np.array(0.5), Decimal("0.5"), Fraction(1, 2)], ids=repr,
)
def test_numeric_reliability_input_is_accepted(field, value):
    values = {"failure_rate_reduction": 0.5, field: value}
    scenario = ReliabilityScenario(**values)
    assert getattr(scenario, field) == float(value)
    assert type(getattr(scenario, field)) is float


def test_numpy_reduction_gives_the_python_value():
    # r = 0.5 on the packaged base: 161.396 $/MWh, the same for every real type.
    expected = lcoe_with_reliability(
        base_case(), ReliabilityScenario(failure_rate_reduction=0.5)).lcoe_usd_per_mwh
    assert expected == pytest.approx(161.396, abs=5e-4)
    for value in (np.float64(0.5), np.array(0.5), Decimal("0.5")):
        got = lcoe_with_reliability(
            base_case(), ReliabilityScenario(failure_rate_reduction=value))
        assert got.lcoe_usd_per_mwh == expected


@pytest.mark.parametrize("field", _RELIABILITY_FIELDS)
@pytest.mark.parametrize("bad", [np.True_, np.array(True), math.nan, -0.1])
def test_reliability_revalidates_assignment_and_unchecked_copies(field, bad):
    scenario = ReliabilityScenario(failure_rate_reduction=0.5)
    with pytest.raises(ValueError, match=field):
        setattr(scenario, field, bad)
    unchecked = scenario.model_copy(update={field: bad})
    with pytest.raises(ValueError, match=field):
        lcoe_with_reliability(base_case(), unchecked)
