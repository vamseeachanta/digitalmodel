"""Scale and reliability inputs that bypassed validation (#7105 F3, F4).

F3: scale_economics updated the project with model_copy, which does not
validate. A turbine_count of True was read as one turbine and gave
$1,395.62/MWh for the base case; 33.5 turbines were accepted; an infinite
rating gave a NaN LCOE; a zero rating raised ZeroDivisionError.

F4: ReliabilityScenario read failure_rate_reduction=True as 1.0, a 100 %
failure-rate reduction.
"""

import math

import pytest

from digitalmodel.floating_wind.economics import base_case, compute_lcoe
from digitalmodel.floating_wind.reliability import ReliabilityScenario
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
def test_boolean_reliability_input_is_refused(field):
    values = {"failure_rate_reduction": 0.5, field: True}
    with pytest.raises(ValueError, match="boolean"):
        ReliabilityScenario(**values)
