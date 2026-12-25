"""Issue #7105 (floating_wind module report): the LCOE engine refuses impossible inputs.

Before the fix ``design_life_years=True`` was read as a 1-year life (base case
LCOE $1,989.78/MWh instead of $184.00/MWh), ``turbine_count=True`` as one
turbine, an infinite turbine rating gave a NaN LCOE and an infinite cost gave
an infinite LCOE.
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.economics import ProjectEconomics, base_case


def case(**update):
    data = base_case().model_dump()
    for key, value in update.items():
        if key in data["financial"]:
            data["financial"][key] = value
        elif key in data["capex"]:
            data["capex"][key] = value
        else:
            data[key] = value
    return data


@pytest.mark.parametrize("field", ["design_life_years", "turbine_count"])
def test_boolean_counts_are_refused(field):
    with pytest.raises(ValidationError, match=field):
        ProjectEconomics.model_validate(case(**{field: True}))


@pytest.mark.parametrize(
    "field", ["turbine_rating_mw", "opex_per_kw_year", "decomex_per_kw", "mooring", "water_depth_m"]
)
def test_infinite_values_are_refused(field):
    with pytest.raises(ValidationError, match=field):
        ProjectEconomics.model_validate(case(**{field: math.inf}))


def test_integer_counts_still_accepted():
    econ = ProjectEconomics.model_validate(case(design_life_years=25, turbine_count=33))
    assert econ.financial.design_life_years == 25 and econ.turbine_count == 33
