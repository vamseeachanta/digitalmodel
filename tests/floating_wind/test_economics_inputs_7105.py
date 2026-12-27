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


# --- #7245 after-merge read: NumPy booleans and other non-numbers ------------

import datetime
from decimal import Decimal

import numpy as np

from digitalmodel.floating_wind.economics import compute_lcoe, opex_year_usd

COUNT_FIELDS = ["design_life_years", "turbine_count"]
FLOAT_FIELDS = [
    "discount_rate", "inflation_rate", "turbine_rating_mw", "capacity_factor",
    "water_depth_m", "distance_to_shore_km", "opex_per_kw_year", "decomex_per_kw",
    "turbine", "substructure", "mooring", "array_cable", "export_cable",
    "installation", "development",
]
BOOLEANS = [True, False, np.True_, np.False_, np.array(True), np.array(True, dtype=object)]
NOT_NUMBERS = [
    None, math.nan, np.float64("nan"), np.timedelta64(5), np.datetime64("2026-01-01"),
    datetime.timedelta(days=1), datetime.datetime(2026, 1, 1), 1 + 0j, np.ma.masked,
    "", "abc", "1e999", "nan", [], {},
]


@pytest.mark.parametrize("value", BOOLEANS, ids=lambda v: f"{type(v).__name__}-{v!r}")
@pytest.mark.parametrize("field", COUNT_FIELDS + FLOAT_FIELDS)
def test_every_boolean_kind_is_refused(field, value):
    # On main np.True_ as the life gave a one-year life and 1,989.78 $/MWh.
    with pytest.raises(ValidationError, match=field):
        ProjectEconomics.model_validate(case(**{field: value}))


@pytest.mark.parametrize("value", NOT_NUMBERS, ids=lambda v: f"{type(v).__name__}-{v!r}")
@pytest.mark.parametrize("field", COUNT_FIELDS + FLOAT_FIELDS)
def test_non_numbers_are_refused(field, value):
    with pytest.raises(ValidationError, match=field):
        ProjectEconomics.model_validate(case(**{field: value}))


def test_fully_missing_required_field_is_refused():
    data = case()
    del data["turbine_count"]
    with pytest.raises(ValidationError, match="turbine_count"):
        ProjectEconomics.model_validate(data)


@pytest.mark.parametrize(
    "life", [25, np.int64(25), np.int32(25), np.uint16(25), np.array(25), 25.0, Decimal("25")],
    ids=repr,
)
def test_numpy_and_exact_numbers_keep_the_base_case(life):
    # 183.998799 $/MWh, the base case value redone in exact rationals by the second reader.
    data = case(design_life_years=life, turbine_count=np.int64(33), capacity_factor=np.float32(0.5))
    econ = ProjectEconomics.model_validate(data)
    assert econ.financial.design_life_years == 25 and econ.turbine_count == 33
    assert type(econ.financial.design_life_years) is int
    assert compute_lcoe(econ).lcoe_usd_per_mwh == pytest.approx(183.998799, abs=5e-7)


def test_fractional_count_is_refused():
    with pytest.raises(ValidationError, match="design_life_years"):
        ProjectEconomics.model_validate(case(design_life_years=25.5))


@pytest.mark.parametrize(
    "year", [True, np.True_, 1.5, 0, 0.5, math.nan, None, "1", np.timedelta64(1)], ids=repr
)
def test_opex_year_refuses_non_whole_years(year):
    with pytest.raises((ValueError, TypeError)):
        opex_year_usd(base_case(), year)


@pytest.mark.parametrize("year", [1, np.int64(1), 1.0])
def test_opex_year_one_is_the_year_one_basis(year):
    # 140 $/kW/yr x 495,000 kW = 69,300,000 $.
    assert opex_year_usd(base_case(), year) == pytest.approx(69_300_000.0, rel=1e-15)


@pytest.mark.parametrize("year", [3, np.int32(3), np.int64(3), 3.0, Decimal("3")], ids=repr)
def test_opex_year_accepts_every_integral_real(year):
    # 140 $/kW/yr x 495,000 kW x 1.03**2 = 69,300,000 x 1.0609 = 73,520,370 $.
    assert opex_year_usd(base_case(), year) == pytest.approx(73_520_370.0, rel=1e-14)


def test_unknown_decommissioning_key_279():
    data = case(decomex_per_kw=200)
    data["decomex_per_kW"] = data.pop("decomex_per_kw")
    with pytest.raises(ValidationError, match="decomex_per_kW"):
        ProjectEconomics.model_validate(data)
