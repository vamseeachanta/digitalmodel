"""Report revision N (#7105): the standardisation lever, worked by hand, and its input review.

H21: the synthetic project of the report (10 x 10 MW, CF 0.4, d = 5 %, g = 2 %,
N = 20 years, CAPEX 4,000 $/kW) on the packaged learning curve (LR 0.90,
reference 100 units, substructure and installation) at 400 cumulative units,
two doublings, so the learning factor is 0.9^2 = 0.81. A 10 % standardisation
discount on substructure, installation and development composes with it.

F31: LearningCurve.factor took a NaN count (NaN CAPEX), an infinite count (zero
CAPEX) and True (one unit). F32: a boolean learning rate, reference count or
discount fraction was read as a number, and an infinite reference count passed
construction and failed later with a ZeroDivisionError. F33: a component named
twice in a discount applied the discount twice (substructure 2,278 $/kW at 10 %
became 1,845.18, a 19 % cut); a component named twice is now refused.
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.economics import ProjectEconomics, compute_lcoe
from digitalmodel.floating_wind.standardization import (
    LearningCurve,
    StandardizationDiscount,
    apply_standardization,
    default_learning_curve,
    lcoe_with_standardization,
)

SYNTHETIC = {
    "name": "synthetic_100MW", "turbine_rating_mw": 10.0, "turbine_count": 10, "capacity_factor": 0.4,
    "financial": {"discount_rate": 0.05, "inflation_rate": 0.02, "design_life_years": 20},
    "capex": {"turbine": 1500.0, "substructure": 1000.0, "mooring": 300.0, "array_cable": 200.0,
              "export_cable": 300.0, "installation": 500.0, "development": 200.0},
    "opex_per_kw_year": 100.0, "decomex_per_kw": 200.0,
}
DISCOUNT = StandardizationDiscount(
    fraction=0.10, components=["substructure", "installation", "development"]
)


def _econ():
    return ProjectEconomics.from_mapping(SYNTHETIC)


def _energy_discounted_mwh():
    aep = 10 * 10.0 * 8760.0 * 0.4
    return sum(aep / 1.05**t for t in range(1, 21))


def test_h21_learning_factor_two_doublings():
    lc = default_learning_curve()
    assert (lc.learning_rate, lc.reference_units) == (0.90, 100.0)
    assert lc.factor(400.0) == pytest.approx(0.81, rel=1e-12)


def test_h21_capex_components_by_hand():
    capex = apply_standardization(_econ(), cumulative_units=400.0, discount=DISCOUNT).capex
    assert capex.substructure == pytest.approx(1000.0 * 0.81 * 0.90, rel=1e-12)  # 729.0
    assert capex.installation == pytest.approx(500.0 * 0.81 * 0.90, rel=1e-12)  # 364.5
    assert capex.development == pytest.approx(200.0 * 0.90, rel=1e-12)  # 180.0
    assert (capex.turbine, capex.mooring, capex.array_cable, capex.export_cable) == (
        1500.0, 300.0, 200.0, 300.0,
    )
    assert capex.total_per_kw == pytest.approx(3573.5, rel=1e-12)


def test_h21_lcoe_drop_equals_capex_drop_over_discounted_energy():
    base = compute_lcoe(_econ()).lcoe_usd_per_mwh
    new = lcoe_with_standardization(
        _econ(), cumulative_units=400.0, discount=DISCOUNT
    ).lcoe_usd_per_mwh
    drop = (4000.0 - 3573.5) * 100_000.0 / _energy_discounted_mwh()
    assert base - new == pytest.approx(drop, rel=1e-12)
    assert drop == pytest.approx(9.767, abs=5e-4)


@pytest.mark.parametrize("units", [math.nan, math.inf, -math.inf, True])
def test_f31_factor_refuses_non_finite_or_boolean_count(units):
    with pytest.raises(ValueError):
        default_learning_curve().factor(units)


def test_f31_apply_refuses_nan_count():
    with pytest.raises(ValueError):
        apply_standardization(_econ(), cumulative_units=math.nan)


@pytest.mark.parametrize(
    "build",
    [
        lambda: LearningCurve(learning_rate=True),
        lambda: LearningCurve(reference_units=True),
        lambda: LearningCurve(reference_units=math.inf),
        lambda: StandardizationDiscount(fraction=False),
    ],
)
def test_f32_refuses_boolean_or_infinite_inputs(build):
    with pytest.raises(ValidationError):
        build()


def test_f33_refuses_component_named_twice():
    with pytest.raises(ValidationError):
        StandardizationDiscount(fraction=0.1, components=["substructure", "substructure"])
    with pytest.raises(ValidationError):
        LearningCurve(components=["installation", "installation"])
