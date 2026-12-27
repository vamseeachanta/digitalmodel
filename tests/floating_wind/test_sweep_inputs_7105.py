"""``sweep`` refuses lever changes that gave an invalid project; H14 by hand
(#7105, rev G).

F17: ``apply_change`` copied the project with ``model_copy``, which does not
validate. A capacity factor of 1.5 gave $61.33/MWh, a discount rate of 0 gave
$120.62/MWh (the model requires 0 < rate < 1), an infinite or NaN scale gave an
infinite or NaN LCOE, and a text field took a number.
F18: a boolean ``value`` or ``scale`` was read as 1 (``value=True`` made the
substructure $1/kW).
F19: an integer field took ``round(current * scale)``, so design life 25 x 1.01
stayed 25 years and the row repeated the base LCOE without a note.

H14 checks the arithmetic of one sweep row, not the cost method: CAPEX enters
LCOE linearly, so a substructure change of dC $/kW moves LCOE by
dC * P_kW / E_disc, with E_disc = AEP * (1 - (1 + d)^-n) / d (closed-form
annuity, independent of the module's year-by-year sum).
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.floating_wind.economics import base_case
from digitalmodel.floating_wind.sweep import (
    DriverScenario,
    LeverChange,
    apply_change,
    run_sweep,
)


@pytest.fixture
def econ():
    return base_case()


@pytest.mark.parametrize(
    "change",
    [
        dict(path="capacity_factor", value=1.5),
        dict(path="financial.discount_rate", value=0.0),
        dict(path="capex.substructure", scale=-1.0),
        dict(path="turbine_count", scale=0.0),
    ],
)
def test_f17_out_of_range_result_is_refused(econ, change):
    with pytest.raises(ValidationError):
        apply_change(econ, LeverChange(**change))


@pytest.mark.parametrize("bad", [math.inf, -math.inf, math.nan])
@pytest.mark.parametrize("key", ["scale", "value"])
def test_f17_non_finite_lever_is_refused(key, bad):
    with pytest.raises(ValidationError, match="finite"):
        LeverChange(path="capex.substructure", **{key: bad})


def test_f17_text_field_is_refused(econ):
    with pytest.raises(ValueError, match="numeric"):
        apply_change(econ, LeverChange(path="name", value=3.0))
    with pytest.raises(ValueError, match="numeric"):
        apply_change(econ, LeverChange(path="fabrication_region", scale=2.0))


@pytest.mark.parametrize("key", ["scale", "value"])
def test_f18_boolean_lever_is_refused(key):
    with pytest.raises(ValidationError, match="boolean"):
        LeverChange(path="capex.substructure", **{key: True})


def test_f19_non_integer_result_for_integer_field_is_refused(econ):
    with pytest.raises(ValueError, match="whole number"):
        apply_change(econ, LeverChange(path="financial.design_life_years", scale=1.01))
    with pytest.raises(ValueError, match="whole number"):
        apply_change(econ, LeverChange(path="financial.design_life_years", value=25.5))


def test_f19_exact_integer_result_is_kept(econ):
    # 25 * 1.2 is 30.000000000000004 in floating point: still 30 years.
    changed = apply_change(econ, LeverChange(path="financial.design_life_years", scale=1.2))
    assert changed.financial.design_life_years == 30
    assert isinstance(changed.financial.design_life_years, int)


def test_h14_substructure_minus_25_percent_by_hand(econ):
    d = econ.financial.discount_rate
    n = econ.financial.design_life_years
    p_kw = econ.turbine_rating_mw * econ.turbine_count * 1000.0
    aep = p_kw / 1000.0 * 8760.0 * econ.capacity_factor
    e_disc = aep * (1.0 - (1.0 + d) ** -n) / d
    d_capex = -0.25 * econ.capex.substructure
    expected_delta = d_capex * p_kw / e_disc
    (row,) = run_sweep(
        econ,
        [DriverScenario(name="sub-25", changes=[LeverChange(path="capex.substructure", scale=0.75)])],
    )
    assert row.delta_vs_base == pytest.approx(expected_delta, rel=1e-9)
    assert row.delta_vs_base == pytest.approx(-10.171, abs=5e-4)  # 569.5 $/kW x 495,000 kW / 27,715,594 MWh
