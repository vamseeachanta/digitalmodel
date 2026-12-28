# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""water_injection_pump_power: overflow and signed-zero findings of the #7104 report.

Synthetic duty values, not equipment data. Hand case: 12 MPa x 0.25 m3/s =
3,000,000 W = 3000 kW hydraulic; at efficiency 0.75 the shaft power is 4000 kW.
"""

import math

import pytest

from digitalmodel.field_development.facility_sizing import water_injection_pump_power


def test_hand_case():
    result = water_injection_pump_power(0.25, 12e6, 0.75)
    assert result.hydraulic_power_kw == pytest.approx(12e6 * 0.25 / 1000.0, rel=1e-15)
    assert result.shaft_power_kw == pytest.approx(3000.0 / 0.75, rel=1e-15)


@pytest.mark.parametrize("flow, pressure, efficiency", [
    (1e300, 1e300, 0.5),      # hydraulic power overflows
    (1e300, 1e10, 1e-300),    # shaft power overflows
])
def test_overflowing_power_refused(flow, pressure, efficiency):
    """F1: finite inputs whose power overflows returned inf kW."""
    with pytest.raises(ValueError, match="power"):
        water_injection_pump_power(flow, pressure, efficiency)


def test_negative_zero_flow_returns_positive_zero():
    """F2: a flow of -0.0 returned -0.0 kW."""
    result = water_injection_pump_power(-0.0, 1e6, 0.5)
    assert result.hydraulic_power_kw == 0.0 and math.copysign(1.0, result.hydraulic_power_kw) == 1.0
    assert math.copysign(1.0, result.shaft_power_kw) == 1.0


@pytest.mark.parametrize("bad", [True, "1.0", None])
@pytest.mark.parametrize("position", [0, 1, 2])
def test_non_numeric_input_raises_type_error(bad, position):
    """F3: a boolean, text or None input raises TypeError, not ValueError."""
    args = [0.25, 12e6, 0.75]
    args[position] = bad
    with pytest.raises(TypeError):
        water_injection_pump_power(*args)


def test_docstring_names_the_type_error():
    """F3: the Raises section listed ValueError only."""
    raises = water_injection_pump_power.__doc__.split("Raises:", 1)[1]
    assert "TypeError" in raises
    for word in ("boolean", "text", "None"):
        assert word in raises
