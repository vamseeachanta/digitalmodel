"""F4 of the #7115 report: the shared ITC 69 tonnage equations refuse booleans
and inputs whose result is not representable, as the naval_architecture facade does.

Synthetic inputs only. Hand case for the unchanged path: V = 10 000 m3 gives
K1 = 0.2 + 0.02 x 4 = 0.28 and GT = 2800.
"""

from importlib import import_module

import pytest

# The packages re-export a function named tonnage, so import the modules by name.
eq = import_module("digitalmodel.alt_fuel_ship_sizing.tonnage")
facade = import_module("digitalmodel.naval_architecture.tonnage")

BASE = (10_000.0, 5_000.0, 6.0, 9.0)


def test_hand_case_unchanged():
    assert eq.gross_tonnage(10_000.0) == pytest.approx(2800.0, rel=1e-15)
    assert eq.tonnage(*BASE).gross_tonnage == pytest.approx(2800.0, rel=1e-15)


@pytest.mark.parametrize("position", [0, 1, 2, 3])
def test_boolean_volume_or_dimension_refused(position):
    """True was taken as 1 m3 or 1 m."""
    args = list(BASE)
    args[position] = True
    with pytest.raises(ValueError, match="real number"):
        eq.tonnage(*args)
    with pytest.raises(ValueError):
        facade.tonnage(*args)


@pytest.mark.parametrize("bad", [True, "10000"])
def test_gross_tonnage_refuses_non_numbers(bad):
    with pytest.raises(ValueError, match="real number"):
        eq.gross_tonnage(bad)


@pytest.mark.parametrize("call", [
    lambda: eq.gross_tonnage(1e308),                      # K1 x V overflows to inf
    lambda: eq.gross_tonnage(10 ** 400),                  # isfinite() raises OverflowError
    lambda: eq.tonnage(1e308, 1e308, 6.0, 9.0),           # GT and NT overflow
    lambda: eq.tonnage(10_000.0, 5_000.0, 1e308, 1e308),  # 4d and 3D overflow
])
def test_unrepresentable_result_refused(call):
    with pytest.raises(ValueError, match="numeric range|finite"):
        call()
