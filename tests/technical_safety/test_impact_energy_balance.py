"""Impact energy balance (#3840 item 4): hand values and refused inputs.

Synthetic inputs: E_k = 0.5 x 5,000,000 kg x (1 + 0.4) x 0.5^2 = 875,000 J.
The added-mass coefficient 0.4 and the absorbed energies are chosen for clean
arithmetic; they are not code values.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.technical_safety.impact_energy_balance import impact_energy_balance

E_K = 0.5 * 5_000_000.0 * (1.0 + 0.4) * 0.5**2  # 875,000 J


def test_balanced_hand_value():
    r = impact_energy_balance(
        E_K, {"ship": 400_000.0, "fender": 300_000.0, "dent": 50_000.0, "frame": 125_000.0})
    assert E_K == 875_000.0
    assert r.absorbed_j == 875_000.0
    assert r.residual_j == 0.0
    assert r.status == "balanced"
    assert r.shares == pytest.approx(
        {"ship": 400 / 875, "fender": 300 / 875, "dent": 50 / 875, "frame": 125 / 875}, rel=1e-12)
    assert r.largest_mechanism == "ship"


def test_unaccounted_energy_is_reported():
    """875,000 - 850,000 = 25,000 J, 2.857 % of E_k, above the 1 % tolerance."""
    r = impact_energy_balance(
        E_K, {"ship": 400_000.0, "fender": 300_000.0, "dent": 50_000.0, "frame": 100_000.0})
    assert r.residual_j == 25_000.0
    assert r.residual_fraction == pytest.approx(25 / 875, rel=1e-12)
    assert r.status == "unabsorbed"


def test_over_absorbed_is_reported():
    r = impact_energy_balance(
        E_K, {"ship": 400_000.0, "fender": 300_000.0, "dent": 50_000.0, "frame": 150_000.0})
    assert r.residual_j == -25_000.0
    assert r.status == "over_absorbed"


def test_retained_kinetic_energy_and_tolerance():
    """A compliant installation keeps 75,000 J as motion: 875 - 75 = 800 kJ to absorb."""
    r = impact_energy_balance(E_K, {"ship": 500_000.0, "frame": 296_000.0},
                              retained_kinetic_j=75_000.0, rel_tol=0.005)
    assert r.residual_j == 4_000.0
    assert r.residual_fraction == pytest.approx(4_000 / 875_000, rel=1e-12)
    assert r.status == "balanced"
    assert impact_energy_balance(E_K, {"ship": 500_000.0, "frame": 296_000.0},
                                 retained_kinetic_j=75_000.0, rel_tol=0.004).status == "unabsorbed"


@pytest.mark.parametrize("call", [
    lambda: impact_energy_balance(0.0, {"ship": 1.0}),
    lambda: impact_energy_balance(float("nan"), {"ship": 1.0}),
    lambda: impact_energy_balance(10**400, {"ship": 1.0}),
    lambda: impact_energy_balance(True, {"ship": 1.0}),
    lambda: impact_energy_balance(1.0, {}),
    lambda: impact_energy_balance(1.0, {"ship": -1.0}),
    lambda: impact_energy_balance(1.0, {"ship": float("inf")}),
    lambda: impact_energy_balance(1.0, {"": 1.0}),
    lambda: impact_energy_balance(1.0, {3: 1.0}),
    lambda: impact_energy_balance(1.0, [("ship", 1.0)]),
    lambda: impact_energy_balance(1.0, {"ship": 1.0}, retained_kinetic_j=2.0),
    lambda: impact_energy_balance(1.0, {"ship": 1.0}, rel_tol=0.0),
    lambda: impact_energy_balance(1.0, {"ship": 1.0}, rel_tol=1.0),
    lambda: impact_energy_balance(1e308, {"a": 1e308, "b": 1e308}),
], ids=["zero_ek", "nan_ek", "huge_int", "bool", "no_mechanism", "negative", "inf",
        "empty_name", "int_name", "not_mapping", "retained_above_ek", "tol_zero", "tol_one",
        "overflow"])
def test_invalid_inputs_are_refused(call):
    with pytest.raises(ValueError):
        call()


def test_result_is_finite_and_cites_no_code_clause():
    r = impact_energy_balance(E_K, {"ship": E_K})
    assert math.isfinite(r.residual_fraction)
    assert "not cited" in r.basis
