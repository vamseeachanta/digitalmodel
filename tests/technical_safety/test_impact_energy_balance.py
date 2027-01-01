"""Impact energy balance (#3840 item 4): hand values and refused inputs.

Synthetic inputs: E_k = 0.5 x 5,000,000 kg x (1 + 0.4) x 0.5^2 = 875,000 J.
The added-mass coefficient 0.4 and the absorbed energies are chosen for clean
arithmetic; they are not code values.
"""
from __future__ import annotations

import datetime
from decimal import Decimal
import math

import numpy as np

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
    with pytest.raises((TypeError, ValueError)):
        call()


def test_result_is_finite_and_cites_no_code_clause():
    r = impact_energy_balance(E_K, {"ship": E_K})
    assert math.isfinite(r.residual_fraction)
    assert "not cited" in r.basis


# Follow-up to #7336 (after-merge read).

@pytest.mark.parametrize("e_k, absorbed, expected", [
    # 1 % of 199,060 J is 1,990.6 J: 199,060 - 1,990.6 = 197,069.4, 199,060 + 1,990.6 = 201,050.6.
    (199_060.0, {"ship": 197_069.4}, "balanced"),
    (199_060.0, {"ship": 201_050.6}, "balanced"),
    # 1 % of 1 J is 0.01 J.
    (1.0, {"ship": 0.99}, "balanced"),
    (1.0, {"ship": 1.01}, "balanced"),
    # Just past the wall, by 0.1 J and 0.0001 J.
    (199_060.0, {"ship": 197_069.3}, "unabsorbed"),
    (199_060.0, {"ship": 201_050.7}, "over_absorbed"),
    (1.0, {"ship": 0.9899}, "unabsorbed"),
    (1.0, {"ship": 1.0101}, "over_absorbed"),
])
def test_residual_exactly_on_the_tolerance_is_balanced(e_k, absorbed, expected):
    assert impact_energy_balance(e_k, absorbed).status == expected


def test_wall_through_the_ship_impact_formula():
    """0.5 x 500,000 kg x 1.4 x 0.1^2 = 3,500 J (3500.0000000000005 in floats); 3,465 J is 99 %."""
    e_k = 0.5 * 500_000.0 * (1.0 + 0.4) * 0.1**2
    assert e_k == pytest.approx(3_500.0, rel=1e-15)
    assert impact_energy_balance(e_k, {"ship": 3_465.0}).status == "balanced"


def test_two_mechanisms_on_the_wall_with_retained_energy():
    """E_k 1,234.5 J, 0.5 % = 6.1725 J; 1,234.5 - 100.2 - 6.1725 = 1,128.1275 = 1,000.1275 + 128 J."""
    r = impact_energy_balance(1_234.5, {"ship": 1_000.1275, "fender": 128.0},
                              retained_kinetic_j=100.2, rel_tol=0.005)
    assert r.residual_j == pytest.approx(6.1725, rel=1e-9)
    assert r.status == "balanced"


def test_all_zero_absorbed_names_no_largest_mechanism():
    r = impact_energy_balance(1.0, {"ship": 0.0, "frame": 0.0})
    assert r.status == "unabsorbed"
    assert r.largest_mechanism is None


def test_numpy_scalars_are_accepted():
    r = impact_energy_balance(np.int64(1000), {"ship": np.float32(990.0), "frame": np.uint16(5)},
                              retained_kinetic_j=np.int32(5), rel_tol=np.float64(0.01))
    assert r.residual_j == 0.0
    assert r.status == "balanced"
    assert all(type(v) is float for v in (r.kinetic_energy_j, r.retained_kinetic_j, r.absorbed_j))


_REFUSED = [
    None, True, np.True_, np.array(True), np.ma.masked, np.ma.array(1.0, mask=True),
    float("nan"), np.float64("nan"), Decimal("NaN"), float("inf"), 10**400,
    np.timedelta64(100, "s"), np.timedelta64("NaT"), np.datetime64("2026-12-25"),
    datetime.timedelta(seconds=1), datetime.datetime(2026, 12, 25), datetime.date(2026, 12, 25),
    datetime.time(12, 30), 1 + 0j, np.complex128(1.0), "1.0", "abc", np.array([1.0]),
]
_REFUSED_IDS = [
    "None", "bool", "np_bool", "np_array_bool", "ma_masked", "ma_masked_array",
    "nan", "np_nan", "decimal_nan", "inf", "huge_int",
    "timedelta64", "NaT", "datetime64", "timedelta", "datetime", "date",
    "time", "complex", "np_complex", "text_number", "text", "array_1d",
]


@pytest.mark.parametrize("bad", _REFUSED, ids=_REFUSED_IDS)
@pytest.mark.parametrize("where", ["kinetic", "absorbed", "retained", "rel_tol"])
def test_unusual_inputs_are_refused_everywhere(bad, where):
    kwargs = {"kinetic_energy_j": 1.0, "absorbed_j": {"ship": 1.0}}
    if where == "kinetic":
        kwargs["kinetic_energy_j"] = bad
    elif where == "absorbed":
        kwargs["absorbed_j"] = {"ship": bad}
    elif where == "retained":
        kwargs["retained_kinetic_j"] = bad
    else:
        kwargs["rel_tol"] = bad
    with pytest.raises((TypeError, ValueError)):
        impact_energy_balance(**kwargs)


def test_docstring_gives_the_mj_to_j_conversion():
    import importlib
    module = importlib.import_module("digitalmodel.technical_safety.impact_energy_balance")
    assert "10^6" in module.__doc__ and "MJ" in module.__doc__
