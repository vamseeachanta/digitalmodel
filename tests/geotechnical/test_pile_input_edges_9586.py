"""Edge inputs of the API RP 2GEO pile functions (#9586, second reader of PR #8754).

1. A subnormal Su made ``skin_friction_clay`` raise ZeroDivisionError: Su/sigma_v'
   underflows to 0.0 and 0.0 ** -0.5 fails. Alpha is capped at 1.0, and the
   uncapped value 0.5 psi^-0.5 reaches the cap at psi = 0.25, so the result is
   alpha = 1.0 and f = Su.
2. A ``decimal.Decimal`` in a layer of ``axial_capacity`` was refused without
   naming the layer. It is now refused before calculation, naming the 1-based
   layer and the key.
3. A sand parameter (or any layer value) of 10**400 raised OverflowError. It is
   now a ValueError naming the layer.

Synthetic inputs only; the expected values follow from the alpha-method cap,
not from a published case.
"""
from __future__ import annotations

from decimal import Decimal

import pytest

from digitalmodel.geotechnical.piles import axial_capacity, skin_friction_clay

CLAY = {"type": "clay", "thickness_m": 10.0, "su_kpa": 50.0, "sigma_v_kpa": 100.0}
SAND_PARAMETERS = {"beta": 0.46, "limiting_friction_kpa": 96.0, "nq": 40.0,
                   "limiting_bearing_kpa": 10000.0, "source": "synthetic test values"}


def test_subnormal_su_returns_the_capped_alpha():
    result = skin_friction_clay(5e-324, 100.0)
    assert result.alpha == 1.0
    assert result.unit_friction_kpa == 5e-324


def test_ratio_that_overflows_keeps_the_upper_branch():
    """Su/sigma_v' = inf must not give alpha = 0: alpha = 0.5 (sigma_v'/Su)^0.25.

    Su = 1e300 and sigma_v' = 1e-300 give psi = 1e600 (inf in floats), so the
    closed form is alpha = 0.5 (1e-600)^0.25 = 0.5e-150.
    """
    result = skin_friction_clay(1e300, 1e-300)
    assert result.alpha == pytest.approx(5e-151, rel=1e-12)
    assert result.unit_friction_kpa == pytest.approx(5e149, rel=1e-12)


@pytest.mark.parametrize("psi, alpha", [(0.25, 1.0), (1.0, 0.5), (16.0, 0.25)])
def test_alpha_unchanged_at_closed_form_points(psi, alpha):
    """0.5 psi^-0.5 at psi = 0.25 and 1; 0.5 psi^-0.25 at psi = 16."""
    assert skin_friction_clay(psi * 100.0, 100.0).alpha == pytest.approx(alpha, rel=1e-15)


@pytest.mark.parametrize("key, value", [("thickness_m", Decimal("10")),
                                        ("su_kpa", Decimal("50")),
                                        ("sigma_v_kpa", Decimal("100"))])
def test_decimal_layer_value_names_the_layer(key, value):
    layer = dict(CLAY, **{key: value})
    with pytest.raises(ValueError, match=rf"layer 2 \(clay\): {key} must be a finite number"):
        axial_capacity(1.0, 20.0, [dict(CLAY), layer], tip_condition="closed")


@pytest.mark.parametrize("key", ["thickness_m", "su_kpa", "sigma_v_kpa"])
def test_huge_clay_value_names_the_layer(key):
    layer = dict(CLAY, **{key: 10**400})
    with pytest.raises(ValueError, match=rf"layer 1 \(clay\): {key} must be a finite number"):
        axial_capacity(1.0, 10.0, [layer], tip_condition="closed")


@pytest.mark.parametrize("key", ["beta", "limiting_friction_kpa", "nq", "limiting_bearing_kpa"])
def test_huge_sand_parameter_names_the_layer(key):
    sand = {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 100.0,
            "sand_parameters": dict(SAND_PARAMETERS, **{key: 10**400})}
    with pytest.raises(ValueError, match=rf"layer 2 \(sand\): {key} must be a finite number"):
        axial_capacity(1.0, 20.0, [dict(CLAY), sand], tip_condition="closed")


def test_huge_sand_sigma_v_names_the_layer():
    sand = {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 10**400,
            "relative_density": "dense"}
    with pytest.raises(ValueError, match=r"layer 1 \(sand\): sigma_v_kpa must be a finite number"):
        axial_capacity(1.0, 10.0, [sand], tip_condition="closed")


def test_integer_layer_values_give_the_float_result():
    """Plain ints are accepted and give the same capacity as floats."""
    ints = dict(CLAY, thickness_m=10, su_kpa=50, sigma_v_kpa=100)
    a = axial_capacity(1.0, 10.0, [ints], tip_condition="closed")
    b = axial_capacity(1.0, 10.0, [dict(CLAY)], tip_condition="closed")
    assert a.total_capacity_kn == b.total_capacity_kn
