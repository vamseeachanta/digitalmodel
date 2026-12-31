# ABOUTME: #5988 — alpha method pile capacity refuses a bad diameter and bad layers.
# ABOUTME: The guards are main's (#7239, #6200); these cases add NaN, inf and NumPy integers.
"""Input checks for ``pile_capacity`` alpha method functions (#5988)."""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_capacity import (
    alpha_method_capacity,
    alpha_method_capacity_multilayer,
)

NAN = float("nan")
INF = float("inf")
SINGLE = dict(D=1.0, L=21.0, Su=47.0, sigma_v=88.0, tip_condition="plugged")


@pytest.mark.parametrize("D", [NAN, -0.93, 0.0, INF, -INF, np.int32(-1), np.float64(NAN)])
def test_single_layer_refuses_bad_diameter(D):
    with pytest.raises(ValueError, match="D must be finite and > 0"):
        alpha_method_capacity(**{**SINGLE, "D": D})


@pytest.mark.parametrize("D", [0.93, np.int32(1), np.float32(0.93)])
def test_single_layer_accepts_good_diameter(D):
    result = alpha_method_capacity(**{**SINGLE, "D": D})
    assert math.isfinite(result.total_capacity_kn)
    assert result.total_capacity_kn > 0


# The message names the layer (1-based) for thickness (#7239), and the field
# for Su and sigma_v', which skin_friction_clay checks (#6200).
_THICK = "layer {n} thickness"
_SU = "undrained_shear_strength_kpa"
_SIGMA = "effective_overburden_kpa"
BAD_LAYERS = [
    ((-5.0, 50.0, 100.0), _THICK),  # issue case pile-multilayer-negative-thickness
    ((0.0, 50.0, 100.0), _THICK),
    ((NAN, 50.0, 100.0), _THICK),
    ((INF, 50.0, 100.0), _THICK),
    ((np.int32(-5), 50.0, 100.0), _THICK),
    ((5.0, NAN, 100.0), _SU),
    ((5.0, -50.0, 100.0), _SU),
    ((5.0, 50.0, NAN), _SIGMA),
    ((5.0, 50.0, -100.0), _SIGMA),
    ((5.0, 50.0, INF), _SIGMA),
    ((5.0, 50.0, 0.0), _SIGMA),
    ((5.0, np.float32(NAN), 100.0), _SU),
]


@pytest.mark.parametrize("bad, field", BAD_LAYERS)
@pytest.mark.parametrize("position", ["only", "top", "tip"])
def test_multilayer_refuses_bad_layer(bad, field, position):
    good = (5.0, 50.0, 100.0)
    layers = {"only": [bad], "top": [bad, good], "tip": [good, bad]}[position]
    n = 2 if position == "tip" else 1  # main numbers layers from 1, top down
    with pytest.raises(ValueError, match=field.format(n=n)):
        alpha_method_capacity_multilayer(1.0, layers, tip_condition="closed")


def test_multilayer_accepts_numpy_integer_layer():
    layers = [(np.int32(5), np.int64(50), np.int32(100))]
    result = alpha_method_capacity_multilayer(np.int32(1), layers, tip_condition="closed")
    reference = alpha_method_capacity_multilayer(1.0, [(5.0, 50.0, 100.0)], tip_condition="closed")
    assert result.total_capacity_kn == pytest.approx(reference.total_capacity_kn, rel=1e-12)
    assert result.total_capacity_kn > 0


@pytest.mark.parametrize("position", ["top", "tip"])
def test_multilayer_accepts_zero_strength_layer(position):
    """Su = 0 gives f = 0 in skin_friction_clay (#5986), so that layer adds no
    shaft resistance (PR #6138 round 4 note). Other layer (10 m, 60 kPa,
    150 kPa): psi = 0.4, alpha = 0.5 x 0.4^-0.5 = 0.790569, f = 47.434165 kPa,
    shaft = 47.434165 x pi x 1.0 x 10 = 1490.188240 kN. Tip on 60 kPa:
    9 x 60 x pi / 4 = 424.115008 kN; tip on Su = 0: 0 kN."""
    zero, good = (10.0, 0.0, 100.0), (10.0, 60.0, 150.0)
    layers = [zero, good] if position == "top" else [good, zero]
    result = alpha_method_capacity_multilayer(1.0, layers, tip_condition="open_lower_bound")
    assert result.skin_friction_kn == pytest.approx(1490.188240, rel=1e-8)
    tip = 424.115008 if position == "top" else 0.0
    assert result.end_bearing_kn == pytest.approx(tip, rel=1e-8, abs=1e-9)
