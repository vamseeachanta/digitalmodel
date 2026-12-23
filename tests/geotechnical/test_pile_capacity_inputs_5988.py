# ABOUTME: #5988 — alpha method pile capacity refuses a bad diameter and bad layers.
# ABOUTME: Cases are the issue's benchmark gaps plus NaN, inf and NumPy integer inputs.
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


BAD_LAYERS = [
    ((-5.0, 50.0, 100.0), "thickness"),  # issue case pile-multilayer-negative-thickness
    ((0.0, 50.0, 100.0), "thickness"),
    ((NAN, 50.0, 100.0), "thickness"),
    ((INF, 50.0, 100.0), "thickness"),
    ((np.int32(-5), 50.0, 100.0), "thickness"),
    ((5.0, NAN, 100.0), "Su"),
    ((5.0, -50.0, 100.0), "Su"),
    ((5.0, 50.0, NAN), "sigma_v"),
    ((5.0, 50.0, -100.0), "sigma_v"),
    ((5.0, 50.0, INF), "sigma_v"),
]


@pytest.mark.parametrize("bad, field", BAD_LAYERS)
@pytest.mark.parametrize("position", ["only", "top", "tip"])
def test_multilayer_refuses_bad_layer(bad, field, position):
    good = (5.0, 50.0, 100.0)
    layers = {"only": [bad], "top": [bad, good], "tip": [good, bad]}[position]
    with pytest.raises(ValueError, match=f"layer .*{field}"):
        alpha_method_capacity_multilayer(1.0, layers, tip_condition="closed")


def test_multilayer_accepts_numpy_integer_layer():
    layers = [(np.int32(5), np.int64(50), np.int32(100))]
    result = alpha_method_capacity_multilayer(np.int32(1), layers, tip_condition="closed")
    reference = alpha_method_capacity_multilayer(1.0, [(5.0, 50.0, 100.0)], tip_condition="closed")
    assert result.total_capacity_kn == pytest.approx(reference.total_capacity_kn, rel=1e-12)
    assert result.total_capacity_kn > 0
