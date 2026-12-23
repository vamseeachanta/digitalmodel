# ABOUTME: Input checks for the API RP 2GEO alpha method (issue #5986).
# ABOUTME: su = 0 gives f = 0; NaN, inf and negative inputs raise ValueError.
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.piles import skin_friction_clay


def test_zero_strength_gives_zero_friction():
    # Eq. 17: f = alpha c, so f = 0 at c = 0 for any alpha <= 1.
    result = skin_friction_clay(0.0, 100.0)
    assert result.unit_friction_kpa == 0.0
    assert result.alpha == 1.0


def test_integer_zero_strength_gives_zero_friction():
    assert skin_friction_clay(0, 100).unit_friction_kpa == 0.0


@pytest.mark.parametrize("su", [math.nan, math.inf, -math.inf, -10.0, None, "50", True])
def test_bad_strength_is_refused(su):
    with pytest.raises(ValueError, match="undrained_shear_strength_kpa"):
        skin_friction_clay(su, 100.0)


@pytest.mark.parametrize("sigma", [math.nan, math.inf, 0.0, -100.0, None])
def test_bad_overburden_is_refused(sigma):
    with pytest.raises(ValueError, match="effective_overburden_kpa"):
        skin_friction_clay(50.0, sigma)


def test_numpy_scalars_match_python_numbers():
    expected = skin_friction_clay(50.0, 100.0)
    for su, sigma in [(np.int32(50), np.int32(100)), (np.int64(50), np.float32(100.0)),
                      (np.float64(50.0), np.int16(100))]:
        result = skin_friction_clay(su, sigma)
        assert result.unit_friction_kpa == pytest.approx(expected.unit_friction_kpa)
        assert result.alpha == pytest.approx(expected.alpha)
        assert isinstance(result.unit_friction_kpa, float)


def test_numpy_nan_is_refused():
    with pytest.raises(ValueError, match="undrained_shear_strength_kpa"):
        skin_friction_clay(np.float64("nan"), 100.0)


def test_published_value_unchanged():
    # psi = 0.5: alpha = 0.5 * 0.5 ** -0.5 = 0.7071, f = 35.36 kPa.
    result = skin_friction_clay(50.0, 100.0)
    assert result.alpha == pytest.approx(0.5 * 0.5 ** -0.5)
    assert result.unit_friction_kpa == pytest.approx(50.0 * 0.5 * 0.5 ** -0.5)


def test_nan_layer_above_tip_is_refused_in_multilayer_capacity():
    from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity_multilayer

    with pytest.raises(ValueError, match="undrained_shear_strength_kpa"):
        alpha_method_capacity_multilayer(1.0, [(1.0, math.nan, 8.0), (1.0, 50.0, 8.0)])
