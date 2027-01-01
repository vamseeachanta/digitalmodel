# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Module-report review fix F1 (#7858): non-numbers raise ValueError.

``_finite`` refused booleans (#6334) but passed text and None straight to
``math.isfinite``, which raised TypeError, so callers that catch the
module's ValueError missed the refusal. All inputs are synthetic.
"""

import math

import pytest

from digitalmodel.subsea.on_bottom_stability import dnv_rp_f109 as f109


@pytest.mark.parametrize("value", ["1000", None, [1.0]])
def test_stability_check_refuses_non_number_weight(value):
    with pytest.raises(ValueError, match="finite"):
        f109.absolute_stability_check(value, 100.0, 50.0, 0.6, 1.1)


def test_submerged_weight_refuses_text_density():
    with pytest.raises(ValueError, match="finite"):
        f109.submerged_weight_per_meter(0.3, 0.015, "7800", 2400.0, 0.05, 0.0, 1025.0)


def test_peak_loads_refuse_none_coefficient():
    with pytest.raises(ValueError, match="finite"):
        f109.absolute_peak_loads(1025.0, 0.4, 1.0, 10.0, 0.5, None, 1.0, 1.0, 1.0)


def test_numbers_still_accepted():
    np = pytest.importorskip("numpy")
    result = f109.absolute_stability_check(np.float64(1000.0), 100, 50.0, 0.6, 1.1)
    assert result.utilisation == pytest.approx(max(1.1 * (100 + 30) / 600, 1.1 * 50 / 1000))
    assert math.isfinite(result.utilisation)


def test_refuse_singleton_demand_array():
    np = pytest.importorskip("numpy")
    with pytest.raises(ValueError, match="finite"):
        f109.absolute_stability_check(1000., np.array([False]), 50., 0.6, 1.1)
