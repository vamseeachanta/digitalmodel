"""Synthetic scalar regressions, F109 (2010) sections 2.3, 3.4.2 and 3.6.2."""

import math

import numpy as np
import pytest

from digitalmodel.subsea.on_bottom_stability import dnv_rp_f109 as f109, simplified
from digitalmodel.subsea.on_bottom_stability.e305_simplified import Pipe, weight_build_up
from digitalmodel.subsea.on_bottom_stability.stability_cases import catalogue_pipe_sections


@pytest.fixture(autouse=True)
def numpy_scalar_promotion():
    """Exercise NumPy 2 promotion on the supported NumPy 1.24+ runtime too."""
    if not hasattr(np, "_set_promotion_state"):
        yield
        return
    old = np._get_promotion_state()
    np._set_promotion_state("weak")
    try:
        yield
    finally:
        np._set_promotion_state(old)


def test_factored_uplift():
    check = f109.absolute_stability_check(300, 10, np.uint8(200), 0.5, 2, F_R_N_m=100,
                                          passive_resistance_basis="initial_penetration")
    assert check.utilisation == pytest.approx(400 / 300)
    assert not check.is_stable


def test_represented_annulus():
    values = np.array([0.9144, 0.03175, 7850, 0, 0, 0, 1025], dtype=np.float16)
    # Use represented diameters and density, including 7848 kg/m3 for steel.
    expected = 9.81 * math.pi / 4 * (7848 * (0.91455078125**2 - 0.85107421875**2)
                                      - 1025 * 0.91455078125**2)
    assert f109.submerged_weight_per_meter(*values) == pytest.approx(expected)


@pytest.mark.parametrize("function,expected", [(f109.transverse_current_at_height, 0.739807),
                                               (f109.diameter_mean_current, 0.653095)])
def test_log_profile(function, expected):
    assert function(1., 0.5, 10., np.float16(0.0001), math.pi / 2) == pytest.approx(expected, abs=1e-6)


@pytest.mark.parametrize("load", [np.complex128(100 + 400j), np.array(True), np.array(100.)])
def test_non_real_or_array_load(load):
    with pytest.raises(ValueError, match="F_H_N_m"):
        f109.absolute_stability_check(500, load, 50, 0.5, 1.3)


@pytest.mark.parametrize("function,args", [(simplified.check_lateral_stability, (.2, .1, .5, 1.2)),
                                           (simplified.check_vertical_stability, (.2, 1.2))])
def test_boolean_before_conversion(function, args):
    with pytest.raises(ValueError):
        function(True, *args)


def test_vertical_load_scaling():
    result = simplified.check_vertical_stability(12, np.uint16(66), 1.2)
    assert not result.is_stable
    assert result.utilization == pytest.approx(6.6)


def test_lateral_load_scaling():
    result = simplified.lateral_stability_check(10000, np.uint16(34000), 0, 1, 2)
    assert not result.is_stable
    assert result.required_weight_n_per_m == 68000
    assert result.utilization == pytest.approx(6.8)


def test_annulus_components():
    result = simplified.submerged_weight(np.float16(.5), .0173, 0, 7850, 0, 0, 1025)
    assert result.ws_n_per_m == pytest.approx(45.93802)
    assert result.dry_weight_n_per_m - result.buoyancy_n_per_m == pytest.approx(45.93802)


def test_absorbed_water_volume():
    def pipe(fraction):
        return Pipe(.5, .02, 0, 7850, 0, 0, .05, 3000, fraction, 0, 0, 0, 0, 0, 0, 0, 1025)

    with pytest.raises(ValueError, match="absorption"):
        pipe(2)
    assert weight_build_up(pipe(.02), g=9.81).submerged_weight_n_m == pytest.approx(2072.89, abs=.01)


@pytest.mark.parametrize("schedule", [None, False, 40, " "])
def test_schedule(schedule):
    with pytest.raises((ValueError, TypeError), match="schedule"):
        catalogue_pipe_sections([{"nps": 12, "schedule": schedule}])
