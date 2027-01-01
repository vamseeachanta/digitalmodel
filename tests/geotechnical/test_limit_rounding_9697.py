"""Inclusive limits judged to rounding (PR 9697, second reader round 2).

4.2 / 0.7 is 6.000000000000001 and 18.1 * 3.0 is 54.300000000000004: each sits on
its limit except for floating-point rounding and is accepted; 4.21 / 0.7 is refused.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical.lateral_pile_cases import run_lateral_pile_case
from digitalmodel.geotechnical.liquefaction import assess_liquefaction, cyclic_stress_ratio
from digitalmodel.geotechnical.pisa_py import pisa_dunkirk_sand_py

KW = dict(depth_m=1, sigma_v_kpa=10, relative_density=0.75, g0_kpa=50000)


def test_decimal_pair_on_ld_6_is_accepted():
    assert 4.2 / 0.7 > 6.0
    assert pisa_dunkirk_sand_py(**KW, diameter_m=0.7, embedded_length_m=4.2) is not None


@pytest.mark.parametrize("d, length", [(0.7, 4.21), (0.5, 0.99), (0.7, float("nan"))])
def test_ld_outside_2_to_6_is_refused(d, length):
    with pytest.raises(ValueError):
        pisa_dunkirk_sand_py(**KW, diameter_m=d, embedded_length_m=length)


def test_every_decimal_pair_on_2_or_6_is_accepted():
    for i in range(1, 301):
        d = i / 10
        for ratio in (2, 6):
            pisa_dunkirk_sand_py(**(KW | {"depth_m": 0.0}), diameter_m=d,
                                 embedded_length_m=ratio * i / 10)


def test_numpy_float_length_on_limit():
    pisa_dunkirk_sand_py(**KW, diameter_m=np.float64(0.7), embedded_length_m=np.float64(4.2))


def test_lateral_case_with_ld_6_solves():
    spec = {
        "geometry": {"diameter_m": 1.4, "embedded_length_m": 8.4, "ei_kn_m2": 2.0e6},
        "soil": {"method": "pisa_dunkirk_sand_py", "layers": [
            {"top_m": 0.0, "bottom_m": 8.4, "effective_unit_weight_kn_m3": 10.0,
             "relative_density": 0.75, "g0_kpa": 5.0e4}]},
        "load_case": {"head_shear_kn": 10.0, "head_moment_kn_m": 0.0},
        "numerics": {"nodes": 81},
    }
    result = run_lateral_pile_case(spec)
    assert math.isfinite(result["head_displacement_m"]) and result["head_displacement_m"] > 0


def test_dry_layer_stresses_by_two_routes_are_accepted():
    assert 18.1 * 3.0 > 54.3
    layer = dict(depth_m=3.0, sigma_v_kpa=54.3, sigma_v_eff_kpa=18.1 * 3.0, N1_60cs=10)
    result = assess_liquefaction(layers=[layer], pga_g=0.2, magnitude=7.0)
    assert result is not None


def test_effective_stress_above_total_is_refused():
    with pytest.raises(ValueError, match="cannot exceed"):
        cyclic_stress_ratio(0.2, 54.3, 54.31, 0.98)
    with pytest.raises(ValueError):
        cyclic_stress_ratio(0.2, 54.3, float("nan"), 0.98)
