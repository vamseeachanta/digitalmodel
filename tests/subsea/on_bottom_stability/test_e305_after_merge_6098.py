# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Follow-up to #6098 (after-merge read): NumPy scalars reach the arithmetic
only as Python floats, and time types or values that narrowing would move
across a bound are refused.

Synthetic inputs only; no standards table data.
"""

import math
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.subsea.on_bottom_stability import e305_simplified as m
from tests.subsea.on_bottom_stability.test_e305_numpy_inputs_6030 import BASE


@pytest.fixture
def nep50():
    """NumPy 2 promotion (NEP 50): a NumPy scalar keeps its precision against a
    Python float. NumPy 1.24+ can switch to it; NumPy 2 has it by default."""
    set_state = getattr(np, '_set_promotion_state', None)
    if set_state is None:
        yield
        return
    old = np._get_promotion_state()
    set_state('weak')
    try:
        yield
    finally:
        set_state(old)


def _wave_case(u, period=10.0):
    return m.Case('extreme_wave', u, 0.0, period, 1.0, 1.0, 1.0, 0.0, 0.0,
                  1.0, 1.0, 1.0, 'wave_velocity', phase_rad=0.0)


# Point 1: demand verdict and K.

def test_float16_wave_gives_exact_demand_and_fails(nep50):
    # Drag only at phase 0: 0.5 x 1025 x 1 x 1 x 2.5^2 = 3203.125 N/m;
    # 3202 available is 1.125 N/m short.
    for u in (np.float16(2.5), 2.5):
        r = m.evaluate_case(_wave_case(u), diameter_m=1.0, rho_water_kg_m3=1025.0,
                            available_weight_n_m=3202.0)
        assert type(r.required_weight_n_m) is float
        assert r.required_weight_n_m == 3203.125
        assert r.demand_pass is False


def test_case_stores_python_floats():
    case = _wave_case(np.float16(2.5), period=np.int8(20))
    assert type(case.wave_velocity_m_s) is float and case.wave_velocity_m_s == 2.5
    assert type(case.period_s) is float and case.period_s == 20.0


@pytest.mark.parametrize('kind', [np.int8, np.uint8, np.int16, np.int32, np.int64])
def test_k_from_numpy_integers_does_not_wrap(kind):
    # 8 x 20 / 1 = 160; int8 wraps to 160 - 256 = -96 and uint8 to 160.
    K, M = m.dimensionless_ratios(kind(8), kind(20), kind(0), kind(1))
    assert (K, M) == (160.0, 0.0)
    assert type(K) is float and type(M) is float


def test_k_from_int16_does_not_wrap():
    # 300 x 200 / 1 = 60000; int16 wraps to 60000 - 65536 = -5536.
    K, _ = m.dimensionless_ratios(np.int16(300), np.int16(200), 0.0, np.int16(1))
    assert K == 60000.0


def test_evaluate_case_k_from_int8_case():
    r = m.evaluate_case(_wave_case(np.int8(8), period=np.int8(20)), diameter_m=np.int8(1),
                        rho_water_kg_m3=np.int16(1025), available_weight_n_m=np.int16(1))
    assert r.K == 160.0
    # 0.5 x 1025 x 8^2 = 32800 N/m, beyond int16's 32767.
    assert r.required_weight_n_m == 32800.0
    assert type(r.utilization) is float and r.utilization == 32800.0


def test_other_callers_return_python_floats():
    v = m.diameter_averaged_current(np.float32(1.0), reference_height_m=np.int8(3),
                                    diameter_m=np.int8(1), roughness_m=np.float32(0.5))
    # ((1 + 0.5) ln 3 - 1) / ln 7: 1.5 x 1.0986122887 - 1 = 0.6479184330;
    # / 1.9459101491 = 0.3329642087.
    assert type(v) is float
    assert v == pytest.approx(0.3329642087, rel=1e-9)


@pytest.mark.parametrize('bad', [np.float16('nan'), np.float32('inf'), None, '2.5'])
def test_case_and_ratio_reject_nan_and_non_numbers(bad):
    with pytest.raises(ValueError):
        _wave_case(bad)
    with pytest.raises(ValueError):
        m.dimensionless_ratios(bad, 10.0, 0.0, 1.0)
    with pytest.raises(ValueError):
        m.evaluate_case(_wave_case(2.5), diameter_m=1.0, rho_water_kg_m3=1025.0,
                        available_weight_n_m=bad)


# Point 2: invalid inputs pass validation.

def _pipe(**changes):
    return m.Pipe(**{**BASE, **changes})


@pytest.mark.parametrize('change', [
    {'steel_density_kg_m3': np.timedelta64(8, 'ns')},
    {'water_density_kg_m3': np.timedelta64(1, 's')},
    {'steel_density_kg_m3': np.datetime64(8, 'ns')},
    {'added_mass_kg_m': Fraction(-1, 10**400)},
    {'field_joint_fraction': Fraction(2**54 + 1, 2**54)},
    {'steel_density_kg_m3': 10**400},
])
def test_pipe_rejects_time_and_narrowed_values(change):
    with pytest.raises(ValueError):
        _pipe(**change)


def test_gravity_rejects_time_delta():
    with pytest.raises(ValueError):
        m.weight_build_up(_pipe(), g=np.timedelta64(10, 'ns'))


_TINY = np.longdouble('1e-400')


@pytest.mark.skipif(_TINY == 0, reason='long double is double here')
def test_negative_long_double_that_rounds_to_zero_is_rejected():
    with pytest.raises(ValueError):
        _pipe(added_mass_kg_m=-_TINY)
    with pytest.raises(ValueError):
        _pipe(water_density_kg_m3=_TINY)  # positive, but zero once narrowed


_ONE_PLUS = np.longdouble(1) + np.longdouble(2) ** -60


@pytest.mark.skipif(_ONE_PLUS == 1, reason='long double is double here')
def test_joint_fraction_above_one_before_narrowing_is_rejected():
    with pytest.raises(ValueError, match='at most one'):
        _pipe(field_joint_fraction=_ONE_PLUS)


# Notes: independent submerged weight and zero added mass.

def test_independent_submerged_weight():
    # A = pi/4; steel 0.36x8 = 2.88, coating 0.44x3 = 1.32, wet concrete
    # 0.75x0.52x4x1.5 = 2.34, joint 0.25x0.25x5 = 0.3125, growth
    # (0.75x0.60 + 0.25x0.56)x2 = 1.18, contents 0.64x1 = 0.64: sum 8.6725.
    # Mass 8.6725 A + 2 = 8.81136557206437 kg/m; x10 = 88.1136557206437 N/m.
    # Buoyancy 10 A (0.75x1.6^2 + 0.25x1.5^2) = 24.825 A = 19.4975094063417.
    a = math.pi / 4
    assert 8.6725 * a + 2 == pytest.approx(8.81136557206437, rel=1e-14)
    assert 24.825 * a == pytest.approx(19.4975094063417, rel=1e-14)
    for value in (np.int64(8), np.int32(8), np.float32(8.0), np.float64(8.0), 8):
        result = m.weight_build_up(_pipe(steel_density_kg_m3=value), g=np.int32(10))
        assert result.submerged_weight_n_m == pytest.approx(68.616146314302, rel=1e-13)
    zero = m.weight_build_up(_pipe(added_mass_kg_m=np.int64(0)), g=10.0)
    assert zero.submerged_weight_n_m == pytest.approx(48.616146314302, rel=1e-13)


def test_numpy_zero_added_mass_is_zero():
    pipe = _pipe(added_mass_kg_m=np.int64(0))
    assert type(pipe.added_mass_kg_m) is float and pipe.added_mass_kg_m == 0.0
