"""Booleans are refused where current_loads expects a real number (#6367).

``True`` and ``numpy.bool_`` pass ``float()``, ``math.isfinite`` and ``<``, so
before the fix ``dnv_cd_steady(True)`` read True as k/D = 1 and returned the
rough-cylinder 1.05, and ``drag_per_metre(True, 1.0, 1.0)`` gave 512.5 N/m.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.current_loads import TabulatedProfile, slab_profile
from digitalmodel.current_loads.codes import dnv_cd_steady
from digitalmodel.current_loads.loads import drag_per_metre, member_load, reynolds_number

BOOLS = [
    True,
    False,
    np.bool_(True),
    np.bool_(False),
    # Arrays of Booleans also pass float() and math.isfinite as 1.0 (review round 2).
    np.array(True),
    np.array([True]),
    np.array(True, dtype=object),
    np.ma.masked_array([True], mask=[False]),
]


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
def test_dnv_cd_steady_refuses_bool(flag):
    with pytest.raises(ValueError, match="roughness_ratio must be a real number"):
        dnv_cd_steady(flag)


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
@pytest.mark.parametrize("position", [0, 1, 2, 3])
def test_drag_per_metre_refuses_bool_in_any_argument(flag, position):
    args = [1.0, 1.0, 1.0, 1025.0]
    args[position] = flag
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        drag_per_metre(*args)


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
@pytest.mark.parametrize("position", [0, 1, 2])
def test_reynolds_number_refuses_bool_in_any_argument(flag, position):
    args = [1.0, 1.0, 1.19e-6]
    args[position] = flag
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        reynolds_number(*args)


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
def test_member_load_and_profile_refuse_bool(flag):
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        member_load(slab_profile(1.0, 100.0), flag, 0.65)
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        slab_profile(flag, 100.0)


def test_numpy_numbers_still_accepted_and_values_unchanged():
    # 0.5 * 1025 * 0.65 * 1 * 1^2 = 333.125 N/m; Re = 1 * 1 / 1.19e-6
    assert drag_per_metre(np.float64(1.0), np.int32(1), np.float32(0.65)) == pytest.approx(333.125)
    assert drag_per_metre(1, 1, 0.65) == pytest.approx(333.125)
    assert reynolds_number(np.int32(1), 1.0) == pytest.approx(1.0 / 1.19e-6)
    assert dnv_cd_steady(np.int32(0)) == pytest.approx(0.65)
    assert dnv_cd_steady(np.float64(1e-2)) == pytest.approx((29.0 + 4.0 * math.log10(1e-2)) / 20.0)


@pytest.mark.parametrize("bad", [float("nan"), None, "1.0"], ids=repr)
def test_other_non_numbers_still_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        dnv_cd_steady(bad)
    with pytest.raises((ValueError, TypeError)):
        reynolds_number(bad, 1.0)
    with pytest.raises((ValueError, TypeError)):
        drag_per_metre(bad, 1.0, 1.0)


@pytest.mark.parametrize(
    ("depths", "speeds"),
    [
        ((0.0, 100.0), (True, True)),
        ((0.0, 100.0), np.array([True, False])),
        ((0.0, 100.0), (1.0, np.bool_(True))),
        ((False, 100.0), (1.0, 1.0)),
        (np.array([0.0, 100.0], dtype=object), np.array([1.0, True], dtype=object)),
    ],
    ids=repr,
)
def test_tabulated_profile_refuses_bool_entries(depths, speeds):
    # The float cast in __post_init__ used to turn True into 1.0 before any check.
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        TabulatedProfile(depths, speeds, 100.0)


def test_tabulated_profile_bool_depth_column():
    # (False, True) used to build a valid 1 m column.
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        TabulatedProfile((False, True), (1.0, 1.0), 1.0)


@pytest.mark.parametrize("flag", BOOLS, ids=repr)
@pytest.mark.parametrize("which", ["s_top", "s_bottom"])
def test_member_load_refuses_bool_depth(flag, which):
    # s_top=True used to give F = 32,979.375 N; s_bottom=True gave 333.125 N.
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        member_load(slab_profile(1.0, 100.0), 1.0, 0.65, **{which: flag})
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        slab_profile(1.0, 100.0).speed(flag)


def test_real_depths_and_tables_unchanged():
    # Slab 1 m/s, D = 1 m, Cd = 0.65 over 0..100 m: 0.5*1025*0.65*1*1^2*100 = 33,312.5 N.
    ld = member_load(slab_profile(1.0, 100.0), 1.0, 0.65)
    assert ld.force == pytest.approx(33312.5)
    assert ld.centre_depth == pytest.approx(50.0)
    # s_top = 1 m: 0.5*1025*0.65*99 = 32,979.375 N, centre (1 + 100)/2 = 50.5 m.
    ld = member_load(slab_profile(1.0, 100.0), np.int32(1), 0.65, s_top=np.int32(1))
    assert ld.force == pytest.approx(32979.375)
    assert ld.centre_depth == pytest.approx(50.5)
    # s_bottom = 1 m: 0.5*1025*0.65*1 = 333.125 N.
    assert member_load(slab_profile(1.0, 100.0), 1.0, 0.65, s_bottom=1.0).force == pytest.approx(333.125)
    prof = TabulatedProfile(np.array([0, 100], dtype=np.int32), np.array([2, 1], dtype=np.int32), 100.0)
    assert prof.speed(50.0) == pytest.approx(1.5)
    # Real numbers held in an object array are still accepted.
    prof = TabulatedProfile(np.array([0.0, 100.0], dtype=object), np.array([1, 1.0], dtype=object), 100.0)
    assert prof.speed(0.0) == 1.0


@pytest.mark.parametrize("bad", [float("nan"), None], ids=repr)
def test_tabulated_profile_missing_speed_still_refused(bad):
    with pytest.raises(ValueError):
        TabulatedProfile((0.0, 100.0), (1.0, bad), 100.0)


T = np.array(True)


@pytest.mark.parametrize(
    ("depths", "speeds", "water_depth"),
    [
        # Each used to build a valid profile; the first gave F = 33,312.5 N (review s1).
        ((0.0, 100.0), (T, T), 100.0),
        ((0.0, 100.0), (np.array([True]), 1.0), 100.0),
        ((0.0, 100.0), (np.array(True, dtype=object), 1.0), 100.0),
        ((0.0, 100.0), (np.ma.masked_array([True], mask=[False]), 1.0), 100.0),
        ((np.array(False), np.array(True)), (1.0, 1.0), 1.0),
    ],
    ids=repr,
)
def test_tabulated_profile_refuses_bool_array_entries(depths, speeds, water_depth):
    with pytest.raises(ValueError, match="must be a real number, not a boolean"):
        TabulatedProfile(depths, speeds, water_depth)


def test_dnv_cd_steady_refuses_nested_bool_array():
    # Used to return 1.05: the inner 0-d array was read as k/D = 1.
    with pytest.raises(ValueError, match="roughness_ratio must be a real number"):
        dnv_cd_steady(np.array([np.array(True)], dtype=object))


def test_real_array_entries_in_tables_still_accepted():
    # 0-d real arrays and NumPy integers as entries: slab 1 m/s, 0.5*1025*0.65*100 = 33,312.5 N.
    prof = TabulatedProfile((np.array(0.0), np.int32(100)), (np.array(1.0), np.float32(1)), 100.0)
    assert member_load(prof, 1.0, 0.65).force == pytest.approx(33312.5)
