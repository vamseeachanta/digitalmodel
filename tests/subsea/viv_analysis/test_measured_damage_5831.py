"""Measured-strain fatigue damage per hour (issue #5831, step 3).

Synthetic strain histories with a hand-counted answer. DNV-RP-C203 (2011)
Table 2-1, curve D in air: log a1 = 12.164, m1 = 3 for N <= 1e7.
"""

from collections import UserList, deque
import math

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis.measured_damage import strain_damage_rate
from digitalmodel.subsea.viv_analysis.modal_reconstruction import reconstruct_strain

E_MPA = 207_000.0  # steel, synthetic case
RANGE_MPA = 100.0
CYCLES = 100
N_D_100 = 10 ** (12.164 - 3 * math.log10(RANGE_MPA))  # 1.459e6 cycles


def _alternating(cycles=CYCLES, stress_range=RANGE_MPA):
    """Turning points -a, +a, ..., -a: ``cycles`` full cycles of the given range."""
    amp = stress_range / 2.0 / E_MPA
    strain = amp * np.array([(-1.0) ** (i + 1) for i in range(2 * cycles + 1)])
    time_s = np.linspace(0.0, float(cycles), 2 * cycles + 1)  # 1 Hz
    return strain, time_s


def test_hand_count_damage_per_hour_curve_d():
    strain, time_s = _alternating()
    out = strain_damage_rate(strain, time_s, E_MPA, sn_curve="DNV-D")
    # 100 cycles of 100 MPa in 100 s: D = 100 / 1.459e6, per hour x 36.
    expected = CYCLES / N_D_100 * 3600.0 / CYCLES
    assert out.damage_per_hour[0] == pytest.approx(expected, rel=1e-9)
    assert out.damage_per_hour[0] == pytest.approx(2.4678e-3, rel=1e-4)
    assert out.fatigue_life_years[0] == pytest.approx(1.0 / (expected * 8766.0), rel=1e-9)
    assert out.duration_s == pytest.approx(100.0)
    assert out.governing_index == 0


def test_scf_multiplies_stress_once():
    strain, time_s = _alternating()
    base = strain_damage_rate(strain, time_s, E_MPA)
    doubled = strain_damage_rate(strain, time_s, E_MPA, scf=2.0)
    assert doubled.damage_per_hour[0] / base.damage_per_hour[0] == pytest.approx(8.0, rel=1e-9)


def test_rows_are_positions_and_governing_is_largest():
    strain, time_s = _alternating()
    grid = np.vstack([0.0 * strain, 0.5 * strain, strain])
    out = strain_damage_rate(grid, time_s, E_MPA)
    assert out.damage_per_hour[0] == 0.0
    assert math.isinf(out.fatigue_life_years[0])
    # 50 MPa is past the 1e7 knee: curve D second branch, log a2 = 15.606, m2 = 5.
    n_d_50 = 10 ** (15.606 - 5 * math.log10(50.0))  # 12,916,652.575 = 1.2917e7 cycles
    assert out.damage_per_hour[2] / out.damage_per_hour[1] == pytest.approx(n_d_50 / N_D_100, rel=1e-9)
    # Hand values: 12,916,652.575 / 1,458,814.260 = 8.8542133; 100 cycles in 100 s: 3600 / 12,916,652.575 = 2.787099815e-4/h.
    assert n_d_50 == pytest.approx(1.2917e7, rel=1e-4)
    assert n_d_50 / N_D_100 == pytest.approx(8.8542, rel=1e-5)
    assert out.damage_per_hour[1] == pytest.approx(2.787099815e-4, rel=1e-9)
    assert out.governing_index == 2


def test_takes_reconstructed_strain_along_length():
    length, radius, modes = 100.0, 0.05, [1, 2, 3]
    time_s = np.linspace(0.0, 10.0, 401)
    q = np.outer([2e-3, 0.0, 0.0], np.sin(2 * np.pi * 1.0 * time_s))
    sensors = np.array([10.0, 30.0, 50.0, 70.0, 90.0])
    from digitalmodel.subsea.viv_analysis.modal_reconstruction import modal_curvature

    measured = radius * modal_curvature(sensors, length, modes) @ q
    rec = reconstruct_strain(sensors, measured, length, radius, modes, output_x=[25.0, 50.0])
    out = strain_damage_rate(rec.strain, time_s, E_MPA)
    assert out.governing_index == 1  # mode 1 antinode at mid-span
    assert np.all(out.damage_per_hour > 0.0)


def test_numpy_integer_inputs_match_float():
    strain, time_s = _alternating()
    ref = strain_damage_rate(strain, time_s, E_MPA)
    got = strain_damage_rate(strain, (time_s * 2).astype(np.int32), np.int32(207_000))
    # integer time doubled -> same counts over twice the duration
    assert got.damage_per_hour[0] == pytest.approx(ref.damage_per_hour[0] / 2.0, rel=1e-9)


@pytest.mark.parametrize("bad", ["nan_sample", "nan_row"])
def test_missing_strain_is_refused(bad):
    strain, time_s = _alternating()
    grid = np.vstack([strain, strain])
    if bad == "nan_sample":
        grid[0, 5] = np.nan
    else:
        grid[1, :] = np.nan  # a fully missing channel
    with pytest.raises(ValueError, match="finite"):
        strain_damage_rate(grid, time_s, E_MPA)


@pytest.mark.parametrize(
    "kwargs, match",
    [
        ({"time_s": [0.0, 1.0, 1.0]}, "increasing"),
        ({"time_s": [0.0, 1.0]}, "length"),
        ({"time_s": [0.0, np.nan, 2.0]}, "finite"),
        ({"youngs_modulus_mpa": 0.0}, "youngs_modulus_mpa"),
        ({"youngs_modulus_mpa": float("nan")}, "youngs_modulus_mpa"),
        ({"youngs_modulus_mpa": True}, "Boolean"),
        ({"scf": -1.0}, "scf"),
        ({"sn_curve": "DNV-Z"}, "S-N curve"),
        ({"strain": [[True, False, True]]}, "Boolean"),
        ({"strain": [1e-4, 2e-4, 1e-4j]}, "complex"),
    ],
)
def test_bad_inputs_are_refused(kwargs, match):
    args = {"strain": [1e-4, -1e-4, 1e-4], "time_s": [0.0, 1.0, 2.0], "youngs_modulus_mpa": E_MPA}
    args.update(kwargs)
    with pytest.raises(ValueError, match=match):
        strain_damage_rate(**args)


# --- #5931 after-merge read: integer times with a large origin -------------------
# One 100 MPa cycle (-50, +50, -50 MPa) in 2 s. N = 10^12.164 / 100^3 =
# 1,458,814.260; damage per hour = 1/N * 3600/2 = 1.233878808e-3/h; life =
# 1/(1.233878808e-3 * 8766) = 0.09245407 years. Near 2^53, float64 rounds the
# integer times [o, o+1, o+2] to two-second steps, so a float duration is 4 s.
_ONE_CYCLE = np.array([-50.0, 50.0, -50.0]) / E_MPA
_OFFSET_RATE = 3600.0 / 2.0 / N_D_100


@pytest.mark.parametrize("origin", [0, 2**53 + 1, 2**62])
@pytest.mark.parametrize("dtype", [np.int64, np.uint64])
def test_integer_time_offset_keeps_duration(origin, dtype):
    time_s = np.arange(3, dtype=dtype) + dtype(origin)
    out = strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)
    assert out.duration_s == 2.0
    assert out.damage_per_hour[0] == pytest.approx(_OFFSET_RATE, rel=1e-12)
    assert out.damage_per_hour[0] == pytest.approx(1.233878808e-3, rel=1e-9)
    assert out.fatigue_life_years[0] == pytest.approx(0.09245407, rel=1e-7)


def test_integer_time_list_with_large_origin():
    # Python ints become int64; 2^53 itself is exact, 2^53 + 1 is not.
    out = strain_damage_rate(_ONE_CYCLE, [2**53, 2**53 + 1, 2**53 + 2], E_MPA)
    assert out.duration_s == 2.0
    assert out.damage_per_hour[0] == pytest.approx(_OFFSET_RATE, rel=1e-12)


def test_integer_time_span_beyond_int64_difference():
    # t[-1] - t[0] overflows int64 arithmetic; the duration must still be exact.
    time_s = np.array([-(2**62), 0, 2**62], dtype=np.int64)
    out = strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)
    assert out.duration_s == float(2**63)


@pytest.mark.parametrize(
    "time_s",
    [
        np.array([2**53 + 1, 2**53 + 1, 2**53 + 2], dtype=np.int64),  # repeat
        np.array([2**53 + 2, 2**53 + 1, 2**53 + 3], dtype=np.int64),  # step back
        np.array([5, 4, 6], dtype=np.uint64),  # unsigned step back, no wrap-around
    ],
)
def test_non_increasing_integer_time_refused(time_s):
    with pytest.raises(ValueError, match="increasing"):
        strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)


def test_fully_missing_time_refused():
    with pytest.raises(ValueError, match="finite"):
        strain_damage_rate(_ONE_CYCLE, np.full(3, np.nan), E_MPA)


def test_infinite_float_span_refused():
    # -1e308 to 1e308 overflows to an infinite duration: a zero rate, not a result.
    with pytest.raises(ValueError, match="finite duration"):
        strain_damage_rate(_ONE_CYCLE, [-1e308, 0.0, 1e308], E_MPA)


# --- #5942 review round 2: a Python integer list across the int64 limit ---------
# np.asarray([2^63 - 513, 2^63, 2^63 + 1025]) mixes int64 and uint64 and promotes
# to float64: the steps round to 1,024 and 2,048 s (3,072 s), not 513 + 1,025 =
# 1,538 s. One 100 MPa cycle in 1,538 s: 3600 / (1538 * 1,458,814.260) =
# 1.604523807e-6/h; life = 1 / (1.604523807e-6 * 8766) = 71.0972 years.
# At 3,072 s it would read 8.033065154e-7/h and 142.0094 years.
_P63 = 2**63
_LIST_RATE = 3600.0 / 1538.0 / N_D_100


@pytest.mark.parametrize(
    "time_s",
    [
        [_P63 - 513, _P63, _P63 + 1025],
        (_P63 - 513, _P63, _P63 + 1025),
        [np.int64(_P63 - 513), np.uint64(_P63), np.uint64(_P63 + 1025)],
        np.array([_P63 - 513, _P63, _P63 + 1025], dtype=np.uint64),
    ],
    ids=["list", "tuple", "numpy-scalars-list", "uint64-array"],
)
def test_integer_list_across_int64_limit_keeps_duration(time_s):
    out = strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)
    assert out.duration_s == 1538.0
    assert out.damage_per_hour[0] == pytest.approx(_LIST_RATE, rel=1e-12)
    assert out.damage_per_hour[0] == pytest.approx(1.604523807e-6, rel=1e-9)
    assert out.fatigue_life_years[0] == pytest.approx(71.0972, rel=1e-6)


def test_integer_list_matches_uint64_array():
    t = [_P63 - 513, _P63, _P63 + 1025]
    a = strain_damage_rate(_ONE_CYCLE, t, E_MPA)
    b = strain_damage_rate(_ONE_CYCLE, np.array(t, dtype=np.uint64), E_MPA)
    assert a.duration_s == b.duration_s == 1538


def test_integer_list_beyond_uint64_is_exact():
    # 2^64 + 1 fits no NumPy integer type; the exact span is still 2 s.
    out = strain_damage_rate(_ONE_CYCLE, [2**64 + 1, 2**64 + 2, 2**64 + 3], E_MPA)
    assert out.duration_s == 2.0
    assert out.damage_per_hour[0] == pytest.approx(_OFFSET_RATE, rel=1e-12)


@pytest.mark.parametrize(
    "time_s, match",
    [
        ([_P63 - 513, _P63 - 513, _P63 + 1025], "increasing"),  # repeat
        ([_P63, _P63 - 513, _P63 + 1025], "increasing"),  # step back
        ([0, 1], "length"),
        ([0, 1, 10**400], "finite duration"),  # the span overflows float
        ([0, True, 2], "Boolean"),
        ([0, np.nan, 2], "finite"),
    ],
)
def test_bad_integer_lists_refused(time_s, match):
    with pytest.raises(ValueError, match=match):
        strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)


# --- #5942 review round 3 ----------------------------------------------------------
# 1. np.timedelta64 is a NumPy signed integer, so it passes numbers.Integral, and
#    int() of a nanosecond delta is the raw tick count: 2 s would read as 2e9 s
#    (1.233878808e-12/h, 92,454,068.77 years). Time deltas stay refused.
_TD_NS = [np.timedelta64(i * 10**9, "ns") for i in range(3)]


@pytest.mark.parametrize(
    "time_s",
    [
        _TD_NS,
        tuple(_TD_NS),
        np.array(_TD_NS),
        [np.timedelta64(i, "s") for i in range(3)],
        [0, np.timedelta64(10**9, "ns"), 2],
        [np.datetime64(i, "s") for i in range(3)],
        [np.array(np.timedelta64(i, "s")) for i in range(3)],
    ],
    ids=["ns-list", "ns-tuple", "ns-array", "s-list", "mixed-list", "datetime-list", "0d-array-list"],
)
def test_time_deltas_refused(time_s):
    with pytest.raises(ValueError, match="real numbers"):
        strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)


def test_record_duration_refuses_timedelta_scalars():
    from digitalmodel.subsea.viv_analysis.measured_damage import _record_duration

    with pytest.raises(ValueError):
        _record_duration(_TD_NS, 3)  # r2 returned 2_000_000_000.0


# 2. Any accepted sequence, and floats beside large integers, keep exact values:
#    513 + 1,025 = 1,538 s, not the 3,072 s of float64 rounding.
@pytest.mark.parametrize(
    "time_s",
    [
        deque([_P63 - 513, _P63, _P63 + 1025]),
        UserList([_P63 - 513, _P63, _P63 + 1025]),
        [_P63 - 513, float(_P63), _P63 + 1025],
        (_P63 - 513, np.float64(_P63), _P63 + 1025),
        [_P63 - 513, np.float32(_P63), np.uint64(_P63 + 1025)],
        [np.array(_P63 - 513), np.array(_P63, dtype=np.uint64), _P63 + 1025],
        range(_P63 - 513, _P63 + 1026, 769),
    ],
    ids=["deque", "UserList", "list-float-middle", "tuple-float64", "float32-uint64", "0d-arrays", "range"],
)
def test_any_sequence_keeps_exact_duration(time_s):
    out = strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)
    assert out.duration_s == 1538.0
    assert out.damage_per_hour[0] == pytest.approx(1.604523807e-6, rel=1e-9)
    assert out.fatigue_life_years[0] == pytest.approx(71.0972, rel=1e-6)


def test_float_endpoint_beside_large_integer_is_exact():
    # 2^53 + 1 is not a float64 (it rounds to 2^53); 2^53 + 4 is. The exact span
    # from the int 2^53 + 1 to the float 2^53 + 4 is 3 s; float64 reads 4 s.
    o = 2**53
    out = strain_damage_rate(_ONE_CYCLE, [o + 1, o + 2, float(o + 4)], E_MPA)
    assert out.duration_s == 3.0


@pytest.mark.parametrize(
    "time_s, match",
    [
        (deque([0, 1, 1]), "increasing"),
        (UserList([0.0, 1.0]), "length"),
        ([np.nan, np.nan, np.nan], "finite"),  # a fully missing time column
        (deque([0, np.float32(np.nan), 2]), "finite"),
        ([0, float("inf"), 2], "finite"),
        (UserList([0, np.bool_(True), 2]), "Boolean"),
        ([0, 1, 2 + 0j], "complex"),
        ([0, "1", 2], "real numbers"),
    ],
)
def test_bad_sequences_refused(time_s, match):
    with pytest.raises(ValueError, match=match):
        strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)


@pytest.mark.parametrize("dtype", [np.int32, np.uint32, np.int16, np.float32])
def test_small_numpy_types_in_a_list(dtype):
    out = strain_damage_rate(_ONE_CYCLE, [dtype(10), dtype(11), dtype(12)], E_MPA)
    assert out.duration_s == 2.0
    assert out.damage_per_hour[0] == pytest.approx(1.233878808e-3, rel=1e-9)


# --- #5942 review round 4 ----------------------------------------------------------
# 1. A 0-d object array exposes a Python bool through [()], and bool is an int:
#    [0, np.array(True, dtype=object), 2] read as 2 s. Object arrays stay refused.
@pytest.mark.parametrize(
    "time_s",
    [
        [0, np.array(True, dtype=object), 2],
        [np.array(False, dtype=object), 1, 2],  # wrapped False at the first endpoint
        (0, 1, np.array(np.True_, dtype=object)),
        UserList([0, np.array(1, dtype=object), 2]),  # any object array, not only bool
    ],
    ids=["true-middle", "false-first", "np-true-last", "object-int"],
)
def test_object_zero_d_arrays_refused(time_s):
    from digitalmodel.subsea.viv_analysis.measured_damage import _record_duration

    with pytest.raises(ValueError):
        _record_duration(time_s, 3)  # r3 returned 2.0
    with pytest.raises(ValueError):
        strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)


# 2. Float arrays are compared and differenced in their own dtype. A long double
#    wider than float64 holds 2^53 + 1, 2^53 + 2, 2^53 + 3 exactly; float64 rounds
#    them (ties to even) to 2^53, 2^53 + 2, 2^53 + 4, so a cast reads 4 s, not 2 s:
#    3600 / (4 * 1,458,814.260) = 6.169394038e-4/h and 0.18490814 years in place of
#    1.233878808e-3/h and 0.09245407 years.
_WIDE_LONGDOUBLE = np.finfo(np.longdouble).nmant > 52


@pytest.mark.skipif(not _WIDE_LONGDOUBLE, reason="long double is float64 on this platform")
@pytest.mark.parametrize("start", [1, 0], ids=["span-4-vs-2", "false-repeat"])
def test_wide_long_double_array_keeps_duration(start):
    from digitalmodel.subsea.viv_analysis.measured_damage import _record_duration

    # start=0: float64 also turns 2^53, 2^53 + 1 into a repeat and refused the record.
    t = np.array([2**53 + i for i in (start, start + 1, start + 2)], dtype=np.int64).astype(np.longdouble)
    assert _record_duration(list(t), 3) == 2
    assert _record_duration(t, 3) == 2
    out = strain_damage_rate(_ONE_CYCLE, t, E_MPA)
    assert out.duration_s == 2.0
    assert out.damage_per_hour[0] == pytest.approx(1.233878808e-3, rel=1e-9)
    assert out.fatigue_life_years[0] == pytest.approx(0.09245407, rel=1e-7)


@pytest.mark.parametrize("dtype", [np.float16, np.float32, np.float64, np.longdouble, np.int32, np.uint32, np.int16])
def test_array_dtypes_keep_duration(dtype):
    out = strain_damage_rate(_ONE_CYCLE, np.array([10, 11, 12], dtype=dtype), E_MPA)
    assert out.duration_s == 2.0
    assert out.damage_per_hour[0] == pytest.approx(1.233878808e-3, rel=1e-9)


@pytest.mark.parametrize(
    "time_s, match",
    [
        (np.array([0, np.nan, 2], dtype=np.longdouble), "finite"),
        (np.full(3, np.nan, dtype=np.float16), "finite"),  # a fully missing time column
        (np.array([0, 1, np.inf], dtype=np.float16), "finite"),
        (np.array([0, 2, 1], dtype=np.float32), "increasing"),
        (np.array([3, 2, 1], dtype=np.int32), "increasing"),
        (np.array([0.0, 1.0], dtype=np.longdouble), "length"),
    ],
    ids=["longdouble-nan", "float16-all-nan", "float16-inf", "float32-step-back", "int32-reversed", "length"],
)
def test_bad_typed_arrays_refused(time_s, match):
    with pytest.raises(ValueError, match=match):
        strain_damage_rate(_ONE_CYCLE, time_s, E_MPA)
