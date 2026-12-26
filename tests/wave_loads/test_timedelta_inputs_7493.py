"""Issue 7493: wave inputs refuse NumPy scalars that are not real numbers.

``np.timedelta64`` subclasses ``np.signedinteger``, so an ``isinstance``
check on ``np.integer`` let it through as a length. The checks now go
through ``digitalmodel.common.validate`` (``dtype.kind`` in ``iuf``).
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wave_loads.loads import morison_member_load
from digitalmodel.wave_loads.theory import (AiryWave, StreamFunctionWave, apparent_period,
                                            make_wave, wave_number)

BAD = [np.timedelta64(6), np.timedelta64(6, "s"), np.datetime64("2026-01-01"),
       np.complex128(6.0), np.str_("6.0"), np.bytes_(b"6"), np.bool_(True), True, None,
       "6.0", "abc", math.nan, math.inf, -math.inf, 1 + 0j]
WAVE_ARGS = {"height": 6.0, "period": 10.0, "depth": 50.0}
MEMBER_NAMES = ["diameter", "cd", "cm", "rho", "kinematics_factor",
                "blockage", "accel_scale", "steady_force", "steady_moment"]


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("name", list(WAVE_ARGS))
@pytest.mark.parametrize("method", ["airy", "stream_function"])
def test_make_wave_refuses_non_real(method, name, bad):
    args = dict(WAVE_ARGS)
    args[name] = bad
    with pytest.raises(ValueError):
        make_wave(method, args["height"], args["period"], args["depth"], order=4)


@pytest.mark.parametrize("bad", [np.timedelta64(18), np.datetime64(18, "s"), np.bool_(True),
                                 18.0, np.float64(18.0), "18", None], ids=repr)
def test_make_wave_refuses_non_integer_order(bad):
    with pytest.raises(ValueError):
        make_wave("stream_function", 6.0, 10.0, 50.0, order=bad)


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("name", MEMBER_NAMES)
def test_morison_member_load_refuses_non_real(name, bad):
    kwargs = dict(diameter=1.0, cd=1.0, cm=1.6)
    kwargs[name] = bad
    with pytest.raises(ValueError):
        morison_member_load(make_wave("airy", 6.0, 10.0, 50.0), n_z=8, n_phase=8, **kwargs)


@pytest.mark.parametrize("bad", [np.timedelta64(1), np.complex128(1.0)], ids=repr)
def test_wave_number_and_apparent_period_refuse_non_real(bad):
    with pytest.raises(ValueError):
        wave_number(bad, 50.0)
    with pytest.raises(ValueError):
        apparent_period(10.0, 50.0, bad)


@pytest.mark.parametrize("value", [6, np.int32(6), np.int64(6), np.uint8(6), np.float32(6.0),
                                   np.float64(6.0), np.array(6.0)], ids=repr)
def test_real_numpy_scalars_still_accepted(value):
    ref = make_wave("airy", 6.0, 10.0, 50.0)
    wave = make_wave("airy", value, 10.0, 50.0)
    assert math.isclose(wave.k, ref.k, rel_tol=1e-12)
    a = morison_member_load(ref, 1.0, 1.0, 1.6, n_z=8, n_phase=8)
    b = morison_member_load(ref, value / 6, 1.0, 1.6, n_z=8, n_phase=8)
    assert math.isclose(a.base_shear, b.base_shear, rel_tol=1e-9)
    sf = StreamFunctionWave(6.0, 10.0, 50.0, order=np.int32(4))
    assert sf.order == 4


def test_edges_still_behave():
    # Guard (passes before and after the fix): 0 is refused for positive
    # inputs and accepted for cd/cm/blockage; order 2 is the lowest accepted.
    with pytest.raises(ValueError):
        make_wave("airy", 0.0, 10.0, 50.0)
    for zero in (0.0, -0.0, np.int32(0)):
        with pytest.raises(ValueError):
            morison_member_load(make_wave("airy", 6.0, 10.0, 50.0), zero, 1.0, 1.6)
    load = morison_member_load(make_wave("airy", 6.0, 10.0, 50.0), 1.0, 0.0, 0.0,
                               blockage=0.0, n_z=8, n_phase=8)
    assert load.base_shear == 0.0
    with pytest.raises(ValueError):
        make_wave("stream_function", 6.0, 10.0, 50.0, order=1)
    assert make_wave("stream_function", 6.0, 10.0, 50.0, order=2).order == 2
