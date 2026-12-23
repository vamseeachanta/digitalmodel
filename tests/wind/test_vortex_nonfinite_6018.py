"""vortex_check refuses NaN / non-finite inputs instead of returning lock_in=False (#6018)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wind.vortex import vortex_check

NAN = float("nan")


def _args(**changes):
    args = dict(
        speed=2.5, diameter=0.5, natural_frequency=1.0, mass_per_length=100.0,
        rho=1.25, strouhal=0.2, lock_in_band=(4.0, 8.0), log_decrement=0.05,
    )
    args.update(changes)
    return args


def test_control_case_lock_in():
    r = vortex_check(**_args())
    assert r.reduced_velocity == pytest.approx(5.0)
    assert r.lock_in is True


@pytest.mark.parametrize("name", ["diameter", "natural_frequency", "mass_per_length", "log_decrement"])
@pytest.mark.parametrize("bad", [NAN, math.inf, -math.inf])
def test_non_finite_input_refused(name, bad):
    with pytest.raises(ValueError, match=name):
        vortex_check(**_args(**{name: bad}))


@pytest.mark.parametrize("bad", [NAN, math.inf])
def test_non_finite_damping_ratio_refused(bad):
    args = _args(damping_ratio=bad)
    del args["log_decrement"]
    with pytest.raises(ValueError):
        vortex_check(**args)


@pytest.mark.parametrize("name", ["diameter", "natural_frequency", "mass_per_length"])
def test_zero_refused(name):
    with pytest.raises(ValueError, match=name):
        vortex_check(**_args(**{name: 0.0}))


def test_numpy_scalar_types_accepted():
    r = vortex_check(**_args(
        speed=np.float32(2.5), diameter=np.float64(0.5), natural_frequency=np.int32(1),
        mass_per_length=np.int64(100), log_decrement=np.float32(0.05),
    ))
    assert r.reduced_velocity == pytest.approx(5.0)
    assert r.lock_in is True


def test_numpy_nan_refused():
    with pytest.raises(ValueError, match="diameter"):
        vortex_check(**_args(diameter=np.float32("nan")))
