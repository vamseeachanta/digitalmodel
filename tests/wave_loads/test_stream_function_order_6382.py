"""Issue #6382: an order-``N`` stream-function wave that is not converged in the
order must say so.

Order-18 and order-22 inertia-only base shear (D 1 m, Cm 1, 360 phases),
worked when this test was written:

* T 16 s, d 25 m, H/H_b 0.90: tail |E_N|/|E_1| = 9.9e-3, shear differs 0.75 %;
* T 13 s, d 50 m, H/H_b 0.99: tail 2.3e-3, shear differs 0.29 %;
* T 10 s, d 200 m, H/H_b 0.99: tail 2.2e-5, shear differs < 0.001 %.

H/H_b alone does not separate these cases; the tail of the surface series does.
"""

from __future__ import annotations

import warnings

import numpy as np
import pytest

from digitalmodel.wave_loads import theory
from digitalmodel.wave_loads.theory import StreamFunctionWave, breaking_height, make_wave


def _wave(period, depth, rel, order=18):
    return StreamFunctionWave(rel * breaking_height(period, depth), period, depth, order)


@pytest.mark.parametrize("period, depth, rel", [(16.0, 25.0, 0.90), (13.0, 50.0, 0.99)])
def test_unconverged_order_warns(period, depth, rel):
    with pytest.warns(theory.StreamFunctionOrderWarning, match="order 18"):
        w = _wave(period, depth, rel)
    assert w.tail_ratio > theory.ORDER_TAIL_LIMIT


def test_make_wave_default_order_warns_near_breaking():
    h = 0.99 * breaking_height(13.0, 50.0)
    with pytest.warns(theory.StreamFunctionOrderWarning):
        make_wave("stream_function", h, 13.0, 50.0)


@pytest.mark.parametrize("period, depth, rel", [(10.0, 200.0, 0.99), (12.6, 100.0, 0.80)])
def test_converged_order_is_silent(period, depth, rel):
    with warnings.catch_warnings():
        warnings.simplefilter("error", theory.StreamFunctionOrderWarning)
        w = _wave(period, depth, rel)
    assert 0.0 < w.tail_ratio < theory.ORDER_TAIL_LIMIT


def test_reference_case_is_silent():
    with warnings.catch_warnings():
        warnings.simplefilter("error", theory.StreamFunctionOrderWarning)
        w = make_wave("stream_function", 18.6, 12.6, 100.0)
    assert w.tail_ratio < theory.ORDER_TAIL_LIMIT


def test_higher_order_lowers_the_tail():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", theory.StreamFunctionOrderWarning)
        t18 = _wave(13.0, 50.0, 0.99).tail_ratio
        t22 = _wave(13.0, 50.0, 0.99, order=22).tail_ratio
    assert t22 < t18


def test_warning_is_a_user_warning():
    assert issubclass(theory.StreamFunctionOrderWarning, UserWarning)


@pytest.mark.parametrize("bad", [18.5, 18.0, "18", True, np.True_, None, float("nan"), 1, np.int64(1)])
def test_bad_order_refused(bad):
    with pytest.raises(ValueError, match="order must be"):
        StreamFunctionWave(2.0, 10.0, 50.0, bad)


@pytest.mark.parametrize("order", [np.int32(18), np.int64(12)])
def test_numpy_integer_order_accepted(order):
    w = StreamFunctionWave(2.0, 10.0, 50.0, order)
    assert w.tail_ratio < theory.ORDER_TAIL_LIMIT
