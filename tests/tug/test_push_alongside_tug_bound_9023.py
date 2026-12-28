"""Tugs needed is bounded at 1,000,000 per position (issue 9023).

Before the bound, ``_tugs_needed`` stepped down from ceil(push / capacity) one
tug at a time, about ratio x 1e-9 steps: seconds or minutes for a ratio of
6e15 or more. The website port refuses a position that needs more than
1,000,000 tugs; the engine now does the same, and returns at once.
"""

import time

import numpy as np
import pytest

from digitalmodel.tug import push_alongside as pa
from tests.tug.test_push_alongside_7718 import CASE


def run(**overrides):
    return pa.tug_push_alongside(**{**CASE, **overrides})


def _forward_push_tf():
    return run()["positions"]["forward"]["push_required_tf"]


def test_bound_is_one_million():
    assert pa.MAX_TUGS_PER_POSITION == 1_000_000


@pytest.mark.parametrize("overrides", [
    {"tug_bollard_pull_tf": 1e-14},  # ratio near 6e15: 3.8 s before the fix
    {"tug_bollard_pull_tf": 1e-15},
    {"tug_bollard_pull_tf": 1e-20},
    {"push_fraction_of_bollard_pull": 1e-20},
    {"wind_lateral_area_m2": 1e20},
    {"tug_bollard_pull_tf": np.float32(1e-15)},
])
def test_huge_tug_count_is_refused_within_a_second(overrides):
    start = time.perf_counter()
    with pytest.raises(ValueError, match="1000000 tugs"):
        run(**overrides)
    assert time.perf_counter() - start < 1.0


def test_tugs_needed_direct_call_is_bounded_and_fast():
    start = time.perf_counter()
    with pytest.raises(ValueError, match="1000000 tugs"):
        pa._tugs_needed(6e16, 1.0)
    assert time.perf_counter() - start < 1.0


def test_exactly_one_million_tugs_is_accepted():
    # Capacity per tug = 0.8 x bp; bp built so push / capacity is 1e6.
    req = _forward_push_tf()
    out = run(tug_bollard_pull_tf=req / (0.8 * 1e6))["positions"]["forward"]
    assert out["tugs_needed"] == 1_000_000
    assert pa._tugs_needed(1e6, 1.0) == 1_000_000
    assert pa._tugs_needed(0.1 * 1e7, 1.0) == 1_000_000  # built from decimals


def test_within_limit_tolerance_of_the_bound_counts_as_on_it():
    # 1e6 x (1 + 5e-10) passes the 1e-9 relative rule with 1e6 tugs, as the verdict does.
    assert pa._tugs_needed(1e6 * (1 + 5e-10), 1.0) == 1_000_000


def test_one_more_tug_than_the_bound_is_refused():
    with pytest.raises(ValueError, match="1000000 tugs"):
        pa._tugs_needed(1e6 + 0.5, 1.0)
    with pytest.raises(ValueError, match="1000000 tugs"):
        pa._tugs_needed(1_000_001.0, 1.0)


def test_counts_below_the_bound_are_unchanged():
    assert pa._tugs_needed(0.0, 1.0) == 0
    assert pa._tugs_needed(1e-300, 1.0) == 1
    assert pa._tugs_needed(2.0 * (1 + 5e-10), 1.0) == 2
    assert pa._tugs_needed(2.000001, 1.0) == 3
    assert pa._tugs_needed(999_999.5, 1.0) == 1_000_000
    assert run()["positions"]["forward"]["tugs_needed"] == 2
