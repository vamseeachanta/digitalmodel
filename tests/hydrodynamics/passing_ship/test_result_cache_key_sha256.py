"""ResultCache keys use SHA-256, not MD5 (Bandit B324, issue #2453)."""

import hashlib
import json

import numpy as np

from digitalmodel.hydrodynamics.passing_ship.calculator import ResultCache


def _expected(**kwargs):
    text = json.dumps(sorted(kwargs.items()), sort_keys=True, default=str)
    return hashlib.sha256(text.encode()).hexdigest()


def test_key_is_sha256_of_sorted_parameters():
    key = ResultCache()._make_key(separation=50.0, velocity=5.0)
    assert key == _expected(separation=50.0, velocity=5.0)
    assert len(key) == 64


def test_key_does_not_depend_on_argument_order():
    cache = ResultCache()
    assert cache._make_key(a=1, b=2) == cache._make_key(b=2, a=1)


def test_unusual_values_still_give_stable_keys():
    cache = ResultCache()
    for value in (np.int32(3), float("nan"), None, True):
        assert cache._make_key(x=value) == cache._make_key(x=value)
    assert cache._make_key(x=1) != cache._make_key(x=2)
