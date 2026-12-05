"""MoorPy boundary regressions using the public solve entry point."""

import numpy as np
import pytest

from digitalmodel.subsea.mooring_analysis.moorpy_adapter import solve_single_line


@pytest.mark.parametrize(("name", "value", "error"), [
    ("ea", True, TypeError), ("unstretched_length", "10", TypeError),
    ("submerged_weight_per_length", np.array(False), TypeError),
    ("ea", np.array([1000]), TypeError),
    ("endpoint_b", (np.bool_(True), 0, 0), TypeError),
    ("endpoint_b", b"123", TypeError),
    ("endpoint_a", (np.array(np.nan), 0, 0), ValueError),
])
def test_invalid_input_fails_at_boundary(name, value, error):
    inputs = dict(endpoint_a=(0, 0, 0), endpoint_b=(11, 0, 0), unstretched_length=10,
                  ea=1000, submerged_weight_per_length=0)
    with pytest.raises(error, match=name):
        solve_single_line(**(inputs | {name: value}))


class _CountingIterator:
    """Iterator that records how many items were drawn."""

    def __init__(self, items):
        self._items = iter(items)
        self.drawn = 0

    def __iter__(self):
        return self

    def __next__(self):
        item = next(self._items)
        self.drawn += 1
        return item


@pytest.mark.parametrize("bad", ["x", True, float("nan")])
def test_endpoint_iterator_stops_at_first_bad_value(bad):
    from digitalmodel.subsea.mooring_analysis.moorpy_adapter import _endpoint

    source = _CountingIterator([bad, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])
    with pytest.raises((TypeError, ValueError), match=r"endpoint_a\[0\]"):
        _endpoint(source, "endpoint_a")
    assert source.drawn == 1


def test_endpoint_iterator_too_long_stops_after_fourth_item():
    from digitalmodel.subsea.mooring_analysis.moorpy_adapter import _endpoint

    source = _CountingIterator([0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0])
    with pytest.raises(ValueError, match="three finite coordinates"):
        _endpoint(source, "endpoint_a")
    assert source.drawn == 4
