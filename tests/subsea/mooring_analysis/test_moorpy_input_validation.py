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
