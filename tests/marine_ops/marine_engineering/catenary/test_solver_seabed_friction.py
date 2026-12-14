"""CatenarySolver rejects a seabed friction it does not model (#4278 item 3).

The solver is a free-hanging endpoint solve with no grounded segment, so a
nonzero friction coefficient cannot change its result. Accepting one returned
the frictionless answer unchanged.
"""

import math

import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.solver import (
    CatenaryInput,
    CatenarySolver,
)


def _params(friction: float) -> CatenaryInput:
    return CatenaryInput(
        length=200.0,
        horizontal_span=150.0,
        vertical_span=100.0,
        weight_per_length=100.0,
        ea_stiffness=math.inf,
        seabed_friction=friction,
    )


def test_zero_friction_is_solved():
    result = CatenarySolver().solve(_params(0.0))
    assert result.converged
    assert result.horizontal_tension > 0.0


@pytest.mark.parametrize("friction", [0.25, 1.0, -0.1, math.nan])
def test_nonzero_or_nonfinite_friction_is_rejected(friction):
    with pytest.raises(ValueError, match="seabed_friction"):
        CatenarySolver().solve(_params(friction))
