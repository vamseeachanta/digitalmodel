# ABOUTME: Refuse non-real PipeGeometry fields (bool, complex, text, None)
# ABOUTME: Accept NumPy and Decimal reals, stored as float; limits stay exact

"""Type checks for PipeGeometry fields (#8970).

Synthetic inputs chosen for hand checks: diameter 0.4 m, wall 0.02 m,
allowance 0.004 m, fabrication fraction 0.2. ``True`` once passed as a
1 m value, so ``PipeGeometry(3.0, 1.2, corrosion_allowance=True)`` built a
pipe with a 1 m allowance.
"""

import datetime as dt
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import PipeGeometry


_FIELDS = (
    ("outer_diameter", "Outer diameter"),
    ("wall_thickness", "Wall thickness"),
    ("corrosion_allowance", "Corrosion allowance"),
    ("fabrication_tolerance", "Fabrication tolerance"),
)

_BASE = dict(
    outer_diameter=0.4,
    wall_thickness=0.02,
    corrosion_allowance=0.004,
    fabrication_tolerance=0.2,
)

_BAD = [True, False, np.bool_(True), np.bool_(False), 1 + 0j, "0.02", None,
        np.array([0.02]), np.ma.masked, dt.timedelta(1), dt.datetime(2026, 1, 1)]
_BAD_IDS = ["true", "false", "np-true", "np-false", "complex", "text", "none",
            "array", "masked", "timedelta", "datetime"]


@pytest.mark.parametrize("field, label", _FIELDS)
@pytest.mark.parametrize("value", _BAD, ids=_BAD_IDS)
def test_pipe_geometry_refuses_non_real_fields(field, label, value):
    inputs = dict(_BASE, **{field: value})
    with pytest.raises(TypeError, match=f"^{label} must be a real scalar"):
        PipeGeometry(**inputs)


def test_issue_example_with_true_allowance_is_refused():
    with pytest.raises(TypeError, match="^Corrosion allowance must be a real scalar"):
        PipeGeometry(3.0, 1.2, corrosion_allowance=True)


@pytest.mark.parametrize(
    "value", [np.float32(0.25), np.float64(0.25), np.int32(0), Decimal("0.25"),
              np.array(0.25)],
    ids=["float32", "float64", "int32", "decimal", "0d-array"],
)
@pytest.mark.parametrize("field", ["corrosion_allowance", "fabrication_tolerance"])
def test_real_scalars_are_stored_as_float(field, value):
    inputs = dict(_BASE, outer_diameter=1.0, wall_thickness=0.4, **{field: value})
    geometry = PipeGeometry(**inputs)
    stored = getattr(geometry, field)
    assert type(stored) is float
    assert stored == float(value)


def test_numpy_integer_dimensions_are_accepted():
    geometry = PipeGeometry(np.int32(3), np.int64(1), np.int32(0), np.int32(0))
    assert (geometry.outer_diameter, geometry.wall_thickness) == (3.0, 1.0)
    assert type(geometry.outer_diameter) is float
    # t1 = t (1 - f) - c = 1 * 1 - 0 = 1; t2 = 1 - 0 = 1.
    assert geometry.t1 == 1.0
    assert geometry.t2 == 1.0


def test_edges_keep_their_existing_meaning():
    # Zero allowance and zero tolerance sit on their lower bounds: accepted.
    PipeGeometry(0.4, 0.02, 0.0, 0.0)
    # Wall exactly half the diameter, built as D = 2 * t, is refused.
    t = 0.02
    with pytest.raises(ValueError, match="less than half"):
        PipeGeometry(2 * t, t)
    # Fabrication tolerance 1 is the open upper bound: refused.
    with pytest.raises(ValueError, match=r"in \[0, 1\)"):
        PipeGeometry(0.4, 0.02, 0.0, 1.0)
    with pytest.raises(ValueError, match="non-negative"):
        PipeGeometry(0.4, 0.02, -1e-12)
