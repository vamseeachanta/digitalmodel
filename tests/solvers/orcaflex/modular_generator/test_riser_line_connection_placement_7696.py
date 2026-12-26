"""Placement of a riser end on another line (follow-up to #7696, part of #7296).

OrcaFlex 11.6 help, "Object connections": for a connection to a line, z is
the arc length along the parent line, measured from the parent's End A or
End B that ``z relative to`` names; the child connects at the parent node
with the nearest arc length, offset by (x, y, 0) in that node's axes, and
x and y may be non-zero only if the parent line includes torsion.

The fixture is the Tether E / Bridle NE pair of the public Orcina example
"A02 Steep S" (``test_riser_line_connection_7296.py``); Tether E is 32 m long
there, with no torsion.
"""

from __future__ import annotations

import math
from datetime import datetime, timedelta

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection

from .test_riser_line_connection_7296 import _bridle_end_b, _spec

TETHER_LENGTH = 32.0  # m, the fixture's Tether E section length


def _with(position=None, torsion=None, **end) -> dict:
    data = _spec({**_bridle_end_b(), **end,
                  **({} if position is None else {"position": position})})
    if torsion is not None:
        data["riser"]["lines"][0]["include_torsion"] = torsion
    return data


@pytest.mark.parametrize("z", [0.0, 2.0, TETHER_LENGTH, np.int64(5), np.float32(1.5)])
def test_z_on_the_parent_line_is_accepted(z):
    ProjectInputSpec(**_with(position=[0, 0, z]))
    ProjectInputSpec(**_with(position=[0, 0, z], z_relative_to="End B"))


@pytest.mark.parametrize("z", [-1.0, -2.0, TETHER_LENGTH + 0.5, 1e6])
def test_z_off_the_parent_line_is_refused(z):
    """z is an arc length along the parent, so it lies in [0, parent length]."""
    with pytest.raises(ValidationError, match="arc length"):
        ProjectInputSpec(**_with(position=[0, 0, z]))


def test_offset_needs_parent_torsion():
    """x, y non-zero only if the parent includes torsion (OrcaFlex help)."""
    for xy in ([0.5, 0, 2.0], [0, -0.5, 2.0]):
        with pytest.raises(ValidationError, match="include_torsion"):
            ProjectInputSpec(**_with(position=xy))
        ProjectInputSpec(**_with(position=xy, torsion=True))


@pytest.mark.parametrize("bad", [
    math.nan, math.inf, -math.inf, None, True, np.bool_(False), "1",
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), timedelta(seconds=1),
    datetime(2026, 1, 1), 1 + 0j, np.ma.masked_array([0.0], mask=[True])[0],
])
def test_line_end_position_refuses_non_real_or_non_finite(bad):
    for i in range(3):
        position = [0.0, 0.0, 0.0]
        position[i] = bad
        with pytest.raises(ValidationError):
            EndConnection(type="line", name="Tether E", position=position,
                          z_relative_to="End A")


def test_line_end_position_refuses_masked_array_and_wrong_shape():
    with pytest.raises(ValidationError):
        EndConnection(type="line", name="Tether E", z_relative_to="End A",
                      position=np.ma.masked_array([0.0, 0.0, 1.0], mask=[False, False, True]))
    for position in ([0.0, 0.0], [0.0, 0.0, 0.0, 0.0], [], [[0.0, 0.0, 0.0]], "000"):
        with pytest.raises(ValidationError):
            EndConnection(type="line", name="Tether E", position=position,
                          z_relative_to="End A")


def test_numpy_integer_position_is_stored_as_float():
    end = EndConnection(type="line", name="Tether E", z_relative_to="End A",
                        position=[np.int64(0), np.int32(0), np.int64(3)])
    assert end.position == [0.0, 0.0, 3.0]
    assert all(type(c) is float for c in end.position)


def test_docstring_states_arc_length_not_end_axes():
    doc = EndConnection.__doc__
    assert "end axes" not in doc
    assert "arc length" in doc
    assert "arc length" in EndConnection.model_fields["position"].description
