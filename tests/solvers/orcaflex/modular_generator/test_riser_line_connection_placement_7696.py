"""Placement of a riser end on another line (follow-up to #7696, part of #7296).

Orcina OrcaFlex help, "Object connections" (current web edition,
https://www.orcina.com/webhelp/OrcaFlex/Content/html/Objectconnections.htm;
that the 11.6 text says the same is assumed, not checked): for a connection to a line, z is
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
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import (
    EndConnection,
    RiserLine,
    _check_line_end_placement,
)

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


# After-merge read of #8522: the parent length is a binary floating-point sum
# of its sections, so 10.1 + 20.2 = 30.299999999999997, 0.1 + 0.7 =
# 0.7999999999999999 and 0.2 + 0.7 = 0.8999999999999999; the decimal total
# (30.3, 0.8, 0.9 m) is the end of the parent and must be accepted.
_FREE = {"type": "free", "position": [0, 0, 0]}


def _parent(lengths, torsion=False) -> RiserLine:
    return RiserLine(
        name="parent", end_a=_FREE, end_b=_FREE, include_torsion=torsion,
        sections=[{"line_type": "chain", "length": length, "segment_length": 0.1}
                  for length in lengths])


def _end(z, relative_to="End A") -> EndConnection:
    return EndConnection(type="line", name="parent", position=[0, 0, z],
                         z_relative_to=relative_to)


@pytest.mark.parametrize("lengths, total", [
    ([10.1, 20.2], 30.3), ([0.1, 0.7], 0.8), ([0.2, 0.7], 0.9),
    ([0.1, 0.1, 0.1], 0.3), ([32.0], 32.0),
])
@pytest.mark.parametrize("relative_to", ["End A", "End B"])
def test_decimal_section_total_endpoint_is_accepted(lengths, total, relative_to):
    _check_line_end_placement("child", _end(total, relative_to), _parent(lengths))
    _check_line_end_placement("child", _end(np.float64(total), relative_to), _parent(lengths))


@pytest.mark.parametrize("lengths, z", [
    ([10.1, 20.2], 30.3 + 0.01),   # 1 cm beyond the 30.3 m end
    ([10.1, 20.2], 30.3 + 1e-6),   # 1 um beyond: above the 3.03e-8 m slack
    ([0.1, 0.7], 0.8 + 1e-6),
    ([10.1, 20.2], 31.0), ([10.1, 20.2], np.int64(31)), ([0.2, 0.7], 1e6),
    ([10.1, 20.2], -1e-6),
])
@pytest.mark.parametrize("relative_to", ["End A", "End B"])
def test_materially_excessive_arc_length_is_refused(lengths, z, relative_to):
    with pytest.raises(ValueError, match="arc length"):
        _check_line_end_placement("child", _end(z, relative_to), _parent(lengths))


def test_endpoint_roundoff_through_the_full_spec():
    """The same endpoint through ProjectInputSpec, parent 10.1 + 20.2 m."""
    data = _with(position=[0, 0, 30.3])
    tether = data["riser"]["lines"][0]
    section = tether["sections"][0]
    tether["sections"] = [{**section, "length": 10.1}, {**section, "length": 20.2}]
    ProjectInputSpec(**data)
    data["riser"]["lines"][1]["end_b"]["position"] = [0, 0, 30.31]
    with pytest.raises(ValidationError, match="arc length"):
        ProjectInputSpec(**data)


def test_edition_attribution_is_marked_assumed():
    """The 11.6 text was not inspected; only the current web help was (after-merge read)."""
    for doc in (EndConnection.__doc__, _check_line_end_placement.__doc__):
        flat = " ".join(doc.split())
        assert "current web edition" in flat
        assert "OrcaFlex 11.6 help" not in flat
        assert "11.6" not in flat or "assumed, not checked" in flat
