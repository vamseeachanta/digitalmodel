# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Direction of the support z offset in the S-lay stinger block (#7300).

Comparator: the OrcaFlex help, "Supports: Data", Simple support geometry
(https://www.orcina.com/webhelp/OrcaFlex/Content/html/Supports,Data.htm,
retrieved 2026-12-26). The z offset is measured along the support path z axis,
normal to the path at the support's arc length. The E01 source path heads aft
(orientation [180, 0, 0]) and bends down with R = 150 m after a 20 m straight.
The positions below are computed from that definition, independently of the
writer and the builder.
"""

import math
from types import SimpleNamespace

import pytest

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.solvers.orcaflex.modular_generator.builders.vessel_builder import (
    VesselBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import Stinger


def _source_position(arc_m, z_offset_m, origin=(-30.0, 0.0, 9.0), straight=20.0, radius=150.0):
    """Global position of a simple-path support, path z axis normal to the path."""
    if arc_m <= straight:
        return (origin[0] - arc_m, origin[1], origin[2] + z_offset_m)
    theta = (arc_m - straight) / radius
    x = origin[0] - straight - radius * math.sin(theta) - z_offset_m * math.sin(theta)
    z = origin[2] - radius * (1.0 - math.cos(theta)) + z_offset_m * math.cos(theta)
    return (x, origin[1], z)


def _generated_supports():
    block = pipelay_cases.slay_stinger("e01-simple-stinger")
    stinger = Stinger.model_validate(block["stinger"])
    holder = SimpleNamespace(spec=SimpleNamespace(pipeline=SimpleNamespace(name="Pipe")))
    return block, VesselBuilder._build_support_path(holder, stinger, 0.0)["Supports"]


def test_curved_rollers_sit_where_the_source_places_them():
    row = pipelay_cases.pipelay_row("e01-simple-stinger")
    curved = [s for s in row["support_path"]["supports"] if s["arc_length_m"] >= 20.0]
    _, supports = _generated_supports()
    generated = [s["SupportPosition"] for s in supports if s["SupportPosition"][0] <= -50.0 + 1e-9]
    assert len(generated) == len(curved) == 8
    for support, position in zip(curved, generated):
        expected = _source_position(support["arc_length_m"], support["z_offset_m"])
        assert position == pytest.approx(expected, abs=1e-3), support["arc_length_m"]


def test_firing_line_supports_keep_the_vertical_offset():
    _, supports = _generated_supports()
    straight = [s["SupportPosition"] for s in supports if s["SupportPosition"][0] > -50.0 + 1e-9]
    for position in straight:
        assert position[2] == pytest.approx(9.0 + 1.0, abs=1e-9)


def test_last_roller_shift_from_a_vertical_offset_is_reported():
    block, _ = _generated_supports()
    # Last source roller: s = 104 m, theta = 84 / 150 rad, z offset 1 m.
    theta = 84.0 / 150.0
    shift = block["z_offset_correction"]
    assert shift["direction"] == "normal to the support path (path z axis)"
    assert shift["max_horizontal_m"] == pytest.approx(math.sin(theta), abs=1e-9)
    assert shift["max_vertical_m"] == pytest.approx(1.0 - math.cos(theta), abs=1e-9)
    assert not any("offset direction is not checked" in note for note in block["notes"])
