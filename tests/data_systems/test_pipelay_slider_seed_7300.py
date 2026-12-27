# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Slider-aware S-lay taut-span seed (#7300).

A tensioner slider at End A lies on the supported stinger arc. The seed keeps
its stated equations (slay-campaign/case-table.yml, static_equilibrium_screen)
and takes the slider's own submerged weight over the slider's drop on the arc,
T_top - sum(w_i * dz_i) = H, instead of refusing the line.
"""

import math
import sys
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent))
from test_pipelay_slider_sections_7300 import _e02_spec  # noqa: E402

from digitalmodel.installation.pipelay.integrity import G_STANDARD  # noqa: E402
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import (  # noqa: E402
    BuilderContext,
)
from digitalmodel.solvers.orcaflex.modular_generator.builders.lines_builder import (  # noqa: E402
    LinesBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.builders.linetype_builder import (  # noqa: E402
    LineTypeBuilder,
    material_properties,
)
from digitalmodel.solvers.orcaflex.modular_generator.builders.vardata_builder import (  # noqa: E402
    VarDataBuilder,
)


def _end_b(spec):
    context = BuilderContext()
    VarDataBuilder(spec, context).build()
    LineTypeBuilder(spec, context).build()
    (line,) = [x for x in LinesBuilder(spec, context).build()["Lines"]
               if x["Name"] == spec.pipeline.name]
    (key,) = [k for k in line if k.startswith("Connection, ConnectionX")]
    return line[key][1][1]


def _hand_span(spec):
    """The seed's equations written out with the slider's weight on its arc drop."""
    pipe = spec.pipeline
    stinger = spec.equipment.stinger
    rho = spec.environment.water.density
    od = pipe.dimensions.outer_diameter
    wall = pipe.dimensions.wall_thickness
    mass = material_properties(pipe.material)["MaterialDensity"] * math.pi / 4 * (
        od**2 - (od - 2 * wall) ** 2)
    coat = pipe.coatings.corrosion
    outer = od + 2 * coat.thickness
    mass += coat.density * math.pi / 4 * (outer**2 - od**2)
    w_pipe = (mass - rho * math.pi / 4 * outer**2) * G_STANDARD
    (slider,) = pipe.general_line_types
    w_slider = (slider.mass_per_length
                - rho * math.pi / 4 * slider.outer_diameter**2) * G_STANDARD
    slider_length = pipe.segments[0].length
    level = stinger.firing_line_length
    radius = stinger.radius
    arc = sum(s.length for s in stinger.sections)
    height = spec.environment.water.depth + stinger.origin_position[2]
    # The slider runs first along the level firing line, then onto the arc.
    dz_slider = radius * (1 - math.cos(max(0.0, slider_length - level) / radius))
    horizontal = (spec.equipment.tensioner.tension_value - w_slider * dz_slider
                  - w_pipe * (height - dz_slider))
    a = horizontal / w_pipe
    hanging = height - radius * (1 - math.cos(arc / radius))
    suspended = math.sqrt(hanging**2 + 2 * a * hanging)
    length = sum(s.length for s in pipe.segments)
    return (radius * math.sin(arc / radius) + a * math.acosh(1 + hanging / a)
            + length - arc - suspended)


def test_seed_places_end_b_with_a_leading_slider_section():
    spec = _e02_spec()
    end_a_x = spec.equipment.stinger.origin_position[0] + spec.equipment.stinger.firing_line_length
    assert _end_b(spec) == pytest.approx(end_a_x - _hand_span(spec), abs=1e-3)


@pytest.mark.parametrize("level", [10.0, 20.0, 30.0])
def test_slider_on_the_level_firing_line_has_no_arc_drop_there(level):
    spec = _e02_spec()
    spec.equipment.stinger.firing_line_length = level
    # A heavier slider than the source's, so its drop moves End B by metres.
    spec.pipeline.general_line_types[0].mass_per_length = 2.0
    end_a_x = spec.equipment.stinger.origin_position[0] + level
    assert _end_b(spec) == pytest.approx(end_a_x - _hand_span(spec), abs=1e-3)


def test_firing_line_exhausts_grounded_pipe_at_depth():
    spec = _e02_spec()
    spec.environment.water.depth = 200
    spec.equipment.stinger.firing_line_length = 20
    # The seven E02 sections total 620 m. The 20 m level run, 40 m arc
    # and 570.379 m suspended pipe require 630.379 m before touchdown.
    with pytest.raises(ValueError, match="positive grounded remainder"):
        _end_b(spec)


def test_firing_line_requires_strictly_positive_grounded_pipe():
    spec = _e02_spec()
    spec.equipment.stinger.firing_line_length = 20
    # At the source depth, the slider is level. The catenary in _hand_span
    # gives 197.24128396783212 m suspended beyond the 40 m arc.
    slider, pipe = spec.pipeline.segments[:2]
    spec.pipeline.segments = [slider, pipe]
    pipe.length = 40 + 197.24128396783212
    with pytest.raises(ValueError, match="positive grounded remainder"):
        _end_b(spec)
    pipe.length += 0.001
    assert math.isfinite(_end_b(spec))


def test_slider_with_the_pipe_weight_gives_the_all_pipe_seed():
    spec = _e02_spec()
    pipe_type = spec.pipeline.segments[1].type
    (slider,) = spec.pipeline.general_line_types
    rho = spec.environment.water.density
    od = spec.pipeline.dimensions.outer_diameter
    wall = spec.pipeline.dimensions.wall_thickness
    coat = spec.pipeline.coatings.corrosion
    outer = od + 2 * coat.thickness
    mass = material_properties(spec.pipeline.material)["MaterialDensity"] * math.pi / 4 * (
        od**2 - (od - 2 * wall) ** 2) + coat.density * math.pi / 4 * (outer**2 - od**2)
    slider.outer_diameter = outer
    slider.mass_per_length = mass
    with_slider = _end_b(spec)
    all_pipe = _e02_spec()
    all_pipe.pipeline.segments[0].type = pipe_type
    all_pipe.pipeline.segments[0].number_of_segments = None
    all_pipe.pipeline.segments[0].segment_length = 1.0
    all_pipe.pipeline.general_line_types = []
    assert with_slider == pytest.approx(_end_b(all_pipe), abs=1e-3)


def test_seed_refuses_a_slider_section_away_from_end_a():
    spec = _e02_spec()
    segments = spec.pipeline.segments
    segments[0], segments[1] = segments[1], segments[0]
    with pytest.raises(ValueError, match="General-category"):
        _end_b(spec)


def test_seed_refuses_a_slider_longer_than_the_stinger_arc():
    spec = _e02_spec()
    spec.pipeline.segments[0].length = 41.0
    with pytest.raises(ValueError, match="stinger arc"):
        _end_b(spec)
    spec.equipment.stinger.firing_line_length = 1.0
    _end_b(spec)  # 41 m fits on a 1 m firing line plus the 40 m arc
    spec.pipeline.segments[0].length = 41.5
    with pytest.raises(ValueError, match="stinger arc"):
        _end_b(spec)
