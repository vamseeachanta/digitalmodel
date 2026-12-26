# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Tensioner slider sections in the generator pipeline block (#7300).

Comparator: the E02 and E03 ``Pipe`` line sections (``07_lines.yml``) and the
slider line types (``05_line_types.yml``) of the public Orcina E-series models
held in this repository, in the OrcaFlex SI units of those files (te, kN, m).
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.lines_builder import LinesBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.linetype_builder import (
    LineTypeBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.builders.vardata_builder import (
    VarDataBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.pipeline import Pipeline

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
SLAY_SPEC = ROOT / "docs/domains/orcaflex/pipeline/installation/s-lay/SB-SA/spec.yml"
FOLDERS = {
    "e02-hinged-stinger-piggyback": ("E02/E02 Rigid hinged stinger with piggyback line",
                                     "Laypipe Slider"),
    "e03-detailed-hinged-stinger": ("E03/E03 Detailed hinged stinger", "Pipe Slider"),
}
# Caller assumptions for the tests only; the catalogue holds neither value.
COATING = {"thickness": 0.003, "density": 0.94, "name": "assumed-coating"}


def _source(row_id):
    folder, slider = FOLDERS[row_id]
    includes = EXAMPLES / folder / "includes"
    lines = yaml.safe_load((includes / "07_lines.yml").read_text(encoding="utf-8"))["Lines"]
    (pipe,) = [x for x in lines if x["Name"] == "Pipe"]
    types = yaml.safe_load((includes / "05_line_types.yml").read_text(encoding="utf-8"))
    (line_type,) = [t for t in types["LineTypes"] if t["Name"] == slider]
    # PyYAML (YAML 1.1) reads exponents without a sign, e.g. 36.7e3, as strings.
    for key in ("MassPerUnitLength", "EA", "GJ"):
        line_type[key] = float(line_type[key])
    line_type["EI"] = [float(line_type["EI"][0]), line_type["EI"][1]]
    return pipe["Sections"], line_type


@pytest.mark.parametrize("row_id", sorted(FOLDERS))
def test_slider_section_is_written_with_its_segment_count_and_general_line_type(row_id):
    sections, source = _source(row_id)
    block = pipelay_cases.slay_pipeline(row_id, material="X65", corrosion_coating=COATING)
    pipeline = Pipeline.model_validate(block["pipeline"])
    assert [(s.type, s.length, s.segment_length, s.number_of_segments)
            for s in pipeline.segments] == [
        (s["LineType"], s["Length"], s.get("TargetSegmentLength"), s.get("NumberOfSegments"))
        for s in sections]
    (general,) = pipeline.general_line_types
    assert general.name == source["Name"]
    assert general.outer_diameter == source["OD"]
    assert general.inner_diameter == source["ID"]
    assert general.mass_per_length == pytest.approx(source["MassPerUnitLength"], rel=1e-12)
    assert general.bending_stiffness == pytest.approx(source["EI"][0], rel=1e-12)
    assert general.axial_stiffness == pytest.approx(source["EA"], rel=1e-12)
    assert general.torsional_stiffness == pytest.approx(source["GJ"], rel=1e-12)
    assert general.poissons_ratio == source["PoissonRatio"]
    assert [general.drag_coefficient_normal, general.drag_coefficient_axial] == [
        source["Cd"][0], source["Cd"][2]]
    assert [general.added_mass_coefficient_normal, general.added_mass_coefficient_axial] == [
        source["Ca"][0], source["Ca"][2]]
    assert any("slider" in note for note in block["notes"])


def _e02_spec():
    data = yaml.safe_load(SLAY_SPEC.read_text(encoding="utf-8"))
    block = pipelay_cases.slay_pipeline("e02-hinged-stinger-piggyback", material="X65",
                                        corrosion_coating=COATING)
    data["pipeline"] = block["pipeline"]
    return ProjectInputSpec(**data)


def test_generator_writes_the_slider_as_a_general_line_type():
    spec = _e02_spec()
    context = BuilderContext()
    VarDataBuilder(spec, context).build()
    types = {t["Name"]: t for t in LineTypeBuilder(spec, context).build()["LineTypes"]}
    _, source = _source("e02-hinged-stinger-piggyback")
    slider = types["Laypipe Slider"]
    assert slider["Category"] == "General"
    for key in ("OD", "ID", "MassPerUnitLength", "EA", "GJ", "PoissonRatio"):
        assert slider[key] == pytest.approx(source[key], rel=1e-12)
    assert slider["EI"] == [pytest.approx(source["EI"][0], rel=1e-12), None]
    assert slider["Cd"] == [1.2, None, 0.008] and slider["Ca"] == [1, None, 0]
    assert types["Laypipe"]["Category"] == "Homogeneous pipe"


def test_generator_writes_the_source_sections_with_the_slider_count():
    spec = _e02_spec()
    spec.equipment.slay_end_b_x = -400.0
    sections, _ = _source("e02-hinged-stinger-piggyback")
    context = BuilderContext()
    VarDataBuilder(spec, context).build()
    LineTypeBuilder(spec, context).build()
    (line,) = [x for x in LinesBuilder(spec, context).build()["Lines"]
               if x["Name"] == spec.pipeline.name]
    assert "LineType, Length, TargetSegmentLength" not in line
    assert line["Sections"] == [
        {k: v for k, v in s.items() if k != "DisturbanceVessel"} for s in sections]


def test_generator_seeds_end_b_with_the_slider_on_the_stinger_arc():
    # The slider-aware seed and its refusals: test_pipelay_slider_seed_7300.py.
    spec = _e02_spec()
    context = BuilderContext()
    VarDataBuilder(spec, context).build()
    LineTypeBuilder(spec, context).build()
    (line,) = [x for x in LinesBuilder(spec, context).build()["Lines"]
               if x["Name"] == spec.pipeline.name]
    assert line["Sections"][0]["LineType"] == "Laypipe Slider"


def test_segment_takes_a_target_length_or_a_count_not_both():
    base = {"name": "Pipe", "material": "X65",
            "dimensions": {"outer_diameter": 0.25, "wall_thickness": 0.015},
            "coatings": {"corrosion": COATING}}
    for segment in ({"type": "p", "length": 10.0},
                    {"type": "p", "length": 10.0, "segment_length": 1.0,
                     "number_of_segments": 1}):
        with pytest.raises(ValueError, match="segment_length or number_of_segments"):
            Pipeline.model_validate({**base, "segments": [segment]})
