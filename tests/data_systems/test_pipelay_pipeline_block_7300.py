# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""S-lay pipeline block for the OrcaFlex modular generator (#7300).

Comparator: each row's line sections are re-read here from the ``Pipe`` line of
the public Orcina E-series model held in this repository (``07_lines.yml``),
and the pipe section from ``05_line_types.yml``. The generator schema
(``schema/pipeline.py``) is the acceptance test of the written block.
"""

import json
import shutil
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.solvers.orcaflex.modular_generator.schema.pipeline import Pipeline

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/pipelay_installation"
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
FOLDERS = {
    "e01-simple-stinger": "E01/E01 Simple geometry stinger",
    "e02-hinged-stinger-piggyback": "E02/E02 Rigid hinged stinger with piggyback line",
    "e03-detailed-hinged-stinger": "E03/E03 Detailed hinged stinger",
    "e04-articulated-stinger": "E04/E04 Articulated stinger",
    "e01-explicit-stinger": "E01/E01 Explicit geometry stinger",
}
# Caller assumptions for the tests only; the catalogue holds neither value.
COATING = {"thickness": 0.003, "density": 0.94, "name": "assumed-coating"}


def _source_sections(row_id):
    path = EXAMPLES / FOLDERS[row_id] / "includes" / "07_lines.yml"
    lines = yaml.safe_load(path.read_text(encoding="utf-8"))["Lines"]
    (line,) = [x for x in lines if x["Name"] == "Pipe"]
    if "Sections" in line:
        return [{"line_type": s["LineType"], "length_m": s["Length"],
                 "target_segment_length_m": s.get("TargetSegmentLength"),
                 "number_of_segments": s.get("NumberOfSegments")}
                for s in line["Sections"]]
    return [{"line_type": t, "length_m": length, "target_segment_length_m": target,
             "number_of_segments": None}
            for t, length, target in line["LineType, Length, TargetSegmentLength"]]


@pytest.mark.parametrize("row_id", sorted(FOLDERS))
def test_line_sections_are_the_source_pipe_sections(row_id):
    row = pipelay_cases.pipelay_row(row_id)
    assert row["line_sections"] == _source_sections(row_id)
    assert sum(s["length_m"] for s in row["line_sections"]) == pytest.approx(
        row["line_length_m"], rel=1e-12)


def test_e01_pipeline_block_is_the_source_pipe_with_the_caller_grade_and_coating():
    block = pipelay_cases.slay_pipeline("e01-simple-stinger", material="X65",
                                        corrosion_coating=COATING)
    pipeline = Pipeline.model_validate(block["pipeline"])
    # 05_line_types.yml: OD 0.25 m, ID 0.22 m, E 212e6 kN/m2, Poisson 0.293.
    assert pipeline.dimensions.outer_diameter == 0.25
    assert pipeline.dimensions.wall_thickness == pytest.approx(0.015, rel=1e-12)
    assert pipeline.youngs_modulus == pytest.approx(212e6, rel=1e-12)
    assert pipeline.poissons_ratio == 0.293
    # 07_lines.yml: 120 m at 2 m, 205 m at 10 m, 50 m at 2 m, 220 m at 10 m.
    assert [(s.length, s.segment_length) for s in pipeline.segments] == [
        (120.0, 2.0), (205.0, 10.0), (50.0, 2.0), (220.0, 10.0)]
    assert {s.type for s in pipeline.segments} == {"250mm OD x 15mm WT Steel Pipe"}
    assert pipeline.coatings.weight == []
    assert any("caller assumption" in note and "material" in note for note in block["notes"])
    assert any("coating" in note and "0 m" in note for note in block["notes"])
    assert block["source"].startswith("Orcina")


def test_e04_pipeline_block_keeps_the_source_segment_lengths():
    block = pipelay_cases.slay_pipeline("e04-articulated-stinger", material="X65",
                                        corrosion_coating=COATING)
    pipeline = Pipeline.model_validate(block["pipeline"])
    assert [(s.length, s.segment_length) for s in pipeline.segments] == [
        (150.0, 2.0), (153.776, 10.0), (100.0, 2.0), (300.0, 10.0)]
    assert sum(s.length for s in pipeline.segments) == pytest.approx(703.776, rel=1e-12)


@pytest.mark.parametrize("missing", ["material", "corrosion_coating"])
def test_pipeline_block_is_refused_without_the_grade_or_coating(missing):
    given = {"material": "X65", "corrosion_coating": COATING}
    given.pop(missing)
    with pytest.raises(ValueError, match="not established"):
        pipelay_cases.slay_pipeline("e01-simple-stinger", **given)


@pytest.mark.parametrize("row_id", ["e02-hinged-stinger-piggyback",
                                    "e03-detailed-hinged-stinger"])
def test_pipeline_block_writes_the_tensioner_slider_section(row_id):
    # Sections and slider line type: test_pipelay_slider_sections_7300.py.
    block = pipelay_cases.slay_pipeline(row_id, material="X65", corrosion_coating=COATING)
    assert Pipeline.model_validate(block["pipeline"]).general_line_types


def test_unknown_grade_is_refused_by_the_generator_material_table():
    with pytest.raises(ValueError, match="grade"):
        pipelay_cases.slay_pipeline("e01-simple-stinger", material="X80",
                                    corrosion_coating=COATING)


def test_generator_schema_refuses_the_uncoated_source_pipe():
    # The source pipe has CoatingThickness 0; the generator needs a coating > 0.
    with pytest.raises(ValidationError):
        Pipeline.model_validate({
            "name": "Pipe", "material": "X65",
            "dimensions": {"outer_diameter": 0.25, "wall_thickness": 0.015},
            "coatings": {"corrosion": {"thickness": 0.0, "density": 0.94}},
            "segments": [{"type": "pipe", "length": 595.0, "segment_length": 10.0}]})


def test_loader_refuses_sections_that_do_not_sum_to_the_line_length(tmp_path):
    copy = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    (row,) = [r for r in data["records"] if r["id"] == "e01-simple-stinger"]
    row["line_sections"][0]["length_m"] = 121.0
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="line sections"):
        pipelay_cases.load_pipelay_installation(copy)


def test_e01_explicit_row_writes_the_same_pipeline_as_the_simple_row():
    # Both E01 models hold the same Pipe line (07_lines.yml) and line type.
    simple = pipelay_cases.slay_pipeline("e01-simple-stinger", material="X65",
                                         corrosion_coating=COATING)
    explicit = pipelay_cases.slay_pipeline("e01-explicit-stinger", material="X65",
                                           corrosion_coating=COATING)
    assert explicit["pipeline"] == simple["pipeline"]
