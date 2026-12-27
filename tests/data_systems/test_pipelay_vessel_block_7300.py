# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Vessel block of a modular S-lay spec from the catalogue (#7300).

Comparator: ``04_vessel_types.yml`` (Draught1 mass, inertia tensor, centre of
mass, type length) and ``06_vessels.yml`` (initial position, orientation) of
the public Orcina E-series models held in this repository, OrcaFlex SI units
(te, te.m^2, m, deg).
"""

import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.vessel_type_builder import (
    VesselTypeBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import Vessel

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
SLAY_SPEC = ROOT / "docs/domains/orcaflex/pipeline/installation/s-lay/SB-SA/spec.yml"
FOLDERS = {
    "e01-simple-stinger": "E01/E01 Simple geometry stinger",
    "e02-hinged-stinger-piggyback": "E02/E02 Rigid hinged stinger with piggyback line",
    "e03-detailed-hinged-stinger": "E03/E03 Detailed hinged stinger",
    "e04-articulated-stinger": "E04/E04 Articulated stinger",
    "e01-explicit-stinger": "E01/E01 Explicit geometry stinger",
}
# Caller assumptions for the tests only; the source vessel types hold neither.
BEAM, DRAFT = 20.0, 5.0


def _source(row_id):
    includes = EXAMPLES / FOLDERS[row_id] / "includes"
    (vessel,) = yaml.safe_load((includes / "06_vessels.yml").read_text(encoding="utf-8"))[
        "Vessels"]
    types = yaml.safe_load((includes / "04_vessel_types.yml").read_text(encoding="utf-8"))
    (vessel_type,) = [t for t in types["VesselTypes"] if t["Name"] == vessel["VesselType"]]
    (draught,) = [d for d in vessel_type["Draughts"] if d["Name"] == vessel["Draught"]]
    tensor = draught["MomentOfInertiaTensorX, MomentOfInertiaTensorY, MomentOfInertiaTensorZ"]
    # PyYAML (YAML 1.1) reads exponents without a sign, e.g. 254.9e3, as strings.
    tensor = [[float(v) for v in row] for row in tensor]
    return vessel, vessel_type, draught, tensor


@pytest.mark.parametrize("row_id", sorted(FOLDERS))
def test_catalogue_vessel_matches_the_source_model(row_id):
    vessel, vessel_type, draught, tensor = _source(row_id)
    row = pipelay_cases.pipelay_row(row_id)["vessel"]
    assert row["type_length_m"] == vessel_type["Length"]
    assert row["mass_kg"] == pytest.approx(draught["Mass"] * 1000.0, rel=1e-12)
    assert row["inertia_diagonal_kg_m2"] == pytest.approx(
        [tensor[i][i] * 1000.0 for i in range(3)], rel=1e-12)
    assert all(tensor[i][j] == 0 for i in range(3) for j in range(3) if i != j)
    assert row["centre_of_mass_m"] == draught["CentreOfMass"]
    assert row["initial_position_m"] == vessel["InitialPosition"]
    assert row["orientation_deg"] == vessel["Orientation"]


@pytest.mark.parametrize("row_id", sorted(FOLDERS))
def test_vessel_block_gives_back_the_source_mass_and_inertia(row_id):
    vessel, vessel_type, draught, tensor = _source(row_id)
    block = pipelay_cases.slay_vessel(row_id, beam_m=BEAM, draft_m=DRAFT)
    model = Vessel.model_validate(block["vessel"])
    props = model.properties
    assert props.loa == vessel_type["Length"] == 103.0
    assert any("between perpendiculars" in note and "assumed" in note
               and "length overall is not established" in note for note in block["notes"])
    assert props.displacement == pytest.approx(draught["Mass"], rel=1e-12)
    assert [props.displacement * r**2 for r in props.gyration_radii] == pytest.approx(
        [tensor[i][i] for i in range(3)], rel=1e-12)
    assert props.cog == draught["CentreOfMass"]
    assert model.position == vessel["InitialPosition"]
    assert model.orientation == vessel["Orientation"]
    assert any("beam and draft" in note for note in block["notes"])
    assert any("RAO" in note for note in block["notes"])


def test_generator_writes_the_source_draught_from_the_block():
    data = yaml.safe_load(SLAY_SPEC.read_text(encoding="utf-8"))
    block = pipelay_cases.slay_vessel("e02-hinged-stinger-piggyback", beam_m=BEAM, draft_m=DRAFT)
    data["equipment"]["vessel"] = block["vessel"]
    spec = ProjectInputSpec(**data)
    (vessel_type,) = VesselTypeBuilder(spec, BuilderContext()).build()["VesselTypes"]
    _, source_type, draught, tensor = _source("e02-hinged-stinger-piggyback")
    (written,) = vessel_type["Draughts"]
    assert vessel_type["Length"] == source_type["Length"]
    assert written["Mass"] == pytest.approx(draught["Mass"], rel=1e-12)
    inertia = written["MomentOfInertiaTensorX, MomentOfInertiaTensorY, MomentOfInertiaTensorZ"]
    for i in range(3):
        for j in range(3):
            assert inertia[i][j] == pytest.approx(tensor[i][j], rel=1e-12)
    assert written["CentreOfMass"] == draught["CentreOfMass"]


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf])
def test_vessel_block_refuses_a_bad_beam_or_draft(bad):
    with pytest.raises(ValueError):
        pipelay_cases.slay_vessel("e01-simple-stinger", beam_m=bad, draft_m=DRAFT)
    with pytest.raises(ValueError):
        pipelay_cases.slay_vessel("e01-simple-stinger", beam_m=BEAM, draft_m=bad)


@pytest.mark.parametrize("dimension", ["beam_m", "draft_m"])
@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_vessel_block_refuses_boolean_dimensions(dimension, flag):
    dimensions = {"beam_m": BEAM, "draft_m": DRAFT}
    dimensions[dimension] = flag
    with pytest.raises(ValueError, match=dimension):
        pipelay_cases.slay_vessel("e01-simple-stinger", **dimensions)


def test_vessel_block_has_no_default_beam_or_draft():
    with pytest.raises(TypeError):
        pipelay_cases.slay_vessel("e01-simple-stinger")
