"""Modular-generator writer for neutral lift-structure cases (#7305).

The writer turns a neutral lowering case into a ``ProjectInputSpec`` with the
structure held fixed at its lowering depth. These tests generate the OrcaFlex
include files without a licence and check the written values against the
catalogue row and the source example's own environment file.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    expand_cases,
    load_lift_structures,
)
from digitalmodel.marine_ops.installation.lift_structure_writer import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[3]


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_lift_structures(DATABASE_DIR)}


def _case(row, sea_state, depth=20.0):
    return expand_cases([row], sea_states=[sea_state], lowering_depths_m=[depth])[0]


def _includes(spec, tmp_path):
    ModularModelGenerator.from_spec(ProjectInputSpec(**spec)).generate(tmp_path)
    merged = {}
    for path in sorted((tmp_path / "includes").glob("*.yml")):
        merged.update(yaml.safe_load(path.read_text(encoding="utf-8")) or {})
    return merged


def _source_env(row):
    path = ROOT / row["source_dir"] / "includes" / "03_environment.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))["Environment"]


def test_cone_buoy_is_written_from_the_row_and_held_at_depth(rows, tmp_path):
    row = rows["orcina-f01-lowered-cone"]
    spec = to_modular_spec(_case(row, {"name": "source"}, depth=20.0))
    model = _includes(spec, tmp_path)
    buoy = next(b for b in model["6DBuoys"] if b["Name"] == row["buoy_name"])
    assert buoy["BuoyType"] == "Lumped buoy"
    assert buoy["Connection"] == "Fixed"
    assert buoy["InitialPosition"] == [0.0, 0.0, -20.0]
    assert buoy["Mass"] == pytest.approx(300.0)  # te, row 300 000 kg
    assert buoy["MomentsOfInertia"] == pytest.approx([4125.0, 4125.0, 2250.0])
    assert buoy["Volume"] == pytest.approx(281.762)
    assert buoy["Height"] == pytest.approx(10.0)
    assert buoy["CentreOfVolume"] == pytest.approx([0.0, 0.0, 2.567])
    assert buoy["DragArea"] == pytest.approx([52.5, 52.5, 78.54])
    assert buoy["DragForceCoefficient"] == pytest.approx([0.85, 0.85, 1.12])
    assert buoy["AddedMassCoefficient"] == pytest.approx([0.6, 0.6, 1.183031542])


def test_environment_uses_the_row_and_the_source_seabed(rows, tmp_path):
    row = rows["orcina-f01-lowered-cone"]
    spec = to_modular_spec(_case(row, {"name": "source"}))
    env = _includes(spec, tmp_path)["Environment"]
    source = _source_env(row)
    assert env["SeabedOriginDepth"] == pytest.approx(100.0)
    assert env["WaterSurfaceZ"] == 0  # buoy z = -depth is below the mean water level
    assert env["Density"] == pytest.approx(1.025)
    assert env["SeabedNormalStiffness"] == pytest.approx(source["SeabedNormalStiffness"])
    assert env["SeabedShearStiffness"] == pytest.approx(source["SeabedShearStiffness"])
    train = env["WaveTrains"][0]
    assert train["WaveType"] == "Dean stream"
    assert train["WaveHeight"] == pytest.approx(0.0)
    assert train["WavePeriod"] == pytest.approx(10.0)
    assert train["WaveDirection"] == pytest.approx(180.0)


def test_source_jonswap_keeps_tz_and_gamma_one(rows, tmp_path):
    row = rows["orcina-f01-trapped-water-pile"]
    spec = to_modular_spec(_case(row, {"name": "source"}, depth=10.0))
    env = _includes(spec, tmp_path)["Environment"]
    train = env["WaveTrains"][0]
    assert train["WaveType"] == "JONSWAP"
    assert train["WaveHs"] == pytest.approx(1.0)
    assert train["WaveTz"] == pytest.approx(8.0)
    assert "WaveTp" not in train
    assert train["WaveGamma"] == pytest.approx(1.0)
    assert env["RefCurrentSpeed"] == pytest.approx(1.0)
    assert env["RefCurrentDirection"] == pytest.approx(90.0)


def test_parametric_jonswap_needs_a_caller_gamma(rows, tmp_path):
    row = rows["orcina-f01-trapped-water-pile"]
    case = _case(row, {"name": "hs2", "type": "jonswap", "hs_m": 2.0, "tp_s": 9.0})
    with pytest.raises(ValueError, match="gamma"):
        to_modular_spec(case)
    spec = to_modular_spec(case, jonswap_gamma=2.0, gamma_source="parametric input")
    train = _includes(spec, tmp_path)["Environment"]["WaveTrains"][0]
    assert train["WaveHs"] == pytest.approx(2.0)
    assert train["WaveTp"] == pytest.approx(9.0)
    assert train["WaveGamma"] == pytest.approx(2.0)


def test_spar_row_is_refused_while_added_mass_is_not_established(rows):
    case = _case(rows["orcina-f07-suction-anchor"], {"name": "source"})
    with pytest.raises(ValueError, match="added mass"):
        to_modular_spec(case)


def test_written_spec_records_what_is_not_carried(rows):
    spec = to_modular_spec(_case(rows["orcina-f01-lowered-cone"], {"name": "source"}))
    notes = spec["metadata"]["description"]
    assert "held fixed" in notes
    assert "slam" in notes and "rigging" in notes
