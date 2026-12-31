# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Tensioner slider line types of the E02 and E03 S-lay rows (#7300).

Comparator: each slider line type is re-read here from ``05_line_types.yml`` of
the public Orcina E-series model held in this repository and converted from the
OrcaFlex SI unit system (m, te, kN) to m, kg and N.
"""

import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.data_systems.engineering_databases import CatalogueValidationError

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/pipelay_installation"
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
SLIDER_ROWS = {
    "e02-hinged-stinger-piggyback": "E02/E02 Rigid hinged stinger with piggyback line",
    "e03-detailed-hinged-stinger": "E03/E03 Detailed hinged stinger",
}
NO_SLIDER_ROWS = ["e01-simple-stinger", "e01-explicit-stinger", "e04-articulated-stinger"]


def _source_slider(folder, name):
    path = EXAMPLES / folder / "includes" / "05_line_types.yml"
    (line_type,) = [t for t in yaml.safe_load(path.read_text(encoding="utf-8"))["LineTypes"]
                    if t["Name"] == name]
    return line_type


@pytest.mark.parametrize("row_id", sorted(SLIDER_ROWS))
def test_slider_line_type_is_the_source_line_type_in_si(row_id):
    row = pipelay_cases.pipelay_row(row_id)
    slider_names = {s["line_type"] for s in row["line_sections"]
                    if s["number_of_segments"] is not None}
    (slider,) = pipelay_cases.slider_line_types(row_id)
    assert {slider["name"]} == slider_names
    source = _source_slider(SLIDER_ROWS[row_id], slider["name"])
    assert source["Category"] == "General"
    # The source leaves the y entries of EI, Ca and Cd blank (None).
    assert source["EI"][1] is None and source["Ca"][1] is None and source["Cd"][1] is None
    assert slider["outer_diameter_m"] == source["OD"]
    assert slider["inner_diameter_m"] == source["ID"]
    assert slider["mass_per_length_kg_m"] == pytest.approx(
        float(source["MassPerUnitLength"]) * 1000.0, rel=1e-12)
    assert slider["bending_stiffness_n_m2"] == pytest.approx(
        float(source["EI"][0]) * 1000.0, rel=1e-12)
    assert slider["axial_stiffness_n"] == pytest.approx(float(source["EA"]) * 1000.0, rel=1e-12)
    assert slider["torsional_stiffness_n_m2"] == pytest.approx(
        float(source["GJ"]) * 1000.0, rel=1e-12)
    assert slider["poisson_ratio"] == source["PoissonRatio"]
    assert slider["drag_coefficient_normal"] == source["Cd"][0]
    assert slider["drag_coefficient_axial"] == source["Cd"][2]
    assert slider["added_mass_coefficient_normal"] == source["Ca"][0]
    assert slider["added_mass_coefficient_axial"] == source["Ca"][2]
    assert slider["seabed_lateral_friction_coefficient"] == source[
        "SeabedLateralFrictionCoefficient"]


def test_e03_pipe_slider_spot_values():
    # E03 05_line_types.yml "Pipe Slider": 0.08693179571564656 te/m, EA 0.1 kN.
    (slider,) = pipelay_cases.slider_line_types("e03-detailed-hinged-stinger")
    assert slider["name"] == "Pipe Slider"
    assert slider["mass_per_length_kg_m"] == pytest.approx(86.93179571564656, rel=1e-12)
    assert slider["axial_stiffness_n"] == pytest.approx(100.0, rel=1e-12)
    assert slider["bending_stiffness_n_m2"] == pytest.approx(16.272580117129166e6, rel=1e-12)


@pytest.mark.parametrize("row_id", NO_SLIDER_ROWS)
def test_rows_without_a_slider_section_hold_no_slider_line_type(row_id):
    assert pipelay_cases.slider_line_types(row_id) == []


def _catalogue_copy(tmp_path):
    copy = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, copy)
    return copy, json.loads((copy / "data.json").read_text(encoding="utf-8"))


def _row(data, row_id):
    (row,) = [r for r in data["records"] if r["id"] == row_id]
    return row


def test_loader_refuses_a_slider_section_without_its_line_type(tmp_path):
    copy, data = _catalogue_copy(tmp_path)
    _row(data, "e03-detailed-hinged-stinger")["slider_line_types"] = []
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="slider"):
        pipelay_cases.load_pipelay_installation(copy)


def test_loader_refuses_a_slider_line_type_no_section_uses(tmp_path):
    copy, data = _catalogue_copy(tmp_path)
    row = _row(data, "e03-detailed-hinged-stinger")
    row["slider_line_types"][0]["name"] = "Unused Slider"
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="slider"):
        pipelay_cases.load_pipelay_installation(copy)
