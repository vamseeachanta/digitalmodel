# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Support-type geometry of the pipelay catalogue rows (#7300).

Comparator: each held Orcina E01 to E04 model defines its support types under
``SupportTypes`` in ``01_general.yml`` (OrcaFlex SI units: lengths in m, angles
in deg, so no conversion). The catalogue records every type's name, geometry
(U shaped, V shaped or Flat), diameter and the lengths and angle of that
geometry, in source order. Normal and shear contact stiffness are recorded
as the numbers the source writes, unconverted, in its SI units system; their
per-length or per-contact basis is not established in this repository.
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
FOLDERS = {
    "e01-simple-stinger": "E01/E01 Simple geometry stinger",
    "e01-explicit-stinger": "E01/E01 Explicit geometry stinger",
    "e02-hinged-stinger-piggyback": "E02/E02 Rigid hinged stinger with piggyback line",
    "e03-detailed-hinged-stinger": "E03/E03 Detailed hinged stinger",
    "e04-articulated-stinger": "E04/E04 Articulated stinger",
}
GEOMETRY_KEYS = {
    "U shaped": {"USupportHorizontalLength": "horizontal_length_m",
                 "USupportVerticalLength": "vertical_length_m"},
    "V shaped": {"VSupportLength": "length_m", "VSupportAngle": "angle_deg"},
    "Flat": {"FlatSupportLength": "length_m"},
}


def _source(row_id):
    general = yaml.safe_load(
        (EXAMPLES / FOLDERS[row_id] / "includes" / "01_general.yml").read_text(encoding="utf-8"))
    assert general["General"]["UnitsSystem"] == "SI"
    out = []
    for support in general["SupportTypes"]:
        entry = {"name": support["Name"], "geometry": support["Geometry"],
                 "diameter_m": float(support["Diameter"])}
        for key, field in GEOMETRY_KEYS[support["Geometry"]].items():
            entry[field] = float(support[key])
        entry["normal_stiffness_model_units"] = float(support["NormalStiffness"])
        entry["shear_stiffness_model_units"] = float(support["ShearStiffness"])
        out.append(entry)
    return out


def rows():
    return {row["id"]: row for row in pipelay_cases.load_pipelay_installation(DIRECTORY)}


@pytest.mark.parametrize("row_id", sorted(FOLDERS))
def test_support_types_equal_the_source_model(row_id):
    assert rows()[row_id]["support_types"] == _source(row_id)


def test_spot_values():
    data = rows()
    (u_type,) = data["e01-simple-stinger"]["support_types"]
    assert u_type == {"name": "U Support Single Section", "geometry": "U shaped",
                      "diameter_m": 0.4, "horizontal_length_m": 2.0, "vertical_length_m": 1.0,
                      "normal_stiffness_model_units": 10000.0,
                      "shear_stiffness_model_units": 100.0}
    vee, u_e03 = data["e03-detailed-hinged-stinger"]["support_types"]
    assert (vee["geometry"], vee["length_m"], vee["angle_deg"], vee["diameter_m"]) == (
        "V shaped", 2.0, 30.0, 0.5)
    assert (u_e03["horizontal_length_m"], u_e03["vertical_length_m"]) == (3.0, 2.0)
    assert (vee["normal_stiffness_model_units"], vee["shear_stiffness_model_units"]) == (
        1000.0, 100.0)
    flats = [s["length_m"] for s in data["e01-explicit-stinger"]["support_types"]
             if s["geometry"] == "Flat"]
    assert flats == [1.0, 2.0]


def _edit(tmp_path, change):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    change({r["id"]: r for r in data["records"]})
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return directory


@pytest.mark.parametrize("edit", ["missing", "duplicate", "wrong_keys", "zero_diameter",
                                  "unknown_path_type", "angle", "no_stiffness",
                                  "zero_normal_stiffness", "negative_shear_stiffness",
                                  "boolean_stiffness", "text_stiffness"])
def test_bad_support_types_refused(tmp_path, edit):
    def change(records):
        row = records["e01-simple-stinger"]
        types = row["support_types"]
        if edit == "missing":
            del row["support_types"]
        elif edit == "duplicate":
            types.append(dict(types[0]))
        elif edit == "wrong_keys":
            types[0]["geometry"] = "Flat"
        elif edit == "zero_diameter":
            types[0]["diameter_m"] = 0.0
        elif edit == "unknown_path_type":
            row["support_path"]["supports"][0]["support_type"] = "Other Support"
        elif edit == "no_stiffness":
            del types[0]["normal_stiffness_model_units"]
        elif edit == "zero_normal_stiffness":
            types[0]["normal_stiffness_model_units"] = 0.0
        elif edit == "negative_shear_stiffness":
            types[0]["shear_stiffness_model_units"] = -1.0
        elif edit == "boolean_stiffness":
            types[0]["normal_stiffness_model_units"] = True
        elif edit == "text_stiffness":
            types[0]["shear_stiffness_model_units"] = "100"
        else:
            vee = records["e04-articulated-stinger"]["support_types"][0]
            vee["angle_deg"] = -30.0
    with pytest.raises(CatalogueValidationError):
        pipelay_cases.load_pipelay_installation(_edit(tmp_path, change))
