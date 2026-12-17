# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Exercise the flex, stress and keel joint contract with invented values only."""
import copy
import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/riser_joints"
UNITS = {"rotational_stiffness_nm_per_deg": "N*m/deg", "angle_rating_deg": "deg",
         "length_m": "m", "od_top_m": "m", "od_base_m": "m", "wall_m": "m",
         "tension_rating_n": "N"}
NULLABLE = ("rotational_stiffness_nm_per_deg", "angle_rating_deg", "tension_rating_n")
ROW = {"id": "fixture-1", "status": "synthetic", "citation_id": "fixture-source",
       "kind": "tapered_stress_joint", "rotational_stiffness_nm_per_deg": None,
       "angle_rating_deg": None, "length_m": 10.0, "od_top_m": 0.5, "od_base_m": 0.6,
       "wall_m": 0.05, "material_grade": "fixture grade", "tension_rating_n": 1000.0}
CITATION = {
    "title": "Invented joint fixture", "publisher": "Synthetic fixture",
    "url": None, "catalogue_number": "synthetic-fixture", "revision": "synthetic",
    "date": "2026-12-05", "page": "fixture 1", "table": None,
    "source_class": "synthetic_fixture", "reuse_terms": "Invented test data only",
}


@pytest.fixture
def catalogue(tmp_path):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    data["records"] = [copy.deepcopy(ROW)]
    sources = {"schema_version": 1, "citation_schema": "schema.json#/$defs/citation",
               "citations": {"fixture-source": copy.deepcopy(CITATION)}}
    return directory, data, sources


def load(catalogue, **kwargs):
    directory, data, sources = catalogue
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    (directory / "sources.yml").write_text(yaml.safe_dump(sources), encoding="utf-8")
    return catalogues.load_riser_joints(directory, **kwargs)


def test_empty_production_and_shared_definitions():
    assert catalogues.load_riser_joints(DIRECTORY) == []
    data = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))
    sources = yaml.safe_load((DIRECTORY / "sources.yml").read_text(encoding="utf-8"))
    assert data["units"] == UNITS and data["records"] == [] and sources["citations"] == {}
    schema = json.loads((DIRECTORY / "schema.json").read_text(encoding="utf-8"))
    reference = json.loads((ROOT / "data/line_pipe/schema.json").read_text(encoding="utf-8"))
    for name in ("citation", "sources"):
        assert schema["$defs"][name] == reference["$defs"][name]


@pytest.mark.parametrize("kind", ["flex_joint", "tapered_stress_joint", "keel_joint"])
def test_opt_in_and_exact_round_trip(catalogue, kind):
    catalogue[1]["records"][0].update(kind=kind, rotational_stiffness_nm_per_deg=500.0,
                                      angle_rating_deg=10.0)
    with pytest.raises(catalogues.CatalogueValidationError, match="synthetic"):
        load(catalogue)
    assert load(catalogue, allow_synthetic=True) == [
        {**ROW, "kind": kind, "rotational_stiffness_nm_per_deg": 500.0,
         "angle_rating_deg": 10.0, "citation": CITATION}]


@pytest.mark.parametrize("field", NULLABLE)
def test_nullable_fields_accept_null(catalogue, field):
    catalogue[1]["records"][0][field] = None
    assert load(catalogue, allow_synthetic=True)[0][field] is None


# Wall 0.05 m fits both ends; 2 * wall equal to either OD leaves no bore.
@pytest.mark.parametrize(("od_top", "od_base", "wall"), [
    (0.5, 0.6, 0.25), (0.5, 0.6, 0.3), (0.6, 0.4, 0.2), (0.5, 0.5, 0.26)])
def test_wall_must_be_less_than_half_of_each_outer_diameter(catalogue, od_top, od_base, wall):
    catalogue[1]["records"][0].update(od_top_m=od_top, od_base_m=od_base, wall_m=wall)
    with pytest.raises(catalogues.CatalogueValidationError, match="half of each OD"):
        load(catalogue, allow_synthetic=True)


def test_wall_just_below_half_the_smaller_outer_diameter_loads(catalogue):
    catalogue[1]["records"][0].update(od_top_m=0.6, od_base_m=0.4, wall_m=0.199)
    assert load(catalogue, allow_synthetic=True)[0]["wall_m"] == 0.199


@pytest.mark.parametrize("field", ROW)
def test_required_fields(catalogue, field):
    del catalogue[1]["records"][0][field]
    with pytest.raises(catalogues.CatalogueValidationError):
        load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("field", UNITS)
@pytest.mark.parametrize("value", [float("nan"), float("inf"), -float("inf"), True, "1", 0, -1])
def test_numeric_rejections(catalogue, field, value):
    catalogue[1]["records"][0][field] = value
    with pytest.raises(catalogues.CatalogueValidationError):
        load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("mutation", ["unknown", "kind", "blank_grade", "null_grade",
                                     "null_length", "null_wall", "duplicate", "unresolved",
                                     "orphan", "wrong_units", "missing_units", "extra_units"])
def test_contract_rejections(catalogue, mutation):
    row, units = catalogue[1]["records"][0], catalogue[1]["units"]
    if mutation in {"unknown", "kind", "blank_grade", "null_grade", "null_length", "null_wall"}:
        key, value = {"unknown": ("extra", 1), "kind": ("kind", "unknown"),
                      "blank_grade": ("material_grade", " "),
                      "null_grade": ("material_grade", None),
                      "null_length": ("length_m", None),
                      "null_wall": ("wall_m", None)}[mutation]
        row[key] = value
    elif mutation == "duplicate":
        catalogue[1]["records"].append(copy.deepcopy(row))
    elif mutation == "unresolved":
        row["citation_id"] = "absent"
    elif mutation == "orphan":
        catalogue[2]["citations"]["orphan"] = copy.deepcopy(CITATION)
    elif mutation == "missing_units":
        del units["wall_m"]
    else:
        units["extra" if mutation == "extra_units" else "wall_m"] = "wrong"
    with pytest.raises(catalogues.CatalogueValidationError):
        load(catalogue, allow_synthetic=True)


def test_missing_citation_field_is_rejected(catalogue):
    del catalogue[2]["citations"]["fixture-source"]["date"]
    with pytest.raises(catalogues.CatalogueValidationError):
        load(catalogue, allow_synthetic=True)
