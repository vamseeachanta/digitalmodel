# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Exercise the coating and VIV suppression contract with invented values only."""
import copy
import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/riser_coatings"
UNITS = {"thickness_m": "m", "density_kg_m3": "kg/m3", "thermal_conductivity_w_m_k": "W/(m*K)",
         "drag_coefficient": "1", "added_mass_coefficient": "1"}
NULLABLE = ("thermal_conductivity_w_m_k", "drag_coefficient", "added_mass_coefficient")
ROW = {"id": "fixture-1", "status": "synthetic", "citation_id": "fixture-source",
       "kind": "strake", "thickness_m": 0.05, "density_kg_m3": 1100.0,
       "thermal_conductivity_w_m_k": None, "drag_coefficient": 1.5, "added_mass_coefficient": 1.0}
CITATION = {
    "title": "Invented coating fixture", "publisher": "Synthetic fixture",
    "url": None, "catalogue_number": "synthetic-fixture", "revision": "synthetic",
    "date": "2026-12-05", "page": "fixture 1, Reynolds number 1e4 to 1e5", "table": None,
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
    return catalogues.load_riser_coatings(directory, **kwargs)


def test_empty_production_and_shared_definitions():
    assert catalogues.load_riser_coatings(DIRECTORY) == []
    data = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))
    sources = yaml.safe_load((DIRECTORY / "sources.yml").read_text(encoding="utf-8"))
    assert data["units"] == UNITS and data["records"] == [] and sources["citations"] == {}
    schema = json.loads((DIRECTORY / "schema.json").read_text(encoding="utf-8"))
    reference = json.loads((ROOT / "data/line_pipe/schema.json").read_text(encoding="utf-8"))
    for name in ("citation", "sources"):
        assert schema["$defs"][name] == reference["$defs"][name]


@pytest.mark.parametrize("kind", ["fbe", "three_layer_pp", "insulation", "strake", "fairing"])
def test_opt_in_and_exact_round_trip(catalogue, kind):
    catalogue[1]["records"][0]["kind"] = kind
    with pytest.raises(catalogues.CatalogueValidationError, match="synthetic"):
        load(catalogue)
    assert load(catalogue, allow_synthetic=True) == [{**ROW, "kind": kind, "citation": CITATION}]


@pytest.mark.parametrize("field", NULLABLE)
def test_nullable_fields_accept_null(catalogue, field):
    catalogue[1]["records"][0][field] = None
    assert load(catalogue, allow_synthetic=True)[0][field] is None


def test_insulation_conductivity_without_coefficients_needs_no_reynolds_locator(catalogue):
    catalogue[1]["records"][0].update(kind="insulation", thermal_conductivity_w_m_k=0.2,
                                      drag_coefficient=None, added_mass_coefficient=None)
    catalogue[2]["citations"]["fixture-source"]["page"] = "fixture 2"
    assert load(catalogue, allow_synthetic=True)[0]["thermal_conductivity_w_m_k"] == 0.2


@pytest.mark.parametrize("field", ["drag_coefficient", "added_mass_coefficient"])
def test_hydrodynamic_coefficient_requires_reynolds_range_in_locator(catalogue, field):
    row = catalogue[1]["records"][0]
    row.update(drag_coefficient=None, added_mass_coefficient=None)
    row[field] = 1.2
    citation = catalogue[2]["citations"]["fixture-source"]
    citation["page"] = "fixture 1"
    with pytest.raises(catalogues.CatalogueValidationError, match="Reynolds range"):
        load(catalogue, allow_synthetic=True)
    citation.update(page=None, table="fixture table, REYNOLDS number 2e4 to 3e5")
    assert load(catalogue, allow_synthetic=True)[0][field] == 1.2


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


@pytest.mark.parametrize("mutation", ["unknown", "kind", "null_thickness", "null_density",
                                     "duplicate", "unresolved", "orphan", "wrong_units",
                                     "missing_units", "extra_units"])
def test_contract_rejections(catalogue, mutation):
    row, units = catalogue[1]["records"][0], catalogue[1]["units"]
    if mutation in {"unknown", "kind", "null_thickness", "null_density"}:
        key, value = {"unknown": ("extra", 1), "kind": ("kind", "unknown"),
                      "null_thickness": ("thickness_m", None),
                      "null_density": ("density_kg_m3", None)}[mutation]
        row[key] = value
    elif mutation == "duplicate":
        catalogue[1]["records"].append(copy.deepcopy(row))
    elif mutation == "unresolved":
        row["citation_id"] = "absent"
    elif mutation == "orphan":
        catalogue[2]["citations"]["orphan"] = copy.deepcopy(CITATION)
    elif mutation == "missing_units":
        del units["thickness_m"]
    else:
        units["extra" if mutation == "extra_units" else "thickness_m"] = "wrong"
    with pytest.raises(catalogues.CatalogueValidationError):
        load(catalogue, allow_synthetic=True)


def test_missing_citation_field_is_rejected(catalogue):
    del catalogue[2]["citations"]["fixture-source"]["reuse_terms"]
    with pytest.raises(catalogues.CatalogueValidationError):
        load(catalogue, allow_synthetic=True)
