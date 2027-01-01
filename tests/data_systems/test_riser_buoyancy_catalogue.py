# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Check published buoyancy data and validate the catalogue with synthetic rows."""

import copy
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/riser_buoyancy"
UNITS = {
    "module_od_m": "m", "module_id_m": "m", "length_m": "m",
    "foam_density_kg_m3": "kg/m3", "module_density_kg_m3": "kg/m3",
    "depth_rating_m": "m",
    "mass_in_air_kg": "kg", "net_buoyancy_n": "N",
}
NULLABLE = {"module_id_m", "length_m", "foam_density_kg_m3", "depth_rating_m",
            "module_density_kg_m3", "mass_in_air_kg", "net_buoyancy_n"}
ROW = {
    "id": "fixture-1", "status": "synthetic", "citation_id": "fixture-source",
    "retrieved": "2026-12-31", "module_od_m": 0.8, "module_id_m": 0.4, "length_m": 2.0,
    "foam_density_kg_m3": 300.0, "module_density_kg_m3": None, "depth_rating_m": 100.0,
    "mass_in_air_kg": 200.0, "net_buoyancy_n": 1000.0,
    "application": "drilling_riser",
}
CITATION = {
    "title": "Invented buoyancy fixture", "publisher": "Synthetic fixture",
    "url": None, "catalogue_number": "synthetic-fixture",
    "revision": "synthetic", "date": "2026-11-13", "page": "fixture 1, water_density_kg_m3=1025, gravity_m_s2=9.81",
    "table": None, "source_class": "synthetic_fixture",
    "reuse_terms": "Invented test data only; unsuitable for engineering use",
}


@pytest.fixture
def catalogue(tmp_path):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    data["records"] = [copy.deepcopy(ROW)]
    sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
    sources["citations"] = {"fixture-source": copy.deepcopy(CITATION)}
    return directory, data, sources


def save_and_load(catalogue, *, allow_synthetic=True):
    directory, data, sources = catalogue
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    (directory / "sources.yml").write_text(yaml.safe_dump(sources), encoding="utf-8")
    return catalogues.load_riser_buoyancy(directory, allow_synthetic=allow_synthetic)


def test_production_catalogue_is_cited():
    rows = catalogues.load_riser_buoyancy(DIRECTORY)
    data = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))
    assert data["units"] == UNITS
    assert len(rows) == len(data["records"]) == 28
    assert all(r["status"] == "cited" and r["citation"]["url"] for r in rows)
    # No source printed a per-module force together with its water density.
    assert all(r["net_buoyancy_n"] is None for r in rows)


def test_can_and_lazy_wave_module_resolve_to_distinct_tables():
    rows = {r["id"]: r for r in catalogues.load_riser_buoyancy(DIRECTORY)}
    can = rows["jsose10-1-03"]
    module = rows["jsose10-1-04"]
    assert can["citation"]["table"].startswith("Table 5:")
    assert module["citation"]["table"].startswith("Table 7:")
    assert can["citation"]["page"] == module["citation"]["page"] == "PDF page 3"
    assert can["citation"]["url"] == module["citation"]["url"]
    assert (module["module_od_m"], module["mass_in_air_kg"]) == (1.75, 3118)


def test_whole_module_densities_are_separate_from_foam():
    rows = {r["id"]: r for r in catalogues.load_riser_buoyancy(DIRECTORY)}
    module = rows["jsose10-1-04"]
    assert module["foam_density_kg_m3"] is None
    # Table 7 gives the complete module volume in cubic metres.
    assert module["module_density_kg_m3"] == round(module["mass_in_air_kg"] / 7.894) == 395
    for case in range(6, 11):
        row = rows[f"ntnu3150434-{case:02d}"]
        assert "including clamps" in row["citation"]["table"]
        assert row["foam_density_kg_m3"] is None
        assert row["module_density_kg_m3"] == 500


def test_stavanger_module_material_excludes_the_clamp():
    """Section 4.6.2 and Table 4.2 list material density and clamp weight separately."""
    rows = catalogues.load_riser_buoyancy(DIRECTORY)
    materials = [r for r in rows if r["citation_id"] == "uis-lwr-opt2019-p61"]
    assert len(materials) == 5
    assert all(r["foam_density_kg_m3"] == 500 and r["module_density_kg_m3"] is None
               for r in materials)


def test_synthetic_requires_opt_in_and_preserves_values(catalogue):
    with pytest.raises(catalogues.CatalogueValidationError, match="synthetic"):
        save_and_load(catalogue, allow_synthetic=False)
    with pytest.raises(catalogues.CatalogueValidationError, match="synthetic"):
        catalogues.load_riser_buoyancy(catalogue[0])
    assert save_and_load(catalogue) == [{**ROW, "citation": CITATION}]


@pytest.mark.parametrize("field", UNITS)
@pytest.mark.parametrize("value", [float("nan"), float("inf"), -float("inf"), True, "1", None])
def test_numbers_are_finite_and_typed(catalogue, field, value):
    catalogue[1]["records"][0][field] = value
    if value is None and field in NULLABLE and field != "length_m":
        assert save_and_load(catalogue)[0][field] is None
    else:
        with pytest.raises(catalogues.CatalogueValidationError):
            save_and_load(catalogue)


@pytest.mark.parametrize("field", ["module_density_kg_m3", "foam_density_kg_m3"])
def test_density_check_accepts_numpy_integers_and_rejects_non_real_values(field):
    row = {**ROW, field: np.int32(500)}
    catalogues._check_buoyancy_volume(row)
    for value in (True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(1, "s"),
                  np.datetime64("2026-01-01"), 500 + 0j, "500 kg/m3"):
        with pytest.raises(catalogues.CatalogueValidationError, match=field):
            catalogues._check_buoyancy_volume({**row, field: value})


def test_net_buoyancy_needs_length_but_not_mass(catalogue):
    """A printed force is checked against displacement; an unprinted mass counts as zero."""
    row = catalogue[1]["records"][0]
    row["mass_in_air_kg"] = None
    assert save_and_load(catalogue)[0]["net_buoyancy_n"] == ROW["net_buoyancy_n"]
    row["length_m"] = None
    with pytest.raises(catalogues.CatalogueValidationError, match="module length"):
        save_and_load(catalogue)
    row["net_buoyancy_n"] = None
    assert save_and_load(catalogue)[0]["length_m"] is None


@pytest.mark.parametrize("field,value,message", [
    ("foam_density_kg_m3", 1100.0, "foam must be lighter"),
    ("module_density_kg_m3", 1100.0, "module must be lighter"),
    ("mass_in_air_kg", 1100.0 * math.pi * (0.8**2 - 0.4**2) / 4 * 2.0, "displaced water"),
])
def test_buoyancy_element_must_be_lighter_than_water(catalogue, field, value, message):
    row = catalogue[1]["records"][0]
    row.update({field: value, "net_buoyancy_n": None})
    with pytest.raises(catalogues.CatalogueValidationError, match=message):
        save_and_load(catalogue)
    row[field] = value * 0.99
    assert save_and_load(catalogue)[0][field] == value * 0.99


@pytest.mark.parametrize("field", list(UNITS)[:-1])
@pytest.mark.parametrize("value", [-1.0, 0.0])
def test_constrained_numeric_bounds(catalogue, field, value):
    catalogue[1]["records"][0][field] = value
    if value == 0 and field in {"module_id_m", "mass_in_air_kg"}:
        assert save_and_load(catalogue)[0][field] == value
    else:
        with pytest.raises(catalogues.CatalogueValidationError):
            save_and_load(catalogue)


@pytest.mark.parametrize("force", [-1000.0, 0.0, 1000.0])
@pytest.mark.parametrize("application", ["drilling_riser", "distributed_lazy_wave", "buoyancy_can"])
def test_signed_force_and_applications(catalogue, force, application):
    catalogue[1]["records"][0].update(net_buoyancy_n=force, application=application)
    assert save_and_load(catalogue) == [{**ROW, "net_buoyancy_n": force,
                                       "application": application, "citation": CITATION}]


@pytest.mark.parametrize("field", ROW)
def test_every_row_field_is_required(catalogue, field):
    del catalogue[1]["records"][0][field]
    with pytest.raises(catalogues.CatalogueValidationError):
        save_and_load(catalogue)


@pytest.mark.parametrize("field", UNITS)
@pytest.mark.parametrize("mutation", ["wrong", "missing", "extra"])
def test_exact_units(catalogue, field, mutation):
    units = catalogue[1]["units"]
    if mutation == "missing":
        del units[field]
    else:
        units[field if mutation == "wrong" else "extra"] = "wrong"
    with pytest.raises(catalogues.CatalogueValidationError):
        save_and_load(catalogue)


@pytest.mark.parametrize("mutation", ["unknown", "duplicate", "unresolved", "orphan", "application"])
def test_row_and_citation_contract(catalogue, mutation):
    row = catalogue[1]["records"][0]
    if mutation == "unknown":
        row["extra"] = 1
    elif mutation == "duplicate":
        catalogue[1]["records"].append(copy.deepcopy(row))
    elif mutation == "unresolved":
        row["citation_id"] = "absent"
    elif mutation == "orphan":
        catalogue[2]["citations"]["orphan"] = copy.deepcopy(CITATION)
    else:
        row["application"] = "unknown"
    with pytest.raises(catalogues.CatalogueValidationError):
        save_and_load(catalogue)


@pytest.mark.parametrize("inner", [0.8, 1.0])
def test_inner_diameter_must_be_less_than_outer(catalogue, inner):
    catalogue[1]["records"][0]["module_id_m"] = inner
    with pytest.raises(catalogues.CatalogueValidationError, match="ID must be less than OD"):
        save_and_load(catalogue)


def test_shared_citation_definitions_do_not_drift():
    reference = json.loads((ROOT / "data/line_pipe/schema.json").read_text(encoding="utf-8"))
    schema = json.loads((DIRECTORY / "schema.json").read_text(encoding="utf-8"))
    for name in ("citation", "sources"):
        assert schema["$defs"][name] == reference["$defs"][name]


def test_registered_identifier_needs_explicit_engineering_checks(tmp_path, monkeypatch):
    schema = json.loads((ROOT / "data/line_pipe/schema.json").read_text(encoding="utf-8"))
    schema["properties"]["database"]["const"] = "future_catalogue"
    schema["properties"]["units"]["const"] = {}
    schema["properties"]["records"]["items"] = {"type": "object"}
    (tmp_path / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    data = {"schema_version": 1, "database": "future_catalogue", "units": {},
            "records": [{key: ROW[key] for key in ("id", "status", "citation_id")}]}
    sources = {"schema_version": 1, "citation_schema": "schema.json#/$defs/citation",
               "citations": {"fixture-source": CITATION}}
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    (tmp_path / "sources.yml").write_text(yaml.safe_dump(sources), encoding="utf-8")
    monkeypatch.setattr(catalogues, "DATABASES", catalogues.DATABASES | {"future_catalogue"})
    with pytest.raises(catalogues.CatalogueValidationError, match="no engineering checks for database"):
        catalogues.load_database("future_catalogue", tmp_path, allow_synthetic=True)


def test_audit_buoyancy_cannot_exceed_displaced_water(catalogue):
    # Full external cylinder: (1025 * pi * 0.8^2 * 2 / 4 - 200) * 9.81 N.
    row = catalogue[1]["records"][0]
    row["net_buoyancy_n"] = 8146
    assert save_and_load(catalogue)[0]["net_buoyancy_n"] == 8146
    row["net_buoyancy_n"] = 50000
    with pytest.raises(catalogues.CatalogueValidationError, match="buoyancy"):
        save_and_load(catalogue)


def test_audit_buoyancy_requires_rating_conditions(catalogue):
    catalogue[2]["citations"]["fixture-source"]["page"] = "fixture 1"
    with pytest.raises(catalogues.CatalogueValidationError, match="water_density_kg_m3"):
        save_and_load(catalogue)
