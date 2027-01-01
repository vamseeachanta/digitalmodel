# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Check cited rows and exercise catalogue contracts using invented fixtures."""

import copy
import json
import shutil
from pathlib import Path
from urllib.parse import SplitResult

import pytest
import yaml
from jsonschema import Draft202012Validator, FormatChecker

from digitalmodel.data_systems import engineering_databases
from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_database,
    load_flexible_pipe,
    load_line_pipe,
    load_riser_coatings,
    load_riser_joints,
    load_soil_stiffness,
    load_structure_properties,
)

ROOT = Path(__file__).resolve().parents[2]
DIRECTORIES = {
    "line_pipe": ROOT / "data/line_pipe",
    "flexible_pipe": ROOT / "data/flexible_pipe",
    "structure_properties": ROOT / "data/riser_database/structure_properties",
    "soil_stiffness": ROOT / "data/soil_stiffness",
    "riser_coatings": ROOT / "data/riser_coatings",
    "riser_joints": ROOT / "data/riser_joints",
}
LOADERS = {
    "line_pipe": load_line_pipe,
    "flexible_pipe": load_flexible_pipe,
    "structure_properties": load_structure_properties,
    "soil_stiffness": load_soil_stiffness,
    "riser_coatings": load_riser_coatings,
    "riser_joints": load_riser_joints,
}
ROWS = {
    "line_pipe": {
        "od_m": 0.4, "wt_m": 0.02, "grade": "synthetic grade",
        "smys_mpa": 200.0, "smts_mpa": 300.0, "mass_kg_per_m": 187.43,
    },
    "flexible_pipe": {
        "id_m": 0.1, "od_m": 0.2, "axial_stiffness_n": 100000.0,
        "bending_stiffness_n_m2": 1000.0, "torsional_stiffness_n_m2": 2000.0,
        "dry_mass_kg_per_m": 20.0, "minimum_bend_radius_m": 2.0,
        "design_pressure_pa": 100000.0, "temperature_deg_c": 20.0,
        "stiffness_basis": "initial_tangent", "test_conditions": "invented fixture",
    },
    "structure_properties": {
        "section_type": "custom", "section_label": "synthetic section",
        "area_m2": 0.01, "iy_m4": 0.0001, "iz_m4": 0.0002,
        "torsion_constant_m4": 0.00005, "elastic_modulus_pa": 1000000000.0,
        "density_kg_per_m3": 1000.0, "dry_mass_kg_per_m": 10.0,
    },
    "soil_stiffness": {
        "soil_type": "clay", "drainage": "undrained", "loading": "monotonic",
        "direction": "vertical", "pipe_od_m": 0.4, "embedment_m": 0.1,
        "depth_top_m": 0.0, "depth_bottom_m": 1.0,
        "displacement_m": [0.0, 0.01, 0.02],
        "resistance_n_per_m": [0.0, 10.0, 15.0],
        "initial_secant_stiffness_n_per_m2": 1000.0,
        "test_conditions": "invented fixture; positive resistance magnitudes",
    },
    "riser_coatings": {
        "kind": "fbe", "product": "fixture coating", "density_basis": "cured_film",
        "thickness_m": 0.003, "density_kg_m3": 1000.0,
        "thermal_conductivity_w_m_k": None, "drag_coefficient": None,
        "added_mass_coefficient": None,
    },
    "riser_joints": {
        "kind": "flex_joint", "rotational_stiffness_nm_per_deg": None,
        "angle_rating_deg": None, "length_m": 1.0, "od_top_m": 0.4,
        "od_base_m": 0.3, "wall_m": 0.020, "material_grade": "synthetic grade",
        "tension_rating_n": None,
    },
}
CITATION = {
    "title": "Invented test fixture", "publisher": "Synthetic fixture",
    "url": None, "catalogue_number": "synthetic-fixture",
    "revision": "synthetic", "date": "2026-10-26", "page": "fixture 1",
    "table": None, "source_class": "synthetic_fixture",
    "reuse_terms": "Invented test data only; unsuitable for engineering use",
}

# Catalogues filled with cited rows (riser line, job J3); each row carries a retrieval date.
CITED_CATALOGUES = ("line_pipe", "flexible_pipe", "riser_coatings", "riser_joints")
# Committed cited rows; the other catalogues in DIRECTORIES stay empty.
PRODUCTION_ROWS = {"line_pipe": 15, "flexible_pipe": 31, "riser_coatings": 14, "riser_joints": 16}
JOINT_CONDITIONS = "angle_deg=2; temperature_deg_c=20; tension_n=1000"


@pytest.fixture(params=DIRECTORIES)
def catalogue(request, tmp_path):
    """Replace the catalogue contents with a clearly marked synthetic row."""
    database = request.param
    directory = tmp_path / database
    shutil.copytree(DIRECTORIES[database], directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = dict(id="fixture-1", status="synthetic", citation_id="fixture-source")
    if database in CITED_CATALOGUES:
        row["retrieved"] = "2026-12-31"
    row.update(copy.deepcopy(ROWS[database]))
    data["records"] = [row]
    sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
    sources["citations"] = {"fixture-source": copy.deepcopy(CITATION)}
    return database, directory, data, sources


def save_and_load(catalogue, **kwargs):
    """Write test mutations and exercise the public loader."""
    database, directory, data, sources = catalogue
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8", newline="\n")
    (directory / "sources.yml").write_text(
        yaml.safe_dump(sources, allow_unicode=True), encoding="utf-8", newline="\n"
    )
    return load_database(database, directory, **kwargs)


@pytest.mark.parametrize("database", DIRECTORIES)
def test_production_catalogue_and_schema(database):
    directory = DIRECTORIES[database]
    schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
    Draft202012Validator.check_schema(schema)
    reference = json.loads((DIRECTORIES["line_pipe"] / "schema.json").read_text(encoding="utf-8"))
    for name in ("citation", "sources"):
        assert schema["$defs"][name] == reference["$defs"][name]
    rows = LOADERS[database](directory)
    records = json.loads((directory / "data.json").read_text(encoding="utf-8"))["records"]
    assert len(rows) == len(records) == PRODUCTION_ROWS.get(database, 0)
    assert all(r["status"] == "cited" and r["retrieved"] and r["citation"]["url"] for r in rows)


def test_nap_gard_brochure_identifies_each_product():
    """Axalta external pipe brochure, PDF p. 3, single-layer columns after 7-2500."""
    rows = load_riser_coatings(DIRECTORIES["riser_coatings"])
    products = {r["product"]: r["thickness_m"] for r in rows if r["citation_id"] == "napgard-ext-p3"}
    assert products == {
        "Nap-Gard 7-2514EN Series": 350e-6,
        "Nap-Gard 7-2525": 350e-6,
        "Nap-Gard 7-2555": 450e-6,
    }


def test_fbe_density_distinguishes_powder_from_cured_film():
    rows = load_riser_coatings(DIRECTORIES["riser_coatings"])
    assert {r["id"]: r["density_basis"] for r in rows
            if r["kind"] == "fbe" and r["density_kg_m3"] is not None} == {
        "pipeclad2040-11": "powder",
        "napgard-2500-12": "cured_film",
        "jotun-lt1011-16": "powder",
        "jotun-ht2004-17": "powder",
    }


@pytest.mark.parametrize("catalogue", ["riser_coatings"], indirect=True)
def test_coating_density_and_basis_must_be_supplied_together(catalogue):
    row = catalogue[2]["records"][0]
    row["density_basis"] = None
    with pytest.raises(CatalogueValidationError, match="density_basis"):
        save_and_load(catalogue, allow_synthetic=True)
    row["density_kg_m3"] = None
    assert save_and_load(catalogue, allow_synthetic=True)[0]["density_basis"] is None
    row["density_basis"] = "powder"
    with pytest.raises(CatalogueValidationError, match="density_basis"):
        save_and_load(catalogue, allow_synthetic=True)


def test_synthetic_requires_explicit_opt_in(catalogue):
    with pytest.raises(CatalogueValidationError, match="synthetic"):
        save_and_load(catalogue)
    with pytest.raises(CatalogueValidationError, match="synthetic"):
        LOADERS[catalogue[0]](catalogue[1])
    records = save_and_load(catalogue, allow_synthetic=True)
    assert records == [{**catalogue[2]["records"][0], "citation": CITATION}]
    assert LOADERS[catalogue[0]](catalogue[1], allow_synthetic=True) == records


@pytest.mark.parametrize("source_class", [
    "mill_catalogue", "manufacturer_catalogue", "public_paper", "public_thesis",
    "public_agency_report", "own_design_basis",
])
def test_clean_source_class_contract(catalogue, source_class):
    # Invented metadata tests admission syntax, not source authenticity or rights.
    catalogue[2]["records"][0]["status"] = "cited"
    citation = catalogue[3]["citations"]["fixture-source"]
    citation["source_class"] = source_class
    citation["url"] = "https://example.invalid/synthetic-fixture"
    citation["catalogue_number"] = None
    citation["page"] = None
    citation["table"] = "fixture table"
    assert save_and_load(catalogue)[0]["citation"]["source_class"] == source_class


@pytest.mark.parametrize("field", list(CITATION))
def test_every_citation_field_is_required(catalogue, field):
    del catalogue[3]["citations"]["fixture-source"][field]
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("mutation", ["missing", "unresolved", "empty", "orphan"])
def test_row_citation_join_is_required(catalogue, mutation):
    row = catalogue[2]["records"][0]
    citations = catalogue[3]["citations"]
    if mutation == "missing":
        del row["citation_id"]
    elif mutation == "unresolved":
        row["citation_id"] = "absent"
    elif mutation == "empty":
        citations["fixture-source"] = {}
    else:
        citations["orphan"] = copy.deepcopy(CITATION)
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("field,value", [
    ("date", "2026-02-30"), ("title", " "), ("revision", ""),
    ("source_class", "standard"), ("url", "file:fixture"),
    ("url", "https://"),
])
def test_invalid_citation(catalogue, field, value):
    catalogue[3]["citations"]["fixture-source"][field] = value
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("authority", [
    "[broken", ":", ":443", "example.invalid:", "example.invalid:bad",
    "example.invalid:70000", "example.invalid%zz", "example.invalid\\invalid",
    "[not-an-ip]", ":@example.invalid",
    "example.invalid/synthetic%zz", "example.invalid/?part=%zz",
    "example.invalid/#part%zz", "example.invalid/#one#two",
])
def test_malformed_citation_authority_without_optional_checker(
    catalogue, monkeypatch, authority
):
    # jsonschema's URI checker is optional; schema patterns alone are insufficient.
    monkeypatch.delitem(FormatChecker.checkers, "uri", raising=False)
    citation = catalogue[3]["citations"]["fixture-source"]
    citation["url"] = "https://" + authority
    citation["catalogue_number"] = None
    with pytest.raises(CatalogueValidationError, match="authority"):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("url", [
    "http://example.invalid/synthetic-fixture",
    "https://example.invalid:443/synthetic-fixture?part=1#table",
    "https://example.invalid/synthetic%20fixture",
    "https://[2001:db8::1]/synthetic-fixture",
])
def test_valid_citation_authority_without_optional_checker(catalogue, monkeypatch, url):
    monkeypatch.delitem(FormatChecker.checkers, "uri", raising=False)
    citation = catalogue[3]["citations"]["fixture-source"]
    citation["url"] = url
    citation["catalogue_number"] = None
    assert save_and_load(catalogue, allow_synthetic=True)[0]["citation"]["url"] == url


@pytest.mark.parametrize("authority", ["[1.2.3.4]", "[1::2::3]"])
def test_legacy_parser_cannot_admit_invalid_ipv6(catalogue, monkeypatch, authority):
    # Model supported parser versions that split bracketed hosts without checking IPs.
    monkeypatch.delitem(FormatChecker.checkers, "uri", raising=False)
    monkeypatch.setattr(
        engineering_databases, "urlsplit",
        lambda _url: SplitResult("https", authority, "/synthetic-fixture", "", ""),
    )
    citation = catalogue[3]["citations"]["fixture-source"]
    citation["url"] = "https://" + authority + "/synthetic-fixture"
    citation["catalogue_number"] = None
    with pytest.raises(CatalogueValidationError, match="authority"):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("fields", [("url", "catalogue_number"), ("page", "table")])
def test_citation_requires_address_and_locator(catalogue, fields):
    for field in fields:
        catalogue[3]["citations"]["fixture-source"][field] = None
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("mutation", ["wrong", "missing", "extra"])
def test_units_are_exact(catalogue, mutation):
    units = catalogue[2]["units"]
    field = next(iter(units))
    if mutation == "wrong":
        units[field] = "ft"
    elif mutation == "missing":
        del units[field]
    else:
        units["extra"] = "m"
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("mutation", ["duplicate", "unknown", "version", "database"])
def test_document_contract(catalogue, mutation):
    data = catalogue[2]
    if mutation == "duplicate":
        data["records"].append(copy.deepcopy(data["records"][0]))
    elif mutation == "unknown":
        data["records"][0]["unrecognised"] = 1
    elif mutation == "version":
        data["schema_version"] = 2
    else:
        data["database"] = "other"
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("value", [float("nan"), float("inf"), -1.0, True, "1.0"])
def test_numeric_values_are_finite_and_typed(catalogue, value):
    field = next(key for key, item in ROWS[catalogue[0]].items() if isinstance(item, float))
    catalogue[2]["records"][0][field] = value
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("status,source_class", [
    ("cited", "synthetic_fixture"), ("synthetic", "manufacturer_catalogue"),
])
def test_synthetic_status_cannot_be_disguised(catalogue, status, source_class):
    catalogue[2]["records"][0]["status"] = status
    catalogue[3]["citations"]["fixture-source"]["source_class"] = source_class
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue,changes", [
    ("line_pipe", {"wt_m": 0.2}),
    ("line_pipe", {"smts_mpa": 100.0}),
    ("flexible_pipe", {"id_m": 0.3}),
    ("structure_properties", {"dry_mass_kg_per_m": 11.0}),
    ("soil_stiffness", {"depth_bottom_m": -1.0}),
    ("soil_stiffness", {"depth_top_m": 2.0}),
    ("soil_stiffness", {"displacement_m": [0.0, 0.02, 0.01]}),
    ("soil_stiffness", {"resistance_n_per_m": [0.0, 10.0]}),
    ("soil_stiffness", {"resistance_n_per_m": [1.0, 10.0, 15.0]}),
    ("soil_stiffness", {"initial_secant_stiffness_n_per_m2": 500.0}),
    ("riser_coatings", {"kind": "unknown"}),
    ("riser_coatings", {"thickness_m": 0}),
    ("riser_coatings", {"density_kg_m3": 0}),
    ("riser_coatings", {"thermal_conductivity_w_m_k": 0}),
    ("riser_joints", {"kind": "unknown"}),
    ("riser_joints", {"material_grade": " "}),
    ("riser_joints", {"rotational_stiffness_nm_per_deg": 0}),
    ("riser_joints", {"angle_rating_deg": -1}),
    ("riser_joints", {"tension_rating_n": 0}),
    ("riser_joints", {"length_m": 0}),
    ("riser_joints", {"wall_m": 0}),
    ("riser_joints", {"od_top_m": 0.040}),
    ("riser_joints", {"od_base_m": 0.039}),
], indirect=["catalogue"])
def test_engineering_relationships(catalogue, changes):
    catalogue[2]["records"][0].update(changes)
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue,units", [
    ("riser_coatings", {
        "thickness_m": "m", "density_kg_m3": "kg/m3", "thermal_conductivity_w_m_k": "W/(m*K)",
        "drag_coefficient": "1", "added_mass_coefficient": "1",
    }),
    ("riser_joints", {
        "rotational_stiffness_nm_per_deg": "N*m/deg", "angle_rating_deg": "deg",
        "length_m": "m", "od_top_m": "m", "od_base_m": "m", "wall_m": "m", "tension_rating_n": "N",
    }),
], indirect=["catalogue"])
def test_component_units(catalogue, units):
    assert catalogue[2]["units"] == units


@pytest.mark.parametrize("catalogue,field", [
    (database, field) for database in ("riser_coatings", "riser_joints")
    for field in ROWS[database]
], indirect=["catalogue"])
def test_component_fields_are_required_even_when_nullable(catalogue, field):
    del catalogue[2]["records"][0][field]
    with pytest.raises(CatalogueValidationError, match="required"):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["riser_coatings"], indirect=True)
@pytest.mark.parametrize("field", ["drag_coefficient", "added_mass_coefficient"])
@pytest.mark.parametrize("locator", [
    "pages 1-2", "Re=10", "Re=20-10", "Re=10-10", "Re=0-10", "Re=10-1e999", "Re=1-2-3",
])
def test_either_coefficient_requires_a_reynolds_range(catalogue, field, locator):
    catalogue[2]["records"][0][field] = 0.0
    catalogue[3]["citations"]["fixture-source"]["page"] = locator
    with pytest.raises(CatalogueValidationError, match="Reynolds range"):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["riser_coatings"], indirect=True)
@pytest.mark.parametrize("kind", ["fbe", "three_layer_pp", "insulation", "strake", "fairing"])
@pytest.mark.parametrize("locator,text", [
    ("page", "p. 1, Re=1e3-2e4"), ("table", "T1, Reynolds range: 10 to 20"),
])
def test_coating_coefficients_and_locator(catalogue, kind, locator, text):
    row = catalogue[2]["records"][0]
    row.update(kind=kind, thermal_conductivity_w_m_k=0.5, drag_coefficient=0.0,
               added_mass_coefficient=1.0)
    catalogue[3]["citations"]["fixture-source"][locator] = text
    assert save_and_load(catalogue, allow_synthetic=True) == [
        {**row, "citation": {**CITATION, locator: text}}
    ]


@pytest.mark.parametrize("catalogue", ["riser_coatings"], indirect=True)
@pytest.mark.parametrize("field", ["drag_coefficient", "added_mass_coefficient"])
@pytest.mark.parametrize("value", [-1.0, float("-inf"), True, "1.0"])
def test_invalid_coefficient_with_valid_locator(catalogue, field, value):
    catalogue[2]["records"][0][field] = value
    catalogue[3]["citations"]["fixture-source"]["table"] = "T1, Re=10-20"
    with pytest.raises(CatalogueValidationError):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["riser_joints"], indirect=True)
@pytest.mark.parametrize("kind", ["flex_joint", "tapered_stress_joint", "keel_joint"])
def test_joint_ratings_and_positive_bore(catalogue, kind):
    row = catalogue[2]["records"][0]
    row.update(kind=kind, rotational_stiffness_nm_per_deg=10.0, angle_rating_deg=2.0,
               tension_rating_n=1000.0, wall_m=0.149)
    citation = catalogue[3]["citations"]["fixture-source"]
    citation["page"] = "fixture 1; " + JOINT_CONDITIONS
    assert save_and_load(catalogue, allow_synthetic=True) == [{**row, "citation": citation}]


@pytest.mark.parametrize("catalogue", ["riser_joints"], indirect=True)
@pytest.mark.parametrize("locator", [
    "fixture 1",
    "temperature_deg_c=20; tension_n=1000",
    "angle_deg=2; tension_n=1000",
    "angle_deg=2; temperature_deg_c=20",
    "angle_deg=0; temperature_deg_c=20; tension_n=1000",
    "angle_deg=-2; temperature_deg_c=20; tension_n=1000",
    "angle_deg=2; temperature_deg_c=20; tension_n=-1",
    "angle_deg=2; temperature_deg_c=nan; tension_n=1000",
    "angle_deg=2; temperature_deg_c=1e999; tension_n=1000",
    "angle_deg=2; temperature_deg_c=20; tension_n=1000invalid",
    "angle_deg=2; temperature_deg_c=20; tension_n=1000.0.0",
    "angle_deg=2; temperature_deg_c=20; tension_n=1000; angle_deg=3",
])
def test_joint_stiffness_requires_cited_conditions(catalogue, locator):
    catalogue[2]["records"][0]["rotational_stiffness_nm_per_deg"] = 10.0
    catalogue[3]["citations"]["fixture-source"]["page"] = locator
    with pytest.raises(CatalogueValidationError, match="secant stiffness"):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["riser_joints"], indirect=True)
@pytest.mark.parametrize("field", ["page", "table"])
@pytest.mark.parametrize("conditions", [
    JOINT_CONDITIONS,
    "angle_deg=+2e0, temperature_deg_c=-2.5e1, tension_n=0",
])
def test_joint_stiffness_accepts_cited_conditions(catalogue, field, conditions):
    catalogue[2]["records"][0]["rotational_stiffness_nm_per_deg"] = 10.0
    citation = catalogue[3]["citations"]["fixture-source"]
    citation[field] = "fixture 1; " + conditions
    assert save_and_load(catalogue, allow_synthetic=True)[0]["citation"] == citation


@pytest.mark.parametrize("catalogue", ["riser_joints"], indirect=True)
def test_joint_stiffness_conditions_share_one_locator(catalogue):
    catalogue[2]["records"][0]["rotational_stiffness_nm_per_deg"] = 10.0
    citation = catalogue[3]["citations"]["fixture-source"]
    citation["page"] = "fixture 1; angle_deg=2; temperature_deg_c=20"
    citation["table"] = "fixture table; tension_n=1000"
    with pytest.raises(CatalogueValidationError, match="secant stiffness"):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["structure_properties"], indirect=True)
@pytest.mark.parametrize("area,mass,accepted", [
    (0.01, 10.0, True),
    (0.01, 9.999991, True), (0.01, 10.000009, True),
    (0.01, 9.999989, False), (0.01, 10.000011, False),
    (1e-14, 1.0000009e-11, True), (1e-14, 1.0000011e-11, False),
])
def test_mass_consistency_precision_boundary(catalogue, area, mass, accepted):
    # Hand basis: 0.01 * 1000 = 10 kg/m; deviations are 9e-6 and 11e-6.
    # One ppm at 10 kg/m is 1e-5; the upper-side max-value correction is < 2e-11.
    # At small scale: 1e-14 * 1000 = 1e-11, so no absolute floor may admit 1.1 ppm.
    row = catalogue[2]["records"][0]
    row.update(area_m2=area, dry_mass_kg_per_m=mass)
    if accepted:
        assert save_and_load(catalogue, allow_synthetic=True)[0]["dry_mass_kg_per_m"] == mass
    else:
        with pytest.raises(CatalogueValidationError, match="dry mass"):
            save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["soil_stiffness"], indirect=True)
@pytest.mark.parametrize("stiffness,accepted", [
    (1000.0, True), (999.9991, True), (1000.0009, True),
    (999.9989, False), (1000.0011, False),
])
def test_secant_consistency_precision_boundary(catalogue, stiffness, accepted):
    # Hand basis: 10 N/m / 0.01 m = 1000 N/m^2; one ppm is 0.001 N/m^2.
    # Differences 0.0009 and 0.0011 bracket it; max-value correction is < 2e-9.
    catalogue[2]["records"][0]["initial_secant_stiffness_n_per_m2"] = stiffness
    if accepted:
        record = save_and_load(catalogue, allow_synthetic=True)[0]
        assert record["initial_secant_stiffness_n_per_m2"] == stiffness
    else:
        with pytest.raises(CatalogueValidationError, match="soil stiffness"):
            save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["flexible_pipe"], indirect=True)
@pytest.mark.parametrize("temperature,accepted", [
    (-273.151, False), (-273.15, False), (-273.149, True), (0.0, True),
])
def test_temperature_absolute_zero_boundary(catalogue, temperature, accepted):
    # SI Brochure, 9th ed., v4.01 (2026), section 2.3.1, "The kelvin".
    # Hand conversion T = t + 273.15 gives -0.001, 0, 0.001 and 273.15 K.
    # The catalogue contract requires T > 0; this does not qualify service use.
    catalogue[2]["records"][0]["temperature_deg_c"] = temperature
    if accepted:
        assert save_and_load(catalogue, allow_synthetic=True)[0]["temperature_deg_c"] == temperature
    else:
        with pytest.raises(CatalogueValidationError):
            save_and_load(catalogue, allow_synthetic=True)


def test_utf8_citation_text_is_preserved(catalogue):
    catalogue[3]["citations"]["fixture-source"]["title"] = "Invented \u03bc fixture"
    record = save_and_load(catalogue, allow_synthetic=True)[0]
    assert record["citation"]["title"] == "Invented \u03bc fixture"
    assert "\u03bc".encode("utf-8") in (catalogue[1] / "sources.yml").read_bytes()


@pytest.mark.parametrize("catalogue,field", [
    ("structure_properties", "area_m2"),
    ("soil_stiffness", "initial_secant_stiffness_n_per_m2"),
], indirect=["catalogue"])
def test_unrepresentable_derived_arithmetic_is_a_validation_error(catalogue, field):
    catalogue[2]["records"][0][field] = 10 ** 400
    with pytest.raises(CatalogueValidationError, match="engineering numeric"):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("filename", ["schema.json", "data.json", "sources.yml"])
def test_excessive_document_nesting_is_a_validation_error(catalogue, filename):
    save_and_load(catalogue, allow_synthetic=True)
    (catalogue[1] / filename).write_text(
        "[" * 2000 + "0" + "]" * 2000, encoding="utf-8", newline="\n"
    )
    with pytest.raises(CatalogueValidationError):
        load_database(catalogue[0], catalogue[1], allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["soil_stiffness"], indirect=True)
def test_zero_resistance_first_segment_is_rejected(catalogue):
    catalogue[2]["records"][0]["resistance_n_per_m"][1] = 0.0
    with pytest.raises(CatalogueValidationError, match="first segment"):
        save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["soil_stiffness"], indirect=True)
def test_equal_depth_bounds_represent_a_sampling_depth(catalogue):
    catalogue[2]["records"][0].update(depth_top_m=1.0, depth_bottom_m=1.0)
    record = save_and_load(catalogue, allow_synthetic=True)[0]
    assert record["depth_top_m"] == record["depth_bottom_m"] == 1.0


def test_unknown_database(tmp_path):
    with pytest.raises(CatalogueValidationError, match="database"):
        load_database("unknown", tmp_path)


def test_catalogue_arguments_require_a_name_path_and_boolean_flag():
    directory = DIRECTORIES["line_pipe"]
    for bad in (None, 1, float("nan"), " "):
        with pytest.raises(CatalogueValidationError, match="allow_synthetic"):
            load_database("line_pipe", directory, allow_synthetic=bad)
        with pytest.raises(CatalogueValidationError, match="directory"):
            load_database("line_pipe", bad)
        with pytest.raises(CatalogueValidationError, match="database"):
            load_database(bad, directory)


def test_missing_catalogue_files(tmp_path):
    with pytest.raises(CatalogueValidationError, match="cannot read"):
        load_line_pipe(tmp_path)


@pytest.mark.parametrize("filename,content", [
    ("data.json", "["), ("data.json", "null"), ("sources.yml", "["),
    ("sources.yml", "null"), ("schema.json", "{}"),
])
def test_malformed_documents(catalogue, filename, content):
    save_and_load(catalogue, allow_synthetic=True)
    (catalogue[1] / filename).write_text(content, encoding="utf-8", newline="\n")
    with pytest.raises(CatalogueValidationError):
        load_database(catalogue[0], catalogue[1], allow_synthetic=True)


@pytest.mark.parametrize("filename", ["data.json", "sources.yml"])
def test_duplicate_mapping_keys_are_rejected(catalogue, filename):
    _, directory, _, _ = catalogue
    save_and_load(catalogue, allow_synthetic=True)
    path = directory / filename
    if filename.endswith("json"):
        path.write_text(
            '{"schema_version": 1, "schema_version": 1}', encoding="utf-8", newline="\n"
        )
    else:
        path.write_text("schema_version: 1\nschema_version: 1\n", encoding="utf-8", newline="\n")
    with pytest.raises(CatalogueValidationError, match="duplicate"):
        load_database(catalogue[0], directory, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["line_pipe"], indirect=True)
@pytest.mark.parametrize("wrong_units", [{"od_m": "mm", "wt_m": "mm"}, {"mass_kg_per_m": "lb/ft"}])
def test_audit_pipe_units_independent_of_supplied_schema(catalogue, wrong_units):
    _, directory, data, _ = catalogue
    path = directory / "schema.json"
    schema = json.loads(path.read_text())
    data["units"].update(wrong_units)
    if "od_m" in wrong_units:
        data["records"][0].update(od_m=400, wt_m=20)
    schema["properties"]["units"]["const"] = data["units"]
    path.write_text(json.dumps(schema))
    with pytest.raises(CatalogueValidationError, match="units.*m, MPa and kg/m"):
        save_and_load(catalogue, allow_synthetic=True)


def _audit_copy(tmp_path, database):
    directory = tmp_path / database
    shutil.copytree(ROOT / "data" / database, directory)
    return directory, json.loads((directory / "data.json").read_text())


def test_audit_shared_loader_checks_safety_order(tmp_path):
    directory, data = _audit_copy(tmp_path, "on_bottom_stability")
    for row in data["records"]:
        if row["table"] == "3-5" and row["soil"] == "sand_rock":
            row["value"] = {"low": 1.1, "normal": 1.5, "high": 1.2}[row["safety_class"]]
    (directory / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="increase"):
        load_database("on_bottom_stability", directory)


@pytest.mark.parametrize("field", ["pressure", "length"])
def test_audit_lazy_wave_dimensions(tmp_path, field):
    directory, data = _audit_copy(tmp_path, "slwr_design_bases")
    row = next(r for r in data["records"] if r.get("lazy_wave"))
    if field == "pressure":
        assert row["internal_design_pressure_printed"] == "10ksi"
        assert row["internal_design_pressure_mpa"] == pytest.approx(68.94757)
        row["internal_design_pressure_mpa"] = 10
    else:
        row["lazy_wave"]["buoyant_section_length_m"] = 3200
    (directory / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match=field):
        engineering_databases.load_slwr_design_bases(directory)


def test_audit_vapour_pressure_rises_with_temperature(tmp_path):
    directory, data = _audit_copy(tmp_path, "seawater_properties")
    row = next(r for r in data["records"] if r["temperature_c"] == 20)
    assert row["vapour_pressure_mpa"] == pytest.approx(0.0022914)
    row["vapour_pressure_mpa"] /= 10
    (directory / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="vapour_pressure"):
        engineering_databases.load_seawater_properties(directory)


def test_audit_mixed_grid_citations(tmp_path):
    directory, data = _audit_copy(tmp_path, "f109_peak_load_coefficients")
    path = directory / "sources.yml"
    sources = yaml.safe_load(path.read_text())
    row = data["records"][1]
    original = sources["citations"][row["citation_id"]]
    sources["citations"]["second"] = {**original, "page": "second"}
    row["citation_id"] = "second"
    path.write_text(yaml.safe_dump(sources))
    (directory / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError, match="citation"):
        engineering_databases.load_f109_peak_load_coefficients(directory)


LINE_PIPE_RING = 3.14159265358979 * (0.4 - 0.02) * 0.02  # m2 for the fixture OD and wall


@pytest.mark.parametrize("catalogue", ["line_pipe"], indirect=True)
@pytest.mark.parametrize("density,ok", [(7750.5, True), (7949.5, True), (7700.0, False),
                                        (8000.0, False), (7850 / 1.48816394, False)])
def test_line_pipe_mass_must_match_steel_ring(catalogue, density, ok):
    """Printed kg/m against pi (D - t) t; a lb/ft value read as kg/m falls outside."""
    catalogue[2]["records"][0]["mass_kg_per_m"] = density * LINE_PIPE_RING
    if ok:
        assert save_and_load(catalogue, allow_synthetic=True)[0]["mass_kg_per_m"] > 0
    else:
        with pytest.raises(CatalogueValidationError, match="mass disagrees"):
            save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["line_pipe"], indirect=True)
def test_line_pipe_strengths_and_mass_may_be_empty(catalogue):
    catalogue[2]["records"][0].update(smys_mpa=None, smts_mpa=None, mass_kg_per_m=None)
    assert save_and_load(catalogue, allow_synthetic=True)[0]["smys_mpa"] is None


@pytest.mark.parametrize("catalogue", ["flexible_pipe"], indirect=True)
@pytest.mark.parametrize("density,ok", [(510.0, True), (7990.0, True), (490.0, False),
                                        (8100.0, False)])
def test_flexible_pipe_mass_must_fit_wall_annulus(catalogue, density, ok):
    area = 3.14159265358979 * (0.2**2 - 0.1**2) / 4
    catalogue[2]["records"][0]["dry_mass_kg_per_m"] = density * area
    if ok:
        assert save_and_load(catalogue, allow_synthetic=True)
    else:
        with pytest.raises(CatalogueValidationError, match="annulus"):
            save_and_load(catalogue, allow_synthetic=True)


@pytest.mark.parametrize("catalogue", ["riser_joints"], indirect=True)
def test_joint_geometry_may_be_empty_but_checks_wall_when_given(catalogue):
    row = catalogue[2]["records"][0]
    row.update(length_m=None, od_top_m=None, od_base_m=None, wall_m=None, material_grade=None)
    assert save_and_load(catalogue, allow_synthetic=True)[0]["wall_m"] is None
    row.update(od_base_m=0.3, wall_m=0.15)
    with pytest.raises(CatalogueValidationError, match="half the OD"):
        save_and_load(catalogue, allow_synthetic=True)
