"""Synthetic workbook, schema and pipe configuration regressions."""

import json
from pathlib import Path

import numpy as np
import pandas as pd
import pytest
from click.testing import CliRunner

from digitalmodel.data_systems.data import migration
from digitalmodel.data_systems.data.__main__ import cli
from digitalmodel.data_systems.data.catalog import (
    CatalogEntry, CatalogError, DataCatalog, SchemaValidationError, SchemaValidator,
)
from digitalmodel.data_systems.data_manager.configuration import ConfigurationManager


def workbook(folder, loads):
    folder.mkdir(parents=True, exist_ok=True)
    path = folder / "loads.xlsx"
    pd.DataFrame({"load": loads}).to_excel(path, sheet_name="Peak", index=False)
    return path


def test_rollback_scope(tmp_path, monkeypatch):
    a, b = tmp_path / "a", tmp_path / "b"
    workbook(a / "data", [100])
    monkeypatch.chdir(a)
    migration.convert_excel_to_parquet(Path("data"))
    target = Path("data/parquet/loads_Peak.parquet")
    (b / target).parent.mkdir(parents=True)
    (b / target).write_bytes(b"other")
    monkeypatch.chdir(b)
    migration.rollback_migration(a / target.parent / "migration_manifest.json")
    assert not (a / target).exists()
    assert (b / target).read_bytes() == b"other"


@pytest.mark.parametrize("partial", [False, True])
def test_rollback_after_retry(tmp_path, partial):
    workbook(tmp_path, [100])
    migration.convert_excel_to_parquet(tmp_path)
    manifest = tmp_path / "parquet/migration_manifest.json"
    original = manifest.read_bytes()
    if partial:
        workbook(tmp_path / "new", [200])
    retry = migration.convert_excel_to_parquet(tmp_path)
    assert retry.failed_conversions == 1
    migration.rollback_migration(manifest)
    assert not (manifest.parent / "loads_Peak.parquet").exists()
    assert manifest.read_bytes() == original
    if partial:
        new_output = manifest.parent / "new/loads_Peak.parquet"
        assert new_output.exists()
        migration.rollback_migration(retry.manifest_path)
        assert not new_output.exists()


def test_stale_rollback_leaves_identical_reconversion_owned_by_new_run(tmp_path):
    workbook(tmp_path, [100])
    first = migration.convert_excel_to_parquet(tmp_path)
    target = tmp_path / "parquet/loads_Peak.parquet"
    original = target.read_bytes()
    migration.rollback_migration(first.manifest_path)
    assert not target.exists()
    second = migration.convert_excel_to_parquet(tmp_path, update_catalog=True)
    assert target.read_bytes() == original
    result = CliRunner().invoke(cli, ["rollback", "-m", str(first.manifest_path)], input="y\n")
    assert result.exit_code == 0
    assert "still owned by this run" in result.output
    catalog = DataCatalog.load_catalog(tmp_path / "catalog.yml")
    assert catalog.load("loads_Peak").load.item() == 100
    migration.rollback_migration(second.manifest_path)
    assert not target.exists()


def test_rollback_preserves_identical_file_replaced_outside_migration(tmp_path):
    workbook(tmp_path, [100])
    report = migration.convert_excel_to_parquet(tmp_path)
    target = tmp_path / "parquet/loads_Peak.parquet"
    replacement = tmp_path / "copy.parquet"
    replacement.write_bytes(target.read_bytes())
    replacement.replace(target)
    migration.rollback_migration(report.manifest_path)
    assert target.exists()


def test_rollback_preserves_replaced_output(tmp_path):
    workbook(tmp_path, [100])
    migration.convert_excel_to_parquet(tmp_path)
    target = tmp_path / "parquet/loads_Peak.parquet"
    target.write_bytes(b"replacement")
    migration.rollback_migration(target.parent / "migration_manifest.json")
    assert target.read_bytes() == b"replacement"


def test_nested_workbooks(tmp_path):
    workbook(tmp_path / "a", [100])
    workbook(tmp_path / "b", [200])
    report = migration.convert_excel_to_parquet(tmp_path, update_catalog=True)
    assert report.successful_conversions == 2
    files = sorted(tmp_path.rglob("*.parquet"))
    assert [pd.read_parquet(p).load.item() for p in files] == [100, 200]
    assert len(DataCatalog.load_catalog(tmp_path / "catalog.yml").datasets) == 2


def test_nested_catalog_name_already_owned(tmp_path):
    workbook(tmp_path / "north", [200])
    (tmp_path / "existing.csv").write_text("load\n100\n")
    catalog = DataCatalog(tmp_path / "catalog.yml")
    name = "north/loads_Peak"
    for key in (name, name + "_2"):
        catalog.add_entry(CatalogEntry(key, "existing.csv", "csv", "1", "Original", tags=["held"]))
    catalog.save()
    report = migration.convert_excel_to_parquet(tmp_path, update_catalog=True)
    assert report.successful_conversions == 1
    updated = DataCatalog.load_catalog(tmp_path / "catalog.yml")
    for key, entry in catalog.datasets.items():
        assert updated.load(key).load.item() == 100
        assert updated.get_entry(key) == entry
    assert updated.load(name + "_3").load.item() == 200


@pytest.mark.parametrize("update_catalog", [True, False])
def test_rollback_reserves_catalog_path_before_any_sheet_write(tmp_path, update_catalog):
    source = tmp_path / "loads.xlsx"
    pd.DataFrame({"load": [100]}).to_excel(source, sheet_name="Peak_Wind", index=False)
    first = migration.convert_excel_to_parquet(tmp_path, update_catalog=True)
    path = tmp_path / "catalog.yml"
    name = "loads_Peak_Wind"
    original = DataCatalog.load_catalog(path)
    assert original.load(name).load.item() == 100
    migration.rollback_migration(first.manifest_path)
    source.rename(tmp_path / "loads.archived")

    with pd.ExcelWriter(tmp_path / "loads_Peak.xlsx") as writer:
        pd.DataFrame({"load": [200]}).to_excel(writer, sheet_name="Other", index=False)
        pd.DataFrame({"load": [200]}).to_excel(writer, sheet_name="Wind", index=False)
    retry = migration.convert_excel_to_parquet(tmp_path, update_catalog=update_catalog)
    with pytest.raises(CatalogError, match="not found"):
        original.load(name)
    assert retry.failed_conversions == 1
    assert "reserved" in retry.errors[0]["error"]
    assert not list(tmp_path.rglob("*.parquet"))
    assert DataCatalog.load_catalog(path).datasets == original.datasets

    alternate = migration.convert_excel_to_parquet(tmp_path, tmp_path / "new", update_catalog=True)
    assert alternate.successful_conversions == 1
    updated = DataCatalog.load_catalog(path)
    with pytest.raises(CatalogError, match="not found"):
        updated.load(name)
    assert updated.load(name + "_2").load.item() == 200


def test_failed_verification_cannot_populate_missing_catalog_file(tmp_path, monkeypatch):
    workbook(tmp_path, [200])
    path = tmp_path / "catalog.yml"
    catalog = DataCatalog(path)
    target = tmp_path / "parquet/loads_Peak.parquet"
    catalog.add_entry(CatalogEntry("old", str(target), "parquet", "1", "Original"))
    catalog.save()
    monkeypatch.setattr(migration, "validate_data_integrity", lambda *a, **kw: {"success": False})
    report = migration.convert_excel_to_parquet(tmp_path, update_catalog=True)
    assert report.failed_conversions == 1
    assert not target.exists()
    with pytest.raises(CatalogError, match="not found"):
        DataCatalog.load_catalog(path).load("old")


def test_destination_collision(tmp_path):
    source = workbook(tmp_path, [100])
    target = tmp_path / "loads_Peak.parquet"
    target.write_bytes(b"existing")
    with pytest.raises(FileExistsError):
        migration.ExcelToParquetConverter().convert_file(source, tmp_path)
    assert target.read_bytes() == b"existing"


def test_migrated_catalog_round_trip(tmp_path):
    workbook(tmp_path, [100])
    migration.convert_excel_to_parquet(tmp_path, update_catalog=True)
    catalog = DataCatalog.load_catalog(tmp_path / "catalog.yml")
    assert catalog.load("loads_Peak").load.item() == 100


@pytest.mark.parametrize("loads", [[10, 20, 300], [10, 29, 30], [30, 20, 10]])
def test_numeric_corruption(tmp_path, loads):
    source = workbook(tmp_path, [10, 20, 30])
    output = tmp_path / "loads.parquet"
    pd.DataFrame({"load": loads}).to_parquet(output, index=False)
    result = migration.validate_data_integrity(source, output)
    assert not result["success"]
    assert not result["numeric_stats"]["load"]["match"]


def test_cli_verification_failure(tmp_path, monkeypatch):
    workbook(tmp_path, [100])
    monkeypatch.setattr(pd, "read_parquet", lambda path: pd.DataFrame({"load": [100, 200]}))
    result = CliRunner().invoke(cli, ["convert", "--source", str(tmp_path), "--verify"], input="y\n")
    assert "Successful: 0" in result.output and "Failed: 1" in result.output
    assert result.exit_code == 1


def test_conversion_closes_workbooks_on_verification_failure(tmp_path, monkeypatch):
    workbook(tmp_path, [100])
    opened = set()

    class TrackedWorkbook(pd.ExcelFile):
        def __init__(self, *args, **kwargs):
            super().__init__(*args, **kwargs)
            opened.add(self)

        def close(self):
            super().close()
            opened.discard(self)

    monkeypatch.setattr(pd, "ExcelFile", TrackedWorkbook)
    monkeypatch.setattr(pd, "read_parquet", lambda path: pd.DataFrame({"load": [200]}))
    report = migration.convert_excel_to_parquet(tmp_path, verify=True)
    assert report.failed_conversions == 1
    assert not opened


def test_conversion_checks_sheet_indices_and_switches(tmp_path):
    source = workbook(tmp_path, [100])
    converter = migration.ExcelToParquetConverter()
    for bad in (False, np.bool_(True), np.ma.masked, np.nan, np.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2025-01-01"), 1j, " "):
        with pytest.raises((TypeError, ValueError), match="sheet_name"):
            converter.convert_file(source, tmp_path, sheet_name=[bad])
    for option in ("verify", "update_catalog"):
        with pytest.raises(TypeError, match=option):
            migration.convert_excel_to_parquet(tmp_path, **{option: "false"})
    output, = converter.convert_file(source, tmp_path, sheet_name=np.int32(0))
    assert pd.read_parquet(output).load.item() == 100


@pytest.mark.parametrize("bad", [-2, float("nan"), float("inf")])
def test_every_measurement(tmp_path, bad):
    schema = {"type": "object", "properties": {"wall": {"type": "number", "exclusiveMinimum": 0}}}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    with pytest.raises(SchemaValidationError):
        SchemaValidator(tmp_path, strict=True).validate(pd.DataFrame({"wall": [10, bad]}), "wall.json")


def test_nullable_csv_cell(tmp_path):
    schema = {"type": "object", "properties": {
        "id": {"type": "integer"}, "wall": {"type": ["number", "null"]},
    }}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    (tmp_path / "wall.csv").write_text("id,wall\n1,10\n2,\n")
    catalog = DataCatalog(tmp_path / "catalog.yml", schema_dir=tmp_path)
    catalog.add_entry(CatalogEntry("wall", "wall.csv", "csv", "1", "Wall", schema="wall.json"))
    rows = catalog.load("wall", validate=True)
    assert rows.wall.iloc[0] == 10 and pd.isna(rows.wall.iloc[1])


def test_header_only_csv_requires_columns_even_without_rows(tmp_path):
    schema = {"type": "object", "properties": {"name": {"type": "string"},
              "wall": {"type": "number"}}, "required": ["wall"]}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    (tmp_path / "wall.csv").write_text("name\n")
    empty = pd.read_csv(tmp_path / "wall.csv")
    strict = SchemaValidator(tmp_path, strict=True)
    with pytest.raises(SchemaValidationError, match="wall"):
        strict.validate(empty, "wall.json")
    with pytest.warns(UserWarning, match="wall"):
        assert not SchemaValidator(tmp_path).validate(empty, "wall.json")
    with pytest.raises(SchemaValidationError, match="measurement"):
        strict.validate(pd.DataFrame(columns=["name", "wall"]), "wall.json")
    with pytest.raises(SchemaValidationError):
        strict.validate(pd.DataFrame({"wall": [np.nan, np.nan]}), "wall.json")
    assert strict.validate(pd.DataFrame({"wall": [np.int32(10)]}), "wall.json")


@pytest.mark.parametrize("wall", [
    {"allOf": [{"type": "number"}, {"exclusiveMinimum": 0}]},
    {"allOf": [{"$ref": "#/$defs/count"}, {"minimum": 1}]},
    {"allOf": [False]},
])
def test_header_only_composed_property(tmp_path, wall):
    schema = {"type": "object", "required": ["name", "wall"],
              "$defs": {"count": {"type": "integer"}},
              "properties": {"name": {"type": "string"}, "wall": wall}}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    path = tmp_path / "wall.csv"
    path.write_text("name,wall\n")
    strict = SchemaValidator(tmp_path, strict=True)
    catalog = DataCatalog(tmp_path / "catalog.yml", schema_dir=tmp_path)
    catalog.add_entry(CatalogEntry("wall", "wall.csv", "csv", "1", "Wall", schema="wall.json"))
    with pytest.raises(SchemaValidationError, match="header"):
        strict.validate(pd.read_csv(path), "wall.json")
    with pytest.warns(UserWarning, match="header"), pytest.raises(SchemaValidationError):
        catalog.load("wall", validate=True)

    schema["required"] = ["name"]
    (tmp_path / "optional.json").write_text(json.dumps(schema))
    if wall["allOf"] == [False]:
        with pytest.raises(SchemaValidationError):
            strict.validate(pd.read_csv(path), "optional.json")
        return
    assert strict.validate(pd.read_csv(path), "optional.json")
    with pytest.raises(SchemaValidationError):
        strict.validate(pd.DataFrame({"name": ["A"], "wall": [np.nan]}), "wall.json")
    assert strict.validate(pd.DataFrame({"name": ["A"], "wall": [np.int32(1)]}), "wall.json")


@pytest.mark.parametrize("keyword", ["anyOf", "oneOf"])
def test_composed_nullable_header_allows_missing_values(tmp_path, keyword):
    wall = {keyword: [{"type": "number"}, {"type": "null"}]}
    schema = {"required": ["wall"], "properties": {"wall": {"allOf": [wall]}}}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    strict = SchemaValidator(tmp_path, strict=True)
    assert strict.validate(pd.DataFrame(columns=["wall"]), "wall.json")
    assert strict.validate(pd.DataFrame({"wall": [None]}), "wall.json")


@pytest.mark.parametrize("contract", [
    {"allOf": [{"required": ["wall"]}]},
    {"$defs": {"fields": {"required": ["wall"]}}, "$ref": "#/$defs/fields"},
])
def test_header_only_composed_requirements(tmp_path, contract):
    schema = {"type": "object", "properties": {
        "name": {"type": "string"}, "wall": {"type": "number"},
    }, **contract}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    path = tmp_path / "wall.csv"
    path.write_text("name\n")
    strict = SchemaValidator(tmp_path, strict=True)
    with pytest.raises(SchemaValidationError, match="wall"):
        strict.validate(pd.read_csv(path), "wall.json")
    catalog = DataCatalog(tmp_path / "catalog.yml", schema_dir=tmp_path)
    catalog.add_entry(CatalogEntry("wall", "wall.csv", "csv", "1", "Wall", schema="wall.json"))
    with pytest.warns(UserWarning, match="wall"), pytest.raises(SchemaValidationError):
        catalog.load("wall", validate=True)
    path.write_text("name,wall\n")
    with pytest.raises(SchemaValidationError, match="measurement"):
        strict.validate(pd.read_csv(path), "wall.json")
    with pytest.warns(UserWarning, match="measurement"), pytest.raises(SchemaValidationError):
        catalog.load("wall", validate=True)
    path.write_text("name,wall\nA,10\n")
    assert catalog.load("wall", validate=True).wall.item() == 10


@pytest.mark.parametrize("keyword,invalid", [
    ("anyOf", "name"), ("oneOf", "name"), ("oneOf", "name,wall_mm,wall_in"),
])
@pytest.mark.parametrize("nested", [False, True])
def test_header_only_alternative_requirements(tmp_path, keyword, invalid, nested):
    number = {"type": "number"}
    alternatives = {keyword: [{"required": ["wall_mm"]}, {"required": ["wall_in"]}]}
    if nested:
        alternatives = {"$defs": {"wall": alternatives}, "allOf": [{"$ref": "#/$defs/wall"}]}
    schema = {"type": "object", "properties": {
        "name": {"type": "string"}, "wall_mm": number, "wall_in": number,
    }, **alternatives}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    path = tmp_path / "wall.csv"
    strict = SchemaValidator(tmp_path, strict=True)
    catalog = DataCatalog(tmp_path / "catalog.yml", schema_dir=tmp_path)
    catalog.add_entry(CatalogEntry("wall", "wall.csv", "csv", "1", "Wall", schema="wall.json"))

    valid = ["name,wall_mm", "name,wall_in"]
    if keyword == "anyOf":
        valid.append("name,wall_mm,wall_in")
    for header in valid:
        path.write_text(header + "\n")
        with pytest.raises(SchemaValidationError, match="measurement"):
            strict.validate(pd.read_csv(path), "wall.json")
        with pytest.warns(UserWarning, match="measurement"), pytest.raises(SchemaValidationError):
            catalog.load("wall", validate=True)
        path.write_text(header + "\nA" + ",10" * header.count(",") + "\n")
        assert len(catalog.load("wall", validate=True)) == 1

    path.write_text(invalid + "\n")
    with pytest.raises(SchemaValidationError, match=keyword):
        strict.validate(pd.read_csv(path), "wall.json")
    with pytest.warns(UserWarning, match=keyword), pytest.raises(SchemaValidationError):
        catalog.load("wall", validate=True)


@pytest.mark.parametrize("ban", [
    {"properties": {"wall_in": False}},
    {"patternProperties": {"_in$": False}},
    {"$defs": {"forbidden": False}, "properties": {"wall_in": {"$ref": "#/$defs/forbidden"}}},
    {"$defs": {"metric": {"properties": {"wall_in": False}}},
     "allOf": [{"$ref": "#/$defs/metric"}]},
])
def test_header_only_forbidden_column(tmp_path, ban):
    fields = {"name": {"type": "string"}, "wall_mm": {"type": "number"}}
    schema = {"type": "object", "required": list(fields), "additionalProperties": False, **ban}
    schema["properties"] = {**fields, "wall_in": True, **ban.get("properties", {})}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    path = tmp_path / "wall.csv"
    strict = SchemaValidator(tmp_path, strict=True)
    catalog = DataCatalog(tmp_path / "catalog.yml", schema_dir=tmp_path)
    catalog.add_entry(CatalogEntry("wall", "wall.csv", "csv", "1", "Wall", schema="wall.json"))
    path.write_text("name,wall_mm\n")
    with pytest.raises(SchemaValidationError, match="measurement"):
        strict.validate(pd.read_csv(path), "wall.json")
    path.write_text("name,wall_mm\nA,10\n")
    assert strict.validate(pd.read_csv(path), "wall.json")
    for row in ("", "A,10,2\n"):
        path.write_text("name,wall_mm,wall_in\n" + row)
        with pytest.raises(SchemaValidationError):
            strict.validate(pd.read_csv(path), "wall.json")
        with pytest.warns(UserWarning), pytest.raises(SchemaValidationError):
            catalog.load("wall", validate=True)


def test_empty_frame_requires_a_measurement_even_when_both_alternatives_match(tmp_path):
    columns = ["wall_mm", "wall_in"]
    schema = {"anyOf": [
        {"properties": {name: {"type": "number"}}, "required": [name]} for name in columns
    ]}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    strict = SchemaValidator(tmp_path, strict=True)
    with pytest.raises(SchemaValidationError, match="measurement"):
        strict.validate(pd.DataFrame(columns=columns), "wall.json")
    assert strict.validate(pd.DataFrame({"wall_mm": [np.int32(10)]}), "wall.json")


def test_empty_frame_distinguishes_optional_and_required_measurements(tmp_path):
    schema = {"type": "object", "properties": {
        "name": {"type": "string"}, "wall": {"$ref": "#/$defs/count"},
    }, "$defs": {"count": {"type": "integer"}}, "required": ["name"]}
    (tmp_path / "optional.json").write_text(json.dumps(schema))
    strict = SchemaValidator(tmp_path, strict=True)
    header = pd.DataFrame(columns=["name", "wall"])
    assert strict.validate(header, "optional.json")
    with pytest.raises(SchemaValidationError, match="name"):
        strict.validate(header[["wall"]], "optional.json")

    schema["required"].append("wall")
    (tmp_path / "required.json").write_text(json.dumps(schema))
    with pytest.raises(SchemaValidationError, match="measurement"):
        strict.validate(header, "required.json")
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2025-01-01"), 1j, "garbage"):
        with pytest.raises(SchemaValidationError):
            strict.validate(pd.DataFrame({"name": ["A"], "wall": [bad]}), "required.json")
    assert strict.validate(pd.DataFrame({"name": ["A"], "wall": [np.int32(10)]}), "required.json")


def test_alternatives_require_records_and_a_schema_name(tmp_path):
    # The required keyword alone has no effect on non-object instances.
    schema = {"anyOf": [{"required": ["wall_mm"]}, {"required": ["wall_in"]}]}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    strict = SchemaValidator(tmp_path, strict=True)
    for bad in (None, True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(1, "s"),
                np.datetime64("2025-01-01"), 1j, " "):
        with pytest.raises(SchemaValidationError, match="object"):
            strict.validate(bad, "wall.json")
        with pytest.raises(ValueError, match="schema_name"):
            strict.validate({"wall_mm": np.int32(10)}, bad)


def test_json_record_array_keeps_its_array_schema(tmp_path):
    schema = {"type": "array", "items": {"type": "object", "required": ["wall"]}}
    (tmp_path / "rows.json").write_text(json.dumps(schema))
    strict = SchemaValidator(tmp_path, strict=True)
    assert strict.validate([{"wall": np.int32(10)}], "rows.json")
    with pytest.raises(SchemaValidationError):
        strict.validate([{"wall": 10}, {}], "rows.json")


@pytest.mark.parametrize("keyword", ["additionalProperties", "unevaluatedProperties"])
def test_header_checks_names_without_inventing_extra_cells(tmp_path, keyword):
    schema = {"type": "object", "required": ["wall"], keyword: {"type": "number"}}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    strict = SchemaValidator(tmp_path, strict=True)
    with pytest.raises(SchemaValidationError, match="measurement"):
        strict.validate(pd.DataFrame(columns=["wall"]), "wall.json")
    assert strict.validate(pd.DataFrame({"wall": [np.int32(10)]}), "wall.json")
    with pytest.raises(SchemaValidationError):
        strict.validate(pd.DataFrame({"wall": ["bad"]}), "wall.json")
    schema[keyword] = False
    (tmp_path / "closed.json").write_text(json.dumps(schema))
    with pytest.raises(SchemaValidationError):
        strict.validate(pd.DataFrame(columns=["wall"]), "closed.json")


@pytest.mark.parametrize("value", [1+2j, np.timedelta64(1, "s")])
def test_numeric_schema_requires_real_measurements(tmp_path, value):
    schema = {"type": "object", "properties": {"wall": {"type": "number"}}}
    (tmp_path / "wall.json").write_text(json.dumps(schema))
    with pytest.raises(SchemaValidationError):
        SchemaValidator(tmp_path, strict=True).validate({"wall": value}, "wall.json")


def test_missing_schema(tmp_path):
    (tmp_path / "wall.csv").write_text("wall\n-2\n")
    catalog = DataCatalog(tmp_path / "catalog.yml")
    catalog.add_entry(CatalogEntry("wall", "wall.csv", "csv", "1", "Wall", schema="wall.json"))
    with pytest.raises(CatalogError):
        catalog.load("wall", validate=True)


@pytest.fixture
def pipe():
    manager = ConfigurationManager()
    manager.config = {
        "geometry": dict(NominalOD=20, DesignWT=1, CorrosionAllowance=0.125),
        "material": dict(E=30e6, SMYS=65000, SMUS=75000),
        "designFactors": {},
    }
    return manager


def test_geometry_allowance(pipe):
    pipe.update_geometry_properties()
    inputs = pipe.get_analysis_input_data()
    assert inputs["t"] - inputs["CorrosionAllowance"] == 0.875
    pipe.config["nominalWTAPISTD2RDMethod1"] = {"data": [{"CorrosionAllowance": 0}]}
    assert pipe.get_analysis_input_data()["CorrosionAllowance"] == 0


@pytest.mark.parametrize("wall", [-0.5, 10, float("nan"), True])
def test_invalid_wall(pipe, wall):
    pipe.config["geometry"]["DesignWT"] = wall
    assert pipe.validate_configuration()
    with pytest.raises(ValueError):
        pipe.update_geometry_properties()


@pytest.mark.parametrize("field,value", [("E", float("nan")), ("SMYS", "65ksi"), ("SMUS", True)])
def test_invalid_material(pipe, field, value):
    pipe.update_geometry_properties()
    pipe.config["material"][field] = value
    assert pipe.validate_configuration()
    with pytest.raises(ValueError):
        pipe.get_analysis_input_data()
