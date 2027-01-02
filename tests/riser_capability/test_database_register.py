"""Independent counts, integrity failures and reproducibility for #3954."""
import csv
import datetime
import importlib.util
import json
import shutil
import sys
from pathlib import Path

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = "scripts/riser_capability/build_database_register.py"
OUTPUTS = [f"docs/domains/risers/riser-input-database-register.{ext}" for ext in ("md", "json")]


@pytest.fixture(scope="module")
def builder():
    assert (ROOT / SCRIPT).is_file(), "database register builder is missing"
    spec = importlib.util.spec_from_file_location("database_register", ROOT / SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture
def inputs(builder, tmp_path):
    paths = {entry[1] for entry in builder.INPUTS}
    paths.update(f"{builder.FATIGUE_ROOT}/{name}.py" for name in builder.FATIGUE_SOURCES)
    paths.update({"data/riser_capability/riser_types.yml", "data/rao_database.manifest.json"})
    for path in list(paths):
        if path.endswith("/data.json"):
            paths.update(str(Path(path).with_name(name)) for name in ("schema.json", "sources.yml"))
    for path in paths:
        target = tmp_path / path
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / path, target)
    for entry in builder.LIBRARIES:
        shutil.copytree(ROOT / entry[1], tmp_path / entry[1])
    return tmp_path


def test_yaml_counts_follow_edits_to_the_same_file(builder, tmp_path):
    path = tmp_path / "fleet.yml"
    for count in (1, 2):
        path.write_text("rigs:\n" + "  - {}\n" * count, encoding="utf-8")
        assert builder.count_input(tmp_path, path.name, "rigs")[0] == count


def test_counts_and_provenance_match_independent_sources(builder):
    rows = builder.build_register()["rows"]
    by_path = {r["path"]: r for r in rows if r["path"]}
    for name in ("riser_buoyancy", "riser_coatings", "riser_joints", "riser_tensioners"):
        path = f"data/{name}/data.json"
        assert by_path[path]["count"] == len(json.loads((ROOT / path).read_text())["records"]) == 0
        assert by_path[path]["status"] == "empty"
    for name, expected in [("riser_stackup", 84), ("config_catalog", 42), ("rig_riser_interface", 10)]:
        path = f"data/riser_database/{name}.csv"
        with (ROOT / path).open(newline="", encoding="utf-8") as stream:
            assert by_path[path]["count"] == len(list(csv.DictReader(stream))) == expected
    path = "data/drilling_rigs/udw_rig_fleet_external.yml"
    fleet = yaml.safe_load((ROOT / path).read_text())
    assert {r["unit"]: r["count"] for r in rows if r["path"] == path} == {
        "rigs": len(fleet["rigs"]), "contracts": len(fleet["contracts"])} == {"rigs": 9, "contracts": 18}
    path = "data/vessels/processed/drillship_basis.json"
    basis = json.loads((ROOT / path).read_text())
    assert by_path[path]["count"] == len(basis["dimensions_m"]) == basis["row_count"] == 50
    original_paths = {entry[1] for entry in builder.INPUTS}
    # The legacy FATG module docstring names no standard; the register reports that absence.
    assert by_path["src/digitalmodel/fatigue/fatg.py"]["provenance"] == "none"
    assert all(r["provenance"] != "none" for r in rows
               if r["path"] in original_paths and r["path"] != "src/digitalmodel/fatigue/fatg.py")
    path = "data/pipeline_weight_coats/data.json"
    assert by_path[path]["count"] == len(json.loads((ROOT / path).read_text())["records"]) == 2
    assert by_path[path]["status"] == "seeded"
    # 22 since #5446 (PRO-118): AWS C1 (category C') has no catalogue record and was removed.
    assert by_path["data/fatigue/sn_curves.yaml"]["count"] == 22
    assert by_path["data/geotechnical/geotech_database.yaml"]["count"] == 60


def test_paths_inventory_absences_and_deferred_scope(builder):
    register = builder.build_register()
    rows = register["rows"]
    inventory = yaml.safe_load((ROOT / "data/riser_capability/riser_types.yml").read_text())
    for row in rows:
        if row["path"]:
            assert (ROOT / row["path"]).is_dir() if row["path"] == "config/pipe/" else (ROOT / row["path"]).is_file()
            assert row["format"] and row["unit"]
    for database in inventory["databases"]:
        assert sum(r["path"] == database["path"] for r in rows) == 1
    absent = [r for r in rows if r["status"] == "absent"]
    assert {r["category"] for r in absent} == {r["category"] for r in inventory["absent_database_categories"]}
    assert all(r["path"] is None and r["count"] is None for r in absent)
    assert {r["issue"] for r in absent} == {r["issue"] for r in inventory["absent_database_categories"]}
    assert register["not_yet_counted"] == []
    text = builder.render(register)[OUTPUTS[0]].decode()
    assert "## Uncounted catalogues\n\nNone." in text
    assert text.index("Table 2.") > text.rindex("| absent |")
    assert "## Reproduce" in text and "## Run-it-yourself prompt" in text


def test_catalogue_population_and_missing_provenance(builder, inputs):
    path = "data/line_pipe/data.json"
    assert next(r for r in builder.build_register(inputs)["rows"] if r["path"] == path)["status"] == "empty"
    target = inputs / path
    data = json.loads(target.read_text())
    data["records"] = [{"status": "synthetic", "citation_id": "fixture"}]
    target.write_text(json.dumps(data))
    # A records row's citation_id must resolve in sources.yml (#7305).
    sources_path = inputs / "data/line_pipe/sources.yml"
    sources = yaml.safe_load(sources_path.read_text(encoding="utf-8"))
    sources["citations"] = {"fixture": {"title": "test fixture"}}
    sources_path.write_text(yaml.safe_dump(sources), encoding="utf-8")
    assert next(r for r in builder.build_register(inputs)["rows"] if r["path"] == path)["status"] == "seeded"
    data["records"].append({"status": "cited", "citation_id": "fixture"})
    target.write_text(json.dumps(data))
    assert next(r for r in builder.build_register(inputs)["rows"] if r["path"] == path)["status"] == "populated"
    target = inputs / "data/riser_database/config_catalog.csv"
    target.write_text("unattributed\nvalue\n")
    assert next(r for r in builder.build_register(inputs)["rows"] if r["path"] == target.relative_to(inputs).as_posix())["provenance"] == "none"


@pytest.mark.parametrize("mutation", ["declaration", "length", "width"])
def test_drillship_mutations_fail_with_filename(builder, inputs, mutation):
    path = inputs / "data/vessels/processed/drillship_basis.json"
    data = json.loads(path.read_text())
    if mutation == "declaration":
        data["row_count"] = 49
    elif mutation == "length":
        data["dimensions_m"].pop()
    else:
        data["dimensions_m"][0].pop()
    path.write_text(json.dumps(data))
    with pytest.raises(ValueError, match=r"drillship_basis.json.*(49.*50|50.*49|2.*3)"):
        builder.build_register(inputs)


@pytest.mark.parametrize("field,value", [("database_sha256", "0" * 64), ("database_bytes", 1)])
def test_rao_integrity_failure_never_replaces_outputs(builder, inputs, field, value):
    assert builder.main([], inputs) == 0
    before = {p: (inputs / p).read_bytes() for p in OUTPUTS}
    path = inputs / "data/rao_database.manifest.json"
    data = json.loads(path.read_text())
    data[field] = value
    path.write_text(json.dumps(data))
    with pytest.raises(ValueError, match=r"rao_database.parquet.*" + field):
        builder.main([], inputs)
    assert before == {p: (inputs / p).read_bytes() for p in OUTPUTS}


@pytest.mark.parametrize("escape", [False, True])
def test_missing_and_escaping_input_fail(builder, inputs, tmp_path, escape):
    target = inputs / "data/riser_database/config_catalog.csv"
    target.unlink()
    if escape:
        target.symlink_to(tmp_path.parent / "outside-register-input.csv")
    with pytest.raises(ValueError, match="config_catalog.csv"):
        builder.build_register(inputs)


@pytest.mark.parametrize("path,key", [("data/line_pipe/data.json", "records"),
    ("data/drilling_rigs/udw_rig_fleet_external.yml", "rigs"),
    ("data/vessels/processed/drillship_basis.json", "dimensions_m")])
def test_array_layout_cannot_silently_become_a_mapping(builder, inputs, path, key):
    target = inputs / path
    data = yaml.safe_load(target.read_text())
    data[key] = {}
    target.write_text(json.dumps(data))
    with pytest.raises(ValueError, match=key + ".*array"):
        builder.build_register(inputs)


@pytest.mark.parametrize("remaining", [6, 0])
def test_blank_csv_line_cannot_replace_a_record(builder, inputs, remaining):
    relative = "data/vessels/processed/metocean_criteria.csv"
    path = inputs / relative
    assert builder.main([], inputs) == 0
    lines = path.read_text().splitlines()
    path.write_text("\n".join(lines[:remaining + 1]) + "\n\n")
    assert builder.main(["--check"], inputs) == 1
    count, _, status = builder.count_input(inputs, relative, "")
    assert count == remaining
    assert status == ("populated" if remaining else "empty")


def test_empty_fields_cannot_replace_the_seventh_csv_record(builder, inputs):
    relative = "data/vessels/processed/metocean_criteria.csv"
    path = inputs / relative
    # The middle column is entirely empty. The quoted newline belongs to one record.
    six = 'name,unit,note\na,,\nb,,\nc,,\nd,,\n,,0\n,,"two\nlines"\n'
    path.write_text(six + "g,,\n", encoding="utf-8")
    assert builder.main([], inputs) == 0
    path.write_text(six + ",,\n", encoding="utf-8")
    assert builder.main(["--check"], inputs) == 1
    assert builder.count_input(inputs, relative, "") == (6, "none", "populated")


@pytest.mark.parametrize("blank", [",,", '"","",""', "  ,\t, ", " \t", '" \n ",,'])
def test_blank_fields_leave_csv_catalogue_empty(builder, tmp_path, blank):
    path = tmp_path / "catalogue.csv"
    path.write_text(f"name,unit,note\n{blank}\n", encoding="utf-8")
    assert builder.count_input(tmp_path, path.name, "") == (0, "none", "empty")


@pytest.mark.parametrize("link", ["symlink_to", "hardlink_to"])
def test_register_output_cannot_overwrite_input(builder, inputs, link):
    source = inputs / "data/riser_database/config_catalog.csv"
    before = source.read_bytes()
    output = inputs / OUTPUTS[1]
    output.parent.mkdir(parents=True, exist_ok=True)
    getattr(output, link)(source)
    with pytest.raises(ValueError, match="link"):
        builder.main([], inputs)
    assert source.read_bytes() == before
    assert not (inputs / OUTPUTS[0]).exists()


def test_output_path_cannot_escape_repository(builder, inputs):
    folder = inputs / Path(OUTPUTS[0]).parent
    folder.parent.mkdir(parents=True, exist_ok=True)
    outside = inputs.parent / "outside-register-output"
    outside.mkdir()
    folder.symlink_to(outside, target_is_directory=True)
    with pytest.raises(ValueError, match="outside the repository"):
        builder.main([], inputs)
    assert not list(outside.iterdir())


@pytest.mark.parametrize("tampered", OUTPUTS)
def test_deterministic_generation_and_read_only_check(builder, inputs, tampered):
    assert builder.main([], inputs) == 0
    before = {p: (inputs / p).read_bytes() for p in OUTPUTS}
    assert builder.main([], inputs) == 0
    assert before == {p: (inputs / p).read_bytes() for p in OUTPUTS}
    assert builder.main(["--check"], inputs) == 0
    assert before == builder.render(builder.build_register())
    (inputs / tampered).write_bytes(b"drift\n")
    assert builder.main(["--check"], inputs) == 1
    assert (inputs / tampered).read_bytes() == b"drift\n"
    (inputs / tampered).unlink()
    assert builder.main(["--check"], inputs) == 1
    assert not (inputs / tampered).exists()
    assert builder.main(["--check"]) == 0


def test_all_register_dependencies_select_subsea(builder, monkeypatch):
    spec = importlib.util.spec_from_file_location("detect_touched_domains", ROOT / "scripts/ci/detect_touched_domains.py")
    detector = importlib.util.module_from_spec(spec)
    monkeypatch.setitem(sys.modules, spec.name, detector)
    spec.loader.exec_module(detector)
    domains = detector.parse_domains(ROOT / "tests/DOMAINS.md")
    paths = {entry[1] for entry in builder.INPUTS} | set(OUTPUTS) | {SCRIPT,
        "tests/riser_capability/test_database_register.py", "data/riser_capability/riser_types.yml",
        "data/rao_database.manifest.json", "scripts/riser_capability/build_riser_inventory.py"}
    libraries = [entry[1] for entry in builder.LIBRARIES]
    paths.update(f"{builder.FATIGUE_ROOT}/{name}.py" for name in builder.FATIGUE_SOURCES)
    paths.update(libraries)
    paths.update(p.relative_to(ROOT).as_posix() for root in libraries for p in (ROOT / root).iterdir())
    paths.update(builder.VESSEL_METADATA)
    for path in list(paths):
        if path.endswith("/data.json"):
            paths.update(Path(path).with_name(n).as_posix() for n in ("schema.json", "sources.yml"))
    routes = detector.load_src_routes()
    assert routes
    for path in paths:
        assert "subsea" in {d.name for d in detector.touched_domains([path], domains, src_routes=routes)}, path


LIBRARIES = ("docs/domains/orcaflex/library/line_types/", "docs/domains/orcaflex/library/buoy_types/")


def test_real_libraries_match_independent_enumeration(builder):
    rows = builder.build_register()["rows"]
    for folder in LIBRARIES:
        expected = sorted(p.relative_to(ROOT).as_posix() for p in (ROOT / folder).iterdir())
        actual = [r for r in rows if r["path"] and r["path"].startswith(folder)]
        assert [r["path"] for r in actual] == expected
        assert sum(r["count"] for r in actual) == len(expected) > 0
        assert all(r["format"] == "yml" and r["unit"] == "type-definition files"
                   and r["status"] == "populated" and r["provenance"] == "none" for r in actual)
        assert all(sum(r["path"] == path for r in rows) == 1 for path in expected)


@pytest.fixture
def tiny_libraries(inputs):
    for folder in LIBRARIES:
        # Remove only copied fixture members, never repository inputs.
        for path in (inputs / folder).iterdir():
            path.unlink()
        for name in ("z.yml", "a.yml"):
            (inputs / folder / name).write_text("# Category: generic\n# Description: example\nOD: 1\n")
    return inputs


@pytest.mark.parametrize("label,expected", [
    ("# Source: generic reference", "source"), ("citation_id: example", "citation_id"),
    ("  provenance: example", "provenance"), ("'sources': [example]", "sources"),
    ("# CITATIONS: generic reference", "citations"), ("# Category: source", "none"),
    ("# Generated: today", "none"), ("Description: source: example", "none"),
])
def test_tiny_libraries_are_sorted_and_detect_only_named_provenance(builder, tiny_libraries, label, expected):
    for folder in LIBRARIES:
        (tiny_libraries / folder / "z.yml").write_text(label + "\nOD: 1\n")
    register = builder.build_register(tiny_libraries)
    for folder in LIBRARIES:
        rows = [r for r in register["rows"] if r["path"] and r["path"].startswith(folder)]
        assert [r["path"] for r in rows] == [folder + "a.yml", folder + "z.yml"]
        assert [r["provenance"] for r in rows] == ["none", expected]
        assert all(r["count"] == 1 and r["unit"] == "type-definition files"
                   and r["format"] == "yml" and r["status"] == "populated" for r in rows)
    encoded = builder.render(register)
    assert encoded == builder.render(builder.build_register(tiny_libraries))
    assert "OD: 1" not in encoded[OUTPUTS[0]].decode()


@pytest.mark.parametrize("folder", LIBRARIES)
@pytest.mark.parametrize("defect", ["missing", "empty", "extension", "nested", "member_escape", "root_escape"])
def test_bad_libraries_fail_before_replacing_outputs(builder, tiny_libraries, tmp_path, folder, defect):
    assert builder.main([], tiny_libraries) == 0
    before = {p: (tiny_libraries / p).read_bytes() for p in OUTPUTS}
    library = tiny_libraries / folder
    expected_path = folder.rstrip("/")
    if defect in {"missing", "empty", "root_escape"}:
        for path in library.iterdir():
            path.unlink()
        if defect != "empty":
            library.rmdir()
        if defect == "root_escape":
            library.symlink_to(tmp_path.parent, target_is_directory=True)
    elif defect == "extension":
        (library / "unexpected.txt").write_text("unexpected\n")
        expected_path += "/unexpected.txt"
    elif defect == "nested":
        nested = library / "nested"
        nested.mkdir()
        (nested / "hidden.yml").write_text("OD: 1\n")
        expected_path += "/nested"
    else:
        (library / "escaped.yml").symlink_to(tmp_path.parent / "external.yml")
        expected_path += "/escaped.yml"
    with pytest.raises(ValueError, match=expected_path):
        builder.main([], tiny_libraries)
    assert before == {p: (tiny_libraries / p).read_bytes() for p in OUTPUTS}


def load_source(relative, monkeypatch):
    """Execute a source module as the comparator; the register reads the same file with ast only."""
    spec = importlib.util.spec_from_file_location(Path(relative).stem + "_runtime", ROOT / relative)
    module = importlib.util.module_from_spec(spec)
    monkeypatch.setitem(sys.modules, spec.name, module)
    spec.loader.exec_module(module)
    return module


def test_code_tables_match_runtime_values(builder, monkeypatch):
    line_pipe = importlib.import_module("digitalmodel.materials.line_pipe")
    rows = {(r["path"], r["selector"]): r for r in builder.build_register()["rows"] if r["format"] == "py"
            and r["path"] in {entry[1] for entry in builder.INPUTS}}
    tables = load_source("src/digitalmodel/fatigue/c203_sn_tables.py", monkeypatch)
    fatg = load_source("src/digitalmodel/fatigue/fatg.py", monkeypatch)
    expected = {
        ("src/digitalmodel/materials/line_pipe.py", "NPS_OD_IN"): (len(line_pipe.NPS_OD_IN), 44),
        ("src/digitalmodel/materials/line_pipe.py", "SCHEDULE_WT_IN"):
            (sum(len(v) for v in line_pipe.SCHEDULE_WT_IN.values()), 229),
        ("src/digitalmodel/materials/line_pipe.py", "UNSCHEDULED_WT_IN"):
            (sum(len(v) for v in line_pipe.UNSCHEDULED_WT_IN.values()), 147),
        ("src/digitalmodel/fatigue/c203_sn_tables.py", "BILINEAR"): (len(tables.BILINEAR), 14),
        ("src/digitalmodel/fatigue/c203_sn_tables.py", "FREE_CORROSION"): (len(tables.FREE_CORROSION), 14),
        ("src/digitalmodel/fatigue/fatg.py", "FATG_SN_CURVES"): (len(fatg.FATG_SN_CURVES), 3),
    }
    assert {key: row["count"] for key, row in rows.items()} == {key: runtime for key, (runtime, _) in expected.items()}
    assert {key: row["count"] for key, row in rows.items()} == {key: typed for key, (_, typed) in expected.items()}
    assert rows[("src/digitalmodel/fatigue/c203_sn_tables.py", "BILINEAR")]["provenance"] == \
        "module docstring cites DNV-RP-C203"
    assert rows[("src/digitalmodel/materials/line_pipe.py", "NPS_OD_IN")]["provenance"] == \
        "module docstring cites API 5L, ASME B36.10M, ISO 3183"


def test_vessel_root_is_fully_classified_and_recounted(builder):
    rows = builder.build_register()["rows"]
    counted = {r["path"]: r for r in rows if r["path"] and r["path"].startswith("data/vessels/")}
    on_disk = {p.relative_to(ROOT).as_posix() for p in (ROOT / "data/vessels").rglob("*") if p.is_file()}
    assert set(counted) | set(builder.VESSEL_METADATA) == on_disk
    assert not set(counted) & set(builder.VESSEL_METADATA)
    for path, row in counted.items():
        if path.endswith(".csv"):
            with (ROOT / path).open(newline="", encoding="utf-8") as stream:
                assert row["count"] == len(list(csv.DictReader(stream))), path
        elif row["selector"] in ("records", "sources"):
            assert row["count"] == len(json.loads((ROOT / path).read_text(encoding="utf-8"))[row["selector"]]), path
    metocean = counted["data/vessels/raw/support__metocean.json"]
    assert (metocean["category"], metocean["unit"], metocean["count"]) == ("Metocean", "metocean records", 7)
    assert counted["data/vessels/processed/particulars.csv"]["count"] == 42
    assert counted["data/vessels/sources/install.json"]["provenance"] == "url on 16 of 17 entries"


def test_config_pipe_counts_yaml_and_excludes_launch_scripts(builder):
    rows = [r for r in builder.build_register()["rows"] if r["path"] and r["path"].startswith("config/pipe/")]
    expected = sorted(p.relative_to(ROOT).as_posix() for p in (ROOT / "config/pipe").glob("*.yml"))
    assert len(rows) == 1 and len(expected) == 35
    assert rows[0]["path"] == "config/pipe/"
    assert rows[0]["count"] == len(expected)
    assert rows[0]["unit"] == "pipe configuration files"
    for content in builder.render(builder.build_register()).values():
        for path in expected:
            assert Path(path).name not in content.decode()
    assert sorted(p.suffix for p in (ROOT / "config/pipe").iterdir() if p.suffix != ".yml") == [".bat"] * 3


def test_code_table_count_follows_the_source(builder, inputs):
    path = inputs / "src/digitalmodel/fatigue/fatg.py"
    path.write_text("FATG_SN_CURVES = {'a': 1, 'b': 2}\n", encoding="utf-8")
    assert builder.literal_table(inputs, path.relative_to(inputs).as_posix(), "FATG_SN_CURVES")[0] == 2
    path.write_text("FATG_SN_CURVES = {'a': 1, 'b': 2, 'c': 3}\n", encoding="utf-8")
    row = next(r for r in builder.build_register(inputs)["rows"] if r["selector"] == "FATG_SN_CURVES")
    assert row["count"] == 3


@pytest.mark.parametrize("defect", ["vessel_file", "code_table", "lowercase_table", "code_member", "missing_table", "pipe_member"])
def test_unclassified_members_stop_generation(builder, inputs, defect):
    (inputs / "data/vessels/README.md").write_text("documentation\n")
    (inputs / "config/pipe/launch.bat").write_text("rem launch\n")
    assert builder.build_register(inputs)["rows"]
    if defect == "vessel_file":
        (inputs / "data/vessels/raw/new__layer.json").write_text('{"records": []}\n')
        expected = "data/vessels/raw/new__layer.json: unclassified"
    elif defect in {"code_table", "lowercase_table"}:
        with (inputs / "src/digitalmodel/fatigue/c203_sn_tables.py").open("a", encoding="utf-8") as stream:
            name = "new_curves" if defect == "lowercase_table" else "NEW_TABLE"
            stream.write(f"\n{name} = {{'a': 1}}\n")
        expected = f"c203_sn_tables.py: unclassified literal table {name}"
    elif defect == "code_member":
        (inputs / "src/digitalmodel/fatigue/notes.txt").write_text("notes\n")
        expected = "src/digitalmodel/fatigue/notes.txt: unclassified"
    elif defect == "missing_table":
        path = inputs / "src/digitalmodel/materials/line_pipe.py"
        path.write_text(path.read_text(encoding="utf-8").replace("NPS_OD_IN: dict", "_NPS_OD_IN: dict"), encoding="utf-8")
        expected = "line_pipe.py: NPS_OD_IN is not a module-level literal table"
    else:
        (inputs / "config/pipe/notes.txt").write_text("notes\n")
        expected = "config/pipe/notes.txt: unexpected library member"
    with pytest.raises(ValueError, match=expected):
        builder.build_register(inputs)


def test_fatigue_margin_citations_are_excluded_not_counted(builder):
    """#8080: the citation tuples of fatigue_margin.py are not S-N records; any new table still stops."""
    relative = "src/digitalmodel/fatigue/fatigue_margin.py"
    tables, _ = builder._source(ROOT, relative)
    names = {"METHOD_REFERENCES_MARGIN", "METHOD_REFERENCES_RAINFLOW"}
    assert set(tables) == names
    assert set(builder.NON_CATALOGUE[relative]) == names
    assert relative not in {r["path"] for r in builder.build_register()["rows"]}


def test_new_table_in_fatigue_margin_stops_generation(builder, tmp_path):
    shutil.copytree(ROOT / "src/digitalmodel/fatigue", tmp_path / "src/digitalmodel/fatigue",
                    ignore=shutil.ignore_patterns("__pycache__", "docs", "basis"))
    target = tmp_path / "src/digitalmodel/fatigue/fatigue_margin.py"
    target.write_text(target.read_text(encoding="utf-8") + "\nNEW_CURVES = {'a': 1}\n", encoding="utf-8")
    with pytest.raises(ValueError, match="fatigue_margin.py: unclassified literal table NEW_CURVES"):
        builder.check_roots(tmp_path)


def test_list_of_record_mappings_counts_records_not_fields(builder, inputs, monkeypatch):
    """Only a mapping of mappings counts inner entries; a list of two 3-field records is 2 records."""
    path = inputs / "src/digitalmodel/fatigue/fatg.py"
    with path.open("a", encoding="utf-8") as stream:
        stream.write('\nRECORD_LIST = [{"k": 1}, {"k": 2}]\n')
    monkeypatch.setattr(builder, "INPUTS", builder.INPUTS + (
        ("S-N, SCF, DFF", "src/digitalmodel/fatigue/fatg.py", "RECORD_LIST", "S-N curves"),))
    row = next(r for r in builder.build_register(inputs)["rows"] if r["selector"] == "RECORD_LIST")
    assert row["count"] == 2


@pytest.mark.parametrize("entries", [[None], [{"citations": [{}]}],
    [{"citations": [""]}], [{"citations": [" "]}], [{"citations": [1]}],
    [{"citations": "reference"}]])
def test_invalid_raw_records_fail_without_replacing_outputs(builder, inputs, entries):
    assert builder.main([], inputs) == 0
    before = {p: (inputs / p).read_bytes() for p in OUTPUTS}
    path = inputs / "data/vessels/raw/support__metocean.json"
    path.write_text(json.dumps({"records": entries}))
    with pytest.raises(ValueError, match="support__metocean.json"):
        builder.main([], inputs)
    assert before == {p: (inputs / p).read_bytes() for p in OUTPUTS}


@pytest.mark.parametrize("entries,status,provenance", [
    ([], "empty", "none"),
    ([{"status": "synthetic"}], "seeded", "none"),
    ([{"citations": ["reference", {"id": "reference"}]}], "populated", "citations on 1 of 1 entries"),
])
def test_raw_population_and_citations(builder, inputs, entries, status, provenance):
    relative = "data/vessels/raw/support__metocean.json"
    (inputs / relative).write_text(json.dumps({"records": entries}))
    assert builder.count_input(inputs, relative, "records") == (len(entries), provenance, status)


@pytest.mark.parametrize("literal", [
    "{'A': 1, 'A': 2}", "{'outer': {'A': 1, 'A': 2}}",
    "{key: 1}", "{'outer': {key: 1}}", "{**other}",
    "{1: 1, True: 2}",
])
def test_literal_dictionary_keys_must_be_constant_and_unique(builder, tmp_path, literal):
    (tmp_path / "table.py").write_text(f"TABLE = {literal}\n")
    with pytest.raises(ValueError, match="dictionary key"):
        builder.literal_table(tmp_path, "table.py", "TABLE")


@pytest.mark.parametrize("standard", ["API RP 2RD", "API Spec 5L", "DNV-RP-C203", "ASME B36.10M"])
def test_standard_designations_keep_all_tokens(builder, tmp_path, standard):
    (tmp_path / "table.py").write_text(f'"""Reference: {standard}."""\nTABLE = {{"a": 1}}\n')
    assert builder.literal_table(tmp_path, "table.py", "TABLE") == (1, f"module docstring cites {standard}")


def test_schedule_aliases_are_reported_with_independent_recount(builder):
    from digitalmodel.materials.line_pipe import SCHEDULE_WT_IN

    aliases = sum(key in {"STD", "XS", "XXS"} for table in SCHEDULE_WT_IN.values() for key in table)
    assert aliases == 79
    text = builder.render(builder.build_register())[OUTPUTS[0]].decode()
    assert "including STD/XS/XXS designation keys" in text


def test_runtime_catalogue_counts_and_provenance(builder):
    fatigue = importlib.import_module("digitalmodel.fatigue")

    rows = {row["selector"]: row for row in builder.build_register()["rows"]
            if row["format"] == "py" and Path(row["path"]).stem in builder.FATIGUE_SOURCES
            and row["selector"] not in {"BILINEAR", "FREE_CORROSION"}}
    assert {key: row["count"] for key, row in rows.items()} == {
        "get_catalog": len({record.curve_id for record in fatigue.search_curves()}),
        "DNV_CURVES": len(fatigue.c203_sn_tables.BILINEAR),
        "list_dnv_detail_categories": len(fatigue.c203_sn_tables.BILINEAR) + 1,  # tubular T
        "DFFCategory": len(fatigue.DFFCategory.__members__),
        "efthymiou_*": 4,  # T/Y axial, IPB, OPB and K axial
        "scf_*": 6,  # butt, two cruciform, fillet toe, shoulder and groove
    }
    assert all(row["status"] == "populated" for row in rows.values())
    count = rows["get_catalog"]["count"]
    assert rows["get_catalog"]["provenance"] == f"source on {count} of {count} records"
    assert "no default factors" in rows["DFFCategory"]["unit"]


def test_register_rejects_mismatched_runtime_source(builder, inputs):
    path = inputs / builder.FATIGUE_ROOT / "sn_library.py"
    path.write_text("raise AssertionError('must never run copied source')\n")
    with pytest.raises(ValueError, match="sn_library.py: runtime source differs"):
        builder.build_register(inputs)


def test_check_detects_runtime_catalogue_drift(builder, inputs, monkeypatch):
    from digitalmodel.fatigue import sn_library

    assert builder.main([], inputs) == 0
    original = {path: (inputs / path).read_bytes() for path in OUTPUTS}
    catalog = sn_library.get_catalog().model_copy(update={"curves": []})
    monkeypatch.setattr(sn_library, "get_catalog", lambda: catalog)
    row = next(r for r in builder.fatigue_rows(inputs) if r["selector"] == "get_catalog")
    assert (row["count"], row["status"], row["provenance"]) == (0, "empty", "none")
    assert builder.main(["--check"], inputs) == 1
    assert original == {path: (inputs / path).read_bytes() for path in OUTPUTS}


# #7289 and #7293: the #7286 riser catalogues are register rows with recounted records.
RISER_CATALOGUES_7286 = {
    "data/scr_configurations/data.json": ("Steel catenary risers", 3),
    "data/drilling_riser_stackups/data.json": ("Stack-ups and rig interface", 1),
}


def test_riser_catalogues_7286_are_registered_and_recounted(builder):
    by_path = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}
    for path, (category, expected) in RISER_CATALOGUES_7286.items():
        records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
        assert all(r["status"] == "cited" for r in records), path
        row = by_path[path]
        assert row["category"] == category
        assert row["count"] == len(records) == expected
        assert row["status"] == "populated"
        assert row["provenance"] == "citation_id per row resolved in sources.yml"


def test_record_fields_follow_a_local_schema_reference(builder, tmp_path):
    folder = tmp_path / "data/example"
    folder.mkdir(parents=True)
    (folder / "data.json").write_text(json.dumps({"records": [{"id": "a", "citation_id": "s"}]}), encoding="utf-8")
    (folder / "sources.yml").write_text("citations:\n  - id: s\n", encoding="utf-8")
    item = {"type": "object", "properties": {"id": {}, "citation_id": {}}}
    schema = {"properties": {"records": {"items": {"$ref": "#/$defs/record"}}}, "$defs": {"record": item}}
    (folder / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    assert builder.count_input(tmp_path, "data/example/data.json", "records") == (
        1, "citation_id per row resolved in sources.yml", "populated")
    schema["properties"]["records"]["items"] = {"$ref": "https://example.org/record.json"}
    (folder / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    with pytest.raises(ValueError, match="local"):
        builder.count_input(tmp_path, "data/example/data.json", "records")


# #7307: the floating wind platform catalogue is a register row with recounted, cited records.
def test_floating_wind_platform_catalogue_is_registered_and_recounted(builder):
    path = "data/floating_wind_platforms/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    row = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}[path]
    assert row["category"] == "Floating wind platforms"
    # VolturnUS-S, OC4 DeepCwind, OC3-Hywind, ITI barge and MIT/NREL TLP since #7448.
    assert row["count"] == len(records) == 5
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7321: the spudcan penetration catalogue is a Soil register row with recounted, cited records.
def test_spudcan_penetration_catalogue_is_registered_and_recounted(builder):
    path = "data/spudcan_penetration/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    row = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}[path]
    assert row["category"] == "Soil"
    # Hossain et al. (2019) Sites 1 to 5, with Site 5 also on its weighted-average
    # clay strength, are the six catalogue rows (#7342, #7321).
    assert row["count"] == len(records) == 6
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7294: the landing-string catalogue is a register row with recounted, cited records.
def test_landing_string_catalogue_is_registered_and_recounted(builder):
    path = "data/landing_strings/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    row = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}[path]
    assert row["category"] == "Landing strings and completion/workover strings"
    # The OrcaFlex B01 drill string is the one catalogue row (#7449).
    assert row["count"] == len(records) == 1


# #7300: the pipelay installation catalogue is a register row with recounted, cited records.
def test_pipelay_installation_catalogue_is_registered_and_recounted(builder):
    path = "data/pipelay_installation/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/pipelay_installation/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" and r["citation_id"] in citations for r in records)
    row = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}[path]
    assert row["category"] == "Pipelay installation"
    # Orcina S-lay examples E01 (simple and explicit stinger), E02, E03 and E04 (#7542).
    assert row["count"] == len(records) == 5


# #7298: the free-span safety factors are a register row; each citation_id resolves in sources.yml.
def test_free_span_factors_are_registered_with_resolved_citations(builder):
    path = "data/free_span/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/free_span/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" for r in records)
    assert {r["citation_id"] for r in records} <= set(citations)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Pipeline free spans"
    assert row["selector"] == "records"
    # DNV-RP-F105 (2006) Table 2-1 gamma_IL and gamma_CF; Table 2-2 gamma_on (IL, CF), gamma_s and
    # gamma_k and eta for safety classes low, normal and high; Table 2-3 gamma_f for three
    # free-span types and three safety classes.
    assert row["count"] == len(records) == 20
    assert row["unit"] == "safety factor records"
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7288: the environmental load-case rules are a Metocean register row; each citation_id resolves in sources.yml.
def test_environmental_load_case_rules_are_registered_with_resolved_citations(builder):
    path = "data/environmental_load_cases/data.json"
    data = json.loads((ROOT / path).read_text(encoding="utf-8"))
    keys = ("return_period_rules", "combination_rules", "direction_count_rules",
            "associated_return_period_rules", "alignment_rules", "dominant_effect_candidate_rules")
    rules = [row for key in keys for row in data[key]]
    citations = yaml.safe_load((ROOT / "data/environmental_load_cases/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert {row["citation_id"] for row in rules} <= set(citations)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Metocean"
    assert row["selector"] == "rules"
    # 5 return-period, 3 combination and 1 direction-count rule (ISO/DIS 19901-7, 2004), 1 associated
    # return-period rule (DNV-OS-E301, 2010, Ch.2 Sec.1 A205), 2 alignment rules (B507) and
    # 4 dominant-effect candidates (A206: squall with 1-year or absent others; current with 5 % or 95 %).
    assert [len(data[key]) for key in keys] == [5, 3, 1, 1, 2, 4]
    assert row["count"] == len(rules) == 16
    assert row["unit"] == "load-case rule rows"
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


def test_rules_selector_resolves_one_citation_per_table(builder, tmp_path):
    relative = "data/environmental_load_cases/data.json"
    path = tmp_path / relative
    path.parent.mkdir(parents=True)
    for name in ("schema.json", "sources.yml"):
        shutil.copyfile((ROOT / relative).with_name(name), path.with_name(name))
    data = json.loads((ROOT / relative).read_text(encoding="utf-8"))
    tables = [key for key in data if key.endswith("_rules")]
    for key in tables:
        data[key] = data[key][:1]
    path.write_text(json.dumps(data), encoding="utf-8")
    assert builder.count_input(tmp_path, relative, "rules") == (
        6, "citation_id per row resolved in sources.yml", "populated")

    for key in tables:
        del data[key][0]["citation_id"]
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="citation_id"):
        builder.count_input(tmp_path, relative, "rules")


@pytest.mark.parametrize("invalid", [None, {}, {"clause": "6.4.2.2.1"}, "scalar"])
def test_environmental_load_case_invalid_citation(builder, inputs, invalid):
    folder = inputs / "data/environmental_load_cases"
    path = folder / "sources.yml"
    sources = yaml.safe_load(path.read_text(encoding="utf-8"))
    key = "iso19901-7-dis-2004-6.4.2.2.1"
    if invalid == "scalar":
        sources["citations"] = " ".join(sources["citations"])
    else:
        sources["citations"][key] = invalid
    path.write_text(yaml.safe_dump(sources), encoding="utf-8")
    with pytest.raises(ValueError, match="citation"):
        builder.count_input(inputs, "data/environmental_load_cases/data.json", "rules")


def test_environmental_load_case_unresolved_citation_stops_generation(builder, inputs):
    path = inputs / "data/environmental_load_cases/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["combination_rules"][0]["citation_id"] = "missing-clause"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-clause"):
        builder.build_register(inputs)


# #7288: the DNV-OS-E301 tables are counted, so an unresolved citation_id in either of them stops generation.
@pytest.mark.parametrize("key", ["associated_return_period_rules", "alignment_rules"])
def test_environmental_load_case_dnv_table_unresolved_citation_stops_generation(builder, inputs, key):
    path = inputs / "data/environmental_load_cases/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data[key][-1]["citation_id"] = "missing-dnv-clause"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-dnv-clause"):
        builder.build_register(inputs)


# #7317: the lateral pile p-y method catalogue is a Soil register row; each source id resolves in sources.yml.
def test_lateral_pile_methods_are_registered_with_resolved_source_ids(builder):
    path = "data/lateral_pile/data.json"
    methods = json.loads((ROOT / path).read_text(encoding="utf-8"))["methods"]
    sources = yaml.safe_load((ROOT / "data/lateral_pile/sources.yml").read_text(encoding="utf-8"))["sources"]
    assert {sid for row in methods for sid in row["source_ids"]} <= set(sources)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Soil"
    assert row["selector"] == "methods"
    # 20 implemented springs (p-y, PISA moment and base) plus pisa_monopile, not_established.
    assert row["count"] == len(methods) == 21
    assert sum(1 for m in methods if m["status"] == "not_established") == 1
    assert row["unit"] == "soil-reaction method rows"
    assert row["status"] == "populated"
    assert row["provenance"] == "source_ids per row resolved in sources.yml"


def test_lateral_pile_empty_sources_stop_generation(builder, inputs):
    """Check the real register before invalidating only the first method's source list."""
    for output in OUTPUTS:
        target = inputs / output
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / output, target)
    assert builder.main(["--check"], inputs) == 0

    path = inputs / "data/lateral_pile/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["methods"][0]["source_ids"] = []
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match=r"\$\.methods\[0\]\.source_ids failed minItems validation"):
        builder.main(["--check"], inputs)


def test_lateral_pile_null_source_stops_generation(builder, inputs):
    path = inputs / "data/lateral_pile/sources.yml"
    data = json.loads(path.with_name("data.json").read_text(encoding="utf-8"))
    sid = data["methods"][0]["source_ids"][0]
    sources = yaml.safe_load(path.read_text(encoding="utf-8"))
    sources["sources"][sid] = None
    path.write_text(yaml.safe_dump(sources), encoding="utf-8")
    with pytest.raises(ValueError, match=sid):
        builder.main(["--check"], inputs)


# Second-reader round 2: YAML .nan and whitespace are truthy but define no source.
@pytest.mark.parametrize("position", [0, "middle", -1])
@pytest.mark.parametrize(
    "definition",
    [".nan", '"   "', "''", "null", "{}", "[]", "2026-01-01", "12:30:00", "42", "plain text",
     "{publisher: P, title: '  ', locator: L}", "{publisher: P, title: T}", "{publisher: .nan, title: T, locator: L}"],
)
def test_lateral_pile_unusable_source_definition_stops_generation(builder, inputs, position, definition):
    path = inputs / "data/lateral_pile/sources.yml"
    methods = json.loads(path.with_name("data.json").read_text(encoding="utf-8"))["methods"]
    index = len(methods) // 2 if position == "middle" else position
    sid = methods[index]["source_ids"][0]
    text = path.read_text(encoding="utf-8")
    sources = yaml.safe_load(text)
    sources["sources"][sid] = "__PLACEHOLDER__"
    path.write_text(yaml.safe_dump(sources).replace("__PLACEHOLDER__", definition), encoding="utf-8")
    stored, expected = yaml.safe_load(path.read_text(encoding="utf-8"))["sources"][sid], yaml.safe_load(definition)
    assert repr(stored) == repr(expected)  # repr, so NaN compares equal to NaN
    with pytest.raises(ValueError, match=sid):
        builder.build_register(inputs)


def test_lateral_pile_unresolved_source_id_stops_generation(builder, inputs):
    path = inputs / "data/lateral_pile/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["methods"][0]["source_ids"].append("missing-source")
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-source"):
        builder.build_register(inputs)


# #7287: the solver-neutral case-spec examples are an Analysis inputs register row; every cited value resolves.
def test_case_spec_examples_are_registered_with_resolved_value_sources(builder):
    path = "data/case_spec_examples/data.json"
    examples = json.loads((ROOT / path).read_text(encoding="utf-8"))["examples"]
    sources = yaml.safe_load((ROOT / "data/case_spec_examples/sources.yml").read_text(encoding="utf-8"))["sources"]
    cited = {ref["source_id"] for row in examples for ref in row["value_sources"].values()}
    assert cited == {"M01", "M02", "S01", "S02"} and cited <= set(sources)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Analysis inputs"
    assert row["selector"] == "examples"
    # MoorDyn 76 mm chain line (MoorPy 1.3.0) and OrcaFlex A05 semisubmersible SCR, bare pipe.
    assert row["count"] == len(examples) == 2
    assert row["unit"] == "case-spec examples"
    assert row["status"] == "populated"
    assert row["provenance"] == "source_id per cited value resolved in sources.yml"


def test_case_spec_example_unresolved_source_id_stops_generation(builder, inputs):
    path = inputs / "data/case_spec_examples/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    next(iter(data["examples"][0]["value_sources"].values()))["source_id"] = "missing-source"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-source"):
        builder.build_register(inputs)


def test_case_spec_example_without_cited_values_stops_generation(builder, inputs):
    path = inputs / "data/case_spec_examples/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["examples"][0]["value_sources"] = {}
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="no cited values"):
        builder.build_register(inputs)


def _citation_ids(node):
    if isinstance(node, dict):
        return ({node["citation_id"]} if "citation_id" in node else set()).union(*map(_citation_ids, node.values()))
    if isinstance(node, list):
        return set().union(*map(_citation_ids, node))
    return set()


# #7309: the regional metocean catalogue is a Metocean register row; every nested citation_id resolves.
def test_regional_metocean_is_registered_with_resolved_citations(builder):
    path = "data/regional_metocean/data.json"
    regions = json.loads((ROOT / path).read_text(encoding="utf-8"))["regions"]
    sources = yaml.safe_load((ROOT / "data/regional_metocean/sources.yml").read_text(encoding="utf-8"))["sources"]
    assert _citation_ids(regions) and _citation_ids(regions) <= set(sources)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Metocean"
    assert row["selector"] == "regions"
    # GoM West and West-Central, Buchan Deep, buoy 44008, PIL200, Rottnest Island 02, Exmouth and Cape Naturaliste 02 (#7617).
    # PIL100 (#7311).
    # Albacora P-25 (#7310). NDBC 42002 West Gulf, 42001 Mid Gulf and 42040 shelf edge (#7308).
    # Ekofisk platform (#7309). Buoy 44017 (#7312). PIRATA 6S 8E, West Africa (#7310). Heidrun platform (#7309). Buoy 44025 New York Bight (#7312).
    assert row["count"] == len(regions) == 18
    assert row["unit"] == "regions"
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per region and nested entry resolved in sources.yml"


@pytest.mark.parametrize("nested", [False, True])
def test_regional_metocean_unresolved_citation_id_stops_generation(builder, inputs, nested):
    path = inputs / "data/regional_metocean/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    region = next(r for r in data["regions"] if r["current_profiles"])
    (region["current_profiles"][0] if nested else region)["citation_id"] = "missing-citation"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-citation"):
        builder.build_register(inputs)


def test_regional_metocean_region_without_citation_id_stops_generation(builder, inputs):
    path = inputs / "data/regional_metocean/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    del data["regions"][0]["citation_id"]
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="has no citation_id"):
        builder.build_register(inputs)
# #7296: the umbilical line types and configurations are two register rows; each citation_id resolves.
@pytest.mark.parametrize("selector, unit, count", [("line_types", "umbilical line types", 6),
                                                    ("configurations", "umbilical configurations", 7)])
def test_umbilical_catalogue_is_registered_with_resolved_citations(builder, selector, unit, count):
    path = "data/umbilicals/data.json"
    entries = json.loads((ROOT / path).read_text(encoding="utf-8"))[selector]
    citations = yaml.safe_load((ROOT / "data/umbilicals/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" for r in entries)
    assert {r["citation_id"] for r in entries} <= set(citations)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path and r["selector"] == selector]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Umbilicals and dynamic power cables"
    # Orcina A02, A03, A04 and C03 examples: 6 line types; 7 configurations.
    assert row["count"] == len(entries) == count
    assert row["unit"] == unit
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


@pytest.mark.parametrize("selector", ["line_types", "configurations"])
def test_umbilical_unresolved_citation_id_stops_generation(builder, inputs, selector):
    path = inputs / "data/umbilicals/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data[selector][0]["citation_id"] = "missing-citation"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-citation"):
        builder.build_register(inputs)


# #7305: the subsea lift-structure catalogue is a register row; each citation_id resolves in sources.yml.
def test_subsea_lift_structures_are_registered_with_resolved_citations(builder):
    path = "data/subsea_lift_structures/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/subsea_lift_structures/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" for r in records)
    assert {r["citation_id"] for r in records} <= set(citations)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Subsea structures for lifting and installation"
    assert row["selector"] == "records"
    # Orcina F01 lowered cone, F01 trapped-water pile and F07 suction anchor.
    assert row["count"] == len(records) == 3
    assert row["unit"] == "structure records"
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


def test_subsea_lift_structure_unresolved_citation_id_stops_generation(builder, inputs):
    path = inputs / "data/subsea_lift_structures/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["records"][0]["citation_id"] = "missing-citation"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-citation"):
        builder.build_register(inputs)


# #7313: the buoy-record wave scatter catalogue is a register row; each citation_id resolves in sources.yml.
def test_wave_scatter_is_registered_with_resolved_citations(builder):
    path = "data/wave_scatter/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/wave_scatter/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" for r in records)
    assert {r["citation_id"] for r in records} <= set(citations)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Metocean"
    assert row["selector"] == "records"
    # NDBC 44008 (2023, 1982-1995, 1996-1998, 1999-2007, 2008-2013, 2015-2018 and 2019-2023), NDBC 42002, 42001 and 42040 (2019-2023), NDBC 44017 and 44025 (2015-2022), DoT WA Rottnest Island 02 (2005-2010), Exmouth (2006-2009), Cape Naturaliste 02 (2011-2020), Albany 04 (2011-2020).
    assert row["count"] == len(records) == 16
    assert row["unit"] == "buoy scatter diagrams"
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


def test_wave_scatter_unresolved_citation_id_stops_generation(builder, inputs):
    path = inputs / "data/wave_scatter/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["records"][0]["citation_id"] = "missing-citation"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-citation"):
        builder.build_register(inputs)


# #7289: record schemas that hold one of several row kinds (oneOf) still declare their fields.
def test_record_fields_follow_one_of_row_kinds(builder, tmp_path):
    folder = tmp_path / "data/example"
    folder.mkdir(parents=True)
    rows = [{"id": "a", "kind": "x", "citation_id": "s"}, {"id": "b", "kind": "y", "citation_id": "s"}]
    (folder / "data.json").write_text(json.dumps({"records": rows}), encoding="utf-8")
    (folder / "sources.yml").write_text("citations:\n  s: {}\n", encoding="utf-8")
    kind_x = {"type": "object", "properties": {"id": {}, "kind": {"const": "x"}, "citation_id": {}}}
    kind_y = {"type": "object", "properties": {"id": {}, "kind": {"const": "y"}, "citation_id": {}}}
    schema = {"properties": {"records": {"items": {"oneOf": [kind_x, {"$ref": "#/$defs/y"}]}}},
              "$defs": {"y": kind_y}}
    (folder / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    assert builder.count_input(tmp_path, "data/example/data.json", "records") == (
        2, "citation_id per row resolved in sources.yml", "populated")
    rows[1]["citation_id"] = "missing-citation"
    (folder / "data.json").write_text(json.dumps({"records": rows}), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-citation"):
        builder.count_input(tmp_path, "data/example/data.json", "records")
    schema["properties"]["records"]["items"] = {"oneOf": [kind_x, {"$ref": "https://example.org/y.json"}]}
    (folder / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    with pytest.raises(ValueError, match="local"):
        builder.count_input(tmp_path, "data/example/data.json", "records")


# #7289: the SCR touchdown soil catalogue is a Soil register row with recounted, cited records.
def test_scr_touchdown_soil_is_registered_with_resolved_citations(builder):
    path = "data/scr_touchdown_soil/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/scr_touchdown_soil/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" for r in records)
    assert {r["citation_id"] for r in records} <= set(citations)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Soil"
    # MMS project 510 (2006): smooth and rough backbones (Table 1), Dunlap basin P-y (Table 2), STRIDE seabed (p. 20).
    assert row["count"] == len(records) == 4
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7304: the floating host catalogue is a Vessels register row; every citation_ids entry resolves.
def test_floating_host_catalogue_is_registered_with_resolved_citation_ids(builder):
    path = "data/floating_hosts/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/floating_hosts/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" for r in records)
    assert {c for r in records for c in r["citation_ids"]} <= set(citations)
    row = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}[path]
    assert row["category"] == "Vessels"
    # 3 FPSO, 1 FDPSO, 1 FSRU, 3 drillships and 1 semi-submersible (data/floating_hosts/README.md).
    assert row["count"] == len(records) == 9
    assert row["unit"] == "floating host records"
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_ids per row resolved in sources.yml"


# #7304: a citation_ids entry missing from sources.yml stops the count.
def test_unresolved_citation_ids_entry_stops_the_count(builder, tmp_path):
    folder = tmp_path / "data/example"
    folder.mkdir(parents=True)
    rows = [{"id": "a", "citation_ids": ["s1", "s2"]}, {"id": "b", "citation_ids": ["s1"]}]
    (folder / "data.json").write_text(json.dumps({"records": rows}), encoding="utf-8")
    (folder / "sources.yml").write_text("citations:\n  s1: {}\n  s2: {}\n", encoding="utf-8")
    schema = {"properties": {"records": {"items": {"properties": {"id": {}, "citation_ids": {}}}}}}
    (folder / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    assert builder.count_input(tmp_path, "data/example/data.json", "records") == (
        2, "citation_ids per row resolved in sources.yml", "populated")
    rows[1]["citation_ids"] = ["s1", "missing-citation"]
    (folder / "data.json").write_text(json.dumps({"records": rows}), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-citation"):
        builder.count_input(tmp_path, "data/example/data.json", "records")
    rows[1]["citation_ids"] = []
    (folder / "data.json").write_text(json.dumps({"records": rows}), encoding="utf-8")
    with pytest.raises(ValueError, match="no citation_ids"):
        builder.count_input(tmp_path, "data/example/data.json", "records")


# Follow-up to #7613: a records row with no usable citation_id, or a row that is not a mapping,
# must stop generation, not pass as "citation_id per row resolved in sources.yml".
def _lift_records(inputs):
    path = inputs / "data/subsea_lift_structures/data.json"
    return path, json.loads(path.read_text(encoding="utf-8"))


@pytest.mark.parametrize(
    "case",
    ["null_first", "null_last", "key_missing", "nan", "true", "int", "list",
     "dict", "stray_string_row", "null_row"],
)
def test_subsea_lift_structure_row_without_citation_id_stops_generation(builder, inputs, case):
    path, data = _lift_records(inputs)
    records = data["records"]
    if case == "null_first":
        records[0]["citation_id"] = None
    elif case == "null_last":
        records[-1]["citation_id"] = None
    elif case == "key_missing":
        del records[0]["citation_id"]
    elif case == "nan":
        records[0]["citation_id"] = float("nan")
    elif case == "true":
        records[0]["citation_id"] = True
    elif case == "int":
        records[0]["citation_id"] = 1
    elif case == "list":
        records[0]["citation_id"] = ["orcina-f01"]
    elif case == "dict":
        records[0]["citation_id"] = {"id": "orcina-f01"}
    elif case == "stray_string_row":
        records.append("stray")
    elif case == "null_row":
        records.append(None)
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="has no citation_id"):
        builder.count_input(inputs, "data/subsea_lift_structures/data.json", "records")


def test_subsea_lift_structure_citation_id_column_missing_in_every_row_stops_generation(builder, inputs):
    path, data = _lift_records(inputs)
    for row in data["records"]:
        del row["citation_id"]
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="has no citation_id"):
        builder.build_register(inputs)


@pytest.mark.parametrize("citations", [None, "orcina-f01", 3])
def test_subsea_lift_structure_malformed_sources_citations_stop_generation(builder, inputs, citations):
    path = inputs / "data/subsea_lift_structures/sources.yml"
    sources = yaml.safe_load(path.read_text(encoding="utf-8"))
    sources["citations"] = citations
    path.write_text(yaml.safe_dump(sources), encoding="utf-8")
    with pytest.raises(ValueError, match="citations must be a mapping or a list"):
        builder.count_input(inputs, "data/subsea_lift_structures/data.json", "records")


def test_subsea_lift_structure_missing_records_key_stops_generation(builder, inputs):
    path, data = _lift_records(inputs)
    del data["records"]
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="has no records array"):
        builder.count_input(inputs, "data/subsea_lift_structures/data.json", "records")


def test_subsea_lift_structure_resolved_rows_still_count(builder, inputs):
    assert builder.count_input(inputs, "data/subsea_lift_structures/data.json", "records") == (
        3, "citation_id per row resolved in sources.yml", "populated")


# JSON cannot carry NumPy, datetime or complex values; feed them in-memory to show they are refused too.
@pytest.mark.parametrize(
    "value",
    [np.int64(1), np.bool_(True), np.float64("nan"), np.timedelta64(1, "D"), np.datetime64("2026-12-25"),
     datetime.date(2026, 12, 25), datetime.timedelta(days=1), 1 + 2j, b"orcina-f01", np.ma.masked],
    ids=repr,
)
def test_subsea_lift_structure_non_text_citation_id_in_memory_is_refused(builder, inputs, monkeypatch, value):
    relative = "data/subsea_lift_structures/data.json"
    data = json.loads((inputs / relative).read_text(encoding="utf-8"))
    data["records"][1]["citation_id"] = value
    original = builder.read_json
    monkeypatch.setattr(builder, "read_json", lambda root, rel: data if rel == relative else original(root, rel))
    with pytest.raises(ValueError, match="has no citation_id"):
        builder.count_input(inputs, relative, "records")


# #7322: the pipe-soil seabeds are a Soil register row; each parameter id resolves to a source locator.
def test_pipe_soil_seabeds_are_registered_with_resolved_parameter_ids(builder):
    path = "data/pipe_soil/data.json"
    seabeds = json.loads((ROOT / path).read_text(encoding="utf-8"))["seabeds"]
    sources = yaml.safe_load((ROOT / "data/pipe_soil/sources.yml").read_text(encoding="utf-8"))["sources"]
    located = {pid for source in sources.values() for pid in source["locators"]}
    assert {pid for row in seabeds for pid in row["parameters"].values()} <= located
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Soil"
    assert row["selector"] == "seabeds"
    # gom_generic_nc_clay, onsoy_soft_clay and oysand_sandy_silt.
    assert row["count"] == len(seabeds) == 3
    assert row["status"] == "populated"
    assert row["provenance"] == "parameter ids per row resolved to locators in sources.yml"


def test_pipe_soil_unresolved_parameter_id_stops_generation(builder, inputs):
    path = inputs / "data/pipe_soil/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["seabeds"][0]["parameters"]["su_mudline_pa"] = "P99"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="P99"):
        builder.build_register(inputs)


# #7315: the regional soil profiles are a Soil register row; each parameter id resolves to a source locator.
def test_regional_soil_profiles_are_registered_with_resolved_parameter_ids(builder):
    path = "data/regional_soil_profiles/data.json"
    profiles = json.loads((ROOT / path).read_text(encoding="utf-8"))["profiles"]
    sources = yaml.safe_load((ROOT / "data/regional_soil_profiles/sources.yml").read_text(encoding="utf-8"))["sources"]
    located = {pid for source in sources.values() for pid in source["locators"]}
    assert {pid for row in profiles for pid in row["parameters"].values()} <= located
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert (row["category"], row["selector"], row["unit"]) == ("Soil", "profiles", "soil profiles")
    # Onsøy Unit II, Øysand Unit II, generic GoM clay and Luva clay.
    assert row["count"] == len(profiles) == 4
    assert row["status"] == "populated"
    assert row["provenance"] == "parameter ids per row resolved to locators in sources.yml"


def test_regional_soil_profile_unresolved_parameter_id_stops_generation(builder, inputs):
    path = inputs / "data/regional_soil_profiles/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["profiles"][2]["parameters"]["su_mudline_kpa"] = "P98"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="P98"):
        builder.build_register(inputs)


# #7297: the on-bottom stability safety-factor catalogue is a register row with recounted, cited records.
def test_on_bottom_stability_catalogue_is_registered_and_recounted(builder):
    path = "data/on_bottom_stability/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Pipeline on-bottom stability"
    # DNV-RP-F109 (2010) Tables 3-5 to 3-8, safety classes low, normal and high: 24 gamma_SC rows.
    assert row["count"] == len(records) == 24


# #7301: the rigid jumper and spool family templates are a register row with recounted, cited records.
def test_rigid_jumper_families_are_registered_and_recounted(builder):
    path = "data/rigid_jumpers/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/rigid_jumpers/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" and r["citation_id"] in citations for r in records)
    # The families are topology templates of the repository's own design basis, not published dimensions.
    assert {citations[r["citation_id"]]["source_class"] for r in records} == {"own_design_basis"}
    row = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}[path]
    assert row["category"] == "Rigid jumpers and spools"
    # Inverted-U, M, U and Z-spool families (#7454).
    assert row["count"] == len(records) == 4
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7302: the flexible jumper catalogue is a register row with recounted, cited records.
def test_flexible_jumper_catalogue_is_registered_and_recounted(builder):
    # Orcina A03, pp. 1-2. Revision 37 covers a selection of the eight lines.
    history = builder.render(builder.build_register())[OUTPUTS[0]].decode()
    revision = next(line for line in history.splitlines() if line.startswith("| 37 |"))
    assert "three selected jumper records from OrcaFlex A03" in revision
    path = "data/flexible_jumpers/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/flexible_jumpers/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" and r["citation_id"] in citations for r in records)
    # The rows are read from the public OrcaFlex A03 example model, not from a project.
    assert {citations[r["citation_id"]]["source_class"] for r in records} == {"public_example_model"}
    row = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}[path]
    assert row["category"] == "Flexible jumpers"
    # Three production lines and one each for gas and water injection.
    assert row["count"] == len(records) == 5
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7297: the seabed roughness catalogue (DNV-RP-F109 2010 Table 3-1) is a register row too.
def test_seabed_roughness_catalogue_is_registered_and_recounted(builder):
    path = "data/seabed_roughness/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Pipeline on-bottom stability"
    # Table 3-1: eight seabed classes, silt and clay to boulder.
    assert row["count"] == len(records) == 8
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7299: the F110 friction bound pairs (2007 Table 4-1) are a register row.
def test_f110_friction_bounds_are_registered_and_recounted(builder):
    path = "data/f110_friction_bounds/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Pipeline lateral buckling"
    # Table 4-1: one pair without global buckling, two for maybe, three for global buckling.
    assert row["count"] == len(records) == 6
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7299: the Hobbs (1984) Table 1 lateral mode constants are a register row of their own.
def test_lateral_buckling_mode_constants_are_registered_and_recounted(builder):
    path = "data/lateral_buckling/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load((ROOT / "data/lateral_buckling/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" and r["citation_id"] in citations for r in records)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Pipeline lateral buckling"
    # Table 1: lateral modes 1 to 4, constants k1 to k5 for each mode.
    assert {(r["mode"], r["coefficient"]) for r in records} == {
        (str(m), f"k{k}") for m in range(1, 5) for k in range(1, 6)}
    assert row["count"] == len(records) == 20
    assert row["unit"] == "mode constant rows"


# #7297: the F109 peak load coefficients (2010 Tables 3-9 and 3-10) are a register row too.
def test_f109_peak_load_coefficients_are_registered_and_recounted(builder):
    path = "data/f109_peak_load_coefficients/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Pipeline on-bottom stability"
    # 11 M* rows in each of Tables 3-9 (C_Y*) and 3-10 (C_Z*).
    assert row["count"] == len(records) == 22
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7297: the F109 Sec. 3.4.6 soil friction coefficients are a register row too.
def test_f109_soil_friction_is_registered_and_recounted(builder):
    path = "data/f109_soil_friction/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Pipeline on-bottom stability"
    # Concrete-coated pipe on sand, clay and rock.
    assert row["count"] == len(records) == 3
    assert row["status"] == "populated"


# #7290: the steel lazy-wave riser catalogue is a register row with recounted, cited records.
def test_steel_lazy_wave_riser_catalogue_is_registered_and_recounted(builder):
    path = "data/steel_lazy_wave_risers/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load(
        (ROOT / "data/steel_lazy_wave_risers/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" and r["citation_id"] in citations for r in records)
    # The one row is read from a public example model, not from a design basis or field data.
    assert {citations[r["citation_id"]]["source_class"] for r in records} == {"public_example_model"}
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Steel lazy-wave risers"
    # Orcina example A05 "Lazy wave with FPSO" (#7372).
    assert row["count"] == len(records) == 1
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7319: the mudmat soil profiles are a Soil register row; each parameter names a geotechnical database row.
def test_mudmat_soil_profiles_are_registered_and_recounted(builder):
    path = "data/mudmat_soil/data.json"
    soils = json.loads((ROOT / path).read_text(encoding="utf-8"))["soils"]
    database = yaml.safe_load((ROOT / "data/geotechnical/geotech_database.yaml").read_text(encoding="utf-8"))
    row_ids = {r["row_id"] for r in database["parameters"]}
    assert all(set(s["parameters"].values()) <= row_ids for s in soils)
    row = {r["path"]: r for r in builder.build_register()["rows"] if r["path"]}[path]
    assert row["category"] == "Soil"
    # Onsøy Unit II clay, generic GoM NC clay and Øysand Unit II (#7414).
    assert row["count"] == len(soils) == 3
    assert row["status"] == "populated"
    assert row["provenance"] == "row_id per parameter resolved in data/geotechnical/geotech_database.yaml"


def test_mudmat_soil_reference_to_a_missing_database_row_is_refused(builder, tmp_path):
    for relative in ("data/mudmat_soil/data.json", "data/geotechnical/geotech_database.yaml"):
        target = tmp_path / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes((ROOT / relative).read_bytes())
    data_path = tmp_path / "data/mudmat_soil/data.json"
    data = json.loads(data_path.read_text(encoding="utf-8"))
    data["soils"][0]["parameters"]["su_pa"] = "P99"
    data_path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="P99"):
        builder.count_input(tmp_path, "data/mudmat_soil/data.json", "soils")


# #7315: the DNV-RP-F105 (2006) Sec. 7 pipe-soil stiffness catalogue is a register row.
def test_pipe_soil_dynamic_stiffness_catalogue_is_registered_and_recounted(builder):
    path = "data/pipe_soil_dynamic_stiffness/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    # Tables 7-5 and 7-6: three sand and six clay classes.
    assert rows[0]["category"] == "Soil"
    assert rows[0]["count"] == len(records) == 9


# #7314: the ITTC 7.5-02-01-03 (2011) Tables 3, 4 and Appendix B seawater catalogue is a register row.
def test_seawater_properties_catalogue_is_registered_and_recounted(builder):
    path = "data/seawater_properties/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    assert all(r["status"] == "cited" for r in records)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Metocean"
    # Table 3: 1 to 30 degC in 1 degC steps; Table 4: 15 degC, 10 to 40 g/kg in 1 g/kg steps;
    # Appendix B: the whole-degree rows 31 to 50 degC.
    assert row["count"] == len(records) == 81
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


# #7314: the DNV-RP-C205 (2010) Sec. 6.7.4.2 marine growth catalogue is a register row.
def test_marine_growth_catalogue_is_registered_and_recounted(builder):
    path = "data/marine_growth/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    # Two latitude bands x two elevation zones.
    assert rows[0]["category"] == "Metocean"
    assert rows[0]["count"] == len(records) == 4
    assert rows[0]["status"] == "populated"


# #7291: the flexible riser configuration catalogue is a register row with recounted, cited records.
def test_flexible_riser_configuration_catalogue_is_registered_and_recounted(builder):
    path = "data/flexible_riser_configurations/data.json"
    records = json.loads((ROOT / path).read_text(encoding="utf-8"))["records"]
    citations = yaml.safe_load(
        (ROOT / "data/flexible_riser_configurations/sources.yml").read_text(encoding="utf-8"))["citations"]
    assert all(r["status"] == "cited" and r["citation_id"] in citations for r in records)
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Flexible riser configurations"
    assert row["selector"] == "records"
    # Orcina A01 catenary, lazy wave, steep wave and pliant wave (two rows); A02 lazy-S, steep-S and pliant-S
    # (East and West rows for steep-S and pliant-S).
    assert row["count"] == len(records) == 10
    assert row["unit"] == "configuration records"
    assert row["status"] == "populated"
    assert row["provenance"] == "citation_id per row resolved in sources.yml"


def test_record_with_unresolved_citation_id_stops_generation(builder, inputs):
    path = inputs / "data/flexible_riser_configurations/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["records"][0]["citation_id"] = "missing-citation"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-citation"):
        builder.build_register(inputs)


# #7320: the anchor holding-capacity method rows are a Soil register row; every established row's
# source_id resolves in sources.yml and the one without a source is the not-established method.
def test_anchor_methods_are_registered_with_resolved_source_ids(builder):
    path = "data/anchors/data.json"
    methods = json.loads((ROOT / path).read_text(encoding="utf-8"))["methods"]
    sources = yaml.safe_load((ROOT / "data/anchors/sources.yml").read_text(encoding="utf-8"))["sources"]
    established = [m for m in methods if m["status"] == "implemented"]
    assert {m["source_id"] for m in established} <= set(sources)
    assert all(sources[m["source_id"]]["locators"][m["id"]] == m["locator"] for m in established)
    assert [m["id"] for m in methods if m["source_id"] is None] == ["dynamically_installed"]
    rows = [r for r in builder.build_register()["rows"] if r["path"] == path]
    assert len(rows) == 1
    row = rows[0]
    assert row["category"] == "Soil"
    assert row["selector"] == "methods"
    # Drag embedment (NAVFAC SP-2209), suction caisson (DNV-RP-E303), plate (DNV-RP-E302),
    # plus dynamically installed, not established.
    assert row["count"] == len(methods) == 4
    assert len(established) == 3
    assert row["unit"] == "anchor method rows"
    assert row["status"] == "populated"
    assert row["provenance"] == "source_id and locator per cited row resolved in sources.yml"


def test_anchor_unresolved_source_id_stops_generation(builder, inputs):
    path = inputs / "data/anchors/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["methods"][0]["source_id"] = "missing-source"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="missing-source"):
        builder.build_register(inputs)


def test_anchor_implemented_row_without_source_id_stops_generation(builder, inputs):
    path = inputs / "data/anchors/data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["methods"][0]["source_id"] = None
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="drag_embedment has no source"):
        builder.build_register(inputs)


@pytest.mark.parametrize("locator", [None, "", " ", "wrong section", True, 0, [], {}])
def test_anchor_requires_matching_locator(builder, tmp_path, locator):
    directory = tmp_path / "data/anchors"
    shutil.copytree(ROOT / "data/anchors", directory)
    path = directory / "sources.yml"
    sources = yaml.safe_load(path.read_text(encoding="utf-8"))
    locators = sources["sources"]["dnv_rp_e302"]["locators"]
    if locator is None:
        del locators["vertically_loaded_plate"]
    else:
        locators["vertically_loaded_plate"] = locator
    path.write_text(yaml.safe_dump(sources), encoding="utf-8")
    with pytest.raises(ValueError, match="vertically_loaded_plate"):
        builder.count_input(tmp_path, "data/anchors/data.json", "methods")


@pytest.mark.parametrize("defect", ["empty", "duplicate", "status", "source_ids", "blank_locator"])
def test_anchor_invalid_methods_stop_generation(builder, tmp_path, defect):
    directory = tmp_path / "data/anchors"
    shutil.copytree(ROOT / "data/anchors", directory)
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    methods = data["methods"]
    if defect == "empty":
        methods.clear()
    elif defect == "duplicate":
        methods.append(methods[0])
    elif defect == "status":
        methods[0]["status"] = False
    elif defect == "source_ids":
        for method in methods:
            method["source_ids"] = []
        methods[0]["source_id"] = None
    else:
        methods[0]["locator"] = " "
        source = directory / "sources.yml"
        sources = yaml.safe_load(source.read_text(encoding="utf-8"))
        sources["sources"]["navfac_sp2209"]["locators"]["drag_embedment"] = " "
        source.write_text(yaml.safe_dump(sources), encoding="utf-8")
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="methods|drag_embedment"):
        builder.count_input(tmp_path, "data/anchors/data.json", "methods")


@pytest.mark.parametrize("row, source", [
    ({"citation_ids": ["s1"]}, None),
    ({"citation_ids": {"s1": None}}, {}),
    ({"citation_ids": ["s1", "s1"]}, {}),
    ({"citation_ids": [["s1"]]}, {}),
    (None, {}),
])
def test_plural_citations_require_objects_and_unique_string_ids(builder, tmp_path, row, source):
    # Synthetic records using the floating host schema's citation_ids constraints.
    schema = {"properties": {"records": {"items": {"properties": {"citation_ids": {}}}}}}
    (tmp_path / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    (tmp_path / "data.json").write_text(json.dumps({"records": [row]}), encoding="utf-8")
    (tmp_path / "sources.yml").write_text(yaml.safe_dump({"citations": {"s1": source}}), encoding="utf-8")
    with pytest.raises(ValueError, match="citation_ids"):
        builder.count_input(tmp_path, "data.json", "records")


_PLAIN_SOURCES = "citations:\n  s1: {}\n  s2: {}\n"


# Follow-up to #8037 (after-merge read): each bad citation_ids input is refused, never passed or crashed.
@pytest.mark.parametrize("records, sources, match", [
    ([{"id": "a", "citation_ids": "s1"}], "citations:\n  s: {}\n  '1': {}\n", "list of unique non-blank"),
    ([{"id": "a", "citation_ids": "s1"}], _PLAIN_SOURCES, "list of unique non-blank"),
    ([{"id": "a", "citation_ids": [None]}], "citations:\n  - {title: t}\n", "list of unique non-blank"),
    ([{"id": "a", "citation_ids": [None]}], _PLAIN_SOURCES, "list of unique non-blank"),
    ([{"id": "a", "citation_ids": float("nan")}], _PLAIN_SOURCES, "list of unique non-blank"),
    ([{"id": "a", "citation_ids": [float("nan")]}], _PLAIN_SOURCES, "list of unique non-blank"),
    ([{"id": "a", "citation_ids": True}], _PLAIN_SOURCES, "list of unique non-blank"),
    ([{"id": "a", "citation_ids": [True]}], _PLAIN_SOURCES, "list of unique non-blank"),
    ([{"id": "a", "citation_ids": [1, "x"]}], _PLAIN_SOURCES, "list of unique non-blank"),
    ([{"id": "a", "citation_ids": [""]}], "citations:\n  '': {}\n", "list of unique non-blank"),
    ([{"id": "a", "citation_ids": ["  "]}], "citations:\n  '  ': {}\n", "list of unique non-blank"),
    ([{"id": "a", "citation_ids": [""]}], "citations:\n  - {id: ''}\n", "list of unique non-blank"),
    ([{"id": "a", "citation_ids": ["s1", ""]}], "citations:\n  s1: {}\n  '': {}\n", "list of unique non-blank"),
    (["s1"], _PLAIN_SOURCES, "record 0 must be a mapping"),
    ([{"id": "a", "citation_ids": ["s1"]}], "citations: s1\n", "citations mapping or list"),
    ([{"id": "a", "citation_ids": ["s1"]}], "other: 1\n", "citations mapping or list"),
])
def test_citation_ids_refuses_every_bad_input(builder, tmp_path, records, sources, match):
    schema = {"properties": {"records": {"items": {"properties": {"id": {}, "citation_ids": {}}}}}}
    (tmp_path / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    (tmp_path / "data.json").write_text(json.dumps({"records": records}), encoding="utf-8")
    (tmp_path / "sources.yml").write_text(sources, encoding="utf-8")
    with pytest.raises(ValueError, match=match):
        builder.count_input(tmp_path, "data.json", "records")


# The accepted domain still passes: dict-form and list-form sources, first and last rows.
@pytest.mark.parametrize("sources", [_PLAIN_SOURCES, "citations:\n  - {id: s1}\n  - {id: s2}\n  - {title: t}\n"])
def test_citation_ids_accepts_resolved_string_lists(builder, tmp_path, sources):
    schema = {"properties": {"records": {"items": {"properties": {"id": {}, "citation_ids": {}}}}}}
    (tmp_path / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    rows = [{"id": "a", "citation_ids": ["s1", "s2"]}, {"id": "b", "citation_ids": ["s2"]}]
    (tmp_path / "data.json").write_text(json.dumps({"records": rows}), encoding="utf-8")
    (tmp_path / "sources.yml").write_text(sources, encoding="utf-8")
    assert builder.count_input(tmp_path, "data.json", "records") == (
        2, "citation_ids per row resolved in sources.yml", "populated")


@pytest.mark.parametrize("text", ["", "null\n", "[]\n", "- s1\n", "scalar\n"])
@pytest.mark.parametrize("field", ["citation_ids", "citation_id"])
def test_records_sources_yml_root_must_be_a_mapping(builder, tmp_path, text, field):
    # Second-reader round 2, point 2: an empty sources.yml loads as None.
    schema = {"properties": {"records": {"items": {"properties": {field: {}}}}}}
    (tmp_path / "schema.json").write_text(json.dumps(schema), encoding="utf-8")
    row = {"citation_ids": ["s1"]} if field == "citation_ids" else {"citation_id": "s1"}
    (tmp_path / "data.json").write_text(json.dumps({"records": [row]}), encoding="utf-8")
    (tmp_path / "sources.yml").write_text(text, encoding="utf-8")
    with pytest.raises(ValueError, match="sources.yml must be a mapping"):
        builder.count_input(tmp_path, "data.json", "records")
