"""Value checks for the riser capability inventory and its generated page."""
from __future__ import annotations

import copy
import csv
import datetime
import importlib.util
import json
import sys
from pathlib import Path

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "riser_capability" / "build_riser_inventory.py"
_spec = importlib.util.spec_from_file_location("build_riser_inventory", SCRIPT)
builder = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(builder)

EXPECTED_TYPES = {
    "drilling", "completion_workover", "ttr", "scr", "slwr", "flexible",
    "hybrid_tower_slor", "buoyancy_supported",
}


@pytest.fixture(scope="module")
def inventory() -> dict:
    return builder.load_inventory()


def _write(data: dict, tmp_path: Path) -> Path:
    path = tmp_path / "riser_types.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return path


def test_every_requested_riser_type_has_one_entry(inventory):
    assert {entry["id"] for entry in inventory["riser_types"]} == EXPECTED_TYPES


def test_status_counts_match_the_repository(inventory):
    counts: dict[str, int] = {}
    for entry in inventory["riser_types"]:
        counts[entry["status"]] = counts.get(entry["status"], 0) + 1
    assert counts == {"static_screen": 4, "components_only": 3, "absent": 1}


def test_record_counts_agree_with_an_independent_recount(inventory):
    paths = {row["id"]: ROOT / row["path"] for row in inventory["databases"]}
    with paths["riser_stackup"].open(encoding="utf-8", newline="") as handle:
        stackup = len(list(csv.DictReader(handle)))
    assert builder.record_count(paths["riser_stackup"]) == stackup == 84
    with paths["config_catalog"].open(encoding="utf-8", newline="") as handle:
        catalog = len(list(csv.DictReader(handle)))
    assert builder.record_count(paths["config_catalog"]) == catalog == 42
    line_pipe = json.loads(paths["line_pipe"].read_text(encoding="utf-8"))["records"]
    assert builder.record_count(paths["line_pipe"]) == len(line_pipe)


@pytest.mark.parametrize("path", [
    None, True, np.bool_(False), np.ma.masked, float("nan"), 1j, np.int64(1),
    np.uint32(1), datetime.timedelta(days=1), np.timedelta64(1, "D"),
    datetime.datetime(2025, 1, 1), np.datetime64("2025-01-01"), "bad\x00path",
])
def test_record_count_requires_a_path(path):
    with pytest.raises(TypeError, match="path"):
        builder.record_count(path)


def test_record_count_rejects_unterminated_csv_field(tmp_path):
    path = tmp_path / "catalogue.csv"
    path.write_text('name,unit,note\na,,"unfinished\n', encoding="utf-8")
    with pytest.raises(csv.Error):
        builder.record_count(path)


def test_an_empty_catalogue_is_not_reported_as_populated():
    assert builder.population(0).startswith("empty")
    assert builder.population(3) == "populated"
    assert builder.population(None) == "format not counted"


def test_a_missing_path_is_rejected(inventory, tmp_path):
    broken = copy.deepcopy(inventory)
    broken["riser_types"][0]["modules"].append("src/digitalmodel/does_not_exist.py")
    with pytest.raises(ValueError, match="does not exist"):
        builder.load_inventory(_write(broken, tmp_path))


def test_an_absent_capability_cannot_list_modules(inventory, tmp_path):
    broken = copy.deepcopy(inventory)
    target = next(e for e in broken["riser_types"] if e["status"] == "absent")
    target["modules"] = ["src/digitalmodel/drilling_riser/stackup.py"]
    with pytest.raises(ValueError, match="absent capability"):
        builder.load_inventory(_write(broken, tmp_path))


def test_an_unknown_database_reference_is_rejected(inventory, tmp_path):
    broken = copy.deepcopy(inventory)
    broken["riser_types"][0]["databases"].append("no_such_table")
    with pytest.raises(ValueError, match="unknown database"):
        builder.load_inventory(_write(broken, tmp_path))


def test_excluded_folders_record_own_work_and_unstated_remaining_fields(inventory):
    for item in inventory["excluded_model_folders"]["paths"]:
        fields = builder.provenance_fields(ROOT / item / "PROVENANCE.md")
        assert set(fields) == set(builder.PROVENANCE_FIELDS), item
        assert fields["Origin class"] == "own work", item
        assert "own work" in fields["Source statement"], item
        for field in ("Date", "Basis", "Permitted use"):
            assert fields[field].startswith("not stated"), (item, field)


def test_a_single_stated_provenance_field_is_detected(tmp_path):
    source = ROOT / "docs/domains/orcaflex/risers/production/PROVENANCE.md"
    text = source.read_text(encoding="utf-8").replace(
        "## Basis\n\nnot stated", "## Basis\n\npublic benchmark", 1)
    path = tmp_path / "PROVENANCE.md"
    path.write_text(text, encoding="utf-8")
    fields = builder.provenance_fields(path)
    assert fields["Basis"] == "public benchmark"
    assert fields["Date"].startswith("not stated")


@pytest.mark.parametrize(("field", "replacement"), [
    ("Date", "public benchmark"),
    ("Basis", "public benchmark"),
    ("Permitted use", "public benchmark"),
    ("Origin class", "third-party"),
    ("Source statement", None),
    ("Source statement", "not recorded as own work"),
])
def test_load_inventory_rejects_unsupported_provenance(inventory, tmp_path, field, replacement):
    folder = tmp_path / "models"
    folder.mkdir()
    source = ROOT / "docs/domains/orcaflex/risers/production/PROVENANCE.md"
    lines = source.read_text(encoding="utf-8").splitlines()
    index = lines.index(f"## {field}")
    body = next(i for i in range(index + 1, len(lines)) if lines[i].strip())
    if replacement is None:
        del lines[index:body + 1]
    else:
        lines[body] = replacement
    (folder / "PROVENANCE.md").write_text("\n".join(lines) + "\n", encoding="utf-8")
    changed = copy.deepcopy(inventory)
    changed["excluded_model_folders"]["paths"] = [str(folder)]
    with pytest.raises(ValueError, match=field):
        builder.load_inventory(_write(changed, tmp_path))


def test_flexible_line_type_examples_are_not_listed_under_steel_risers(inventory):
    entries = {entry["id"]: entry for entry in inventory["riser_types"]}
    for steel in ("scr", "slwr"):
        assert not [p for p in entries[steel]["public_solver_examples"] if "/A01/" in p or "a01_" in p]
    line_types = (ROOT / "docs/domains/orcaflex/examples/modular/A01/A01 Catenary riser"
                  / "includes/05_line_types.yml").read_text(encoding="utf-8")
    assert "flexible" in line_types
    assert any("A01 Catenary riser" in p for p in entries["flexible"]["public_solver_examples"])


def test_issue_references_are_links(inventory):
    text = builder.render(inventory)
    assert "[#3942]" not in text  # the tracker is not listed as an open slice
    assert "[#3944](https://github.com/vamseeachanta/digitalmodel/issues/3944)" in text


def test_generated_page_is_current_and_carries_no_run_approval_wording(inventory):
    text = builder.render(inventory)
    assert builder.OUTPUT.read_text(encoding="utf-8") == text
    lowered = text.lower()
    assert "cleared to run" not in lowered and "approved to run" not in lowered
    assert "## Reproduce" in text


def test_inventory_paths_are_owned_and_executed_by_the_subsea_gate(monkeypatch):
    spec = importlib.util.spec_from_file_location(
        "detect_touched_domains", ROOT / "scripts" / "ci" / "detect_touched_domains.py")
    detector = importlib.util.module_from_spec(spec)
    monkeypatch.setitem(sys.modules, spec.name, detector)
    spec.loader.exec_module(detector)
    domains = detector.parse_domains(ROOT / "tests" / "DOMAINS.md")
    for path in ("tests/riser_capability/test_riser_inventory.py",
                 "data/riser_capability/riser_types.yml",
                 "scripts/riser_capability/build_riser_inventory.py",
                 "docs/domains/risers/riser-capability-inventory.md"):
        selected = detector.touched_domains([path], domains)
        assert "subsea" in {domain.name for domain in selected}, path
    gates = yaml.safe_load((ROOT / ".claude" / "quality-gates.yaml").read_text(encoding="utf-8"))["gates"]
    assert "tests/riser_capability/" in gates["tests-subsea"]["test_roots"]
    assert " tests/riser_capability/ " in gates["tests-subsea"]["command"]


@pytest.mark.parametrize("key", ["modules", "tests", "worked_configurations"])
def test_blank_evidence_path_is_rejected(inventory, tmp_path, key):
    changed = copy.deepcopy(inventory)
    changed["riser_types"][0][key] = [""]
    with pytest.raises(ValueError, match=key):
        builder.load_inventory(_write(changed, tmp_path))


def test_excluded_model_cannot_be_worked_evidence(inventory, tmp_path):
    changed = copy.deepcopy(inventory)
    folder = next(p for p in changed["excluded_model_folders"]["paths"] if p.endswith("/drilling"))
    model = next((ROOT / folder).rglob("*.yml"))
    changed["riser_types"][0]["worked_configurations"] = [str(model.relative_to(ROOT))]
    with pytest.raises(ValueError, match="excluded"):
        builder.load_inventory(_write(changed, tmp_path))


@pytest.mark.parametrize("records", [[None], "N/A", [{}]])
def test_missing_json_records_cannot_populate_catalogue(tmp_path, records):
    path = tmp_path / "catalogue.json"
    path.write_text(json.dumps({"records": records}), encoding="utf-8")
    with pytest.raises(ValueError, match="records"):
        builder.record_count(path)
