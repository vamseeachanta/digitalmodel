"""Counts and diagnostics of the test-vector coverage audit, on small synthetic trees."""
import importlib.util
import json
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location(
    "audit_test_vector_coverage", ROOT / "scripts/validation/audit_test_vector_coverage.py")
audit_module = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(audit_module)

COMPLETE = {
    "id": "case-1", "inputs": {"x": 1.0}, "outputs": {"y": 2.0},
    "input_units": {"x": "m"}, "output_units": {"y": "m"},
    "source_url": "https://example.org/a", "printed_page": "1-1",
    "absolute_tolerance": {"y": 0.05}, "tolerance_basis": "half the last printed place",
    "use_as_test": True,
}


def write(root, name, content):
    path = root / name
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content if isinstance(content, str) else yaml.safe_dump(content),
                    encoding="utf-8")


def vectors(source_type, *records):
    return {"source_type": source_type, "worked_examples": list(records)}


def problems(summary):
    return {item["record"]: item["problem"] for item in summary["diagnostics"]}


def test_counts_separate_literature_from_records_taken_from_code(tmp_path):
    bare = {"inputs": {"x": 1}, "outputs": {"y": 2}, "use_as_test": True}
    write(tmp_path, "structural/book.yaml", vectors("textbook", COMPLETE, bare))
    write(tmp_path, "structural/code.yaml", vectors("python", bare, {**bare, "use_as_test": False}))
    summary = audit_module.audit(tmp_path)
    assert summary["domains"]["structural"] == {
        "records": 4, "test_enabled": 3, "literature_test_enabled": 2,
        "complete_metadata": 1, "without_id": 3,
    }
    assert summary["records_by_source_type"] == {"python": 2, "textbook": 2}
    assert summary["literature_targets"]["structural"] == {
        "target": 10, "found": 2, "met": False}
    assert summary["literature_targets"]["hydrodynamics"]["found"] == 0
    assert summary["records_missing_metadata"]["tolerance"] == 3
    assert summary["diagnostics"] == []


@pytest.mark.parametrize("dropped,name", [
    ("inputs", "inputs"), ("outputs", "outputs"), ("input_units", "units"),
    ("output_units", "units"), ("source_url", "source"), ("printed_page", "page_or_table"),
    ("absolute_tolerance", "tolerance"), ("tolerance_basis", "tolerance_basis"),
])
def test_each_missing_declaration_is_named(dropped, name):
    record = {key: value for key, value in COMPLETE.items() if key != dropped}
    assert audit_module.missing_metadata(COMPLETE, {}) == []
    assert audit_module.missing_metadata(record, {}) == [name]


def test_zero_tolerance_counts_as_declared():
    assert audit_module.missing_metadata({**COMPLETE, "absolute_tolerance": 0.0}, {}) == []


def test_malformed_records_are_reported_not_dropped(tmp_path):
    write(tmp_path, "a/one.yaml", vectors("textbook", COMPLETE))
    write(tmp_path, "b/two.yaml", vectors("textbook", COMPLETE, "text",
                                          {**COMPLETE, "id": "x", "use_as_test": "yes"}))
    write(tmp_path, "c/shape.yaml", {"worked_examples": {"not": "a list"}})
    write(tmp_path, "c/other.yaml", {"test_cases": []})
    write(tmp_path, "c/list.yaml", [1, 2])
    summary = audit_module.audit(tmp_path)
    assert problems(summary) == {
        "b/two.yaml#2": "record is not a mapping",
        "b/two.yaml#3": "use_as_test is not true or false",
        "c/shape.yaml": "worked_examples is not a list",
        "c/other.yaml": "no worked_examples list",
        "c/list.yaml": "top level is not a mapping",
        "a/one.yaml#1, b/two.yaml#1": "duplicate id case-1",
    }
    assert summary["total"]["records"] == 3
    assert summary["total"]["test_enabled"] == 2


def test_unreadable_file_fails_and_is_named(tmp_path, capsys):
    write(tmp_path, "a/good.yaml", vectors("textbook", COMPLETE))
    write(tmp_path, "a/bad.yaml", "worked_examples: [")
    assert audit_module.main(["--root", str(tmp_path)]) == 1
    printed = json.loads(capsys.readouterr().out)
    assert printed["unreadable_files"] == ["a/bad.yaml"]
    assert printed["total"]["records"] == 1


def test_empty_root_fails(tmp_path, capsys):
    assert audit_module.main(["--root", str(tmp_path)]) == 1
    assert "no YAML fixture files" in json.loads(capsys.readouterr().out)["error"]


def test_output_is_repeatable_and_omits_free_text(tmp_path, capsys):
    write(tmp_path, "a/one.yaml", vectors(
        "textbook", {**COMPLETE, "notes": "private remark", "derivation": "long text"}))
    outputs = []
    for _ in range(2):
        assert audit_module.main(["--root", str(tmp_path)]) == 0
        outputs.append(capsys.readouterr().out)
    assert outputs[0] == outputs[1]
    assert "private remark" not in outputs[0] and "long text" not in outputs[0]
    assert str(tmp_path) not in outputs[0]


def test_repository_fixtures_are_readable():
    summary = audit_module.audit(audit_module.DEFAULT_ROOT)
    assert summary["unreadable_files"] == []
    assert summary["domains"]["naval_architecture"]["complete_metadata"] >= 2
    assert all(" id " not in item["problem"] for item in summary["diagnostics"])
