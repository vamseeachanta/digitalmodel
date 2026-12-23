"""Structural model registry: entries load, files exist and numbers match the sacinp."""

import pytest

from digitalmodel.orcaflex.sacs_matched_case import all_passed, check_converted_model
from digitalmodel.orcaflex.structural_model_registry import (
    entry_file,
    get_entry,
    load_registry,
    verify_entry,
)


@pytest.mark.parametrize("entry", load_registry(), ids=lambda e: e["id"])
def test_entry_matches_its_sacinp(entry):
    assert verify_entry(entry) == []


@pytest.mark.parametrize("entry", load_registry(), ids=lambda e: e["id"])
def test_recorded_matched_case_status_holds(entry):
    if entry["checks"].get("matched_case") != "passed":
        pytest.skip("no matched-case claim")
    checks = check_converted_model(entry_file(entry, "sacinp"), entry_file(entry, "orcaflex_yml"))
    assert all_passed(checks)


def test_tripod_entry_records_provenance():
    entry = get_entry("sacs-tripod-test")
    assert entry["source"]["licence"] == "MIT" and len(entry["source"]["commit"]) == 40
    assert entry["converter"]["commit"].startswith("2978783b")
    assert entry["checks"]["orcaflex_statics"] == "not run"


def test_malformed_registry_is_rejected(tmp_path):
    path = tmp_path / "r.yml"
    path.write_text("models:\n  - id: x\n    structure_type: frame\n")
    with pytest.raises(ValueError, match="missing"):
        load_registry(path)
