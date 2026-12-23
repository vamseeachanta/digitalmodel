"""Structural model registry: entries load, files exist and numbers match the sacinp."""

import copy

import numpy as np
import pytest

from digitalmodel.orcaflex.sacs_matched_case import check_converted_model, tally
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
def test_recorded_matched_case_tally_holds(entry):
    recorded = entry["checks"]["matched_case"]
    checks = check_converted_model(entry_file(entry, "sacinp"), entry_file(entry, "orcaflex_yml"))
    assert tally(checks) == recorded


def test_tripod_records_unsupported_checks_separately():
    # 3 x 500 + 0.5 x 24.24653377 = 1512.12326689 kN
    entry = get_entry("sacs-tripod-test")
    assert entry["checks"]["matched_case"]["unsupported"] == 2
    assert entry["applied_vertical_load_kn"] == pytest.approx(1512.1233, abs=5e-5)


def _tripod():
    return copy.deepcopy(get_entry("sacs-tripod-test"))


def test_zero_applied_load_is_a_mismatch():
    entry = _tripod()
    entry["applied_vertical_load_kn"] = 0.0
    assert any("applied_vertical_load_kn" in p for p in verify_entry(entry))


@pytest.mark.parametrize("corners", [[[-7.0, -12.12, -45.0], []], [[-7.0, -12.12], [14.0, 12.12, 12.0]],
                                     [[-7.0, -12.12, -45.0]], "box", [[-7.0, -12.12, -45.0], [14.0, 12.12, "x"]]])
def test_short_or_malformed_bounding_box_is_a_mismatch(corners):
    entry = _tripod()
    entry["bounding_box_m"] = corners
    assert any("bounding_box_m" in p for p in verify_entry(entry))


def test_wrong_upper_corner_is_a_mismatch():
    entry = _tripod()
    entry["bounding_box_m"] = [[-7.0, -12.12, -45.0], [14.0, 12.12, 11.0]]
    assert any("bounding_box_m" in p for p in verify_entry(entry))


@pytest.mark.parametrize("key", ["structural_mass_t", "applied_vertical_load_kn", "member_mass_t"])
def test_nan_numbers_are_mismatches(key):
    entry = _tripod()
    entry[key] = float("nan")
    assert any(key in p for p in verify_entry(entry))


def test_numpy_scalars_are_accepted():
    entry = _tripod()
    entry["node_count"], entry["member_count"] = np.int32(6), np.int64(9)
    entry["structural_mass_t"] = np.float32(210.6541)
    entry["bounding_box_m"] = np.array(entry["bounding_box_m"], dtype=np.float64)
    assert verify_entry(entry) == []


def test_boolean_count_is_a_mismatch():
    entry = _tripod()
    entry["plate_count"] = True
    assert any("plate_count" in p for p in verify_entry(entry))


@pytest.mark.parametrize("key", ["applied_vertical_load_kn", "plate_count", "member_mass_t"])
def test_registry_entry_missing_a_number_is_rejected(tmp_path, key):
    import yaml

    from digitalmodel.orcaflex.structural_model_registry import REGISTRY_PATH

    doc = yaml.safe_load(REGISTRY_PATH.read_text())
    del doc["models"][0][key]
    path = tmp_path / "r.yml"
    path.write_text(yaml.safe_dump(doc))
    with pytest.raises(ValueError, match="missing"):
        load_registry(path)


def test_tripod_entry_records_provenance():
    entry = get_entry("sacs-tripod-test")
    assert entry["source"]["licence"] == "MIT" and len(entry["source"]["commit"]) == 40
    assert entry["converter"]["commit"].startswith("2978783b")
    assert entry["checks"]["orcaflex_statics"] == "not run"
    assert entry_file(entry, "upstream_licence").read_text().startswith("MIT License")


def test_malformed_registry_is_rejected(tmp_path):
    path = tmp_path / "r.yml"
    path.write_text("models:\n  - id: x\n    structure_type: frame\n")
    with pytest.raises(ValueError, match="missing"):
        load_registry(path)
