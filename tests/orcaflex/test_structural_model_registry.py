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

def test_overflowing_mass_is_a_mismatch():
    entry = _tripod()
    entry["member_mass_t"] = 10**400
    assert any("member_mass_t" in p for p in verify_entry(entry))


@pytest.mark.parametrize("value", [None, {}, {"models": []}, {"models": [None]}])
def test_empty_registry_cannot_pass_by_vacuous_parametrization(tmp_path, value):
    import yaml

    path = tmp_path / "registry.yml"
    path.write_text(yaml.safe_dump(value))
    with pytest.raises(ValueError):
        load_registry(path)


def test_boolean_failed_count_is_not_zero():
    entry = _tripod()
    entry["checks"]["matched_case"]["failed"] = False
    assert any("matched_case" in p for p in verify_entry(entry))


def test_missing_sacinp_is_reported(tmp_path):
    assert any("sacinp" in p for p in verify_entry(_tripod(), tmp_path))


def test_missing_conversion_cannot_validate_a_recorded_tally():
    entry = _tripod()
    del entry["files"]["orcaflex_yml"]
    assert any("orcaflex_yml" in p for p in verify_entry(entry))


def test_registry_tolerances_include_both_endpoints():
    from digitalmodel.orcaflex.structural_model_registry import TOL_BOX_M, TOL_MASS_T

    entry = _tripod()
    # Independent sum of rho pi t (D - t) L for the nine tubes.
    entry["member_mass_t"] = 199.88278638508933 + TOL_MASS_T
    entry["bounding_box_m"][0][0] -= TOL_BOX_M
    assert verify_entry(entry) == []
    entry["bounding_box_m"][0][0] = np.nextafter(entry["bounding_box_m"][0][0], -np.inf)
    assert any("bounding_box_m" in problem for problem in verify_entry(entry))


def test_mapping_keys_are_not_box_coordinates():
    entry = _tripod()
    entry["bounding_box_m"] = [dict.fromkeys(corner) for corner in entry["bounding_box_m"]]
    assert any("bounding_box_m" in p for p in verify_entry(entry))


@pytest.mark.parametrize("key", ["plate_mass_t", "applied_vertical_load_kn"])
def test_negative_quantity_cannot_match_zero(key):
    # The synthetic WF deck has no PLATE or LOAD cards. Both sums are zero.
    entry = get_entry("sacs-wf-local")
    assert entry[key] == 0.0
    entry[key] = -0.0001
    assert any(key in problem for problem in verify_entry(entry))


def test_blank_checks_report_missing_tally():
    entry = get_entry("sacs-wf-local")
    entry["checks"] = None
    assert any("matched_case" in problem for problem in verify_entry(entry))


@pytest.mark.parametrize("key", [None, "sacinp", "orcaflex_yml"])
def test_blank_file_reference_is_a_mismatch(key):
    entry = get_entry("sacs-wf-local")
    if key is None:
        entry["files"] = None
    else:
        entry["files"][key] = None
    assert any((key or "files") in problem for problem in verify_entry(entry))


@pytest.mark.parametrize("key, value", [("source", None), ("id", []), ("id", None)])
def test_registry_rejects_malformed_source_or_id(tmp_path, key, value):
    import yaml

    entry = get_entry("sacs-wf-local")
    entry[key] = value
    path = tmp_path / "registry.yml"
    path.write_text(yaml.safe_dump({"models": [entry]}))
    with pytest.raises(ValueError, match=key):
        load_registry(path)
