# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-count oracle and delivery-integrity checks for the riser_database report (#7854)."""

import csv
import hashlib
import importlib.util
import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.riser_database import (
    DEFAULT_DB_ROOT,
    RiserDatabase,
    RiserDatabaseError,
    get_dnv_safety_class_factor,
)

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_riser_database_module_report.py"
REPORT = ROOT / "docs/reports/modules/riser_database"
DATA = ROOT / "data/riser_database"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("riser_database_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def rows(name):
    with (DATA / f"{name}.csv").open(encoding="utf-8", newline="") as handle:
        return list(csv.DictReader(handle))


def assert_oracle(data):
    assert data["inputs"] == {"smys_mpa": 450.0, "fatigue_damage_per_year": 0.003,
                              "design_life_years": 25.0}
    # Counts written out from the manifest and checked against a plain CSV count.
    expected = {"config_catalog": 42, "standards_crosswalk": 5, "material_sn_scf_dff": 3,
                "riser_stackup": 84, "rig_riser_interface": 10}
    assert data["row_counts"] == expected
    assert {t: len(rows(t)) for t in expected} == expected
    stackups, rigs = rows("riser_stackup"), {r["rig_ref"] for r in rows("rig_riser_interface")}
    linked = [s for s in stackups if s["rig_ref"]]
    assert data["stackups_with_rig_ref"] == len(linked) == 32
    assert data["stackups_rig_ref_resolved"] == sum(s["rig_ref"] in rigs for s in linked) == 32
    assert sum(data["config_riser_types"].values()) == 42
    assert data["dff_by_class"] == {"low": 3.0, "normal": 6.0, "high": 10.0}
    assert data["gamma_sc_by_class"] == {"low": 1.04, "normal": 1.14, "high": 1.26}
    for k, d in {"low": 1 / 3, "normal": 1 / 6, "high": 0.1}.items():
        assert data["allowable_damage_by_class"][k] == pytest.approx(d, rel=1e-12)
    assert data["life_damage"] == pytest.approx(0.075, rel=1e-12)
    for k, r in {"low": 0.225, "normal": 0.45, "high": 0.75}.items():
        assert data["life_damage_ratio_by_class"][k] == pytest.approx(r, rel=1e-12)
    assert data["von_mises_allowable_mpa"] == pytest.approx(301.5, rel=1e-12)
    assert data["von_mises_allowable_two_thirds_mpa"] == pytest.approx(300.0, rel=1e-12)


def test_committed_results_match_hand_counts():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_counts():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["von_mises_allowable_mpa"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


# Code-review findings F1 and F2.

def _db_with_manifest(tmp_path, mutate):
    root = tmp_path / "db"
    shutil.copytree(DEFAULT_DB_ROOT, root)
    manifest = yaml.safe_load((root / "manifest.yaml").read_text(encoding="utf-8"))
    mutate(manifest)
    (root / "manifest.yaml").write_text(yaml.safe_dump(manifest), encoding="utf-8")
    return root


def _drop_sha(m):
    m["tables"]["config_catalog"].pop("sha256")


def _tables_as_list(m):
    m["tables"] = list(m["tables"])


def _entry_as_text(m):
    m["tables"]["config_catalog"] = "config_catalog.csv"


def _sha_as_number(m):
    m["tables"]["config_catalog"]["sha256"] = 5


@pytest.mark.parametrize(
    "mutate", [_drop_sha, _tables_as_list, _entry_as_text, _sha_as_number],
    ids=["sha256 missing", "tables a list", "entry text", "sha256 a number"],
)
def test_malformed_manifest_entry_fails_closed(tmp_path, mutate):
    """F1: a malformed table entry is refused as RiserDatabaseError, not KeyError/TypeError."""
    root = _db_with_manifest(tmp_path, mutate)
    with pytest.raises(RiserDatabaseError) as err:
        RiserDatabase.load(root)
    assert err.value.table in ("manifest", "config_catalog")


@pytest.mark.parametrize("flag", [True, False])
def test_safety_class_factor_refuses_boolean_override(flag):
    """F2: a boolean is not a factor; True had returned gamma_SC = 1.0."""
    with pytest.raises(ValueError, match="override"):
        get_dnv_safety_class_factor("normal", override=flag)


def test_scf_source_in_report():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "1.0 is the neutral module default" in text
    assert "DNV-RP-C203 supplies the methodology only" in text
