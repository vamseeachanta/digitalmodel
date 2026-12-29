# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Audit the complete revision B manifest outside the files it hashes."""

import hashlib
import json
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = "docs/reports/modules/air_gap"
BASE = "caee20485da1a78ef6daa8ad2e6eaf00c54eeb5d"


def test_revision_b_manifest_against_baseline():
    """Check all 17 files against both deliveries, including the builder and kit."""
    git = ["git", "-C", str(ROOT)]
    if subprocess.run([*git, "cat-file", "-e", f"{BASE}^{{commit}}"], capture_output=True).returncode:
        if subprocess.check_output([*git, "rev-parse", "--is-shallow-repository"]).strip() == b"true":
            pytest.skip(f"shallow checkout lacks {BASE}")
        pytest.fail(f"missing reviewed baseline {BASE}")

    manifest = f"{REPORT}/manifest.json"
    before = json.loads(subprocess.check_output([*git, "show", f"{BASE}:{manifest}"]))
    after = json.loads((ROOT / manifest).read_bytes())
    assert after["reviewed_source_revision"] == BASE

    deliveries = []
    for record in (before, after):
        digests = {
            **record["sources"],
            **{f"{REPORT}/{name}": digest for name, digest in record["artifacts"].items()},
            record["generator"]: record["generator_sha256"],
            record["kit"]: record["kit_sha256"],
        }
        assert len(digests) == 17
        deliveries.append(digests)

    baseline, revised = deliveries
    assert baseline.keys() == revised.keys()
    for path in baseline:
        original = subprocess.check_output([*git, "show", f"{BASE}:{path}"])
        assert hashlib.sha256(original).hexdigest() == baseline[path], path
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == revised[path], path

    # The engine, inputs, results.json and all other unlisted files must be identical.
    assert {path for path in revised if revised[path] != baseline[path]} == {
        "src/digitalmodel/asset_integrity/air_gap_example.py",
        "tests/asset_integrity/test_air_gap_example_platform.py",
        "tests/reporting/test_air_gap_module_report.py",
        "scripts/reports/build_air_gap_module_report.py",
        f"{REPORT}/changes.json",
        f"{REPORT}/index.html",
    }
