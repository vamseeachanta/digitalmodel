# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Revision G of the well_access report: H6, recovery_comparison.compare_recovery (#7860, F5).

Three synthetic fields in play P (two dry-tree, one subsea) and one subsea field
in play Q are compared. The hand values are written out here from the pooling
rule; they are not read back from the module.
"""
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORT = ROOT / "docs/reports/modules/well_access"
SCRIPT = ROOT / "scripts/reports/build_well_access_module_report.py"

# name: (oil per well bbl, oil per well-year bbl, recovery factor)
# A: 30e6 / 10 = 3e6, / 10 years = 3e5, 30e6 / 100e6 = 0.30
# B: 8e6 / 4 = 2e6, 2e5, 8e6 / 40e6 = 0.20
# C: 5e6 / 5 = 1e6, 1e5, 5e6 / 50e6 = 0.10
# D: 6e6 / 4 = 1.5e6, 1.5e5, 6e6 / 30e6 = 0.20
HAND_ROWS = {"A": (3.0e6, 3.0e5, 0.30), "B": (2.0e6, 2.0e5, 0.20),
             "C": (1.0e6, 1.0e5, 0.10), "D": (1.5e6, 1.5e5, 0.20)}
# Play P pools the dry-tree fields: (30e6 + 6e6) / (10 + 4) = 36e6 / 14 bbl per well,
# against the subsea 8e6 / 4 = 2e6: ratio 36 / 28 = 9 / 7. The mean of the
# per-well values, (3e6 + 1.5e6) / 2 / 2e6 = 1.125, is not the pooled ratio.
HAND_RATIO = {"Play P": 9 / 7}


def builder():
    spec = importlib.util.spec_from_file_location("well_access_report_g", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def check(result):
    assert [r["name"] for r in result["rows"]] == sorted(HAND_ROWS)
    for r in result["rows"]:
        per_well, per_year, rf = HAND_ROWS[r["name"]]
        assert r["cum_per_well_bbl"] == pytest.approx(per_well, rel=1e-12)
        assert r["cum_per_well_year_bbl"] == pytest.approx(per_year, rel=1e-12)
        assert r["recovery_factor"] == pytest.approx(rf, rel=1e-12)
    assert result["within_play_dry_to_subsea_ratio"] == pytest.approx(HAND_RATIO, rel=1e-12)
    assert result["architecture_effect_separable"] is True
    assert result["undefined_ratio_plays"] == []
    assert result["production_scope"] == "field"
    # One caveat only: play Q holds the subsea architecture alone. Every field
    # has an OOIP that is not a lower bound and the same producing age.
    assert len(result["caveats"]) == 1
    assert result["caveats"][0].startswith("architecture and play are confounded in Play Q")


def fresh():
    from dataclasses import asdict

    from digitalmodel.well_access.models import AccessClass
    from digitalmodel.well_access.recovery_comparison import FieldRecord, compare_recovery

    fields = [FieldRecord(**{**f, "access_class": AccessClass(f["access_class"])})
              for f in builder().RECOVERY_COMPARISON]
    out = asdict(compare_recovery(fields))
    return json.loads(json.dumps(out, default=str))


def test_delivered_results_match_h6():
    results = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    check(results["recovery_comparison"])


def test_fresh_run_matches_h6():
    check(fresh())


def test_report_binds_recovery_comparison_as_revision_g():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    assert "src/digitalmodel/well_access/recovery_comparison.py" in manifest["sources"]
    html = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "[H6]" in html and "Play P: 1.29" in html
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    assert "G" in [entry["revision"] for entry in changes]
