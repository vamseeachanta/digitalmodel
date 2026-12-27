# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7114)."""

import hashlib
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_uncertainty_module_report.py"
REPORT = ROOT / "docs/reports/modules/uncertainty"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("uncertainty_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-11):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


def arps(qi, d, b, t):
    """Arps (1945) hyperbolic rate and cumulative, written out independently."""
    q = qi / (1.0 + b * d * t) ** (1.0 / b)
    return q, qi / ((1.0 - b) * d) * (1.0 - (q / qi) ** (1.0 - b))


def assert_oracle(data):
    f = data["fixed"]
    assert f["y"] == [4.5, 5.5, 8.0, 8.5, 11.0]
    close(f["percentiles"]["p10"], 4.9)
    close(f["percentiles"]["p50"], 8.0)
    close(f["percentiles"]["p90"], 10.0)
    coef = {t["input"]: t["coefficient"] for t in f["tornado"]}
    close(coef["a"], 2.0 * math.sqrt(2.0) / math.sqrt(5.3), rel=1e-10)
    close(coef["b"], 0.5 * math.sqrt(2.0) / math.sqrt(5.3), rel=1e-10)
    assert [t["input"] for t in f["tornado"]] == ["a", "b"]
    rho = {x["input"]: x["coefficient"] for x in f["spearman"]}
    close(rho["a"], 1.0)
    close(rho["b"], -0.8)
    s = data["study"]
    runs = s["runs"]
    assert len(runs) == 50
    strata = sorted(math.floor((r["qi"] - 800.0) / 400.0 * 50) for r in runs)
    assert strata == list(range(50))
    for r in runs:
        assert 800.0 <= r["qi"] <= 1200.0 and 0.0005 <= r["decline"] <= 0.002
        q, n = arps(r["qi"], r["decline"], 0.5, 365.0)
        close(r["rate"], q, rel=1e-10)
        close(r["cumulative"], n, rel=1e-10)
    close(s["screening_fraction"], sum(r["rate"] >= 600.0 for r in runs) / 50)
    assert s["percentiles"]["p10"] < s["percentiles"]["p50"] < s["percentiles"]["p90"]


def test_one_sample_hand_value():
    q, n = arps(1000.0, 0.001, 0.5, 365.0)
    assert q == pytest.approx(715.151, abs=5e-4)
    assert n == pytest.approx(2.0e6 * (1.0 - 1.0 / 1.1825))
    assert n == pytest.approx(308668, abs=0.5)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["study"]["runs"][7]["cumulative"] *= 1.001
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


def test_screening_preserves_threshold_above_half_precision_cap(monkeypatch):
    import numpy as np

    from digitalmodel.uncertainty import UncertaintyStudy, run_study
    from digitalmodel.uncertainty.study import BUILTIN_EVALUATORS, arps_decline_evaluator

    def capped(sample):
        outputs = arps_decline_evaluator(sample)
        outputs["rate"] = np.float16(min(600, outputs["rate"]))
        return outputs

    study = UncertaintyStudy.model_validate(builder().INPUTS["study"])
    monkeypatch.setitem(BUILTIN_EVALUATORS, "arps_decline", capped)
    assert run_study(study).screening_fraction == 40 / 50
    study.outputs.screening.threshold = 600.1
    assert run_study(study).screening_fraction == 0


def test_coefficient_identity_requires_full_rank():
    import pandas as pd

    from digitalmodel.uncertainty import tornado

    frame = pd.DataFrame({"a": [1, 2, 3, 4], "b": [2, 4, 6, 8], "y": [2, 4, 6, 8]})
    # Identical standardized columns give the minimum-norm split of a unit sum.
    fit = tornado(frame, ["a", "b"], "y")
    assert fit["coefficient"].tolist() == pytest.approx([0.5, 0.5])
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "full column rank" in text and "see F2" in text
