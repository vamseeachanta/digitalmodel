"""The unused-inputs audit writes no workflow output into the checkout (#1142).

``scripts/audits/unused_inputs.py`` runs each registry workflow embedded under a
temporary root. Two workflows still resolved their repo-relative ``output:``
paths outside it: ``fowt-mooring`` against the working folder and
``fpso-mooring-full`` against the checkout root. The nightly sweep, started at
the checkout root, left ``results/`` folders under ``examples/workflows/``.
Each run here must return a fingerprint, so a refused run cannot pass by
writing nothing.
"""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import pytest

from digitalmodel.workflow_api import runner
from digitalmodel.workflow_registry import load_registry
from tests.example_snapshot import assert_snapshot_unchanged, example_snapshot

ROOT = Path(__file__).resolve().parents[2]

pytestmark = pytest.mark.skipif(
    sys.platform != "linux", reason="the audit forks each run (Linux only)"
)


@pytest.fixture(scope="module")
def sweep():
    spec = importlib.util.spec_from_file_location(
        "unused_inputs_checkout", ROOT / "scripts/audits/unused_inputs.py"
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.mark.parametrize("workflow_id", ["fowt-mooring", "fpso-mooring-full"])
def test_audit_run_writes_only_below_its_root(workflow_id, sweep, monkeypatch, tmp_path):
    row = next(r for r in load_registry()["workflows"] if r["id"] == workflow_id)
    if workflow_id == "fowt-mooring":
        # The DNV-ST-0359 citation resolves from a stub page, as in the durable test.
        page = tmp_path / "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
        page.parent.mkdir(parents=True)
        page.write_text(
            "---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n",
            encoding="utf-8",
        )
        monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    monkeypatch.chdir(ROOT)  # where the sweep runs from
    examples = ROOT / "examples"
    before = example_snapshot(examples)

    result, _warnings = sweep.isolated(120.0, row, runner.build_cfg(row, None))

    assert len(result) == 64, f"{workflow_id} did not run: {result}"
    assert_snapshot_unchanged(before, example_snapshot(examples))


def test_contained_rebases_only_relative_output_paths(sweep, tmp_path):
    import numpy as np

    absolute = str(tmp_path / "kept.json")
    cfg = {
        "output": {
            "summary_json": "examples/workflows/x/results/s.json",
            "absolute": absolute,
            "empty": "",
            "none": None,
            "nan": float("nan"),
            "int32": np.int32(3),
            "flag": True,
        },
        "other": {"path": "examples/workflows/x/input.yml"},
    }
    out = sweep.contained(cfg, str(tmp_path))

    assert out["output"]["summary_json"] == str(tmp_path / "examples/workflows/x/results/s.json")
    assert out["output"]["absolute"] == absolute
    assert out["output"]["empty"] == ""
    assert out["output"]["none"] is None
    assert np.isnan(out["output"]["nan"])
    assert out["output"]["int32"] == 3 and isinstance(out["output"]["int32"], np.int32)
    assert out["output"]["flag"] is True
    assert out["other"] == cfg["other"]  # only the output block moves
    assert cfg["output"]["summary_json"] == "examples/workflows/x/results/s.json"  # not mutated


@pytest.mark.parametrize("cfg", [{}, {"output": None}, {"output": ["a.json"]}, {"output": "a.json"}])
def test_contained_keeps_a_missing_or_non_mapping_output(sweep, tmp_path, cfg):
    assert sweep.contained(cfg, str(tmp_path)) == cfg
