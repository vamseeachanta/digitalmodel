"""Embedded mooring and floating-wind runs keep their ``output:`` files under the run root (#1142).

``fowt-mooring`` resolved ``output.summary_json`` against the working folder,
``fpso-mooring-full`` its ``output:`` paths against the checkout root and
``fpso-spread-mooring`` its summary against the working folder. Through
``run_workflow`` each embedded run therefore wrote outside its temporary root
and returned no summary file. No engineering value is asserted here.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest

from digitalmodel.engine import _embedded_outputs
from digitalmodel.marine_ops.marine_engineering.mooring_analysis import (
    fpso_full_output,
)
from digitalmodel.workflow_api.runner import run_workflow

REPO_ROOT = Path(__file__).resolve().parents[2]

CASES = {
    "fowt-mooring": {"fowt_mooring_summary.json"},
    "fpso-mooring-full": {
        "fpso_mooring_full_summary.json",
        "fpso_mooring_full_line_tensions.csv",
    },
    "fpso-spread-mooring": {"fpso_spread_mooring_summary.json"},
}


def _files(folder: Path) -> list[Path]:
    return sorted(p for p in folder.rglob("*") if p.is_file())


@pytest.mark.parametrize("workflow_id", sorted(CASES))
def test_embedded_run_writes_declared_outputs_under_its_root(
    workflow_id, tmp_path, monkeypatch
):
    cwd = tmp_path / "cwd"
    checkout = tmp_path / "checkout"
    cwd.mkdir()
    checkout.mkdir()
    monkeypatch.chdir(cwd)
    # Stand-in checkout root, so an escape is seen without touching this checkout.
    monkeypatch.setattr(fpso_full_output, "REPO_ROOT", checkout)
    if workflow_id == "fowt-mooring":
        # Citation stub page, as in the durable workflow test; no clause text.
        page = tmp_path / "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
        page.parent.mkdir(parents=True)
        page.write_text("---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n")
        monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    else:
        monkeypatch.setenv(
            "LLM_WIKI_PATH", str(REPO_ROOT / "tests/citations/fixtures")
        )

    envelope = run_workflow(workflow_id)

    assert envelope.status == "ok", envelope.warnings
    assert _files(cwd) == []
    assert _files(checkout) == []
    names = {item["basename"] for item in envelope.result["outputs"]}
    assert CASES[workflow_id] <= names


def test_rebase_keeps_absolute_paths_and_other_values(tmp_path):
    absolute = str(tmp_path / "kept.json")
    cfg = {
        "basename": "fowt_mooring",
        "Analysis": {"result_folder": str(tmp_path / "results")},
        "output": {
            "summary_json": "examples/x/results/a.json",
            "line_tensions_csv": absolute,
            "empty": "",
            "dot": ".",
            "up": "..",
            "nested": "./a/../b.csv",
            "flag": True,
            "count": 3,
        },
    }
    out = _embedded_outputs(cfg, cfg["basename"])["output"]
    assert out["summary_json"] == str(tmp_path / "results" / "a.json")
    assert out["line_tensions_csv"] == absolute
    assert out["nested"] == str(tmp_path / "results" / "b.csv")
    assert out["empty"] == "" and out["dot"] == "." and out["up"] == ".."
    assert out["flag"] is True and out["count"] == 3


@pytest.mark.parametrize(
    "cfg",
    [
        {"basename": "fowt_mooring", "Analysis": {"result_folder": "/r"}, "output": None},
        {"basename": "fowt_mooring", "Analysis": {"result_folder": "/r"},
         "output": ["a.json"]},
        {"basename": "fowt_mooring", "Analysis": {"result_folder": "/r"}},
        # No result folder: nothing to rebase into.
        {"basename": "fowt_mooring", "output": {"summary_json": "a.json"}},
        # A router outside the list keeps its paths as given.
        {"basename": "other", "Analysis": {"result_folder": "/r"},
         "output": {"summary_json": "a.json"}},
    ],
)
def test_rebase_leaves_other_shapes_unchanged(cfg):
    assert _embedded_outputs(copy.deepcopy(cfg), cfg["basename"]) == cfg


@pytest.mark.parametrize(("workflow", "key", "filename"), [
    ("floating-wind-economics", "summary_json", "prior.json"),
    ("floating-wind-economics", "data_sheet_html", "prior.html"),
    ("floating-wind-sizing", "summary_json", "prior.json"),
])
def test_floating_wind_override_stays_in_each_run(
    workflow, key, filename, tmp_path, monkeypatch
):
    import yaml

    monkeypatch.chdir(tmp_path)
    example = REPO_ROOT / "examples/workflows" / workflow / "input.yml"
    cfg = yaml.safe_load(example.read_text(encoding="utf-8"))
    cfg["output"] = {key: "fresh" + Path(filename).suffix}
    prior = Path("scratch") / filename
    prior.parent.mkdir()
    prior.write_bytes(b"four")

    envelope = run_workflow(
        cfg=cfg, params={"output": {key: prior.as_posix()}}, verify_reproducible=True,
    )

    assert prior.read_bytes() == b"four"
    assert _files(tmp_path) == [tmp_path / prior]
    assert envelope.status == "ok", envelope.warnings
    assert [item["basename"] for item in envelope.result["outputs"]] == [filename]
    assert envelope.determinism["reproducible"] is True


def test_wind_sheet_path_cannot_skip_text_validation(tmp_path, monkeypatch):
    from pathlib import PurePosixPath

    import yaml

    monkeypatch.chdir(tmp_path)
    example = REPO_ROOT / "examples/workflows/floating-wind-economics/input.yml"
    cfg = yaml.safe_load(example.read_text(encoding="utf-8"))
    prior = Path("prior.html")
    prior.write_bytes(b"four")
    cfg["output"] = {"data_sheet_html": PurePosixPath(prior)}

    envelope = run_workflow(cfg=cfg)

    assert prior.read_bytes() == b"four"
    assert envelope.status == "error" and "data_sheet_html" in envelope.warnings[0]
