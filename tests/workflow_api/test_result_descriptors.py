# ABOUTME: Registry result: descriptors parse + ResultLocator + fail-closed + embed isolation (#3285).
"""Cross-cutting workflow-API tests: descriptor parsing, fail-closed, embed isolation."""

from __future__ import annotations

import os
import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest
from assetutilities.workflow_api import ResultLocator

from digitalmodel.workflow_api import load_registry, run_workflow, runner
from digitalmodel.workflow_api.runner import build_cfg, resolve_example_path, resolve_registry_row

NEW_ROWS = {"ffs-metal-loss", "buckling-parametric", "mooring-design-mbl"}


def test_result_descriptors_parse_and_match_locator():
    rows = load_registry()["workflows"]
    by_id = {row["id"]: row for row in rows}
    # every row with a result: descriptor parses into a valid ResultLocator
    for row in rows:
        if "result" in row:
            locator = ResultLocator.from_row(row)
            assert locator.kind in {"files", "in_memory"}
            if locator.kind == "in_memory":
                assert locator.key, f"{row['id']} in_memory missing key"
    # the four #3285 descriptors specifically
    assert ResultLocator.from_row(by_id["ffs-metal-loss"]).kind == "in_memory"
    assert ResultLocator.from_row(by_id["ffs-metal-loss"]).key == "ffs"
    assert ResultLocator.from_row(by_id["buckling-parametric"]).kind == "files"
    assert ResultLocator.from_row(by_id["mooring-design-mbl"]).key == "mooring_mbl"
    assert ResultLocator.from_row(by_id["wall-thickness-quickcheck"]).kind == "files"


def test_descriptor_absence_still_valid_superset():
    # a row WITHOUT a result: descriptor still yields a valid (default files) locator
    rows = load_registry()["workflows"]
    no_descriptor = next(r for r in rows if "result" not in r)
    assert ResultLocator.from_row(no_descriptor).kind == "files"


def test_new_rows_are_full_durable_rows():
    # MAJOR-1: the new rows carry the full durable key-set (not descriptor-only),
    # so tests/workflows/test_durable_workflows.py parametrizes over them w/o KeyError.
    for wid in NEW_ROWS:
        row = resolve_registry_row(wid)
        for key in ("basename", "input", "outputs", "test", "runtime"):
            assert key in row, f"{wid} missing durable key {key}"


def test_run_workflow_unknown_id_error_envelope():
    env = run_workflow("does-not-exist")
    assert env.status == "error"
    assert env.result == {}
    assert env.determinism["result_hash"] is None
    assert env.warnings


def test_embed_run_writes_only_under_root(tmp_path, monkeypatch):
    # consume #3307: run_workflow leaves nothing outside its throwaway tempdir root
    # and does not change cwd (depends on #3307's _config_dir_path rebase).
    monkeypatch.chdir(tmp_path)
    before = set(os.listdir(tmp_path))
    env = run_workflow("ffs-metal-loss")
    assert env.status == "ok", env.warnings
    assert set(os.listdir(tmp_path)) == before  # no stray writes into cwd
    assert Path.cwd() == tmp_path


def _diffraction_example(workflow_id):
    row = resolve_registry_row(workflow_id)
    cfg = build_cfg(row, None)
    cfg["diffraction"]["spec"] = str(resolve_example_path(row["input"]).with_name("spec.yml"))
    return cfg


def test_diffraction_override_preserves_saved_deck(tmp_path):
    workflow_id = "aqwa-diffraction-deck-prep"
    saved = tmp_path / "registry_ship_diffraction.dat"
    saved.write_bytes(b"saved deck")
    env = run_workflow(workflow_id, cfg=_diffraction_example(workflow_id),
                       params={"diffraction": {"output_directory": str(tmp_path)}})
    assert saved.read_bytes() == b"saved deck"
    assert env.status == "error" and "output_directory" in env.warnings[0]


@pytest.mark.parametrize("destination", [
    "../saved", r"..\saved", r"C:\saved", "//example.invalid/share", " ", "bad\x00path",
    True, np.bool_(False), np.ma.masked, np.nan, None, np.int32(1),
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j,
])
def test_diffraction_rejects_invalid_directory_before_dispatch(monkeypatch, destination):
    def unexpected(**kwargs):
        pytest.fail("dispatched an invalid output_directory")

    monkeypatch.setitem(sys.modules, "digitalmodel.engine", SimpleNamespace(engine=unexpected))
    env = run_workflow("aqwa-diffraction-deck-prep",
                       params={"diffraction": {"output_directory": destination}})
    assert env.status == "error" and "output_directory" in env.warnings[0]


def test_diffraction_checks_the_resolved_output_directory(monkeypatch):
    def engine(*, cfg, root_folder, **kwargs):
        assert cfg["diffraction"]["output_directory"] == "inside"
        folder = Path(root_folder) / "results/inside"
        folder.mkdir(parents=True)
        (folder / "registry_ship_diffraction.dat").write_bytes(b"deck")
        return cfg

    monkeypatch.setitem(sys.modules, "digitalmodel.engine", SimpleNamespace(engine=engine))
    params = {"meta": {"folder": "inside"}, "diffraction": {"output_directory": "{{ meta.folder }}"}}
    env = run_workflow("aqwa-diffraction-deck-prep", params=params, verify_reproducible=True)
    assert env.status == "ok", env.warnings
    assert env.determinism["reproducible"] is True


def test_conversion_cannot_certify_a_reproducible_solve():
    workflow_id = "orcawave-diffraction-solve"
    cfg = _diffraction_example(workflow_id)
    env = run_workflow(workflow_id, cfg=cfg, verify_reproducible=True,
                       params={"diffraction": {"operation": "convert_spec", "solver": "aqwa"}})
    assert env.status == "error" and "operation" in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}
    assert cfg["diffraction"]["operation"] == "run_orcawave"


@pytest.mark.parametrize(("workflow_id", "override"), [
    ("orcawave-diffraction-solve", {"operation": "run_aqwa"}),
    ("orcawave-diffraction-solve", {"dry_run": True}),
    ("orcawave-diffraction-solve", {"solver": "aqwa"}),
    ("aqwa-diffraction-deck-prep", {"solver": "orcawave"}),
    ("orcawave-input-prep", {"operation": "run_orcawave"}),
])
def test_diffraction_mismatch_never_dispatches(monkeypatch, workflow_id, override):
    def unexpected(**kwargs):
        pytest.fail("dispatched the wrong workflow")

    monkeypatch.setitem(sys.modules, "digitalmodel.engine", SimpleNamespace(engine=unexpected))
    env = run_workflow(workflow_id, params={"diffraction": override})
    assert env.status == "error" and workflow_id in env.warnings[0]


@pytest.mark.parametrize(("workflow_id", "status", "filename", "content"), [
    ("orcawave-diffraction-solve", "completed", "other.owr", b"unrelated"),
    ("orcawave-diffraction-solve", "completed", "UnitBoxRAO.owr", b""),
    ("orcawave-diffraction-solve", "dry_run", "UnitBoxRAO.owr", b"stale"),
    ("aqwa-diffraction-deck-prep", None, "preflight_reports.json", b"{}"),
    ("orcawave-input-prep", None, "sample_box.gdf", b"mesh"),
])
def test_diffraction_requires_declared_result_on_both_runs(
    monkeypatch, workflow_id, status, filename, content,
):
    expected = {
        "orcawave-diffraction-solve": "UnitBoxRAO.owr",
        "aqwa-diffraction-deck-prep": "registry_ship_diffraction.dat",
        "orcawave-input-prep": "RegistryShip.yml",
    }[workflow_id]
    attempts = []

    def engine(*, cfg, root_folder, **kwargs):
        settings = cfg["diffraction"]
        folder = Path(root_folder) / "results" / settings["output_directory"]
        folder.mkdir(parents=True)
        if not attempts:
            settings["run_status"] = "completed"
            (folder / expected).write_bytes(b"result")
        else:
            settings["run_status"] = status
            (folder / filename).write_bytes(content)
        attempts.append(root_folder)
        return cfg

    monkeypatch.setitem(sys.modules, "digitalmodel.engine", SimpleNamespace(engine=engine))
    env = run_workflow(workflow_id, verify_reproducible=True)
    assert len(attempts) == 2
    assert env.status == "error" and expected in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}


@pytest.mark.parametrize("metadata", [
    {}, {"size": None}, {"size": np.nan}, {"size": np.ma.masked}, {"size": True},
    {"size": np.bool_(True)}, {"size": np.timedelta64(1, "s")},
    {"size": np.datetime64("2026-01-01")}, {"size": 1j}, {"size": "invalid"},
])
def test_missing_or_invalid_diffraction_size_is_not_hashed(monkeypatch, metadata):
    item = {"relative_path": "prepared/registry_ship_diffraction.dat", **metadata}
    monkeypatch.setitem(sys.modules, "digitalmodel.engine", SimpleNamespace(engine=lambda **kw: {}))
    monkeypatch.setattr(runner, "extract_result", lambda *args: ({"outputs": [item]}, []))
    monkeypatch.setattr(runner, "result_hash", lambda _: pytest.fail("hashed invalid size"))
    env = run_workflow("aqwa-diffraction-deck-prep")
    assert env.status == "error" and "size" in env.warnings[0]


@pytest.mark.parametrize("workflow_id", ["platform-stability", "damage-stability", "hull-resistance"])
def test_naval_override_preserves_saved_summary(tmp_path, workflow_id):
    cfg = build_cfg(resolve_registry_row(workflow_id), None)
    calculation = cfg["naval_arch"]["calculation"]
    saved = tmp_path / f"{calculation}_summary.json"
    saved.write_bytes(b"kept")
    params = {"naval_arch": {calculation: {"outputs": {"directory": str(tmp_path)}}}}
    env = run_workflow(workflow_id, cfg=cfg, params=params, verify_reproducible=True)
    assert saved.read_bytes() == b"kept"
    assert env.status == "error" and "directory" in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}


@pytest.mark.parametrize("destination", [
    "../saved", r"..\saved", r"C:\saved", "//example.invalid/share", " ", "bad\x00path",
    True, np.bool_(True), np.ma.masked, np.nan, None, np.int32(1),
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j,
])
def test_naval_directory_rejected_before_dispatch(monkeypatch, destination):
    monkeypatch.setattr("digitalmodel.engine.engine", lambda **kw: pytest.fail("dispatched"))
    params = {"naval_arch": {"platform_stability": {"outputs": {"directory": destination}}}}
    env = run_workflow("platform-stability", params=params)
    assert env.status == "error" and "directory" in env.warnings[0]


@pytest.mark.parametrize(("requested", "other"), [
    ("dnv-os-f201-riser", "api-2sk-mooring"),
    ("platform-stability", "hull-resistance"),
    ("pile-axial-capacity", "drag-anchor-holding"),
    ("riser-screening-f201", "riser-screening"),
    ("riser-fatigue-atlas-query", "mooring-fatigue-atlas-query"),
    ("viv-parametric", "stress-strain-parametric"),
    ("sn-curve", "sn-curve-comparison"),
    ("api579-pipe-ffs-b314", "api579-pipe-ffs-b318"),
])
@pytest.mark.parametrize("inline", [True, False])
def test_shared_basename_cannot_switch_workflow(monkeypatch, requested, other, inline):
    monkeypatch.setattr("digitalmodel.engine.engine", lambda **kw: pytest.fail("dispatched"))
    params = build_cfg(resolve_registry_row(other), None)
    cfg = {"basename": params["basename"]} if inline else None
    env = run_workflow(requested, cfg=cfg, params=params, verify_reproducible=True)
    assert env.status == "error" and requested in env.warnings[0]
    assert env.determinism == {"result_hash": None, "reproducible": None}


@pytest.mark.parametrize("argument", [
    {"params": False}, {"cfg": []}, {"verify_reproducible": np.nan}, {"workflow_id": True},
])
def test_runner_argument_types_before_dispatch(monkeypatch, argument):
    monkeypatch.setattr("digitalmodel.engine.engine", lambda **kw: pytest.fail("dispatched"))
    env = run_workflow(**{"workflow_id": "platform-stability", **argument})
    assert env.status == "error" and next(iter(argument)) in env.warnings[0]


def test_naval_relative_override_retains_registered_calculation():
    params = {"naval_arch": {"platform_stability": {"outputs": {"directory": "results/check"}}}}
    env = run_workflow("platform-stability", params=params, verify_reproducible=True)
    assert env.status == "ok", env.warnings
    assert env.determinism["reproducible"] is True
    assert [item["relative_path"] for item in env.result["outputs"]] == [
        "check/platform_stability_summary.json"
    ]
