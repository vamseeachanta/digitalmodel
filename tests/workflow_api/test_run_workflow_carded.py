# ABOUTME: run_workflow goldens for the carded capability workflows (#1213):
# ABOUTME: dnv-os-f201-riser (exact file hash) and rao-tabulation (values with tolerance).
"""Determinism goldens for two capability-page workflows run in-process (#1213).

``dnv-os-f201-riser`` writes a CSV rounded to 4 decimals, so its content hash is
pinned exactly. ``rao-tabulation`` writes unrounded interpolated floats whose last
ULP can shift across numpy builds, so its rows are compared with a tolerance
instead of an exact hash (as the FFS golden does).
"""

from __future__ import annotations

import csv

import pytest

from digitalmodel.engine import engine
from digitalmodel.workflow_api import ResultEnvelope, run_workflow
from digitalmodel.workflow_api.runner import build_cfg, resolve_registry_row

from tests.workflow_api.golden_helpers import deep_approx, load_golden


def test_dnv_os_f201_riser_golden():
    env = run_workflow("dnv-os-f201-riser", verify_reproducible=True)
    assert isinstance(env, ResultEnvelope)
    assert env.status == "ok", env.warnings
    assert env.determinism["reproducible"] is True
    golden = load_golden("dnv_os_f201_riser.json")
    assert env.determinism["result_hash"] == golden["result_hash"]
    actual = {f["basename"]: f["sha256"] for f in env.result["outputs"]}
    expected = {f["basename"]: f["sha256"] for f in golden["result"]["outputs"]}
    assert actual == expected


def test_rao_tabulation_envelope_reproducible():
    env = run_workflow("rao-tabulation", verify_reproducible=True)
    assert env.status == "ok", env.warnings
    assert env.determinism["reproducible"] is True
    assert env.result["kind"] == "files"
    golden = load_golden("rao_tabulation.json")
    assert [f["basename"] for f in env.result["outputs"]] == [golden["basename"]]


def test_rao_tabulation_values_golden(tmp_path):
    # Same cfg run_workflow builds from the registry row, run into a kept folder
    # so the CSV values themselves can be compared.
    cfg = build_cfg(resolve_registry_row("rao-tabulation"), None)
    engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)
    golden = load_golden("rao_tabulation.json")
    paths = list(tmp_path.rglob(golden["basename"]))
    assert len(paths) == 1
    with paths[0].open(newline="") as stream:
        rows = [{k: float(v) for k, v in row.items()} for row in csv.DictReader(stream)]
    deep_approx(rows, golden["rows"], rel=1e-9, abs_=1e-12)


def test_rao_tabulation_interpolated_heave_by_hand():
    # Linear in omega = 2*pi/T between the 6 s and 10 s grid rows, midway in heading:
    # t = (1/6 - 1/8) / (1/6 - 1/10) = 0.625; heave = 0.325 + 0.625 * (0.725 - 0.325).
    golden = load_golden("rao_tabulation.json")
    t = (1 / 6 - 1 / 8) / (1 / 6 - 1 / 10)
    heave_6 = (0.35 + 0.30) / 2
    heave_10 = (0.75 + 0.70) / 2
    assert golden["rows"][0]["heave"] == pytest.approx(heave_6 + t * (heave_10 - heave_6))
