# ABOUTME: The ffs-metal-loss workflow writes a date-stable HTML report when the
# ABOUTME: input block sets output_dir (#2180); cfg["ffs"] is unchanged.
"""Tests for the ``ffs-metal-loss`` report output (#2180)."""

from __future__ import annotations

import datetime
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.asset_integrity.assessment.ffs_workflow import FFSWorkflow
from tests.workflow_api.test_run_workflow_ffs import FFS_KEYS

REPO_ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = REPO_ROOT / "examples/workflows/ffs-metal-loss/input.yml"
REPORT = "ffs-metal-loss-report.html"


def _cfg(root, **block):
    cfg = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    cfg["_config_dir_path"] = str(root)
    cfg["ffs_assessment"].update(block)
    return cfg


def _run(root, **block):
    return FFSWorkflow().router(_cfg(root, **block))


def test_router_writes_report_without_changing_result(tmp_path):
    plain = _cfg(tmp_path / "plain")
    plain["ffs_assessment"].pop("output_dir", None)
    plain["ffs_assessment"].pop("report_date", None)
    plain = FFSWorkflow().router(plain)
    cfg = _run(tmp_path / "case", output_dir="results", report_date="2026-09-25")
    path = Path(cfg["ffs_report_path"])
    assert path == tmp_path / "case" / "results" / REPORT
    assert set(cfg["ffs"]) == FFS_KEYS
    assert cfg["ffs"] == plain["ffs"]
    assert "ffs_report_path" not in cfg["ffs"]


def test_report_is_byte_stable(tmp_path):
    first = Path(_run(tmp_path / "a", output_dir="r", report_date="2026-09-25")["ffs_report_path"])
    second = Path(_run(tmp_path / "b", output_dir="r", report_date="2026-09-25")["ffs_report_path"])
    assert first.read_bytes() == second.read_bytes()


def test_report_values(tmp_path):
    cfg = _run(tmp_path, output_dir="results", report_date="2026-09-25")
    text = Path(cfg["ffs_report_path"]).read_text(encoding="utf-8")
    # Grid: 34 cells at 0.500 in, one 0.300 in, one 0.320 in (36 cells).
    # t_am = (34 x 0.500 + 0.300 + 0.320) / 36 = 17.620 / 36 = 0.4894 in.
    # t_min = P D / (2 S F) = 1000 x 12.75 / (2 x 52000 x 0.72) = 0.1703 in.
    # Margin 0.3000 - 0.17027 = 0.1297 in; life 0.12973 / 0.005 = 25.95 yr.
    # RSF = 0.60 / (1 - 0.40 / M_t) = 0.8032 with the code's pinned Folias M_t
    # (test_run_workflow_ffs); M_t itself is not re-derived here.
    for needle in ("LINE-001", "2026-09-25", "RE_RATE", "TAKE_MORE",
                   "0.4894", "0.3000", "0.1703", "0.1297", "25.95 years",
                   "0.8032"):
        assert needle in text, needle


def test_no_output_dir_writes_nothing(tmp_path):
    # Preservation guard: callers that pass a cfg without output_dir get no file.
    cfg = _cfg(tmp_path)
    cfg["ffs_assessment"].pop("output_dir", None)
    cfg = FFSWorkflow().router(cfg)
    assert list(tmp_path.iterdir()) == []
    assert "ffs_report_path" not in cfg


@pytest.mark.parametrize("bad", [
    None, "", "25/09/2026", "2026-9-25", "20260925", "2026-02-30", "not a date",
    True, np.bool_(True), 20260925, np.int32(2026), float("nan"), complex(1, 0),
    datetime.date(2026, 9, 25), datetime.datetime(2026, 9, 25),
    datetime.timedelta(days=1),
])
def test_report_date_refused(tmp_path, bad):
    with pytest.raises(ValueError, match="report_date"):
        _run(tmp_path, output_dir="results", report_date=bad)
    assert list(tmp_path.iterdir()) == []


def test_report_date_required_with_output_dir(tmp_path):
    cfg = _cfg(tmp_path, output_dir="results")
    cfg["ffs_assessment"].pop("report_date", None)
    with pytest.raises(ValueError, match="report_date"):
        FFSWorkflow().router(cfg)


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), 1, np.int32(1), float("nan"), complex(1, 0), "",
    "   ", datetime.date(2026, 9, 25), ["results"],
])
def test_output_dir_refused(tmp_path, bad):
    with pytest.raises(ValueError, match="output_dir"):
        _run(tmp_path, output_dir=bad, report_date="2026-09-25")
    assert list(tmp_path.iterdir()) == []

