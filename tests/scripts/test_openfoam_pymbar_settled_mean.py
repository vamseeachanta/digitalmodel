"""OSS pilot: pymbar cross-check of the settled CFD force-mean standard error.

pymbar is optional; the tests that need it skip cleanly when it is absent.
"""

from __future__ import annotations

import runpy
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/oss_pilots/openfoam_pymbar_settled_mean.py"


@pytest.fixture(scope="module")
def pilot():
    return runpy.run_path(str(SCRIPT), run_name="pilot")


@pytest.fixture(scope="module")
def vs01(pilot):
    pytest.importorskip("pymbar")
    return {row["grid"]: row for row in pilot["vs01_rows"]()}


def test_repository_mean_matches_the_vs01_run_record_without_pymbar(pilot):
    # Run record (results.json, 20-cycle window) and the four-period central value
    # are independent windows of the same history: agreement within 2e-5 on mean Cd.
    rows = pilot["vs01_rows"]()
    for row in rows:
        assert row["mean"] == pytest.approx(row["Cd_mean_run_record"], abs=2e-5)
        assert row["se_repository"] < 3e-5


def test_pymbar_reproduces_the_exact_ar1_statistical_inefficiency(pilot):
    pytest.importorskip("pymbar")
    g, _ = pilot["pymbar_standard_error"](pilot["ar1"](0.9, 20000, 1.0, 1))
    assert g == pytest.approx(19.0, rel=0.05)  # (1 + 0.9) / (1 - 0.9)


def test_noise_dominated_history_agrees(pilot):
    pytest.importorskip("pymbar")
    t = np.arange(8000, dtype=float)
    y = 1.0 + pilot["ar1"](0.9, 8000, 0.05, 3)
    assert pilot["compare"](t, y, 400)["verdict"] == "AGREE"


def test_deterministic_shedding_is_not_established(vs01):
    # pymbar treats the vortex-shedding oscillation as noise: 60 to 110 times the
    # repository standard error, which the run-record window supports.
    for row in vs01.values():
        assert row["verdict"] == "NOT_ESTABLISHED"
        assert row["ratio"] > 50


def test_detect_equilibration_keeps_the_start_up_transient(vs01):
    # Counterexample: on the medium and fine grids pymbar keeps t = 0 (Cd 18.2 at the
    # first step) and biases mean Cd low by about 0.8 %.
    for grid in ("medium", "fine"):
        det = vs01[grid]["detect_equilibration"]
        assert det["keeps_start_up"] and det["t0"] == 0.0
        assert det["mean"] < vs01[grid]["Cd_mean_run_record"] - 0.009


def test_missing_pymbar_is_reported_not_raised(pilot, monkeypatch):
    monkeypatch.setitem(pilot["compare"].__globals__, "_timeseries", lambda: None)
    t = np.arange(8000, dtype=float)
    out = pilot["compare"](t, 1.0 + np.sin(t / 50.0), 2 * np.pi * 50)
    assert out["verdict"] == "NOT_ESTABLISHED" and out["reason"] == "pymbar not installed"
