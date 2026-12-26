"""Warm-start checkpoint checks use the shared relative_error operator (#7055).

The four local relative errors in ``warm_start/checks.py`` (power-gate drift,
Phase-1 volume drift, settled viscous force error, asymptote agreement) are
evaluated with ``Criterion("relative_error", ...)`` from
``digitalmodel.infrastructure.analysis_criteria``. The limits, comparators and
the 1e-12 zero-reference guard are unchanged; their provenance is recorded.
Expected values below are worked by hand from the inputs.
"""

from __future__ import annotations

import random
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.warm_start import checks
from digitalmodel.solvers.openfoam.warm_start.checks import (
    ASYMPTOTE_AGREEMENT,
    MASS_DRIFT,
    POWER_DRIFT,
    VISCOUS_ERROR,
    evaluate_checkpoint,
    power_gate,
)


@pytest.mark.parametrize(
    ("criterion", "comparator", "limit", "unit"),
    [
        (POWER_DRIFT, "<", "0.01", "N"),
        (MASS_DRIFT, "<=", "0.005", "1"),
        (VISCOUS_ERROR, "<=", "0.03", "N"),
        (ASYMPTOTE_AGREEMENT, "<", "0.02", "N"),
    ],
)
def test_criteria_record_operator_limit_and_zero_guard(criterion, comparator, limit, unit):
    record = criterion.to_record()
    assert record["operator"] == "relative_error"
    assert record["comparator"] == comparator
    assert record["limit"] == {"value": limit, "unit": "1"}
    assert record["response_unit"] == unit
    assert record["reference_floor"] == {"value": "1E-12", "unit": unit}
    assert "not from a standard" in record["source"]
    assert "not from a standard" in record["floor_source"]


def _two_windows(a: float, b: float, window: int = 400) -> np.ndarray:
    return np.array([a] * window + [b] * window)


def test_power_gate_drift_is_strict_below_one_percent():
    flat = np.zeros(800)
    # |100 - 99.1| / 99.1 = 0.00908 < 0.01: passes.
    assert power_gate(_two_windows(100.0, 99.1), flat)
    # |101 - 100| / 100 = 0.01 exactly: the strict comparator refuses it.
    assert not power_gate(_two_windows(101.0, 100.0), flat)
    # |102 - 100| / 100 = 0.02: fails.
    assert not power_gate(_two_windows(102.0, 100.0), flat)


def test_power_gate_zero_reference_uses_the_declared_guard():
    flat = np.zeros(800)
    # Both windows zero: residual 0 over the 1e-12 guard is 0 < 0.01, and the
    # pressure wobble 0 < 0.02 * 1e-12, so the gate passes as before.
    assert power_gate(_two_windows(0.0, 0.0), flat)
    # A nonzero first window over a zero second window: 1 / 1e-12, far above 0.01.
    assert not power_gate(_two_windows(1.0, 0.0), np.zeros(800))


def test_power_gate_refuses_nonfinite_force():
    flat = np.zeros(800)
    assert not power_gate(_two_windows(float("nan"), 100.0), flat)
    assert not power_gate(_two_windows(100.0, float("inf")), flat)


def _legacy_drift_pass(a: float, b: float) -> bool:
    return abs(a - b) / max(abs(b), 1e-12) < 0.01


def test_power_gate_drift_matches_the_legacy_expression_off_the_boundary():
    rng = random.Random(7055)
    for _ in range(2000):
        b = rng.choice([-1, 1]) * 10 ** rng.uniform(-14, 4)
        a = b * (1 + rng.uniform(-0.05, 0.05))
        legacy = abs(a - b) / max(abs(b), 1e-12)
        if abs(legacy - 0.01) < 1e-9:
            continue
        result = checks._relative_check(POWER_DRIFT, a, b)
        assert (result.status == "PASS") is _legacy_drift_pass(a, b), (a, b)


def _write_case(case: Path, viscous: float, volumes: list | None = None,
                n: int = 500) -> None:
    path = case / "postProcessing" / "forces_hull" / "0" / "force.dat"
    path.parent.mkdir(parents=True)
    with path.open("w") as stream:
        for iteration in range(n):
            # Constant pressure 0 keeps R1 quiet; the total ramps so the
            # power gate never reports OK.
            stream.write(f"{iteration} {viscous + iteration} 0 0 0 0 0 {viscous} 0 0\n")
    if volumes is not None:
        (case / "log.interFoam").write_text(
            "\n".join(f"Phase-1 volume fraction = {v}" for v in volumes) + "\n")


REFERENCE = {"first_cycle_amplitude_pressure": 100.0}


@pytest.mark.parametrize(
    ("viscous", "expected"),
    [
        # |-97.1 - (-100)| / 100 = 0.029 <= 0.03: continue.
        (-97.1, ("CONTINUE", None)),
        # |-96.9 - (-100)| / 100 = 0.031 > 0.03: abort.
        (-96.9, ("ABORT", "viscous_off")),
    ],
)
def test_viscous_error_against_settled_reference(tmp_path, viscous, expected):
    _write_case(tmp_path, viscous)
    result = evaluate_checkpoint(tmp_path, {**REFERENCE, "settled_viscous": -100.0},
                                 n_cold=5000, n_abort=4000)
    assert (result.verdict, result.reason) == expected
    assert any(item.startswith("R2 viscous error=") for item in result.details)


def test_viscous_error_reports_the_exact_metric(tmp_path):
    _write_case(tmp_path, -97.1)
    result = evaluate_checkpoint(tmp_path, {**REFERENCE, "settled_viscous": -100.0},
                                 n_cold=5000, n_abort=4000)
    assert "R2 viscous error=2.9000%" in result.details


def test_nonfinite_viscous_force_aborts(tmp_path):
    """A diverged force history (nan) is not a passing viscous check.

    The legacy expression compared nan > 0.03, which is False, so the run
    continued; the shared operator refuses nonfinite evidence and the check
    aborts.
    """
    _write_case(tmp_path, float("nan"))
    result = evaluate_checkpoint(tmp_path, {**REFERENCE, "settled_viscous": -100.0},
                                 n_cold=5000, n_abort=4000)
    assert (result.verdict, result.reason) == ("ABORT", "viscous_off")
    assert "R2 viscous error=not finite" in result.details


@pytest.mark.parametrize(
    ("volumes", "expected"),
    [
        # |0.502 - 0.5| / 0.5 = 0.004 <= 0.005: continue.
        ([0.5, 0.501, 0.502], ("CONTINUE", None)),
        # |0.5025 - 0.5| / 0.5 = 0.005 exactly: on the limit, continue as before.
        ([0.5, 0.5025], ("CONTINUE", None)),
        # |0.503 - 0.5| / 0.5 = 0.006 > 0.005: abort.
        ([0.5, 0.503], ("ABORT", "mass_drift")),
        # An overflowing log value is not finite evidence: abort.
        ([0.5, "1e999"], ("ABORT", "mass_drift")),
    ],
)
def test_phase_volume_drift(tmp_path, volumes, expected):
    _write_case(tmp_path, -100.0, volumes)
    result = evaluate_checkpoint(tmp_path, {**REFERENCE, "settled_viscous": -100.0},
                                 n_cold=5000, n_abort=4000)
    assert (result.verdict, result.reason) == expected


@pytest.mark.parametrize(
    ("fit", "expected"),
    [
        # |101.9 - 100| / 100 = 0.019 < 0.02 for both estimates: continue.
        ({"aitken_total": 101.9, "fit_total": 98.1}, ("CONTINUE", None)),
        # |102 - 100| / 100 = 0.02 exactly: strict comparator, no asymptote.
        ({"aitken_total": 102.0, "fit_total": 100.0}, ("ABORT", "no_asymptote")),
        ({"aitken_total": float("nan"), "fit_total": 100.0}, ("ABORT", "no_asymptote")),
        ({"fit_total": 100.0}, ("ABORT", "no_asymptote")),
    ],
)
def test_asymptote_agreement(tmp_path, monkeypatch, fit, expected):
    _write_case(tmp_path, -100.0)
    monkeypatch.setattr(checks, "analyse",
                        lambda *a, **k: {"cycles": [{"total": 100.0}], **fit})
    result = evaluate_checkpoint(tmp_path, {**REFERENCE, "settled_viscous": -100.0},
                                 n_cold=5000, n_abort=400)
    assert (result.verdict, result.reason) == expected


def test_asymptote_zero_cycle_mean_uses_the_guard(tmp_path, monkeypatch):
    _write_case(tmp_path, -100.0)
    monkeypatch.setattr(checks, "analyse", lambda *a, **k: {
        "cycles": [{"total": 0.0}], "aitken_total": 0.0, "fit_total": 0.0})
    result = evaluate_checkpoint(tmp_path, {**REFERENCE, "settled_viscous": -100.0},
                                 n_cold=5000, n_abort=400)
    assert (result.verdict, result.reason) == ("CONTINUE", None)


def test_register_row_points_at_the_shared_viscous_check():
    """The coverage register row is shared-operator at the R2 viscous check."""
    import yaml

    root = Path(__file__).resolve().parents[3]
    register = yaml.safe_load(
        (root / "docs/standards/analysis-criteria-operator-coverage.yml").read_text(encoding="utf-8"))
    module = "src/digitalmodel/solvers/openfoam/warm_start/checks.py"
    row = next(r for r in register["rows"] if r["module"] == module)
    assert row["class"] == "shared-operator"
    assert "follow_up" not in row
    line = (root / module).read_text(encoding="utf-8").splitlines()[row["line"] - 1]
    assert "_relative_check(VISCOUS_ERROR" in line
