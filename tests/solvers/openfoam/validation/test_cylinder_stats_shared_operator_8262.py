"""The settled-cycles check uses the shared relative_error operator (#8262)."""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.validation import cylinder_stats
from digitalmodel.solvers.openfoam.validation.cylinder_stats import (
    _half_window_check,
    settled_cycle_statistics,
)


def _signal(n=4000, dt=0.05, growth=0.0):
    t = np.arange(n) * dt
    cl = 0.3 * np.sin(2 * np.pi * 0.2 * t + 0.1) * np.exp(growth * t)
    cd = 1.3 + 0.01 * np.cos(4 * np.pi * 0.2 * t) + 5.0 * np.exp(-t)
    return t, cd, cl


def _legacy_settled(t, cd, cl, n, limit):
    """The comparison on main before #8262, for verdict parity."""
    tc = cylinder_stats._up_crossings(t, cl)
    win = tc[-(n + 1):]
    mid = win[n // 2]
    cd1, a1 = cylinder_stats._window_stats(t, cd, cl, win[0], mid)
    cd2, a2 = cylinder_stats._window_stats(t, cd, cl, mid, win[-1])
    return abs(cd2 - cd1) < limit * abs(cd2) and abs(a2 - a1) < limit * abs(a2)


def test_module_imports_the_shared_operator() -> None:
    assert cylinder_stats.Criterion.__module__ == "digitalmodel.infrastructure.analysis_criteria"


def test_records_name_operator_comparator_and_limit() -> None:
    t, cd, cl = _signal()
    s = settled_cycle_statistics(t, cd, cl, n_cycles=10, settled_limit=0.005)
    assert set(s.criteria) == {"mean_cd", "lift_amplitude"}
    for record in s.criteria.values():
        assert record["status"] == "PASS"
        assert record["criterion"]["operator"] == "relative_error"
        assert record["criterion"]["comparator"] == "<"
        assert record["criterion"]["limit"] == {"value": "0.005", "unit": "1"}
        assert record["criterion"]["reference_floor"] is None
        assert "settled_limit supplied by the caller" in record["criterion"]["source"]


def test_limit_is_strict_at_the_boundary() -> None:
    # |1.5 - 1| / |1| = 0.5 exactly in binary: on the limit is not settled.
    assert _half_window_check(1.5, 1.0, 0.5)["status"] == "FAIL"
    assert _half_window_check(1.25, 1.0, 0.5)["status"] == "PASS"
    # The second half is the reference: |1 - 1.5| / |1.5| = 1/3 < 0.5.
    assert _half_window_check(1.0, 1.5, 0.5)["status"] == "PASS"


def test_zero_reference_is_not_evaluated_and_not_settled() -> None:
    record = _half_window_check(0.0, 0.0, 0.005)
    assert record["status"] == "NOT_EVALUATED"
    assert record["reason"] == "Zero reference requires an explicit denominator floor"
    t, _, cl = _signal()
    s = settled_cycle_statistics(t, np.zeros_like(t), cl, n_cycles=10)
    assert s.criteria["mean_cd"]["status"] == "NOT_EVALUATED"
    assert s.criteria["lift_amplitude"]["status"] == "PASS"
    assert not s.settled
    assert not _legacy_settled(t, np.zeros_like(t), cl, 10, 0.005)


def test_growing_amplitude_fails_on_the_lift_record() -> None:
    t, cd, cl = _signal(growth=0.02)
    s = settled_cycle_statistics(t, cd, cl, n_cycles=10)
    assert s.criteria["lift_amplitude"]["status"] == "FAIL"
    assert not s.settled


@pytest.mark.parametrize("growth", [0.0, 0.0005, 0.001, 0.002, 0.005, 0.02])
@pytest.mark.parametrize("limit", [0.001, 0.005, 0.05])
def test_verdict_matches_the_previous_comparison(growth, limit) -> None:
    t, cd, cl = _signal(growth=growth)
    s = settled_cycle_statistics(t, cd, cl, n_cycles=10, settled_limit=limit)
    assert s.settled == _legacy_settled(t, cd, cl, 10, limit)


def test_numpy_float_limit_is_recorded_as_written() -> None:
    t, cd, cl = _signal()
    s = settled_cycle_statistics(t, cd, cl, n_cycles=10, settled_limit=np.float64(0.005))
    assert s.criteria["mean_cd"]["criterion"]["limit"]["value"] == "0.005"


def test_criteria_do_not_change_equality() -> None:
    t, cd, cl = _signal()
    a = settled_cycle_statistics(t, cd, cl, n_cycles=10)
    b = settled_cycle_statistics(t, cd, cl, n_cycles=10)
    assert a == b


@pytest.mark.parametrize(
    "name", ["coarse", "coarse_tight", "medium", "medium_wide", "fine"]
)
def test_vs01_histories_keep_their_verdict(name) -> None:
    import csv
    from pathlib import Path

    path = (
        Path(__file__).resolve().parents[4]
        / f"docs/domains/cfd/runs/vs-01-cylinder-re100/results/history_{name}.csv"
    )
    with open(path, newline="", encoding="utf-8") as f:
        rows = np.array([[float(v) for v in r] for r in list(csv.reader(f))[1:]])
    t, cd, cl = rows[:, 0], rows[:, 1], rows[:, 2]
    s = settled_cycle_statistics(t, cd, cl, n_cycles=20)
    assert s.settled == _legacy_settled(t, cd, cl, 20, 0.005)
