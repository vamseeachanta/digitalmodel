"""Settled-cycle statistics for the Re=100 cylinder solve test (#4274 item 44)."""

from __future__ import annotations

import csv
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.validation import CylinderConfig, build_cylinder_case
from digitalmodel.solvers.openfoam.validation.cylinder_stats import (
    settled_cycle_statistics,
)

ROOT = Path(__file__).resolve().parents[4]
VS01 = ROOT / "docs/domains/cfd/runs/vs-01-cylinder-re100/results"


def _history(name: str):
    with open(VS01 / f"history_{name}.csv", newline="", encoding="utf-8") as f:
        rows = np.array([[float(v) for v in r] for r in list(csv.reader(f))[1:]])
    return rows[:, 0], rows[:, 1], rows[:, 2]


def _signal(f=0.2, cd0=1.3, n=4000, dt=0.05):
    t = np.arange(n) * dt
    cl = 0.3 * np.sin(2 * np.pi * f * t + 0.1)
    cd = cd0 + 0.01 * np.cos(4 * np.pi * f * t) + 5.0 * np.exp(-t)  # start-up spike
    return t, cd, cl


def test_vs01_coarse_history_reproduces_recorded_statistics() -> None:
    # results.json, coarse grid, last 20 cycles: Cd 1.3451, St 0.16351 (D = U = 1).
    # The CSV is the run resampled at 0.05 D/U, so agreement is to 1e-3.
    t, cd, cl = _history("coarse")
    s = settled_cycle_statistics(t, cd, cl, n_cycles=20)
    assert s.mean_cd == pytest.approx(1.3451072, rel=1e-3)
    assert s.frequency == pytest.approx(0.1635053, rel=1e-3)
    assert s.window[0] == pytest.approx(96.87, abs=0.1)
    assert s.settled
    # The whole-record mean, start-up included, is 1.33408: 0.82 % below the
    # settled value, a bias the settled window removes.
    whole = float(np.mean(cd))  # even 0.05 D/U steps
    assert whole == pytest.approx(1.33408, abs=1e-5)
    assert abs(whole / s.mean_cd - 1) > 0.008


def test_synthetic_signal_known_answer() -> None:
    t, cd, cl = _signal()
    s = settled_cycle_statistics(t, cd, cl, n_cycles=10)
    assert s.frequency == pytest.approx(0.2, rel=1e-6)
    assert s.mean_cd == pytest.approx(1.3, rel=1e-4)
    assert s.settled


def test_growing_amplitude_is_not_settled() -> None:
    t, cd, cl = _signal()
    s = settled_cycle_statistics(t, cd, cl * np.exp(0.02 * t), n_cycles=10)
    assert not s.settled


def test_too_few_cycles_raises() -> None:
    t, cd, cl = _signal(n=200)  # 10 s, two cycles
    with pytest.raises(ValueError, match="insufficient settled history"):
        settled_cycle_statistics(t, cd, cl, n_cycles=20)


def test_numpy_integer_cycle_count_accepted() -> None:
    t, cd, cl = _signal()
    assert settled_cycle_statistics(t, cd, cl, n_cycles=np.int32(10)).n_cycles == 10


@pytest.mark.parametrize("bad", [True, np.bool_(True), 2.5, None, "10"])
def test_non_integer_cycle_count_refused(bad) -> None:
    t, cd, cl = _signal()
    with pytest.raises(TypeError):
        settled_cycle_statistics(t, cd, cl, n_cycles=bad)


@pytest.mark.parametrize("bad", [0, 1, -3])
def test_cycle_count_below_two_refused(bad) -> None:
    t, cd, cl = _signal()
    with pytest.raises(ValueError):
        settled_cycle_statistics(t, cd, cl, n_cycles=bad)


@pytest.mark.parametrize("bad", [0.0, -0.1, 1.5, float("nan"), True, None, 1j])
def test_settled_limit_domain(bad) -> None:
    t, cd, cl = _signal()
    with pytest.raises((TypeError, ValueError)):
        settled_cycle_statistics(t, cd, cl, n_cycles=10, settled_limit=bad)


@pytest.mark.parametrize("which", [0, 1, 2])
@pytest.mark.parametrize(
    "corrupt",
    [
        lambda a: np.where(np.arange(a.size) == 5, np.nan, a),
        lambda a: a.astype(complex),
        lambda a: np.ma.masked_array(a, mask=np.arange(a.size) == 5),
        lambda a: (a > 0),
        lambda a: a[:-1],
        lambda a: np.array([], dtype=float),
        lambda a: a.astype("timedelta64[s]"),
        lambda a: np.array(["x"] * a.size),
    ],
)
def test_bad_arrays_refused(which, corrupt) -> None:
    arrays = list(_signal())
    arrays[which] = corrupt(arrays[which])
    with pytest.raises((TypeError, ValueError)):
        settled_cycle_statistics(*arrays, n_cycles=10)


def test_times_must_increase() -> None:
    t, cd, cl = _signal()
    t[100] = t[99]
    with pytest.raises(ValueError, match="strictly increasing"):
        settled_cycle_statistics(t, cd, cl, n_cycles=10)


def test_builder_writes_wake_perturbation(tmp_path) -> None:
    cfg = CylinderConfig()
    case_dir = build_cylinder_case(cfg, parent_dir=tmp_path)
    text = (case_dir / "system" / "setFieldsDict").read_text()
    u = cfg.free_stream_velocity  # 0.001 m/s; D = 0.1 m
    assert f"volVectorFieldValue U ({u:.12g} 0 0)" in text
    assert f"volVectorFieldValue U ({u:.12g} {0.5 * u:.12g} 0)" in text
    assert "box (0.05 0 -0.1) (0.3 0.1 0.2);" in text


def _touch_pair():
    """Sine lift, period 5 s, with one lobe folded below zero (#6888 review)."""
    t = np.arange(2001) * 0.05  # 100 samples per cycle
    cl = np.sin(2 * np.pi * t / 5.0)
    cl[::100] = 0.0
    cl[50::100] = 0.0
    cl[1525:1575] = -np.abs(cl[1525:1575])  # dips back below zero: no crossing
    a = cl.copy()
    a[1550] = -1e-3  # dip peak just below zero
    b = cl.copy()
    b[1550] = 0.0  # dip peak exactly zero: touches, does not cross
    return t, a, b


def test_zero_touch_from_below_is_not_a_crossing() -> None:
    t, a, b = _touch_pair()
    sa = settled_cycle_statistics(t, np.ones_like(t), a, n_cycles=10)
    sb = settled_cycle_statistics(t, np.ones_like(t), b, n_cycles=10)
    # Ten whole cycles from 50 s to 100 s: f = 10 / 50 = 0.2 for both.
    assert sa.frequency == pytest.approx(0.2, rel=1e-12)
    assert sb.frequency == sa.frequency
    assert sb.window == sa.window == (50.0, 100.0)


def test_zero_run_then_rise_is_one_crossing() -> None:
    # (-, 0, 0, +) crosses once, at the first zero; (-, 0, 0, -) does not cross.
    from digitalmodel.solvers.openfoam.validation.cylinder_stats import _up_crossings

    t = np.arange(6.0)
    assert _up_crossings(t, np.array([-1.0, 0, 0, 1, -1, -1])).tolist() == [1.0]
    assert _up_crossings(t, np.array([-1.0, 0, 0, -1, -1, -1])).tolist() == []
    # A zero on the last sample is kept: the record ends on the crossing.
    assert _up_crossings(t, np.array([1.0, -1, -1, -1, -1, 0])).tolist() == [5.0]
    assert _up_crossings(t, np.array([1.0, -1, -1, -1, 0, 0])).tolist() == [4.0]
    # Integer input gives the same answer.
    assert _up_crossings(t, np.array([-1, 0, -1, 0, 2, 1])).tolist() == [3.0]
