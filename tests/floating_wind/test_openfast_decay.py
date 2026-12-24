"""Free-decay period from an OpenFAST record and period comparison (#5780)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.openfast_decay import compare_periods, decay_period
from digitalmodel.floating_wind.openfast_runner import read_openfast_out


def _decay(period_s=17.28, zeta=0.05, offset=0.3, dt=0.05, duration=200.0):
    """Linear damped free decay x0 + A exp(-zeta wn t) cos(wd t); wd = 2 pi / period_s."""
    t = np.arange(0.0, duration + dt / 2, dt)
    wd = 2.0 * math.pi / period_s
    wn = wd / math.sqrt(1.0 - zeta**2)
    return t, offset + 2.0 * np.exp(-zeta * wn * t) * np.cos(wd * t)


def test_damped_period_recovered():
    # Up-crossings of a linear damped decay are exactly one damped period apart.
    t, x = _decay()
    result = decay_period(t, x, equilibrium=0.3)
    assert result.period_s == pytest.approx(17.28, rel=1e-4)
    assert result.n_cycles == len(result.cycle_periods_s) >= 10
    assert np.allclose(result.cycle_periods_s, 17.28, rtol=1e-3)


def test_default_equilibrium_is_record_mean_after_skip():
    # Undamped: the record mean over whole cycles is the offset itself.
    t, x = _decay(period_s=25.45, zeta=0.0, offset=-1.5, duration=25.45 * 8)
    result = decay_period(t, x)
    assert result.equilibrium == pytest.approx(-1.5, abs=1e-2)
    assert result.period_s == pytest.approx(25.45, rel=1e-4)


def test_skip_drops_the_start_of_the_record():
    t, x = _decay()
    x = np.where(t < 30.0, x + 5.0 * np.sin(2.0 * math.pi * t / 3.0), x)
    assert decay_period(t, x, equilibrium=0.3, skip_s=30.0).period_s == pytest.approx(
        17.28, rel=1e-4)


def test_reads_an_openfast_out_record(tmp_path):
    t, x = _decay(dt=0.1, duration=120.0)
    rows = "\n".join(f"{a:.3f}\t{b:.6E}" for a, b in zip(t, x))
    out = tmp_path / "decay.out"
    out.write_text(f"\n header\n\nTime\tPtfmHeave\n(s)\t(m)\n{rows}\n")
    record = read_openfast_out(out)
    period = decay_period(record["Time"], record["PtfmHeave"], equilibrium=0.3).period_s
    assert period == pytest.approx(17.28, rel=1e-3)


def test_numpy_integer_and_float32_inputs_accepted():
    t = np.arange(0, 400, dtype=np.int32)  # 1 s steps
    x = np.cos(2.0 * math.pi * t / 40.0).astype(np.float32)
    result = decay_period(t, x, equilibrium=np.int32(0), skip_s=np.int64(0))
    assert result.period_s == pytest.approx(40.0, rel=1e-3)
    assert isinstance(result.period_s, float)


def _corrupt(values, index, item):
    cells = list(np.asarray(values, dtype=float))
    cells[index] = item
    return cells


_T, _X = _decay()


@pytest.mark.parametrize(
    "time, signal, error, match",
    [
        (_corrupt(_T, 5, float("nan")), _X, ValueError, "time must be finite"),
        (_T, _corrupt(_X, 5, float("nan")), ValueError, "signal must be finite"),
        (_T, _corrupt(_X, 5, float("inf")), ValueError, "signal must be finite"),
        (_T, _X[:-1], ValueError, "samples"),
        (_corrupt(_T, 5, _T[4]), _X, ValueError, "strictly increasing"),
        (_T.reshape(-1, 1), _X.reshape(-1, 1), ValueError, "one-dimensional"),
        ([], [], ValueError, "strictly increasing"),
        (_T > -1.0, _X, TypeError, "real numbers"),
        (_T, _X > 0.0, TypeError, "real numbers"),
        (_T, [str(v) for v in _X], TypeError, "real numbers"),
        (_T, _corrupt(_X, 5, "abc"), TypeError, "real numbers"),
        (_T, _corrupt(_X, 5, None), TypeError, "real numbers"),
        (_T, None, TypeError, "plain numeric"),
        (_T, np.ma.masked_array(_X, mask=_T > 100.0), TypeError, "plain numeric"),
        (np.ma.masked_array(_T, mask=_T > 100.0), _X, TypeError, "plain numeric"),
    ],
)
def test_bad_records_refused(time, signal, error, match):
    # Each record is the valid decay above with one defect, so only the input
    # check can refuse it; the unguarded record would give a period.
    with pytest.raises(error, match=match):
        decay_period(time, signal)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"equilibrium": float("nan")},
        {"equilibrium": True},
        {"equilibrium": np.bool_(False)},
        {"equilibrium": "0"},
        {"skip_s": -1.0},
        {"skip_s": float("nan")},
        {"skip_s": None},
        {"skip_s": True},
    ],
)
def test_bad_options_refused(kwargs):
    t, x = _decay()
    with pytest.raises((TypeError, ValueError)):
        decay_period(t, x, **kwargs)


def test_fewer_than_two_up_crossings_refused():
    t = np.linspace(0.0, 10.0, 101)
    with pytest.raises(ValueError, match="up-crossings"):
        decay_period(t, np.exp(-t), equilibrium=0.0)
    t, x = _decay()
    with pytest.raises(ValueError, match="up-crossings"):
        decay_period(t, x, skip_s=t[-1])


def test_compare_periods_against_reference():
    # OC4 README, Table 2: 113.7 s against the OpenFAST linearisation 106.9 s is +6.4 %.
    rows = compare_periods(
        {"surge": 113.7, "heave": np.float32(17.28)},
        {"surge": 106.9, "heave": 17.28, "yaw": 80.2},
    )
    assert [row.dof for row in rows] == ["surge", "heave", "yaw"]
    assert rows[0].difference_pct == pytest.approx(100 * (113.7 - 106.9) / 106.9)
    assert round(rows[0].difference_pct, 1) == 6.4
    assert rows[1].difference_pct == pytest.approx(0.0, abs=1e-4)
    # A motion missing from the measured set is not established, not zero.
    assert rows[2].measured_s is None and rows[2].difference_pct is None


@pytest.mark.parametrize(
    "measured, reference",
    [
        ({"surge": float("nan")}, {"surge": 106.9}),
        ({"surge": 113.7}, {"surge": 0.0}),
        ({"surge": -1.0}, {"surge": 106.9}),
        ({"surge": True}, {"surge": 106.9}),
        ({"surge": "113.7"}, {"surge": 106.9}),
        ({"surge": None}, {"surge": 106.9}),
        ({"surge": 113.7}, {"surge": None}),
        (None, {"surge": 106.9}),
        ({"surge": 113.7}, {}),
    ],
)
def test_compare_periods_refuses_bad_values(measured, reference):
    with pytest.raises((TypeError, ValueError)):
        compare_periods(measured, reference)
