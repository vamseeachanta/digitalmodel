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
        decay_period(t, x, equilibrium=0.3, skip_s=t[-1])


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


# --- Follow-up to #6696 (after-merge read) ---------------------------------


@pytest.mark.parametrize(
    "period_s, zeta, cycles",
    [
        (17.28, 0.1, 10),  # the read's repro: the record mean gave 17.6318 s
        (17.28, 0.2, 20),  # the read's worst case: +4.56 % with the mean
        (106.9, 0.05, 40),
        (25.45, 0.02, 5),
    ],
)
def test_default_equilibrium_recovers_damped_period(period_s, zeta, cycles):
    # The mean of a decay record is pulled toward the release displacement;
    # the default level is now fitted to the extremes, which for linear
    # damping form a geometric series about the true level.
    t, x = _decay(period_s=period_s, zeta=zeta, offset=0.3, duration=period_s * cycles)
    result = decay_period(t, x)
    assert result.equilibrium == pytest.approx(0.3, abs=1e-4)
    assert result.period_s == pytest.approx(period_s, rel=1e-3)


def test_default_equilibrium_on_a_four_digit_openfast_record(tmp_path):
    # 600 s heave decay written with 4 significant figures (ES10.3E2).
    t, x = _decay(zeta=0.05, offset=0.3, dt=0.05, duration=600.0)
    rows = "\n".join(f"{a:.3f}\t{b:10.3E}" for a, b in zip(t, x))
    out = tmp_path / "decay.out"
    out.write_text(f"\n header\n\nTime\tPtfmHeave\n(s)\t(m)\n{rows}\n")
    record = read_openfast_out(out)
    result = decay_period(record["Time"], record["PtfmHeave"])
    assert result.period_s == pytest.approx(17.28, rel=2e-3)


def test_default_equilibrium_with_numpy_integer_records():
    # int64 seconds and an int16 signal in millimetres about 300 mm.
    t = np.arange(0, 400, dtype=np.int64)
    x = np.round(300 + 2000 * np.cos(2.0 * math.pi * t / 40.0)).astype(np.int16)
    result = decay_period(t, x)
    assert result.equilibrium == pytest.approx(300.0, abs=0.5)
    assert result.period_s == pytest.approx(40.0, rel=1e-3)


def test_default_equilibrium_needs_three_extremes():
    t = np.linspace(0.0, 1.0, 11)
    with pytest.raises(ValueError, match="extremes"):
        decay_period(t, t)


def test_touch_from_below_is_not_an_up_crossing():
    # -1, 0, -1 touches the level and never goes above it. The real
    # up-crossings are at 4.5 s and 6 + 1/1.5 s, so one cycle of 13/6 s.
    t = np.arange(9.0)
    x = [-1.0, 0.0, -1.0, -2.0, -1.0, 1.0, -1.0, 0.5, -1.0]
    result = decay_period(t, x, equilibrium=0.0)
    assert result.n_cycles == 1
    assert result.period_s == pytest.approx(13.0 / 6.0, rel=1e-12)


def test_crossing_through_a_zero_sample_counted_once():
    # -1, 0, 1 crosses at the zero sample: crossings at 1 s and 4 s.
    result = decay_period(np.arange(6.0), [-1.0, 0.0, 1.0, -1.0, 0.0, 1.0], equilibrium=0.0)
    assert result.n_cycles == 1
    assert result.period_s == 3.0


@pytest.mark.parametrize(
    "measured, reference, exact",
    [
        (1e307, 2e306, 400.0),
        (17.28, 1e308, -100.0),
        (1.5e307, 1e307, 50.0),
    ],
)
def test_compare_periods_does_not_overflow(measured, reference, exact):
    (row,) = compare_periods({"surge": measured}, {"surge": reference})
    assert row.difference_pct == pytest.approx(exact, rel=1e-12)


@pytest.mark.parametrize(
    "time, signal, level, exact",
    [
        # y[k+1] - y[k] overflowed: crossings 0.75 s and 2.5 s.
        ([0.0, 1.0, 2.0, 3.0], [-1.5e308, 5e307, -1.0, 1.0], 0.0, 1.75),
        # x - level overflowed: crossings 1/6 s and 2 + 1/3 s.
        ([0.0, 1.0, 2.0, 3.0, 4.0, 5.0],
         [-1.5e308, 1.5e308, -1.5e308, 1.0, -1.0, 1.5e308], -1e308, 13.0 / 6.0),
        # t[k+1] - t[k] overflowed: crossings 0 s and 1.77e308 s.
        ([-1.7e308, 1.7e308, 1.75e308, 1.79e308], [-1.0, 1.0, -1.0, 1.0], 0.0, 1.77e308),
    ],
)
def test_decay_period_near_the_float_limit(time, signal, level, exact):
    result = decay_period(time, signal, equilibrium=level)
    assert result.period_s == pytest.approx(exact, rel=1e-12)


def test_period_that_does_not_fit_a_float_refused():
    # Crossings at -1.65e308 s and 1.745e308 s: 3.395e308 s exceeds the float range.
    with pytest.raises(ValueError, match="fit"):
        decay_period([-1.7e308, -1.6e308, 1.7e308, 1.79e308], [-1.0, 1.0, -1.0, 1.0],
                     equilibrium=0.0)


@pytest.mark.parametrize(
    "signal, error",
    [
        ([float("nan")] * 4001, ValueError),  # a channel that is all NaN
        ([None] * 4001, TypeError),  # a fully missing column
        (np.full(4001, np.nan, dtype=np.float32), ValueError),
    ],
)
def test_missing_column_refused(signal, error):
    with pytest.raises(error):
        decay_period(_T, signal)


def test_boolean_cannot_supply_a_crossing():
    with pytest.raises((ValueError, TypeError)):
        decay_period([0, 1, 2, 3, 4], [-1, 1, -1, True, -1], equilibrium=0)
