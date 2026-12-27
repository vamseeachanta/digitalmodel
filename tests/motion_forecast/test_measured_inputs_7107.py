"""measured and measured_source review for #7107 (report revision G): hand cases and F17, F18, F19."""

import math

import numpy as np
import pytest

from digitalmodel.motion_forecast.measured import MeasuredMotion
from digitalmodel.motion_forecast.measured_source import SyntheticMMS, from_csv

DOFS = ("surge", "sway", "heave", "roll", "pitch", "yaw")


def _measured(t, **dofs):
    t = np.asarray(t, dtype=float)
    base = {d: np.zeros_like(t) for d in DOFS}
    base.update(dofs)
    return MeasuredMotion(t=t, dof=base)


class _Truth:
    t = np.array([0.0, 1.0, 2.0, 3.0])
    dof = {d: np.array([0.1, 0.2, 0.3, 0.4]) for d in DOFS}


def test_window_keeps_the_boundary_sample():
    """Hand case: 100 to 160 s at 1 s, a 20 s window keeps t >= 140 s, so 21 samples."""
    t = np.arange(100.0, 161.0, 1.0)
    w = _measured(t, heave=0.01 * t).window(20.0)
    assert w.t.size == 21
    assert w.t[0] == 140.0 and w.now == 160.0
    assert w.at_now()["heave"] == pytest.approx(1.6, abs=1e-12)


def test_csv_record_now_is_the_last_row(tmp_path):
    """Hand case: two rows; now is the second row's t and at_now its values."""
    path = tmp_path / "mru.csv"
    path.write_text("t,surge,sway,heave,roll,pitch,yaw,extra\n"
                    "10.0,0,0,0.5,1.0,0,0,9\n"
                    "10.5,0,0,0.75,1.5,0,0,9\n")
    m = from_csv(str(path))
    assert m.now == 10.5
    assert m.at_now()["heave"] == 0.75 and m.at_now()["roll"] == 1.5


def test_zero_noise_reproduces_the_truth():
    m = SyntheticMMS(_Truth(), noise_std=0.0).read()
    assert np.array_equal(m.dof["heave"], _Truth.dof["heave"])


@pytest.mark.parametrize("bad", [math.inf, -math.inf])
def test_non_finite_time_is_refused(bad):
    """F17: an infinite time stamp passed the ascending check and became now."""
    with pytest.raises(ValueError, match="finite"):
        _measured([0.0, 1.0, bad] if bad > 0 else [bad, 0.0, 1.0])


@pytest.mark.parametrize("seconds", [math.nan, math.inf, True])
def test_window_length_must_be_a_finite_positive_number(seconds):
    """F18: NaN raised 't must be non-empty' and True was read as 1 s."""
    m = _measured([0.0, 1.0, 2.0, 3.0])
    with pytest.raises(ValueError, match="window seconds"):
        m.window(seconds)


@pytest.mark.parametrize("noise", [-0.1, math.nan, math.inf])
def test_noise_must_be_finite_and_not_negative(noise):
    """F19: a negative or NaN noise_std returned the noiseless truth; inf gave infinite motions."""
    with pytest.raises(ValueError, match="noise_std"):
        SyntheticMMS(_Truth(), noise_std=noise)
