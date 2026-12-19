"""Wake models against Lillgrund, a measured farm not used for tuning (#5199).

Measured row power: PyWake 2.6.5 (MIT licence) validation data, see
``src/digitalmodel/wind_energy/data/SOURCES.md``. The models run with the
constants tuned to Horns Rev 1 (k 0.027 Gaussian, 0.04 Jensen, direction
spread 5 deg); these tests pin the resulting error, they do not refit it.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.wind_energy.wake_validation import (
    TUNED_K,
    TUNED_SIGMA_DEG,
    lillgrund_errors,
    lillgrund_layout,
    lillgrund_rows,
    lillgrund_turbine,
)


def test_lillgrund_inputs():
    lay = lillgrund_layout()
    assert lay.n == 48
    curve = lillgrund_turbine()
    assert curve.rated_kw == pytest.approx(2300.0)
    assert float(curve.thrust_coefficient(9.0)) == pytest.approx(0.87)
    rows = lillgrund_rows()
    assert [(c.direction_deg, c.row) for c in rows] == [
        (222.0, "RowB"), (222.0, "RowD"), (207.0, "RowB"), (207.0, "RowD"),
        (120.0, "Row6"), (120.0, "Row4"), (105.0, "Row6"), (105.0, "Row4")]
    assert sum(c.turbines.size - 1 for c in rows) == 48  # measured downstream turbines
    first = rows[0]
    assert first.power_ratio[1] == pytest.approx(0.3493)
    assert first.standard_error[1] == pytest.approx(0.1708 / np.sqrt(291))
    # Row B: 4.3 D spacing, aligned with 222 deg; row 6: 3.3 D, aligned with 120 deg
    for case, spacing, bearing in ((rows[0], 4.32, 42.0), (rows[4], 3.31, 300.0)):
        t = case.turbines
        d = np.hypot(np.diff(lay.x[t]), np.diff(lay.y[t]))
        assert np.allclose(d / curve.rotor_diameter_m, spacing, atol=0.01)
        b = np.degrees(np.arctan2(lay.x[t[-1]] - lay.x[t[0]], lay.y[t[-1]] - lay.y[t[0]])) % 360.0
        assert b == pytest.approx(bearing, abs=0.5)


def test_constants_are_the_tuned_ones():
    assert TUNED_K == {"gaussian": 0.027, "jensen": 0.04}
    assert TUNED_SIGMA_DEG == 5.0


@pytest.mark.parametrize("model,rms,mean_error", [("gaussian", 0.1318, 0.0558), ("jensen", 0.0941, -0.0097)])
def test_lillgrund_error_of_tuned_models(model, rms, mean_error):
    r = lillgrund_errors(model)
    assert r["points"] == 48
    assert r["rms"] == pytest.approx(rms, abs=5e-4)
    assert r["mean_error"] == pytest.approx(mean_error, abs=5e-4)
    # Far above the Horns Rev 1 calibration errors (0.036 Gaussian, 0.052 Jensen)
    assert r["rms"] > 1.8 * {"gaussian": 0.036, "jensen": 0.052}[model]


def test_gaussian_deep_row_at_207_deg_overpredicts_power():
    case = next(c for c in lillgrund_errors("gaussian")["cases"]
                if c["direction_deg"] == 207.0 and c["row"] == "RowD")
    assert case["model_ratio"][-1] == pytest.approx(0.566, abs=0.002)
    assert case["measured_ratio"][-1] == pytest.approx(0.2786)


@pytest.mark.parametrize("model", ["gaussian", "jensen"])
def test_no_direction_spread_reaches_the_horns_rev_error(model):
    """Sensitivity only: the best spread in 0 to 10 deg still leaves the error far above Horns Rev."""
    best = min(lillgrund_errors(model, sigma_deg=s)["rms"] for s in (0.0, 3.0, 5.0, 6.0, 8.0))
    assert best > 0.08
