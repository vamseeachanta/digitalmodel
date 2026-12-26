"""Duplicate engines (#5433 D6): S-N fitting of fatigue test data.

Every member that fits log10 N = log10 a - m log10 S runs on the same 50
failure-only data sets: 5 generating curves times 10 random seeds of
``woehler_fitting.generate_test_data`` with the run-outs dropped. On such data
least squares and the censored maximum likelihood of ``fatlas_benchmark.fit_sn``
are the same estimate, so slope and intercept must agree. The audit note is
docs/audits/duplicate-engines-2026-12-20.md, section "S-N fitting (D6)".
"""

from __future__ import annotations

import math
import warnings

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue.fatlas_benchmark import fit_sn
from digitalmodel.fatigue.woehler_fitting import (
    _fallback_log_regression,
    fit_woehler_curve,
    generate_test_data,
)
from digitalmodel.structural.fatigue.sn_curves import SNDataFitting

# (m, log10 a); 12.164 and 11.855 are DNV-RP-C203 (October 2011) Table 2-1 D and F in air.
CURVES = [(3.0, 12.164), (3.0, 11.855), (3.5, 13.0), (4.0, 13.5), (5.0, 15.606)]
CASES = [(m, log_a, seed) for m, log_a in CURVES for seed in range(10)]
RTOL_LSQ = 1e-9  # closed-form least squares
RTOL_ML = 1e-6  # Nelder-Mead stops at xatol 1e-10 on log a, m and log sd


def _failures(m, log_a, seed):
    data = generate_test_data(m, log_a, n_samples=20, seed=seed)
    return data[~data["runout"]].reset_index(drop=True)


def test_fifty_cases():
    assert len(CASES) == 50


@pytest.mark.parametrize("m,log_a,seed", CASES)
def test_fitting_members_give_the_same_slope_and_intercept(m, log_a, seed):
    data = _failures(m, log_a, seed)
    s, n = data["stress_range"].to_numpy(), data["cycles"].to_numpy()
    curve, _ = SNDataFitting.fit_power_law(data.rename(columns={"cycles": "cycles_to_failure"}))
    ref_m, ref_log_a = curve.m, math.log10(curve.A)

    fallback = _fallback_log_regression(data)
    with warnings.catch_warnings():
        warnings.filterwarnings("error", message="pyLife .* fitting failed")
        elementary = fit_woehler_curve(data, method="elementary")
    ml = fit_sn(s, n, np.zeros(len(s), dtype=bool))

    for fit in (fallback, elementary):
        k = fit["k_1"]
        assert math.isclose(k, ref_m, rel_tol=RTOL_LSQ)
        # pyLife 2.3 Elementary._transition_cycles evaluates ND at 0.1
        # when there are no run-outs and the reported SD is zero.
        stress = fit["SD"] if fit["SD"] != 0 else 0.1
        log_a_fit = math.log10(fit["ND"]) + k * math.log10(stress)
        assert math.isclose(log_a_fit, ref_log_a, rel_tol=RTOL_LSQ)
    assert math.isclose(ml.m, ref_m, rel_tol=RTOL_ML)
    assert math.isclose(ml.log_a, ref_log_a, rel_tol=RTOL_ML)


@pytest.mark.parametrize("m,log_a,seed", CASES[::10])
def test_fit_power_law_gives_finite_life_where_specimens_failed(m, log_a, seed):
    """Failure-only data hold no endurance limit; no failed stress gets infinite life."""
    data = _failures(m, log_a, seed).rename(columns={"cycles": "cycles_to_failure"})
    curve, _ = SNDataFitting.fit_power_law(data)
    lives = curve.get_allowable_cycles(data["stress_range"].to_numpy(dtype=float))
    assert np.isfinite(lives).all()
    assert curve.fatigue_limit == 0.0


def _frame(stress, cycles):
    return pd.DataFrame({"stress_range": stress, "cycles_to_failure": cycles})


@pytest.mark.parametrize(
    "stress,cycles",
    [
        ([100.0, 200.0, np.nan, 150.0], [1e6, 1e5, 5e4, 2e5]),
        ([100.0, 200.0, 300.0, 150.0], [1e6, np.inf, 5e4, 2e5]),
        ([100.0, 0.0, 300.0, 150.0], [1e6, 1e5, 5e4, 2e5]),
        ([100.0, 200.0, 300.0, 150.0], [1e6, -1e5, 5e4, 2e5]),
        ([True, False, True, True], [1e6, 1e5, 5e4, 2e5]),
        ([100.0, None, 300.0, 150.0], [1e6, 1e5, 5e4, 2e5]),
        ([100.0, 200.0, 300.0, 150.0], ["1e6", "1e5", "5e4", "2e5"]),
        ([100.0, 200.0, 300.0, 150.0], [1e6 + 1j, 1e5, 5e4, 2e5]),
        ([100.0, 200.0, 300.0, 150.0], pd.to_timedelta([1, 2, 3, 4], unit="s")),
    ],
)
def test_fit_power_law_refuses_bad_entries(stress, cycles):
    with pytest.raises(ValueError):
        SNDataFitting.fit_power_law(_frame(stress, cycles))


def test_fit_power_law_refuses_a_missing_column():
    with pytest.raises(ValueError, match="cycles_to_failure"):
        SNDataFitting.fit_power_law(pd.DataFrame({"stress_range": [1.0, 2.0, 3.0]}))


def test_fit_power_law_accepts_int32():
    stress = np.array([100, 150, 200, 250], dtype=np.int32)
    curve, stats = SNDataFitting.fit_power_law(_frame(stress, (2e12 * stress ** -3.0)))
    assert math.isclose(curve.m, 3.0, rel_tol=1e-9)
    assert stats["n_points"] == 4


@pytest.mark.parametrize("bad", [None, True, np.nan, "bad", 0, -1, 1e308])
def test_fit_requires_a_dataframe(bad):
    with pytest.raises(ValueError, match="test_data"):
        SNDataFitting.fit_power_law(bad)


def test_fit_requires_unambiguous_column_names():
    data = _frame([1, 2, 4], [8, 4, 2])
    with pytest.raises(ValueError, match="stress_range"):
        SNDataFitting.fit_power_law(pd.concat([data, data], axis=1))
    with pytest.raises(ValueError, match="column"):
        SNDataFitting.fit_power_law(data, cycles_col=[])


@pytest.mark.parametrize("stress", [[1, 2, 4], [20, 40, 80]])
@pytest.mark.parametrize("cycles", [[100] * 3, [2, 1, 2], [1, 2, 4]])
def test_fit_requires_life_to_decrease_with_stress(stress, cycles):
    # With equally spaced log stresses the slope depends on the two endpoints.
    with pytest.raises(ValueError, match="decrease"):
        SNDataFitting.fit_power_law(_frame(stress, cycles))


@pytest.mark.parametrize(
    "stress,cycles",
    [
        ([100, 101, 102], [800, 100, 12.5]),  # A overflows
        ([0.001, 0.00101, 0.00102], [800, 100, 12.5]),  # A underflows
        ([1, 1e50, 1e100], [1e250, 1e50, 1e-150]),  # S**-4 underflows
    ],
)
def test_fit_refuses_unrepresentable_curve(stress, cycles):
    with pytest.raises(ValueError, match="represent"):
        SNDataFitting.fit_power_law(_frame(stress, cycles))


def test_fit_at_stress_resolution_and_minimum_sample_size():
    with pytest.raises(ValueError, match="distinct stress"):
        SNDataFitting.fit_power_law(_frame([999999999, 1e9, 1e9], [8, 1, 1]))
    # By hand, doubling S divides N by 8, so m = 3 and A = 8e7.
    curve, stats = SNDataFitting.fit_power_law(_frame([1, 2, 2], [8e7, 1e7, 1e7]))
    assert curve.m == pytest.approx(3)
    assert curve.A == pytest.approx(8e7)
    assert stats["r_squared"] == pytest.approx(1)
    assert curve.get_allowable_cycles([1, 2, 4]) == pytest.approx([1e7, 1e7, 1.25e6])
