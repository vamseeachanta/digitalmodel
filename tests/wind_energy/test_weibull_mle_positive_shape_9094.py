"""fit_weibull_mle keeps the shape factor k positive (#9094).

The MLE shape equation g(k) = sum(u^k ln u)/sum(u^k) - 1/k - mean(ln u) = 0
has exactly one root on k > 0 (g rises with k there). A Newton step from the
moments start could jump past k = 0 and settle on a negative root, so the
reference here is a plain bisection on k > 0.
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.wind_energy import resource


def _shape_equation(u, k):
    lnu = np.log(u)
    x = (u / u.max()) ** k
    return (x * lnu).sum() / x.sum() - 1.0 / k - lnu.mean()


def _bisect_k(u):
    u = np.asarray(u, dtype=float)
    lo, hi = 1e-6, 1e3
    for _ in range(400):
        mid = 0.5 * (lo + hi)
        if _shape_equation(u, mid) > 0.0:
            hi = mid
        else:
            lo = mid
    return 0.5 * (lo + hi)


def _scale(u, k):
    u = np.asarray(u, dtype=float)
    return float(np.mean(u**k) ** (1.0 / k))


def test_wide_record_from_issue_gives_positive_root():
    u = [0.01, 1.0, 10.0, 1000.0]
    fit = resource.fit_weibull_mle(u)
    assert fit.k > 0.0
    assert fit.k == pytest.approx(0.26589, abs=5e-6)
    assert fit.A == pytest.approx(25.006, abs=5e-4)
    assert fit.k == pytest.approx(_bisect_k(u), rel=1e-9)
    assert fit.A == pytest.approx(_scale(u, fit.k), rel=1e-9)


@pytest.mark.parametrize(
    "u",
    [
        np.array([1, 10, 100, 1000, 10000], dtype=np.int32),
        np.array([0.01, 1.0, 10.0, 1000.0], dtype=np.float32),
        [0.0, 0.01, 1.0, 10.0, 1000.0],  # zero speed is dropped
        [np.nan, 0.01, 1.0, 10.0, 1000.0],  # NaN is dropped by _clean
        [0.001, 1000.0],  # two records, the fewest accepted
    ],
)
def test_wide_records_of_other_types_give_positive_root(u):
    fit = resource.fit_weibull_mle(u)
    v = np.asarray(u, dtype=float)
    v = v[np.isfinite(v) & (v > 0.0)]
    assert fit.k > 0.0
    assert fit.k == pytest.approx(_bisect_k(v), rel=1e-9)
    assert fit.A == pytest.approx(_scale(v, fit.k), rel=1e-9)


def test_ordinary_record_is_unchanged():
    rng = np.random.default_rng(7)
    u = 9.0 * rng.weibull(2.1, 5_000)
    fit = resource.fit_weibull_mle(u)
    assert fit.k == pytest.approx(_bisect_k(u), rel=1e-9)
    assert fit.k == pytest.approx(2.1, rel=0.05)
