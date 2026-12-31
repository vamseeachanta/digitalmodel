"""Issue #7275: a height within rel 1e-9 of the restricted height counts as on it.

The ISO 19901-1 register entry (froya.iso.coefficients) is confirmed only at
z = 10 m. A 10 m height built from 100 steps of 0.1 m is 9.99999999999998 in
floating point and was refused by an exact ``!=`` comparison.

Hand check (c0 = 0, i2 = 0): Iu = 0.06 x (1 + 0.043 x 35) = 0.1503,
gust = 1 - 0.41 x 0.1503 x ln(600 / 3600) = 1.1104136, U = 35 x 1.1104136
= 38.864476 m/s.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wind.averaging import FroyaTypeModel
from digitalmodel.wind.sources import load_register

pytestmark = pytest.mark.timeout(10)

U_10M = 38.864475782


@pytest.fixture(scope="module")
def iso():
    return FroyaTypeModel.from_mapping("iso", load_register()["froya.iso.coefficients"])


def _steps(step: float, n: int) -> float:
    z = 0.0
    for _ in range(n):
        z += step
    return z


@pytest.mark.parametrize(
    "z",
    [_steps(0.1, 100), sum([0.1] * 100), 10.0, 10, np.int32(10), np.float32(10.0),
     10.0 * (1.0 + 1e-10), 10.0 * (1.0 - 1e-10), 4 * 2.5, 0.2 * 50],
    ids=repr,
)
def test_height_on_restricted_height_is_accepted(iso, z):
    assert math.isclose(iso.speed(35.0, "10 min", z), U_10M, rel_tol=1e-9)


def test_steps_give_the_same_speed_as_exact_10m(iso):
    assert iso.speed(35.0, 600, _steps(0.1, 100)) == iso.speed(35.0, 600, 10.0)


@pytest.mark.parametrize("z", [10.0 * (1.0 + 1e-8), 10.0 * (1.0 - 1e-8), 9.9, 10.1, 20.0, 1.0],
                         ids=repr)
def test_height_off_restricted_height_is_refused(iso, z):
    with pytest.raises(ValueError, match="restricted height"):
        iso.speed(35.0, "10 min", z)


@pytest.mark.parametrize("bad", [math.nan, math.inf, True, np.bool_(True), None, "10", 10 + 0j],
                         ids=repr)
def test_bad_height_still_refused(iso, bad):
    with pytest.raises((TypeError, ValueError)):
        iso.speed(35.0, "10 min", bad)


@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -10.0, True, "10"], ids=repr)
def test_bad_restricted_height_refused(bad):
    coeffs = dict(load_register()["froya.iso.coefficients"].require())
    coeffs["restricted_height"] = bad
    with pytest.raises((TypeError, ValueError)):
        FroyaTypeModel.from_mapping("iso", coeffs)
