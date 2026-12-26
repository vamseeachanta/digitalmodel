"""Wind-assist review for #7115. All thrust and route inputs are assumed."""

import math

import pytest

from digitalmodel.alt_fuel_ship_sizing import (
    ThrustMatrix,
    WindRoseBin,
    interpolate_thrust,
    wind_assist_saving,
)
from digitalmodel.alt_fuel_ship_sizing.wind_assist import fold_twa_deg

MATRIX = ThrustMatrix.from_lists([5, 10], [0, 90], [[-10, 50], [-20, 100]])
ROSE = [WindRoseBin(10, 90, 1)]
INVALID = [None, True, False, "0.5", math.nan, math.inf, -math.inf, 10**400]


@pytest.mark.parametrize("bad", INVALID)
@pytest.mark.parametrize("make", [ThrustMatrix, ThrustMatrix.from_lists])
def test_matrix_rejects_invalid_numbers_before_conversion(make, bad):
    with pytest.raises(ValueError, match="tws_mps"):
        make([bad, 10], [0, 90], [[0, 1], [2, 3]])
    with pytest.raises(ValueError, match="twa_deg"):
        make([5, 10], [bad, 90], [[0, 1], [2, 3]])
    with pytest.raises(ValueError, match="thrust_kn"):
        make([5, 10], [0, 90], [[0, 1], [2, bad]])


@pytest.mark.parametrize("bad", INVALID)
def test_bin_and_lookup_reject_invalid_numbers(bad):
    with pytest.raises(ValueError, match="tws_mps"):
        WindRoseBin(bad, 90, 1)
    with pytest.raises(ValueError, match="twa_deg"):
        WindRoseBin(5, bad, 1)
    with pytest.raises(ValueError, match="probability"):
        WindRoseBin(5, 90, bad)
    with pytest.raises(ValueError, match="tws_mps"):
        interpolate_thrust(MATRIX, bad, 90)
    with pytest.raises(ValueError, match="twa_deg"):
        interpolate_thrust(MATRIX, 5, bad)
    with pytest.raises(ValueError, match="twa_deg"):
        fold_twa_deg(bad)


@pytest.mark.parametrize("bad", INVALID)
def test_saving_rejects_invalid_numbers(bad):
    args = dict(
        ship_speed_kn=12,
        required_shaft_power_kw=500,
        propulsive_efficiency=0.7,
        probability_tolerance=1e-6,
    )
    for name in args:
        with pytest.raises(ValueError, match=name):
            wind_assist_saving(MATRIX, ROSE, **{**args, name: bad})


@pytest.mark.parametrize("bad", [None, True, "12", 1])
def test_rejects_malformed_containers(bad):
    with pytest.raises(ValueError, match="tws_mps"):
        ThrustMatrix.from_lists(bad, [0, 90], [[0, 1], [2, 3]])
    with pytest.raises(ValueError, match="thrust_kn"):
        ThrustMatrix([5, 10], [0, 90], [bad, [2, 3]])
    with pytest.raises(ValueError, match="matrix"):
        interpolate_thrust(bad, 5, 90)
    for rose in (bad, [bad]):
        with pytest.raises(ValueError, match="wind_rose"):
            wind_assist_saving(MATRIX, rose, 12, 500, 0.7)


def test_no_propulsion_credit_in_calm():
    with pytest.raises(ValueError, match="thrust_kn"):
        ThrustMatrix([0, 5], [0, 90], [[0, 1], [0, 10]])
    matrix = ThrustMatrix([0, 5], [0, 90], [[-5, 0], [0, 10]])
    assert interpolate_thrust(matrix, 0, 0) == -5
    assert (
        wind_assist_saving(matrix, [WindRoseBin(0, 0, 1)], 12, 500, 0.7).saving_fraction
        == 0
    )


def test_domain_limits():
    for angles in ([-1, 90], [0, 181], [90, 90]):
        with pytest.raises(ValueError, match="twa_deg"):
            ThrustMatrix([5, 10], angles, [[0, 1], [2, 3]])
    for speeds in ([-1, 10], [10, 5]):
        with pytest.raises(ValueError, match="tws_mps"):
            ThrustMatrix(speeds, [0, 90], [[0, 1], [2, 3]])
    with pytest.raises(ValueError, match="tws_mps"):
        interpolate_thrust(MATRIX, -1, 90)
    with pytest.raises(ValueError, match="tws_mps"):
        WindRoseBin(-1, 90, 1)
    for p in (-0.1, 1.1):
        with pytest.raises(ValueError, match="probability"):
            WindRoseBin(5, 90, p)
    for speed, power, eta, tol in [
        (0, 1, 1, 0),
        (1, -1, 1, 0),
        (1, 0, 1, 0),
        (1, 1, 0, 0),
        (1, 1, 1.1, 0),
        (1, 1, 1, -1),
        (1, 1, 1, 0.5),
    ]:
        with pytest.raises(ValueError):
            wind_assist_saving(MATRIX, ROSE, speed, power, eta, tol)


def test_invalid_power_cannot_be_capped_into_full_saving():
    with pytest.raises(ValueError, match="power"):
        wind_assist_saving(MATRIX, ROSE, 1e308, 500, 0.7)


def test_roundoff_excess_cannot_create_power():
    almost = [WindRoseBin(10, 90, 0.5), WindRoseBin(10, 90, 0.5000005)]
    with pytest.raises(ValueError, match="probabilities"):
        wind_assist_saving(MATRIX, almost, 12, 500, 0.7, probability_tolerance=0)
    result = wind_assist_saving(MATRIX, almost, 12, 500, 0.7)
    assert result.saving_fraction == 1
    assert result.effective_shaft_power_kw == 0
    mixed = [almost[0], WindRoseBin(10, 0, 0.5000005)]
    result = wind_assist_saving(MATRIX, mixed, 12, 500, 0.7)
    assert result.expected_power_saving_kw == pytest.approx(250 / 1.0000005, rel=1e-12)


def test_lookup_edges_and_published_speed_conversion():
    assert fold_twa_deg(-420) == 60
    assert interpolate_thrust(MATRIX, 0, 90) == 0
    assert interpolate_thrust(MATRIX, 2.5, 90) == 50 / 4
    assert interpolate_thrust(MATRIX, 15, 150) == 100
    assert interpolate_thrust(MATRIX, 7.5, 300) == pytest.approx((30 + 60) / 2)
    # 100 kN, 1 kn, unit efficiency. NIST SP 811 (2008), Appendix B.8, knot.
    result = wind_assist_saving(MATRIX, ROSE, 1, 500, 1)
    assert result.expected_power_saving_kw == pytest.approx(100 * 0.5144444, abs=5e-6)


@pytest.mark.parametrize(
    ("x", "y", "z", "published"),
    [(2.1, 6.2, 8.3, 125.80469388), (3.3, 5.2, 7.1, 146.30069388)],
)
def test_published_grid_interpolation(x, y, z, published):
    """SciPy 1.15.3, RegularGridInterpolator, Examples, first 3-D grid.

    The published function is linear in z. Interpolating z first is exact,
    leaving a bilinear lookup on each slice. These are numerical test data.
    """
    xs = [1 + 0.3 * i for i in range(11)]
    ys = [4 + j / 7 for j in range(22)]
    values = [[2 * a**3 + 3 * b**2 - z for b in ys] for a in xs]
    matrix = ThrustMatrix.from_lists(xs, ys, values)
    assert interpolate_thrust(matrix, x, y) == pytest.approx(published, abs=5e-9)
