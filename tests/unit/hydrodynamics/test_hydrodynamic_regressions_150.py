"""Synthetic hand checks for loads, probability and spectrum coverage."""
import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.added_resistance.models import OperatingPoint, Ship, Status
from digitalmodel.hydrodynamics.added_resistance.propulsion import CalmWaterCurve, added_shaft_power
from digitalmodel.hydrodynamics.added_resistance.reflection import ReflectionEvidence, stawave1
from digitalmodel.hydrodynamics.wageningen import WageningenBSeries, open_water_point
from digitalmodel.hydrodynamics.wang_passing_ship import WangVessel, wang_passing_forces, wang_sway
from digitalmodel.hydrodynamics.wave_spectra import SpectrumBandCoverageError, WaveSpectra
from digitalmodel.hydrodynamics.weibull_peaks import solve_weibull_shape, weibull_quantile


def test_exponential_endpoint():
    # CV=1 gives Gamma(3)/Gamma(2)^2=2 and scale=mean.
    shape = solve_weibull_shape(10, 10, lower=1)
    assert shape == 1
    assert weibull_quantile(0.99, 10, shape) == pytest.approx(10 * math.log(100))


def test_missing_deviation():
    with pytest.raises(ValueError, match="std"):
        solve_weibull_shape(10, math.nan)


VESSELS = WangVessel(200, 300), WangVessel(180, 240)


def test_unsigned_images():
    # Wang kernels integrated on both hulls for image indices -10 to 10.
    result = wang_passing_forces(40, 50, *VESSELS, 4, 1025, 14, np.uint8(10))
    assert (result.surge[0], result.sway[0], result.yaw[0]) == pytest.approx(
        (215010.83, 445765.06, 25399036.89)
    )


def test_shallow_abeam_sway():
    # Direct two-hull integration of Wang's sway kernel, 500 and 1000 pairs.
    assert wang_sway(0, 200, *VESSELS, 4, 1025, 12) == pytest.approx(81795.17, rel=1e-4)


@pytest.fixture
def weak_promotion():
    """Exercise NEP 50 on NumPy 1.26 as well as NumPy 2."""
    if not hasattr(np, "_set_promotion_state"):
        yield
        return
    previous = np._get_promotion_state()
    try:
        np._set_promotion_state("weak")
        yield
    finally:
        np._set_promotion_state(previous)


def test_b4_torque_power(weak_promotion):
    point = open_water_point(WageningenBSeries(4, 1, 0.55), 0.6, n_rev_s=2,
                             diameter_m=np.int16(8), density_kg_m3=1025, wake_development=0.5)
    # B4-55 polynomial at J=0.6 and P/D=1, Q=KQ rho n² D⁵.
    torque = 0.036568940741 * 1025 * 4 * 8**5
    assert point.torque_Nm == pytest.approx(torque)
    assert point.power_W == pytest.approx(4 * math.pi * torque)


def test_coarse_band():
    # Integrating the JONSWAP shape through the peak gives 0.66207/1.85843.
    with pytest.raises(SpectrumBandCoverageError, match="35.6%"):
        WaveSpectra().jonswap(4, 10, 5, 0.02, 2 * math.pi / 10, 5)


def test_coarse_samples_of_wide_band():
    # 20 points over 0.02-8 rad/s sample 38.9% of the m0 for Tp = 10 s;
    # the band itself holds almost all of it.
    with pytest.raises(SpectrumBandCoverageError, match="grid samples .* 38.9%"):
        WaveSpectra().jonswap(4, 10, 5, 0.02, 8, 20)


@pytest.mark.parametrize("hs", [True, np.bool_(True), np.timedelta64(4)])
def test_non_real_height(hs):
    with pytest.raises(TypeError):
        WaveSpectra().jonswap(hs, 10)


@pytest.mark.parametrize("omega,density", [
    ([], []), ([0.6], [3]), ([0.6, 0.6], [3, 3]), ([1, 2], [1]),
    ([1, 2], np.ma.array([1, 2], mask=[True, False])),
])
@pytest.mark.parametrize("measure", ["significant_height_from_spectrum", "wave_power"])
def test_missing_interval(measure, omega, density):
    with pytest.raises(ValueError):
        getattr(WaveSpectra(), measure)(omega, density)


def test_integer_density():
    # ITTC 2024 G-1, B=L_bow, R=rho*g*B*Hs²/16.
    result = stawave1(Ship(200, 32, 32, 10, np.int16(1025), np.int16(10)), OperatingPoint(10, 0),
                      ReflectionEvidence(2, 0.1, "measured", True))
    assert result.resistance_n == 82000


@pytest.mark.parametrize("heading,acceleration", [(0, 0.4905), (np.int8(-128), 0.1)])
def test_reflection_exclusions(heading, acceleration):
    result = stawave1(Ship(200, 32, 32, 10, 1025, 9.81), OperatingPoint(10, heading),
                      ReflectionEvidence(2, acceleration, "measured", True))
    assert result.status is Status.NOT_EVALUATED


def test_integer_shaft_power():
    assert added_shaft_power(np.int16(10000), np.int16(8), propulsive_efficiency=0.5) == 160000


def test_falling_unsigned_curve():
    with pytest.raises(ValueError, match="nondecreasing"):
        CalmWaterCurve([0, 5, 10], np.array([0, 100000, 80000], dtype=np.uint32))
