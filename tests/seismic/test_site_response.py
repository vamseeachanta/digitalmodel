"""Hand checks for the damped layer-on-rock transfer function (#1185).

Layer h=25 m and vs=200 m/s, so h/vs=1/8 s and k*h=pi*f/4 when undamped.
Soil impedance 2000*200=4e5; rock 2500*320=8e5, so alpha=0.5.
"""

import math

import numpy as np
import pytest

from digitalmodel.seismic.elastic_layer import elastic_layer_amplification
from digitalmodel.seismic.site_response import layer_on_rock_transfer

SOIL = dict(thickness_m=25.0, soil_shear_wave_speed_m_s=200.0, soil_density_kg_m3=2000.0)
ROCK = dict(rock_shear_wave_speed_m_s=320.0, rock_density_kg_m3=2500.0)


def transfer(frequency_hz, soil_damping=0.0, rock_damping=0.0, **override):
    kwargs = {**SOIL, **ROCK, "soil_damping_ratio": soil_damping,
              "rock_damping_ratio": rock_damping, **override}
    return layer_on_rock_transfer(frequency_hz, **kwargs)


def test_dc_transfer_is_unity():
    assert transfer([0.0]).tolist() == [1.0 + 0.0j]


def test_soil_equal_to_rock_is_a_pure_travel_time_delay():
    """alpha=1: F=1/(cos x + i sin x)=exp(-i x); x=pi/4 at 1 Hz."""
    result = transfer([1.0], soil_damping=0.0, rock_shear_wave_speed_m_s=200.0,
                      rock_density_kg_m3=2000.0)
    expected = math.sqrt(2) / 2 * (1 - 1j)
    assert result[0] == pytest.approx(expected, abs=1e-14)


def test_undamped_resonance_is_inverse_impedance_ratio():
    """f=vs/(4h)=2 Hz: cos=0, sin=1, so F=1/(0.5i)=-2i and |F|=2."""
    result = transfer([2.0, 6.0])
    assert result[0] == pytest.approx(-2j, abs=1e-14)
    assert result[1] == pytest.approx(2j, abs=1e-14)  # sin(3*pi/2)=-1


def test_damped_resonance_matches_small_damping_estimate():
    """k*h ~ (pi/2)(1-i*xi): |F| ~ 1/(alpha + pi*xi/2) = 1/(0.5+0.0785) = 1.7285.

    Neglected terms are of order xi**2 (0.25 %), so a 1 % band is used.
    """
    result = transfer([2.0], soil_damping=0.05)
    assert abs(result[0]) == pytest.approx(1 / (0.5 + math.pi * 0.05 / 2), rel=1e-2)
    assert abs(result[0]) < 2.0


def test_stiff_rock_limit_matches_elastic_layer():
    stiff = transfer(np.array([1.0, 3.0]), rock_density_kg_m3=1e15)
    for f, value in zip([1.0, 3.0], stiff):
        expected = elastic_layer_amplification(f, 25.0, 200.0).amplification
        assert abs(value) == pytest.approx(expected, rel=1e-8)


def test_high_frequency_damped_layer_does_not_overflow():
    result = transfer(np.array([1e6]), soil_damping=0.2)
    assert np.isfinite(result).all() and abs(result[0]) < 1e-300


def test_numpy_integer_inputs_are_accepted():
    result = transfer(np.array([0, 2], dtype=np.int32), thickness_m=np.int32(25))
    assert result[1] == pytest.approx(-2j, abs=1e-14)


@pytest.mark.parametrize("frequencies", [
    [float("nan")], [-1.0], [True], [1.0 + 1.0j], None, ["1.0"],
    np.ma.masked_array([1.0, 2.0], mask=[False, True]),
    np.array([1], dtype="timedelta64[s]"),
])
def test_bad_frequencies_are_refused(frequencies):
    with pytest.raises(ValueError):
        transfer(frequencies)


@pytest.mark.parametrize("name", [
    "thickness_m", "soil_shear_wave_speed_m_s", "soil_density_kg_m3",
    "rock_shear_wave_speed_m_s", "rock_density_kg_m3", "soil_damping_ratio",
    "rock_damping_ratio",
])
@pytest.mark.parametrize("value", [
    float("nan"), float("inf"), -1.0, True, np.bool_(True), None, 1j, "1.0",
    np.timedelta64(1, "s"),
])
def test_bad_scalars_are_refused(name, value):
    with pytest.raises((ValueError, TypeError)):
        transfer([1.0], **{name: value})


@pytest.mark.parametrize("name", ["thickness_m", "soil_shear_wave_speed_m_s"])
def test_zero_length_or_speed_is_refused(name):
    with pytest.raises(ValueError):
        transfer([1.0], **{name: 0.0})


@pytest.mark.parametrize("damping", [1.0, 1.5])
def test_damping_ratio_at_or_above_one_is_refused(damping):
    with pytest.raises(ValueError):
        transfer([1.0], soil_damping=damping)


def test_phase_overflow_is_refused():
    with pytest.raises(ValueError):
        transfer([1e308], thickness_m=1e10, soil_shear_wave_speed_m_s=1e-10)


def test_off_resonance_undamped_matches_hand_value():
    """x=pi/4, alpha=0.5: F=sqrt(2)/(1+0.5i)=sqrt(2)*(1-0.5i)/1.25."""
    result = transfer([1.0])
    assert result[0] == pytest.approx(math.sqrt(2) * (1 - 0.5j) / 1.25, abs=1e-14)
