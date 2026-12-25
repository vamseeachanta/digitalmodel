"""Hand checks for the damped layer-on-rock transfer function (#1185).

Layer h=25 m and vs=200 m/s, so h/vs=1/8 s and k*h=pi*f/4 when undamped.
Soil impedance 2000*200=4e5; rock 2500*320=8e5, so alpha=0.5.
"""

import math

import numpy as np
import pytest

from digitalmodel.seismic.elastic_layer import elastic_layer_amplification
from digitalmodel.seismic.site_response import layer_on_rock_transfer, layered_column_transfer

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


# Layered column (layered_column_transfer).
# Hand checks for the layered-column linear transfer function (#1185).
#
# Two-layer hand case, undamped, all densities 2000 kg/m3:
# layer 1 h=25 m vs=200 m/s, layer 2 h=50 m vs=400 m/s, rock vs=800 m/s.
# At 1 Hz both layers have k*h=pi/4, and both impedance ratios are 0.5.
# With A1=B1=1 the recursion gives A2=(sqrt2/2)(1+0.5i), B2=(sqrt2/2)(1-0.5i),
# A3=0.25+0.375i, so F=1/A3=(16-24i)/13.

TWO = dict(thickness_m=[25.0, 50.0], shear_wave_speed_m_s=[200.0, 400.0, 800.0],
           damping_ratio=[0.0, 0.0, 0.0], density_kg_m3=[2000.0, 2000.0, 2000.0])


def column(frequency_hz, **override):
    return layered_column_transfer(frequency_hz, **{**TWO, **override})


def test_column_two_layer_hand_value():
    result = column([0.0, 1.0])
    assert result[0] == pytest.approx(1.0, abs=1e-15)
    assert result[1] == pytest.approx((16 - 24j) / 13, abs=1e-13)


def test_column_one_layer_matches_layer_on_rock():
    f = np.linspace(0.0, 20.0, 41)
    layered = layered_column_transfer(
        f, thickness_m=[25.0], shear_wave_speed_m_s=[200.0, 320.0],
        damping_ratio=[0.05, 0.01], density_kg_m3=[2000.0, 2500.0])
    single = layer_on_rock_transfer(
        f, thickness_m=25.0, soil_shear_wave_speed_m_s=200.0, soil_damping_ratio=0.05,
        soil_density_kg_m3=2000.0, rock_shear_wave_speed_m_s=320.0,
        rock_damping_ratio=0.01, rock_density_kg_m3=2500.0)
    np.testing.assert_allclose(layered, single, rtol=1e-12, atol=1e-15)


def test_column_splitting_a_layer_changes_nothing():
    f = np.linspace(0.0, 15.0, 31)
    whole = column(f, damping_ratio=[0.03, 0.02, 0.01])
    split = column(f, thickness_m=[10.0, 15.0, 50.0],
                   shear_wave_speed_m_s=[200.0, 200.0, 400.0, 800.0],
                   damping_ratio=[0.03, 0.03, 0.02, 0.01],
                   density_kg_m3=[2000.0] * 4)
    np.testing.assert_allclose(split, whole, rtol=1e-12, atol=1e-15)


def test_column_high_frequency_damped_column_does_not_overflow():
    result = column(np.array([1e6]), damping_ratio=[0.2, 0.2, 0.0])
    assert np.isfinite(result).all() and abs(result[0]) < 1e-300


def test_column_numpy_integer_inputs_are_accepted():
    result = layered_column_transfer(
        np.array([1], dtype=np.int32), thickness_m=np.array([25, 50], dtype=np.int32),
        shear_wave_speed_m_s=np.array([200, 400, 800], dtype=np.int64),
        damping_ratio=[0, 0, 0], density_kg_m3=np.full(3, 2000, dtype=np.int32))
    assert result[0] == pytest.approx((16 - 24j) / 13, abs=1e-13)


BAD_ARRAYS = [
    None, "1.0", [float("nan")] * 3, [True, 1.0, 1.0], [1j, 1.0, 1.0],
    np.ma.masked_array([1.0, 2.0, 3.0], mask=[False, True, False]),
    np.array([1, 1, 1], dtype="timedelta64[s]"),
    np.array(["2020-01-01"] * 3, dtype="datetime64[D]"), [-1.0, 1.0, 1.0],
]


@pytest.mark.parametrize("value", [*BAD_ARRAYS, [0.0, 1.0, 1.0], [[200.0, 400.0, 800.0]]])
@pytest.mark.parametrize("name", ["shear_wave_speed_m_s", "density_kg_m3"])
def test_column_bad_property_arrays_are_refused(name, value):
    with pytest.raises((ValueError, TypeError)):
        column([1.0], **{name: value})


@pytest.mark.parametrize("value", [*BAD_ARRAYS, [1.0, 0.5, 0.0], [0.0, 1.5, 0.0]])
def test_column_bad_damping_is_refused(value):
    with pytest.raises((ValueError, TypeError)):
        column([1.0], damping_ratio=value)


@pytest.mark.parametrize("value", [None, [], [0.0, 50.0], [25.0], [25.0, 50.0, 5.0],
                                   [float("nan"), 50.0], [True, 50.0], 25.0])
def test_column_bad_thickness_is_refused(value):
    with pytest.raises((ValueError, TypeError)):
        column([1.0], thickness_m=value)


@pytest.mark.parametrize("frequencies", [
    [float("nan")], [-1.0], [True], [1.0 + 1.0j], None, ["1.0"],
    np.ma.masked_array([1.0, 2.0], mask=[False, True]),
    np.array([1], dtype="timedelta64[s]"),
])
def test_column_bad_frequencies_are_refused(frequencies):
    with pytest.raises(ValueError):
        column(frequencies)


def test_column_phase_overflow_is_refused():
    with pytest.raises(ValueError):
        column([1e308], thickness_m=[1e10, 1.0], shear_wave_speed_m_s=[1e-10, 400.0, 800.0])
