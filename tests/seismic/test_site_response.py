"""Hand checks for the damped layer-on-rock transfer function (#1185).

Layer h=25 m and vs=200 m/s, so h/vs=1/8 s and k*h=pi*f/4 when undamped.
Soil impedance 2000*200=4e5; rock 2500*320=8e5, so alpha=0.5.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.seismic.elastic_layer import elastic_layer_amplification
from digitalmodel.seismic.site_response import (
    equivalent_linear_column,
    layer_on_rock_transfer,
    layered_column_transfer,
    layer_strain_stress,
    propagate_outcrop_record,
)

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


# Record propagation. Soil equal to rock without damping makes
# F = exp(-i*w*h/vs), a pure delay: h = 25 m and vs = 250 m/s give
# h/vs = 0.1 s = 10 steps of 0.01 s.
UNIFORM = dict(thickness_m=[25.0], shear_wave_speed_m_s=[250.0, 250.0],
               damping_ratio=[0.0, 0.0], density_kg_m3=[2000.0, 2000.0])
COLUMN = dict(thickness_m=[25.0], shear_wave_speed_m_s=[200.0, 320.0],
              damping_ratio=[0.05, 0.0], density_kg_m3=[2000.0, 2500.0])


def pulse(n=200):
    t = np.arange(n) * 0.01
    return np.exp(-(((t - 0.5) / 0.05) ** 2))


def test_record_uniform_column_delays_the_record_by_travel_time():
    record = pulse()
    surface = propagate_outcrop_record(record, 0.01, **UNIFORM)
    expected = np.concatenate([np.zeros(10), record[:-10]])
    np.testing.assert_allclose(surface, expected, atol=1e-12)


def test_record_delay_built_from_decimal_inputs_lands_on_a_whole_step():
    """h = 25 * 0.1 m, so h/vs = 2.5/250 s = one 0.01 s step."""
    record = pulse()
    surface = propagate_outcrop_record(record, 0.01, **{**UNIFORM, "thickness_m": [25 * 0.1]})
    assert surface[0] == pytest.approx(0.0, abs=1e-12)
    np.testing.assert_allclose(surface[1:], record[:-1], atol=1e-12)


def test_record_steady_harmonic_is_scaled_by_the_transfer_modulus():
    """2 Hz is the layer resonance vs/(4h); the middle of a long record is steady."""
    t = np.arange(4000) * 0.005
    surface = propagate_outcrop_record(np.sin(2 * np.pi * 2.0 * t), 0.005, **COLUMN)
    gain = abs(layered_column_transfer([2.0], **COLUMN)[0])
    assert np.max(np.abs(surface[1500:2500])) == pytest.approx(gain, rel=2e-3)
    # 1.7285 = 1/(alpha + pi*xi/2) = 1/(0.5 + 0.0785398) is the small-damping
    # peak estimate, not the exact value: the closed form
    # 1/(cos k*h + i*alpha*sin k*h) with v* = 200*sqrt(1 + 0.1i) gives
    # 1.722381, 0.35 % lower. The binding check is the line above.
    assert gain == pytest.approx(1.7285, rel=1e-2)


def test_record_output_has_input_length_and_first_and_last_samples():
    record = np.zeros(7)
    record[-1] = 1.0  # last sample only: nothing reaches the surface within the record
    surface = propagate_outcrop_record(record, 0.01, **UNIFORM)
    assert surface.shape == (7,)
    np.testing.assert_allclose(surface, 0.0, atol=1e-12)


def test_record_numpy_integer_record_and_step_are_accepted():
    record = np.array([0, 0, 1, 0, 0] + [0] * 20, dtype=np.int32)
    surface = propagate_outcrop_record(record, np.int64(1), **{**UNIFORM, "thickness_m": [500]})
    np.testing.assert_allclose(surface[4], 1.0, atol=1e-12)


BAD_RECORDS = [
    None, "1.0", [], [1.0], [1.0, float("nan")], [1.0, float("inf")], [True, 1.0],
    [1.0, 1j], [[1.0, 2.0], [3.0, 4.0]], np.ma.masked_array([1.0, 2.0], mask=[False, True]),
    np.array([1, 2], dtype="timedelta64[s]"), np.array(["2020-01-01"] * 2, dtype="datetime64[D]"),
    [1.0, None],
]


@pytest.mark.parametrize("record", BAD_RECORDS)
def test_record_bad_records_are_refused(record):
    with pytest.raises((ValueError, TypeError)):
        propagate_outcrop_record(record, 0.01, **UNIFORM)


@pytest.mark.parametrize("step", [0.0, -0.01, float("nan"), float("inf"), None, True,
                                  np.bool_(True), "0.01", 1j, np.timedelta64(1, "s")])
def test_record_bad_time_steps_are_refused(step):
    with pytest.raises((ValueError, TypeError)):
        propagate_outcrop_record(pulse(), step, **UNIFORM)


def test_record_bad_column_is_refused():
    with pytest.raises((ValueError, TypeError)):
        propagate_outcrop_record(pulse(), 0.01, **{**UNIFORM, "damping_ratio": [1.0, 0.0]})


def test_record_padded_length_limit_is_refused():
    """h/vs = 1e6 s is 2e9 samples of padding at 0.01 s, above 2**26."""
    with pytest.raises(ValueError, match="padding"):
        propagate_outcrop_record(pulse(), 0.01, **{**UNIFORM, "thickness_m": [2.5e8]})


def test_record_padding_on_the_limit_is_accepted_and_one_step_over_refused(monkeypatch):
    """Limit lowered to 45: 2 samples + pad 43 is on it, pad 44 is over.

    pad = 20*h/(vs*dt) with dt = 0.1*0.1 and h = 43*dt*vs/20 evaluates to
    43.00000000000001, which must still count as on the limit.
    """
    from digitalmodel.seismic import site_response

    monkeypatch.setattr(site_response, "_MAX_FFT_SIZE", 45)
    step = 0.1 * 0.1
    on = propagate_outcrop_record([1.0, 0.0], step, **{**UNIFORM, "thickness_m": [43 * step * 250 / 20]})
    assert on.shape == (2,)
    with pytest.raises(ValueError, match="padding"):
        propagate_outcrop_record([1.0, 0.0], step, **{**UNIFORM, "thickness_m": [44 * step * 250 / 20]})


def test_record_length_term_of_the_padding_is_pinned(monkeypatch):
    """h = 2.5 m: travel padding 20*0.01/0.01 = 20 samples, record term 200.

    pad = max(200, 20) = 200, so 200 + 200 = 400 is on a limit of 400 and
    over a limit of 399; without the record term 200 + 20 = 220 passes both.
    """
    from digitalmodel.seismic import site_response

    short = {**UNIFORM, "thickness_m": [2.5]}
    monkeypatch.setattr(site_response, "_MAX_FFT_SIZE", 400)
    assert propagate_outcrop_record(pulse(), 0.01, **short).shape == (200,)
    monkeypatch.setattr(site_response, "_MAX_FFT_SIZE", 399)
    with pytest.raises(ValueError, match="padding"):
        propagate_outcrop_record(pulse(), 0.01, **short)


def test_record_travel_time_uses_the_layer_speeds_not_the_rock(monkeypatch):
    """Two layers, the lower one slower: h = [2.5, 25] m on vs = [250, 125] m/s.

    Travel time 2.5/250 + 25/125 = 0.01 + 0.2 = 0.21 s; pad 20*0.21/0.01 =
    420, so 2 + 420 = 422 is on a limit of 422 and over 421. The rock-shifted
    speeds give 2.5/125 + 25/250 = 0.12 s, pad 240, which passes both.
    """
    from digitalmodel.seismic import site_response

    slow = dict(thickness_m=[2.5, 25.0], shear_wave_speed_m_s=[250.0, 125.0, 250.0],
                damping_ratio=[0.0] * 3, density_kg_m3=[2000.0] * 3)
    monkeypatch.setattr(site_response, "_MAX_FFT_SIZE", 422)
    assert propagate_outcrop_record([1.0, 0.0], 0.01, **slow).shape == (2,)
    monkeypatch.setattr(site_response, "_MAX_FFT_SIZE", 421)
    with pytest.raises(ValueError, match="padding"):
        propagate_outcrop_record([1.0, 0.0], 0.01, **slow)


# Overflowing padding: 20*h/(vs*dt) is inf for a subnormal step or for
# h/vs = 1e308/1e-10; that is over the limit, a ValueError, not OverflowError.
INF_PAD = [(5e-324, {}), (1e-310, {}),
           (0.01, {"thickness_m": [1e308], "shear_wave_speed_m_s": [1e-10, 1e-10]})]


@pytest.mark.parametrize("step, override", INF_PAD)
def test_record_infinite_padding_is_refused_as_over_the_limit(step, override):
    with pytest.raises(ValueError, match="padding"):
        propagate_outcrop_record([1.0, 0.0], step, **{**UNIFORM, **override})


@pytest.mark.parametrize("step, override", INF_PAD)
def test_strain_infinite_padding_is_refused_as_over_the_limit(step, override):
    with pytest.raises(ValueError, match="padding"):
        layer_strain_stress([1.0, 0.0], step, **{**UNIFORM, **override})


# Large finite records. The column is linear, so 1e307 samples have a finite
# surface motion: a pure 10-step delay of a constant 1e307 is 0 for the first
# 10 samples and 1e307 after.
def test_record_of_large_magnitude_gives_the_finite_linear_output():
    surface = propagate_outcrop_record([1e307] * 200, 0.01, **UNIFORM)
    assert np.isfinite(surface).all()
    np.testing.assert_allclose(surface[:10], 0.0, atol=1e307 * 1e-12)
    np.testing.assert_allclose(surface[10:], 1e307, rtol=1e-12)
    # 4 samples, 10-step delay: everything leaves the window.
    short = propagate_outcrop_record([1e308] * 4, 0.01, **UNIFORM)
    np.testing.assert_allclose(short, 0.0, atol=1e308 * 1e-12)


def test_record_scaled_by_a_power_of_two_scales_bit_for_bit():
    record = pulse()
    big = np.ldexp(record, 1023)  # max 2**1023 = 8.99e307
    np.testing.assert_array_equal(propagate_outcrop_record(big, 0.01, **COLUMN),
                                  np.ldexp(propagate_outcrop_record(record, 0.01, **COLUMN), 1023))


def test_record_surface_motion_beyond_the_float_range_is_refused():
    """2 Hz resonance, gain 1.722: amplitude 1.7e308 gives 2.9e308, over 1.797e308."""
    t = np.arange(4000) * 0.005
    with pytest.raises(ValueError, match="surface motion exceeds floating-point range"):
        propagate_outcrop_record(1.7e308 * np.sin(2 * np.pi * 2.0 * t), 0.005, **COLUMN)


# Strain of a large record: alternating +-2**1022 m/s2 at dt = 1 s on the
# uniform column (h = 500 m, 2 steps) with density 1e-6 kg/m3, so that the
# stress rho*c**2*gamma stays inside the float range.
LIGHT = {**UNIFORM, "thickness_m": [500.0], "density_kg_m3": [1e-6, 1e-6]}
ALTERNATING = np.array([0.0, 0.0] + [1.0, -1.0] * 15 + [0.0] * 32)


def test_strain_record_of_large_magnitude_scales_bit_for_bit():
    strain, stress = layer_strain_stress(ALTERNATING, 1.0, **LIGHT)
    big_strain, big_stress = layer_strain_stress(np.ldexp(ALTERNATING, 1022), 1.0, **LIGHT)
    assert np.max(np.abs(strain)) > 0.0
    np.testing.assert_array_equal(big_strain, np.ldexp(strain, 1022))
    np.testing.assert_array_equal(big_stress, np.ldexp(stress, 1022))


def test_strain_beyond_the_float_range_names_the_magnitude_not_the_phase():
    """Check the mid-depth stress scale at unit acceleration before scaling by 1e307."""
    _, stress = layer_strain_stress([1.0] * 200, 0.01, **UNIFORM)
    assert stress[0, 100] == pytest.approx(2.5e4, rel=1e-5)  # 2000 kg/m³ × 12.5 m × 1 m/s²
    with pytest.raises(ValueError, match="strain or stress exceeds floating-point range"):
        layer_strain_stress([1e307] * 200, 0.01, **UNIFORM)


# Unusual inputs, every argument of the record functions: booleans, NumPy
# booleans, NaN, None, time values, complex values, malformed text, a masked
# entry and a fully missing (all-NaN) column are refused.
UNUSUAL = [True, np.bool_(True), float("nan"), None, datetime.timedelta(seconds=1),
           np.timedelta64(1, "s"), datetime.datetime(2020, 1, 1), np.datetime64("2020-01-01"),
           datetime.date(2020, 1, 1), datetime.time(1), 1 + 0j, "25 m"]


def _with_unusual(name, value):
    args = [pulse(), 0.01]
    kwargs = dict(UNIFORM)
    if name == "record":
        args[0] = [value] + list(pulse()[1:])
    elif name == "time_step_s":
        args[1] = value
    else:
        kwargs[name] = [value] + UNIFORM[name][1:]
    return args, kwargs


ARGUMENTS = ["record", "time_step_s", *UNIFORM]


@pytest.mark.parametrize("function", [propagate_outcrop_record, layer_strain_stress])
@pytest.mark.parametrize("name", ARGUMENTS)
@pytest.mark.parametrize("value", UNUSUAL, ids=repr)
def test_record_functions_refuse_unusual_values(function, name, value):
    args, kwargs = _with_unusual(name, value)
    with pytest.raises((ValueError, TypeError)):
        function(*args, **kwargs)


@pytest.mark.parametrize("function", [propagate_outcrop_record, layer_strain_stress])
@pytest.mark.parametrize("name", ["record", *UNIFORM])
def test_record_functions_refuse_a_masked_entry_and_a_missing_column(function, name):
    pandas = pytest.importorskip("pandas")
    size = 200 if name == "record" else len(UNIFORM[name])
    base = pulse() if name == "record" else UNIFORM[name]
    for value in (np.ma.masked_array(base, mask=[True] + [False] * (size - 1)),
                  pandas.Series([np.nan] * size)):
        args, kwargs = [pulse(), 0.01], dict(UNIFORM)
        if name == "record":
            args[0] = value
        else:
            kwargs[name] = value
        with pytest.raises(ValueError):
            function(*args, **kwargs)


def test_record_functions_accept_numpy_integer_columns():
    column = dict(thickness_m=np.array([500], dtype=np.int16), shear_wave_speed_m_s=np.array([250, 250], dtype=np.uint16),
                  damping_ratio=np.array([0, 0], dtype=np.int8), density_kg_m3=np.array([2000, 2000], dtype=np.int64))
    record = np.array([0, 0, 1, 0, 0] + [0] * 20, dtype=np.int64)
    np.testing.assert_allclose(propagate_outcrop_record(record, np.uint8(1), **column)[4], 1.0, atol=1e-12)
    strain, _ = layer_strain_stress(record, np.int16(1), **column)
    assert np.isfinite(strain).all()


# Mid-depth strain and stress. Uniform rock (vs = c = 250 m/s, no damping):
# u(z, t) = [u_o(t - (h - z)/c) + u_o(t - (h + z)/c)] / 2, so the shear strain
# is gamma = [v_o(t - (h - z)/c) - v_o(t - (h + z)/c)] / (2c), v_o the outcrop
# velocity, and the stress is rho*c**2*gamma.
SIGMA = 0.05


def gaussian_velocity(t):
    return np.exp(-(((t - 1.0) / SIGMA) ** 2))


def gaussian_acceleration(t):
    return -2.0 * (t - 1.0) / SIGMA**2 * gaussian_velocity(t)


def uniform_strain(t, z, h=25.0, c=250.0):
    return (gaussian_velocity(t - (h - z) / c) - gaussian_velocity(t - (h + z) / c)) / (2 * c)


def test_strain_uniform_half_space_matches_the_travelling_wave():
    """Mid-depth z = 12.5 m: velocity shifted by 0.05 s and 0.15 s."""
    t = np.arange(300) * 0.01
    strain, stress = layer_strain_stress(gaussian_acceleration(t), 0.01, **UNIFORM)
    assert strain.shape == stress.shape == (1, 300)
    expected = uniform_strain(t, 12.5)
    np.testing.assert_allclose(strain[0], expected, atol=1e-9)  # first to last sample
    # t = 1.05 s: v_o(1.00) = 1 and v_o(0.90) = exp(-4), so (1 - exp(-4))/500.
    assert strain[0, 105] == pytest.approx((1 - math.exp(-4)) / 500, rel=1e-9)
    np.testing.assert_allclose(stress[0], 2000.0 * 250.0**2 * expected, atol=1e-9 * 1.25e8)


def test_strain_uniform_column_split_into_two_layers_gives_each_mid_depth():
    """Layers of 10 and 15 m: mid-depths 5 m and 17.5 m of the same 25 m column."""
    t = np.arange(300) * 0.01
    split = dict(thickness_m=[10.0, 15.0], shear_wave_speed_m_s=[250.0] * 3,
                 damping_ratio=[0.0] * 3, density_kg_m3=[2000.0] * 3)
    strain, _ = layer_strain_stress(gaussian_acceleration(t), 0.01, **split)
    np.testing.assert_allclose(strain[0], uniform_strain(t, 5.0), atol=1e-9)
    np.testing.assert_allclose(strain[1], uniform_strain(t, 17.5), atol=1e-9)


def test_strain_damped_layer_steady_harmonic_matches_the_closed_form():
    """One layer: u(z)/u_o = cos(k*z)*F, so |gamma(h/2)| = |k*sin(k*h/2)*F|*a/w**2."""
    f, a = 2.0, 1.0
    t = np.arange(4000) * 0.005
    strain, stress = layer_strain_stress(a * np.sin(2 * np.pi * f * t), 0.005, **COLUMN)
    w = 2 * np.pi * f
    v_star = 200.0 * np.sqrt(1 + 2j * 0.05)
    k = w / v_star
    gain = abs(k * np.sin(k * 12.5) * layered_column_transfer([f], **COLUMN)[0]) * a / w**2
    assert np.max(np.abs(strain[0, 1500:2500])) == pytest.approx(gain, rel=2e-3)
    g_star = abs(2000.0 * v_star**2)
    assert np.max(np.abs(stress[0, 1500:2500])) == pytest.approx(g_star * gain, rel=2e-3)


def test_strain_numpy_integer_record_and_step_are_accepted():
    record = np.zeros(64, dtype=np.int32)
    record[10], record[11] = 1, -1
    strain, _ = layer_strain_stress(record, np.int64(1), **{**UNIFORM, "thickness_m": [np.int32(500)]})
    assert strain.shape == (1, 64) and np.isfinite(strain).all()


@pytest.mark.parametrize("record", BAD_RECORDS)
def test_strain_bad_records_are_refused(record):
    with pytest.raises((ValueError, TypeError)):
        layer_strain_stress(record, 0.01, **UNIFORM)


@pytest.mark.parametrize("step", [0.0, -0.01, float("nan"), None, True, "0.01", 1j])
def test_strain_bad_time_steps_are_refused(step):
    with pytest.raises((ValueError, TypeError)):
        layer_strain_stress(pulse(), step, **UNIFORM)


@pytest.mark.parametrize("override", [{"damping_ratio": [1.0, 0.0]}, {"thickness_m": [float("nan")]},
                                      {"density_kg_m3": [2000.0]}, {"thickness_m": [2.5e8]}])
def test_strain_bad_column_is_refused(override):
    with pytest.raises((ValueError, TypeError)):
        layer_strain_stress(pulse(), 0.01, **{**UNIFORM, **override})



# Equivalent-linear iteration. Soil vs_max = 500 m/s on rock vs = 250 m/s: a
# constant G/Gmax = 0.25 makes the soil 500*sqrt(0.25) = 250 m/s, the uniform
# half-space above, so the strain is the travelling-wave closed form.
STIFF = dict(thickness_m=[25.0], shear_wave_speed_m_s=[500.0, 250.0],
             damping_ratio=[0.0, 0.0], density_kg_m3=[2000.0, 2000.0])
FLAT = dict(curve_strain=[1e-6, 1e-1], modulus_reduction=[0.25, 0.25], curve_damping_ratio=[0.0, 0.0])
GAUSS_T = np.arange(300) * 0.01


def test_equivalent_linear_constant_curve_converges_to_the_uniform_half_space():
    """Run 1 (G/Gmax = 1) reads 0.25, a change of 0.75; run 2 reads 0.25 again."""
    out = equivalent_linear_column(gaussian_acceleration(GAUSS_T), 0.01, **STIFF, **FLAT)
    assert out["converged"] is True and out["iterations"] == 2
    assert out["shear_wave_speed_m_s"].tolist() == [250.0, 250.0]
    expected = uniform_strain(GAUSS_T, 12.5)
    np.testing.assert_allclose(out["strain"][0], expected, atol=1e-9)
    np.testing.assert_allclose(out["stress_pa"][0], 2000.0 * 250.0**2 * expected, atol=1e-9 * 1.25e8)
    assert out["effective_strain"][0] == pytest.approx(0.65 * np.max(np.abs(expected)), rel=1e-6)


def test_equivalent_linear_reads_the_curves_in_log_strain():
    """Two-point curves 1e-5 -> 1e-2: G = 1 - 0.8*s, xi = 0.01 + 0.14*s, s = log10(e/1e-5)/3."""
    curves = dict(curve_strain=[1e-5, 1e-2], modulus_reduction=[1.0, 0.2], curve_damping_ratio=[0.01, 0.15])
    out = equivalent_linear_column(gaussian_acceleration(GAUSS_T), 0.01, **COLUMN, **curves, tolerance=1e-7,
                                   max_iterations=100)
    assert out["converged"] is True
    s = math.log10(out["effective_strain"][0] / 1e-5) / 3.0
    assert 0.0 < s < 1.0
    assert (out["shear_wave_speed_m_s"][0] / 200.0) ** 2 == pytest.approx(1.0 - 0.8 * s, rel=1e-6)
    assert out["damping_ratio"].tolist()[1] == 0.0  # the rock keeps its damping
    assert out["damping_ratio"][0] == pytest.approx(0.01 + 0.14 * s, abs=1e-6)
    strain, _ = layer_strain_stress(gaussian_acceleration(GAUSS_T), 0.01, thickness_m=[25.0],
                                    shear_wave_speed_m_s=out["shear_wave_speed_m_s"],
                                    damping_ratio=out["damping_ratio"], density_kg_m3=[2000.0, 2500.0])
    np.testing.assert_array_equal(out["strain"], strain)
    assert out["effective_strain"][0] == 0.65 * np.max(np.abs(strain[0]))


def test_equivalent_linear_zero_record_reads_the_first_point_and_per_layer_curves():
    two = dict(thickness_m=[10.0, 15.0], shear_wave_speed_m_s=[300.0, 400.0, 800.0],
               damping_ratio=[0.0, 0.0, 0.02], density_kg_m3=[1900.0, 2000.0, 2400.0])
    curves = dict(curve_strain=[1e-6, 1e-3, 1e-1], modulus_reduction=[[0.64, 0.5, 0.1], [0.36, 0.3, 0.1]],
                  curve_damping_ratio=[[0.03, 0.1, 0.2], [0.04, 0.1, 0.2]])
    out = equivalent_linear_column(np.zeros(64, dtype=np.int32), np.int64(1), **two, **curves)
    assert out["converged"] is True and out["iterations"] == 2
    np.testing.assert_allclose(out["shear_wave_speed_m_s"], [240.0, 240.0, 800.0], rtol=1e-12)
    assert out["damping_ratio"].tolist() == [0.03, 0.04, 0.02]


def test_equivalent_linear_change_on_the_tolerance_counts_as_converged():
    """G/Gmax = 0.72 gives a change of 0.28; tolerance 0.7*0.4 = 0.27999999999999997 is on it."""
    flat = dict(FLAT, modulus_reduction=[0.72] * 2)
    on = equivalent_linear_column(gaussian_acceleration(GAUSS_T), 0.01, **STIFF, **flat, tolerance=0.7 * 0.4,
                                  strain_ratio=1.0)
    assert on["converged"] is True and on["iterations"] == 1
    over = equivalent_linear_column(gaussian_acceleration(GAUSS_T), 0.01, **STIFF, **flat, tolerance=0.27,
                                    max_iterations=np.int32(1))
    assert over["converged"] is False and over["iterations"] == 1
    assert over["shear_wave_speed_m_s"].tolist() == [500.0, 250.0]


BAD_EQL = [
    {"curve_strain": [1e-3, 1e-3]}, {"curve_strain": [1e-3, 1e-4]}, {"curve_strain": [0.0, 1e-3]},
    {"curve_strain": [1e-3]}, {"curve_strain": [float("nan"), 1e-3]}, {"curve_strain": [True, 2]},
    {"curve_strain": None}, {"curve_strain": ["1e-6", "1e-1"]},
    {"curve_strain": np.ma.masked_array([1e-6, 1e-1], mask=[0, 1])},
    {"modulus_reduction": [0.0, 0.25]}, {"modulus_reduction": [1.1, 0.25]},
    {"modulus_reduction": [0.25, float("nan")]}, {"modulus_reduction": [0.25, 0.25, 0.25]},
    {"modulus_reduction": [[0.25, 0.25]] * 2}, {"modulus_reduction": [0.25 + 0j, 0.25]},
    {"modulus_reduction": None},
    {"curve_damping_ratio": [1.0, 0.0]}, {"curve_damping_ratio": [-0.1, 0.0]},
    {"curve_damping_ratio": np.array([np.timedelta64(1, "s")] * 2)},
    {"strain_ratio": 0.0}, {"strain_ratio": 1.1}, {"strain_ratio": True}, {"strain_ratio": float("nan")},
    {"strain_ratio": None}, {"strain_ratio": "0.65"}, {"strain_ratio": 0.65j},
    {"tolerance": 0.0}, {"tolerance": -0.01}, {"tolerance": float("inf")}, {"tolerance": np.bool_(True)},
    {"max_iterations": 0}, {"max_iterations": 1.5}, {"max_iterations": True}, {"max_iterations": None},
    {"max_iterations": "3"}, {"max_iterations": np.timedelta64(3, "s")},
]


@pytest.mark.parametrize("override", BAD_EQL)
def test_equivalent_linear_bad_inputs_are_refused(override):
    with pytest.raises((ValueError, TypeError)):
        equivalent_linear_column(pulse(), 0.01, **{**UNIFORM, **FLAT, **override})


def test_equivalent_linear_record_of_large_magnitude_is_not_refused():
    """The strain of +-2**1022 m/s2 is far past the curve: G/Gmax holds 0.25."""
    out = equivalent_linear_column(np.ldexp(ALTERNATING, 1022), 1.0, **{**LIGHT, "shear_wave_speed_m_s": [500.0, 250.0]},
                                   **FLAT)
    assert out["converged"] is True
    assert np.isfinite(out["strain"]).all() and np.isfinite(out["stress_pa"]).all()
    assert out["shear_wave_speed_m_s"].tolist() == [250.0, 250.0]


@pytest.mark.parametrize("record", BAD_RECORDS)
def test_equivalent_linear_bad_records_are_refused(record):
    with pytest.raises((ValueError, TypeError)):
        equivalent_linear_column(record, 0.01, **UNIFORM, **FLAT)


# A record that does not end at rest (CHANGES 1 of the after-merge read of
# #7359): outcrop velocity an erf step 0 -> 1 m/s, so sum(a)*dt = 1 and the
# zero-frequency bin is not zero. Its strain is the constant acceleration's
# quasi-static strain a0*M_m/G_m, M_m = sum_{j<m} rho_j*h_j + rho_m*h_m/2.
def erf_velocity(t):
    return 0.5 * (1.0 + np.vectorize(math.erf)((t - 1.0) / SIGMA))


def erf_acceleration(t):
    return np.exp(-(((t - 1.0) / SIGMA) ** 2)) / (SIGMA * math.sqrt(math.pi))


def erf_uniform_strain(t, z, h=25.0, c=250.0):
    return (erf_velocity(t - (h - z) / c) - erf_velocity(t - (h + z) / c)) / (2 * c)


LAYERED = dict(thickness_m=[10.0, 15.0], shear_wave_speed_m_s=[150.0, 250.0, 800.0],
               damping_ratio=[0.0, 0.0, 0.0], density_kg_m3=[1900.0, 2000.0, 2400.0])
# M = 1900*5 = 9500 and 1900*10 + 2000*7.5 = 34000 kg/m2; G = 1900*150**2 =
# 4.275e7 and 2000*250**2 = 1.25e8 Pa; gamma = 9500/4.275e7 = 2.2222e-4 and
# 34000/1.25e8 = 2.72e-4 per m/s2.
LAYERED_MASS = np.array([9500.0, 34000.0])
LAYERED_STRAIN = LAYERED_MASS / np.array([4.275e7, 1.25e8])


def test_strain_record_ending_in_motion_matches_the_travelling_wave():
    """Main zeroed the DC bin: every sample was off by -100*12.5/250**2/1024 = -1.953125e-5."""
    t = np.arange(300) * 0.01
    acceleration = erf_acceleration(t)
    assert acceleration.sum() * 0.01 == pytest.approx(1.0, rel=1e-12)
    strain, stress = layer_strain_stress(acceleration, 0.01, **UNIFORM)
    expected = erf_uniform_strain(t, 12.5)
    assert strain[0, 0] == pytest.approx(0.0, abs=1e-12)  # before any wave arrives
    np.testing.assert_allclose(strain[0], expected, atol=1e-9)
    np.testing.assert_allclose(stress[0], 1.25e8 * expected, atol=1e-9 * 1.25e8)


def test_strain_record_ending_in_motion_matches_a_long_zero_sum_record():
    """Layered column: the first 400 samples equal those of a 40000-sample record whose
    velocity returns to zero at 200 s (zero DC bin, so no DC value is used)."""
    t = np.arange(40000) * 0.01
    reference = erf_acceleration(t) - erf_acceleration(t - 199.0)
    expected, expected_stress = layer_strain_stress(reference, 0.01, **LAYERED)
    strain, stress = layer_strain_stress(erf_acceleration(t[:400]), 0.01, **LAYERED)
    np.testing.assert_allclose(strain, expected[:, :400], atol=1e-9)
    np.testing.assert_allclose(stress, expected_stress[:, :400], atol=1e-9 * 1.25e8)


@pytest.mark.parametrize("dtype", [np.float64, np.int16, np.int64])
def test_strain_constant_acceleration_gives_the_quasi_static_strain(dtype):
    """a = 1 m/s2 held for 20 s: after the column rings down, gamma = a*M/G and tau = a*M."""
    record = np.ones(2000, dtype=dtype)
    strain, stress = layer_strain_stress(record, 0.01, **LAYERED)
    np.testing.assert_allclose(strain[:, 1000], LAYERED_STRAIN, rtol=2e-5)
    np.testing.assert_allclose(stress[:, 1000], LAYERED_MASS, rtol=2e-5)


def test_high_contrast_first_arrival():
    a = np.zeros(256)
    a[20:41] = np.sin(np.pi*np.arange(21)/10)
    surface = propagate_outcrop_record(a, .01, thickness_m=[32], shear_wave_speed_m_s=[100, 2000],
                                       density_kg_m3=[1600, 2400], damping_ratio=[0, 0])
    assert surface[57] == pytest.approx(2 / (1 + 1/30), rel=1e-5)


def test_delayed_strain_counts_toward_convergence():
    a = np.zeros(1001)
    a[-101:] = np.sin(np.pi*np.arange(101)/50)
    kw = dict(thickness_m=[50], shear_wave_speed_m_s=[200, 200], density_kg_m3=[2000]*2,
              damping_ratio=[0, 0], curve_strain=[1e-6, 1e-4],
              modulus_reduction=[1, .5], curve_damping_ratio=[0, 0])
    first = equivalent_linear_column(a, .001, **kw, max_iterations=1)
    assert not first["converged"]
    assert first["effective_strain"][0] == pytest.approx(.65*.1/(2*np.pi*200), rel=.001)
    final = equivalent_linear_column(a, .001, **kw)
    assert final["converged"]
    assert final["shear_wave_speed_m_s"][0] == pytest.approx(144.338, rel=.001)
    assert final["strain"].shape == (1, len(a))


def test_trapped_reverberation_does_not_wrap_onto_first_arrival():
    """Soft-stiff-soft column on stiff rock: each interface reflects 2/3.

    Impedances 3e5, 1.5e6, 3e5, 1.5e6 kg/m2/s, so every interface has
    |r| = 1.2/1.8 = 2/3, yet the trapped reverberation decays more slowly
    than (2/3)**n. Upgoing transmissions 2*Z_below/(Z_below+Z_above) are
    5/3, 1/3 and 5/3 (rock -> layer 3 -> layer 2 -> layer 1), and the free
    surface doubles the incident wave while the outcrop is twice the
    incident rock wave, so the first arrival at the surface is
    (5/3)*(1/3)*(5/3) = 25/27 of the outcrop pulse. Travel time 3/150 +
    15/750 + 3/150 = 0.06 s = 15 samples, so the peak at sample 13 of the
    pulse lands at 28. A padding sized by one reflection wraps the tail
    onto the record and gives 0.89043.
    """
    a = np.zeros(256)
    a[8:28] = np.sin(np.arange(20) * np.pi / 10)
    surface = propagate_outcrop_record(
        a, 0.004, thickness_m=[3, 15, 3], shear_wave_speed_m_s=[150, 750, 150, 750],
        density_kg_m3=[2000] * 4, damping_ratio=[0] * 4)
    assert int(np.argmax(surface)) == 28
    assert surface[28] == pytest.approx(25 / 27, rel=1e-8)
    assert surface[:23] == pytest.approx(np.zeros(23), abs=1e-8)


def test_trapped_reverberation_accepts_numpy_integer_column():
    a = np.zeros(256)
    a[8:28] = np.sin(np.arange(20) * np.pi / 10)
    surface = propagate_outcrop_record(
        a.astype(np.float32), np.float64(0.004), thickness_m=np.array([3, 15, 3], dtype=np.int32),
        shear_wave_speed_m_s=np.array([150, 750, 150, 750], dtype=np.int32),
        density_kg_m3=np.full(4, 2000, dtype=np.int32), damping_ratio=np.zeros(4, dtype=np.int32))
    assert surface[28] == pytest.approx(25 / 27, rel=1e-6)
    with pytest.raises((ValueError, TypeError)):
        propagate_outcrop_record(a, 0.004, thickness_m=[3, np.nan, 3],
                                 shear_wave_speed_m_s=[150, 750, 150, 750],
                                 density_kg_m3=[2000] * 4, damping_ratio=[0] * 4)


@pytest.mark.parametrize("length", [128, 512])
def test_fractional_delay_of_nyquist_excitation_is_exact(length):
    # Round 3, point 2: a uniform column delays by 7/200/0.01 = 3.5 samples.
    # The band-limited delayed record is sum_j x_j sinc(n - 3.5 - j).
    x = (-1.) ** np.arange(length)
    y = propagate_outcrop_record(
        x, .01, thickness_m=[7], shear_wave_speed_m_s=[200, 200],
        density_kg_m3=[2000, 2000], damping_ratio=[0, 0])
    lags = np.arange(length)[:, None] - np.arange(length)[None, :]
    exact = np.sinc(lags - 3.5) @ x
    if length == 128:
        assert exact.max() == pytest.approx(2.16945466, abs=1e-8)
    assert np.max(np.abs(y - exact)) < 1e-12


def test_damped_layers_match_band_limited_quadrature():
    # Round 3, point 2: independent h(m) = (1/pi) Re int_0^pi H e^{i m theta}
    # by 1500 Gauss-Legendre panels, then direct convolution.
    from digitalmodel.seismic.site_response import layered_column_transfer
    column = dict(thickness_m=[7.3, 11.1], shear_wave_speed_m_s=[180, 320, 900],
                  density_kg_m3=[1800, 1950, 2300], damping_ratio=[.02, .01, .005])
    dt, length = .01, 64
    x = np.random.default_rng(3).normal(size=length)
    x[-10:] += 3 * (-1.) ** np.arange(10)
    y = propagate_outcrop_record(x, dt, **column)
    nodes, weights = np.polynomial.legendre.leggauss(16)
    edges = np.linspace(0, np.pi, 1501)
    mid, half = (edges[1:] + edges[:-1]) / 2, (edges[1:] - edges[:-1]) / 2
    theta = (mid[:, None] + half[:, None] * nodes).ravel()
    weight = (half[:, None] * weights).ravel()
    transfer = layered_column_transfer(theta / (2*np.pi*dt), **column)
    lags = np.arange(length)[:, None] - np.arange(length)[None, :]
    lag_values = np.arange(-(length - 1), length)
    h = (np.exp(1j * np.outer(lag_values, theta)) @ (weight * transfer)).real / np.pi
    reference = h[lags + length - 1] @ x
    assert np.max(np.abs(y - reference)) <= 1e-6 * np.max(np.abs(reference))
