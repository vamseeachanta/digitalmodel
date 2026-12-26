"""Measured acceleration to fatigue damage, checked against closed-form narrow-band damage (issue #5831).

No measured data: every record here is synthetic with a known answer.
- Integration and reconstruction: multi-sine records on the DFT grid, so the
  displacement, modal amplitudes and strain are known exactly.
- Closed form: Rayleigh ranges on the two-slope in-air DNV-RP-C203 (2011)
  curve D (log a1 = 12.164, m1 = 3, log a2 = 15.606, m2 = 5, knee 1e7 cycles),
  checked by direct quadrature with the code's own ``calculate_allowable_cycles``
  and, in the one-slope limit, by ``digitalmodel.fatigue.spectral_fatigue.narrow_band_damage``.
- End to end: a Gaussian narrow-band mode-3 response, accelerometers at five
  stations, modal fit, strain at the antinode, rainflow and Miner damage, set
  against the closed form from the same record's spectral moments.
"""

import math

import numpy as np
import pytest
from scipy import integrate

from digitalmodel.fatigue.spectral_fatigue import SpectralMoments, narrow_band_damage
from digitalmodel.subsea.viv_analysis.fatigue import VIVFatigueCalculator
from digitalmodel.subsea.viv_analysis.measured_acceleration import (
    acceleration_to_displacement,
    mode_shapes,
    reconstruct_strain_from_acceleration,
)
from digitalmodel.subsea.viv_analysis.measured_damage import (
    narrow_band_damage_rate,
    spectral_rms_and_upcrossing,
    strain_damage_rate,
)

E_MPA = 207_000.0
LENGTH = 100.0  # m
RADIUS = 0.25  # m, strain fibre
FS = 20.0  # Hz
SENSORS = np.array([7.0, 23.0, 41.0, 62.0, 88.0])  # m, off every node of modes 1-5


def _grid_sines(n, fs, freqs, amps, phases):
    """Displacement and acceleration of a sum of sines on the DFT grid of an n-sample record."""
    t = np.arange(n) / fs
    w = 2.0 * np.pi * np.asarray(freqs)[:, None]
    arg = w * t + np.asarray(phases)[:, None]
    disp = np.sum(np.asarray(amps)[:, None] * np.sin(arg), axis=0)
    acc = np.sum(-(w**2) * np.asarray(amps)[:, None] * np.sin(arg), axis=0)
    return t, disp, acc


# --- double integration -----------------------------------------------------

def test_grid_sines_integrate_exactly():
    n = 4000  # 200 s at 20 Hz, bin 0.005 Hz
    t, disp, acc = _grid_sines(n, FS, [0.5, 0.8, 1.25], [0.02, 0.01, 0.004], [0.3, 1.1, 2.0])
    out = acceleration_to_displacement(acc, FS, f_low_hz=0.1)
    assert np.max(np.abs(out - disp)) < 1e-12 * np.max(np.abs(disp)) * 100


def test_offset_and_out_of_band_content_removed():
    n = 4000
    _, disp, acc = _grid_sines(n, FS, [0.8], [0.01], [0.0])
    _, _, slow = _grid_sines(n, FS, [0.02], [5.0], [0.0])  # 0.02 Hz, below f_low
    out = acceleration_to_displacement(acc + 0.05 + slow, FS, f_low_hz=0.1)
    np.testing.assert_allclose(out, disp, atol=1e-13)


def test_two_channels_integrate_independently():
    n = 2000
    _, d1, a1 = _grid_sines(n, FS, [0.5], [0.01], [0.0])
    _, d2, a2 = _grid_sines(n, FS, [1.0], [0.02], [0.5])
    out = acceleration_to_displacement(np.vstack([a1, a2]), FS, 0.1, 5.0)
    np.testing.assert_allclose(out, np.vstack([d1, d2]), atol=1e-13)


@pytest.mark.parametrize(
    "kwargs, match",
    [
        ({"acceleration": [0.0, np.nan, 1.0, 2.0]}, "finite"),
        ({"acceleration": [1.0, 2.0, 3.0]}, "n_times >= 4"),
        ({"acceleration": np.zeros(8, complex)}, "complex"),
        ({"f_low_hz": 2.0, "f_high_hz": 1.0}, "f_low_hz < f_high_hz"),
        ({"f_high_hz": 20.0}, "Nyquist"),
        ({"f_low_hz": 0.0}, "positive"),
        ({"f_low_hz": 1.01, "f_high_hz": 1.02}, "no frequency bin"),
    ],
)
def test_integration_refusals(kwargs, match):
    args = {"acceleration": np.sin(np.arange(64)), "sample_rate_hz": FS, "f_low_hz": 0.5, "f_high_hz": None}
    args.update(kwargs)
    with pytest.raises(ValueError, match=match):
        acceleration_to_displacement(**args)


@pytest.mark.parametrize(
    "n, fs, freq, f_low, f_high",
    [
        # Upper edge: bin 3 of 200 samples at 20 Hz is stored as 0.30000000000000004 Hz.
        (200, 20, 0.3, 0.1, 0.3),
        # Lower edge: bin 10 of 100 samples at 9 Hz is stored as 0.8999999999999999 Hz.
        (100, 9, 0.9, 0.9, 2.0),
        # NumPy integer inputs (int32 rate and edges) take the same path.
        (100, np.int32(9), 0.9, 0.9, np.int32(2)),
    ],
)
def test_band_edges_are_inclusive_despite_roundoff(n, fs, freq, f_low, f_high):
    # Whole cycles of a 0.010 m sine: 3 cycles in 10 s, 10 cycles in 11.1 s.
    t = np.arange(n) / float(fs)
    w = 2 * np.pi * freq
    acc = -0.01 * w**2 * np.sin(w * t)
    out = acceleration_to_displacement(acc, fs, f_low, f_high)
    np.testing.assert_allclose(out, 0.01 * np.sin(w * t), atol=1e-14)


@pytest.mark.parametrize("f_low, f_high", [(0.31, 0.39), (0.30001, 0.39999)])
def test_band_between_bins_still_refused(f_low, f_high):
    # 200 samples at 20 Hz: bins at 0.3 and 0.4 Hz, none strictly inside.
    with pytest.raises(ValueError, match="no frequency bin"):
        acceleration_to_displacement(np.sin(np.arange(200)), 20, f_low, f_high)


def test_integer_acceleration_record():
    out = acceleration_to_displacement(np.array([0, 1, 0, -1] * 16, dtype=np.int32), FS, 0.5)
    # 5 Hz sine of unit amplitude: displacement -1 / (2 pi 5)**2 times the record.
    expected = -np.array([0, 1, 0, -1] * 16) / (2 * np.pi * 5.0) ** 2
    np.testing.assert_allclose(out, expected, atol=1e-15)


# --- modal reconstruction from acceleration --------------------------------

def _modal_record(n, modes_amp_freq, sensor_x=SENSORS):
    """Sensor accelerations and the exact strain of a multi-mode, multi-sine response."""
    t = np.arange(n) / FS
    q = {}
    acc = np.zeros((len(sensor_x), n))
    for mode, amp, freq, phase in modes_amp_freq:
        _, qn, an = _grid_sines(n, FS, [freq], [amp], [phase])
        q[mode] = qn
        acc += np.outer(np.sin(mode * np.pi * np.asarray(sensor_x) / LENGTH), an)
    return t, q, acc


def _exact_strain(x, q):
    return sum(
        -RADIUS * (m * np.pi / LENGTH) ** 2 * np.outer(np.sin(m * np.pi * np.asarray(x) / LENGTH), qn)
        for m, qn in q.items()
    )


def test_mode_shapes_values():
    phi = mode_shapes([25.0, 50.0], LENGTH, [1, 2])
    np.testing.assert_allclose(phi, [[math.sin(math.pi / 4), 1.0], [1.0, 0.0]], atol=1e-15)


def test_reconstruction_recovers_modes_and_strain():
    n = 4000
    t, q, acc = _modal_record(n, [(1, 0.05, 0.25, 0.2), (2, 0.02, 0.6, 1.0), (3, 0.01, 1.0, 2.5)])
    out_x = np.array([10.0, 50.0, 100.0 / 6.0, 95.0])
    rec = reconstruct_strain_from_acceleration(SENSORS, acc, FS, LENGTH, RADIUS, [1, 2, 3], 0.1, output_x=out_x)
    for i, m in enumerate([1, 2, 3]):
        np.testing.assert_allclose(rec.modal_amplitudes[i], q[m], atol=1e-12)
    exact = _exact_strain(out_x, q)
    assert np.max(np.abs(rec.strain - exact)) < 1e-10 * np.max(np.abs(exact))
    assert rec.sensor_residual_rms_m < 1e-14
    assert rec.condition_number < 10.0


def test_held_out_sensor_error_exact_and_noisy():
    """Fit four stations, predict the fifth (62 m); state the held-out error."""
    n = 4000
    t, q, acc = _modal_record(n, [(1, 0.05, 0.25, 0.2), (3, 0.01, 1.0, 2.5)])
    fit = [0, 1, 2, 4]
    rec = reconstruct_strain_from_acceleration(SENSORS[fit], acc[fit], FS, LENGTH, RADIUS, [1, 2, 3], 0.1)
    truth = acceleration_to_displacement(acc[3], FS, 0.1)
    pred = mode_shapes([SENSORS[3]], LENGTH, rec.modes)[0] @ rec.modal_amplitudes
    rel = np.sqrt(np.mean((pred - truth) ** 2) / np.mean(truth**2))
    assert rel < 1e-12

    # 2 % white noise on each accelerometer (seeded), band 0.1-2 Hz: the
    # held-out displacement error is 3.3 %. Noise near f_low is amplified by
    # 1 / (2 pi f)^2, and the mode-1 displacement at 0.25 Hz dominates the truth.
    rng = np.random.default_rng(5831)
    noisy = acc + 0.02 * np.std(acc, axis=1, keepdims=True) * rng.standard_normal(acc.shape)
    rec_n = reconstruct_strain_from_acceleration(
        SENSORS[fit], noisy[fit], FS, LENGTH, RADIUS, [1, 2, 3], 0.1, f_high_hz=2.0
    )
    pred_n = mode_shapes([SENSORS[3]], LENGTH, rec_n.modes)[0] @ rec_n.modal_amplitudes
    rel_n = np.sqrt(np.mean((pred_n - truth) ** 2) / np.mean(truth**2))
    assert rel_n < 0.05


def test_reconstruction_refusals():
    acc = np.zeros((5, 64))
    acc[:, ::2] = 1.0
    with pytest.raises(ValueError, match="cannot be fitted"):
        reconstruct_strain_from_acceleration(SENSORS[:2], acc[:2], FS, LENGTH, RADIUS, [1, 2, 3], 0.5)
    with pytest.raises(ValueError, match="n_sensors=5"):
        reconstruct_strain_from_acceleration(SENSORS, acc[:4], FS, LENGTH, RADIUS, [1], 0.5)
    with pytest.raises(ValueError, match="not seen"):
        reconstruct_strain_from_acceleration([50.0], acc[:1], FS, LENGTH, RADIUS, [2], 0.5)
    with pytest.raises(ValueError, match="rank-deficient"):  # x and L - x, odd modes only
        reconstruct_strain_from_acceleration([15.0, 85.0], acc[:2], FS, LENGTH, RADIUS, [1, 3], 0.5)
    with pytest.raises(ValueError, match="finite"):
        bad = acc.copy()
        bad[2, 3] = np.nan
        reconstruct_strain_from_acceleration(SENSORS, bad, FS, LENGTH, RADIUS, [1], 0.5)


# --- closed-form narrow-band damage ----------------------------------------

CURVE_D = VIVFatigueCalculator().SN_CURVES["DNV-D"]
S_KNEE_D = 10 ** ((12.164 - 7.0) / 3.0)  # 52.64 MPa


def _quadrature_rate(sigma, nu0, curve="DNV-D"):
    """Damage per hour by direct integration of the Rayleigh range density over 1/N(S)."""
    calc = VIVFatigueCalculator()
    s0 = 2.0 * math.sqrt(2.0) * sigma

    def integrand(s):
        return 2.0 * s / s0**2 * math.exp(-((s / s0) ** 2)) / calc.calculate_allowable_cycles(s, curve)

    lo, _ = integrate.quad(integrand, 1e-12, S_KNEE_D, epsabs=0.0, epsrel=1e-11, limit=200)
    hi, _ = integrate.quad(integrand, S_KNEE_D, 40.0 * s0, epsabs=0.0, epsrel=1e-11, limit=200)
    return 3600.0 * nu0 * (lo + hi)


def test_knee_stress_matches_code():
    assert S_KNEE_D == pytest.approx(52.64, abs=0.01)
    assert VIVFatigueCalculator().calculate_allowable_cycles(S_KNEE_D * 1.0001) <= 1e7


@pytest.mark.parametrize("sigma", [5.0, 15.0, 20.0, 40.0, 120.0])
def test_closed_form_matches_quadrature(sigma):
    assert narrow_band_damage_rate(sigma, 0.8) == pytest.approx(_quadrature_rate(sigma, 0.8), rel=1e-8)


def test_one_slope_limit_matches_spectral_fatigue_module():
    """At a large sigma almost every range is above the knee: the m1 term alone,
    as computed by the independent ``narrow_band_damage``, must agree."""
    sigma, f0 = 1000.0, 0.8
    w = 2.0 * math.pi * f0
    moments = SpectralMoments(m0=sigma**2, m1=w * sigma**2, m2=w**2 * sigma**2, m4=w**4 * sigma**2)
    one_slope = narrow_band_damage(moments, CURVE_D.m1, CURVE_D.log_a1).damage_rate * 3600.0
    assert narrow_band_damage_rate(sigma, f0) == pytest.approx(one_slope, rel=1e-8)


def test_hand_value_sigma_20_curve_d():
    """sigma = 20 MPa, nu0 = 0.8 Hz: s0 = 56.569 MPa, z = (52.642 / 56.569)^2 = 0.8660.

    The knee sits near the middle of the range distribution, so both branches
    count: the rate 4.572e-4 per hour equals the direct quadrature to 1e-8.
    """
    s0 = 2.0 * math.sqrt(2.0) * 20.0
    z = (S_KNEE_D / s0) ** 2
    assert z == pytest.approx(0.8660, abs=1e-4)
    rate = narrow_band_damage_rate(20.0, 0.8)
    assert rate == pytest.approx(_quadrature_rate(20.0, 0.8), rel=1e-8)
    assert rate == pytest.approx(4.572e-4, rel=1e-4)


def test_closed_form_scaling_and_zero():
    assert narrow_band_damage_rate(0.0, 1.0) == 0.0
    assert narrow_band_damage_rate(20.0, 1.6) == pytest.approx(2.0 * narrow_band_damage_rate(20.0, 0.8), rel=1e-14)


@pytest.mark.parametrize(
    "sigma, nu0, curve, match",
    [
        (-1.0, 1.0, "DNV-D", "not negative"),
        (float("nan"), 1.0, "DNV-D", "finite"),
        (10.0, 0.0, "DNV-D", "positive"),
        ([10.0], 1.0, "DNV-D", "single number"),
        (10.0, 1.0, "DNV-Z", "Unknown S-N curve"),
    ],
)
def test_closed_form_refusals(sigma, nu0, curve, match):
    with pytest.raises(ValueError, match=match):
        narrow_band_damage_rate(sigma, nu0, curve)


def test_spectral_statistics_of_a_grid_sine():
    _, disp, _ = _grid_sines(4000, FS, [0.8], [3.0], [0.4])
    sigma, nu0 = spectral_rms_and_upcrossing(disp + 7.0, FS)
    assert sigma == pytest.approx(3.0 / math.sqrt(2.0), rel=1e-12)
    assert nu0 == pytest.approx(0.8, rel=1e-12)
    with pytest.raises(ValueError, match="constant"):
        spectral_rms_and_upcrossing(np.ones(16), FS)


@pytest.mark.parametrize(
    "signal",
    [
        np.full(7, 0.1),  # odd length; the mean rounds to 0.09999999999999999
        np.full(8, 0.1),
        np.full(9, 1e300),
        np.full(5, -3, dtype=np.int32),
        np.zeros(6),
    ],
)
def test_constant_record_refused_before_centring(signal):
    with pytest.raises(ValueError, match="constant"):
        spectral_rms_and_upcrossing(signal, FS)


@pytest.mark.parametrize("signal", [[0.0, np.nan, 1.0, 2.0], [np.nan] * 8, [0.0, np.inf, 1.0, 2.0]])
def test_spectral_statistics_refuse_non_finite(signal):
    with pytest.raises(ValueError, match="finite"):
        spectral_rms_and_upcrossing(signal, FS)


def test_spectral_statistics_of_an_integer_record():
    # 5 Hz sine sampled as 0, 1, 0, -1 at 20 Hz: RMS 1/sqrt(2), one up-crossing per 4 samples.
    sigma, nu0 = spectral_rms_and_upcrossing(np.array([0, 1, 0, -1] * 16, dtype=np.int32), np.int32(20))
    assert sigma == pytest.approx(1 / math.sqrt(2), rel=1e-12)
    assert nu0 == pytest.approx(5.0, rel=1e-12)


# --- end to end: acceleration -> modal strain -> rainflow -> S-N, against the closed form

DURATION_S = 3 * 3600.0
F_CENTRE = 0.8  # Hz, mode 3
BANDWIDTH = 0.02  # Hz, 2.5 % of the centre frequency
SIGMA_TARGET = 20.0  # MPa at the mode-3 antinode
ANTINODE = LENGTH / 6.0  # sin(3 pi x / L) = 1


def _narrow_band_case(seed):
    n = int(DURATION_S * FS)
    f = np.fft.rfftfreq(n, d=1.0 / FS)
    band = (f > F_CENTRE - BANDWIDTH / 2) & (f < F_CENTRE + BANDWIDTH / 2)
    rng = np.random.default_rng(seed)
    coeff = np.zeros(f.size, complex)
    coeff[band] = rng.standard_normal(band.sum()) + 1j * rng.standard_normal(band.sum())
    k3 = 3.0 * np.pi / LENGTH
    unit = np.fft.irfft(coeff, n)  # Gaussian, band-limited
    scale = SIGMA_TARGET / (E_MPA * RADIUS * k3**2) / np.std(unit)
    q = scale * unit  # modal amplitude [m]
    qdd = scale * np.fft.irfft(coeff * -((2.0 * np.pi * f) ** 2), n)  # its acceleration [m/s^2]
    acc = np.outer(np.sin(3.0 * np.pi * SENSORS / LENGTH), qdd)
    true_strain = -RADIUS * k3**2 * math.sin(3.0 * np.pi * ANTINODE / LENGTH) * q
    return np.arange(n) / FS, acc, true_strain


@pytest.mark.parametrize("seed", range(8))
def test_measured_acceleration_damage_against_closed_form(seed):
    t, acc, true_strain = _narrow_band_case(seed)
    rec = reconstruct_strain_from_acceleration(
        SENSORS, acc, FS, LENGTH, RADIUS, [2, 3, 4], f_low_hz=0.3, f_high_hz=2.0, output_x=[ANTINODE]
    )
    strain = rec.strain[0]
    # Reconstruction is exact for a grid-band record (modes 2 and 4 fit to zero).
    assert np.max(np.abs(strain - true_strain)) < 1e-10 * np.max(np.abs(true_strain))

    measured = strain_damage_rate(strain, t, E_MPA, "DNV-D").damage_per_hour[0]
    truth = strain_damage_rate(true_strain, t, E_MPA, "DNV-D").damage_per_hour[0]
    assert measured == pytest.approx(truth, rel=1e-8)

    sigma, nu0 = spectral_rms_and_upcrossing(E_MPA * strain, FS)
    assert sigma == pytest.approx(SIGMA_TARGET, rel=1e-9)
    assert nu0 == pytest.approx(F_CENTRE, abs=BANDWIDTH / 2)
    ratio = measured / narrow_band_damage_rate(sigma, nu0, "DNV-D")
    # Narrow-band damage is the zero-bandwidth limit of the expected damage of
    # a stationary Gaussian process (an upper bound on the expectation for a
    # finite band, not on one record). Over 3 h (about 8,640 cycles) the eight
    # seeds give 0.967 to 1.027 (seed 5 exceeds 1); the band below is more than
    # 3 standard deviations wide.
    assert 0.90 < ratio < 1.06


def test_mean_ratio_over_seeds():
    ratios = []
    for seed in range(8):
        t, acc, _ = _narrow_band_case(seed)
        rec = reconstruct_strain_from_acceleration(
            SENSORS, acc, FS, LENGTH, RADIUS, [3], f_low_hz=0.3, f_high_hz=2.0, output_x=[ANTINODE]
        )
        stress = E_MPA * rec.strain[0]
        measured = strain_damage_rate(rec.strain[0], t, E_MPA, "DNV-D").damage_per_hour[0]
        ratios.append(measured / narrow_band_damage_rate(*spectral_rms_and_upcrossing(stress, FS)))
    mean = float(np.mean(ratios))
    # Pinned for seeds 0-7: mean 0.981, standard error 0.007.
    assert 0.96 < mean < 1.0
