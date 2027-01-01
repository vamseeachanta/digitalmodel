"""Golden cases for roll RAO re-damping (issue #7832).

Golden values are from the issue: the legacy workbook's formulas evaluated
with synthetic inputs. The workbook JONSWAP form below is a test fixture
only; it is not part of the module.
"""

import math

import numpy as np
import pytest

from digitalmodel.marine_ops.marine_analysis.rao_modify import (
    fit_roll_sdof,
    linearised_roll_amplitude,
    redamp_roll,
    resample_raos,
    resample_roll,
    roll_damping,
    sdof_factor,
    spectral_moments,
    static_roll,
    sway_correction,
)


def workbook_jonswap(hs, tp, gamma):
    c = 1.0 / (1.15 + 0.168 * gamma - 1.0 / (1.909 + gamma))

    def spectrum(f):
        f = np.asarray(f, float)
        x = f * tp
        sig = np.where(f <= 1.0 / tp, 0.07, 0.09)
        return (c * hs**2 * tp * 0.3125 * x**-5 * np.exp(-1.25 * x**-4)
                * gamma ** np.exp(-((x - 1.0) ** 2) / (2.0 * sig**2)))

    return spectrum


def sea(hs, tp, gamma):
    wind, swell = workbook_jonswap(hs, tp, gamma), workbook_jonswap(0.001, 6.0, 1.0)
    return lambda f: wind(f) + swell(f)


CASES = [
    dict(Tn0=12.0, z0=0.03, a=2.0, b=-0.04, p=0.06, q=0.015, Hs=3.0, Tp=12.0, g=1.0,
         stat="extreme", z=5.0, T_out=[9.5, 12.25, 16.5],
         peak=(12.0, 13.0), peak_rao=25.33333333, x_peak=(1.52, 1.48),
         x_out=[1.62, 1.51, 1.34],
         roll_out=[(2.69833231, 107.252241), (21.17183887, -135.49699133),
                   (2.83243535, -85.29229596)],
         C=dict(phi=18.13845736, zeta=0.05285167, sig=4.84514248, ext=17.88735844,
                sig_v=2.56842465, ext_v=9.49727407, Tz_v=11.59755201),
         B={20.0: (1.86586083, 274.34064359, 0.90016323, 89.55671558),
            "Tn": (14.37986624, 190.0, 1.19369796, 142.05473799),
            8.0: (1.33331666, 107.22902158, 0.90233639, 89.62357648)}),
    dict(Tn0=15.0, z0=0.05, a=1.5, b=-0.03, p=0.08, q=0.01, Hs=4.0, Tp=14.0, g=2.0,
         stat="significant", z=4.0, T_out=[11.5, 15.25, 20.5],
         peak=(15.0, 16.0), peak_rao=10.5, x_peak=(1.05, 1.02),
         x_out=[1.155, 1.0425, 0.885],
         roll_out=[(1.61912214, 110.53571231), (10.06307508, -151.70605773),
                   (1.88165374, -88.95002176)],
         C=dict(phi=12.48304145, zeta=0.03259977, sig=6.1101989, ext=22.20032238,
                sig_v=2.61444209, ext_v=9.50810431, Tz_v=14.50192713),
         B={20.0: (2.0444124, 273.622483, 0.9009312, 90.53070305),
            "Tn": (16.10440664, 190.0, 1.04181609, 68.29354022),
            8.0: (0.50027919, 102.78215327, 0.89973561, 90.05500312)}),
    dict(Tn0=10.0, z0=0.02, a=2.5, b=-0.06, p=0.05, q=0.02, Hs=2.0, Tp=9.0, g=3.3,
         stat="std", z=6.0, T_out=[7.5, 10.25, 13.5],
         peak=(10.0, 11.0), peak_rao=47.5, x_peak=(1.9, 1.84),
         x_out=[2.05, 1.885, 1.69],
         roll_out=[(2.62953943, 103.92271289), (30.40023873, -119.00320108),
                   (3.73666668, -83.75627739)],
         C=dict(phi=5.75583941, zeta=0.02627915, sig=5.59151299, ext=20.9419612,
                sig_v=3.61650056, ext_v=13.55468769, Tz_v=9.61672949),
         B={20.0: (1.73227029, 277.99324157, 0.90017223, 89.90398132),
            "Tn": (36.15032794, 190.0, 1.36055823, 149.34946694),
            8.0: (3.56686507, 106.66174901, 0.90389751, 89.3886508)}),
]
IDS = ["case1", "case2", "case3"]
ABS = 1e-6


def static_x(c, T):
    return (c["a"] + c["b"] * T) * np.exp(-1j * np.radians(80.0))


def input_roll(c, T):
    return static_x(c, T) / sdof_factor(T, c["Tn0"], c["z0"])


def same_phase(deg, expected):
    return abs((deg - expected + 180.0) % 360.0 - 180.0) < 1e-6


@pytest.mark.parametrize("c", CASES, ids=IDS)
def test_step_a_fit_static_roll_and_resample(c):
    T = np.arange(4.0, 31.0)
    roll = input_roll(c, T)
    fit = fit_roll_sdof(T, roll)
    assert fit.available
    assert fit.Tn == pytest.approx(c["Tn0"], abs=ABS)
    assert fit.zeta0 == pytest.approx(c["z0"], abs=ABS)
    assert (T[fit.peak_index], T[fit.second_index]) == c["peak"]
    assert abs(roll[fit.peak_index]) == pytest.approx(c["peak_rao"], abs=ABS)
    X = static_roll(T, roll, fit)
    assert abs(X[fit.peak_index]) == pytest.approx(c["x_peak"][0], abs=ABS)
    assert abs(X[fit.second_index]) == pytest.approx(c["x_peak"][1], abs=ABS)
    T_out = np.array(c["T_out"])
    X_out = resample_raos(T, {"X": X}, T_out)["X"]
    assert X_out.shape == T_out.shape
    # rtol=0: the issue's tolerance is absolute; NumPy's default rtol widens it.
    np.testing.assert_allclose(np.abs(X_out), c["x_out"], rtol=0, atol=ABS)
    assert all(same_phase(d, -80.0) for d in np.degrees(np.angle(X_out)))
    roll_out = resample_roll(T, roll, T_out, fit)
    assert roll_out.shape == T_out.shape
    for value, (amp, phase) in zip(roll_out, c["roll_out"], strict=True):
        assert abs(value) == pytest.approx(amp, abs=ABS)
        assert same_phase(math.degrees(np.angle(value)), phase)


@pytest.mark.parametrize("c", CASES, ids=IDS)
def test_step_c_and_b_golden(c):
    T = 30.0 - 0.25 * np.arange(100)
    X = static_x(c, T)
    phi, zeta, stats = linearised_roll_amplitude(
        T, X, c["Tn0"], c["p"], c["q"], sea(c["Hs"], c["Tp"], c["g"]),
        duration_h=3.0, statistic=c["stat"])
    C = c["C"]
    assert phi == pytest.approx(C["phi"], rel=1e-6)
    assert zeta == pytest.approx(C["zeta"], rel=1e-6)
    assert zeta == pytest.approx(roll_damping(c["p"], c["q"], phi), rel=1e-12)
    for key, name in (("sig", "roll_std"), ("ext", "roll_extreme"), ("sig_v", "rollvel_std"),
                      ("ext_v", "rollvel_extreme"), ("Tz_v", "rollvel_Tz")):
        assert stats[name] == pytest.approx(C[key], rel=1e-6), name
    for period, (r_amp, r_ph, s_amp, s_ph) in c["B"].items():
        t = np.array([c["Tn0"] if period == "Tn" else period])
        new = redamp_roll(t, static_x(c, t), c["Tn0"], zeta)  # converged, unrounded
        sway = sway_correction(0.9j * np.ones(1), input_roll(c, t), new, c["z"])
        assert abs(new[0]) == pytest.approx(r_amp, abs=ABS)
        assert same_phase(math.degrees(np.angle(new[0])), r_ph)
        assert abs(sway[0]) == pytest.approx(s_amp, abs=ABS)
        assert same_phase(math.degrees(np.angle(sway[0])), s_ph)


def test_flat_roll_is_not_available_and_left_unmodified():
    T = np.arange(4.0, 31.0)
    flat = np.full(T.shape, 2.0 + 0j)
    fit = fit_roll_sdof(T, flat)
    assert not fit.available
    np.testing.assert_array_equal(resample_roll(T, flat, T, fit), flat)


def test_zero_roll_is_not_modified():
    T = np.arange(4.0, 31.0)
    zero = np.zeros(T.shape, complex)
    fit = fit_roll_sdof(T, zero)
    assert not fit.available and "zero" in fit.reason
    np.testing.assert_array_equal(resample_roll(T, zero, np.array([7.5]), fit), [0j])


def test_phase_wrap_option():
    T = np.array([10.0, 11.0])
    rao = np.exp(1j * np.radians([170.0, -170.0]))
    workbook = resample_raos(T, {"r": rao}, np.array([10.5]))["r"][0]
    unwrap = resample_raos(T, {"r": rao}, np.array([10.5]), phase_wrap="unwrap")["r"][0]
    assert same_phase(math.degrees(np.angle(workbook)), 0.0)
    assert same_phase(math.degrees(np.angle(unwrap)), 180.0)
    with pytest.raises(ValueError):
        resample_raos(T, {"r": rao}, np.array([10.5]), phase_wrap="other")


def test_fixed_damping_when_p_and_q_are_zero():
    c = CASES[0]
    T = 30.0 - 0.25 * np.arange(100)
    phi, zeta, _ = linearised_roll_amplitude(
        T, static_x(c, T), c["Tn0"], 0.0, 0.0, sea(3.0, 12.0, 1.0), 3.0, "std", zeta=0.05)
    assert zeta == 0.05 and phi > 0
    with pytest.raises(ValueError):
        linearised_roll_amplitude(T, static_x(c, T), 12.0, 0.0, 0.0, sea(3, 12, 1), 3.0, "std")
    with pytest.raises(ValueError):
        linearised_roll_amplitude(T, static_x(c, T), 12.0, 0.06, 0.01, sea(3, 12, 1), 3.0, "max")


def test_amplitude_damping_at_resonance():
    # Scalar bisection of the workbook m2 quadrature for a unit spectrum.
    periods = np.arange(8., 13.)
    phi, damping, stats = linearised_roll_amplitude(
        periods, np.ones(5), 10, 0, 0.015, np.ones_like, 3, "std")
    assert phi == pytest.approx(4.329983705)
    assert damping == pytest.approx(0.010337075)
    assert stats["rollvel_std"] == pytest.approx(phi * 2 * math.pi / 10)
    phi, damping, stats = linearised_roll_amplitude(
        periods, np.ones(5), 10, 0, 0.015, np.zeros_like, 3, "std")
    assert phi == damping == stats["roll_std"] == 0


@pytest.mark.parametrize("excitation,spectrum", [
    ([1, 1, None, 1, 1], np.ones_like),
    (np.ma.array(np.ones(5), mask=[0, 0, 1, 0, 0]), np.ones_like),
    (np.ones(5), lambda f: np.where(f == 0.1, np.nan, 1)),
    (np.ones(5), lambda f: None),
])
def test_missing_samples_cannot_give_zero_motion(excitation, spectrum):
    with pytest.raises(ValueError):
        linearised_roll_amplitude(
            np.arange(8., 13.), excitation, 10, 0.06, 0.015, spectrum, 3, "std")


def test_lightly_damped_fit_recovers_complex_excitation():
    periods = np.arange(4., 31.)
    roll = 0.25 / sdof_factor(periods, 10.06, 0.005)
    fit = fit_roll_sdof(periods, roll)
    assert fit.available and fit.zeta0 == pytest.approx(0.005)
    excitation = static_roll(periods, roll, fit)
    np.testing.assert_allclose(excitation, 0.25 + 0j)
    new = redamp_roll(periods, excitation, fit.Tn, 0.04)
    sway = sway_correction(0.9j, roll, new, 5)
    assert abs(sway[6]) == pytest.approx(1.063173)


def test_peak_fit_requires_distinct_periods():
    periods = np.array([8., 9., 10., 10., 11., 12.])
    with pytest.raises(ValueError, match="distinct"):
        fit_roll_sdof(periods, 1 / sdof_factor(periods, 10.2, 0.03))


def test_spectrum_cannot_broadcast_across_frequencies():
    periods = np.arange(8., 13.)
    # Unit response and spectrum integrate to the extended frequency span.
    assert spectral_moments(periods, np.ones(5), np.ones_like)[0] == pytest.approx(1/8 - 1/15)
    with pytest.raises(ValueError, match="spectrum"):
        spectral_moments(periods, np.ones(5), lambda f: np.ones((len(f), 1)))


@pytest.mark.parametrize("response", [[1, 1, 1, 1, 1, 100], np.ones((5, 1))])
def test_one_response_per_period(response):
    periods = np.arange(8., 13.)
    with pytest.raises(ValueError):
        spectral_moments(periods, response, np.ones_like)
    with pytest.raises(ValueError):
        resample_raos(periods, {"roll": response}, [10.])
    with pytest.raises(ValueError):
        redamp_roll(periods, response, 10, 0.04)


MASKED_PERIOD = np.ma.array([8., 9., 10., 11., 12.], mask=[0, 0, 1, 0, 0])


@pytest.mark.parametrize("call", [
    lambda T: linearised_roll_amplitude(T, np.ones(5), 10, .06, .015, np.ones_like, 3, "std"),
    lambda T: redamp_roll(T, np.ones(5), 10, 0.04),
    lambda T: fit_roll_sdof(T, 1 / sdof_factor(np.arange(8., 13.), 10.2, 0.03)),
    lambda T: spectral_moments(T, np.ones(5), np.ones_like),
    lambda T: resample_raos(T, {"r": np.ones(5)}, [10.]),
    lambda T: resample_raos(np.arange(8., 13.), {"r": np.ones(5)}, T),
    lambda T: sdof_factor(T, 10, 0.04),
], ids=["step_c", "redamp", "fit", "moments", "resample_in", "resample_out", "sdof"])
def test_masked_period_is_refused(call):
    # Review point 1: the hidden period 10 vs 10.5 moved phi_a 2.854 -> 1.255 deg.
    with pytest.raises(ValueError):
        call(MASKED_PERIOD)


@pytest.mark.parametrize("position", [0, 1, 2])
def test_masked_sway_inputs_are_refused(position):
    # Review point 2: a hidden roll of 0 or 1 gave a finite sway (0.9j or -0.0873+0.9j).
    args = [[0.9j], [0j], [0j]]
    args[position] = np.ma.array([1 + 0j], mask=[True])
    with pytest.raises(ValueError):
        sway_correction(*args, 5)


BAD_SCALARS = [True, np.bool_(True), np.nan, None, np.timedelta64(1, "s"),
               np.datetime64("2026-01-01"), 1j, "10", np.inf]
BAD_ENTRIES = [True, np.bool_(True), np.nan, None, np.timedelta64(1, "s"),
               np.datetime64("2026-01-01"), "1", np.ma.masked]


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_scalar_inputs_outside_the_domain_are_refused(bad):
    T, X = np.arange(8., 13.), np.ones(5)
    calls = [
        lambda: sdof_factor(T, bad, 0.04), lambda: sdof_factor(T, 10, bad),
        lambda: roll_damping(bad, 0.01, 5), lambda: roll_damping(0.06, bad, 5),
        lambda: roll_damping(0.06, 0.01, bad),
        lambda: redamp_roll(T, X, bad, 0.04), lambda: redamp_roll(T, X, 10, bad),
        lambda: sway_correction([0.9j], [0j], [1j], bad),
        lambda: spectral_moments(T, X, np.ones_like, bad),
        lambda: linearised_roll_amplitude(T, X, bad, .06, .015, np.ones_like, 3, "std"),
        lambda: linearised_roll_amplitude(T, X, 10, bad, .015, np.ones_like, 3, "std"),
        lambda: linearised_roll_amplitude(T, X, 10, .06, bad, np.ones_like, 3, "std"),
        lambda: linearised_roll_amplitude(T, X, 10, .06, .015, np.ones_like, bad, "std"),
        lambda: linearised_roll_amplitude(T, X, 10, 0, 0, np.ones_like, 3, "std", zeta=bad),
    ]
    for call in calls:
        with pytest.raises((TypeError, ValueError)):
            call()


@pytest.mark.parametrize("bad", [-1.0, -1, np.int64(-1)])
def test_negative_scalars_are_refused(bad):
    T, X = np.arange(8., 13.), np.ones(5)
    for call in (lambda: sdof_factor(T, 10, bad), lambda: roll_damping(bad, 0.01, 5),
                 lambda: roll_damping(0.06, 0.01, bad), lambda: spectral_moments(T, X, np.ones_like, bad),
                 lambda: linearised_roll_amplitude(T, X, 10, .06, .015, np.ones_like, bad, "std")):
        with pytest.raises(ValueError):
            call()


@pytest.mark.parametrize("bad", BAD_ENTRIES, ids=repr)
def test_bad_array_entries_are_refused(bad):
    good = np.arange(8., 13.)
    period = [8., 9., bad, 11., 12.]
    response = [1 + 0j, 1j, bad, 1, 1]
    calls = [
        lambda: fit_roll_sdof(period, np.ones(5)), lambda: fit_roll_sdof(good, response),
        lambda: redamp_roll(good, response, 10, 0.04),
        lambda: spectral_moments(good, response, np.ones_like),
        lambda: resample_raos(good, {"r": response}, [10.]),
        lambda: resample_raos(good, {"r": np.ones(5)}, [10., bad]),
        lambda: sway_correction(response, np.zeros(5), np.zeros(5), 5),
        lambda: sway_correction(0.9j, response, np.zeros(5), 5),
        lambda: spectral_moments(good, np.ones(5), lambda f: [1.0] * (f.size - 1) + [bad]),
    ]
    for call in calls:
        with pytest.raises(ValueError):
            call()


def test_fully_missing_and_complex_periods_are_refused():
    good = np.arange(8., 13.)
    for period in (np.ma.array(good, mask=True), np.full(5, np.nan), good + 0j, [],
                   good.astype("m8[s]")):
        with pytest.raises(ValueError):
            fit_roll_sdof(period, np.ones(5))
    with pytest.raises(ValueError):
        redamp_roll(good, np.ma.array(np.ones(5), mask=True), 10, 0.04)


def test_negative_spectral_density_is_refused():
    # After-merge note: a unit negative spectrum gave m0 = -(1/8 - 1/15).
    with pytest.raises(ValueError, match="spectrum"):
        spectral_moments(np.arange(8., 13.), np.ones(5), lambda f: -np.ones_like(f))


def test_numpy_integer_inputs_give_the_float_result():
    periods = np.arange(8, 13, dtype=np.int64)
    phi, zeta, _ = linearised_roll_amplitude(
        periods, np.ones(5, dtype=np.int32), np.int64(10), 0, np.float64(0.015),
        np.ones_like, np.int64(3), "std")
    assert phi == pytest.approx(4.329983705)
    sway = sway_correction(np.complex64(0.9j), np.zeros(1, np.int8), [1j], np.int16(5))
    assert sway[0] == pytest.approx(0.9j - 5j * math.pi / 180)
