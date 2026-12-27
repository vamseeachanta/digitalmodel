"""Independent spectral-tail references and legacy response guards for #2613."""

import math
from functools import lru_cache

import numpy as np
import pytest
from click.testing import CliRunner
from scipy.integrate import quad

from digitalmodel.hydrodynamics.models import RAOData, WaveParameters, WaveSpectrumType
from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

PERIODS = [5.0, 6.0, 10.0, 15.0]
FAMILIES = ["pierson_moskowitz", "jonswap"]
GENERATORS = FAMILIES + ["bretschneider", "issc"]
_trapezoid = getattr(np, "trapezoid", None) or np.trapz


@pytest.mark.parametrize("family", GENERATORS)
def test_dc_bin_preserves_significant_height(family):
    omega, density = getattr(WaveSpectra(), family)(
        hs=4.0, tp=10.0, freq_min=0.0, freq_max=4.0, n_points=100)
    assert omega[0] == 0.0
    assert density[0] == 0.0
    assert np.all(np.isfinite(density)) and np.all(density >= 0.0)
    variance = np.sum(np.diff(omega) * (density[:-1] + density[1:]) / 2)
    assert variance == pytest.approx(1.0, rel=1e-12)


@pytest.mark.parametrize("family", GENERATORS)
def test_negative_spectrum_frequency_is_rejected(family):
    with pytest.raises(ValueError, match="nonnegative"):
        getattr(WaveSpectra(), family)(hs=4.0, tp=10.0, freq_min=-0.1, freq_max=4.0)


@pytest.mark.parametrize("family", GENERATORS)
def test_zero_energy_band_distinguishes_calm_from_unresolved_sea(family):
    build = getattr(WaveSpectra(), family)
    band = dict(tp=10.0, freq_min=0.02, freq_max=0.05, n_points=100)
    _, calm = build(hs=0.0, **band)
    assert np.all(calm == 0.0)
    with pytest.raises(ValueError, match="frequency band"):
        build(hs=4.0, **band)


def _shape(omega, tp, gamma):
    wp = 2 * math.pi / tp
    sigma = np.where(omega <= wp, 0.07, 0.09)
    return omega**-5 * np.exp(-1.25 * (wp / omega)**4) * gamma ** (
        np.exp(-(omega - wp)**2 / (2 * sigma**2 * wp**2)))


@lru_cache(maxsize=None)
def _reference(tp, family):
    wp = 2 * math.pi / tp
    if family == "pierson_moskowitz":
        b = 1.25 * wp**4
        moments = {n: math.gamma(1 - n / 4) * b**(n / 4) for n in (-1, 0, 1, 2)}
        return moments, 1 / (4 * b)
    bounds = [1e-3, wp, 3 * wp, 30 * wp, math.inf]
    raw = {n: sum(quad(lambda w: w**n * _shape(w, tp, 3.3), a, b,
                       epsabs=1e-11, epsrel=1e-11)[0]
                  for a, b in zip(bounds[:-1], bounds[1:])) for n in (-1, 0, 1, 2)}
    return {n: value / raw[0] for n, value in raw.items()}, raw[0]


def _check_moments(tp, family):
    omega, density = getattr(WaveSpectra(), family)(hs=4.0, tp=tp)
    reference, _ = _reference(tp, family)
    for n, tolerance in [(0, 1e-9), (1, 0.005), (2, 0.01), (-1, 0.005)]:
        assert _trapezoid(omega**n * density, omega) == pytest.approx(reference[n], rel=tolerance)


@pytest.mark.parametrize("tp", PERIODS)
def test_default_grid_moments_pm(tp):
    _check_moments(tp, "pierson_moskowitz")


@pytest.mark.parametrize("tp", PERIODS)
def test_default_grid_moments_jonswap(tp):
    _check_moments(tp, "jonswap")


@pytest.mark.parametrize("family", FAMILIES)
@pytest.mark.parametrize("tp", PERIODS)
def test_default_grid_ordinates(tp, family):
    omega, density = getattr(WaveSpectra(), family)(hs=4.0, tp=tp)
    _, integral = _reference(tp, family)
    mask = (omega >= 0.5 * 2 * math.pi / tp) & (omega <= 3 * 2 * math.pi / tp)
    expected = _shape(omega[mask], tp, 3.3 if family == "jonswap" else 1.0) / integral
    np.testing.assert_allclose(density[mask], expected, rtol=0.005, atol=0)


@pytest.mark.parametrize("family", FAMILIES)
@pytest.mark.parametrize("tp", PERIODS)
def test_default_grid_periods(tp, family):
    ws = WaveSpectra()
    omega, density = getattr(ws, family)(hs=4.0, tp=tp)
    reference, _ = _reference(tp, family)
    m0, m1 = (_trapezoid(omega**n * density, omega) for n in (0, 1))
    assert ws.zero_crossing_period_from_spectrum(omega, density) == pytest.approx(
        2 * math.pi * math.sqrt(reference[0] / reference[2]), rel=0.005)
    assert 2 * math.pi * m0 / m1 == pytest.approx(
        2 * math.pi * reference[0] / reference[1], rel=0.005)
    assert ws.energy_period_from_spectrum(omega, density) == pytest.approx(
        2 * math.pi * reference[-1] / reference[0], rel=0.005)


def test_wave_power_hand_value():
    ws = WaveSpectra()
    omega, density = ws.pierson_moskowitz(hs=4.0, tp=10.0)
    assert ws.energy_period_from_spectrum(omega, density) == pytest.approx(8.5722, rel=0.005)
    assert ws.wave_power(omega, density) / 1000 == pytest.approx(67.29, rel=0.005)
    assert ws.wave_power(omega, density, rho=1000) == pytest.approx(
        ws.wave_power(omega, density) * 1000 / 1025, rel=1e-12)


@pytest.mark.parametrize("family", GENERATORS)
def test_wave_power_matches_energy_period_form(family):
    ws = WaveSpectra()
    omega, density = getattr(ws, family)(hs=4.0, tp=10.0)
    m0 = ws.spectral_moment(omega, density, n=0)
    te = ws.energy_period_from_spectrum(omega, density)
    assert ws.wave_power(omega, density) == pytest.approx(
        1025.0 * 9.81**2 * m0 * te / (4 * math.pi), rel=1e-12)


@pytest.mark.parametrize("family", GENERATORS)
def test_zero_energy_wave_power(family):
    ws = WaveSpectra()
    omega, density = getattr(ws, family)(hs=0.0, tp=10.0)
    assert not np.any(density)
    assert ws.wave_power(omega, density) == 0.0
    with pytest.raises(ValueError, match="zero-energy"):
        ws.energy_period_from_spectrum(omega, density)


@pytest.mark.parametrize("family", GENERATORS)
def test_explicit_legacy_grid_unchanged(family):
    omega = np.linspace(0.02, 2.0, 100)
    hs, tp, g = 4.0, 10.0, 9.81
    wp = 2 * np.pi / tp
    if family == "issc":
        f = omega / (2 * np.pi)
        raw = 0.11 * hs**2 * (0.772 * tp)**(-4) * f**(-5) * np.exp(
            -0.44 * (0.772 * tp * f)**(-4)) / (2 * np.pi)
    elif family == "bretschneider":
        raw = (5.0 / 16.0 * hs**2 * wp**4) / omega**5 * np.exp(-5.0 / 4.0 * (wp / omega)**4)
    else:
        alpha = 5.0 / 16.0 * hs**2 * wp**4 / g**2
        raw = alpha * g**2 / omega**5 * np.exp(-1.25 * (wp / omega)**4)
        if family == "jonswap":
            sigma = np.where(omega <= wp, 0.07, 0.09)
            raw *= 3.3 ** np.exp(-(omega - wp)**2 / (2 * sigma**2 * wp**2))
    expected = raw * (hs**2 / 16.0 / float(_trapezoid(raw, omega)))
    actual_omega, actual = getattr(WaveSpectra(), family)(hs=hs, tp=tp, freq_max=2.0)
    assert np.array_equal(actual_omega, omega)
    assert np.array_equal(actual, expected)


@pytest.mark.parametrize("family", GENERATORS)
@pytest.mark.parametrize("kwargs, count", [({}, 200), ({"n_points": 300}, 300)])
def test_default_grid_resolution(family, kwargs, count):
    omega, _ = getattr(WaveSpectra(), family)(hs=4.0, tp=6.0, **kwargs)
    assert omega[-1] == 15 * 2 * math.pi / 6.0
    assert len(omega) == count


def test_wave_parameters_resolved_attributes():
    params = WaveParameters(WaveSpectrumType.JONSWAP, 4.0, 6.0)
    assert params.freq_max == 15 * 2 * math.pi / 6.0
    assert params.n_frequencies == 200
    assert params.frequency_array()[-1] == params.freq_max
    assert params.to_dict()["frequency_range"] == {
        "min_rad_s": 0.02, "max_rad_s": params.freq_max, "n_points": 200}
    assert WaveParameters(WaveSpectrumType.JONSWAP, 4.0, 6.0, freq_max=2.0).n_frequencies == 100
    explicit_count = WaveParameters(WaveSpectrumType.JONSWAP, 4.0, 6.0, n_frequencies=50)
    assert explicit_count.freq_max == params.freq_max
    assert len(explicit_count.frequency_array()) == 50
    for lower in (params.freq_max, params.freq_max + 1):
        with pytest.raises(ValueError, match="freq_min"):
            WaveParameters(WaveSpectrumType.JONSWAP, 4.0, 6.0, freq_min=lower)


def test_cli_spectrum_default_grid(monkeypatch):
    from digitalmodel.hydrodynamics.cli import cli

    seen = []
    original = WaveSpectra.generate_spectrum
    def capture(self, params):
        seen.append(params)
        return original(self, params)
    monkeypatch.setattr(WaveSpectra, "generate_spectrum", capture)
    result = CliRunner().invoke(cli, ["spectrum", "--hs", "4", "--tp", "5"])
    assert result.exit_code == 0, result.output
    assert seen[0].freq_max == 15 * 2 * math.pi / 5
    assert seen[0].n_frequencies == 200


def test_spectrum_statistics_keys():
    ws = WaveSpectra()
    omega, density = ws.pierson_moskowitz(hs=4.0, tp=10.0)
    stats = ws.spectrum_statistics(omega, density)
    assert {"m0", "m1", "m2", "m4", "Hs_m", "Tz_s", "Tp_s", "omega_p_rad_s",
            "spectral_width", "m_minus1", "Te_s"} <= stats.keys()
    assert stats["m_minus1"] == pytest.approx(_trapezoid(density / omega, omega))
    assert stats["Te_s"] == pytest.approx(ws.energy_period_from_spectrum(omega, density))


def test_parametric_fatigue_legacy_grid_golden():
    from digitalmodel.parametric.generate import _spectral_fatigue_annual_damage

    damage = _spectral_fatigue_annual_damage(
        {"Hs": 3.5, "Tp": 10.0}, gamma=3.3, stress_gain_MPa_per_m=18.0,
        sn_slope=3.0, sn_intercept=12.164)
    # SF4275: the former golden value encoded Hz moments and epsilon in Dirlik.
    # Integrate 18**2 * omega**j * S_omega d(omega) on the unchanged legacy grid:
    # (m0,m1,m2,m4)=(248.0625,183.0083663141948,147.429988716799,137.30375808666574).
    # test_benasciutti_tovo.py:42-53, Eqs. (8),(9), give alpha2=0.7988478340731355
    # and E[range**3]=89861.62879421869. Hence annual damage is
    # sqrt(m4/m2)/(2*pi)*E[range**3]/10**12.164*(365.25*24*3600).
    assert damage == pytest.approx(0.2985703525198934, rel=1e-9)


def test_rao_spectral_fatigue_response_grid_golden():
    from digitalmodel.rao_spectral_fatigue.workflow import _stress_psd_from_rao
    from digitalmodel.fatigue.spectral_fatigue import compute_spectral_moments, dirlik_damage

    freq, psd, _ = _stress_psd_from_rao(
        [0, 0.05, 0.1, 0.2, 0.3], [5, 20, 10, 2, 0],
        {"type": "jonswap", "Hs": 3.5, "Tp": 6.0, "gamma": 3.3}, "synthetic")
    damage = dirlik_damage(compute_spectral_moments(np.array(freq), np.array(psd)),
                           sn_slope=3.0, sn_intercept=12.164, duration=1.0)
    # Response grid 8 rad/s, 400 points (#4094, PRO-93), plus the RAO kinks
    # and 15 interior points per sloped RAO interval (PR 8919). S_wave at an
    # added point is the JONSWAP itself, scaled by the factor that sets the
    # 400-point trapezoidal m0 to Hs**2/16 (the generator's own shape). Integrating
    # H(omega/(2*pi))**2 * omega**j * S_omega d(omega) on that grid gives
    # (m0,m1,m2,m4)=(13.14295410011098,13.05682849983817,
    #               13.185054415786166,14.13447307513967). Gauss-Legendre
    # quadrature of the continuous JONSWAP on the same normalisation gives
    # m0=13.145925 and damage 0.0048729684 (-0.037 %). The wave grid alone gave
    # m0=13.146042223009955 and damage 0.0048730255899607725.
    # Dirlik as in test_benasciutti_tovo.py:42-53, Eqs. (8),(9); on the legacy
    # 2.0 rad/s grid the damage was 0.0053349137986636284 (renormalised band).
    assert damage.damage_per_year == pytest.approx(0.004871173509462945, rel=1e-9)


def test_catalog_response_grid_golden(monkeypatch):
    from digitalmodel.hydrodynamics.hull_library.catalog import HullCatalog, SeaStateDefinition

    amplitudes = np.full((20, 3, 6), 0.5)
    amplitudes[:, :, 2] = 1.0
    rao = RAOData(frequencies=np.linspace(0.1, 2.0, 20), directions=np.array([0, 90, 180]),
                  amplitudes=amplitudes, phases=np.zeros_like(amplitudes), vessel_name="synthetic")
    catalog = HullCatalog()
    monkeypatch.setattr(catalog, "get_hull", lambda _: None)
    sea = SeaStateDefinition(significant_height=3.0, peak_period=6.0)
    # On the 8 rad/s response grid (#4094, PRO-93), 5.7 % of the wave m0 lies above
    # the RAO's 2 rad/s, so the default 5 % coverage limit refuses this case. The
    # legacy 2.0 rad/s grid renormalised that energy into the band (heave Hs/2 = 1.5).
    with pytest.raises(ValueError, match="5.7% of the wave-spectrum m0 uncovered"):
        catalog.compute_motions("synthetic", sea, rao)
    motion = catalog.compute_motions("synthetic", sea, rao, max_uncovered_m0_fraction=0.06)
    acceleration = catalog.compute_accelerations(
        "synthetic", sea, rao, (100, 0, 10), (50, 0, 5), max_uncovered_m0_fraction=0.06)
    # 2*sqrt(m0 over 0.1-2.0 rad/s) by a plain trapezoid of S on the grid is 1.45540;
    # the RAO's linear ramp at 0.1 rad/s gives the small difference.
    assert motion.significant_values["heave_sig"] == pytest.approx(1.4562647081370645, rel=1e-9)
    assert motion.significant_values["heave_sig"] == pytest.approx(1.45540, rel=1e-3)
    assert acceleration["vertical"] == pytest.approx(54.83246308541055, rel=1e-9)


def test_inverse_moment_accepts_integer_frequency_grids():
    ws = WaveSpectra()
    w, S = np.array([1, 2, 3]), np.array([0.5, 1.0, 0.25])
    assert ws.spectral_moment(w, S, n=0) == pytest.approx(1.375)
    assert ws.spectral_moment(w, S, n=-1) == pytest.approx(
        ws.spectral_moment(w.astype(float), S, n=-1))
    assert np.isfinite(ws.spectrum_statistics(w, S)["m0"])


def test_calm_sea_power_is_zero_with_a_zero_frequency_bin():
    ws = WaveSpectra()
    assert ws.wave_power(np.array([0.0, 1.0, 2.0]), np.zeros(3)) == 0.0


def test_inverse_moment_rejects_energy_at_zero_frequency():
    ws = WaveSpectra()
    w = np.array([0.0, 1.0, 2.0])
    assert ws.spectral_moment(w, np.array([0.0, 1.0, 0.0]), n=-1) == pytest.approx(1.0)
    with pytest.raises(ValueError):
        ws.spectral_moment(w, np.array([1.0, 1.0, 0.0]), n=-1)
    stats = ws.spectrum_statistics(w, np.array([1.0, 2.0, 0.0]))  # peak away from 0
    assert np.isnan(stats["m_minus1"]) and np.isnan(stats["Te_s"])
    assert np.isfinite(stats["m0"]) and np.isfinite(stats["Hs_m"])


def test_masked_bins_stay_out_of_moments_and_power():
    ws = WaveSpectra()
    w = np.array([1.0, 2.0, 3.0, 4.0])
    results = []
    for hidden in (9999.0, -5.0, 0.0):
        S = np.ma.array([1.0, hidden, 1.0, 1.0], mask=[0, 1, 0, 0])
        results.append((ws.spectral_moment(w, S, n=0), ws.spectral_moment(w, S, n=1),
                        ws.spectral_moment(w, S, n=-1), ws.wave_power(w, S)))
    for other in results[1:]:
        assert other == pytest.approx(results[0])
    m0, m1, m_minus1, _ = results[0]
    assert (m0, m1, m_minus1) == pytest.approx((1.0, 3.5, 0.5 / 3 + 0.5 / 4))


def test_rao_grid_check_uses_the_configured_estimator():
    """A constant 18 MPa/m RAO keeps the omega**-5 tail (#4094, PRO-93).

    Doubling the 8 rad/s grid moves Dirlik damage by more than 1 % (m4 grows
    with the cutoff), but narrow-band damage, which uses m0 and m2 only, by
    less than 1 %. The check must follow the method the report uses.
    """
    from digitalmodel.rao_spectral_fatigue.workflow import _grid_doubling_change

    args = ([0.0, 0.1, 0.2, 0.4], [18.0] * 4,
            {"type": "jonswap", "Hs": 3.5, "Tp": 10.0, "gamma": 3.3}, "constant", 3.0)
    assert _grid_doubling_change(*args, method="dirlik") > 0.01
    assert _grid_doubling_change(*args, method="narrow_band") < 0.01
