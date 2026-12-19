"""Tests for orcawave.wave_spectrum module."""

import math

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.orcawave.wave_spectrum import (
    SpectralMoments,
    SpectrumParameters,
    bretschneider,
    compute_spectral_moments,
    generate_spectrum,
    issc_spectrum,
    jonswap,
    ochi_hubble,
    pierson_moskowitz,
    spectral_periods,
    heuristic_two_peak,
)

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


@pytest.mark.parametrize(
    ("spectrum", "parameters"),
    [
        (pierson_moskowitz, (4, 2 * math.pi)),
        (bretschneider, (4, 2 * math.pi)),
        (jonswap, (4, 2 * math.pi)),
        (issc_spectrum, (4, 2 * math.pi)),
        (ochi_hubble, (4, 2 * math.pi, 1, 2, math.pi, 1)),
        (heuristic_two_peak, (4, 2 * math.pi)),
    ],
)
def test_integer_grid_preserves_density(spectrum, parameters):
    omega = np.array([0, 1, 2])
    expected = spectrum(omega.astype(float), *parameters)
    actual = spectrum(omega, *parameters)
    assert np.issubdtype(actual.dtype, np.floating)
    np.testing.assert_allclose(actual, expected, rtol=1e-12, atol=0)


@pytest.mark.parametrize(
    ("spectrum", "parameters"),
    [
        (pierson_moskowitz, (4, 2 * math.pi)),
        (issc_spectrum, (4, 2 * math.pi)),
        (ochi_hubble, (4, 2 * math.pi, 1, 2, math.pi, 1)),
    ],
)
def test_masked_grid_excludes_density_bin(spectrum, parameters):
    omega = np.ma.array([0.5, 1.0, 2.0], mask=[False, True, False])
    density = spectrum(omega, *parameters)
    np.testing.assert_array_equal(np.ma.getmaskarray(density), omega.mask)
    np.testing.assert_allclose(
        density.compressed(), spectrum(omega.compressed(), *parameters)
    )


class TestPiersonMoskowitz:
    """Test Pierson-Moskowitz spectrum."""

    def test_hs_preservation(self):
        omega = np.linspace(0.05, 3.0, 500)
        s = pierson_moskowitz(omega, hs=3.0, tp=10.0)
        m0 = _trapezoid(s, omega)
        hs_computed = 4.0 * np.sqrt(m0)
        np.testing.assert_allclose(hs_computed, 3.0, rtol=0.05)

    def test_spectrum_positive(self):
        omega = np.linspace(0.1, 2.0, 100)
        s = pierson_moskowitz(omega, hs=2.0, tp=8.0)
        assert np.all(s >= 0)

    def test_peak_near_tp(self):
        omega = np.linspace(0.1, 3.0, 500)
        s = pierson_moskowitz(omega, hs=2.0, tp=10.0)
        peak_idx = np.argmax(s)
        tp_computed = 2.0 * np.pi / omega[peak_idx]
        np.testing.assert_allclose(tp_computed, 10.0, rtol=0.15)


class TestJONSWAP:
    """Test JONSWAP spectrum."""

    def test_hs_preservation(self):
        omega = np.linspace(0.05, 3.0, 500)
        s = jonswap(omega, hs=4.0, tp=12.0, gamma=3.3)
        m0 = _trapezoid(s, omega)
        hs_computed = 4.0 * np.sqrt(m0)
        np.testing.assert_allclose(hs_computed, 4.0, rtol=0.05)

    def test_gamma_effect(self):
        omega = np.linspace(0.05, 3.0, 500)
        s1 = jonswap(omega, hs=3.0, tp=10.0, gamma=1.0)
        s3 = jonswap(omega, hs=3.0, tp=10.0, gamma=5.0)
        # Higher gamma = narrower peak = higher peak value
        assert np.max(s3) > np.max(s1)

    def test_gamma_1_similar_to_pm(self):
        omega = np.linspace(0.05, 3.0, 500)
        s_j = jonswap(omega, hs=3.0, tp=10.0, gamma=1.0)
        s_pm = pierson_moskowitz(omega, hs=3.0, tp=10.0)
        # With gamma=1 and renormalization, shapes should be similar
        m0_j = _trapezoid(s_j, omega)
        m0_pm = _trapezoid(s_pm, omega)
        np.testing.assert_allclose(m0_j, m0_pm, rtol=0.1)


class TestOtherSpectra:
    """Test Bretschneider, ISSC, and Torsethaugen."""

    def test_bretschneider_same_as_pm(self):
        omega = np.linspace(0.1, 3.0, 200)
        s_bs = bretschneider(omega, hs=2.5, tp=9.0)
        s_pm = pierson_moskowitz(omega, hs=2.5, tp=9.0)
        np.testing.assert_allclose(s_bs, s_pm, atol=1e-10)

    def test_issc_positive(self):
        omega = np.linspace(0.1, 3.0, 200)
        s = issc_spectrum(omega, hs=3.0, tz=7.0)
        assert np.all(s >= 0)
        m0 = _trapezoid(s, omega)
        assert m0 > 0

    @pytest.mark.parametrize("tp", [8.0, 16.0])
    def test_heuristic_two_peak_independent_ordinates(self, tp):
        # Scalar equations and adaptive quadrature do not call spectrum helpers.
        hs = 4.0
        threshold = 6.6 * hs ** (1 / 3)
        components = (
            [(hs, tp, 3.3), (hs / 10, threshold, 1.0)]
            if tp <= threshold
            else [(hs / 10, threshold, 3.3), (hs, tp, 1.0)]
        )

        def density(w):
            result = 0.0
            for height, period, gamma in components:
                peak = 2 * math.pi / period
                sigma = 0.07 if w <= peak else 0.09
                enhancement = gamma ** math.exp(
                    -0.5 * ((w - peak) / (sigma * peak)) ** 2
                )
                result += (
                    (1 - 0.287 * math.log(gamma)) * 5 / 16 * height**2
                    * peak**4 / w**5 * math.exp(-1.25 * (peak / w)**4)
                    * enhancement
                )
            return result

        omega = np.linspace(0.05, 3.0, 20000)
        variance, error = quad(
            density,
            omega[0],
            omega[-1],
            points=[2 * math.pi / period for _, period, _ in components],
            epsabs=1e-10,
        )
        assert error < 1e-8
        actual = heuristic_two_peak(omega, hs=hs, tp=tp)
        indices = np.searchsorted(omega, [0.3, 0.4, 0.5, 0.6, 0.8, 1.0, 1.5])
        expected = [density(omega[i]) * (hs**2 / 16) / variance for i in indices]
        np.testing.assert_allclose(actual[indices], expected, rtol=1e-6)


class TestSpectralMoments:
    """Test spectral moment computation."""

    @pytest.mark.parametrize("scale", [1e-16, 1e-200, 1e200])
    @pytest.mark.parametrize("frequencies", [(1,), (1, 2)])
    def test_periods_and_bandwidth_ignore_energy_scale(self, scale, frequencies):
        # Equal energy at each specified angular frequency.
        moments = SpectralMoments(**{
            f"m{n}": scale * sum(w**n for w in frequencies)
            for n in range(5)
        })
        periods = spectral_periods(moments)
        if len(frequencies) == 1:
            expected = (2 * math.pi, 2 * math.pi, 0.0)
        else:
            # Unit weights at 1 and 2 rad/s give m0, m1, m2, m4 = 2, 3, 5, 17.
            expected = (
                2 * math.pi * math.sqrt(2 / 5),
                4 * math.pi / 3,
                math.sqrt(9 / 34),
            )
        np.testing.assert_allclose(
            [periods["Tz"], periods["T01"], periods["epsilon"]], expected,
            rtol=1e-12, atol=0,
        )

    def test_bandwidth_allows_roundoff_at_line_limit(self):
        moments = SpectralMoments(m0=1, m1=1, m2=np.nextafter(1.0, 2.0), m3=1, m4=1)
        assert spectral_periods(moments)["epsilon"] == 0

    def test_float32_spectral_line_periods(self):
        omega = np.array([0.1, 0.2, 0.3], dtype=np.float32)
        density = np.array([0, 1, 0], dtype=np.float32)
        periods = spectral_periods(compute_spectral_moments(omega, density))
        line_period = 2 * math.pi / float(omega[1])
        np.testing.assert_allclose(
            [periods["Tz"], periods["T01"]], line_period, rtol=1e-14
        )
        assert 0 <= periods["epsilon"] <= 2 * np.sqrt(np.finfo(float).eps)

    def test_bandwidth_rejects_inconsistent_moments(self):
        moments = SpectralMoments(m0=1, m1=1, m2=2, m3=1, m4=1)
        with pytest.raises(ValueError, match="m2 squared"):
            spectral_periods(moments)

    def test_moments_pm(self):
        omega = np.linspace(0.05, 3.0, 500)
        s = pierson_moskowitz(omega, hs=3.0, tp=10.0)
        moments = compute_spectral_moments(omega, s)
        # m0 ~ Hs^2/16
        np.testing.assert_allclose(moments.m0, 3.0**2 / 16.0, rtol=0.05)
        # All moments should be positive
        assert moments.m0 > 0
        assert moments.m1 > 0
        assert moments.m2 > 0

    def test_spectral_periods(self):
        omega = np.linspace(0.05, 3.0, 500)
        s = pierson_moskowitz(omega, hs=3.0, tp=10.0)
        moments = compute_spectral_moments(omega, s)
        periods = spectral_periods(moments)
        assert "Tz" in periods
        assert "T01" in periods
        # Tz should be reasonable (< Tp typically)
        assert 5.0 < periods["Tz"] < 15.0


class TestGenerateSpectrum:
    """Test high-level generate_spectrum function."""

    def test_jonswap_generation(self):
        params = SpectrumParameters(spectrum_type="JONSWAP", hs=3.0, tp=10.0)
        result = generate_spectrum(params)
        np.testing.assert_allclose(result.hs_computed, 3.0, rtol=0.1)
        assert len(result.frequencies) == 200

    def test_pm_generation(self):
        params = SpectrumParameters(spectrum_type="PM", hs=2.0, tp=8.0)
        result = generate_spectrum(params)
        assert result.hs_computed > 0
        assert result.tz > 0

    def test_unknown_type_raises(self):
        params = SpectrumParameters(spectrum_type="INVALID", hs=1.0, tp=5.0)
        with pytest.raises(ValueError, match="Unknown spectrum type"):
            generate_spectrum(params)


class TestJonswapWorkedCase5055:
    """Worked case and input contract for the MCP candidate in #5055.

    Spectrum: DNV-RP-C205 Sec. 3.5.5 JONSWAP with the analytic normaliser
    A_gamma = 1 - 0.287 ln(gamma) and sigma 0.07 / 0.09 (as implemented in
    ``jonswap``). Moments are trapezoidal on the stated grid. The m1..m4 and
    period values are regression pins at main, checked against the moment
    definitions Tz = 2 pi sqrt(m0/m2) and T01 = 2 pi m0/m1; only m0 and Hm0
    are quoted in the issue.
    """

    OMEGA = np.linspace(0.05, 4.0, 4000)

    def _moments(self):
        s = jonswap(self.OMEGA, hs=4.0, tp=10.0, gamma=3.3)
        return compute_spectral_moments(self.OMEGA, s)

    def test_worked_case_m0_and_hm0(self):
        m = self._moments()
        hm0 = 4.0 * math.sqrt(m.m0)
        assert m.m0 == pytest.approx(1.0019, abs=5e-5)
        assert hm0 == pytest.approx(4.004, abs=5e-4)
        # Issue criterion: Hm0 within 0.1 % of the input Hs.
        assert abs(hm0 - 4.0) / 4.0 < 1e-3

    def test_worked_case_higher_moments_and_periods(self):
        m = self._moments()
        assert m.m1 == pytest.approx(0.75224, rel=1e-4)
        assert m.m2 == pytest.approx(0.63881, rel=1e-4)
        assert m.m4 == pytest.approx(0.90406, rel=1e-4)
        periods = spectral_periods(m)
        assert periods["Tz"] == pytest.approx(2 * math.pi * math.sqrt(m.m0 / m.m2))
        assert periods["T01"] == pytest.approx(2 * math.pi * m.m0 / m.m1)
        assert periods["Tz"] == pytest.approx(7.8688, abs=5e-4)
        assert periods["T01"] == pytest.approx(8.3687, abs=5e-4)

    @pytest.mark.parametrize(
        ("kwargs", "name"),
        [
            ({"hs": 0.0}, "hs"),
            ({"hs": -1.0}, "hs"),
            ({"hs": float("nan")}, "hs"),
            ({"hs": float("inf")}, "hs"),
            ({"tp": 0.0}, "tp"),
            ({"tp": -10.0}, "tp"),
            ({"tp": float("nan")}, "tp"),
            ({"gamma": 0.0}, "gamma"),
            ({"gamma": float("nan")}, "gamma"),
            ({"gamma": 40.0}, "gamma"),
        ],
    )
    def test_out_of_range_scalar_names_input(self, kwargs, name):
        args = {"hs": 4.0, "tp": 10.0, "gamma": 3.3, **kwargs}
        with pytest.raises(ValueError, match=name):
            jonswap(self.OMEGA, **args)

    @pytest.mark.parametrize(
        "omega",
        [
            np.array([-0.1, 0.5, 1.0]),
            np.array([0.5, np.nan, 1.0]),
            np.array([0.5, np.inf]),
        ],
    )
    def test_out_of_range_frequency_names_omega(self, omega):
        with pytest.raises(ValueError, match="omega"):
            jonswap(omega, hs=4.0, tp=10.0)

    def test_zero_frequency_still_returns_zero_density(self):
        s = jonswap(np.array([0.0, 0.6]), hs=4.0, tp=10.0)
        assert s[0] == 0.0 and s[1] > 0.0

    def test_signature_is_stable(self):
        import inspect

        params = list(inspect.signature(jonswap).parameters.values())
        assert [p.name for p in params] == ["omega", "hs", "tp", "gamma"]
        assert params[3].default == 3.3
