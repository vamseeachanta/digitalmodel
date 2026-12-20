"""Tests for spectral_fatigue — frequency-domain fatigue methods."""

import math
import numpy as np
import pytest

from digitalmodel.fatigue.spectral_fatigue import (
    SpectralMoments,
    compute_spectral_moments,
    narrow_band_damage,
    wirsching_light_damage,
    dirlik_damage,
    benasciutti_tovo_damage,
)


def _narrow_band_psd_moments():
    """Create spectral moments for a narrow-band process (ε ≈ 0)."""
    # Single-peak PSD approximation: all energy at one frequency
    return SpectralMoments(m0=100.0, m1=1000.0, m2=10000.0, m4=1000000.0)


def _wide_band_psd_moments():
    """Create spectral moments for a wide-band process (ε > 0.5)."""
    return SpectralMoments(m0=100.0, m1=500.0, m2=5000.0, m4=2000000.0)


class TestSpectralMoments:
    """Test spectral moment properties."""

    def test_rms_from_m0(self):
        """RMS = √m0."""
        m = SpectralMoments(m0=400.0, m1=0.0, m2=100.0, m4=10000.0)
        assert abs(m.rms - 20.0) < 0.01

    def test_narrow_band_epsilon_near_zero(self):
        """For narrow-band PSD, bandwidth parameter ε ≈ 0."""
        m = _narrow_band_psd_moments()
        assert m.bandwidth_parameter < 0.1

    def test_compute_from_psd_array(self):
        """Compute moments from a simple PSD array."""
        f = np.linspace(0.01, 1.0, 1000)
        # Single peak PSD at f=0.2 Hz
        psd = 100.0 * np.exp(-((f - 0.2) ** 2) / (2 * 0.01 ** 2))
        m = compute_spectral_moments(f, psd)
        assert m.m0 > 0
        assert m.m2 > 0
        assert m.m4 > 0


class TestNarrowBandDamage:
    """Test narrow-band fatigue damage."""

    def test_damage_rate_positive(self):
        """Damage rate must be positive for non-zero stress."""
        m = _narrow_band_psd_moments()
        result = narrow_band_damage(m, sn_slope=3.0, sn_intercept=12.164)
        assert result.damage_rate > 0

    def test_damage_increases_with_stress(self):
        """Higher m0 → higher damage."""
        m_low = SpectralMoments(m0=50.0, m1=500.0, m2=5000.0, m4=500000.0)
        m_high = SpectralMoments(m0=200.0, m1=2000.0, m2=20000.0, m4=2000000.0)
        d_low = narrow_band_damage(m_low, 3.0, 12.164)
        d_high = narrow_band_damage(m_high, 3.0, 12.164)
        assert d_high.damage_rate > d_low.damage_rate

    def test_equivalent_stress_range_positive(self):
        m = _narrow_band_psd_moments()
        result = narrow_band_damage(m, 3.0, 12.164)
        assert result.equivalent_stress_range > 0


class TestWirschingLight:
    """Test Wirsching-Light correction."""

    def test_wl_less_than_narrowband_for_wideband(self):
        """WL correction factor < 1 for wide-band → less damage than NB."""
        m = _wide_band_psd_moments()
        nb = narrow_band_damage(m, 3.0, 12.164)
        wl = wirsching_light_damage(m, 3.0, 12.164)
        assert wl.damage_rate <= nb.damage_rate

    def test_wl_close_to_nb_for_narrowband(self):
        """For narrow-band, WL ≈ NB."""
        m = _narrow_band_psd_moments()
        nb = narrow_band_damage(m, 3.0, 12.164)
        wl = wirsching_light_damage(m, 3.0, 12.164)
        ratio = wl.damage_rate / nb.damage_rate
        assert 0.85 < ratio <= 1.0

    def test_method_string_contains_lambda(self):
        m = _wide_band_psd_moments()
        result = wirsching_light_damage(m, 3.0, 12.164)
        assert "lambda" in result.method.lower()


class TestDirlik:
    """Test Dirlik method."""

    def test_dirlik_damage_positive(self):
        m = _wide_band_psd_moments()
        result = dirlik_damage(m, 3.0, 12.164)
        assert result.damage_rate > 0
        assert result.method == "Dirlik (1985)"

    def test_dirlik_between_nb_and_wl(self):
        """On the Metals 11 (2021) 1333 Table 1 rectangle (c=5), slope 3, A=1.

        Hand values (#4275 item 42); this ordering holds for this case only:
        - Dirlik Eqs. (8)-(9): 4.3274607691640465 per second, the independent
          constant in tests/fatigue/test_benasciutti_tovo.py:33-37.
        - Narrow band Eq. (5): (2*sqrt(2))**3*Gamma(2.5)/(2*pi) = 4.787307364817.
        - Wirsching-Light with the module's a(m)=0.926-0.033m, b(m)=1.587m-2.323:
          eps=0.562497530068, lambda=0.827+0.173*(1-eps)**2.438=0.850054546541,
          damage 4.069472391154 per second.
        """
        m = SpectralMoments(
            m0=1.0, m1=3 * math.sqrt(3 / 31), m2=1.0, m4=(781 / 5) * (3 / 31) ** 2,
        )
        nb = narrow_band_damage(m, 3.0, 0.0)
        wl = wirsching_light_damage(m, 3.0, 0.0)
        dk = dirlik_damage(m, 3.0, 0.0)
        assert nb.damage_rate == pytest.approx(4.787307364817194, rel=1e-12)
        assert wl.damage_rate == pytest.approx(4.0694723911537665, rel=1e-12)
        assert dk.damage_rate == pytest.approx(4.3274607691640465, rel=1e-9)
        assert wl.damage_rate < dk.damage_rate < nb.damage_rate

    def test_dirlik_damage_per_year(self):
        m = _narrow_band_psd_moments()
        result = dirlik_damage(m, 3.0, 12.164, duration=1.0)
        assert result.damage_per_year > result.damage_rate


class TestBenasciuttiTovo:
    """Test Benasciutti-Tovo method."""

    def test_bt_damage_positive(self):
        m = _wide_band_psd_moments()
        result = benasciutti_tovo_damage(m, 3.0, 12.164)
        assert result.damage_rate > 0

    def test_bt_method_string(self):
        m = _wide_band_psd_moments()
        result = benasciutti_tovo_damage(m, 3.0, 12.164)
        assert "Benasciutti" in result.method

    def test_bt_positive_damage(self):
        """BT should produce positive damage for wide-band process."""
        m = _wide_band_psd_moments()
        bt = benasciutti_tovo_damage(m, 3.0, 12.164)
        assert bt.damage_rate > 0
        assert bt.equivalent_stress_range > 0


class TestSF4275Regressions:
    """Independent equations already transcribed in test_benasciutti_tovo.py."""

    @staticmethod
    def rectangular_moments(variance=1.0):
        # test_benasciutti_tovo.py:21-29: integrate a rectangle, then rescale.
        return SpectralMoments(
            m0=variance, m1=variance * 3 * math.sqrt(3 / 31), m2=variance,
            m4=variance * (781 / 5) * (3 / 31) ** 2,
        )

    def test_psd_helper_returns_angular_moments(self):
        # m_j = integral (2*pi*f)**j S_f df; the triangular samples have
        # unit trapezoidal area concentrated at f=1 Hz, so m_j=(2*pi)**j.
        moments = compute_spectral_moments([0, 1, 2], [0, 1, 0])
        for order in (0, 1, 2, 4):
            assert getattr(moments, f"m{order}") == pytest.approx((2 * math.pi)**order)

    @pytest.mark.parametrize("rate", ["nu_0", "nu_p"])
    def test_one_hz_line_rates(self, rate):
        moments = compute_spectral_moments([0, 1, 2], [0, 1, 0])
        assert getattr(moments, rate) == pytest.approx(1.0)

    @pytest.mark.parametrize("slope, expected", [
        (3, 4.3274607691640465),
        (5, 84.04310693166342),
        (7, 2331.7809483219658),
    ])
    def test_dirlik_rectangular_benchmark(self, slope, expected):
        # Eq. (8), (9) hand substitutions: test_benasciutti_tovo.py:32-53.
        moments = self.rectangular_moments()
        assert moments.irregularity_factor == pytest.approx(0.8267989650858009)
        result = dirlik_damage(moments, slope, 0)
        assert result.damage_rate == pytest.approx(expected, rel=1e-12)
        assert result.equivalent_stress_range == round(
            (expected / moments.nu_p)**(1 / slope), 3,
        )

    @pytest.mark.parametrize("slope", [3, 5, 7])
    @pytest.mark.parametrize("variance, omega", [(1, 1), (0.01, 14.9)])
    def test_dirlik_spectral_line_limit(self, slope, variance, omega):
        # m_j=variance*omega**j; the mixture tends to the Rayleigh law.
        moments = SpectralMoments(**{
            f"m{j}": variance * omega**j for j in (0, 1, 2, 4)
        })
        result = dirlik_damage(moments, slope, 0)
        expected = narrow_band_damage(moments, slope, 0)
        assert result.method == "Dirlik (1985)"
        assert result.damage_rate == pytest.approx(expected.damage_rate, rel=1e-12)
        assert result.equivalent_stress_range == expected.equivalent_stress_range

    @pytest.mark.parametrize("slope", [3, 5])
    def test_dirlik_zero_exponential_weight(self, slope):
        # Unit variance at omega=1 plus variance 3 at omega=0 gives these
        # moments. Eq. (8): alpha2=1/2, xm=1/4, D1=0, R=1/2, D2=1, D3=0.
        # Since D3=1-D1-D2 and D2*(1-R)=1-alpha2-D1+D1**2,
        # Q=1.25*(alpha2-D3-D2*R)/D1 simplifies to 1.25*D1.
        # Eq. (9) then gives the unit-variance Rayleigh moment at nu_p=1/(2*pi).
        moments = SpectralMoments(m0=4, m1=1, m2=1, m4=1)
        expected = (2 * math.sqrt(2))**slope * math.gamma(1 + slope / 2) / (2 * math.pi)
        result = dirlik_damage(moments, slope, 0)
        assert result.damage_rate == pytest.approx(expected, rel=1e-12)

    def test_dirlik_roundoff_negative_weight_fractional_slope(self):
        # Eq. (8): m0=2, alpha2=1/sqrt(2), xm=1/2, D1=0,
        # R=1/sqrt(2), D2=1, D3=0. Eq. (9) reduces to the
        # unit-variance Rayleigh range moment at a peak rate of 1 Hz.
        moments = compute_spectral_moments([0, 1, 2], [2, 1, 0])
        slope = 3.5
        expected = (2 * math.sqrt(2))**slope * math.gamma(1 + slope / 2)
        result = dirlik_damage(moments, slope, 0)
        assert math.isfinite(result.damage_rate)
        assert result.damage_rate == pytest.approx(expected, rel=1e-12)
        assert result.equivalent_stress_range == round(expected**(1 / slope), 3)

    def test_dirlik_negative_weight_beyond_roundoff_is_rejected(self):
        # Eq. (8): alpha2=1/sqrt(2), xm=0.45, D1=-1/15.
        # These inconsistent moments must not reach a fractional power of Q.
        moments = SpectralMoments(m0=2, m1=0.9, m2=1, m4=1)
        with pytest.raises(ValueError, match="Dirlik D1.*negative.*roundoff"):
            dirlik_damage(moments, 3.5, 0)

    def test_dirlik_near_line_rounded_unit_r_matches_rayleigh(self):
        # The review input falls outside the alpha2=xm=1 guard, but the
        # Eq. (8) R ratio rounds to unity and makes D2 singular.
        moments = compute_spectral_moments([0.1, 0.2, 0.3], [1e-14, 1, 0])
        result = dirlik_damage(moments, 3, 0)
        expected = narrow_band_damage(moments, 3, 0)
        assert result.method == "Dirlik (1985)"
        assert result.damage_rate == pytest.approx(expected.damage_rate, rel=1e-12)
        assert result.equivalent_stress_range == expected.equivalent_stress_range

    @pytest.mark.parametrize("psd_epsilon", [
        1e-14, 2e-14, 3e-14, 1e-13, 1e-12, 1e-11, 1e-10,
        1e-9, 1e-8, 1e-7, 1e-6,
    ])
    def test_dirlik_near_line_continuity(self, psd_epsilon):
        moments = compute_spectral_moments(
            [0.1, 0.2, 0.3], [psd_epsilon, 1, 0],
        )
        result = dirlik_damage(moments, 3, 0)
        expected = narrow_band_damage(moments, 3, 0)
        ratio = result.damage_rate / expected.damage_rate
        assert math.isfinite(ratio)
        # Perturbations of at most 1e-6 in the PSD must converge to the
        # same Rayleigh limit on both sides of the roundoff guard.
        assert abs(ratio - 1) <= max(psd_epsilon, 1e-12)

    @pytest.mark.parametrize("method", [narrow_band_damage, wirsching_light_damage])
    @pytest.mark.parametrize("variance", [1.0, 1e-4])
    def test_equivalent_range_at_reported_peak_rate(self, method, variance):
        # Eq. (4), N(range)=A/range**m, is already used by BT2:
        # S_eq=(A*D/nu_p)**(1/m). Small variance detects intermediate rounding.
        moments = self.rectangular_moments(variance)
        slope, log_intercept = 3, 2
        result = method(moments, slope, log_intercept)
        expected = (10**log_intercept * result.damage_rate / result.peak_rate)**(1 / slope)
        assert result.equivalent_stress_range == round(expected, 3)
        if variance == 1:
            assert result.equivalent_stress_range == (
                2.919 if method is narrow_band_damage else 2.765
            )

    @pytest.mark.parametrize("method", [
        "narrow_band", "wirsching_light", "dirlik", "benasciutti_tovo",
    ])
    def test_workflow_one_hz_line_uses_physical_rate(self, method, tmp_path):
        import csv

        from digitalmodel.spectral_fatigue.workflow import router

        cfg = {"spectral_fatigue": {
            "design_life_years": 20, "dff": 3, "method": method,
            "sn_curve": {"slope": 3, "log_intercept": 12},
            "output_dir": str(tmp_path),
            "locations": [{"id": "unit-line", "sea_states": [{
                "occurrence_fraction": 1,
                "frequency_Hz": [0, 1, 2],
                "stress_psd_MPa2_Hz": [0, 1, 0],
            }]}],
        }}
        result = router(cfg)["spectral_fatigue"]
        # At 1 Hz all methods tend to the Rayleigh equation in
        # narrow_band_damage: D=nu0*(2*sqrt(2*m0))**m*Gamma(1+m/2)/A.
        expected = (2 * math.sqrt(2))**3 * math.gamma(2.5) / 10**12
        expected_annual = expected * 365.25 * 24 * 3600
        location = result["locations"][0]
        assert location["annual_damage"] == pytest.approx(expected_annual)
        assert location["fatigue_life_years"] == pytest.approx(1 / expected_annual)
        with open(result["results_csv"], newline="", encoding="utf-8") as stream:
            row = next(csv.DictReader(stream))
        assert float(row["peak_rate_Hz"]) == pytest.approx(1.0)


class TestDirlikInputs5043:
    """Input checks of dirlik_damage (issue #5043)."""

    MOMENTS = {"m0": 100.0, "m1": 60.0, "m2": 40.0, "m4": 20.0}

    def test_pinned_value(self):
        # Values stated in issue #5043 for main at cec5c1d9.
        # Bandwidth by hand: sqrt(1 - 40**2/(100*20)) = sqrt(0.2).
        result = dirlik_damage(
            SpectralMoments(**self.MOMENTS), 3.0, 12.164, duration=3600.0,
        )
        assert result.damage_rate == pytest.approx(1.890438e-09, rel=1e-6)
        assert result.equivalent_stress_range == pytest.approx(29.046, abs=1e-3)
        assert result.bandwidth_parameter == pytest.approx(math.sqrt(0.2), rel=1e-12)

    def test_duration_does_not_change_the_rate(self):
        moments = SpectralMoments(**self.MOMENTS)
        assert dirlik_damage(moments, 3.0, 12.164, 1.0) == dirlik_damage(
            moments, 3.0, 12.164, 3600.0,
        )

    @pytest.mark.parametrize(
        "intercept", [1e12, 30.001, math.inf, -math.inf, math.nan],
    )
    def test_intercept_outside_log10_range_is_rejected(self, intercept):
        with pytest.raises(ValueError, match=r"log10\(a\)"):
            dirlik_damage(SpectralMoments(**self.MOMENTS), 3.0, intercept)

    def test_intercept_limit_is_inclusive(self):
        assert dirlik_damage(
            SpectralMoments(**self.MOMENTS), 3.0, 30.0,
        ).damage_rate > 0

    @pytest.mark.parametrize("name", ["m0", "m1", "m2", "m4"])
    @pytest.mark.parametrize("value", [-1.0, 0.0, math.inf, math.nan])
    def test_moment_must_be_finite_and_positive(self, name, value):
        moments = SpectralMoments(**{**self.MOMENTS, name: value})
        with pytest.raises(ValueError, match="finite and positive"):
            dirlik_damage(moments, 3.0, 12.164)

    @pytest.mark.parametrize("change, message", [
        ({"m1": 64.0}, r"m1\*\*2 exceeds m0\*m2"),  # 4096 > 4000
        ({"m4": 15.0}, r"m2\*\*2 exceeds m0\*m4"),  # 1600 > 1500
    ])
    def test_inconsistent_moments_are_rejected(self, change, message):
        moments = SpectralMoments(**{**self.MOMENTS, **change})
        with pytest.raises(ValueError, match=message):
            dirlik_damage(moments, 3.0, 12.164)
