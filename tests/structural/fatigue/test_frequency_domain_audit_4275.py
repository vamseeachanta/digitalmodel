"""Structural spectral methods against the rectangular PSD in Metals 11 (2021), 1333."""

import math

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.structural.fatigue.frequency_domain import (
    DirlikMethod,
    NarrowBandMethod,
    SingleMomentMethod,
    SpectralMoments,
    TovoBenasciuttiMethod,
    _equivalent_range,
    compare_frequency_methods,
)
from digitalmodel.structural.fatigue.sn_curves import BilinearSNCurve, PowerLawSNCurve


@pytest.fixture
def rectangle():
    # docs/domains/fatigue/benasciutti-tovo-correction.md, worked example.
    hz = np.linspace(1, 5, 16385) * math.sqrt(3 / 31) / (2 * math.pi)
    return hz, np.full_like(hz, 1 / (hz[-1] - hz[0]))


def power_law(**kwargs):
    return PowerLawSNCurve("synthetic", A=1, m=3, cutoff_cycles=math.inf, **kwargs)


PEAK_RATE = math.sqrt(7029 / 4805) / (2 * math.pi)
ZERO_RATE = 1 / (2 * math.pi)


def test_dirlik_integrated_damage(rectangle):
    # Independent Eq. (9) anchors in tests/fatigue/test_benasciutti_tovo.py:32-53.
    for slope, expected in [(3, 4.3274607691640465), (7, 2331.7809483219658)]:
        curve = PowerLawSNCurve("synthetic", A=1, m=slope, cutoff_cycles=math.inf)
        result = DirlikMethod().calculate_damage_rate(*rectangle, curve)
        assert result.damage_rate == pytest.approx(expected, rel=1e-7)
        assert result.expected_cycles_per_second == pytest.approx(PEAK_RATE, rel=1e-7)


def test_dirlik_density_has_unit_mass(rectangle):
    # With one allowable cycle at every range, D/nu_p is the integral of the PDF.
    class UnitLife:
        def get_allowable_cycles(self, stress_range):
            return 1.0

        def get_stress_range(self, cycles):
            return 1.0

    result = DirlikMethod().calculate_damage_rate(*rectangle, UnitLife())
    assert result.damage_rate / PEAK_RATE == pytest.approx(1, rel=1e-7)


def test_dirlik_fatigue_limit_tail(rectangle):
    # Integrate the three components of Eq. (9) in physical stress range.
    a1 = 3 * math.sqrt(3 / 31)
    a2 = ZERO_RATE / PEAK_RATE
    xm = a1 * a2
    d1 = 2 * (xm - a2**2) / (1 + a2**2)
    r = (a2 - xm - d1**2) / (1 - a2 - d1 + d1**2)
    d2 = (1 - a2 - d1 + d1**2) / (1 - r)
    d3 = 1 - d1 - d2
    q = 1.25 * (a2 - d3 - d2 * r) / d1

    def damage(stress):
        z = stress / 2
        pdf = (d1 / q * math.exp(-z / q)
               + d2 * z / r**2 * math.exp(-z**2 / (2 * r**2))
               + d3 * z * math.exp(-z**2 / 2)) / 2
        return pdf * stress**3

    expected = PEAK_RATE * quad(damage, 3, math.inf)[0]
    result = DirlikMethod().calculate_damage_rate(*rectangle, power_law(fatigue_limit=3))
    assert result.damage_rate == pytest.approx(expected, rel=1e-7)


def test_dirlik_roundoff_weight_above_fatigue_limit():
    hz = np.array([0, 1, 2]) / (2 * math.pi)
    psd = 2 * math.pi * np.array([48, 1, 0])
    # A negative damage rate can also warn during equivalent-range inversion.
    with np.errstate(invalid="ignore"):
        result = DirlikMethod().calculate_damage_rate(hz, psd, power_law(fatigue_limit=20))
    assert result.damage_rate > 0
    # The surviving Rayleigh tail gives 8**1.5 * Gamma(5/2, 50) / (2*pi).
    assert result.damage_rate == pytest.approx(2.530162967249509e-19, rel=1e-10, abs=0)
    assert math.isfinite(result.fatigue_life)
    assert result.parameters["D3"] == 0
    assert result.parameters["D2"] == 1


def test_dirlik_preserves_signed_weight_outside_roundoff(monkeypatch):
    # The two-sided numerical fixture (-1, 0, 1 rad/s) gives m0=4, m1=0, m2=m4=1.
    # Negative frequencies are rejected at input, and on one-sided grids D1 is
    # non-negative to roundoff, so the same moments are supplied directly:
    # lambda1 = 0, lambda2 = sqrt(m2/m0) = 0.5, alpha = m2/sqrt(m0*m4) = 0.5, q = 0.
    hz = np.array([-1, 0, 1]) / (2 * math.pi)
    psd = 2 * math.pi * np.array([1, 3, 1])
    curve = PowerLawSNCurve("synthetic", A=1, m=1, cutoff_cycles=math.inf)
    with pytest.raises(ValueError, match="frequency"):
        DirlikMethod().calculate_damage_rate(hz, psd, curve)
    moments = SpectralMoments(m0=4.0, m1=0.0, m2=1.0, m4=1.0, lambda1=0.0,
                              lambda2=0.5, nu=0.5, alpha=0.5, q=0.0)
    monkeypatch.setattr(DirlikMethod, "_calculate_spectral_moments",
                        lambda self, frequency, psd: moments)
    result = DirlikMethod().calculate_damage_rate(np.array([0.0, 1.0]), np.ones(2), curve)
    # The existing signed-weight behavior skips negative D1 and integrates D3.
    assert result.parameters["D1"] == pytest.approx(-0.4)
    assert result.parameters["D3"] == pytest.approx(-289 / 1800)
    assert sum(result.parameters[k] for k in ("D1", "D2", "D3")) == pytest.approx(1)
    assert result.damage_rate == pytest.approx(0.27128075067297414, rel=1e-12)


def test_narrow_band_rayleigh_damage(rectangle):
    result = NarrowBandMethod().calculate_damage_rate(*rectangle, power_law())
    assert result.damage_rate == pytest.approx(6 * math.sqrt(2 / math.pi), rel=1e-7)


@pytest.mark.parametrize("curve", [
    power_law(fatigue_limit=3),
    power_law(A2=4, m2=5, knee_cycles=1 / 8),
], ids=["limit", "knee"])
def test_narrow_band_integrates_curve(rectangle, curve):
    # Direct integration in physical range, splitting at the change in the S-N law.
    split = curve.knee_stress or curve.fatigue_limit

    def integrand(stress):
        density = stress / 4 * math.exp(-stress**2 / 8)  # unit variance
        return density / curve.get_allowable_cycles(stress)

    expected = ZERO_RATE * (quad(integrand, 0, split)[0] + quad(integrand, split, math.inf)[0])
    result = NarrowBandMethod().calculate_damage_rate(*rectangle, curve)
    assert result.damage_rate == pytest.approx(expected, rel=1e-7)


def test_bt2_weight_and_damage(rectangle):
    # Independent scalar substitution in tests/fatigue/test_benasciutti_tovo.py:60-70.
    result = TovoBenasciuttiMethod().calculate_damage_rate(*rectangle, power_law())
    assert result.parameters["weighting_factor"] == pytest.approx(0.6388789872844973, rel=1e-7)
    assert result.parameters["correction_factor"] == pytest.approx(0.8857400580055089, rel=1e-7)
    assert result.damage_rate == pytest.approx(4.240309903003382, rel=1e-7)
    assert result.expected_cycles_per_second == pytest.approx(PEAK_RATE, rel=1e-7)


def test_bt2_spectral_line():
    hz = np.array([0., 1., 2.])
    result = TovoBenasciuttiMethod().calculate_damage_rate(hz, [0, 1, 0], power_law())
    assert result.damage_rate == pytest.approx((2 * math.sqrt(2))**3 * math.gamma(2.5))


@pytest.mark.parametrize("method", [DirlikMethod, TovoBenasciuttiMethod], ids=["dirlik", "bt"])
def test_equivalent_range_reproduces_damage(rectangle, method):
    curve = PowerLawSNCurve("synthetic", A=7, m=3, cutoff_cycles=math.inf)
    result = method().calculate_damage_rate(*rectangle, curve)
    reconstructed = result.expected_cycles_per_second * result.equivalent_stress**3 / 7
    assert reconstructed == pytest.approx(result.damage_rate, rel=1e-12)


def test_bt_legacy_equivalent_range(rectangle):
    curve = PowerLawSNCurve("capped", A=7, m=3)
    result = TovoBenasciuttiMethod().calculate_damage_rate(*rectangle, curve)
    reconstructed = result.expected_cycles_per_second / curve.get_allowable_cycles(result.equivalent_stress)
    assert reconstructed == pytest.approx(result.damage_rate, rel=1e-12)


@pytest.mark.parametrize("method", [DirlikMethod, TovoBenasciuttiMethod], ids=["dirlik", "bt"])
def test_scaled_line_rayleigh_limit(method):
    # Both ratios can straddle one by roundoff for a single nonzero ordinate.
    freq, variance = 0.2, 0.003
    result = method().calculate_damage_rate(
        [0, freq, 2 * freq], [0, variance / freq, 0], power_law(),
    )
    expected = freq * (2 * math.sqrt(2 * variance))**3 * math.gamma(2.5)
    assert result.damage_rate == pytest.approx(expected, rel=1e-12)
    if method is DirlikMethod:
        assert result.parameters["D3"] == 1
    else:
        assert result.parameters["weighting_factor"] == 1


def test_bt_rejects_out_of_domain_slope(rectangle):
    curve = PowerLawSNCurve("synthetic", A=1, m=0.5, cutoff_cycles=math.inf)
    with pytest.raises(ValueError, match="slope"):
        TovoBenasciuttiMethod().calculate_damage_rate(*rectangle, curve)


def test_rice_irregularity(rectangle):
    moments = NarrowBandMethod().calculate_damage_rate(*rectangle, power_law()).spectral_moments
    assert moments.nu == pytest.approx(ZERO_RATE / PEAK_RATE, rel=1e-7)
    line = NarrowBandMethod().calculate_damage_rate([0, 1, 2], [0, 1, 0], power_law())
    assert line.spectral_moments.nu == pytest.approx(1)


def test_single_moment_public_result_and_comparison(rectangle):
    result = SingleMomentMethod().calculate_damage_rate(*rectangle, power_law())
    assert result.expected_cycles_per_second == pytest.approx(ZERO_RATE, rel=1e-7)
    table = compare_frequency_methods(*rectangle, power_law())
    assert set(table["method"]) == {"Narrow-band", "Dirlik", "Tovo-Benasciutti", "Single-Moment"}
    assert (table["damage_rate"] > 0).all()


def test_comparison_records_failed_method(rectangle):
    # Existing consumers expect successful rows only when the curve has a cycle cap.
    curve = PowerLawSNCurve("capped", A=1, m=3)
    table = compare_frequency_methods(*rectangle, curve)
    assert "Single-Moment" in table.attrs["errors"]
    assert set(table["method"]) | set(table.attrs["errors"]) == {
        "Narrow-band", "Dirlik", "Tovo-Benasciutti", "Single-Moment",
    }


def test_single_moment_rayleigh_expectation():
    # Unit variance and one upcrossing/s. Eq. (5) has one gamma factor.
    result = SingleMomentMethod().calculate_damage_rate([0, 1, 2], [0, 1, 0], power_law())
    expected = (2 * math.sqrt(2))**3 * math.gamma(2.5)
    assert result.damage_rate == pytest.approx(expected)
    assert result.equivalent_stress**3 == pytest.approx(expected)


def test_single_moment_formula_with_complete_moments(monkeypatch):
    # Isolate item 12 from the item 11 KeyError on the baseline.
    method = SingleMomentMethod()
    hz, psd = [0, 1, 2], [0, 1, 0]
    moments = method._calculate_spectral_moments(hz, psd)
    monkeypatch.setattr(method, "_calculate_spectral_moments", lambda *args, **kwargs: moments)
    result = method.calculate_damage_rate(hz, psd, power_law())
    assert result.damage_rate == pytest.approx((2 * math.sqrt(2))**3 * math.gamma(2.5))


def test_dirlik_unattainable_equivalent_range(rectangle):
    curve = power_law(fatigue_limit=10)
    result = DirlikMethod().calculate_damage_rate(*rectangle, curve)
    assert 0 < result.damage_rate / result.expected_cycles_per_second < 10**3
    # At or below the limit the reciprocal life is zero. Above it, it exceeds 10**3.
    assert math.isnan(result.equivalent_stress)


def test_bt_capped_equivalent_range_disposition(rectangle):
    hz, psd = rectangle
    curve = PowerLawSNCurve("capped", A=1e12, m=3)
    result = TovoBenasciuttiMethod().calculate_damage_rate(hz, psd * 4, curve)
    assert result.expected_cycles_per_second / result.damage_rate > curve.cutoff_cycles
    assert result.parameters["equivalent_stress_attainable"] is False


def test_dirlik_at_cycle_cap(rectangle):
    hz, psd = rectangle
    curve = PowerLawSNCurve("capped", A=1e12, m=3)
    result = DirlikMethod().calculate_damage_rate(hz, psd * 1e-10, curve)
    assert math.isfinite(result.equivalent_stress)
    target = result.expected_cycles_per_second / curve.get_allowable_cycles(result.equivalent_stress)
    assert result.damage_rate == pytest.approx(target, rel=1e-12, abs=0)


def test_dirlik_near_line_with_capped_curve():
    curve = PowerLawSNCurve("capped", A=1e12, m=3)
    result = DirlikMethod().calculate_damage_rate([0, 1, 2], [0, 1, 1e-14], curve)
    # At unit variance the Rayleigh tail above the cap transition is negligible.
    assert result.damage_rate == pytest.approx(1 / curve.cutoff_cycles, rel=1e-12, abs=0)


@pytest.mark.parametrize("background", [5e-16, 7e-16, 8e-16, 1e-15])
def test_dirlik_near_line_with_uncapped_curve(background):
    result = DirlikMethod().calculate_damage_rate([0, 1, 2], [0, 1, background], power_law())
    # Unit-variance, 1 Hz Rayleigh limit: (2*sqrt(2))**3 * Gamma(2.5).
    assert result.damage_rate == pytest.approx(30.0795, rel=2e-6)
    assert math.isfinite(result.fatigue_life)


def test_capped_narrow_band_equivalent_range_reproduces_damage():
    curve = PowerLawSNCurve("capped", A=1e12, m=3)
    result = NarrowBandMethod().calculate_damage_rate([0, 1, 2], [0, 1000, 0], curve)
    reproduced = result.expected_cycles_per_second / curve.get_allowable_cycles(result.equivalent_stress)
    assert reproduced == pytest.approx(result.damage_rate, rel=1e-12, abs=0)


def test_dirlik_counts_peaks_with_finite_cap(rectangle):
    curve = PowerLawSNCurve("capped", A=1, m=3)
    result = DirlikMethod().calculate_damage_rate(*rectangle, curve)
    assert result.expected_cycles_per_second == pytest.approx(PEAK_RATE, rel=1e-7)
    # The cap adds at most PEAK_RATE / 1e7 to the Eq. (9) damage above.
    assert result.damage_rate == pytest.approx(4.3274607691640465, rel=1e-7)


def test_two_slope_gap_has_no_equivalent_range():
    curve = power_law(A2=32, m2=5, knee_cycles=1)
    result = NarrowBandMethod().calculate_damage_rate([0, 1, 2], [0, 0.04, 0], curve)
    # At the 1 MPa knee the life jumps from above 32 cycles to 1 cycle.
    assert 1 < result.expected_cycles_per_second / result.damage_rate < 32
    assert math.isnan(result.equivalent_stress)


def test_bilinear_gap_has_no_equivalent_range():
    # Same knee as test_two_slope_gap_has_no_equivalent_range, as a BilinearSNCurve.
    curve = BilinearSNCurve("synthetic", A1=1, m1=3, A2=32, m2=5, transition_cycles=1)
    result = NarrowBandMethod().calculate_damage_rate([0, 1, 2], [0, 0.04, 0], curve)
    assert 1 < result.expected_cycles_per_second / result.damage_rate < 32
    assert math.isnan(result.equivalent_stress)


def test_bilinear_overlap_has_attainable_equivalent_range():
    curve = BilinearSNCurve("synthetic", A1=1, m1=3, A2=1/32, m2=5, transition_cycles=1)
    result = TovoBenasciuttiMethod().calculate_damage_rate([0, 1, 2], [0, 0.0625, 0], curve)
    target = result.expected_cycles_per_second / result.damage_rate
    assert target == 1
    assert result.parameters["equivalent_stress_attainable"] is True
    assert result.equivalent_stress == 0.5
    assert curve.get_allowable_cycles(result.equivalent_stress) == target


def test_tovo_attains_bilinear_knee():
    curve = BilinearSNCurve("synthetic", A1=1024, m1=2, A2=67108864, m2=5, transition_cycles=1)
    result = TovoBenasciuttiMethod().calculate_damage_rate([0, 1, 2], [0, 256, 0], curve)
    target = result.expected_cycles_per_second / result.damage_rate
    assert target == 2
    assert result.parameters["equivalent_stress_attainable"] is True
    assert result.equivalent_stress == 32
    assert curve.get_allowable_cycles(result.equivalent_stress) == target


@pytest.mark.parametrize("target", [2 * (1 - 5e-13), np.nextafter(2., 0.), 1.])
def test_bilinear_knee_rejects_life_inside_gap(target):
    # N = A*S**(-m): S > 32 gives N < 1; S <= 32 gives N >= 2.
    curve = BilinearSNCurve("synthetic", A1=1024, m1=2, A2=67108864, m2=5, transition_cycles=1)
    stress, attainable = _equivalent_range(curve, rate=target, damage=1)
    assert attainable is False
    assert math.isnan(stress)


@pytest.mark.parametrize("dtype", [np.int8, np.uint8])
def test_integer_spectrum_preserves_integrated_variance(dtype):
    hz = np.array([0, 16, 32], dtype=dtype)
    psd = np.array([0, 16, 0], dtype=dtype)
    result = NarrowBandMethod().calculate_damage_rate(hz, psd, power_law())
    assert result.spectral_moments.m0 == 256


def test_bilinear_rejects_fatigue_limit_above_transition_stress():
    with pytest.raises(ValueError, match="fatigue_limit.*transition_stress"):
        BilinearSNCurve("synthetic", A1=1024, m1=2, A2=67108864, m2=5,
                        transition_cycles=1, fatigue_limit=33)


# Equality at the mathematical knee permits only relative roundoff of 1e-12.
KNEE_REL_TOL = 1e-12


def test_bilinear_accepts_mathematical_knee_limit():
    # S_k = (A1/N_k)**(1/m1) = (1000/1)**(1/3) = 10 MPa.
    assert math.isclose((1000 / 1)**(1 / 3), 10, rel_tol=KNEE_REL_TOL)
    curve = BilinearSNCurve("synthetic", A1=1000, m1=3, A2=100000, m2=5,
                            transition_cycles=1, fatigue_limit=10)
    assert curve.get_allowable_cycles(10) == math.inf
    assert curve.get_allowable_cycles(20) == 0.125  # 1000 / 20**3


@pytest.mark.parametrize("factor", [1 - 2 * KNEE_REL_TOL, 1., 1 + KNEE_REL_TOL / 2])
def test_bilinear_limit_within_knee_tolerance(factor):
    knee = (1000 / 1)**(1 / 3)
    limit = knee * factor
    curve = BilinearSNCurve("synthetic", A1=1000, m1=3, A2=100000, m2=5,
                            transition_cycles=1, fatigue_limit=limit)
    assert curve.fatigue_limit == limit
    assert curve.get_allowable_cycles(limit) == math.inf
    assert curve.get_allowable_cycles(20) == 0.125


@pytest.mark.parametrize("limit", [0., 9.])
def test_bilinear_limit_below_knee_preserves_life(limit):
    curve = BilinearSNCurve("synthetic", A1=1000, m1=3, A2=100000, m2=5,
                            transition_cycles=1, fatigue_limit=limit)
    assert curve.get_allowable_cycles(limit) == math.inf
    assert curve.get_allowable_cycles(9.5) == pytest.approx(100000 / 9.5**5)
    assert curve.get_allowable_cycles(20) == 0.125


@pytest.mark.parametrize("limit", [-1., math.nan, math.inf, -math.inf, [],
                                   10 * (1 + 2 * KNEE_REL_TOL)])
def test_bilinear_rejects_invalid_fatigue_limit(limit):
    with pytest.raises(ValueError, match="fatigue_limit"):
        BilinearSNCurve("synthetic", A1=1000, m1=3, A2=100000, m2=5,
                        transition_cycles=1, fatigue_limit=limit)


@pytest.mark.parametrize("argument", ["rate", "damage"])
@pytest.mark.parametrize("value", [-1., math.nan, math.inf, -math.inf, []])
def test_equivalent_range_rejects_invalid_argument(argument, value):
    kwargs = {"rate": 1., "damage": 1., argument: value}
    with pytest.raises(ValueError, match=argument):
        _equivalent_range(power_law(), **kwargs)


@pytest.mark.parametrize("rate", [0., 1.])
def test_equivalent_range_zero_damage_disposition(rate):
    assert _equivalent_range(power_law(), rate=rate, damage=0) == (0., True)


def test_equivalent_range_rejects_zero_rate_with_damage():
    with pytest.raises(ValueError, match="rate"):
        _equivalent_range(power_law(), rate=0, damage=1)


def test_int64_unit_bins_preserve_closed_form_variance():
    hz = np.arange(2**54, 2**54 + 3, dtype=np.int64)
    moments = NarrowBandMethod()._calculate_spectral_moments(hz, [0, 1, 0])
    # Integral = (0 + 1)*1/2 + (1 + 0)*1/2 = 1 MPa**2.
    assert moments.m0 == 1


@pytest.mark.parametrize("frequency", [
    [], [0.], [0., 0., 0.], [0., 1., 1.], [0., 2., 1.], [-1., 0., 1.],
    [0., math.nan, 2.], [0., math.inf, 2.], [0., -math.inf, 2.],
    np.arange(2**54, 2**54 + 3, dtype=np.int64).astype(float),
])
def test_spectral_moments_reject_invalid_frequency(frequency):
    with pytest.raises(ValueError, match="frequency"):
        NarrowBandMethod()._calculate_spectral_moments(frequency, [0, 1, 0])


@pytest.mark.parametrize("psd", [[], [1.], [0., -1., 0.], [0., math.nan, 0.],
                                [0., math.inf, 0.], [0., -math.inf, 0.]])
def test_spectral_moments_reject_invalid_psd(psd):
    with pytest.raises(ValueError, match="psd"):
        NarrowBandMethod()._calculate_spectral_moments([0, 1, 2], psd)


def test_spectral_moments_zero_psd_retains_logged_disposition(caplog):
    moments = NarrowBandMethod()._calculate_spectral_moments([0, 1, 2], [0, 0, 0])
    # The existing zero-PSD disposition is retained outside the grid defect.
    assert moments.m0 == 1e-10
    assert "Zero or negative variance in PSD" in caplog.text
    assert NarrowBandMethod()._calculate_zero_crossing_rate(moments) == 0
def test_bilinear_nominal_knee_accepts_fatigue_limit():
    curve = BilinearSNCurve("synthetic", A1=1e12, m1=3, A2=1e16, m2=5,
                            transition_cycles=1e6, fatigue_limit=100)
    assert math.isinf(curve.get_allowable_cycles(100))
    assert curve.get_allowable_cycles(125) == pytest.approx(512000, rel=1e-12)


def test_bilinear_nominal_knee_rejects_higher_fatigue_limit():
    with pytest.raises(ValueError, match="fatigue_limit.*transition_stress"):
        BilinearSNCurve("synthetic", A1=1e12, m1=3, A2=1e16, m2=5,
                        transition_cycles=1e6, fatigue_limit=101)



def test_dirlik_preserves_genuine_small_tail_weight():
    hz = np.array([0, 1, 2], dtype=np.float64)
    psd = np.array([48, 1, 1e-14], dtype=np.float64)
    result = DirlikMethod().calculate_damage_rate(hz, psd, power_law(fatigue_limit=20))
    # Independent 70-digit coefficient arithmetic and Rayleigh tail integration.
    # The moment-ratio difference is only 4e-15, so float64 moment roundoff
    # permits 2% relative uncertainty in this small component, but not its loss.
    assert result.parameters["D3"] == pytest.approx(1.153846153846034e-15, rel=0.02, abs=0)
    assert result.damage_rate == pytest.approx(2.383585e-12, rel=0.02, abs=0)
    assert math.isfinite(result.fatigue_life)


@pytest.mark.parametrize("dtype", [np.int32, np.int64, np.float32, np.float64])
def test_dirlik_numeric_types_have_positive_tail_damage(dtype):
    hz = np.array([0, 1, 2], dtype=dtype)
    psd = np.array([20, 1, 0], dtype=dtype)
    result = DirlikMethod().calculate_damage_rate(hz, psd, power_law(fatigue_limit=14))
    # Only the R=1/sqrt(11) Rayleigh component survives; its range scale is 2.
    expected = quad(lambda stress: stress**4 / 4 * math.exp(-stress**2 / 8),
                    14, math.inf, epsabs=0)[0]
    assert result.damage_rate == pytest.approx(6.675407e-08, rel=1e-7, abs=0)
    assert result.damage_rate == pytest.approx(expected, rel=1e-12, abs=0)
    assert result.fatigue_life == pytest.approx(1 / expected, rel=1e-12)
    assert result.parameters["D3"] == 0
    reference = DirlikMethod().calculate_damage_rate(hz.astype(np.float64),
                                                    psd.astype(np.float64),
                                                    power_law(fatigue_limit=14))
    assert result.spectral_moments == reference.spectral_moments


def test_continuous_bilinear_knee_has_no_roundoff_life_gap():
    curve = BilinearSNCurve("synthetic", A1=1e12, m1=3, A2=1e16, m2=5,
                            transition_cycles=1e6)
    high_life = curve.A1 * curve.transition_stress**(-curve.m1)
    low_life = curve.get_allowable_cycles(curve.transition_stress)
    assert high_life < low_life
    target = (high_life + low_life) / 2
    stress, attainable = _equivalent_range(curve, rate=target, damage=1)
    assert attainable is True
    assert curve.get_allowable_cycles(stress) == pytest.approx(target, rel=KNEE_REL_TOL)



def test_float32_moments_match_promoted_nonuniform_grid():
    hz = np.array([0.1, 1.3, 4.7], dtype=np.float32)
    psd = np.array([20, 1, 0], dtype=np.float32)
    method = NarrowBandMethod()
    assert method._calculate_spectral_moments(hz, psd) == method._calculate_spectral_moments(
        hz.astype(np.float64), psd.astype(np.float64))



@pytest.mark.parametrize("method", [NarrowBandMethod, DirlikMethod])
def test_spectral_damage_honors_power_law_override(method):
    class HalfLife(PowerLawSNCurve):
        def get_allowable_cycles(self, stress_range):
            return super().get_allowable_cycles(stress_range) / 2

    curve = HalfLife("synthetic", A=1, m=3, cutoff_cycles=math.inf)
    result = method().calculate_damage_rate([0, 1, 2], [0, 1, 0], curve)
    assert result.damage_rate == pytest.approx(2 * (2 * math.sqrt(2))**3 * math.gamma(2.5))


@pytest.mark.parametrize("method,cutoff", [
    (NarrowBandMethod, math.inf), (DirlikMethod, math.inf),
    (TovoBenasciuttiMethod, math.inf), (SingleMomentMethod, math.inf),
    (NarrowBandMethod, 1e7), (DirlikMethod, 1e7), (TovoBenasciuttiMethod, 1e7),
])
def test_inherited_power_law_keeps_base_behavior(rectangle, method, cutoff):
    class InheritedLaw(PowerLawSNCurve):
        pass

    options = dict(A=1e12, m=3, cutoff_cycles=cutoff)
    reference = method().calculate_damage_rate(*rectangle, PowerLawSNCurve("synthetic", **options))
    result = method().calculate_damage_rate(*rectangle, InheritedLaw("synthetic", **options))
    assert result.damage_rate == pytest.approx(reference.damage_rate, rel=1e-12, abs=0)
    assert result.expected_cycles_per_second == reference.expected_cycles_per_second
    assert result.equivalent_stress == pytest.approx(reference.equivalent_stress, rel=1e-12)
    assert result.parameters == reference.parameters


@pytest.mark.parametrize("method", [NarrowBandMethod, DirlikMethod])
def test_multislope_gap_has_no_equivalent_range(method):
    from digitalmodel.structural.fatigue.analysis import MultislopeSNCurve

    curve = MultislopeSNCurve("synthetic", slopes=[3, 5], constants=[1, 32],
                              transition_cycles=[1])
    result = method().calculate_damage_rate([0, 1, 2], [0, 0.04, 0], curve)
    target = result.expected_cycles_per_second / result.damage_rate
    assert 1 < target < 32
    assert math.isnan(result.equivalent_stress)



@pytest.mark.parametrize("spectral_line", [True, False])
def test_analysis_irregularity_warning_direction(rectangle, spectral_line):
    from digitalmodel.structural.fatigue.analysis import FatigueAnalysisConfig, FatigueAnalysisEngine

    hz, psd = (np.array([0., 1., 2.]), np.array([0., 1., 0.])) if spectral_line else rectangle
    engine = FatigueAnalysisEngine(FatigueAnalysisConfig(custom_sn_curve=power_law()))
    result = engine.analyze_psd(psd, hz)
    warned = any("Highly irregular spectrum" in warning for warning in result["validation"].warnings)
    assert warned is not spectral_line
