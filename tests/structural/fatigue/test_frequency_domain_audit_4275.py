"""Structural spectral methods against the rectangular PSD in Metals 11 (2021), 1333."""

import math

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.structural.fatigue.frequency_domain import (
    DirlikMethod,
    NarrowBandMethod,
    SingleMomentMethod,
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


def test_dirlik_preserves_signed_weight_outside_roundoff():
    # This two-sided numerical fixture gives m0=4, m1=0, m2=m4=1.
    hz = np.array([-1, 0, 1]) / (2 * math.pi)
    psd = 2 * math.pi * np.array([1, 3, 1])
    curve = PowerLawSNCurve("synthetic", A=1, m=1, cutoff_cycles=math.inf)
    result = DirlikMethod().calculate_damage_rate(hz, psd, curve)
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


def test_bilinear_knee_accepts_life_within_relative_tolerance():
    curve = BilinearSNCurve("synthetic", A1=1024, m1=2, A2=67108864, m2=5, transition_cycles=1)
    target = 2 * (1 - 5e-13)
    stress, attainable = _equivalent_range(curve, rate=target, damage=1)
    assert attainable
    assert stress == 32
    assert math.isclose(curve.get_allowable_cycles(stress), target, rel_tol=1e-12)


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


def test_bilinear_nominal_knee_accepts_fatigue_limit():
    curve = BilinearSNCurve("synthetic", A1=1e12, m1=3, A2=1e16, m2=5,
                            transition_cycles=1e6, fatigue_limit=100)
    assert math.isinf(curve.get_allowable_cycles(100))
    assert curve.get_allowable_cycles(125) == pytest.approx(512000, rel=1e-12)


def test_bilinear_nominal_knee_rejects_higher_fatigue_limit():
    with pytest.raises(ValueError, match="fatigue_limit.*transition_stress"):
        BilinearSNCurve("synthetic", A1=1e12, m1=3, A2=1e16, m2=5,
                        transition_cycles=1e6, fatigue_limit=101)
