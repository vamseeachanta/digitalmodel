"""Rainflow, PSD fatigue and spectral moments against published worked examples.

Issue #4809. The answers below were published by Tom Irvine on vibrationdata.com;
none was computed by this repository. Sources, licence position, tolerances and
every mismatch: ``docs/domains/fatigue/vibrationdata-benchmarks.md``.

Sources
-------
RF  "Rainflow Cycle Counting in Fatigue Analysis", Rev B, 4 Oct 2018,
    http://www.vibrationdata.com/tutorials2/rainflow_counting_revB.pdf
EP  "Estimating Fatigue Damage from Stress Power Spectral Density Functions",
    Rev A, 5 Aug 2014,
    http://www.vibrationdata.com/tutorials2/estimate_fatigue_psd.pdf
    (600 s duration and the 4-digit strength coefficients: the post that links it,
    https://blog.vibrationdata.com/2014/07/03/ortiz-chen-fatigue-damage-for-a-stress-response-psd/)
SM  "Spectral Moments Notes", 12 Jun 2015,
    http://www.vibrationdata.com/tutorials2/spectral_moments_notes.pdf
DX  "Experimental Verification of the Dirlik Fatigue Cycle Method", Rev A,
    2 Jul 2014, http://www.vibrationdata.com/tutorials2/Dirlik_examples.pdf
PD  "Random Vibration Response Peak Distribution", 2 Aug 2026,
    https://blog.vibrationdata.com/2026/08/02/random-vibration-response-peak-distribution/
NR  "Notes on Random Vibration Fatigue", 19 Jun 2008,
    http://www.vibrationdata.com/tutorials_alt/fatigue_random_R.pdf
KU  "Dirlik Fatigue Damage with Non-Gaussian Stress", 2 Jul 2026, section 6,
    https://blog.vibrationdata.com/2026/07/02/dirlik-fatigue-damage-with-non-gaussian-stress-kurtosis-correction-for-stationary-processes-vibrationdata-blog/

Conventions: the tutorials take S-N strength on stress AMPLITUDE; this repository
takes it on stress RANGE, so ``A_range = 2**m * A_amplitude``.
"""

import math

import numpy as np
import pytest
from scipy.linalg import eigh
from scipy.special import gammainc

from digitalmodel.fatigue.counting_contract import (
    COUNTING_PATHS,
    assert_exact_distribution,
)
from digitalmodel.fatigue.rainflow import rainflow_count, stress_histogram
from digitalmodel.fatigue.spectral_fatigue import (
    SpectralMoments,
    benasciutti_tovo_damage,
    compute_spectral_moments,
    dirlik_damage,
    narrow_band_damage,
    wirsching_light_damage,
)
from digitalmodel.structural import spectral_fatigue as dnv_spectral
from digitalmodel.structural.fatigue.frequency_domain import (
    DirlikMethod,
    NarrowBandMethod,
    ResponsePSDCalculator,
    SingleMomentMethod,
    TovoBenasciuttiMethod,
)
from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve

# Known defect of digitalmodel.fatigue.spectral_fatigue, not of the benchmark:
# issue #2583 and #4275 items 1-2, fixed in open PR #4273 (which took over #4326).
# Not strict, so that PR and this file can merge in either order; drop the marks
# once it is merged.
KNOWN_DEFECT = pytest.mark.xfail(
    strict=False,
    reason="#2583 / PR #4273: Hz moments divided by 2*pi again; Dirlik uses epsilon for alpha2",
)


# ---------------------------------------------------------------------------
# Helpers: published inputs only
# ---------------------------------------------------------------------------


def log_log(frequency, points):
    """A PSD specification is straight between break points on log-log axes."""
    f, g = np.array(points, dtype=float).T
    return np.exp(np.interp(np.log(frequency), np.log(f), np.log(g)))


def hz_moment(f, psd, order):
    y = f**order * psd
    return float(np.sum(np.diff(f) * (y[1:] + y[:-1]) / 2))


def angular_moments(f, psd):
    """Moments in the angular convention that SpectralMoments.nu_0/nu_p expect."""
    return SpectralMoments(
        **{f"m{n}": hz_moment(2 * math.pi * f, psd, n) / (2 * math.pi) for n in (0, 1, 2, 4)}
    )


def range_curve(amplitude_strength, slope):
    return PowerLawSNCurve(
        "published", A=amplitude_strength * 2**slope, m=slope, cutoff_cycles=np.inf
    )


# ---------------------------------------------------------------------------
# 1. Rainflow counting
# ---------------------------------------------------------------------------

# The other three registered paths are recorded as non-conservative and already
# refuse damage calculations (tests/fatigue/test_rainflow_invariants.py).
CONFORMING = sorted(k for k, p in COUNTING_PATHS.items() if p.contract_status == "conforming")

# RF Figure 1 (points A to I) and Table 1: (range, mean, cycles).
RF_SIGNAL = [-2, 1, -3, 5, -1, 3, -4, 4, -2]
RF_TABLE_1 = (
    (3, -0.5, 0.5),  # A-B
    (4, -1.0, 0.5),  # B-C
    (8, 1.0, 0.5),  # C-D
    (9, 0.5, 0.5),  # D-G
    (4, 1.0, 1.0),  # E-F
    (8, 0.0, 0.5),  # G-H
    (6, 1.0, 0.5),  # H-I
)

# RF Appendix A, Figure A-1: turning points read from the vector curve in the PDF
# (one drawing unit is 0.01 stress). The published answer is the sentence under
# the figure: "Each consecutive segment is a half-cycle in this case."
RF_WAVELET = [0.0, 1.39, -3.61, 5.72, -7.51, 8.86, -9.71, 10.0,
              -9.71, 8.86, -7.51, 5.72, -3.61, 1.39, 0.0]  # fmt: skip


def assert_cycle_table(path, signal, expected):
    """Match (range, mean, cycles) rows; ranges only where a path reports no means."""
    found = COUNTING_PATHS[path].count(np.array(signal, dtype=float))
    if found.means is not None:
        assert_exact_distribution(found, expected)
        return
    by_range = {}
    for cycle_range, _, cycles in expected:
        key = round(cycle_range, 6)
        by_range[key] = by_range.get(key, 0.0) + cycles
    counted = {}
    for cycle_range, cycles in zip(found.ranges, found.counts):
        key = round(float(cycle_range), 6)
        counted[key] = counted.get(key, 0.0) + float(cycles)
    assert counted == by_range


@pytest.mark.parametrize("path", CONFORMING)
def test_rainflow_table_1(path):
    """RF Table 1, exact: every input and answer is a small integer or half."""
    assert_cycle_table(path, RF_SIGNAL, RF_TABLE_1)


@pytest.mark.parametrize("path", CONFORMING)
def test_rainflow_wavelet_every_segment_is_a_half_cycle(path):
    """RF Appendix A. Equal neighbours about the central peak exercise the tie rule."""
    expected = [(abs(b - a), (a + b) / 2, 0.5) for a, b in zip(RF_WAVELET, RF_WAVELET[1:])]
    assert_cycle_table(path, RF_WAVELET, expected)


def test_rainflow_histogram_table_4():
    """RF Table 4, "NASA format" bins: cycles per bin, exact."""
    edges = [0, 0.225, 0.45, 0.9, 1.35, 1.8, 2.7, 3.6, 4.5, 5.4, 6.3, 7.2, 8.1, 9]
    binned = stress_histogram(rainflow_count(np.array(RF_SIGNAL, float)), bin_edges=edges)
    assert binned["cycles"].tolist() == [0.5, 1.5, 0.5, 1.0, 0.5]
    assert binned["stress_range"].tolist() == pytest.approx([3.15, 4.05, 5.85, 7.65, 8.55])


# ---------------------------------------------------------------------------
# 2. Spectral moments, zero-crossing and peak rates
# ---------------------------------------------------------------------------

# SM Figure 2 and DX Figure 2: base input, (Hz, G^2/Hz), 20 to 2000 Hz.
BASE_INPUT = ((20, 0.010), (80, 0.040), (350, 0.040), (2000, 0.007))


def sdof_acceleration_psd(f, fn, q=10.0):
    """Absolute acceleration response of a base-excited SDOF to BASE_INPUT."""
    r, c = f / fn, f / fn / q
    return log_log(f, BASE_INPUT) * (1 + c**2) / ((1 - r**2) ** 2 + c**2)


def two_dof_mass_2_psd(f):
    """SM Example 2: 5 and 3 lbm on two 40000 lbf/in springs, modal Q = 10 and 30."""
    mass = np.diag([5.0, 3.0]) / 386.0
    stiffness = 40000.0 * np.array([[2.0, -1.0], [-1.0, 1.0]])
    w2, shapes = eigh(stiffness, mass)
    fn = np.sqrt(w2) / (2 * math.pi)
    participation = shapes.T @ mass @ np.ones(2)
    response = 0.0
    for j, q in enumerate((10.0, 30.0)):
        r = f / fn[j]
        response = response + (
            shapes[1, j] * participation[j] * (1 + 1j * r / q) / (1 - r**2 + 1j * r / q)
        )
    return fn, log_log(f, BASE_INPUT) * np.abs(response) ** 2


F_BASE = np.linspace(20.0, 2000.0, 40001)

# (PSD, published zero up-crossing rate, published peak rate, relative tolerance).
# SDOF: printed to 1 Hz, so half a unit on 200 Hz. Two-DOF: the published RMS
# (14.5 G) is also 0.4 % below the 14.56 G its stated inputs give, so the figure
# carries an offset of that size; 1 % covers it with rounding.
RATES = {
    "SM example 1, SDOF": (sdof_acceleration_psd(F_BASE, 200.0), 200.0, 231.0, 0.0025),
    "SM example 2, two-DOF mass 2": (two_dof_mass_2_psd(F_BASE)[1], 260.0, 368.0, 0.01),
}


def rates_structural(f, psd):
    curve = range_curve(1.0, 3.0)
    return (
        NarrowBandMethod().calculate_damage_rate(f, psd, curve).expected_cycles_per_second,
        DirlikMethod().calculate_damage_rate(f, psd, curve).expected_cycles_per_second,
    )


def rates_dnv(f, psd):
    m0, m2, m4 = (dnv_spectral.spectral_moment(f, psd, n) for n in (0, 2, 4))
    # zero_crossing_period is sqrt(lower/upper) of two moments two orders apart.
    return 1 / dnv_spectral.zero_crossing_period(m0, m2), 1 / dnv_spectral.zero_crossing_period(m2, m4)


def rates_fatigue_angular(f, psd):
    moments = angular_moments(f, psd)
    return moments.nu_0, moments.nu_p


def rates_fatigue_hz(f, psd):
    moments = compute_spectral_moments(f, psd)
    return moments.nu_0, moments.nu_p


@pytest.mark.parametrize("case", RATES)
@pytest.mark.parametrize(
    "rates",
    [rates_structural, rates_dnv, rates_fatigue_angular,
     pytest.param(rates_fatigue_hz, marks=KNOWN_DEFECT)],
)  # fmt: skip
def test_zero_crossing_and_peak_rates(rates, case):
    """SM Example 1 (page 3) and Example 2 (page 7), statistics of the response PSD."""
    psd, zero_rate, peak_rate, tolerance = RATES[case]
    assert rates(F_BASE, psd) == pytest.approx((zero_rate, peak_rate), rel=tolerance)


def test_two_dof_inputs_reproduce_the_published_natural_frequencies():
    """SM page 7: 204 and 495 Hz. Guards the test's own model of Example 2."""
    assert two_dof_mass_2_psd(F_BASE)[0] == pytest.approx([204, 495], abs=0.5)


def test_sdof_peak_count_matches_dirlik_example():
    """DX Tables 1 and 2, "Cycles": 13928 (200 Hz) and 25508 (400 Hz) in 60 s.

    The published counts come from an interpolated histogram: 0.4 % agreement.
    """
    for fn, published in ((200.0, 13928), (400.0, 25508)):
        _, peak_rate = rates_structural(F_BASE, sdof_acceleration_psd(F_BASE, fn))
        assert 60 * peak_rate == pytest.approx(published, rel=0.005)


def flat_input_stress_psd(q, fn=200.0):
    """PD: 0.10 G^2/Hz flat, 20 to 2000 Hz; stress follows relative displacement."""
    transfer = ResponsePSDCalculator().sdof_transfer_function(F_BASE, fn, 1 / (2 * q))
    return 0.10 * np.abs(transfer * (2 * math.pi * fn) ** 2) ** 2


@pytest.mark.parametrize("q, fn, published", [
    (25, 200, 0.894), (10, 200, 0.785), (3, 200, 0.574), (15, 60, 0.648),
])  # fmt: skip
def test_irregularity_factor(q, fn, published):
    """PD peak-statistic table and the single 60 Hz mode: three printed decimals."""
    psd = flat_input_stress_psd(q, fn)
    result = DirlikMethod().calculate_damage_rate(F_BASE, psd, range_curve(1.0, 3.0))
    assert result.spectral_moments.nu == pytest.approx(published, abs=0.0005)
    assert angular_moments(F_BASE, psd).irregularity_factor == pytest.approx(published, abs=0.0005)
    m0, m2, m4 = (hz_moment(F_BASE, psd, n) for n in (0, 2, 4))
    # The DNV helper returns epsilon = sqrt(1 - alpha2**2).
    alpha2 = math.sqrt(1 - dnv_spectral.bandwidth_parameter(m0, m2, m4) ** 2)
    assert alpha2 == pytest.approx(published, abs=0.0005)


# ---------------------------------------------------------------------------
# 3. Fatigue damage from a PSD
# ---------------------------------------------------------------------------


def test_dirlik_coefficients():
    """PD, "From Peaks to Cycles", Q = 10: all six coefficients, four decimals.

    The printed R is negative. Only |R| enters the damage, but the sign is kept.
    """
    result = DirlikMethod().calculate_damage_rate(
        F_BASE, flat_input_stress_psd(10), range_curve(1.0, 3.0)
    )
    p = result.parameters
    found = [result.spectral_moments.nu, p["D1"], p["D2"], p["D3"], p["R1"], p["Q"]]
    assert found == pytest.approx([0.7846, 0.1849, 0.0528, 0.7623, -0.2253, 0.2311], abs=0.0001)


@pytest.mark.parametrize("slope, dirlik, rayleigh", [
    (3.0, 1.003, 1.026), (4.0, 1.012, 1.038), (6.4, 1.041, 1.068), (9.0, 1.082, 1.110),
])  # fmt: skip
def test_dirlik_to_narrow_band_ratio(slope, dirlik, rayleigh):
    """PD damage table, Q = 10: both columns are divided by the same rainflow count.

    The quotient removes the author's random record. Two three-decimal entries
    allow 0.1 %; the author's count-based crossing rate the rest of the 0.5 %.
    """
    psd, curve = flat_input_stress_psd(10), range_curve(1.0, slope)
    ratio = (
        DirlikMethod().calculate_damage_rate(F_BASE, psd, curve).damage_rate
        / NarrowBandMethod().calculate_damage_rate(F_BASE, psd, curve).damage_rate
    )
    assert ratio == pytest.approx(dirlik / rayleigh, rel=0.005)


# EP Appendix C. Aluminium rod, fixed at one end, 1000 lbf^2/Hz at the free end
# from 10 to 2500 Hz (Figure C-2). Stress is taken at the fixed end, so mode n
# (odd) has fn = n*c/(4*L) and contributes (4/(n*pi))*(F/area), signs alternating.
EP_FREQUENCY = np.linspace(10.0, 2500.0, 40001)
EP_SOUND_SPEED, EP_AREA = 1.96e5, 0.785  # in/s, in^2 (Table C-1)
EP_SECONDS = 600.0

# example: (length in, modal damping, published RMS ksi from Figures C-3 to C-5)
EP_EXAMPLES = {
    1: (84.0, (0.05,), 4.91),
    2: (84.0, (0.05, 0.02), 6.64),
    3: (115.0, (0.05, 0.02, 0.0156), 6.58),
}
# material: (slope m, amplitude strength A in ksi^m, stress factor). Table 1 and
# the linked post. Stainless steel used 12 dB more force (Appendix C).
EP_MATERIALS = {
    "welded steel": (3.5, 1.255e11, 1.0),
    "stainless": (6.54, 1.32e18, 4.0),
    "aluminium": (9.25, 9.7724e17, 1.0),
}
# Tables 2, 3 and 4: damage for (welded steel, stainless, aluminium).
EP_DAMAGE = {
    1: {"narrow band": (0.00394, 0.00620, 0.00139),
        "Wirsching-Light": (0.00339, 0.00447, 0.000867),
        "Benasciutti-Tovo": (0.00369, 0.00546, 0.00118),
        "Dirlik": (0.00377, 0.00565, 0.00113)},
    2: {"narrow band": (0.0244, 0.0961, 0.0488),
        "Wirsching-Light": (0.0203, 0.0684, 0.0303),
        "Benasciutti-Tovo": (0.0197, 0.0672, 0.0320),
        "Dirlik": (0.0199, 0.0717, 0.0324)},
    3: {"narrow band": (0.0252, 0.0929, 0.0480),
        "Wirsching-Light": (0.0209, 0.0661, 0.0298),
        "Benasciutti-Tovo": (0.0196, 0.0620, 0.0302),
        "Dirlik": (0.0196, 0.0654, 0.0301)},
}  # fmt: skip


def ep_stress_psd(example):
    """Fixed-end stress PSD, ksi^2/Hz, for the aluminium and welded-steel level."""
    length, damping, _ = EP_EXAMPLES[example]
    f, response = EP_FREQUENCY, 0.0
    for k, zeta in enumerate(damping):
        n = 2 * k + 1
        r = f / (n * EP_SOUND_SPEED / (4 * length))
        response = response + (-1) ** k * 4 / (n * math.pi) / (1 - r**2 + 2j * zeta * r)
    return 1000.0 * np.abs(response / EP_AREA) ** 2 / 1.0e6


def structural(method):
    def damage(f, psd, m, strength):
        curve = range_curve(strength, m)
        return EP_SECONDS * method().calculate_damage_rate(f, psd, curve).damage_rate

    return damage


def moment_based(function):
    def damage(f, psd, m, strength):
        log_a = math.log10(strength * 2**m)
        return EP_SECONDS * function(angular_moments(f, psd), m, log_a).damage_rate

    return damage


def dnv_narrow_band(f, psd, m, strength):
    m0, m2 = hz_moment(f, psd, 0), hz_moment(f, psd, 2)
    period = dnv_spectral.zero_crossing_period(m0, m2)
    log_a = math.log10(strength * 2**m)
    return dnv_spectral.narrow_band_damage(m0, period, EP_SECONDS, log_a, m).damage


IMPLEMENTATIONS = {
    "structural NarrowBandMethod": ("narrow band", structural(NarrowBandMethod)),
    "structural SingleMomentMethod": ("narrow band", structural(SingleMomentMethod)),
    "structural TovoBenasciuttiMethod": ("Benasciutti-Tovo", structural(TovoBenasciuttiMethod)),
    "DNV narrow_band_damage": ("narrow band", dnv_narrow_band),
    "fatigue narrow_band_damage": ("narrow band", moment_based(narrow_band_damage)),
    "fatigue wirsching_light_damage": ("Wirsching-Light", moment_based(wirsching_light_damage)),
    "fatigue benasciutti_tovo_damage": ("Benasciutti-Tovo", moment_based(benasciutti_tovo_damage)),
}


def ep_inputs(example, material):
    m, strength, stress_factor = EP_MATERIALS[material]
    return EP_FREQUENCY, ep_stress_psd(example) * stress_factor**2, m, strength


@pytest.mark.parametrize("example", EP_EXAMPLES)
def test_rod_stress_rms(example):
    """EP Figures C-3 to C-5: checks the closed-form rod input before any damage.

    0.2 %: the RMS is printed to 0.1 %, the sound speed to 0.3 % (RMS ~ c**0.5).
    """
    psd = ep_stress_psd(example)
    assert compute_spectral_moments(EP_FREQUENCY, psd).rms == pytest.approx(
        EP_EXAMPLES[example][2], rel=0.002
    )


# 2 %: damage goes as RMS**m, and the 0.1 % RMS rounding is 0.9 % at m = 9.25;
# add 0.5 % for three-digit damages, 0.4 % for the strengths and 0.1 % for speed.
# Wirsching-Light gets 4 %: its welded-steel entries are 1.9 to 3.4 % above the
# paper's own Eqs. (9)-(11), which is not explained; the other slopes fit 1.8 %.
EP_TOLERANCE = {"narrow band": 0.02, "Benasciutti-Tovo": 0.02, "Wirsching-Light": 0.04}


@pytest.mark.parametrize("example, material", [
    (e, m) for e in EP_EXAMPLES for m in EP_MATERIALS if (e, m) != (3, "stainless")
])  # fmt: skip
@pytest.mark.parametrize("name", IMPLEMENTATIONS)
def test_damage_tables(name, example, material):
    """EP Tables 2 to 4, cumulative damage in 600 s."""
    row, damage = IMPLEMENTATIONS[name]
    published = EP_DAMAGE[example][row][list(EP_MATERIALS).index(material)]
    assert damage(*ep_inputs(example, material)) == pytest.approx(published, rel=EP_TOLERANCE[row])


@pytest.mark.parametrize("name", [n for n, (row, _) in IMPLEMENTATIONS.items() if row != "narrow band"])
def test_damage_table_4_stainless_relative_to_narrow_band(name):
    """EP Table 4, stainless: the rows tested here all sit 3.5 to 3.7 % low.

    A common factor is a difference in stress level or strength, not in method,
    so the check is the ratio to the same column's narrow-band entry.
    """
    row, damage = IMPLEMENTATIONS[name]
    inputs = ep_inputs(3, "stainless")
    ratio = damage(*inputs) / structural(NarrowBandMethod)(*inputs)
    published = EP_DAMAGE[3][row][1] / EP_DAMAGE[3]["narrow band"][1]
    assert ratio == pytest.approx(published, rel=0.005)


@pytest.mark.parametrize("example", EP_EXAMPLES)
@pytest.mark.parametrize(
    "damage",
    [pytest.param(structural(DirlikMethod), id="structural DirlikMethod"),
     pytest.param(moment_based(dirlik_damage), id="fatigue dirlik_damage", marks=KNOWN_DEFECT)],
)  # fmt: skip
def test_dirlik_damage_welded_steel(damage, example):
    """EP Tables 2 to 4, Dirlik, m = 3.5. Same 2 % basis as the other methods."""
    published = EP_DAMAGE[example]["Dirlik"][0]
    assert damage(*ep_inputs(example, "welded steel")) == pytest.approx(published, rel=0.02)


def dirlik_fraction_below(limit, p, m):
    """Share of Dirlik damage from cycles with amplitude below ``limit`` sigma.

    Integrates the published density, EP Eqs. (A-2) and (A-11), to a finite limit.
    """
    tail = 2 ** (m / 2) * math.gamma(1 + m / 2)
    terms = [(p["D1"] * p["Q"] ** m * math.gamma(1 + m), gammainc(1 + m, limit / p["Q"]))]
    for weight, scale in ((p["D2"], abs(p["R1"])), (p["D3"], 1.0)):
        terms.append((weight * scale**m * tail, gammainc(1 + m / 2, (limit / scale) ** 2 / 2)))
    return sum(a * b for a, b in terms) / sum(a for a, _ in terms)


@pytest.mark.parametrize("example, material", [
    (1, "stainless"), (1, "aluminium"), (2, "stainless"), (2, "aluminium"), (3, "aluminium"),
])  # fmt: skip
def test_dirlik_damage_steep_slopes_are_truncated_in_the_source(example, material):
    """EP Tables 2 to 4, Dirlik, m = 6.54 and 9.25: the published values are low.

    The full integral, Eq. (A-11), is 5 to 18 % higher. Stopping it at 4 sigma
    amplitude recovers all five entries, so the difference is the source's finite
    histogram. Ours is the full integral. See the mismatch table in the document.
    """
    f, psd, m, strength = ep_inputs(example, material)
    result = DirlikMethod().calculate_damage_rate(f, psd, range_curve(strength, m))
    full = EP_SECONDS * result.damage_rate
    published = EP_DAMAGE[example]["Dirlik"][list(EP_MATERIALS).index(material)]
    assert full > 1.03 * published
    assert full * dirlik_fraction_below(4.0, result.parameters, m) == pytest.approx(
        published, rel=0.02
    )


@pytest.mark.parametrize("fn, dirlik, time_domain", [
    (200.0, 4.003e12, 4.788e12), (400.0, 4.827e13, 5.292e13),
])  # fmt: skip
def test_dirlik_relative_damage_index(fn, dirlik, time_domain):
    """DX Tables 1 and 2: damage index, sum(n*A**6.4) over 60 s.

    Ours is 7 % above the published Dirlik value in both cases and below the
    published rainflow value in both. The source rebuilt cycles by interpolating
    a histogram, which loses the same share each time; see the document.
    """
    psd = sdof_acceleration_psd(F_BASE, fn)
    index = 60 * DirlikMethod().calculate_damage_rate(F_BASE, psd, range_curve(1.0, 6.4)).damage_rate
    assert index / dirlik == pytest.approx(1.07, abs=0.01)
    assert dirlik < index < time_domain


# ---------------------------------------------------------------------------
# 4. Published answers that are wrong at the source
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("rms, seconds, published", [(12.0, 30.0, 2.03e9), (14.2, 60.0, 7.95e9)])
def test_narrow_band_2008_notes_carry_a_stray_factor(rms, seconds, published):
    """NR Appendix C, fn = 325 Hz, b = 4: source high by sqrt(pi/2).

    NR Eq. (7) holds for even n = b + 1 only, but is used with n = 5. The Rayleigh
    moment for b = 4 is exactly 8*rms**4. 0.3 %: damages printed to three digits.
    """
    omega = 2 * math.pi * 325.0
    line = SpectralMoments(m0=rms**2, m1=rms**2 * omega, m2=rms**2 * omega**2, m4=rms**2 * omega**4)
    ours = seconds * narrow_band_damage(line, 4.0, math.log10(2**4)).damage_rate
    assert ours == pytest.approx(325 * seconds * 8 * rms**4)
    assert published / ours == pytest.approx(math.sqrt(math.pi / 2), rel=0.003)


class TestFlatTopStressPsd:
    """KU section 6: 0.5 MPa^2/Hz from 20 to 80 Hz, b = 4, C = 2e21 MPa^4 (range).

    The moments m0 and m1 are right at the source; m2 and the damage are not.
    """

    f = np.linspace(20.0, 80.0, 20001)
    psd = np.full(20001, 0.5)
    curve = PowerLawSNCurve("KU", A=2.0e21, m=4.0, cutoff_cycles=np.inf)
    published_rate = 9.09e-16

    def test_moments(self):
        """KU Eq. (11). m2 is (80**3 - 20**3)/6 = 84000, printed as 84666.7 (0.8 %)."""
        found = compute_spectral_moments(self.f, self.psd).rms ** 2
        assert found == pytest.approx(30.0)
        assert dnv_spectral.spectral_moment(self.f, self.psd, 1) == pytest.approx(1500.0)
        assert dnv_spectral.spectral_moment(self.f, self.psd, 2) == pytest.approx(84000.0)
        assert dnv_spectral.spectral_moment(self.f, self.psd, 4) == pytest.approx(327.36e6)

    def test_peak_rate(self):
        """KU Eq. (12): 62.2 Hz. Exact is 62.43; the m2 slip accounts for 0.4 %."""
        assert rates_structural(self.f, self.psd)[1] == pytest.approx(62.2, rel=0.005)

    def test_damage_is_confirmed_by_rainflow_not_by_the_source(self):
        """Ours is 3.0 times the published rate; a simulated record decides.

        A 400 s Gaussian record with the published PSD is counted and summed
        directly. 5 %: three other seeds gave 0.3 to 1.4 % above the closed form.
        """
        rate = DirlikMethod().calculate_damage_rate(self.f, self.psd, self.curve).damage_rate
        assert rate / self.published_rate == pytest.approx(3.04, abs=0.01)

        sampling, seconds = 2000, 400
        n = sampling * seconds
        lines = np.fft.rfftfreq(n, 1 / sampling)
        band = (lines >= 20) & (lines <= 80)
        rng = np.random.default_rng(4809)
        spectrum = np.zeros(lines.size, dtype=complex)
        noise = rng.normal(size=(2, band.sum()))
        spectrum[band] = (noise[0] + 1j * noise[1]) * math.sqrt(0.5 / seconds) / 2 * n
        cycles = COUNTING_PATHS["pypi_rainflow"].count(np.fft.irfft(spectrum, n))
        counted = float(np.sum(cycles.counts * cycles.ranges**4)) / 2.0e21 / seconds
        assert rate == pytest.approx(counted, rel=0.05)
