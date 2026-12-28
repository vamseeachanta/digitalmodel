# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""SeakeepingAnalysis: 6-DOF spectral response, operability and extremes (#1771).

Comparators, strongest first (class names per the workspace reproducibility rule):

- ``closed-form``: the wave spectrum is renormalised so that its zeroth
  moment over the sampled band is Hs**2 / 16 (DNV-RP-C205 Sec. 3.5.1 relation
  Hs = 4 sqrt(m0)). A constant RAO c therefore gives a response m0 of
  c**2 * Hs**2 / 16 and a significant single amplitude of c * Hs / 2.
- ``conservation``: the most probable maximum a of N Rayleigh peaks satisfies
  N * P(A > a) = 1, with P(A > a) = exp(-a**2 / (2 m0)); this ties
  ``extreme_motion`` to the module's own ``motion_exceedance``.
- ``cross-solver`` (same estimator, different path): the combined operability
  over several DOFs is compared with ``operability_analysis`` run per DOF.

All RAOs and sea states are synthetic inputs, not vessel data.
"""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.seakeeping import (
    DOF_NAMES,
    MotionExtreme,
    MotionResponse,
    OperabilityResult,
    SeakeepingAnalysis,
    SeaState,
    motion_exceedance,
    operability_analysis,
    spectral_moments,
)

FREQS = np.linspace(0.05, 3.0, 300)
SEA = SeaState(hs=3.0, tp=10.0)


def _constant(value):
    return np.full_like(FREQS, value)


def _resonant(peak_freq=0.6, peak=1.8, damping=0.15):
    """Synthetic single-DOF transfer magnitude: unit static response, one peak."""
    r = FREQS / peak_freq
    return 1.0 / np.sqrt((1.0 - r**2) ** 2 + (2.0 * damping * r) ** 2) * peak / (
        1.0 / (2.0 * damping)
    )


@pytest.fixture
def six_dof():
    return SeakeepingAnalysis(
        FREQS,
        {
            "surge": _constant(0.5),
            "sway": _constant(0.25),
            "heave": _constant(1.0),
            "roll": _constant(2.0),
            "pitch": _constant(1.5),
            "yaw": _constant(0.75),
        },
    )


# --- construction -----------------------------------------------------------


def test_dof_names_are_the_six_rigid_body_modes():
    assert DOF_NAMES == ("surge", "sway", "heave", "roll", "pitch", "yaw")


def test_unknown_dof_is_refused():
    with pytest.raises(ValueError, match="unknown DOF"):
        SeakeepingAnalysis(FREQS, {"bounce": _constant(1.0)})


def test_empty_rao_table_is_refused():
    with pytest.raises(ValueError, match="at least one"):
        SeakeepingAnalysis(FREQS, {})


def test_rao_length_mismatch_is_refused():
    with pytest.raises(ValueError, match="length"):
        SeakeepingAnalysis(FREQS, {"heave": np.ones(10)})


def test_non_increasing_frequencies_are_refused():
    with pytest.raises(ValueError, match="strictly increasing"):
        SeakeepingAnalysis(FREQS[::-1], {"heave": _constant(1.0)})


def test_non_finite_rao_is_refused():
    rao = _constant(1.0)
    rao[5] = np.nan
    with pytest.raises(ValueError, match="finite"):
        SeakeepingAnalysis(FREQS, {"heave": rao})


def test_masked_rao_or_frequency_is_refused():
    rao = np.ma.masked_array(_constant(1.0), mask=np.zeros(FREQS.size, bool))
    rao.mask[10] = True
    with pytest.raises(ValueError, match="masked"):
        SeakeepingAnalysis(FREQS, {"heave": rao})
    freqs = np.ma.masked_array(FREQS, mask=np.zeros(FREQS.size, bool))
    freqs.mask[3] = True
    with pytest.raises(ValueError, match="masked"):
        SeakeepingAnalysis(freqs, {"heave": _constant(1.0)})


def test_complex_rao_uses_its_magnitude():
    phase = np.exp(1j * np.linspace(0.0, 3.0, FREQS.size))
    complex_case = SeakeepingAnalysis(FREQS, {"heave": 2.0 * phase})
    real_case = SeakeepingAnalysis(FREQS, {"heave": _constant(2.0)})
    a = complex_case.motion_response(SEA).dofs["heave"].m0
    b = real_case.motion_response(SEA).dofs["heave"].m0
    assert a == pytest.approx(b, rel=1e-12)


def test_sea_state_is_validated():
    with pytest.raises(ValueError):
        SeaState(hs=-1.0, tp=10.0)
    with pytest.raises(ValueError):
        SeaState(hs=2.0, tp=0.0)
    with pytest.raises(ValueError, match="spectrum"):
        SeaState(hs=2.0, tp=10.0, spectrum_type="unknown")


# --- motion response (closed form) ------------------------------------------


@pytest.mark.parametrize("spectrum_type", ["jonswap", "pm", "bretschneider"])
def test_constant_rao_m0_is_c_squared_hs_squared_over_16(six_dof, spectrum_type):
    sea = SeaState(hs=3.0, tp=10.0, spectrum_type=spectrum_type)
    response = six_dof.motion_response(sea)
    assert isinstance(response, MotionResponse)
    factors = {"surge": 0.5, "sway": 0.25, "heave": 1.0, "roll": 2.0,
               "pitch": 1.5, "yaw": 0.75}
    for dof, c in factors.items():
        assert response.dofs[dof].m0 == pytest.approx(c**2 * 3.0**2 / 16.0, rel=1e-9)
        assert response.dofs[dof].significant_amplitude == pytest.approx(
            c * 3.0 / 2.0, rel=1e-9)


def test_only_supplied_dofs_are_reported():
    analysis = SeakeepingAnalysis(FREQS, {"heave": _constant(1.0), "roll": _constant(2.0)})
    assert set(analysis.motion_response(SEA).dofs) == {"heave", "roll"}


def test_zero_crossing_period_matches_moments(six_dof):
    dof = six_dof.motion_response(SEA).dofs["heave"]
    assert dof.zero_crossing_period == pytest.approx(
        2.0 * math.pi * math.sqrt(dof.m0 / dof.m2), rel=1e-12)


def test_m2_matches_a_direct_trapezoid_of_the_motion_spectrum(six_dof):
    spectra = six_dof.motion_spectra(SEA)
    direct = spectral_moments(spectra["frequencies"], spectra["heave"], orders=[2])[2]
    assert six_dof.motion_response(SEA).dofs["heave"].m2 == pytest.approx(direct, rel=1e-3)


def test_motion_spectra_scale_with_rao_squared(six_dof):
    spectra = six_dof.motion_spectra(SEA)
    np.testing.assert_allclose(spectra["roll"], 4.0 * spectra["heave"], rtol=1e-12)
    np.testing.assert_allclose(spectra["sway"], spectra["heave"] / 16.0, rtol=1e-12)


def test_resonant_rao_amplifies_relative_to_its_static_value():
    analysis = SeakeepingAnalysis(FREQS, {"heave": _resonant(peak_freq=0.63)})
    static = SeakeepingAnalysis(FREQS, {"heave": _constant(float(_resonant()[0]))})
    sea = SeaState(hs=3.0, tp=10.0)  # peak at 0.628 rad/s, on the resonance
    assert (analysis.motion_response(sea).dofs["heave"].m0
            > static.motion_response(sea).dofs["heave"].m0)


def test_calm_sea_gives_zero_motion(six_dof):
    response = six_dof.motion_response(SeaState(hs=0.0, tp=10.0))
    for dof in response.dofs.values():
        assert dof.m0 == 0.0
        assert dof.significant_amplitude == 0.0
        assert dof.zero_crossing_period is None


def test_band_that_misses_the_peak_is_refused():
    analysis = SeakeepingAnalysis(np.linspace(1.5, 3.0, 100), {"heave": np.ones(100)})
    with pytest.raises(ValueError, match="band"):
        analysis.motion_response(SeaState(hs=3.0, tp=14.0))


# --- extremes (conservation) ------------------------------------------------


def test_most_probable_maximum_satisfies_n_times_exceedance_equals_one(six_dof):
    extreme = six_dof.extreme_motion(SEA, exposure_hours=3.0)
    assert isinstance(extreme, MotionExtreme)
    for dof, record in extreme.dofs.items():
        n = record.n_cycles
        assert n == pytest.approx(3.0 * 3600.0 / record.zero_crossing_period, rel=1e-12)
        assert n * motion_exceedance(record.m0, record.most_probable_maximum) == pytest.approx(
            1.0, rel=1e-9)


def test_most_probable_maximum_hand_value(six_dof):
    record = six_dof.extreme_motion(SEA, exposure_hours=3.0).dofs["heave"]
    expected = math.sqrt(2.0 * record.m0 * math.log(record.n_cycles))
    assert record.most_probable_maximum == pytest.approx(expected, rel=1e-12)
    # sanity on magnitude: m0 = 9/16, so sigma = 0.75 m
    assert record.m0 == pytest.approx(9.0 / 16.0, rel=1e-9)


def test_longer_exposure_gives_larger_maximum(six_dof):
    short = six_dof.extreme_motion(SEA, 1.0).dofs["roll"].most_probable_maximum
    long = six_dof.extreme_motion(SEA, 24.0).dofs["roll"].most_probable_maximum
    assert long > short


@pytest.mark.parametrize("hours", [0.0, -1.0, float("nan"), float("inf")])
def test_invalid_exposure_is_refused(six_dof, hours):
    with pytest.raises(ValueError, match="exposure"):
        six_dof.extreme_motion(SEA, hours)


def test_exposure_shorter_than_one_cycle_is_refused(six_dof):
    with pytest.raises(ValueError, match="cycle"):
        six_dof.extreme_motion(SEA, exposure_hours=1.0e-4)


def test_calm_sea_extreme_is_zero(six_dof):
    record = six_dof.extreme_motion(SeaState(hs=0.0, tp=10.0), 3.0).dofs["heave"]
    assert record.most_probable_maximum == 0.0
    assert record.n_cycles is None


# --- operability (cross-check against the per-DOF function) ------------------

SCATTER = [
    {"hs": 1.0, "tp": 8.0, "probability": 0.4},
    {"hs": 2.0, "tp": 9.0, "probability": 0.3},
    {"hs": 3.0, "tp": 10.0, "probability": 0.2},
    {"hs": 5.0, "tp": 12.0, "probability": 0.1},
]


def test_single_dof_operability_matches_operability_analysis():
    rao = _resonant()
    analysis = SeakeepingAnalysis(FREQS, {"heave": rao})
    result = analysis.operability({"heave": 1.0}, SCATTER)
    reference = operability_analysis(FREQS, rao, SCATTER, {"heave": 1.0})
    assert isinstance(result, OperabilityResult)
    assert result.operability_pct == pytest.approx(reference["operability_pct"], rel=1e-12)
    assert result.per_dof["heave"]["operability_pct"] == pytest.approx(
        reference["operability_pct"], rel=1e-12)


def test_combined_operability_requires_every_dof(six_dof):
    # Significant amplitudes are c * Hs / 2: heave Hs/2 <= 1.1 -> Hs <= 2.2;
    # roll Hs <= 2.2; pitch 0.75 Hs <= 1.6 -> Hs <= 2.13. Hs 1 and 2 pass
    # (probability 0.7), Hs 3 and 5 fail on all three.
    limits = {"heave": 1.1, "roll": 2.2, "pitch": 1.6}
    result = six_dof.operability(limits, SCATTER)
    assert result.operability_pct == pytest.approx(70.0, rel=1e-9)
    for dof in limits:
        assert result.operability_pct <= result.per_dof[dof]["operability_pct"] + 1e-12
    governing = [row["governing_dofs"] for row in result.sea_state_results]
    assert governing[0] == [] and governing[1] == []
    assert set(governing[2]) == {"heave", "roll", "pitch"}


def test_combined_operability_is_the_intersection_of_per_dof_results(six_dof):
    limits = {"heave": 1.2, "roll": 3.0, "yaw": 1.0}
    result = six_dof.operability(limits, SCATTER)
    expected = 0.0
    for i, entry in enumerate(SCATTER):
        if all(result.per_dof[d]["sea_state_results"][i]["operable"] for d in limits):
            expected += entry["probability"]
    assert result.operability_pct == pytest.approx(expected * 100.0, rel=1e-12)


def test_operability_limit_for_missing_rao_is_refused(six_dof):
    analysis = SeakeepingAnalysis(FREQS, {"heave": _constant(1.0)})
    with pytest.raises(ValueError, match="no RAO"):
        analysis.operability({"roll": 2.0}, SCATTER)


def test_empty_limit_table_is_refused(six_dof):
    with pytest.raises(ValueError, match="limit"):
        six_dof.operability({}, SCATTER)


def test_not_evaluated_sea_states_bound_the_combined_result():
    freqs = np.linspace(0.6, 3.0, 200)
    analysis = SeakeepingAnalysis(freqs, {"heave": np.ones(200), "roll": np.ones(200)})
    scatter = [
        {"hs": 1.0, "tp": 6.0, "probability": 0.5},
        {"hs": 1.0, "tp": 20.0, "probability": 0.5},  # peak 0.31 rad/s, outside band
    ]
    result = analysis.operability({"heave": 10.0, "roll": 10.0}, scatter)
    assert result.operability_pct == pytest.approx(50.0)
    assert result.operability_upper_pct == pytest.approx(100.0)
    assert result.not_evaluated_pct == pytest.approx(50.0)
    assert result.sea_state_results[1]["operable"] is None
