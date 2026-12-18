"""Audit 4275, items 13 and 15. Exercise the public fatigue entry points."""

import math
import csv
from decimal import Decimal
from types import SimpleNamespace

import numpy as np
import pytest
from scipy.integrate import quad, trapezoid

from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
from digitalmodel.rao_spectral_fatigue.workflow import router as rao_router
from digitalmodel.spectral_fatigue.workflow import METHODS, router as spectral_router
from digitalmodel.structural.fatigue.scatter_fatigue import SeaStateEntry, scatter_fatigue_damage
from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve


SPECTRAL = "spectral_fatigue"
RAO = "rao_spectral_fatigue"
OMITTED = object()
GRID_MIN = 0.02 / (2 * math.pi)
GRID_MAX = 2.0 / (2 * math.pi)


def run_workflow(tmp_path, workflow, fractions, band=(0.0, 0.5), gains=(1.0, 1.0),
                 periods=None, second_location=None, state_inputs=None):
    states = []
    for i, fraction in enumerate(fractions):
        if state_inputs is not None:
            state = dict(state_inputs[i])
        elif workflow == RAO:
            state = {"wave_spectrum": {"Hs": 4.0, "Tp": periods[i] if periods else 10.0}}
        else:
            state = {"frequency_Hz": [0.04, 0.10, 0.20], "stress_psd_MPa2_Hz": [40, 1800, 120]}
        if fraction is not OMITTED:
            state["occurrence_fraction"] = fraction
        states.append(state)
    location = {"id": "hotspot", "sea_states": states}
    if workflow == RAO:
        location.update(rao_frequency_Hz=list(band), rao_stress_MPa_per_m=list(gains))
    settings = {
        "design_life_years": 25,
        "dff": 3,
        "sn_curve": {"slope": 3.0, "log_intercept": 12.164},
        "method": "narrow_band",
        "output_dir": str(tmp_path),
        "locations": [location],
    }
    if second_location is not None:
        settings["locations"].append({
            **location, "id": "second",
            "sea_states": [{**states[0], "occurrence_fraction": w} for w in second_location],
        })
    router = rao_router if workflow == RAO else spectral_router
    return router({workflow: settings})[workflow]


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
@pytest.mark.parametrize("fractions", [
    (OMITTED, OMITTED), (0.25, OMITTED), (0.0, OMITTED), (0.5, 0.5, 0.25),
    (0.0, 0.0), (True,), (False, 1.0), ("0.5", 0.5), (np.bool_(True),),
    (-0.25, 1.25), (1.25,), (math.nan,), (math.inf,), (-math.inf,), (None,),
    (np.timedelta64(1, "ns"),), (Decimal("1.00000000000000001"),),
    (Decimal("-1e-400"), 1), (Decimal("sNaN"),),
])
def test_invalid_exposure(tmp_path, workflow, fractions):
    with pytest.raises(ValueError, match="occurrence_fraction"):
        run_workflow(tmp_path, workflow, fractions)


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
def test_single_state_default_and_weighted_years(tmp_path, workflow):
    def damage(weights):
        return run_workflow(tmp_path, workflow, weights)["locations"][0]["annual_damage"]

    full = damage([1.0])
    assert full > 0
    assert damage([OMITTED]) == pytest.approx(full)
    assert damage([0.25, 0.75]) == pytest.approx(full)
    assert damage([Decimal("0.25"), np.int64(0)]) == pytest.approx(0.25 * full)
    assert damage([0.0, 0.25]) == pytest.approx(0.25 * full)
    assert damage([0.1] * 10) == pytest.approx(full)


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
def test_rounded_exposure_preserves_weighted_damage(tmp_path, workflow):
    weights = [0.3334, 0.3333, 0.3334]
    periods = [8.0, 10.0, 12.0]
    damages = [
        run_workflow(tmp_path, workflow, [1.0], periods=[period])["locations"][0]["annual_damage"]
        for period in periods
    ]
    result = run_workflow(tmp_path, workflow, weights, periods=periods)
    assert result["locations"][0]["annual_damage"] == sum(
        weight * damage for weight, damage in zip(weights, damages, strict=True)
    )


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
@pytest.mark.parametrize("weights", [
    (0.5, 0.5, math.ulp(1.0)), (0.5, 0.499), (0.5, 0.501),
    (0.5, math.nextafter(0.501, 1.0)), (0.5, 0.4989),
])
def test_workflow_accepts_rounded_or_partial_year(tmp_path, workflow, weights):
    result = run_workflow(tmp_path, workflow, weights)
    assert result["locations"][0]["annual_damage"] > 0


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
def test_workflow_rejects_total_above_rounding_tolerance(tmp_path, workflow):
    with pytest.raises(ValueError, match=r"occurrence_fraction.*(?:1e-3|0\.001)"):
        run_workflow(tmp_path, workflow, [0.5, 0.5011])


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
def test_each_location_has_its_own_year(tmp_path, workflow):
    result = run_workflow(tmp_path, workflow, [1.0], second_location=[0.25, 0.75])
    first, second = result["locations"]
    assert first["annual_damage"] == pytest.approx(second["annual_damage"])
    with pytest.raises(ValueError, match="second.*occurrence_fraction"):
        run_workflow(tmp_path, workflow, [1.0], second_location=[0.5, 0.75])


def scatter(states, frequencies=None):
    f = np.linspace(0.01, 0.5, 200) if frequencies is None else np.asarray(frequencies)
    return scatter_fatigue_damage(
        states, np.ones_like(f), PowerLawSNCurve(name="TestSN", A=1e12, m=3), f,
        method="narrow_band", wave_spectrum_func=lambda freq, hs, tp: np.ones_like(freq),
    )


@pytest.mark.parametrize("probabilities", [
    (-0.25, 1.25), (math.nan, 1.0), (math.inf, 0), (-math.inf, 1),
    (0.5, 0.502), (0.5, 0.498), (0.5, 0.4989), (0.5, 0.5011),
    (True, 0), (False, 1), (np.bool_(True), 0), ("0.5", 0.5), (object(), 0.5),
    (Decimal("1.00000000000000001"), 0), (Decimal("-1e-400"), 1),
])
def test_invalid_complete_scatter(probabilities):
    first, calm = probabilities
    with pytest.raises(ValueError, match="[Pp]robabilit"):
        scatter([SeaStateEntry(4, 10, first), SeaStateEntry(0, 10, calm)])


@pytest.mark.parametrize("weight", [np.timedelta64(1, "ns"), Decimal("1.00000000000000001")])
def test_invalid_single_scatter_probability(weight):
    with pytest.raises(ValueError, match="Probability must be a finite number"):
        scatter([SeaStateEntry(4, 10, weight)])


@pytest.mark.parametrize("calm", [0.4995, 0.5005, 0.499, 0.501])
def test_rounded_scatter_within_existing_tolerance_is_accepted(calm):
    # Published scatter tables are rounded; the existing +/- 1e-3 sum tolerance stays.
    result = scatter([SeaStateEntry(4, 10, 0.5), SeaStateEntry(0, 10, calm)])
    assert result.per_sea_state[0]["probability"] == 0.5


def test_scatter_single_state_default_and_multiple_omission():
    state = SeaStateEntry(4, 10)
    expected = scatter([SeaStateEntry(4, 10, np.int64(1))])
    result = scatter([state])
    assert result.total_damage == pytest.approx(expected.total_damage)
    assert result.per_sea_state[0]["probability"] == 1.0
    with pytest.raises(ValueError, match="[Pp]robabilit"):
        scatter([state, SeaStateEntry(0, 10, 0)])


@pytest.mark.parametrize("band", [(0.4, 0.5), (0.0, 0.003), (0, GRID_MIN), (GRID_MAX, 0.5)])
def test_unit_rao_needs_positive_width_overlap(tmp_path, band):
    with pytest.raises(ValueError, match="overlap"):
        run_workflow(tmp_path, RAO, [OMITTED], band=band)


@pytest.mark.parametrize("band,gains", [
    ((0.0, 0.5), (1.0, 1.0)),
    ((GRID_MIN, GRID_MAX), (1.0, 1.0)),
    ((0.08, 0.12), (1.0, 1.0)),
    ((0.08, 0.12), (1.0, 3.0)),
    ((0.08, math.nextafter(0.08, 1.0)), (1.0, 3.0)),
    ((0.0, 0.12), (1.0, 3.0)),
    ((0.12, 0.5), (3.0, 1.0)),
])
def test_reported_out_of_band_stress_variance(tmp_path, band, gains):
    periods = (8.0, 10.0)
    result = run_workflow(tmp_path, RAO, [0.5, 0.5], band, gains, periods)
    assert result["rao_continuation"] == "constant_endpoint"
    shares = result["locations"][0]["extrapolated_stress_variance_fractions"]
    assert len(shares) == len(periods)
    with open(result["results_csv"], encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    for share, period, row in zip(shares, periods, rows, strict=True):
        omega, wave = WaveSpectra().jonswap(hs=4, tp=period, gamma=3.3, freq_max=2.0, n_points=100)
        f = omega / (2 * np.pi)
        stress = np.interp(f, band, gains) ** 2 * wave * (2 * np.pi)
        assert f[[0, -1]] == pytest.approx([0.003183, 0.318310], abs=0.0000005)
        total = trapezoid(stress, f)
        assert float(row["rms_stress_MPa"]) ** 2 == pytest.approx(total, rel=1e-12)
        if gains == (1.0, 1.0):
            assert total == pytest.approx(1.0)
        lo, hi = max(f[0], band[0]), min(f[-1], band[-1])
        in_band, _ = quad(lambda x: np.interp(x, f, stress), lo, hi,
                          points=f[(f > lo) & (f < hi)], limit=len(f) + 1)
        expected = (total - in_band) / total
        assert 0.0 <= share <= 1.0
        assert share == pytest.approx(expected, abs=1e-12)
        if band == (0.08, 0.12) and gains == (1.0, 1.0) and period == 10.0:
            assert share == pytest.approx(0.3258479588766998, abs=1e-15)


@pytest.mark.parametrize("band,gains", [
    ((math.nan, 0.5), (1, 1)), ((0.0, math.inf), (1, 1)), ((0.0, 0.5), (1, math.nan)),
])
def test_rao_band_and_gain_must_be_finite(tmp_path, band, gains):
    with pytest.raises(ValueError, match="finite"):
        run_workflow(tmp_path, RAO, [OMITTED], band, gains)


# Decimal weights on both paths (#4453 P3). Decimal("NaN") and Decimal("sNaN")
# raise decimal.InvalidOperation, not ValueError, when compared with 0 and 1,
# so the scatter path needs its is_finite() guard to report them.
DECIMAL_NON_FINITE = [Decimal("NaN"), Decimal("Infinity"), Decimal("-Infinity"), Decimal("sNaN")]


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
def test_workflow_accepts_decimal_weight(tmp_path, workflow):
    def damage(weights):
        return run_workflow(tmp_path, workflow, weights)["locations"][0]["annual_damage"]

    assert damage([Decimal("0.5"), Decimal("0.5")]) == damage([0.5, 0.5])


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
def test_decimal_shares_weight_distinct_state_damages(tmp_path, workflow, monkeypatch):
    # Unit-width flat PSDs give the specified stress variances directly.
    # With unit RAO gain, stress variance equals wave variance (Hs**2 / 16).
    if workflow == RAO:
        inputs = [
            {"wave_spectrum": {"Hs": 4 * math.sqrt(variance), "Tp": 10}}
            for variance in (1, 3)
        ]
    else:
        inputs = [
            {"frequency_Hz": [0.0, 1.0], "stress_psd_MPa2_Hz": [variance, variance]}
            for variance in (1, 3)
        ]

    def synthetic_damage(moments, slope, intercept, duration):
        return SimpleNamespace(damage_per_year=2 * moments.m0)

    monkeypatch.setitem(METHODS, "narrow_band", synthetic_damage)
    result = run_workflow(
        tmp_path, workflow, [Decimal("0.25"), Decimal("0.75")], state_inputs=inputs,
    )
    # The synthetic full-year damages are 2 and 6, giving 1/4 * 2 + 3/4 * 6 = 5.
    assert result["locations"][0]["annual_damage"] == pytest.approx(5.0)


@pytest.mark.parametrize("workflow", [SPECTRAL, RAO])
@pytest.mark.parametrize("weight", DECIMAL_NON_FINITE, ids=str)
def test_workflow_rejects_non_finite_decimal_weight(tmp_path, workflow, weight):
    with pytest.raises(ValueError, match="occurrence_fraction"):
        run_workflow(tmp_path, workflow, [weight, 0.5])


def test_scatter_accepts_decimal_probability():
    def active_and_calm(share):
        return scatter([SeaStateEntry(4, 10, share), SeaStateEntry(0, 10, 0.5)],
                       frequencies=[0.125, 0.375])

    result = active_and_calm(Decimal("0.5"))
    assert result.per_sea_state[0]["probability"] == 0.5
    assert result.total_damage == active_and_calm(0.5).total_damage
    # A unit PSD over 1/4 Hz gives stress range 1. The S-N cutoff limits
    # the allowable cycles to 1e7 at that range (the power law gives 1e12).
    # The two-bin RMS frequency is sqrt((1**2 + 3**2) / 2) / 8 Hz.
    full_damage = (25 * 365.25 * 86400) * (math.sqrt(5) / 8) / 1e7
    assert result.total_damage == pytest.approx(0.5 * full_damage, rel=1e-12)
    assert result.per_sea_state[1]["damage"] == 0.0


@pytest.mark.parametrize("probability", DECIMAL_NON_FINITE, ids=str)
def test_scatter_rejects_non_finite_decimal_probability(probability):
    with pytest.raises(ValueError, match="[Pp]robabilit"):
        scatter([SeaStateEntry(4, 10, probability), SeaStateEntry(0, 10, 0.5)])
