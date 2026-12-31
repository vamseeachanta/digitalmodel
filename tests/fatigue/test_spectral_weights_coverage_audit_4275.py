"""Audit 4275, items 13 and 15. Exercise the public fatigue entry points."""

import csv
import math
from decimal import Decimal

import numpy as np
import pytest
from scipy.integrate import quad, trapezoid

from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
from digitalmodel.rao_spectral_fatigue.workflow import router as rao_router
from digitalmodel.spectral_fatigue.workflow import router as spectral_router
from digitalmodel.structural.fatigue.scatter_fatigue import SeaStateEntry, scatter_fatigue_damage
from digitalmodel.structural.fatigue.sn_curves import PowerLawSNCurve


SPECTRAL = "spectral_fatigue"
RAO = "rao_spectral_fatigue"
OMITTED = object()
GRID_MIN = 0.02 / (2 * math.pi)
# Qualified response grid of the RAO caller (#4094, PRO-93): 8 rad/s, 400 points.
GRID_MAX = 8.0 / (2 * math.pi)


def run_workflow(tmp_path, workflow, fractions, band=(0.0, 0.5), gains=(1.0, 1.0),
                 periods=None, second_location=None):
    states = []
    for i, fraction in enumerate(fractions):
        if workflow == RAO:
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


def scatter(states):
    f = np.linspace(0.01, 0.5, 200)
    return scatter_fatigue_damage(
        states, np.ones_like(f), PowerLawSNCurve(name="TestSN", A=1e12, m=3), f,
        method="narrow_band", wave_spectrum_func=lambda freq, hs, tp: np.ones_like(freq),
    )


@pytest.mark.parametrize("probabilities", [
    (-0.25, 1.25), (math.nan, 1.0), (math.inf, 0), (-math.inf, 1),
    (0.5, 0.502), (0.5, 0.498), (0.5, 0.4989), (0.5, 0.5011),
    (True, 0), (False, 1), (np.bool_(True), 0), ("0.5", 0.5), (object(), 0.5),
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


@pytest.mark.parametrize("band", [(1.3, 1.5), (0.0, 0.003), (0, GRID_MIN), (GRID_MAX, 1.5)])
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
        omega, wave = WaveSpectra().jonswap(hs=4, tp=period, gamma=3.3, freq_max=8.0, n_points=400)
        grid = omega / (2 * np.pi)
        assert grid[[0, -1]] == pytest.approx([0.003183, 1.273240], abs=0.0000005)
        lo, hi = max(grid[0], band[0]), min(grid[-1], band[-1])
        if gains[0] != gains[1]:
            # Independent adaptive integration of the continuous JONSWAP.
            scale = 1 / trapezoid(_jonswap_shape(omega, period, 3.3), omega)

            def stress(f):
                return (np.interp(f, band, gains)**2 * 2 * np.pi * scale
                        * _jonswap_shape(2 * np.pi * f, period, 3.3))

            total, _ = quad(stress, grid[0], grid[-1], points=[lo, hi, 1 / period],
                            epsabs=1e-12, epsrel=1e-12)
            in_band, _ = quad(stress, lo, hi, points=[1 / period], epsabs=1e-12, epsrel=1e-12)
        else:
            # Constant gain retains the original piecewise-linear wave PSD.
            psd = wave * 2 * np.pi
            total = trapezoid(psd, grid)
            assert total == pytest.approx(1.0)
            in_band, _ = quad(lambda x: np.interp(x, grid, psd), lo, hi,
                              points=grid[(grid > lo) & (grid < hi)], limit=len(grid) + 1)
        assert float(row["rms_stress_MPa"]) ** 2 == pytest.approx(total, rel=1e-12)
        expected = (total - in_band) / total
        assert 0.0 <= share <= 1.0
        assert share == pytest.approx(expected, abs=1e-12)
        if band == (0.08, 0.12) and gains == (1.0, 1.0) and period == 10.0:
            # Re-pinned for the 8 rad/s response grid (#4094); 0.32585 on the legacy grid.
            assert share == pytest.approx(0.331177998525758, abs=1e-15)


@pytest.mark.parametrize("band,gains", [
    ((math.nan, 0.5), (1, 1)), ((0.0, math.inf), (1, 1)), ((0.0, 0.5), (1, math.nan)),
])
def test_rao_band_and_gain_must_be_finite(tmp_path, band, gains):
    with pytest.raises(ValueError, match="finite"):
        run_workflow(tmp_path, RAO, [OMITTED], band, gains)


def _pm_screen(tmp_path):
    return {
        "design_life_years": 20, "dff": 1, "method": "narrow_band",
        "sn_curve": {"slope": 3, "log_intercept": 12}, "output_dir": str(tmp_path),
        "locations": [{
            "rao_frequency_Hz": [0, 0.2, 0.4], "rao_stress_MPa_per_m": [10, 10, 0],
            "sea_states": [{"wave_spectrum": {"type": "pierson_moskowitz", "Hs": 2, "Tp": 8}}],
        }],
    }


@pytest.mark.parametrize("freq,gains,hs,tp,years,change", [
    # Independent PM quadrature gives 20.73 years. The RAO peak lies mostly
    # above the 1.273 Hz wave cutoff, so the cutoff doubling refuses the grid.
    ([0, 1.25, 1.5, 1.75], [18, 18, 90, 0], 1, 3, 25, 0.239157924),
])
def test_unqualified_rao_never_publishes_pass(tmp_path, freq, gains, hs, tp, years, change):
    from digitalmodel.rao_spectral_fatigue.workflow import _checked_response

    settings = _pm_screen(tmp_path)
    settings["design_life_years"] = years
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=freq, rao_stress_MPa_per_m=gains)
    wave = loc["sea_states"][0]["wave_spectrum"]
    wave.update(Hs=hs, Tp=tp)
    # Compare the larger of separate spacing and cutoff changes.
    _, _, _, delta = _checked_response(freq, gains, wave, "test", 3, "narrow_band")
    assert delta == pytest.approx(change, abs=1e-8)
    with pytest.raises(ValueError, match="grid"):
        rao_router({RAO: settings})
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize("field,bad", [
    ("rao_frequency_Hz", [-0.1, 0.2, 0.4]), ("rao_frequency_Hz", [False, 0.2, 0.4]),
    ("rao_stress_MPa_per_m", [10, False, 0]), ("Hs", True), ("dff", True),
    ("design_life_years", True), ("gamma", True), ("Tp", True),
    ("slope", 0), ("slope", True), ("slope", math.nan),
    ("log_intercept", math.nan), ("log_intercept", 1e12), ("log_intercept", True),
    ("locations", [None]), ("sea_states", [None]),
    ("rao_stress_MPa_per_m", [10, None, 0]), ("gamma", None),
    ("rao_stress_MPa_per_m", [10, np.timedelta64(1, "ns"), 0]), ("Hs", np.timedelta64(1, "ns")),
    ("rao_frequency_Hz", [0, np.bool_(True), 0.4]), ("Tp", 1 + 1j),
    ("rao_stress_MPa_per_m", [10, "1e", 0]),
    ("rao_stress_MPa_per_m", [10, np.ma.masked, 0]),
    ("rao_frequency_Hz", [0, np.datetime64("2026-01-01"), 0.4]),
    ("Hs", np.ma.masked), ("Tp", np.datetime64("NaT")),
    ("gamma", np.bool_(True)), ("slope", np.timedelta64(3, "D")),
])
def test_rao_refuses_invalid_fields_before_screening(tmp_path, field, bad):
    settings = _pm_screen(tmp_path)
    loc = settings["locations"][0]
    wave = loc["sea_states"][0]["wave_spectrum"]
    if field == "gamma":
        wave["type"] = "jonswap"
    target = next(mapping for mapping in (settings, loc, settings["sn_curve"], wave)
                  if field in mapping or (mapping is wave and field == "gamma"))
    target[field] = bad
    with pytest.raises(ValueError, match=field):
        rao_router({RAO: settings})
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize("freq,years,life", [
    # Continuous PM quadrature with trapezoidal normalisation on 0.02–8 rad/s.
    ([0, 0.1243, 0.125, 0.1257, 0.4], 75, 49.131728),
    ([0, 0.124, 0.126, 0.128, 0.4], 30, 24.828086),
])
def test_rao_peak_between_wave_points_is_resolved(tmp_path, freq, years, life):
    settings = _pm_screen(tmp_path)
    settings["design_life_years"] = years
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=freq, rao_stress_MPa_per_m=[10, 10, 80, 10, 0])
    result = rao_router({RAO: settings})[RAO]
    (summary,) = result["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(life, abs=0.0001)
    assert summary["grid_qualified"] and max(summary["grid_doubling_damage_changes"]) < 0.01
    assert summary["passes"] is False
    with open(result["summary_csv"], encoding="utf-8", newline="") as stream:
        (row,) = list(csv.DictReader(stream))
    assert row["passes"] == "False"


@pytest.mark.parametrize("tp,gamma,peak,years,life,passes", [
    # Linear interpolation across a sharp JONSWAP peak gave a false pass.
    (20.0, 7.0, 0.0516, 4.7, 4.651741, False),
    (15.0, 3.3, 1 / 15 + 0.0016, 8.0, 8.386678, True),
    (12.0, 3.3, 1 / 12 + 0.0016, 9.0, 9.177504, True),
])
def test_rao_peak_on_sharp_spectrum_uses_spectrum_density(
        tmp_path, tp, gamma, peak, years, life, passes):
    settings = _pm_screen(tmp_path)
    settings["design_life_years"] = years
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=[0, peak - 0.0005, peak, peak + 0.0005, 0.2],
               rao_stress_MPa_per_m=[1, 1, 100, 1, 0])
    loc["sea_states"][0]["wave_spectrum"] = {"type": "jonswap", "Hs": 4, "Tp": tp, "gamma": gamma}
    (summary,) = rao_router({RAO: settings})[RAO]["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(life, abs=0.000001)
    assert summary["grid_qualified"] is True
    assert summary["passes"] is passes


def test_rao_flat_plateau_on_sharp_spectrum_is_resolved(tmp_path):
    """Round 4 review case: a flat 25 MPa/m plateau across a sharp JONSWAP peak.

    Only sloped intervals were subdivided, so the plateau kept the wave grid
    and gave 20.241319 years, a qualified pass (spacing change 0.99 %).
    Gauss-Legendre quadrature of the continuous JONSWAP times the squared
    RAO, normalised by the trapezoid m0 on 0.02-8 rad/s, gives m0 104.671378,
    m2 10.365136 and 19.642162 years.
    """
    settings = _pm_screen(tmp_path)
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=[0, 0.046, 0.049, 0.051, 0.054, 0.2],
               rao_stress_MPa_per_m=[1, 1, 25, 25, 1, 0])
    loc["sea_states"][0]["wave_spectrum"] = {"type": "jonswap", "Hs": 2.85, "Tp": 20, "gamma": 7}
    result = rao_router({RAO: settings})[RAO]
    (summary,) = result["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(19.642162, abs=0.000001)
    assert summary["grid_qualified"] is True
    assert summary["passes"] is False
    with open(result["summary_csv"], encoding="utf-8", newline="") as stream:
        (row,) = list(csv.DictReader(stream))
    assert row["passes"] == "False"


@pytest.mark.parametrize("freq,hs,gamma,life", [
    # Earlier 25 MPa/m resonances on a 20 s JONSWAP. Fixed subdivisions
    # missed the peak even though the wave-spacing check changed by <1%.
    ([0, 0.035, 0.042, 0.089, 0.15], 2.16, 7, 19.865010),
    ([0, 0.032, 0.045, 0.091, 0.15], 2.15, 3.3, 19.864271),
])
def test_rao_resonance_is_resolved(tmp_path, freq, hs, gamma, life):
    settings = _pm_screen(tmp_path)
    loc = settings["locations"][0]
    # NumPy integer gains are accepted as numbers.
    loc.update(rao_frequency_Hz=freq,
               rao_stress_MPa_per_m=[np.int32(g) for g in (1, 1, 25, 1, 0)])
    wave = {"type": "jonswap", "Hs": hs, "Tp": 20, "gamma": gamma}
    loc["sea_states"][0]["wave_spectrum"] = wave
    result = rao_router({RAO: settings})[RAO]
    (summary,) = result["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(life, abs=0.000001)
    assert summary["grid_qualified"] is True
    assert summary["passes"] is False
    with open(result["summary_csv"], encoding="utf-8", newline="") as stream:
        (row,) = list(csv.DictReader(stream))
    assert row["passes"] == "False"


@pytest.mark.parametrize("years,passes", [(0.01, True), (20, True), (380, False)])
def test_rao_ten_second_resonance_uses_resolved_life(tmp_path, years, passes):
    # Synthetic #8919 case. Wave samples alone gave 389.09 and 376.94 years
    # at 400 and 799 points. Integrating H² times the JONSWAP shape between
    # knots (400-point Hs normalisation) gives m0 = 43.680803 MPa² and
    # m2 = 0.408749717 MPa² Hz². Bendat narrow-band life is 377.22938 years.
    settings = _pm_screen(tmp_path)
    settings["design_life_years"] = years
    settings["sn_curve"]["log_intercept"] = 13
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=[0, 0.08, 0.1, 0.105, 0.2],
               rao_stress_MPa_per_m=[0, 11, 25, 4, 0])
    loc["sea_states"][0]["wave_spectrum"] = {"type": "jonswap", "Hs": 2, "Tp": 10}

    result = rao_router({RAO: settings})[RAO]
    (summary,) = result["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(377.229377, abs=1e-6)
    assert summary["grid_qualified"] is True
    assert summary["passes"] is passes
    with open(result["summary_csv"], encoding="utf-8", newline="") as stream:
        (row,) = list(csv.DictReader(stream))
    assert row["passes"] == str(passes)


def test_unresolved_rao_quadrature_is_not_qualified(tmp_path, monkeypatch):
    """Two low orders disagree by more than 0.1% but less than the 1% grid limit."""
    import digitalmodel.rao_spectral_fatigue.workflow as module

    monkeypatch.setattr(module, "QUADRATURE_ORDER", 4)
    freq, gains = [0, 0.046, 0.049, 0.051, 0.054, 0.2], [1, 1, 25, 25, 1, 0]
    wave = {"type": "jonswap", "Hs": 2.85, "Tp": 20, "gamma": 7}
    _, _, resolution, grid = module._checked_response(freq, gains, wave, "t", 3, "narrow_band")
    assert 0.001 < resolution < 0.01 and grid < 0.01
    settings = _pm_screen(tmp_path)
    settings["design_life_years"] = 19
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=freq, rao_stress_MPa_per_m=gains)
    loc["sea_states"][0]["wave_spectrum"] = wave
    with pytest.raises(ValueError, match="grid"):
        rao_router({RAO: settings})
    assert not list(tmp_path.glob("*.csv"))
    settings["design_life_years"] = 20
    (summary,) = rao_router({RAO: settings})[RAO]["locations"]
    assert summary["quadrature_damage_changes"] == pytest.approx([resolution])
    assert summary["grid_qualified"] is False
    assert summary["passes"] is False


def _jonswap_shape(w, tp, gamma):
    """Unnormalised JONSWAP shape in omega, written out here.

    Same shape and sigma 0.07/0.09 as the published JONSWAP in the DNV Bladed
    theory manual, "Wave Spectra" (Goda 1979 form); the equation number in
    DNV-RP-C205 is not confirmed and is not cited.
    """
    wp = 2 * math.pi / tp
    sigma = np.where(w <= wp, 0.07, 0.09)
    return w**-5 * np.exp(-1.25 * (wp / w) ** 4) * gamma ** np.exp(
        -((w - wp) ** 2) / (2 * sigma**2 * wp**2))


@pytest.mark.parametrize("kind,gamma", [
    ("pierson_moskowitz", 1), ("bretschneider", 1), ("jonswap", 7),
])
def test_rao_moments_use_continuous_spectrum_between_knots(kind, gamma):
    from digitalmodel.rao_spectral_fatigue.workflow import _stress_psd_from_rao

    freq = [0, 0.0511, 0.0516, 0.0521, 0.2]
    gains = [1, 1, 100, 1, 0]
    wave = {"type": kind, "Hs": 4, "Tp": 20, "gamma": gamma}
    moments, _ = _stress_psd_from_rao(freq, gains, wave, "t")
    omega = np.linspace(0.02, 8, 400)
    scale = 1 / trapezoid(_jonswap_shape(omega, 20, gamma), omega)
    points = 2 * np.pi * np.array([0.05, *freq[1:]])
    for j in (0, 1, 2, 4):
        def integrand(w):
            return w**j * np.interp(w / (2 * np.pi), freq, gains)**2 * _jonswap_shape(w, 20, gamma)

        expected, _ = quad(integrand, 0.02, 8, points=points, epsrel=1e-12)
        assert getattr(moments, f"m{j}") == pytest.approx(scale * expected, rel=1e-11)


@pytest.mark.parametrize("freq,hs,slope,intercept,m0,m2,life", [
    ([0, 0.039, 0.134, 0.164], 2.273, 5, 15.606, 128.161270358, 16.8702489945, 19.801604041),
    ([0, 0.045, 0.24, 0.27], 1.933, 3, 12, 92.431105909, 12.9773098092, 19.878986346),
])
def test_rao_wide_plateau_does_not_hide_the_wave_peak(
        tmp_path, freq, hs, slope, intercept, m0, m2, life):
    from digitalmodel.rao_spectral_fatigue.workflow import _stress_psd_from_rao

    # Independent adaptive integration of H² S and omega² H² S split at
    # the knots and 2*pi/Tp, with the 400-point trapezoidal wave normalisation.
    settings = _pm_screen(tmp_path)
    settings["sn_curve"] = {"slope": np.int32(slope), "log_intercept": intercept}
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=freq, rao_stress_MPa_per_m=list(np.int32([0, 20, 20, 0])))
    loc["sea_states"][0]["wave_spectrum"] = {
        "type": "jonswap", "Hs": hs, "Tp": np.int32(20), "gamma": 7,
    }
    result = rao_router({RAO: settings})[RAO]
    (summary,) = result["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(life, abs=1e-8)
    # A correct damage value alone could hide compensating moment errors.
    moments, _ = _stress_psd_from_rao(
        freq, loc["rao_stress_MPa_per_m"], loc["sea_states"][0]["wave_spectrum"], "plateau",
    )
    assert moments.m0 == pytest.approx(m0, rel=1e-10)
    assert moments.m2 == pytest.approx(m2, rel=1e-10)
    rate = math.sqrt(m2 / m0) / (2 * math.pi)
    damage = rate * (8 * m0)**(slope / 2) * math.gamma(1 + slope / 2) * 31557600 / 10**intercept
    assert summary["annual_damage"] == pytest.approx(damage, rel=1e-10)
    assert summary["grid_qualified"] is True
    assert summary["passes"] is False
    with open(result["summary_csv"], encoding="utf-8", newline="") as stream:
        (row,) = list(csv.DictReader(stream))
    assert row["passes"] == "False"


@pytest.mark.parametrize("field", ["rao_frequency_Hz", "rao_stress_MPa_per_m"])
def test_rao_missing_column(tmp_path, field):
    settings = _pm_screen(tmp_path)
    del settings["locations"][0][field]
    with pytest.raises(ValueError, match=field):
        rao_router({RAO: settings})


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "ns"),
    np.datetime64("2026-01-01"), 1+2j, "1e",
])
@pytest.mark.parametrize("field", [
    "frequency_Hz", "stress_psd_MPa2_Hz", "slope", "log_intercept", "design_life_years", "dff",
])
def test_plain_spectral_refuses_invalid_inputs_before_moments(tmp_path, field, bad):
    state = {"frequency_Hz": [0.04, 0.10, 0.20], "stress_psd_MPa2_Hz": [40, 1800, 120]}
    settings = _pm_screen(tmp_path)
    settings["locations"] = [{"sea_states": [state]}]
    if field in state:
        state[field][1] = bad
    elif field in settings["sn_curve"]:
        settings["sn_curve"][field] = bad
    else:
        settings[field] = bad
    with pytest.raises(ValueError, match=field):
        spectral_router({SPECTRAL: settings})
    assert not list(tmp_path.glob("*.csv"))


def test_study_integrates_the_same_rao_on_each_wave_grid():
    from scripts.studies.response_grid_convergence import grid, rao_fatigue

    with grid(8, 400):
        base = rao_fatigue(np.int32(5))
        assert rao_fatigue(5, "zero") < base
        with pytest.raises((ValueError, TypeError), match="Tp"):
            rao_fatigue(np.timedelta64(5, "s"))
        with pytest.raises(ValueError, match="continuation"):
            rao_fatigue(5, None)
    with grid(2, 100):
        assert rao_fatigue(5) > 1.1 * base


@pytest.mark.parametrize("field", ["sn_slope", "sn_intercept", "design_life_years", "dff"])
def test_location_rejects_non_numeric_parameters(field):
    from digitalmodel.spectral_fatigue.workflow import METHODS, _evaluate_location

    location = {"sea_states": [{"frequency_Hz": [0.1, 0.2], "stress_psd_MPa2_Hz": [1, 1]}]}
    values = dict(sn_slope=3, sn_intercept=12, design_life_years=1, dff=1)
    values[field] = np.bool_(True)
    with pytest.raises((ValueError, TypeError), match=field):
        _evaluate_location(location, METHODS["narrow_band"], "narrow_band", **values)
