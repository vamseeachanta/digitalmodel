"""Audit 4275, items 13 and 15. Exercise the public fatigue entry points."""

import csv
import math
from decimal import Decimal

import numpy as np
import pytest
from scipy.integrate import quad, trapezoid

from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
from digitalmodel.rao_spectral_fatigue.workflow import _resolved_subdivisions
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
        # A sloped two-knot RAO adds both knots and the resolved number of
        # interior points (at least 15).
        if gains[0] != gains[1]:
            parts, _ = _resolved_subdivisions(
                list(band), list(gains), {"Hs": 4, "Tp": period}, "t", 3.0, "narrow_band")
            assert parts >= 32
            extra = np.linspace(band[0], band[1], parts + 1)
            f = np.union1d(grid, extra[(extra > grid[0]) & (extra < grid[-1])])
            # The JONSWAP itself at every point (``_jonswap_shape``), scaled
            # by the trapezoid normalisation on the grid.
            grid_wave = _jonswap_shape(2 * np.pi * f, period, 3.3) * (
                4**2 / 16 / trapezoid(_jonswap_shape(omega, period, 3.3), omega))
        else:
            f, grid_wave = grid, wave
        stress = np.interp(f, band, gains) ** 2 * grid_wave * (2 * np.pi)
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
    ([0, 1.25, 1.5, 1.75], [18, 18, 90, 0], 1, 3, 25, 0.23915),
])
def test_unqualified_rao_never_publishes_pass(tmp_path, freq, gains, hs, tp, years, change):
    from digitalmodel.rao_spectral_fatigue.workflow import _grid_doubling_change

    settings = _pm_screen(tmp_path)
    settings["design_life_years"] = years
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=freq, rao_stress_MPa_per_m=gains)
    wave = loc["sea_states"][0]["wave_spectrum"]
    wave.update(Hs=hs, Tp=tp)
    # Compare the larger of separate spacing and cutoff changes.
    delta = _grid_doubling_change(freq, gains, wave, "test", 3, "narrow_band")
    assert delta == pytest.approx(change, abs=0.0001)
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
    # Review case of round 2: a resonance narrower than the 0.00318 Hz wave
    # spacing. The wave grid alone gave 84.8683 years and a false pass.
    # Gauss-Legendre quadrature of the continuous PM, normalised by the
    # trapezoid m0 on 0.02-8 rad/s, gives 49.131728 years (-0.023 %).
    ([0, 0.1243, 0.125, 0.1257, 0.4], 75, 49.12033),
    # Round 1 case; it was refused as unconverged (0.89 damage change). With
    # the knots on the grid it converges; independent quadrature 24.828086
    # years (-0.035 %).
    ([0, 0.124, 0.126, 0.128, 0.4], 30, 24.81933),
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


@pytest.mark.parametrize("tp,gamma,peak,years,life,expected,passes", [
    # Round 3 review case: a resonance between wave points on a sharp JONSWAP.
    # Linear interpolation of S_wave gave 4.809386 years, a qualified pass.
    # Gauss-Legendre quadrature of the continuous JONSWAP, normalised by the
    # trapezoid m0 on 0.02-8 rad/s, gives 4.651741 years; the code gives
    # 4.650806 (-0.020 %), so the 4.7-year design life fails.
    (20.0, 7.0, 0.0516, 4.7, 4.650806, 4.651741, False),
    # Ordinary resonances 0.0016 Hz above the peak, gamma 3.3. Linear
    # interpolation refused them as unconverged; independent 8.386678 and
    # 9.177504 years.
    (15.0, 3.3, 1 / 15 + 0.0016, 8.0, 8.385127, 8.386678, True),
    (12.0, 3.3, 1 / 12 + 0.0016, 9.0, 9.175832, 9.177504, True),
])
def test_rao_peak_on_sharp_spectrum_uses_spectrum_density(
        tmp_path, tp, gamma, peak, years, life, expected, passes):
    settings = _pm_screen(tmp_path)
    settings["design_life_years"] = years
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=[0, peak - 0.0005, peak, peak + 0.0005, 0.2],
               rao_stress_MPa_per_m=[1, 1, 100, 1, 0])
    loc["sea_states"][0]["wave_spectrum"] = {"type": "jonswap", "Hs": 4, "Tp": tp, "gamma": gamma}
    (summary,) = rao_router({RAO: settings})[RAO]["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(life, abs=0.000001)
    assert summary["fatigue_life_years"] == pytest.approx(expected, rel=0.01)
    assert summary["grid_qualified"] is True
    assert summary["passes"] is passes


def test_rao_flat_plateau_on_sharp_spectrum_is_resolved(tmp_path):
    """Round 4 review case: a flat 25 MPa/m plateau across a sharp JONSWAP peak.

    Only sloped intervals were subdivided, so the plateau kept the wave grid
    and gave 20.241319 years, a qualified pass (spacing change 0.99 %).
    Gauss-Legendre quadrature of the continuous JONSWAP times the squared
    RAO, normalised by the trapezoid m0 on 0.02-8 rad/s, gives m0 104.671378,
    m2 10.365136 and 19.642162 years; the code gives 19.639617 (-0.013 %).
    """
    settings = _pm_screen(tmp_path)
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=[0, 0.046, 0.049, 0.051, 0.054, 0.2],
               rao_stress_MPa_per_m=[1, 1, 25, 25, 1, 0])
    loc["sea_states"][0]["wave_spectrum"] = {"type": "jonswap", "Hs": 2.85, "Tp": 20, "gamma": 7}
    result = rao_router({RAO: settings})[RAO]
    (summary,) = result["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(19.639617, abs=0.000001)
    assert summary["fatigue_life_years"] == pytest.approx(19.642162, rel=0.005)
    assert summary["grid_qualified"] is True
    assert summary["passes"] is False
    with open(result["summary_csv"], encoding="utf-8", newline="") as stream:
        (row,) = list(csv.DictReader(stream))
    assert row["passes"] == "False"


@pytest.mark.parametrize("freq,hs,gamma,life,expected,old", [
    # Round 5 review cases: a 25 MPa/m resonance on a Tp 20 s JONSWAP. With 16
    # subdivisions per RAO interval the code gave 20.203250 and 20.146418
    # years, qualified passes; halving the spacing changed the damage by only
    # 0.79 % and 0.94 %. Gauss-Legendre quadrature of the continuous JONSWAP,
    # normalised by the trapezoid m0 on 0.02-8 rad/s, gives 19.865010 and
    # 19.864271 years. The subdivisions are now doubled to 128 (successive
    # change 0.041 % and 0.032 %), giving 19.865586 (+0.003 %) and 19.866323
    # (+0.010 %), so the 20-year design life fails.
    ([0, 0.035, 0.042, 0.089, 0.15], 2.16, 7, 19.865586, 19.865010, 20.203250),
    ([0, 0.032, 0.045, 0.091, 0.15], 2.15, 3.3, 19.866323, 19.864271, 20.146418),
])
def test_rao_resonance_is_refined_until_resolved(tmp_path, freq, hs, gamma, life, expected, old):
    from digitalmodel.rao_spectral_fatigue.workflow import _damage_per_year, _resolved_subdivisions

    settings = _pm_screen(tmp_path)
    loc = settings["locations"][0]
    # NumPy integer gains are accepted as numbers.
    loc.update(rao_frequency_Hz=freq,
               rao_stress_MPa_per_m=[np.int32(g) for g in (1, 1, 25, 1, 0)])
    wave = {"type": "jonswap", "Hs": hs, "Tp": 20, "gamma": gamma}
    loc["sea_states"][0]["wave_spectrum"] = wave
    gains = [1, 1, 25, 1, 0]
    assert 1 / _damage_per_year(freq, gains, wave, "t", 3, "narrow_band",
                                knot_subdivisions=16) == pytest.approx(old, abs=0.000001)
    parts, change = _resolved_subdivisions(freq, gains, wave, "t", 3, "narrow_band")
    assert parts == 128 and change < 0.001
    result = rao_router({RAO: settings})[RAO]
    (summary,) = result["locations"]
    assert summary["fatigue_life_years"] == pytest.approx(life, abs=0.000001)
    assert summary["fatigue_life_years"] == pytest.approx(expected, rel=0.0002)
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
    assert summary["fatigue_life_years"] == pytest.approx(377.22938, rel=0.001)
    assert summary["grid_qualified"] is True
    assert summary["passes"] is passes
    with open(result["summary_csv"], encoding="utf-8", newline="") as stream:
        (row,) = list(csv.DictReader(stream))
    assert row["passes"] == str(passes)


def test_unresolved_rao_subdivisions_are_not_qualified(tmp_path, monkeypatch):
    """A resonance still changing at the subdivision cap refuses qualification."""
    import digitalmodel.rao_spectral_fatigue.workflow as module

    # Stop the refinement at 32 subdivisions: the round 5 case still changes
    # by 1.42 % there (20.203250 -> 19.919837 years).
    monkeypatch.setattr(module, "MAX_KNOT_SUBDIVISIONS", 32)
    freq, gains = [0, 0.035, 0.042, 0.089, 0.15], [1, 1, 25, 1, 0]
    wave = {"type": "jonswap", "Hs": 2.16, "Tp": 20, "gamma": 7}
    parts, change = module._resolved_subdivisions(freq, gains, wave, "t", 3, "narrow_band")
    assert parts == 32 and change == pytest.approx(0.014228, abs=0.000001)
    settings = _pm_screen(tmp_path)
    settings["design_life_years"] = 19
    loc = settings["locations"][0]
    loc.update(rao_frequency_Hz=freq, rao_stress_MPa_per_m=gains)
    loc["sea_states"][0]["wave_spectrum"] = wave
    with pytest.raises(ValueError, match="grid"):
        rao_router({RAO: settings})
    assert not list(tmp_path.glob("*.csv"))


def test_rao_points_subdivide_every_interval_unless_constant():
    from digitalmodel.rao_spectral_fatigue.workflow import _rao_points

    # Constant RAO: no added points, the fixed-gain screening grid.
    assert _rao_points([0, 0.1, 0.4], [5, 5, 5], 16).size == 0
    # Varying RAO: both knots-and-interior of every interval, flat ones included.
    pts = _rao_points([0, 0.1, 0.2, 0.4], [1, 1, 3, 3], 4)
    assert pts == pytest.approx([0, 0.025, 0.05, 0.075, 0.1, 0.125, 0.15, 0.175,
                                 0.2, 0.25, 0.3, 0.35, 0.4])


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


def test_rao_psd_uses_spectrum_density_between_wave_points():
    from digitalmodel.rao_spectral_fatigue.workflow import _stress_psd_from_rao

    freq = [0, 0.0511, 0.0516, 0.0521, 0.2]
    f, psd, _ = _stress_psd_from_rao(
        freq, [1, 1, 100, 1, 0], {"type": "jonswap", "Hs": 4, "Tp": 20, "gamma": 7}, "t")
    omega, wave = WaveSpectra().jonswap(hs=4, tp=20, gamma=7, freq_max=8.0, n_points=400)
    keep = np.array(f) < 0.2  # nonzero gain
    f = np.array(f)[keep]
    s_wave = np.array(psd)[keep] / np.interp(f, freq, [1, 1, 100, 1, 0]) ** 2
    on_grid = np.isin(f, omega / (2 * np.pi))
    # On the wave grid: the generator's own density, in m^2/Hz.
    grid_keep = omega / (2 * np.pi) < 0.2
    assert s_wave[on_grid] == pytest.approx(wave[grid_keep] * 2 * np.pi, rel=1e-12)
    # Between grid points: the JONSWAP shape with the grid's normalisation.
    factor = 1.0 / trapezoid(_jonswap_shape(omega, 20, 7), omega)
    expected = _jonswap_shape(2 * np.pi * f[~on_grid], 20, 7) * factor * 2 * np.pi
    assert s_wave[~on_grid] == pytest.approx(expected, rel=1e-12)
    # At the RAO peak the true density is not the linear one.
    peak = f == 0.0516
    linear = np.interp(f[peak], omega / (2 * np.pi), wave * 2 * np.pi)
    assert s_wave[peak] != pytest.approx(linear, rel=0.01)


@pytest.mark.parametrize("kind", ["pierson_moskowitz", "bretschneider"])
def test_rao_psd_spectrum_kinds_take_the_generator_shape(kind):
    from digitalmodel.rao_spectral_fatigue.workflow import _stress_psd_from_rao

    f, psd, _ = _stress_psd_from_rao(
        [0, 0.1243, 0.125, 0.1257, 0.4], [1, 1, 1, 1, 1],
        {"type": kind, "Hs": 2, "Tp": 8}, "t")
    # A flat RAO adds no points: the PSD is the generator's grid exactly.
    omega, wave = getattr(WaveSpectra(), kind)(hs=2, tp=8, freq_max=8.0, n_points=400)
    assert np.array(f) == pytest.approx(omega / (2 * np.pi), rel=1e-15)
    assert np.array(psd) == pytest.approx(wave * 2 * np.pi, rel=1e-15)
    f, psd, _ = _stress_psd_from_rao(
        [0, 0.1243, 0.125, 0.1257, 0.4], [1, 1, 3, 1, 1],
        {"type": kind, "Hs": 2, "Tp": 8}, "t")
    wp = 2 * math.pi / 8
    w = 2 * np.pi * np.array(f)
    shape = w**-5 * np.exp(-1.25 * (wp / w) ** 4)
    factor = (2**2 / 16) / trapezoid(omega**-5 * np.exp(-1.25 * (wp / omega) ** 4), omega)
    gain = np.interp(f, [0, 0.1243, 0.125, 0.1257, 0.4], [1, 1, 3, 1, 1])
    assert np.array(psd) == pytest.approx(gain**2 * shape * factor * 2 * np.pi, rel=1e-12)
