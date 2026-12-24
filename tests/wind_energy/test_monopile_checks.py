"""Hand calculations for the soil, fatigue and tapered-wall checks of the monopile.

Clauses are those of DNV-OS-J101 (October 2007, amended December 2008).
"""

from __future__ import annotations

import copy
import json
import math
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.fatigue.sn_library import get_library_curve
from digitalmodel.wind_energy import monopile_checks as mc
from digitalmodel.wind_energy.monopile import STEEL_RHO, SupportInputs, first_frequency_hz, first_mode
from digitalmodel.wind_energy.waves import RHO_SEAWATER
from digitalmodel.wind_energy.workflow import load_config, run

GOLDEN = Path(__file__).resolve().parents[2] / "examples" / "wind_energy" / "fixed_bottom_foundation_results.json"
CURVE_D = "DNV-RP-C203:D:seawater_cp"


def sand(phi=30.0, bottom=60.0):
    return mc.SoilLayer(0.0, bottom, "sand", 10.0, friction_angle_deg=phi, subgrade_modulus_kn_m3=8000.0,
                        relative_density="medium dense")


@pytest.fixture(scope="module")
def support():
    fd = load_config()["foundation"]
    return SupportInputs(34.0, 150.0, load_cases={"gust": (7663.0, 9.686, 16.654)}, tp_mass_t=100.0,
                         **fd["structure"])


# --- soil -------------------------------------------------------------------

def test_sand_coefficients_at_30_degrees():
    # Ka = 1/3, tan(60) = sqrt(3), tan(30) = 1/sqrt(3)
    c1, c2, c3 = mc.sand_coefficients(30.0)
    assert c1 == pytest.approx(0.35863 + 1.39231 + 0.16077, abs=1e-4)
    assert c2 == pytest.approx(3.0 - 1.0 / 3.0)
    assert c3 == pytest.approx(80.0 / 3.0 + 0.4 * 9.0 / math.sqrt(3.0))


def test_sand_lateral_resistance_app_f_b300():
    # z = 2 m, D = 8 m: wedge (1.9117 x 2 + 2.6667 x 8) x 10 x 2 = 503.1 kN/m, times the cyclic factor 0.9
    assert mc.lateral_resistance_kn_m([sand()], 2.0, 8.0, design=False) == pytest.approx(0.9 * 503.13, rel=1e-3)
    # Sec. 10 C106: 1.15 on tan(phi)
    phi_d = math.degrees(math.atan(math.tan(math.radians(30.0)) / 1.15))
    c1, c2, _ = mc.sand_coefficients(phi_d)
    assert mc.lateral_resistance_kn_m([sand()], 2.0, 8.0) == pytest.approx(0.9 * (2 * c1 + 8 * c2) * 20.0)


def test_clay_lateral_resistance_app_f_b200():
    # su 50 / 1.25 = 40 kPa, gamma' 8, J 0.5, D 2 m: XR = 6 x 40 x 2 / (8 x 2 + 0.5 x 40) = 13.333 m
    clay = [mc.SoilLayer(0.0, 40.0, "clay", 8.0, su_kpa=50.0, eps50=0.01, j=0.5)]
    # z = 5 m: pu = (3 x 40 + 8 x 5) x 2 + 0.5 x 40 x 5 = 420 kN/m; cyclic plateau 0.72 pu z / XR
    assert mc.lateral_resistance_kn_m(clay, 5.0, 2.0) == pytest.approx(0.72 * 420.0 * 5.0 / (40.0 / 3.0))
    # z = 20 m, below XR: 0.72 x 9 x 40 x 2
    assert mc.lateral_resistance_kn_m(clay, 20.0, 2.0) == pytest.approx(0.72 * 720.0)


def test_clay_lateral_resistance_keeps_api_minimum_xr():
    """#5993: monopile_checks uses soft_clay_py's default, the API 2.5D minimum XR.

    su 20 (characteristic), gamma' 7, J 0.5, D 7 m, z 7 m: formula XR = 6 x 7 /
    (7 x 7 / 20 + 0.5) = 42/2.95 = 14.237 m < 2.5 D = 17.5 m, so XR = 17.5 m.
    pu = (3 x 20 + 7 x 7) x 7 + 0.5 x 20 x 7 = 833 kN/m (< 9 x 20 x 7 = 1260).
    p = 0.72 x 833 x 7/17.5 = 239.904 kN/m. Without the minimum it would be
    0.72 x 833 x 2.95/6 = 294.882 kN/m.
    """
    clay = [mc.SoilLayer(0.0, 30.0, "clay", 7.0, su_kpa=20.0, eps50=0.02, j=0.5)]
    assert mc.lateral_resistance_kn_m(clay, 7.0, 7.0, design=False) == pytest.approx(239.904)


@pytest.mark.parametrize("eccentricity", [0.0, 10.0, 100.0])
def test_rigid_pile_capacity_uniform_resistance(eccentricity):
    # Force and moment balance for constant p: H / (p L) = sqrt((1 + 2e/L)^2 + 1) - (1 + 2e/L)
    length, p = 30.0, 1000.0
    z = np.linspace(0.0, length, 3001)
    a = 1.0 + 2.0 * eccentricity / length
    assert mc.rigid_pile_capacity_kn(z, np.full(z.size, p), eccentricity) == pytest.approx(
        p * length * (math.sqrt(a * a + 1.0) - a), rel=1e-4)


def test_axial_resistance_has_the_factor_1_25_of_c107():
    # API RP 2GEO Table 1, medium dense sand: beta 0.37, Nq 20. D 2 m, wall 50.000 mm, 10 m long.
    r = mc.axial_check([sand()], 2.0, 10.0, 0.050, 1000.0)
    shaft = 0.37 * 10.0 * 10.0**2 / 2.0  # kN per m of perimeter
    outside, inside = shaft * math.pi * 2.0, shaft * math.pi * 1.9
    # the tip stress is taken at mid-depth of the last 1 m slice: 10 x 9.5 = 95 kPa
    annulus = math.pi / 4.0 * (2.0**2 - 1.9**2) * 20.0 * 95.0
    assert r["tip_condition"] == "unplugged"
    assert r["design_resistance_kn"] == pytest.approx((outside + inside + annulus) / 1.25, rel=1e-3)
    assert r["utilisation"] == pytest.approx(1000.0 / r["design_resistance_kn"])


def test_pile_head_rotation_solution_is_in_equilibrium():
    r = mc.solve_pile([sand(35.0)], 8.0, 35.0, 0.100, 15000.0, 1.5e6, 2.1e11)
    assert r["moment_knm"][0] == pytest.approx(1.5e6)
    assert abs(r["moment_knm"][-1]) < 0.005 * 1.5e6  # free toe
    assert r["max_moment_knm"] > 1.5e6  # shear still acts at the mudline
    assert r["rotation_deg"] > 0.0 and r["displacement_m"] > 0.0


def test_soil_layer_without_a_strength_is_refused():
    with pytest.raises(ValueError, match="friction_angle_deg"):
        mc.SoilLayer(0.0, 5.0, "sand", 10.0)
    with pytest.raises(ValueError, match="gap"):
        cfg = copy.deepcopy(load_config()["cost_bases"]["foundation"]["foundation"]["checks"])
        cfg["soil_layers"][1]["top_m"] = 6.0
        mc.check_inputs(cfg, 25.0)


# --- wall -------------------------------------------------------------------

def test_strength_wall_bending_and_axial():
    # 4 M / (pi D^2) = 12,732.4 kN/m; N / (pi D) = 1,000 kN/m; 100 MPa
    assert mc.strength_wall_m(10.0, 1.0e6, 1000.0 * math.pi * 10.0, 100.0) == pytest.approx(0.1373240, rel=1e-6)


def test_can_layout_and_tapered_mass():
    cans = mc.can_layout(34.0, 12.0, 15.0, 5.0)
    assert [c.bottom_m for c in cans[:4]] == [-46.0, -44.0, -39.0, -34.0]  # toe first, joint at the mudline
    assert cans[-1].top_m == 15.0
    assert sum(c.top_m - c.bottom_m for c in cans) == pytest.approx(61.0)
    thick, thin = mc.Can(0.0, 5.0, 0.100), mc.Can(5.0, 15.0, 0.050)
    assert thick.mass_t(8.0) + thin.mass_t(8.0) == pytest.approx(
        STEEL_RHO / 1000.0 * math.pi * (7.9 * 0.1 * 5.0 + 7.95 * 0.05 * 10.0))


def test_wave_envelope_matches_the_morison_mudline_load(support):
    from digitalmodel.wind_energy.waves import design_wave, morison_pile_load
    w = mc.UnitWaveLoads(9.686, 16.654, 34.0, [-34.0], 1.0, 2.0)
    shear, moment = w.envelope(9.0)
    ref = morison_pile_load(design_wave(9.686, 34.0)[0], 16.654, 34.0, 9.0, 1.0, 2.0)
    assert moment[0] == pytest.approx(ref["mudline_moment_knm"], rel=0.005)
    # the Morison function gives the shear at the phase of the largest moment; the envelope its maximum
    assert ref["base_shear_kn"] <= shear[0] <= 1.05 * ref["base_shear_kn"]


def test_constant_wall_given_as_a_function_keeps_the_frequency(support):
    assert first_frequency_hz(support, 9.0, lambda z: np.full(z.size, 0.1)) == pytest.approx(
        first_frequency_hz(support, 9.0, 0.1), rel=1e-12)


# --- fatigue ----------------------------------------------------------------

def test_maccamy_fuchs_limits():
    assert mc.maccamy_fuchs_cm(0.01) == pytest.approx(2.0, rel=1e-3)  # slender pile
    assert mc.maccamy_fuchs_cm(2.0) < 1.0  # diffraction


def test_wave_moment_transfer_closed_form():
    # 0.1 Hz in 30 m of water: shear rho g Cm A tanh(k h), moment by direct integration
    from digitalmodel.wind_energy.waves import wave_number
    f, d, h = 0.1, 8.0, 30.0
    k = wave_number(1.0 / f, h)
    c = RHO_SEAWATER * 9.80665 * float(mc.maccamy_fuchs_cm(k * d / 2.0)) * math.pi * d**2 / 4.0 / 1000.0
    shear, moment = mc.wave_moment_transfer([f], d, h, [0.0, 10.0, 30.0])
    assert shear[0, 0] == pytest.approx(c * math.tanh(k * h), rel=1e-4)
    s = np.linspace(10.0, h, 20001)
    y = c * k * np.cosh(k * s) / math.cosh(k * h) * (s - 10.0)
    assert moment[0, 1] == pytest.approx(float(np.sum(0.5 * (y[1:] + y[:-1]) * np.diff(s))), rel=1e-4)
    assert moment[0, 2] == 0.0


def test_dynamic_amplification_of_one_mode_j306(support):
    mode = first_mode(support, 9.0, 0.1)
    f1 = mode["f1_hz"]
    # at resonance H = 1 / (2 i xi), so |H - 1| = sqrt(1 + 1 / (4 xi^2))
    low, high = (abs(mc.resonant_moment_transfer([f1], 9.0, 34.0, mode, xi, [-34.0])[0, 0]) for xi in (0.01, 0.10))
    assert low / high == pytest.approx(math.sqrt(1 + 2500.0) / math.sqrt(1 + 25.0), rel=1e-9)
    # far below the mode, H - 1 = r^2 / (1 - r^2) without damping
    a, b = (abs(mc.resonant_moment_transfer([f1], 9.0, 34.0, mode, 1e-9, [z])[0, 0]) for z in (-34.0, -14.0))
    assert a > b  # the moment of the inertia forces falls with elevation
    # the modal inertia forces of a static load equal q0 w1^2 times the mass moment: hand value for M1
    z, m, phi = mode["z_m"], mode["mass_kg"], mode["shape"]
    tip = z[-1] + 0.5 * (z[1] - z[0])
    m1 = float(np.sum(m * phi * np.clip(z + 34.0, 0.0, None)) + mode["tip_mass_kg"] * (tip + 34.0))
    m2 = float(np.sum(m * phi * np.clip(z + 14.0, 0.0, None)) + mode["tip_mass_kg"] * (tip + 14.0))
    assert a / b == pytest.approx(m1 / m2)


def test_rayleigh_damage_matches_the_closed_form_and_the_fatigue_package():
    from digitalmodel.fatigue.spectral_fatigue import SpectralMoments, narrow_band_damage
    log_a, sigma, rate = 11.764, 20.0, 0.17
    curve = SimpleNamespace(cycles=lambda s: 10.0**log_a * np.asarray(s, dtype=float) ** -3.0)
    per_cycle = float(mc.rayleigh_mean_damage(sigma, curve)[0])
    assert per_cycle == pytest.approx((2 * math.sqrt(2) * sigma) ** 3 * math.gamma(2.5) / 10.0**log_a, rel=1e-3)
    m0 = sigma**2
    fields = getattr(SpectralMoments, "model_fields", None) or SpectralMoments.__dataclass_fields__
    w = 2.0 * math.pi * rate  # moments of the angular frequency spectrum
    values = {"m0": m0, "m1": m0 * w, "m2": m0 * w**2, "m4": m0 * w**4}
    r = narrow_band_damage(SpectralMoments(**{k: values.get(k, 0.0) for k in fields}), 3.0, log_a, 3600.0)
    assert r.damage_rate == pytest.approx(per_cycle * rate, rel=1e-3)


def test_weld_damage_is_the_miner_sum_of_j400():
    curve = get_library_curve(CURVE_D)
    assert float(curve.cycles(100.0)) == pytest.approx(10**11.764 / 1e6, rel=1e-6)  # Table J1, curve D
    table = mc.RayleighDamage(curve)
    cycles = 0.17 * 0.25 * 25 * 8760 * 3600  # a quarter of 25 years at 0.17 Hz
    wind = [(100.0, 1.0e5)]
    assert mc.weld_damage(np.array([20.0]), np.array([0.17]), np.array([0.25]), 25.0, table, wind) == pytest.approx(
        cycles * float(mc.rayleigh_mean_damage(20.0, curve)[0]) + 1.0e5 / (10**11.764 / 1e6), rel=1e-3)


def test_sea_state_spectra_hold_the_wave_height_and_the_hours():
    sea = mc.SeaStates([2.0, 2.0, 3.0, np.nan], [8.0, 8.0, 10.0, 9.0], [1.0, 0.5, 0.0, 1.0])
    assert sea.valid_hours == 3
    assert sea.share.sum() == pytest.approx(1.0)
    assert sea.share[0].sum() == pytest.approx(0.5)  # 1.5 of 3 hours operating
    assert 4.0 * math.sqrt(float(np.sum(sea.spectra[0]) * 0.0005)) == pytest.approx(2.0, rel=0.03)


# --- sizing and the packaged basis ------------------------------------------

@pytest.fixture(scope="module")
def case():
    cfg = load_config()
    cfg["cost_bases"]["foundation"]["foundation"]["checks"]["diameters_m"] = [8.5, 8.6, 8.7]
    return cfg


@pytest.fixture(scope="module")
def result(case):
    return run(case, cost_basis="foundation")


@pytest.mark.slow
def test_foundation_basis_matches_stored_result(result):
    stored = json.loads(GOLDEN.read_text(encoding="utf-8"))
    for key in ("diameter_m", "mass_t", "wall_mm", "wall_min_mm", "embedment_m", "f1_hz"):
        assert result["foundation"][key] == pytest.approx(stored["foundation"][key], rel=1e-3)
    assert result["foundation"]["fatigue"]["max_dff_x_damage"] == pytest.approx(
        stored["foundation"]["fatigue"]["max_dff_x_damage"], rel=1e-2)
    for key in ("bottom_up_share", "total_usd_per_kw"):
        assert result["cost"][key] == pytest.approx(stored["cost"][key], rel=1e-4)


def test_stored_pile_satisfies_its_checks():
    _check_pile(json.loads(GOLDEN.read_text(encoding="utf-8")))


@pytest.mark.slow
def test_sized_pile_satisfies_its_checks(result):
    _check_pile(result)


def _check_pile(result):
    f = result["foundation"]
    assert 0.0 < f["lateral"]["utilisation"] <= 1.0
    assert 0.0 < f["axial"]["utilisation"] <= 1.0
    assert f["band_hz"][0] <= f["f1_hz"] <= f["band_hz"][1]
    assert f["wall_min_mm"] < f["wall_mm"]
    assert f["mass_t"] == pytest.approx(sum(
        mc.Can(c["bottom_m"], c["top_m"], c["wall_mm"] / 1000.0).mass_t(f["diameter_m"]) for c in f["cans"]), abs=0.01)
    assert f["fatigue"]["passes"] is (f["fatigue"]["max_dff_x_damage"] <= 1.0)
    assert f["fatigue"]["wind_included"] is False
    assert f["rotation"]["passes"] is None  # no limit in the case, so none is judged


def test_fatigue_can_set_the_wall(case, support):
    checks = dict(case["cost_bases"]["foundation"]["foundation"]["checks"], fatigue_sets_wall=True)
    hs, tp = np.array([1.0, 1.5, 2.0]), np.array([6.0, 8.0, 10.0])
    thick = mc.size_tapered_monopile(support, mc.check_inputs(checks, 25.0), hs, tp, None, [8.6])
    thin = mc.size_tapered_monopile(support, mc.check_inputs(dict(checks, fatigue_sets_wall=False), 25.0),
                                    hs, tp, None, [8.6])
    assert not thin["fatigue"]["passes"]
    assert thick["fatigue"]["passes"] and thick["mass_t"] > thin["mass_t"]
