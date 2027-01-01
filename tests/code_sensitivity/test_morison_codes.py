"""Morison drag and inertia on one vertical cylinder under DNV-RP-C205, API RP 2A-WSD and ISO 19902.

Every expected value below is worked by hand from the closed forms written out
in the comments (Airy wave, uniform current); no output of the module is used
as an oracle. g = 9.80665 m/s2, rho = 1025 kg/m3, nu = 1.19e-6 m2/s.

Case: D = 1.5 m, d = 40 m, H = 5 m (a = 2.5 m), T = 9 s, uniform current
U = 0.6 m/s in line, marine growth k = 0.02 m (Delta = k/D = 0.013333, rough),
extratropical storm, API/ISO F_k = 0.95, jacket four legs end-on (b = 0.80).

  omega = 2 pi / 9 = 0.698132 rad/s; omega^2 = g k tanh kd gives
  k = 0.0513598994561719 1/m, kd = 2.05440.
  S1 = int u dz      = omega a / k                                   = 33.98233389229489 m2/s
  S2 = int u^2 dz    = (omega a)^2/sinh^2 kd (d/2 + sinh 2kd / 4k)   = 34.78393276594215 m3/s2
  SI = int du/dt dz  = omega^2 a / k = g a tanh kd                   = 23.72414455730424 m2/s2
  (integrals from the seabed to still water level, unit wave shape)
  A_D = 0.5 rho Cd D;  A_I = rho Cm (pi D^2/4) F_k SI.
  F(theta) = A_D (F_k^2 S2 cos^2 + 2 F_k b U S1 cos + b^2 U^2 d) + A_I sin
  for 0 <= theta <= pi/2 (no flow reversal there; the peak lies there).

DNV-RP-C205 row: F_k = 1, b = 1 (no blockage rule held).
  u_m = omega a / tanh kd = 1.8036301654341982 m/s at still water level;
  KC = u_m T / D = 10.82178099260519 (2 <= KC < 12).
  C_DS = 1.05 (Delta > 1e-2, Sec. 6.7.1.5 p. 56);
  C_pi = 1.50 - 0.024 (12/1.05 - 10) = 1.4657142857142857;
  psi = C_pi + 0.10 (KC - 12) = 1.3478923849748048; Cd = 1.05 psi = 1.415287004223545;
  Cm = max(2.0 - 0.044 (KC - 3), 1.6 - (1.05 - 0.65)) = 1.6558416363253716.
API RP 2A-WSD and ISO 19902 rows: Cd 1.05, Cm 1.2 (rough), F_k 0.95, b 0.80;
  KC = 0.95 u_m T / D = 10.28069194297493 (reported, not used).
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.code_sensitivity import REGISTRY, code_sensitivity
from digitalmodel.code_sensitivity.morison import API, DNV, ISO

CASE = dict(diameter_m=1.5, water_depth_m=40.0, wave_height_m=5.0, wave_period_s=9.0,
            current_speed_ms=0.6, roughness_m=0.02, surface="rough", storm_type="extratropical",
            kinematics_factor=0.95, structure="four_leg_end_on", stretching="none")

RHO, D, d, a, U = 1025.0, 1.5, 40.0, 2.5, 0.6
S1, S2, SI = 33.98233389229489, 34.78393276594215, 23.72414455730424
A = math.pi * D**2 / 4
CD_DNV, CM_DNV = 1.415287004223545, 1.6558416363253716

SMOOTH = dict(diameter_m=2.0, water_depth_m=30.0, wave_height_m=1.0, wave_period_s=8.0,
              current_speed_ms=2.0, roughness_m=0.0, surface="smooth", storm_type="tropical",
              kinematics_factor=0.90, stretching="none")


def _peak(cd, cm, fk, b, current, stretch=False, n=200_000):
    """Grid maximum of the closed-form F(theta) on [0, pi/2] (Wheeler: times (1 + a cos/d))."""
    ad, ai = 0.5 * RHO * cd * D, RHO * cm * A * fk * SI
    best = 0.0
    for i in range(n + 1):
        t = i * (math.pi / 2) / n
        c = math.cos(t)
        f = ad * (fk * fk * S2 * c * c + 2 * fk * b * current * S1 * c + b * b * current * current * d) \
            + ai * math.sin(t)
        best = max(best, f * (1 + a * c / d if stretch else 1.0))
    return best


def _row(result, code):
    return next(r for r in result["codes"] if r["code"] == code)


def test_current_dominated_drag_uses_steady_cd():
    # C205 (2010) 6.7.2.4, U = 2 > 0.4 x 0.4085 m/s. Airy peak from F(theta) above.
    row = _row(code_sensitivity("morison_member", SMOOTH, DNV), DNV)
    assert row["steps"]["drag coefficient"]["value"] == pytest.approx(0.65)
    assert row["value"] == pytest.approx(114477, abs=1)
    assert "6.7.2.4" in row["basis"]


def test_current_dominated_high_kc_needs_no_wake_figure():
    case = dict(SMOOTH, diameter_m=1, wave_height_m=6)
    row = _row(code_sensitivity("morison_member", case, DNV), DNV)
    assert row["steps"]["drag coefficient"]["value"] == pytest.approx(0.65)
    assert row["steps"]["inertia coefficient"]["value"] == pytest.approx(1.6)


def test_deep_short_wave_resolves_surface_layer():
    case = dict(SMOOTH, diameter_m=1.2, water_depth_m=3000, wave_height_m=0.74,
                wave_period_s=2, current_speed_ms=0)
    row = _row(code_sensitivity("morison_member", case, API), API)
    # Deep-water Airy integrals, tanh(kd) = 1 to machine precision.
    inertia = RHO * 1.6 * math.pi * 1.2**2 / 4 * 0.9 * 9.80665 * 0.37
    drag = 0.5 * RHO * 0.65 * 1.2 * 0.9**2 * 9.80665 * 0.37**2 / 2
    assert row["value"] == pytest.approx(inertia, rel=1e-7)
    assert row["steps"]["drag-only base shear"]["value"] == pytest.approx(drag, rel=1e-7)


def test_intermediate_roughness_interpolates_wake_factors():
    case = dict(SMOOTH, diameter_m=3, wave_height_m=1.5, wave_period_s=6,
                current_speed_ms=0, roughness_m=0.003, surface="rough")
    steps = _row(code_sensitivity("morison_member", case, DNV), DNV)["steps"]
    # C205 (2010) 6.7.2.2, KC = 1.575 and C_DS = 0.85, halfway between endpoints.
    psi = (0.2969230769230769 + 0.4657142857142857) / 2
    assert steps["drag coefficient"]["value"] == pytest.approx(0.85 * psi)
    assert steps["drag-only base shear"]["value"] == pytest.approx(1396.65, abs=0.01)


@pytest.mark.parametrize("surface,k", [("smooth", 0.020), ("rough", 0.0002)])
def test_contradictory_surface_at_endpoints(surface, k):
    with pytest.raises(ValueError, match="surface"):
        code_sensitivity("morison_member", dict(SMOOTH, roughness_m=k, surface=surface), API)


def test_high_kc_factor_above_figure_ordinate():
    case = dict(SMOOTH, diameter_m=1, wave_height_m=6, current_speed_ms=0, psi_high_kc=10)
    with pytest.raises(ValueError, match="psi_high_kc"):
        code_sensitivity("morison_member", case, DNV)


def test_low_kc_shared_coefficients_and_iso_source():
    result = code_sensitivity("morison_member", SMOOTH, API)
    api, iso = _row(result, API), _row(result, ISO)
    assert api["value"] == iso["value"] == pytest.approx(106362, abs=1)
    assert "same storm coefficients at every KC" in result["note"]
    assert "caller-supplied" in iso["basis"] and "Table A.2" in iso["basis"]
    assert "[confirmed]" in iso["basis"] and "Every clause" not in result["note"]


def test_drag_scaling_with_current():
    result = code_sensitivity("morison_member", SMOOTH, API)
    assert "wave-only drag" in result["note"] and "(F_k u + b U)" in result["note"]
    assert _row(result, API)["steps"]["drag-only base shear"]["value"] == pytest.approx(95108.86, abs=0.01)


def test_closed_forms_reproduce_the_written_values():
    # Guards the hand working above against a typing error in the constants.
    g, w = 9.80665, 2 * math.pi / 9.0
    k = 0.0513598994561719
    assert w * w == pytest.approx(g * k * math.tanh(k * d), rel=1e-12)
    assert S1 == pytest.approx(w * a / k, rel=1e-12)
    assert S2 == pytest.approx((w * a) ** 2 / math.sinh(k * d) ** 2 * (d / 2 + math.sinh(2 * k * d) / (4 * k)),
                               rel=1e-12)
    assert SI == pytest.approx(g * a * math.tanh(k * d), rel=1e-12)
    # Wave only, no current: A_D cos|cos| + A_I sin peaks at A_D + A_I^2/(4 A_D) when A_I <= 2 A_D.
    ad = 0.5 * RHO * CD_DNV * D * S2
    ai = RHO * CM_DNV * A * SI
    assert ai <= 2 * ad
    assert _peak(CD_DNV, CM_DNV, 1.0, 1.0, 0.0) == pytest.approx(ad + ai**2 / (4 * ad), rel=1e-9)


def test_hand_worked_steps_to_still_water_level():
    result = code_sensitivity("morison_member", CASE, DNV)
    dnv, api, iso = (_row(result, c) for c in (DNV, API, ISO))
    s = dnv["steps"]
    assert s["wave crest velocity at still water level"]["value"] == pytest.approx(1.8036301654341982, rel=1e-9)
    assert s["Keulegan-Carpenter number"]["value"] == pytest.approx(10.82178099260519, rel=1e-9)
    assert s["Reynolds number"]["value"] == pytest.approx(3029785.922816216, rel=1e-9)  # (u_m + U) D / nu
    assert s["steady-flow drag coefficient C_DS"]["value"] == pytest.approx(1.05)
    assert s["wake amplification factor psi"]["value"] == pytest.approx(1.3478923849748048, rel=1e-9)
    assert s["drag coefficient"]["value"] == pytest.approx(CD_DNV, rel=1e-9)
    assert s["inertia coefficient"]["value"] == pytest.approx(CM_DNV, rel=1e-9)
    assert s["kinematics factor"]["value"] == 1.0
    assert s["current blockage factor"]["value"] == 1.0
    # Drag only at the crest: A_D (S2 + 2 U S1 + U^2 d) = 97879.62351361307 N.
    assert s["drag-only base shear"]["value"] == pytest.approx(97879.62351361307, rel=1e-7)
    # Inertia only: A_I = 71155.03314431236 N.
    assert s["inertia-only base shear"]["value"] == pytest.approx(71155.03314431236, rel=1e-7)
    assert dnv["value"] == pytest.approx(_peak(CD_DNV, CM_DNV, 1.0, 1.0, U), rel=1e-7)
    assert dnv["value"] == pytest.approx(118253.77689812853, rel=1e-7)

    t = api["steps"]
    assert t["Keulegan-Carpenter number"]["value"] == pytest.approx(10.28069194297493, rel=1e-9)
    assert t["Reynolds number"]["value"] == pytest.approx(2764851.2485241443, rel=1e-9)  # (0.95 u_m + 0.8 U) D / nu
    assert (t["drag coefficient"]["value"], t["inertia coefficient"]["value"]) == (1.05, 1.2)
    assert (t["kinematics factor"]["value"], t["current blockage factor"]["value"]) == (0.95, 0.80)
    # Drag only: A_D (0.95^2 S2 + 2 0.95 0.8 U S1 + 0.8^2 U^2 d) = 57794.93805236415 N.
    assert t["drag-only base shear"]["value"] == pytest.approx(57794.93805236415, rel=1e-7)
    assert t["inertia-only base shear"]["value"] == pytest.approx(48988.222064840455, rel=1e-7)
    assert api["value"] == pytest.approx(73062.51607234498, rel=1e-7)
    assert api["ratio_to_chosen"] == pytest.approx(73062.51607234498 / 118253.77689812853, rel=1e-7)

    # ISO 19902 holds the API values: no spread between them.
    assert iso["value"] == pytest.approx(api["value"], rel=1e-12)
    assert iso["steps"] == api["steps"]

    assert result["most_onerous_code"] == DNV
    assert result["spread_ratio"] == pytest.approx(118253.77689812853 / 73062.51607234498, rel=1e-7)
    # Largest differing step first: Cm 1.2/1.656 (log 0.322) > Cd 1.05/1.415 (0.299) > b 0.8 (0.223) > F_k 0.95.
    assert [d["step"] for d in api["differences"] if d["kind"] != "intermediate result"] == [
        "inertia coefficient", "drag coefficient", "current blockage factor", "kinematics factor"]
    assert api["main_cause"] == "inertia coefficient"
    assert all(r["verdict"] is None for r in result["codes"])


def test_wheeler_stretching_worked_case():
    # Wheeler: kinematics at z' = d (z - eta)/(d + eta); the load integral to eta = a cos theta is
    # (1 + a cos theta / d) times the integral to still water level.  KC is read at z = 0 under the
    # crest, z' = -d a/(d + a) = -2.352941 m: u_m = omega a cosh k(d + z')/sinh kd = 1.6053850270926981 m/s.
    # DNV: KC = 9.63231016255619, psi = 1.2289453019699046, Cd = 1.2903925670683998, Cm = 1.7081783528475276.
    result = code_sensitivity("morison_member", {**CASE, "stretching": "wheeler"}, API)
    dnv, api = _row(result, DNV), _row(result, API)
    s = dnv["steps"]
    assert s["wave crest velocity at still water level"]["value"] == pytest.approx(1.6053850270926981, rel=1e-9)
    assert s["Keulegan-Carpenter number"]["value"] == pytest.approx(9.63231016255619, rel=1e-9)
    assert s["drag coefficient"]["value"] == pytest.approx(1.2903925670683998, rel=1e-9)
    assert s["inertia coefficient"]["value"] == pytest.approx(1.7081783528475276, rel=1e-9)
    # Drag at the crest: (d + a)/d A_D (S2 + 2 U S1 + U^2 d).
    assert s["drag-only base shear"]["value"] == pytest.approx(94819.69693393154, rel=1e-7)
    assert s["inertia-only base shear"]["value"] == pytest.approx(73546.72811481822, rel=1e-7)
    assert dnv["value"] == pytest.approx(118448.25711590321, rel=1e-7)
    assert dnv["value"] == pytest.approx(_peak(1.2903925670683998, 1.7081783528475276, 1.0, 1.0, U, True), rel=1e-7)
    assert api["steps"]["drag-only base shear"]["value"] == pytest.approx(61407.12168063691, rel=1e-7)
    assert api["steps"]["inertia-only base shear"]["value"] == pytest.approx(49083.44021051802, rel=1e-7)
    assert api["value"] == pytest.approx(76773.91569954218, rel=1e-7)
    assert _row(result, DNV)["ratio_to_chosen"] == pytest.approx(118448.25711590321 / 76773.91569954218, rel=1e-7)


def test_wave_only_closed_form():
    result = code_sensitivity("morison_member", {**CASE, "current_speed_ms": 0.0}, DNV)
    # 37844.984399556786 + 71155.03314431236^2 / (4 x 37844.984399556786) = 71290.88761564772 N.
    assert _row(result, DNV)["value"] == pytest.approx(71290.88761564772, rel=1e-7)
    # API: A_D = 25339.633045881805, A_I = 48988.222064840455 -> 49016.43508094663 N.
    assert _row(result, API)["value"] == pytest.approx(49016.43508094663, rel=1e-7)
    # Without current the blockage factor changes nothing; it stays reported.
    assert _row(result, API)["steps"]["current blockage factor"]["value"] == 0.80


def test_conventions_set_equal_leave_only_the_coefficient_physics():
    # F_k = 1.0 (extratropical upper end) and an isolated member: API differs from DNV only in Cd and Cm.
    result = code_sensitivity("morison_member", {**CASE, "kinematics_factor": 1.0, "structure": "isolated_member"},
                              DNV)
    api = _row(result, API)
    assert [d["step"] for d in api["differences"] if d["kind"] != "intermediate result"] == [
        "inertia coefficient", "drag coefficient"]
    assert api["value"] == pytest.approx(_peak(1.05, 1.2, 1.0, 1.0, U), rel=1e-7)


def test_smooth_member_coefficients():
    # Delta = 5e-6/1.5 < 1e-4: C_DS = 0.65; C_pi = 1.50 - 0.024 (12/0.65 - 10) = 1.2969230769230769;
    # KC = 10.82178099260519: psi = C_pi - 0.117821900739481 = 1.1791011761835959, Cd = 0.7664157645193374;
    # Cm = max(2.0 - 0.044 x 7.82178099260519, 1.6) = 1.6558416363253716. API/ISO smooth: 0.65 and 1.6.
    result = code_sensitivity("morison_member", {**CASE, "roughness_m": 5e-6, "surface": "smooth"}, DNV)
    s = _row(result, DNV)["steps"]
    assert s["steady-flow drag coefficient C_DS"]["value"] == pytest.approx(0.65)
    assert s["drag coefficient"]["value"] == pytest.approx(0.7664157645193374, rel=1e-9)
    assert s["inertia coefficient"]["value"] == pytest.approx(1.6558416363253716, rel=1e-9)
    t = _row(result, ISO)["steps"]
    assert (t["drag coefficient"]["value"], t["inertia coefficient"]["value"]) == (0.65, 1.6)


def test_kc_at_or_above_12_needs_the_psi_figure_value():
    # D = 0.5 m: KC = 1.8036301654341982 x 9 / 0.5 = 32.47 >= 12; psi is read from a figure not held.
    case = {**CASE, "diameter_m": 0.5}
    with pytest.raises(ValueError, match="cannot run this case.*psi"):
        code_sensitivity("morison_member", case, DNV)
    result = code_sensitivity("morison_member", case, API)
    assert _row(result, DNV)["available"] is False
    assert "psi_high_kc" in _row(result, DNV)["reason"]
    result = code_sensitivity("morison_member", {**case, "psi_high_kc": 1.0}, API)
    s = _row(result, DNV)["steps"]
    # psi 1.0: Cd = C_DS = 1.05; Cm = max(2.0 - 0.044 (32.47 - 3), 1.2) = 1.2: the API rough values.
    assert s["drag coefficient"]["value"] == pytest.approx(1.05)
    assert s["inertia coefficient"]["value"] == pytest.approx(1.2)
    assert any("caller input" in n for n in _row(result, DNV)["notes"])


def test_reynolds_below_the_post_critical_range_is_noted():
    # D = 0.3 m, H = 0.5 m, U = 0: Re = u_m D / nu < 1e6 (Sec. 6.7.1.5 p. 56 range).
    case = {**CASE, "diameter_m": 0.3, "wave_height_m": 0.5, "current_speed_ms": 0.0, "roughness_m": 0.005}
    result = code_sensitivity("morison_member", case, API)
    row = _row(result, DNV)
    assert row["steps"]["Reynolds number"]["value"] < 1e6
    assert any("below" in n and "Reynolds" in n for n in row["notes"])


@pytest.mark.parametrize("key,value,match", [
    ("kinematics_factor", 0.90, "outside"),          # extratropical range 0.95-1.0
    ("storm_type", "monsoon", "storm_type"),
    ("structure", "tripod", "structure"),
    ("structure", [], "structure"),
    ("structure", {}, "structure"),
    ("surface", "smooth", "rough"),                  # Delta 0.0133 > 1e-2 is fully rough under C_DS
    ("roughness_m", -0.01, "roughness"),
    ("current_speed_ms", -0.5, "current"),
    ("stretching", "delta", "stretching"),
    ("diameter_m", math.nan, "diameter"),
    ("wave_height_m", 40.0, "breaks"),               # above 0.78 d
    ("diameter_m", 30.0, "diffraction"),             # D/L = 30/122 > 0.2
    ("psi_high_kc", 0.0, "psi_high_kc"),
])
def test_invalid_inputs(key, value, match):
    with pytest.raises(ValueError, match=match):
        code_sensitivity("morison_member", {**CASE, key: value}, DNV)


def test_registered_with_three_codes_and_the_gaps_named():
    entry = REGISTRY["morison_member"]
    assert [c.code for c in entry.codes] == [DNV, API, ISO]
    assert "digitalmodel.wave_loads" in entry.source_modules
    others = " ".join(o.code + " " + o.reason for o in entry.other_codes)
    assert "NORSOK" in others and "KC adjustment" in others


def test_report_keeps_status_and_gaps():
    from digitalmodel.code_sensitivity.report import render_report
    html = render_report(code_sensitivity("morison_member", CASE, DNV))
    assert "to verify" in html and "not established" in html
    assert "p. 56" in html
    assert "Doppler" in html


def test_note_keeps_dnv_assumptions_qualified():
    # Review round 2: the note must not present calculation choices as DNV rules.
    # F_k: C205 Sec. 3.3.4 gives sqrt((n + 1)/(n + 2)); n = 2 gives sqrt(3/4) = 0.866, so 1.0 is only
    # the long-crested limit. The 0.4 u_m steady-Cd threshold is 'to verify' in the register.
    note = code_sensitivity("morison_member", SMOOTH, API)["note"]
    assert "F_k = 1" not in note
    assert "long-crested" in note and "0.866" in note and "no single" in note
    assert "0.4 u_m" in note and "assumed" in note and "6.7.2.4" in note
    assert math.sqrt(3 / 4) == pytest.approx(0.866, abs=5e-4)
