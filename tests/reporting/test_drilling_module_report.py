# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the well/drilling module report (#7856).

Expected values are the hand calculations H1 to H15 of the report, section 5,
never builder output.
"""
import copy
import importlib.util
import json
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_drilling_module_report.py"
REPORT = ROOT / "docs/reports/modules/drilling"
EXACT = {"rel": 1e-12, "abs": 1e-9}
G = 0.052
WD, TD, SHOE, MW, FG, HI, DH, DP = 5000.0, 20000.0, 15000.0, 14.0, 16.0, 500.0, 8.5, 5.0
RHO_I, RHO_SW, DMW, FHC = 2.0, 8.6, 0.5, 0.33


def builder():
    spec = importlib.util.spec_from_file_location("drilling_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def annulus(length):
    return math.pi / 4 * (DH**2 - DP**2) / 144 * length / 5.615


def assert_hand_values(data):
    # H1: pore pressure and shut-in surface pressure (negative: mud holds the well).
    assert data["bottom_hole_psi"] == pytest.approx(14040.0, **EXACT)
    assert data["shut_in_surface_psi"] == pytest.approx(-208.0, **EXACT)
    assert data["mud_column_holds_well"] is True
    # H2: mudline differential with the riser displaced to sea water.
    assert data["mudline_differential_psi"] == pytest.approx(1196.0, **EXACT)
    # H3: evacuation and shoe cases; full evacuation governs.
    assert data["masp_partial_psi"] == pytest.approx(3598.4, **EXACT)
    assert data["masp_full_psi"] == pytest.approx(11960.0, **EXACT)
    assert data["masp_shoe_psi"] == pytest.approx(1560.0, **EXACT)
    assert data["masp_psi"] == pytest.approx(11960.0, **EXACT)
    assert data["governing_case"] == "full_evacuation"
    # H4: annular volumes, exact 144 in²/ft² and 5.615 ft³/bbl.
    assert data["influx_volume_bbl"] == pytest.approx(annulus(HI), rel=1e-12)
    assert data["annulus_below_mudline_bbl"] == pytest.approx(annulus(TD - WD), rel=1e-12)
    assert data["shoe_broken_down"] is False
    # F1 (fixed, revision B): the signed shoe value is kept and flagged.
    assert data["f1_shoe_fg_below_mw_psi"] == pytest.approx(G * SHOE * (13.0 - MW), **EXACT)
    assert data["f1_shoe_broken_down"] is True
    # F2 (fixed, revision B): an overbalance of MW or more is refused.
    assert data["f2_overbalance_refusal"].startswith("ValueError: dMW_ob")
    assert_seat_values(data)
    assert_hydraulics_values(data)
    assert_rig_values(data)
    assert_swab_surge_values(data)
    assert_cementing_values(data)
    assert_pore_values(data)
    assert_window_values(data)
    assert_rop_values(data)


def assert_rop_values(case):
    # H15: module-form Bourgoyne-Young and Warren power law at one assumed point.
    factors = [
        math.exp(2.303 * 1.0),                     # f1
        1.0,                                       # f2 at 10 000 ft
        math.exp(0.2 * 10000.0**0.69 * 9.0e-6),    # f3
        math.exp(-0.3 * 0.5),                      # f4
        30.0 / 8.5,                                # f5, a5 = 1
        1.2**0.6,                                  # f6
        math.exp(-0.5 * 0.2),                      # f7
        1.0,                                       # f8, a8 = 0
    ]
    rop = math.prod(factors)
    assert round(rop, 6) == 30.709128
    assert case["rop_by_ft_hr"] == pytest.approx(rop, **EXACT)
    # a5 = 1: ROP is proportional to WOB, so every difference step gives ROP / WOB.
    assert case["rop_by_sens_wob"] == pytest.approx(rop / 30.0, **EXACT)
    # F12 (fixed, N): at 0.2 klb the step is 0.2 + 0.5 = 0.7 klb, not 2 × 0.5.
    assert case["rop_by_sens_wob_low"] == pytest.approx(rop / 30.0, **EXACT)
    assert case["f12_old_sens_wob_low"] == pytest.approx(0.7 * rop / 30.0, **EXACT)
    warren = 10.0 * (30.0 / 8.5) ** 0.6 * 120.0**0.4
    assert round(warren, 6) == 144.641826
    assert case["rop_warren_ft_hr"] == pytest.approx(warren, **EXACT)
    # Round trip of the least-squares fit on exact points.
    for name, value in (("rop_fit_K", 10.0), ("rop_fit_a", 0.6), ("rop_fit_b", 0.4)):
        assert case[name] == pytest.approx(value, rel=1e-12)
    # F11 (fixed, N): a NaN WOB is refused, not returned as 0 ft/hr.
    assert case["f11_warren_nan_refusal"].startswith("ValueError: wob_klb must be finite")


def assert_window_values(case):
    # H14: safe mud-weight window and calibration from normal P10/P90 (z = 1.2815515594), assumed inputs.
    z = 1.2815515594
    pp_p90 = 13.5 + z * 0.5
    fg_p10 = 16.0 - z * 0.4
    low, high = pp_p90 + 0.3, fg_p10 - 0.2
    assert round(low, 6) == 14.440776 and round(high, 6) == 15.287379
    assert case["sw_static_low_ppg"] == pytest.approx(low, **EXACT)
    assert case["sw_static_high_ppg"] == pytest.approx(high, **EXACT)
    assert case["sw_dynamic_high_ppg"] == pytest.approx(high - 0.4, **EXACT)
    assert case["sw_dynamic_width_ppg"] == pytest.approx(high - 0.4 - low, **EXACT)
    assert round(high - 0.4 - low, 6) == 0.446604
    assert case["sw_recommended_ppg"] == pytest.approx(0.5 * (low + high - 0.4), **EXACT)
    assert case["sw_nominal_low_ppg"] == pytest.approx(13.5, **EXACT)
    assert case["sw_nominal_high_ppg"] == pytest.approx(16.0, **EXACT)
    # An ECD rise of 1.0 ppg closes the circulating window: no recommended mud weight.
    assert high - 1.0 < low
    assert case["sw_ecd_closed_feasible"] is False
    assert case["sw_ecd_closed_recommended"] == "None"
    # Calibration to a measured 13.8 ppg: shift keeps sigma; scale multiplies P50 and sigma by 13.8 / 13.5.
    assert case["cal_shift_p90_ppg"] == pytest.approx(13.8 + z * 0.5, **EXACT)
    assert case["cal_shift_delta_ppg"] == pytest.approx(0.3, **EXACT)
    factor = 13.8 / 13.5
    assert case["cal_scale_factor"] == pytest.approx(factor, **EXACT)
    assert case["cal_scale_p90_ppg"] == pytest.approx(13.8 + z * 0.5 * factor, **EXACT)
    assert round(13.8 + z * 0.5 * factor, 6) == 14.455015


def assert_pore_values(case):
    # H13: Eaton (1975) and Bowers (1995) pore pressure at one depth, assumed inputs.
    sv, pn = 19.0, 8.6
    eaton_r = sv - (sv - pn) * (0.5 / 1.0) ** 1.2  # resistivity: (R_obs / R_n)^1.2
    eaton_s = sv - (sv - pn) * (100.0 / 125.0) ** 3  # sonic: (dt_n / dt_obs)^3
    sigma_e = ((9000.0 - 5000.0) / 9.0) ** (1 / 0.75)  # V = V0 + A sigma^B, psi
    bowers = (G * sv * 10000.0 - sigma_e) / (G * 10000.0)
    assert case["pp_eaton_resistivity_ppg"] == pytest.approx(eaton_r, **EXACT)
    assert case["pp_eaton_sonic_ppg"] == pytest.approx(eaton_s, **EXACT)
    assert case["pp_bowers_sigma_e_psi"] == pytest.approx(sigma_e, **EXACT)
    assert case["pp_bowers_ppg"] == pytest.approx(bowers, **EXACT)
    assert round(eaton_r, 6) == 14.473137 and round(eaton_s, 4) == 13.6752
    assert round(sigma_e, 3) == 3391.746 and round(bowers, 6) == 12.477412
    values = [eaton_r, eaton_s, bowers]
    mean = sum(values) / 3
    between = math.sqrt(sum((v - mean) ** 2 for v in values) / 3)
    assert case["pp_p50_ppg"] == pytest.approx(mean, **EXACT)
    assert case["pp_between_sigma_ppg"] == pytest.approx(between, **EXACT)
    assert case["pp_sigma_ppg"] == pytest.approx(math.hypot(between, 0.5), **EXACT)
    # At or below V0 there is no skeleton stress: pore pressure equals the overburden.
    assert case["pp_bowers_below_v0_ppg"] == pytest.approx(sv, **EXACT)
    # F10 (fixed, O): above the loading curve's range the pore pressure would
    # go negative, and the module now refuses it.
    f10 = (G * sv * 10000.0 - ((20000.0 - 5000.0) / 9.0) ** (1 / 0.75)) / (G * 10000.0)
    assert f10 < 0
    refusal = case["f10_bowers_fast_refusal"]
    assert refusal.startswith("ValueError: Bowers pore pressure must be finite and positive, got ")
    assert float(refusal.rsplit(" ", 1)[1]) == pytest.approx(f10, **EXACT)


def assert_cementing_values(case):
    # H12: the D_p x D_pi body as casing to TD, collar 80 ft above the shoe,
    # 20 % excess, TOC 17 000 ft, 1 000 ft spacer. Volumes from cubic inches
    # (231 in^3/US gal, 42 US gal/bbl, 12 in/ft); pressures from
    # 1 lb/US gal over 1 ft = 12/231 psi (NIST SP 811 (2008), App. B.8).
    d_pi, collar, excess, toc, spacer = 4.0, 19920.0, 0.2, 17000.0, 1000.0
    rho_sp, rho_sl, bbl = 14.5, 16.4, 231 * 42
    bore = math.pi / 4 * d_pi**2 * 12 / bbl
    ann = math.pi / 4 * (DH**2 - DP**2) * 12 / bbl
    nominal = ann * (TD - toc)
    track = bore * (TD - collar)
    assert case["cem_nominal_annular_slurry_bbl"] == pytest.approx(nominal, **EXACT)
    assert case["cem_annular_excess_bbl"] == pytest.approx(excess * nominal, **EXACT)
    assert case["cem_shoe_track_bbl"] == pytest.approx(track, **EXACT)
    total = nominal * (1 + excess) + track
    assert case["cem_total_slurry_bbl"] == pytest.approx(total, **EXACT)
    assert case["cem_spacer_bbl"] == pytest.approx(ann * (1 + excess) * spacer, **EXACT)
    assert case["cem_displacement_to_bump_bbl"] == pytest.approx(bore * collar, **EXACT)
    assert case["cem_top_of_cement_ft"] == pytest.approx(toc, **EXACT)
    assert round(case["cem_total_slurry_bbl"], 3) == 166.483
    assert round(case["cem_displacement_to_bump_bbl"], 3) == 309.613
    k = 12 / 231
    shoe = k * (MW * (toc - spacer) + rho_sp * spacer + rho_sl * (TD - toc))
    assert case["cem_annulus_shoe_psi"] == pytest.approx(shoe, **EXACT)
    assert case["cem_fracture_shoe_psi"] == pytest.approx(k * FG * TD, **EXACT)
    assert case["cem_fracture_margin_psi"] == pytest.approx(k * FG * TD - shoe, **EXACT)
    # Slurry fills the annulus from the collar to the shoe, so the U-tube
    # pressure under the plug equals the annulus pressure at collar depth.
    under = shoe - k * rho_sl * (TD - collar)
    assert case["cem_plug_underside_psi"] == pytest.approx(under, **EXACT)
    assert case["cem_annulus_collar_psi"] == pytest.approx(under, **EXACT)
    assert case["cem_casing_collar_psi"] == pytest.approx(k * MW * collar, **EXACT)
    assert case["cem_bump_differential_psi"] == pytest.approx(k * 7508, **EXACT)
    assert round(case["cem_fracture_margin_psi"], 3) == 1677.922
    assert round(case["cem_bump_differential_psi"], 3) == 390.026
    # F8 (fixed, revision I): a NumPy Boolean excess is refused.
    assert case["f8_numpy_bool_refusal"].startswith("ValueError: annular_excess_fraction")


def assert_swab_surge_values(case):
    # H10: swab and surge for the H8 string tripped at 90 ft/min, Kc 0.45.
    # Velocity from the geometry alone; the gradient from the SI slot-flow
    # form of H8 with exact unit factors (NIST SP 811 (2008), App. B.8).
    vp, kc, pv, yp, d_pi, gap = 90.0, 0.45, 20.0, 15.0, 4.0, DH - DP
    closed = DP**2 / (DH**2 - DP**2)
    opened = (DP**2 - d_pi**2) / (DH**2 - DP**2 + d_pi**2)
    assert case["ss_displacement_factor"] == pytest.approx(25 / 47.25, **EXACT)
    assert case["ss_open_displacement_factor"] == pytest.approx(9 / 63.25, **EXACT)
    v_e = vp * (kc + closed)
    assert case["ss_effective_velocity_ft_min"] == pytest.approx(v_e, **EXACT)
    assert case["ss_open_effective_velocity_ft_min"] == pytest.approx(vp * (kc + opened), **EXACT)
    ft, inch, psi, lbf = 0.3048, 0.0254, 6894.757293168, 4.4482216152605

    def si_loss(velocity):
        viscous = 48 * pv * 1e-3 * (velocity * ft / 60) / (gap * inch) ** 2
        plastic = 6 * yp * lbf / (100 * ft**2) / (gap * inch)
        return (viscous + plastic) * ft / psi * TD

    assert case["ss_pressure_psi"] == pytest.approx(si_loss(v_e), rel=1e-5)
    assert case["ss_open_pressure_psi"] == pytest.approx(si_loss(vp * (kc + opened)), rel=1e-5)
    assert round(case["ss_pressure_psi"], 3) == 476.648
    assert round(case["ss_open_pressure_psi"], 3) == 457.654
    demw = case["ss_pressure_psi"] / (G * TD)
    assert case["ss_surge_emw_ppg"] == pytest.approx(MW + demw, **EXACT)
    assert case["ss_swab_emw_ppg"] == pytest.approx(MW - demw, **EXACT)
    assert case["ss_swab_emw_ppg"] > MW - DMW  # swab stays above the pore weight at 90 ft/min
    # Swab reaches the pore limit while the flow is still laminar.
    slope = si_loss(1.0) - si_loss(0.0)  # psi per ft/min of effective velocity
    swab = (G * DMW * TD - si_loss(0.0)) / (slope * (kc + closed))
    assert case["ss_swab_limit_ft_min"] == pytest.approx(swab, rel=1e-4)
    assert round(case["ss_swab_limit_ft_min"], 3) == 171.157
    # Surge reaches the fracture limit in turbulent flow. Eliminate the
    # Fanning factor using u = v sqrt(f) from the target pressure drop.
    surge = case["ss_surge_limit_ft_min"]
    assert round(surge, 3) == 586.382
    v = surge * (kc + closed) * ft / 60
    diameter = gap * inch
    density = MW * 119.82643
    target = G * (FG - MW) * TD
    u = math.sqrt(target * 6894.757 * diameter / (2 * density * TD * ft))
    viscosity = pv * 1e-3 + yp * 0.478803 * diameter / (8 * v)
    reynolds = 4 * density * v * diameter / (3 * viscosity)
    assert reynolds > 2100 and si_loss(surge * (kc + closed)) < target
    assert v / u + 0.4 == pytest.approx(4 * math.log10(reynolds * u / v), **EXACT)
    assert case["ss_governing_limit_ft_min"] == case["ss_swab_limit_ft_min"]
    # H11: Joukowsky rho a dv for stopping the closed string from 90 ft/min,
    # a = 4400 ft/s (assumed), over the TD column. NIST SP 811 (2008), App. B.8
    # for 1 lb = 0.45359237 kg, 1 ft = 0.3048 m, 1 in = 0.0254 m and g = 9.80665 m/s^2.
    # NIST Handbook 44 (2024), Appendix C, p. C-18 for the exact US gallon.
    assert 231 * 0.0254**3 == pytest.approx(3.785411784e-3, rel=1e-12)
    psi = 0.45359237 * 9.80665 / 0.0254**2
    rho = MW * 0.45359237 / 3.785411784e-3
    dv = 90.0 * (0.45 + 25 / 47.25) * 0.3048 / 60
    stop = rho * 4400 * 0.3048 * dv / psi
    assert case["ss_transient_stop_psi"] == pytest.approx(stop, rel=1e-9)
    assert round(case["ss_transient_stop_psi"], 3) == 146.071
    # Field-unit cross-check with the rounded 0.052 psi/ft/ppg and g = 32.174 ft/s^2.
    assert case["ss_transient_stop_psi"] == pytest.approx(
        G * MW * 4400 * 88.1190476 / 60 / 32.174, rel=2e-3)  # 0.052 is 0.10 % high
    # A 20 s ramp exceeds 2 L / a = 9.0909 s: attenuation (40000 / 4400) / 20.
    assert case["ss_transient_ramp_psi"] == pytest.approx(stop * 40000 / 4400 / 20, rel=1e-9)
    # A reversal from +90 to -90 ft/min doubles the velocity change.
    assert case["ss_transient_reversal_psi"] == pytest.approx(2 * stop, rel=1e-9)
    # F7 (fixed, revision G): a boolean trip speed is refused.
    assert case["f7_transient_bool_refusal"].startswith("TypeError: initial_trip_speed_ft_min")


def assert_rig_values(case):
    # H9: triplex output and bottoms-up for the H8 annulus, independent of the
    # module's scale factors: 231 in^3/US gal and 42 US gal/bbl (NIST SP 811
    # (2008), App. B.8) and 12 in/ft.
    liner, stroke, eff, spm = 6.5, 12.0, 0.95, 100.0
    per_stroke = 3 * math.pi / 4 * liner**2 * stroke * eff / (231 * 42)
    assert case["rig_volume_per_stroke_bbl"] == pytest.approx(per_stroke, **EXACT)
    assert case["rig_flow_gpm"] == pytest.approx(per_stroke * spm * 42, **EXACT)
    assert round(case["rig_volume_per_stroke_bbl"], 6) == 0.116972
    assert round(case["rig_flow_gpm"], 3) == 491.282
    annular = math.pi / 4 * (DH**2 - DP**2) * 12 / (231 * 42) * TD
    assert case["rig_annular_volume_bbl"] == pytest.approx(annular, **EXACT)
    assert round(case["rig_annular_volume_bbl"], 3) == 917.998
    assert case["rig_bottoms_up_strokes"] == pytest.approx(annular / per_stroke, **EXACT)
    assert case["rig_bottoms_up_min"] == pytest.approx(annular / per_stroke / spm, **EXACT)
    assert round(case["rig_bottoms_up_min"], 3) == 78.480


def assert_hydraulics_values(case):
    # H8: independent of the module's constants. Annular velocity from
    # 231 in^3/US gal and 12 in/ft; slot-flow Bingham gradient from SI with
    # the exact ft, in, psi and lbf factors (NIST SP 811 (2008), App. B.8).
    q, pv, yp, gap = 400.0, 20.0, 15.0, DH - DP
    exact_av = q * 231 * 4 / (12 * math.pi * (DH**2 - DP**2))
    assert case["hyd_annular_velocity_ft_min"] == pytest.approx(24.51 * q / 47.25, **EXACT)
    assert case["hyd_annular_velocity_ft_min"] == pytest.approx(exact_av, rel=1e-4)
    ft, inch, psi, lbf = 0.3048, 0.0254, 6894.757293168, 4.4482216152605
    viscous = 48 * pv * 1e-3 * (case["hyd_annular_velocity_ft_min"] * ft / 60) / (gap * inch) ** 2
    plastic = 6 * yp * lbf / (100 * ft**2) / (gap * inch)
    gradient = (viscous + plastic) * ft / psi
    assert case["hyd_gradient_psi_ft"] == pytest.approx(gradient, rel=1e-5)
    assert case["hyd_annular_loss_psi"] == pytest.approx(gradient * TD, rel=1e-5)
    assert case["hyd_ecd_ppg"] == pytest.approx(MW + case["hyd_annular_loss_psi"] / (G * TD), **EXACT)
    assert round(case["hyd_annular_loss_psi"], 1) == 541.8
    assert round(case["hyd_ecd_ppg"], 3) == 14.521
    assert case["hyd_cuttings_transport_ratio"] == 1.0


def assert_seat_values(case):
    # H5: public issue #3842, first worked case. Both crossings are below the mudline.
    names = ("deep", "shallow", "top")
    def seats(field):
        return [case[f"seat_{name}_{field}"] for name in names]
    assert seats("ft") == pytest.approx([8800, 3000, 1000], **EXACT)
    assert seats("criterion") == ["fracture_gradient", "fracture_gradient", "profile_top"]
    assert seats("mw_ppg") == pytest.approx([15.5, 12.3, 9.5], **EXACT)
    assert seats("required_fg_ppg") == pytest.approx([16, 12.8, 10], **EXACT)
    assert seats("fg_ppg") == pytest.approx([16, 12.8, 11.6], **EXACT)

    # H6: #3842 publishes 228.8 psi, 0.367 ppg, 325.9 ft and 15.0 bbl.
    assert case["shoe_margin_psi"] == pytest.approx(228.8, **EXACT)
    assert case["ki0_ppg"] == pytest.approx(11 / 30, **EXACT)
    assert round(case["ki0_ppg"], 3) == 0.367
    assert case["capacity_bbl_ft"] == pytest.approx(47.25 / 1029.4, **EXACT)
    # NIST SP 811 (2008) Appendix B.8. Independent geometry in cubic inches.
    geometric = math.pi * 47.25 / 4 * 12 / (231 * 42)
    assert case["capacity_bbl_ft"] == pytest.approx(geometric, rel=5e-5)

    def kick(name):
        return {key: case[f"kick_{name}_{key}"] for key in (
            "intensity_ppg", "minimum_bbl", "height_ft", "volume_bbl", "margin_bbl",
            "status", "passes")}

    swab, tight, design = kick("swab"), kick("tight"), kick("design")
    assert round(swab["height_ft"], 1) == 325.9
    assert round(swab["volume_bbl"], 1) == 15.0
    for row, minimum, passes, status in (
        (swab, 10, True, "meets minimum volume"),
        (tight, 15, False, "below minimum volume"),
    ):
        assert row["intensity_ppg"] == 0
        assert row["minimum_bbl"] == minimum
        assert row["height_ft"] == pytest.approx(8800 / 27, **EXACT)
        assert row["volume_bbl"] == pytest.approx(14.96017097338255, **EXACT)
        assert row["margin_bbl"] == pytest.approx(14.96017097338255 - minimum, **EXACT)
        assert row["passes"] is passes
        assert row["status"] == status
    assert design == dict(intensity_ppg=0.5, minimum_bbl=10, height_ft=0, volume_bbl=0,
                          margin_bbl=-10, status="no tolerance", passes=False)
    assert design["passes"] is False

    # H7: the mud line limits section one and its shoe limits section two.
    first_limit = 11.6 - 0.5
    first_shoe = 6000 + (first_limit - 9.5) * 1000
    limit = 14.6 + (first_shoe - 6000) / 2000 - 0.5
    crossing = 6000 + (limit - 9.5) * 1000
    rows = ("1", "2", "3")
    assert case["seat_step_ft"] == 250
    assert [case[f"top_down_{r}_ft"] for r in rows] == pytest.approx([first_shoe, crossing, 12000], **EXACT)
    assert [case[f"top_down_{r}_criterion"] for r in rows] == ["pore_side", "pore_side", "td"]
    assert [case[f"top_down_{r}_mw_ppg"] for r in rows] == pytest.approx([first_limit, limit, 15.5], **EXACT)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


@pytest.mark.parametrize("error", [
    "pressure", "false_pass", "hydraulics", "rig", "swab", "transient", "cement", "eaton", "window", "rop"])
def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch, error):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        if error == "pressure":
            data["masp_full_psi"] = 12000.0
        elif error == "hydraulics":
            # The former 239400 constant (#5434) gives a 16 % lower loss.
            data["hyd_annular_loss_psi"] *= 0.84
        elif error == "swab":
            # Clinging constant dropped: displacement only.
            data["ss_effective_velocity_ft_min"] = 90.0 * 25 / 47.25
        elif error == "transient":
            # Displacement only: the clinging constant dropped from dv.
            data["ss_transient_stop_psi"] *= (25 / 47.25) / (0.45 + 25 / 47.25)
        elif error == "cement":
            # Excess applied to the shoe track as well as the annulus.
            data["cem_total_slurry_bbl"] += 0.2 * data["cem_shoe_track_bbl"]
        elif error == "window":
            # Kick floor on the P50 pore pressure instead of the P90.
            data["sw_static_low_ppg"] = 13.5 + 0.3
        elif error == "rop":
            # F12 regression: the 2 delta divisor at 0.2 klb.
            data["rop_by_sens_wob_low"] = data["f12_old_sens_wob_low"]
        elif error == "eaton":
            # Sonic ratio not inverted: (dt_obs / dt_n)^3.
            data["pp_eaton_sonic_ppg"] = 19.0 - 10.4 * 1.25**3
        elif error == "rig":
            # A duplex-style double count of the swept volume.
            data["rig_volume_per_stroke_bbl"] *= 2
        else:
            data.update(kick_tight_passes=True, kick_tight_status="meets minimum volume")
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_rendered_hand_steps_match_independent_values():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    section = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    for text in (
        "0.052 × 13.5 × 20 000 = 14 040.000 psi",
        "= −208.000 psi",
        "= 1 196.000 psi",
        "= 11 960.000 psi",
        f"= {annulus(HI):.3f} bbl",
        "= 8 800 ft", "= 3 000 ft", "= 228.800 psi",
        "= 14.960 bbl", "−0.040 bbl", "no tolerance",
        "= 207.492 ft/min", "= 541.775 psi", "= 14.521 ppg",
        "= 0.116972 bbl", "= 491.282 gal/min", "= 917.998 bbl", "= 7 848 strokes",
        "= 78.480 min",
        "= 88.119 ft/min", "= 476.648 psi", "= 13.542 ppg", "is 457.654 psi",
        "= 171.157 ft/min", "gives 586.382 ft/min",
        "= 7 600 ft", "= 11 400 ft", "= 14.900 ppg",
        "3.785411784 L/US gal (NIST Handbook 44, 2024, Appendix C, p. C-18)",
        "= 146.071 psi", "= 66.396 psi", "= 292.141 psi",
        "= 166.483 bbl", "= 309.613 bbl", "= 17 000 ft", "= 14 945.455 psi",
        "margin of 1 677.922 psi", "= 390.026 psi",
        "= 14.473137 ppg", "= 13.6752 ppg", "= 3 391.746 psi", "= 12.477412 ppg",
        "= 14.440776 ppg", "= 15.287379 ppg", "= 0.446604 ppg", "= 14.455015 ppg",
        "is 30.709128 ft/hr", "= 1.023638 ft/hr per klb", "gave 0.716546 (F12)",
        "= 144.641826 ft/hr",
    ):
        assert text in section, text


def test_f3_limits_h9_to_the_checked_rig_functions():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    finding = page.split("<p>F3 (open).", 1)[1].split("</p>", 1)[0]
    assert "only pump_output, annular_capacity and circulation_times are checked [H9]" in finding


def test_rendered_decisions_preserve_both_failures():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    summary = page.split('<h2 id="s1">')[1].split("<h3>Revision history")[0]
    assert "no tolerance" in summary and "−10.000 bbl" in summary
    results = page.split('<h2 id="s7">')[1].split('<h2 id="s8">')[0]
    assert "<td>Volume margin case 2</td><td>-0.03982902661745</td><td>bbl</td>" in results
    assert "<td>Decision case 2</td><td>below minimum volume</td>" in results
    assert "<td>Volume margin case 3</td><td>-10.0</td><td>bbl</td>" in results
    assert "<td>Decision case 3</td><td>no tolerance</td>" in results
