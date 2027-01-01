"""Reviewed scalar calls for static well screens, the F1 and F2 probes and the
revision C casing-seat and kick-tolerance case, the revision D annular
hydraulics case, the revision E pump output and bottoms-up case and the
revision G swab and surge case with the F7 probe, the revision I primary
cementing case with the F8 probe, the revision L pore-pressure case with
the F10 probe, the revision M safe-window and calibration case and the
revision N rate-of-penetration case with the F11 and F12 probes (#7856)."""

import math
from dataclasses import asdict

import numpy as np

from digitalmodel.well.drilling.casing_seats import (
    CasingPressureProfile,
    compare_seat_methods,
    kick_tolerance,
    select_casing_seats,
)
from digitalmodel.well.drilling.cementing import PrimaryCementing
from digitalmodel.well.drilling.dual_gradient import DrillingWindow, DualGradientScreen
from digitalmodel.well.drilling.hydraulics import WellboreHydraulics
from digitalmodel.well.drilling.masp import bottom_hole_pressure, masp_screen, masp_shoe
from digitalmodel.well.drilling.pore_pressure import (
    PorePressureDistribution,
    bowers_pore_pressure,
    calibrate,
    combine_methods,
    eaton_pore_pressure,
    safe_drilling_window,
)
from digitalmodel.well.drilling.rig_calcs import (
    annular_capacity,
    circulation_times,
    pipe_capacity,
    pump_output,
)
from digitalmodel.well.drilling.rop_models import BourgoineYoungROP, WarrenROP
from digitalmodel.well.drilling.swab_surge import SwabSurge

MASP_UNITS = {
    "WD": "ft",
    "TD": "ft",
    "D_shoe": "ft",
    "h_i": "ft",
    "D_h": "in",
    "D_p": "in",
    "MW": "ppg",
    "FG": "ppg",
    "rho_i": "ppg",
    "rho_sw": "ppg",
    "dMW_ob": "ppg",
    "dFG": "ppg",
    "f_hc": "fraction",
    "P_app": "psi",
}
UNITS = {
    **MASP_UNITS,
    "D_pi": "in",
    "Q": "gal/min",
    "PV": "cp",
    "YP": "lbf/100 ft^2",
    "liner": "in",
    "stroke": "in",
    "pump_eff": "fraction",
    "spm": "1/min",
    "V_trip": "ft/min",
    "K_c": "fraction",
    "a_w": "ft/s",
    "t_ramp": "s",
    "D_fc": "ft",
    "f_ex": "fraction",
    "TOC": "ft",
    "L_sp": "ft",
    "rho_sp": "ppg",
    "rho_sl": "ppg",
    "Sv": "ppg",
    "Pn": "ppg",
    "R_obs": "ohm.m",
    "R_n": "ohm.m",
    "dt_obs": "us/ft",
    "dt_n": "us/ft",
    "TVD_pp": "ft",
    "V_p": "ft/s",
    "V_0": "ft/s",
    "A_bw": "-",
    "B_bw": "-",
    "sigma_m": "ppg",
    "PP50": "ppg",
    "PP_sig": "ppg",
    "FG50": "ppg",
    "FG_sig": "ppg",
    "m_kick": "ppg",
    "m_loss": "ppg",
    "dECD": "ppg",
    "PP_meas": "ppg",
    "D_rop": "ft",
    "W_b": "klb",
    "N_r": "rpm",
    "d_b": "in",
    "dP_ob": "kpsi",
    "h_w": "fraction",
    "a1": "-",
    "a2": "-",
    "a3": "-",
    "a4": "1/kpsi",
    "a5": "-",
    "a6": "-",
    "a7": "-",
    "a8": "-",
    "K_wr": "-",
    "a_wr": "-",
    "b_wr": "-",
}


def _masp(inputs):
    # The keyword screens receive every unit; masp_screen takes the MASP inputs.
    return {k: v for k, v in inputs.items() if k in MASP_UNITS}


def screen(**inputs):
    values = asdict(masp_screen(**_masp(inputs)))
    del values["basis"]
    return values


def shoe_probe(**inputs):
    shoe = masp_shoe(inputs["D_shoe"], inputs["FG"], inputs["MW"], inputs["dFG"])
    return {
        "f1_shoe_fg_below_mw_psi": shoe,
        "f1_shoe_broken_down": masp_screen(**_masp(inputs)).shoe_broken_down,
    }


def overbalance_probe(MW, TD, dMW_ob):
    try:
        bottom_hole_pressure(MW, TD, dMW_ob)
    except ValueError as exc:
        if str(exc).startswith("dMW_ob"):
            return {"f2_overbalance_refusal": f"ValueError: {exc}"}
        raise
    raise ValueError("Expected refusal of overbalance at or above MW")


SEAT_BASIS = "assumed, synthetic #3842 profile from the mudline"
SEATS = ("deep", "shallow", "top")
KICKS = ("swab", "tight", "design")
TOP_DOWN = ("1", "2", "3")


def casing_seats_case(D_h, D_p, rho_i):
    """Bottom-up and top-down seats and deep-section kick tolerance, flattened.

    The profile is the part of public issue #3842 at and below a 1000 ft mudline
    (925 ft water and 75 ft air gap). Trip and kick margins are 0.5 ppg each.
    """
    profile = CasingPressureProfile((1000, 6000, 12000), (9, 9, 15), (11.6, 14.6, 17.6), SEAT_BASIS)
    selection = select_casing_seats(
        profile, td_ft=profile.depths_ft[-1], trip_margin_ppg=0.5, kick_margin_ppg=0.5,
        trip_margin_basis=SEAT_BASIS, kick_margin_basis=SEAT_BASIS,
    )
    window = DrillingWindow(
        depths_ft=list(profile.depths_ft), pore_emw_ppg=list(profile.pore_ppg),
        fracture_emw_ppg=list(profile.fracture_ppg),
    )
    screen_ = DualGradientScreen(
        window=window, water_depth_ft=925, air_gap_ft=75,
        kick_margin_ppg=selection.trip_margin_ppg, fracture_margin_ppg=selection.kick_margin_ppg,
    )
    comparison = compare_seat_methods(selection, screen_, step_ft=250)
    deep = selection.sections[0]

    def kick(intensity, minimum):
        return kick_tolerance(
            deep, influx_density_ppg=rho_i, hole_diameter_in=D_h, pipe_diameter_in=D_p,
            design_kick_intensity_ppg=intensity, minimum_volume_bbl=minimum,
            influx_density_basis=SEAT_BASIS, kick_intensity_basis=SEAT_BASIS,
            minimum_volume_basis="assumed volume screen",
        )

    kicks = (kick(0, 10), kick(0, 15), kick(0.5, 10))
    values = {
        "seat_step_ft": comparison.step_ft,
        "shoe_margin_psi": kicks[0].shoe_margin_psi,
        "ki0_ppg": kicks[0].zero_volume_kick_intensity_ppg,
        "capacity_bbl_ft": kicks[0].annular_capacity_bbl_ft,
    }
    for name, section in zip(SEATS, selection.sections, strict=True):
        values |= {
            f"seat_{name}_ft": section.shoe_ft,
            f"seat_{name}_criterion": section.criterion,
            f"seat_{name}_mw_ppg": section.mud_weight_ppg,
            f"seat_{name}_required_fg_ppg": section.required_fracture_ppg,
            f"seat_{name}_fg_ppg": section.fracture_at_shoe_ppg,
        }
    for name, result in zip(KICKS, kicks, strict=True):
        values |= {
            f"kick_{name}_intensity_ppg": result.design_kick_intensity_ppg,
            f"kick_{name}_minimum_bbl": result.minimum_volume_bbl,
            f"kick_{name}_height_ft": result.influx_height_ft,
            f"kick_{name}_volume_bbl": result.volume_bbl,
            f"kick_{name}_margin_bbl": result.volume_bbl - result.minimum_volume_bbl,
            f"kick_{name}_status": result.status,
            f"kick_{name}_passes": result.passes,
        }
    for name, row in zip(TOP_DOWN, comparison.top_down, strict=True):
        values |= {
            f"top_down_{name}_ft": row.seat_ft,
            f"top_down_{name}_criterion": row.criterion,
            f"top_down_{name}_mw_ppg": row.mud_weight_ppg,
        }
    return values


def hydraulics_case(D_h, D_p, D_pi, MW, TD, Q, PV, YP):
    """Laminar Bingham annular velocity, friction gradient, loss, ECD and CTR.

    One pipe-in-hole section over the whole vertical depth TD.
    """
    hyd = WellboreHydraulics(
        pipe_od=D_p, pipe_id=D_pi, hole_diameter=D_h, mud_weight=MW, flow_rate=Q,
        tvd=TD, plastic_viscosity=PV, yield_point=YP,
    )
    loss = hyd.pressure_drop_annulus()
    return {
        "hyd_annular_velocity_ft_min": hyd.annular_velocity(),
        "hyd_gradient_psi_ft": loss / TD,
        "hyd_annular_loss_psi": loss,
        "hyd_ecd_ppg": hyd.ecd(loss),
        "hyd_cuttings_transport_ratio": hyd.cuttings_transport_ratio(),
    }


def rig_calcs_case(D_h, D_p, D_pi, TD, liner, stroke, pump_eff, spm):
    """Triplex delivered volume and flow, then bottoms-up over the TD annulus.

    One gauge pipe-in-hole section over the whole measured depth TD.
    """
    pump = pump_output(liner, stroke, pump_eff, spm)
    annulus = annular_capacity(D_h, D_p) * TD
    pipe = pipe_capacity(D_pi) * TD
    times = circulation_times(pipe, annulus, pump.volume_per_stroke, spm)
    return {
        "rig_volume_per_stroke_bbl": pump.volume_per_stroke,
        "rig_flow_gpm": pump.flow_rate,
        "rig_annular_volume_bbl": annulus,
        "rig_bottoms_up_strokes": times.bottoms_up.strokes,
        "rig_bottoms_up_min": times.bottoms_up.minutes,
    }


def swab_surge_case(
    D_h, D_p, D_pi, MW, TD, PV, YP, V_trip, K_c, dMW_ob, FG, a_w, t_ramp,
):
    """Closed- and open-pipe swab and surge at one trip speed, the safe trip
    speeds in the window from pore MW - dMW_ob to FG, the F7 probe and the
    H11 Joukowsky transients of the closed string (stop, ramped stop and
    reversal from V_trip, wave speed a_w over the TD column).

    One gauge pipe-in-hole section; the friction length is TD, as in H8.
    """
    section = dict(
        pipe_od=D_p, pipe_id=D_pi, hole_diameter=D_h, mud_weight=MW, tvd=TD,
        plastic_viscosity=PV, yield_point=YP, clinging_constant=K_c,
    )
    closed = SwabSurge(**section)
    opened = SwabSurge(**section, pipe_config="open")
    at_speed = closed.evaluate(V_trip)
    limit = closed.max_safe_trip_speed(MW - dMW_ob, FG)
    try:
        closed.transient_pressure(
            True, 0.0, wave_speed_ft_s=4000.0, column_length_ft=TD)
    except TypeError as exc:
        refusal = f"TypeError: {exc}"
    else:
        raise ValueError("Expected refusal of a boolean trip speed (F7)")
    acoustic = dict(wave_speed_ft_s=a_w, column_length_ft=TD)
    return {
        "ss_displacement_factor": closed.displacement_factor(),
        "ss_effective_velocity_ft_min": at_speed.effective_velocity_ft_min,
        "ss_pressure_psi": at_speed.pressure_psi,
        "ss_surge_emw_ppg": at_speed.surge_emw_ppg,
        "ss_swab_emw_ppg": at_speed.swab_emw_ppg,
        "ss_open_displacement_factor": opened.displacement_factor(),
        "ss_open_effective_velocity_ft_min": opened.effective_velocity(V_trip),
        "ss_open_pressure_psi": opened.pressure(V_trip),
        "ss_swab_limit_ft_min": limit.swab_limited_ft_min,
        "ss_surge_limit_ft_min": limit.surge_limited_ft_min,
        "ss_governing_limit_ft_min": limit.governing_ft_min,
        "ss_transient_stop_psi": closed.transient_pressure(V_trip, 0.0, **acoustic),
        "ss_transient_ramp_psi": closed.transient_pressure(
            V_trip, 0.0, **acoustic, ramp_time_s=t_ramp),
        "ss_transient_reversal_psi": closed.transient_pressure(V_trip, -V_trip, **acoustic),
        "f7_transient_bool_refusal": refusal,
    }


def cementing_case(D_h, D_p, D_pi, TD, D_fc, f_ex, TOC, L_sp, MW, rho_sp, rho_sl, FG):
    """Primary cementing of the D_p x D_pi body run as casing to TD in the D_h
    hole: volume budget, cement top from the planned slurry, static pressures
    once the top plug lands (mud above the spacer, displaced with mud MW) and
    the F8 probe (a NumPy Boolean annular excess).

    Vertical well, one gauge section; shoe depth is TD.
    """
    job = PrimaryCementing(
        hole_diameter_in=D_h, casing_od_in=D_p, casing_id_in=D_pi,
        shoe_depth_ft=TD, float_collar_depth_ft=D_fc, annular_excess_fraction=f_ex,
    )
    volumes = job.plan(target_top_of_cement_ft=TOC, spacer_length_ft=L_sp)
    pressures = job.placement_pressures(
        target_top_of_cement_ft=TOC, spacer_length_ft=L_sp, mud_ppg=MW,
        spacer_ppg=rho_sp, slurry_ppg=rho_sl, displacement_ppg=MW,
        fracture_gradient_ppg=FG,
    )
    try:
        PrimaryCementing(
            hole_diameter_in=D_h, casing_od_in=D_p, casing_id_in=D_pi,
            shoe_depth_ft=TD, float_collar_depth_ft=D_fc,
            annular_excess_fraction=np.True_,
        )
    except ValueError as exc:
        refusal = f"ValueError: {exc}"
    else:
        raise ValueError("Expected refusal of a NumPy Boolean excess (F8)")
    return {
        **{f"cem_{k}": v for k, v in asdict(volumes).items()},
        "cem_top_of_cement_ft": job.top_of_cement_ft(volumes.total_slurry_bbl),
        **{f"cem_{k}": v for k, v in asdict(pressures).items()},
        "f8_numpy_bool_refusal": refusal,
    }


def pore_pressure_case(Sv, Pn, R_obs, R_n, dt_obs, dt_n, TVD_pp, V_p, V_0, A_bw, B_bw, sigma_m):
    """Pore pressure at one depth: Eaton (1975) from resistivity and sonic,
    Bowers (1995) from velocity, their combined P50 and spread, the Bowers
    case at the fluid velocity and the F10 probe (a velocity above the loading
    curve's range, now refused). All inputs are assumed."""
    eaton = {"overburden_emw_ppg": Sv, "normal_pressure_emw_ppg": Pn}
    bowers = {"overburden_emw_ppg": Sv, "tvd_ft": TVD_pp, "v0_ft_s": V_0, "a": A_bw, "b": B_bw}
    estimates = {
        "eaton_resistivity": eaton_pore_pressure(**eaton, observed=R_obs, normal=R_n),
        "eaton_sonic": eaton_pore_pressure(**eaton, observed=dt_obs, normal=dt_n, log_type="sonic"),
        "bowers": bowers_pore_pressure(**bowers, velocity_ft_s=V_p),
    }
    spread = combine_methods(estimates, model_sigma_ppg=sigma_m)
    try:
        bowers_pore_pressure(**bowers, velocity_ft_s=20000.0)
    except ValueError as exc:
        fast = f"ValueError: {exc}"
    else:
        raise ValueError("Expected refusal of a negative Bowers pore pressure (F10)")
    return {
        "pp_eaton_resistivity_ppg": estimates["eaton_resistivity"],
        "pp_eaton_sonic_ppg": estimates["eaton_sonic"],
        "pp_bowers_sigma_e_psi": 0.052 * Sv * TVD_pp - 0.052 * estimates["bowers"] * TVD_pp,
        "pp_bowers_ppg": estimates["bowers"],
        "pp_p50_ppg": spread.p50,
        "pp_between_sigma_ppg": spread.between_method_sigma,
        "pp_sigma_ppg": spread.sigma,
        "pp_bowers_below_v0_ppg": bowers_pore_pressure(**bowers, velocity_ft_s=0.8 * V_0),
        "f10_bowers_fast_refusal": fast,
    }


def safe_window_case(PP50, PP_sig, FG50, FG_sig, m_kick, m_loss, dECD, PP_meas):
    """Safe mud-weight window between the P90 pore pressure plus a kick margin and
    the P10 fracture gradient less a loss margin, the circulating ceiling lowered by
    the ECD rise, a larger ECD rise that closes it, and calibration of the pore
    distribution to one measured value by shift and by scale. All inputs are assumed."""
    pore = PorePressureDistribution(p50=PP50, sigma=PP_sig)
    frac = PorePressureDistribution(p50=FG50, sigma=FG_sig)
    margins = {"kick_margin_ppg": m_kick, "loss_margin_ppg": m_loss}
    w = safe_drilling_window(pore, frac, ecd_delta_ppg=dECD, **margins)
    closed = safe_drilling_window(pore, frac, ecd_delta_ppg=1.0, **margins)
    shift = calibrate(pore, measured_emw_ppg=PP_meas, mode="shift")
    scale = calibrate(pore, measured_emw_ppg=PP_meas, mode="scale")
    return {
        "sw_static_low_ppg": w.static_low_emw_ppg,
        "sw_static_high_ppg": w.static_high_emw_ppg,
        "sw_static_width_ppg": w.static_width_ppg,
        "sw_dynamic_high_ppg": w.dynamic_high_emw_ppg,
        "sw_dynamic_width_ppg": w.dynamic_width_ppg,
        "sw_recommended_ppg": w.recommended_mud_weight_ppg(),
        "sw_nominal_low_ppg": w.nominal_low_emw_ppg,
        "sw_nominal_high_ppg": w.nominal_high_emw_ppg,
        "sw_ecd_closed_feasible": closed.dynamic_feasible,
        "sw_ecd_closed_recommended": str(closed.recommended_mud_weight_ppg()),
        "cal_shift_delta_ppg": shift.calibration["delta_ppg"],
        "cal_shift_p90_ppg": shift.p90,
        "cal_scale_factor": scale.calibration["factor"],
        "cal_scale_p90_ppg": scale.p90,
    }


def rop_case(D_rop, W_b, N_r, d_b, dP_ob, h_w, a1, a2, a3, a4, a5, a6, a7, a8, K_wr, a_wr, b_wr):
    """Bourgoyne-Young (module form) and Warren power-law ROP at one assumed
    point, the WOB slope above and below the finite-difference step (F12), a
    Warren fit that recovers its own K, a, b from four exact points, and the
    F11 probe (a NaN WOB). All inputs and coefficients are assumed."""
    # Express revision N's assumed coefficients in field units. The intercept
    # absorbs the 4 klbf/in reference and a3 uses a unit gradient excess.
    by = BourgoineYoungROP(
        a1 + a5 * math.log(4) / 2.303,
        a2 / (1000 * 2.303),
        a3 * 9e-6 / 2.303,
        a4 * 0.052 / (1000 * 2.303),
        a5, a6, a7, a8, pore_gradient_ppg=10.0,
    )
    point = {"depth_ft": D_rop, "rpm": N_r, "bit_dia_in": d_b,
             "overbalance_kpsi": dP_ob, "bit_wear": h_w}
    rop = by.predict(wob_klb=W_b, **point).rop_ft_hr
    low = 0.2
    # F12 probe: the former divisor 2 delta (delta 0.5 klb) over the clamped step.
    old = (by.predict(wob_klb=low + 0.5, **point).rop_ft_hr
           - by.predict(wob_klb=0.0, **point).rop_ft_hr) / (2 * 0.5)
    warren = WarrenROP(K_wr, a_wr, b_wr)
    wobs, rpms = [10.0, 20.0, 30.0, 40.0], [60.0, 120.0, 90.0, 150.0]
    fit = WarrenROP.fit_from_data(
        wobs, rpms, [d_b] * 4, [warren.predict(w, n, d_b).rop_ft_hr for w, n in zip(wobs, rpms)])
    try:
        warren.predict(float("nan"), N_r, d_b)
    except ValueError as exc:
        refusal = f"ValueError: {exc}"
    else:
        raise ValueError("Expected refusal of a NaN WOB (F11)")
    return {
        "rop_by_ft_hr": rop,
        "rop_by_sens_wob": by.sensitivity_wob(wob_klb=W_b, **point),
        "rop_by_sens_wob_low": by.sensitivity_wob(wob_klb=low, **point),
        "f12_old_sens_wob_low": old,
        "rop_warren_ft_hr": warren.predict(W_b, N_r, d_b).rop_ft_hr,
        "rop_fit_K": fit.K,
        "rop_fit_a": fit.a,
        "rop_fit_b": fit.b,
        "f11_warren_nan_refusal": refusal,
    }


ROP_UNITS = {
    "rop_by_ft_hr": "ft/hr",
    "rop_by_sens_wob": "ft/hr per klb",
    "rop_by_sens_wob_low": "ft/hr per klb",
    "f12_old_sens_wob_low": "ft/hr per klb",
    "rop_warren_ft_hr": "ft/hr",
    "rop_fit_K": "-",
    "rop_fit_a": "-",
    "rop_fit_b": "-",
    "f11_warren_nan_refusal": "exception",
}


WINDOW_UNITS = {
    "sw_static_low_ppg": "ppg",
    "sw_static_high_ppg": "ppg",
    "sw_static_width_ppg": "ppg",
    "sw_dynamic_high_ppg": "ppg",
    "sw_dynamic_width_ppg": "ppg",
    "sw_recommended_ppg": "ppg",
    "sw_nominal_low_ppg": "ppg",
    "sw_nominal_high_ppg": "ppg",
    "sw_ecd_closed_feasible": "flag",
    "sw_ecd_closed_recommended": "decision",
    "cal_shift_delta_ppg": "ppg",
    "cal_shift_p90_ppg": "ppg",
    "cal_scale_factor": "ratio",
    "cal_scale_p90_ppg": "ppg",
}


PORE_UNITS = {
    "pp_eaton_resistivity_ppg": "ppg",
    "pp_eaton_sonic_ppg": "ppg",
    "pp_bowers_sigma_e_psi": "psi",
    "pp_bowers_ppg": "ppg",
    "pp_p50_ppg": "ppg",
    "pp_between_sigma_ppg": "ppg",
    "pp_sigma_ppg": "ppg",
    "pp_bowers_below_v0_ppg": "ppg",
    "f10_bowers_fast_refusal": "exception",
}


CEMENTING_UNITS = {
    "cem_nominal_annular_slurry_bbl": "bbl",
    "cem_annular_excess_bbl": "bbl",
    "cem_shoe_track_bbl": "bbl",
    "cem_total_slurry_bbl": "bbl",
    "cem_spacer_bbl": "bbl",
    "cem_displacement_to_bump_bbl": "bbl",
    "cem_top_of_cement_ft": "ft",
    "cem_annulus_shoe_psi": "psi",
    "cem_fracture_shoe_psi": "psi",
    "cem_fracture_margin_psi": "psi",
    "cem_annulus_collar_psi": "psi",
    "cem_casing_collar_psi": "psi",
    "cem_bump_differential_psi": "psi",
    "cem_plug_underside_psi": "psi",
    "f8_numpy_bool_refusal": "exception",
}


SWAB_SURGE_UNITS = {
    "ss_displacement_factor": "ratio",
    "ss_effective_velocity_ft_min": "ft/min",
    "ss_pressure_psi": "psi",
    "ss_surge_emw_ppg": "ppg",
    "ss_swab_emw_ppg": "ppg",
    "ss_open_displacement_factor": "ratio",
    "ss_open_effective_velocity_ft_min": "ft/min",
    "ss_open_pressure_psi": "psi",
    "ss_swab_limit_ft_min": "ft/min",
    "ss_surge_limit_ft_min": "ft/min",
    "ss_governing_limit_ft_min": "ft/min",
    "ss_transient_stop_psi": "psi",
    "ss_transient_ramp_psi": "psi",
    "ss_transient_reversal_psi": "psi",
    "f7_transient_bool_refusal": "exception",
}


RIG_UNITS = {
    "rig_volume_per_stroke_bbl": "bbl",
    "rig_flow_gpm": "gal/min",
    "rig_annular_volume_bbl": "bbl",
    "rig_bottoms_up_strokes": "strokes",
    "rig_bottoms_up_min": "min",
}


HYDRAULICS_UNITS = {
    "hyd_annular_velocity_ft_min": "ft/min",
    "hyd_gradient_psi_ft": "psi/ft",
    "hyd_annular_loss_psi": "psi",
    "hyd_ecd_ppg": "ppg",
    "hyd_cuttings_transport_ratio": "ratio",
}


SEAT_UNITS = {
    "seat_step_ft": "ft",
    "shoe_margin_psi": "psi",
    "ki0_ppg": "ppg",
    "capacity_bbl_ft": "bbl/ft",
    **{f"seat_{n}_{k}": u for n in SEATS for k, u in (
        ("ft", "ft"), ("criterion", "criterion"), ("mw_ppg", "ppg"),
        ("required_fg_ppg", "ppg"), ("fg_ppg", "ppg"))},
    **{f"kick_{n}_{k}": u for n in KICKS for k, u in (
        ("intensity_ppg", "ppg"), ("minimum_bbl", "bbl"), ("height_ft", "ft"),
        ("volume_bbl", "bbl"), ("margin_bbl", "bbl"), ("status", "decision"),
        ("passes", "flag"))},
    **{f"top_down_{n}_{k}": u for n in TOP_DOWN for k, u in (
        ("ft", "ft"), ("criterion", "criterion"), ("mw_ppg", "ppg"))},
}

RESULT_UNITS = {
    "masp_psi": "psi",
    "governing_case": "case",
    "bottom_hole_psi": "psi",
    "shut_in_surface_psi": "psi",
    "mud_column_holds_well": "flag",
    "mudline_differential_psi": "psi",
    "masp_partial_psi": "psi",
    "masp_full_psi": "psi",
    "masp_shoe_psi": "psi",
    "shoe_broken_down": "flag",
    "influx_volume_bbl": "bbl",
    "annulus_below_mudline_bbl": "bbl",
    "f1_shoe_fg_below_mw_psi": "psi",
    "f1_shoe_broken_down": "flag",
    "f2_overbalance_refusal": "exception",
    "masp_shoe": "psi",
    "bottom_hole_pressure": "psi",
    **SEAT_UNITS,
    **HYDRAULICS_UNITS,
    **RIG_UNITS,
    **SWAB_SURGE_UNITS,
    **CEMENTING_UNITS,
    **PORE_UNITS,
    **WINDOW_UNITS,
    **ROP_UNITS,
}

FUNCTIONS = {
    "bottom_hole_pressure": bottom_hole_pressure,
    "masp_shoe": masp_shoe,
    "masp_screen": screen,
    "shoe_probe": shoe_probe,
    "overbalance_probe": overbalance_probe,
    "casing_seats_case": casing_seats_case,
    "hydraulics_case": hydraulics_case,
    "rig_calcs_case": rig_calcs_case,
    "swab_surge_case": swab_surge_case,
    "cementing_case": cementing_case,
    "pore_pressure_case": pore_pressure_case,
    "safe_window_case": safe_window_case,
    "rop_case": rop_case,
}
