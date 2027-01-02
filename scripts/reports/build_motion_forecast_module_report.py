# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the motion_forecast module report: core sub-package and the skill and feedback loop (#7107)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/motion_forecast"
OUT = "docs/reports/modules/motion_forecast"
FIXTURE = "tests/motion_forecast/fixtures/orcaflex_rao_min.yml"
MODULES = ("conventions.py", "models.py", "rao_adapter.py", "reconstruct.py",
           "derived.py", "criteria.py", "decision.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the core of motion_forecast: code review, "
        "hand-calculated worked example (one wave component through a two-period, "
        "two-heading RAO file to the crane-tip vertical velocity and the rolling "
        "go/no-go) and a wave-amplitude sweep. GridRAO.H held the edge value "
        "outside the RAO grid, so a 180 deg component on a 0-90 deg grid took the "
        "90 deg transfer and a 20 s component took the 10 s one; it now raises "
        "ValueError, and a heading one turn away (360 deg) wraps onto the grid."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Check RAO coordinates against each endpoint and reject invalid numeric inputs "
        "in grids and criteria. Require two times for velocity and use second-order "
        "end differences with three or more samples. This reduces the initial "
        "velocity error in the worked example from 42.5% to 0.86%."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": (
        "Review skill and feedback of the measured-motion loop and work them by hand: "
        "pooled heave bias 0.125 m and RMSE 0.395285 m over two records, and the "
        "operable fraction of eight go/no-go states. Three fixes: a DOF with no finite "
        "residual reported RMSE and bias 0.0 from zero samples and now reports None "
        "(F9); operability_summary read the text 'GO' as not operable and now "
        "refuses any value that is not a DecisionState (F10); error_vs_lead_time "
        "returned an empty curve for n_bins 0 or below and read True as one bin, "
        "and now refuses them (F11)."
    ),
}, {
    "revision": "D", "date": "2026-12-27",
    "change": (
        "Review wave_source, the synthetic phased-sea fallback, and work it by hand: "
        "one bin carries the whole variance Hs^2 / 16, so a 2 m sea in one component "
        "has amplitude 2 / (2 sqrt 2) = 0.707107 m. Two fixes: n_components 0 returned "
        "an empty forecast for any Hs, and a float or True was not refused with the "
        "reason (F12); a NaN or infinite heading was put on every component (F13). "
        "Both are now refused with ValueError."
    ),
}, {
    "revision": "E", "date": "2026-12-27",
    "change": (
        "Review wave_forecast, the short-crested phased forecast and its horizons, and "
        "calculate the group-arrival time spread. Two equal components at 0.5 and "
        "1.0 rad/s have deep-water group velocities g and g / 2, so a 1000 m aperture "
        "gives 1000 / g = 101.971621 s. Prediction horizon NOT_EVALUATED. Three fixes: n_freq 0 returned a forecast with "
        "no components (F14); a NaN or infinite mean heading was put on every component "
        "or reported as a degenerate spread (F15); dpz_horizon returned NaN for a NaN "
        "aperture and 0 s for an energetic fraction of 0 (F16). All are now refused "
        "with ValueError."
    ),
}, {
    "revision": "F", "date": "2026-12-27",
    "change": (
        "Fix F7: GridRAO takes mirror_xz for a hull symmetric about its xz plane, "
        "with both the RAO origin and phase origin on the centreline. A "
        "0-180 deg grid is extended to -180-180 deg by the reflection y -> -y (heading "
        "beta to -beta): surge, heave and pitch keep their sign, sway, roll and yaw "
        "change it (derived here). Worked by hand on a three-heading grid: yaw at 270 "
        "deg is minus yaw at 90 deg. The option is off by default, and a grid that does "
        "not run from 0 to 180 deg is refused."
    ),
}, {
    "revision": "G", "date": "2026-12-27",
    "change": (
        "Review measured and measured_source, the measured-motion record and its "
        "ingest, and work them by hand: a 20 s window on a record from 100 to 160 s at "
        "1 s keeps t >= 140 s, so 21 samples, and a two-row CSV has now = 10.5 s with "
        "the second row's values. Three fixes: an infinite time stamp passed the "
        "ascending check and became now (F17); window(NaN) raised 't must be a "
        "non-empty 1-D array' and window(True) was read as 1 s (F18); a negative or "
        "NaN noise_std in SyntheticMMS returned the noiseless truth and an infinite one "
        "gave infinite motions (F19). All are now refused with ValueError."
    ),
}, {
    "revision": "H", "date": "2026-12-27",
    "change": (
        "Review reference_compare, the forecast-against-reference error by lead time, "
        "and work it by hand: a 1 m, 10 s cosine sampled at 0.5 s over two 20 s bins "
        "has m0 = 0.5 m2, so a reference of s times the forecast gives nrmse = |1 - s|: "
        "1 against a flat sea, 0 against itself, 2 against its negative and 0.5 at half "
        "height, with 40 samples per bin. One fix: a component with a NaN phase or "
        "heading, or an infinite or boolean amplitude, returned NaN (or a silent 1 m) in "
        "a bin holding samples, which reads like an empty bin (F20). It is now refused "
        "by name."
    ),
}, {
    "revision": "I", "date": "2026-12-27",
    "change": (
        "Review recalibrate, the per-DOF affine output correction gain x + bias, and work "
        "it by hand: with the forecast sin(2 pi t / 10) sampled at 0.5 s over 20 s and a "
        "measured heave of 2 x + 0.5, least squares gives gain 2 and bias 0.5; a constant "
        "forecast falls back to gain 1 and a bias equal to the mean difference. One fix: "
        "a DOF whose overlaps hold no finite measured and forecast pair gave NaN gain, "
        "bias and RMSE with only a NumPy warning (F21). It is now refused by name."
    ),
}, {
    "revision": "J", "date": "2026-12-27",
    "change": (
        "Review reconcile and work seam_offset and overlap_error by hand: a forecast on "
        "even nodes 0 to 10 s (heave t, roll t squared) against a measured record at 1 s "
        "from 2 to 8 s (heave 2t + 0.5, roll t squared) gives the heave seam offset "
        "8.5 m, heave bias 5.5 m and RMSE sqrt(239.75 / 7), and, from the linear "
        "resampling, roll bias -3/7 and RMSE sqrt(3/7). One fix: min_overlap_samples "
        "accepted True, 0, negative, fractional and NaN values and raised TypeError for "
        "None or text (F22). It now shall be an integer >= 1. One open finding: a NaN "
        "in a measured or resampled forecast value at a measured timestamp gives NaN "
        "RMSE and bias without a warning (F23)."
    ),
}, {
    "revision": "K", "date": "2026-12-27",
    "change": (
        "Fix F23 in reconcile.overlap_error: an aligned pair with a non-finite measured "
        "or resampled forecast value is dropped from that DOF "
        "and counted in dropped_samples. A DOF left with fewer than min_overlap_samples "
        "finite pairs gets None RMSE, bias and correlation instead of NaN. Worked by "
        "hand: with the revision J records and the heave sample at 5 s lost, the heave "
        "residual t + 0.5 at 2, 3, 4, 6, 7 and 8 s gives bias 33 / 6 = 5.5 m and RMSE "
        "sqrt(209.5 / 6)."
    ),
}, {
    "revision": "L", "date": "2026-12-27",
    "change": (
        "Work reconcile.measured_status by hand at 1 s from 0 to 4 s. Helideck "
        "inclination hypot(roll, pitch) of 0, 1, 2, 5 and 5 deg against caution 3 and "
        "limit 4 deg is NO_GO now; a latest 3 deg stays GO (strict boundary) and 3.5 deg "
        "is MARGINAL. Heave 0, 0, 0, 0.6 and 1.4 m gives (3 x 1.4 - 4 x 0.6 + 0) / 2 = "
        "0.9 m/s at 4 s, MARGINAL against 0.5 and 1.0 m/s. A latest dropout is NO_GO and "
        "one sample is refused. No defect is found. One open finding: an earlier dropout "
        "leaves the latest state GO, while rolling_decision gives NO_GO for any "
        "non-finite value (F24)."
    ),
}, {
    "revision": "M", "date": "2026-12-28",
    "change": (
        "Work top_tension by hand for a lumped line of m = 10 000 kg and k = EA/L = "
        "40 000 N/m with zeta 0.05: wn = 2 rad/s and c = 2000 N s/m. The base-excited "
        "transmissibility is sqrt(1.0025 / 0.565) = 1.332042 at r = 0.5 and sqrt(101) "
        "at r = 1, and the force per metre of base heave is m omega^2 times it. A still "
        "record keeps the static tension (DAF 1); 1 m heave at 1 rad/s gives a steady "
        "tension amplitude within 1 % of 13 320 N; 2 m at resonance goes slack and the "
        "DAF is flagged invalid. No defect is found."
    ),
}, {
    "revision": "N", "date": "2026-12-28",
    "change": (
        "Work irf by hand. A flat heave RAO of 0.5 m/m up to omega_max 6 rad/s has "
        "h(tau) = 0.5 sin(6 tau) / (pi tau): h(0) = 3 / pi = 0.954930 and h(1 s) = "
        "-0.044470 per second. A 0.5 m, 10 s wave convolved with it gives 0.25 m at "
        "60 s, within 0.15 % of a |H|. A lightly damped resonance (zeta 0.01 at "
        "0.8 rad/s) is refused at tau_max 60 s. One fix: reconstruct_motion and "
        "reconstruct_motion_irf summed a DOF listed twice into one key, so "
        "dofs=('heave', 'heave') gave 0.5 m against 0.25 m; a repeated DOF is now "
        "refused (F25)."
    ),
}, {
    "revision": "O", "date": "2026-12-28",
    "change": (
        "Work cummins by hand. A constant retardation kernel kappa turns the memory "
        "integral into kappa x(t), an added stiffness: (1000 + 1000) x'' + (6000 + 2000) x "
        "= 8000 N gives wn = 2 rad/s and x = 1 - cos(2 t), peak 2 m at pi/2 s, and the "
        "run equals a stiffness-only run within 1e-12 m. A flat damping of 500 to 3 rad/s "
        "gives K(0) = 3000 / pi = 954.930 and K(t) = (1000 / pi) sin(3 t) / t; "
        "Ogilvie's relation returns A_inf = 2000 within 0.012 %. The coupled solver "
        "with diagonal matrices equals the one-DOF solver. No defect is found."
    ),
}, {
    "revision": "P", "date": "2026-12-28",
    "change": (
        "Work workflow by hand. generic_vessel_rao at resonance has amplitude 1 / (2 zeta) times its "
        "roll-off and wave-number factors: heave 1.979656 m/m at 10 s, pitch 3.126409 deg/m "
        "at 12 s and roll 11.910291 deg/m at 13 s, each lagging by 90 deg; heave tends to "
        "1 m/m in long waves. A router run of 16 components over 60 s at dt 0.5 s gives 121 "
        "samples. Two open findings: F26, an empty config runs a built-in sea (48 components, "
        "90 s); F27, the generic RAO ignores the heading. No code change."
    ),
}, {
    "revision": "Q", "date": "2026-12-28",
    "change": "Differentiate each wave component at strictly increasing sample times. Require complete velocity histories and finite, ordered thresholds on direct criterion construction.",
}, {
    "revision": "R", "date": "2026-12-28",
    "change": (
        "Bound the upstream horizon by the fastest significant group. Preserve "
        "uniform spreading at 180 degrees and reject zero-energy bands for positive Hs."
    ),
}]
LOOP_MODULES = ("skill.py", "feedback.py", "wave_source.py", "wave_forecast.py")
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", *MODULES, *LOOP_MODULES, "reconcile.py", "top_tension.py", "irf.py", "cummins.py", "workflow.py", "measured.py", "measured_source.py", "reference_compare.py", "recalibrate.py", "criteria_defaults.yml",
    "docs/agent-pack.md")] + [
    "tests/motion_forecast/test_skill.py",
    "tests/reporting/test_motion_forecast_workflow_report_7107.py",
    "tests/motion_forecast/test_feedback.py",
    "tests/motion_forecast/test_skill_feedback_inputs_7107.py",
    "tests/motion_forecast/test_wave_source_inputs_7107.py",
    "tests/motion_forecast/test_wave_forecast_inputs_7107.py",
    "tests/motion_forecast/test_rao_mirror_7107.py",
    "src/digitalmodel/marine_ops/marine_analysis/parsers/orcaflex_yml_parser.py",
    "tests/motion_forecast/test_measured_inputs_7107.py",
    "tests/motion_forecast/test_reference_compare_inputs_7107.py",
    "tests/motion_forecast/test_recalibrate_inputs_7107.py",
    "tests/motion_forecast/test_reconcile_inputs_7107.py",
    "src/digitalmodel/decision_spine.py",
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/common/validate.py",
    "tests/motion_forecast/test_criteria.py",
    "tests/motion_forecast/test_top_tension.py",
    "tests/motion_forecast/test_duplicate_dofs_7107.py",
    "tests/motion_forecast/test_irf.py",
    FIXTURE,
    "scripts/reports/build_motion_forecast_module_report.py",
    "tests/reporting/test_motion_forecast_module_report.py",
    "tests/motion_forecast/test_rao_file.py",
    "tests/motion_forecast/test_reconstruct.py",
    "tests/motion_forecast/test_derived.py",
    "tests/motion_forecast/test_decision.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "RAOSource": ("-", "Solver of an RAO file: orcaflex, aqwa or canonical."),
    "normalize_phase_deg": ("RAO phase [deg]; RAOSource.", "Phase [deg] in the canonical lead convention (AQWA negated)."),
    "heading_going_to_deg": ("Heading [deg]; coming_from flag.", "Going-to heading [deg] in [0, 360)."),
    "GRAVITY": ("-", "9.80665 m/s2."),
    "DOF_NAMES": ("-", "surge, sway, heave, roll, pitch, yaw."),
    "ROTATION_DOFS": ("-", "roll, pitch, yaw (degrees)."),
    "WaveComponent": ("omega [rad/s]; amplitude [m]; phase [rad]; heading [deg, going-to].", "One phased cosine component."),
    "WaveForecast": ("Components; horizon [s]; origin time [s]; phase reference (x, y) [m]; depth [m] or None.", "Phase-resolved forecast at a reference point."),
    "MotionForecast": ("Time grid [s]; DOF series (m, deg); horizon bounds.", "Reconstructed motion; significant (2 x std) and max_abs helpers."),
    "GridRAO": ("DisplacementRAO or RAO file; RAOSource; mirror_xz; phase_origin_y_m [m].", "Complex H(dof, omega, heading) by bilinear complex interpolation; outside the grid raises."),
    "AnalyticRAO": ("Callable per DOF.", "Complex H(dof, omega, heading); a missing DOF gives 0."),
    "wavenumber": ("omega [rad/s]; depth [m] or None.", "k [1/m] from omega2 = g k tanh(k h), deep water omega2 / g."),
    "reconstruct_motion": ("WaveForecast; RAO; asset (x, y) [m]; dt [s] or time grid.", "MotionForecast inside the predictable zone; outside it raises."),
    "vertical_motion_at": ("MotionForecast; point (rx, ry, rz) [m].", "Vertical displacement [m] = heave - rx pitch + ry roll (rad)."),
    "time_derivative": ("Time [s]; series.", "Derivative on at least two increasing times, with second-order ends from three samples."),
    "GoverningSeries": ("-", "Name, time, magnitude series and unit."),
    "vertical_velocity_magnitude": ("MotionForecast; point [m].", "|dz/dt| [m/s] at the point."),
    "vertical_excursion_magnitude": ("MotionForecast; point [m].", "|z| [m] at the point."),
    "heave_velocity_magnitude": ("MotionForecast.", "|d heave/dt| [m/s] at the motion origin."),
    "inclination_deg": ("MotionForecast.", "hypot(roll, pitch) [deg]."),
    "available_governing": ("-", "Names of the six governing quantities."),
    "compute_governing": ("MotionForecast; governing name; point [m].", "GoverningSeries; an unknown name raises."),
    "Criterion": ("Key, label, governing, caution, limit, unit, alpha, basis, point.", "One go/no-go criterion; warning_factor = caution / limit."),
    "load_criteria": ("YAML path or None (bundled defaults).", "Criteria by key; 0 < caution <= limit enforced."),
    "RollingDecision": ("-", "State now, current value, lead times to caution and limit [s], per-sample states."),
    "rolling_decision": ("MotionForecast; Criterion; optional point [m].", "RollingDecision; invalid velocity histories raise before classification. Any non-finite governing result that reaches classification gives NO-GO now."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a vessel, site or operation.
INPUTS = {
    "amplitude_m": 0.5, "period_s": 10.0, "phase_rad": 0.0, "heading_deg": 0.0,
    "phase_reference_m": [0.0, 0.0], "asset_location_m": [50.0, 0.0],
    "horizon_s": 60.0, "dt_s": 0.2, "finite_depth_m": 20.0,
    "criterion": "crane_lift", "refused_heading_deg": 180.0, "refused_period_s": 20.0,
    "sweep_amplitude_m": [0.25, 0.4, 0.5, 0.6, 0.65, 0.8],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.motion_forecast import (
        GridRAO, WaveComponent, WaveForecast, compute_governing, load_criteria,
        reconstruct_motion, rolling_decision, wavenumber)
    from digitalmodel.motion_forecast.conventions import RAOSource

    i = INPUTS
    omega = 2.0 * math.pi / i["period_s"]
    rao = GridRAO.from_file(str(ROOT / FIXTURE), RAOSource.ORCAFLEX)
    crit = load_criteria()[i["criterion"]]

    def run(amplitude):
        fc = WaveForecast([WaveComponent(omega, amplitude, i["phase_rad"], i["heading_deg"])],
                          horizon=i["horizon_s"], phase_reference_location=tuple(i["phase_reference_m"]))
        motion = reconstruct_motion(fc, rao, asset_location=tuple(i["asset_location_m"]), dt=i["dt_s"])
        return motion, rolling_decision(motion, crit)

    motion, dec = run(i["amplitude_m"])
    vel = compute_governing(motion, crit.governing, crit.poi_offset)
    refusals = {}
    for key, args in (("heading", (omega, i["refused_heading_deg"])),
                      ("period", (2.0 * math.pi / i["refused_period_s"], i["heading_deg"]))):
        try:
            rao.H("heave", *args)
            refusals[key] = "accepted"
        except ValueError as exc:
            refusals[key] = str(exc)
    heave_h, pitch_h = rao.H("heave", omega, 0.0), rao.H("pitch", omega, 0.0)
    sweep = []
    for a in i["sweep_amplitude_m"]:
        m, d = run(a)
        sweep.append({"amplitude_m": a, "state_now": d.display,
                      "peak_velocity_ms": float(max(d.values)),
                      "lead_time_to_caution_s": d.lead_time_to_caution,
                      "lead_time_to_no_go_s": d.lead_time_to_no_go})
    return {
        "inputs": i,
        "omega_rad_s": omega,
        "wavenumber_deep_per_m": wavenumber(omega),
        "wavenumber_finite_depth_per_m": wavenumber(omega, i["finite_depth_m"]),
        "rao_heave": {"amplitude": abs(heave_h), "phase_deg": math.degrees(math.atan2(heave_h.imag, heave_h.real))},
        "rao_pitch": {"amplitude_deg_per_m": abs(pitch_h), "phase_deg": math.degrees(math.atan2(pitch_h.imag, pitch_h.real))},
        "rao_refusals": refusals,
        "heave_at_t0_m": float(motion.dof["heave"][0]),
        "pitch_at_t0_deg": float(motion.dof["pitch"][0]),
        "heave_significant_m": motion.significant("heave"),
        "criterion": {"key": crit.key, "governing": crit.governing, "caution": crit.caution,
                      "limit": crit.limit, "unit": crit.unit, "alpha": crit.alpha,
                      "basis": crit.basis, "poi_offset_m": list(crit.poi_offset)},
        "crane_tip_velocity_at_t0_ms": float(vel.values[0]),
        "crane_tip_velocity_peak_ms": float(max(vel.values)),
        "decision": {"state_now": dec.display, "current_value_ms": dec.current_value,
                     "lead_time_to_caution_s": dec.lead_time_to_caution,
                     "lead_time_to_no_go_s": dec.lead_time_to_no_go,
                     "n_samples": int(len(dec.t))},
        "amplitude_sweep": sweep,
        "loop": calculate_loop(),
        "wave_source": calculate_wave_source(),
        "wave_forecast": calculate_wave_forecast(),
        "rao_mirror": calculate_rao_mirror(),
        "measured": calculate_measured(),
        "reference_compare": calculate_reference_compare(),
        "recalibrate": calculate_recalibrate(),
        "reconcile": calculate_reconcile(),
        "top_tension": calculate_top_tension(),
        "irf": calculate_irf(),
        "cummins": calculate_cummins(),
        "workflow": calculate_workflow(),
    }


def calculate_top_tension():
    """top_tension: lumped SDOF line, transmissibility and time-domain screen [M]."""
    import numpy as np

    from digitalmodel.motion_forecast.measured import MeasuredMotion
    from digitalmodel.motion_forecast.models import DOF_NAMES
    from digitalmodel.motion_forecast.top_tension import (
        LumpedLine, displacement_transmissibility, dynamic_tension, force_transmissibility)

    line = LumpedLine(payload_mass=9000.0, added_mass=1000.0, ea=4.0e6, length=100.0,
                      damping_ratio=0.05, static_tension=50000.0)

    def heave(amplitude, omega, duration, dt):
        t = np.arange(0.0, duration + dt / 2, dt)
        dof = {d: np.zeros_like(t) for d in DOF_NAMES}
        dof["heave"] = amplitude * np.sin(omega * t)
        return MeasuredMotion(t=t, dof=dof)

    def sig(value, digits):
        # Last-place float noise differs between numpy builds; the committed
        # record keeps digits well inside every tolerance of the oracle.
        return float(f"{value:.{digits}g}")

    def screen(result, settled_from=None):
        out = {"daf": sig(result.daf, 10), "min_tension_N": sig(result.min_tension, 10),
               "snatch": bool(result.snatch), "daf_valid": bool(result.daf_valid)}
        if settled_from is not None:
            tail = result.tension[result.t >= settled_from]
            out["tension_amplitude_N"] = sig((tail.max() - tail.min()) / 2.0, 10)
        return out

    return {
        "m_kg": line.m, "k_N_per_m": line.k, "c_Ns_per_m": sig(line.c, 13),
        "wn_rad_s": sig(line.wn, 13),
        "displacement_transmissibility_r_0_5": sig(displacement_transmissibility(1.0, line), 13),
        "force_transmissibility_r_0_5_N_per_m": sig(force_transmissibility(1.0, line), 13),
        "displacement_transmissibility_r_1": sig(displacement_transmissibility(2.0, line), 13),
        "force_transmissibility_r_1_N_per_m": sig(force_transmissibility(2.0, line), 13),
        "still_water": screen(dynamic_tension(heave(0.0, 1.0, 20.0, 0.1), line)),
        "steady_r_0_5": screen(dynamic_tension(heave(1.0, 1.0, 300.0, 0.05), line), 150.0),
        "resonant_2_m": screen(dynamic_tension(heave(2.0, 2.0, 60.0, 0.05), line)),
    }


def calculate_irf():
    """irf: flat-RAO impulse response, one convolved wave and a refusal [N]."""
    import numpy as np

    from digitalmodel.motion_forecast import WaveComponent, WaveForecast
    from digitalmodel.motion_forecast.irf import motion_irf, reconstruct_motion_irf
    from digitalmodel.motion_forecast.rao_adapter import AnalyticRAO

    flat = AnalyticRAO({"heave": lambda omega, heading: 0.5})
    tau, h = motion_irf(flat, "heave", tau_max=60.0, dtau=0.2)

    def at(seconds):
        return float(h[int(np.argmin(np.abs(tau - seconds)))])

    def forecast(omega):
        return WaveForecast([WaveComponent(omega, 0.5, 0.0, 0.0)], horizon=200.0,
                            phase_reference_location=(0.0, 0.0))

    motion = reconstruct_motion_irf(forecast(2.0 * math.pi / 10.0), flat, dt=0.2, tau_max=60.0)
    resonant = AnalyticRAO({"heave": lambda omega, heading: 1.0 / complex(
        1.0 - (omega / 0.8) ** 2, 2.0 * 0.01 * omega / 0.8)})
    try:
        reconstruct_motion_irf(forecast(0.8), resonant, dt=0.2, tau_max=60.0)
        refusal = "accepted"
    except ValueError as exc:
        refusal = str(exc).split(" (error")[0]
    try:
        reconstruct_motion_irf(forecast(2.0 * math.pi / 10.0), flat, dt=0.2, tau_max=60.0,
                               dofs=("heave", "heave"))
        repeated = "accepted"
    except ValueError as exc:
        repeated = f"ValueError: {exc}"
    x = motion.dof["heave"]
    return {
        "h_0_per_s": float(f"{at(0.0):.12g}"),
        "h_1_s_per_s": float(f"{at(1.0):.12g}"),
        "first_time_s": float(motion.t[0]),
        "heave_at_60_s_m": float(f"{x[0]:.10g}"),
        "heave_peak_m": float(f"{np.max(np.abs(x)):.10g}"),
        "transfer_error": float(f"{motion.metadata['transfer_error']:.6g}"),
        "n_samples": int(len(x)),
        "resonance_refusal": refusal,
        "f25_repeated_dof_refusal": repeated,
    }


# [H] synthetic router run; the generic RAO is the module's demo vessel, not a real one.
WORKFLOW = {"sea": {"hs": 2.0, "tp": 10.0, "n_components": 16, "horizon": 60.0, "seed": 1},
            "rao": {"source": "analytic"}, "asset": {"dt": 0.5},
            "resonance_periods_s": {"heave": 10.0, "pitch": 12.0, "roll": 13.0}}


def calculate_workflow():
    """Report the fixed revision P demo case, including F26 and F27."""
    from digitalmodel.motion_forecast.workflow import generic_vessel_rao, router

    w, rao = WORKFLOW, generic_vessel_rao()

    # As for the mirrored RAOs, drop platform-dependent last bits only in the report.
    at_res = {}
    for dof, period in w["resonance_periods_s"].items():
        h = rao.H(dof, 2.0 * math.pi / period, 0.0)
        at_res[dof] = {"amplitude": round(abs(h), 12),
                       "phase_deg": math.degrees(math.atan2(h.imag, h.real))}
    cfg = {"motion_forecast": {k: dict(w[k]) for k in ("sea", "rao", "asset")}}
    res = router(cfg)["motion_forecast"]["results"]
    empty = router({})["motion_forecast"]["results"]
    roll_w = 2.0 * math.pi / w["resonance_periods_s"]["roll"]
    return {
        "inputs": w,
        "generic_rao_at_resonance": at_res,
        "heave_at_0_01_rad_s": abs(rao.H("heave", 0.01, 0.0)),
        "router_run": {"n_components": res["n_components"], "horizon": res["horizon"],
                       "n_samples": len(res["t"]), "t_first": res["t"][0], "t_last": res["t"][-1],
                       "significant": {d: round(v, 12) for d, v in res["significant"].items()}},
        "f26_empty_config": {"n_components": empty["n_components"], "horizon": empty["horizon"],
                             "n_samples": len(empty["t"])},
        "f27_roll_head_over_beam": abs(rao.H("roll", roll_w, 180.0)) / abs(rao.H("roll", roll_w, 90.0)),
    }


def calculate_cummins():
    """cummins: step load with a constant kernel, flat-damping kernel and Ogilvie [O]."""
    import numpy as np

    from digitalmodel.motion_forecast import WaveComponent, WaveForecast
    from digitalmodel.motion_forecast.cummins import (
        added_mass_infinite, cummins_forecast, retardation_kernel, simulate_cummins,
        simulate_cummins_coupled)
    from digitalmodel.motion_forecast.rao_adapter import AnalyticRAO

    mass, a_inf, stiffness, kappa, force0, dt = 1000.0, 1000.0, 6000.0, 2000.0, 8000.0, 0.01
    n = int(round(4.0 * math.pi / dt)) + 1
    t = dt * np.arange(n)
    force = np.full(n, force0)
    x = simulate_cummins(mass, a_inf, stiffness, np.full(n, kappa), dt, force)
    x_stiff = simulate_cummins(mass, a_inf, stiffness + kappa, np.zeros(1), dt, force)
    wn = math.sqrt((stiffness + kappa) / (mass + a_inf))
    closed = force0 / (stiffness + kappa) * (1.0 - np.cos(wn * t))

    b0, w_max = 500.0, 3.0
    omega = np.linspace(0.0, w_max, 3001)
    damping = np.full(omega.size, b0)
    k_hand = retardation_kernel(omega, damping, np.array([0.0, 1.0, 2.0]))
    tk = np.arange(0.0, 400.0, 0.01)
    kernel = np.concatenate([retardation_kernel(omega, damping, chunk)
                             for chunk in np.array_split(tk, 20)])
    w_ogilvie = np.array([0.5, 1.0, 1.5])
    added = 2000.0 - b0 / (math.pi * w_ogilvie) * np.log((w_max + w_ogilvie) / (w_max - w_ogilvie))
    a_inf_ogilvie = added_mass_infinite(w_ogilvie, added, tk, kernel)

    x2 = simulate_cummins(500.0, 250.0, 3000.0, np.full(n, 0.0), dt, np.full(n, 1500.0))
    coupled = simulate_cummins_coupled(
        np.diag([mass, 500.0]), np.diag([a_inf, 250.0]), np.diag([stiffness, 3000.0]),
        np.stack([np.diag([kappa, 0.0])] * n), dt, np.column_stack([force, np.full(n, 1500.0)]))
    coupled_diff = max(np.max(np.abs(coupled[:, 0] - x)), np.max(np.abs(coupled[:, 1] - x2)))

    flat = AnalyticRAO({"heave": lambda w, heading: 1000.0})
    fc = WaveForecast([WaveComponent(2.0 * math.pi / 10.0, 0.5, 0.0, 0.0)], horizon=20.0,
                      phase_reference_location=(0.0, 0.0))
    motion = cummins_forecast(fc, flat, "heave", mass=mass, a_inf=a_inf, stiffness=stiffness,
                              kernel=np.zeros(1), dt=0.5)
    f = motion.metadata["force"]
    return {
        "wn_rad_s": wn,
        "step_peak_m": float(f"{np.max(x):.10g}"),
        "step_peak_time_s": float(f"{t[int(np.argmax(x))]:.10g}"),
        # Round-off differences (about 1e-15 m) vary by platform; record the bound only.
        "constant_kernel_vs_stiffness_within_1e_12_m": bool(np.max(np.abs(x - x_stiff)) <= 1e-12),
        "step_max_error_vs_closed_form_m": float(f"{np.max(np.abs(x - closed)):.6g}"),
        "kernel_0_s": float(f"{k_hand[0]:.12g}"),
        "kernel_1_s": float(f"{k_hand[1]:.10g}"),
        "kernel_2_s": float(f"{k_hand[2]:.10g}"),
        "a_inf_ogilvie": float(f"{a_inf_ogilvie:.10g}"),
        "coupled_diagonal_vs_single_within_1e_12_m": bool(coupled_diff <= 1e-12),
        "forecast_force_0_N": float(f"{f[0]:.12g}"),
        "forecast_force_2_5_s_N": float(f"{f[5]:.6g}"),
        "forecast_starts_at_rest": bool(motion.metadata["starts_at_rest"]),
    }


def calculate_recalibrate():
    """recalibrate: affine gain and bias by hand and refusal F21 [I]."""
    import math

    import numpy as np

    from digitalmodel.motion_forecast.measured import MeasuredMotion
    from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
    from digitalmodel.motion_forecast.recalibrate import fit_correction
    from digitalmodel.motion_forecast.skill import SkillRecord

    t = np.arange(0.0, 20.0, 0.5)
    x = np.sin(2 * math.pi * t / 10.0)

    def record(heave, forecast=x):
        fc = MotionForecast(t=t, dof={d: np.array(forecast, dtype=float) for d in DOF_NAMES},
                            origin_time=0.0, horizon=20.0)
        dof = {d: np.array(forecast, dtype=float) for d in DOF_NAMES}
        dof["heave"] = np.asarray(heave, dtype=float)
        return SkillRecord(forecast=fc, measured=MeasuredMotion(t=t, dof=dof))

    affine = fit_correction([record(2 * x + 0.5)])
    flat = np.full_like(t, 0.25)
    constant = fit_correction([record(flat + 1.0, forecast=flat)])
    try:
        fit_correction([record(np.full_like(t, np.nan))])
        refusal = "accepted"
    except ValueError as exc:
        refusal = str(exc)
    return {
        "period_s": 10.0, "dt_s": 0.5, "samples": int(t.size),
        "affine_heave": {"gain": affine.gain["heave"], "bias": affine.bias["heave"]},
        "affine_surge": {"gain": affine.gain["surge"], "bias": affine.bias["surge"]},
        "constant_forecast_heave": {"gain": constant.gain["heave"], "bias": constant.bias["heave"]},
        "no_finite_overlap_refusal": refusal,
    }


def calculate_reconcile():
    """reconcile: seam offset and overlap error by hand, refusal F22 [J]."""
    import numpy as np

    from digitalmodel.motion_forecast import reconcile as rc
    from digitalmodel.motion_forecast.measured import MeasuredMotion
    from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast

    ft = np.arange(0.0, 11.0, 2.0)
    fdof = {d: np.zeros_like(ft) for d in DOF_NAMES}
    fdof["heave"], fdof["roll"] = ft.copy(), ft**2
    forecast = MotionForecast(t=ft, dof=fdof, origin_time=0.0, horizon=10.0)
    mt = np.arange(2.0, 9.0, 1.0)
    mdof = {d: np.zeros_like(mt) for d in DOF_NAMES}
    mdof["heave"], mdof["roll"] = 2.0 * mt + 0.5, mt**2
    measured = MeasuredMotion(t=mt, dof=mdof)
    tq, res = rc.overlap_residuals(measured, forecast)
    err = rc.overlap_error(measured, forecast)

    def refusal(call):
        try:
            call()
        except ValueError as exc:
            return str(exc)
        return "accepted"

    later = np.arange(2.0, 13.0, 1.0)
    lost = dict(mdof, heave=np.where(mt == 5.0, np.nan, mdof["heave"]))
    dropout = rc.overlap_error(MeasuredMotion(t=mt, dof=lost), forecast)
    return {
        "heave_dropout_at_5_s": vars(dropout["heave"]),
        "overlap_samples": int(tq.size),
        "seam_offset_heave": rc.seam_offset(measured, forecast)["heave"],
        "roll_forecast_at_3_s": float(res["roll"][1][1]),
        **{d: vars(err[d]) for d in ("surge", "heave", "roll")},
        "min_overlap_refusals": {
            key: refusal(lambda v=value: rc.overlap_error(measured, forecast, min_overlap_samples=v))
            for key, value in (("true", True), ("zero", 0), ("nan", float("nan")), ("text", "3"))
        },
        "seam_outside_refusal": refusal(lambda: rc.seam_offset(
            MeasuredMotion(t=later, dof={d: np.zeros_like(later) for d in DOF_NAMES}), forecast)),
        "measured_status": calculate_measured_status(),
    }


def calculate_measured_status():
    """reconcile.measured_status: the latest measured governing value by hand [L]."""
    import numpy as np

    from digitalmodel.motion_forecast import reconcile as rc
    from digitalmodel.motion_forecast.criteria import Criterion
    from digitalmodel.motion_forecast.measured import MeasuredMotion
    from digitalmodel.motion_forecast.models import DOF_NAMES

    t = np.arange(0.0, 5.0, 1.0)
    nan = float("nan")

    def record(roll=(0, 0, 0, 0, 0), pitch=(0, 0, 0, 0, 0), heave=(0, 0, 0, 0, 0), times=t):
        dof = {d: np.zeros_like(times) for d in DOF_NAMES}
        dof |= {"roll": np.array(roll, float), "pitch": np.array(pitch, float),
                "heave": np.array(heave, float)}
        return MeasuredMotion(t=times, dof=dof)

    def criterion(governing, caution, limit, unit):
        return Criterion(key="hand", label="Hand case", governing=governing, caution=caution,
                         limit=limit, unit=unit, alpha=1.0, basis="assumed, synthetic",
                         poi_offset=(0.0, 0.0, 0.0))

    incl = criterion("helideck_inclination", 3.0, 4.0, "deg")
    vel = criterion("helideck_heave_velocity", 0.5, 1.0, "m/s")

    def status(motion, crit):
        m = rc.measured_status(motion, crit)
        finite = math.isfinite(m.current_value)
        return {
            "state": m.state.name, "unit": m.unit,
            "current_value": m.current_value if finite else None,
            "values": [float(v) if math.isfinite(v) else None for v in m.values],
            "states": [x.name for x in m.states],
        }

    try:
        rc.measured_status(record(*[(0,)] * 3, times=t[:1]), incl)
        one_sample = "accepted"
    except ValueError as exc:
        one_sample = str(exc)
    return {
        "inclination_over_limit": status(record((0, 1, 2, 3, 3), (0, 0, 0, 4, 4)), incl),
        "inclination_at_caution": status(record((0, 1, 2, 3, 3)), incl),
        "inclination_in_band": status(record((0, 1, 2, 3, 3.5)), incl),
        "heave_velocity": status(record(heave=(0, 0, 0, 0.6, 1.4)), vel),
        "latest_dropout": status(record((0, 1, 2, 3, nan)), incl),
        "earlier_dropout": status(record((0, nan, 2, 3, 2)), incl),
        "one_sample_refusal": one_sample,
    }


def calculate_reference_compare():
    """reference_compare: one-component hand cases and refusal F20 [H]."""
    import math

    import numpy as np

    from digitalmodel.motion_forecast.models import WaveComponent, WaveForecast
    from digitalmodel.motion_forecast.reference_compare import error_vs_lead
    from digitalmodel.motion_forecast.wave_forecast import surface_elevation

    omega = 2 * math.pi / 10.0
    t = np.arange(0.0, 40.0, 0.5)
    edges = [0.0, 20.0, 40.0]

    def forecast(**component):
        return WaveForecast([WaveComponent(**{"omega": omega, "amplitude": 1.0, "phase": 0.0,
                                              "heading": 0.0, **component})], horizon=40.0)

    def refusal(**component):
        try:
            error_vs_lead(forecast(**component), np.zeros_like(t), 0.0, 0.0, t, lead_edges=edges)
            return "accepted"
        except (TypeError, ValueError) as exc:
            return str(exc)

    f = forecast()
    eta = surface_elevation(f, 0.0, 0.0, t)
    cases = {}
    for name, scale in (("flat_sea", 0.0), ("itself", 1.0), ("negative", -1.0), ("half_height", 0.5)):
        out = error_vs_lead(f, scale * eta, 0.0, 0.0, t, lead_edges=edges)
        cases[name] = {"scale": scale, "nrmse": [float(v) for v in out["nrmse"]]}
    return {
        "period_s": 10.0, "dt_s": 0.5, "lead_edges_s": edges,
        "lead_s": [float(v) for v in out["lead"]], "count": [int(v) for v in out["count"]],
        "cases": cases,
        "nan_phase_refusal": refusal(phase=math.nan),
        "nan_heading_refusal": refusal(heading=math.nan),
        "infinite_amplitude_refusal": refusal(amplitude=math.inf),
        "bool_amplitude_refusal": refusal(amplitude=True),
    }


def calculate_measured():
    """measured and measured_source: window and CSV hand cases, refusals F17, F18, F19 [H]."""
    import tempfile

    import numpy as np

    from digitalmodel.motion_forecast.measured import MeasuredMotion
    from digitalmodel.motion_forecast.measured_source import SyntheticMMS, from_csv
    from digitalmodel.motion_forecast.models import DOF_NAMES

    def record(t):
        t = np.asarray(t, dtype=float)
        return MeasuredMotion(t=t, dof={d: (0.01 * t if d == "heave" else np.zeros_like(t))
                                        for d in DOF_NAMES})

    def refusal(make):
        try:
            make()
            return "accepted"
        except ValueError as exc:
            return str(exc)

    w = record(np.arange(100.0, 161.0, 1.0)).window(20.0)
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "mru.csv"
        path.write_text("t,surge,sway,heave,roll,pitch,yaw\n10.0,0,0,0.5,1.0,0,0\n"
                        "10.5,0,0,0.75,1.5,0,0\n", encoding="utf-8")
        csv = from_csv(str(path))
    truth = record([0.0, 1.0, 2.0, 3.0])
    return {
        "window": {"t_range_s": [100.0, 160.0], "dt_s": 1.0, "seconds": 20.0,
                   "n_samples": int(w.t.size), "first_t_s": float(w.t[0]), "now_s": w.now,
                   "heave_now_m": w.at_now()["heave"]},
        "csv": {"rows": 2, "now_s": csv.now, "heave_now_m": csv.at_now()["heave"],
                "roll_now_deg": csv.at_now()["roll"]},
        "infinite_time_refusal": refusal(lambda: record([0.0, 1.0, float("inf")])),
        "nan_window_refusal": refusal(lambda: truth.window(float("nan"))),
        "bool_window_refusal": refusal(lambda: truth.window(True)),
        "negative_noise_refusal": refusal(lambda: SyntheticMMS(truth, noise_std=-0.1)),
        "nan_noise_refusal": refusal(lambda: SyntheticMMS(truth, noise_std=float("nan"))),
    }


def calculate_wave_source():
    """wave_source: one-bin hand case, the default 48-bin variance and F12, F13 [H]."""
    from digitalmodel.motion_forecast.wave_source import synthesize_forecast

    one = synthesize_forecast(2.0, 8.0, n_components=1, omega_range=(0.5, 1.0))
    many = synthesize_forecast(3.0, 10.0)
    out = {"one_bin": {"hs_m": 2.0, "tp_s": 8.0, "omega_range_rad_s": [0.5, 1.0],
                       "omega_rad_s": one.components[0].omega, "amplitude_m": one.components[0].amplitude},
           "default_bins": {"hs_m": 3.0, "tp_s": 10.0, "n_components": len(many.components),
                            "variance_m2": sum(0.5 * c.amplitude ** 2 for c in many.components)}}
    for key, kwargs in (("zero_components_refusal", {"n_components": 0}),
                        ("nan_heading_refusal", {"heading": float("nan")})):
        try:
            synthesize_forecast(2.0, 8.0, **kwargs)
            out[key] = "accepted"
        except ValueError as exc:
            out[key] = str(exc)
    return out


def calculate_rao_mirror():
    """GridRAO mirror_xz (F7): a 0-90-180 deg grid queried at 270 deg [H]."""
    from types import SimpleNamespace

    from digitalmodel.motion_forecast import GridRAO
    from digitalmodel.motion_forecast.conventions import RAOSource

    nodes = {"sway": (0.6, 40.0), "yaw": (0.2, 100.0)}   # amplitude, phase at 90 deg

    def grid(headings):
        def dof_data(dof):
            amp, phase = nodes.get(dof, (1.0, 0.0))
            row = [amp if h == 90.0 else 0.0 for h in headings]
            return SimpleNamespace(amplitude=[row, row],
                                   phase=[[phase if h == 90.0 else 0.0 for h in headings]] * 2)
        return SimpleNamespace(frequencies=[0.5, 1.0], headings=headings,
                               get_dof_data=dof_data)

    def refusal(make):
        try:
            make()
            return "accepted"
        except ValueError as exc:
            return str(exc)

    half = grid([0.0, 90.0, 180.0])
    out = {"headings_deg": half.headings,
           "nodes_at_90_deg": {k: list(v) for k, v in nodes.items()},
           "unmirrored_270_refusal": refusal(
               lambda: GridRAO(half, RAOSource.ORCAFLEX).H("yaw", 0.5, 270.0)),
           "quarter_grid_refusal": refusal(
               lambda: GridRAO(grid([0.0, 90.0]), RAOSource.ORCAFLEX, mirror_xz=True, phase_origin_y_m=0))}
    g = GridRAO(half, RAOSource.ORCAFLEX, mirror_xz=True, phase_origin_y_m=0)
    for dof in ("sway", "yaw", "heave"):
        h = g.H(dof, 0.5, 270.0)
        # Rounded to 1e-12: the last binary digit of |e^(i phase)| differs between
        # NumPy builds, and the report must rebuild byte for byte everywhere.
        out[f"{dof}_270"] = {"amplitude": round(abs(h), 12),
                             "phase_deg": round(math.degrees(math.atan2(h.imag, h.real)), 12)}
    return out


def calculate_wave_forecast():
    """wave_forecast: two-component DPZ hand case and refusals F14, F15, F16 [H]."""
    from digitalmodel.motion_forecast.models import WaveComponent
    from digitalmodel.motion_forecast.wave_forecast import (
        dpz_horizon, synthesize_directional_forecast)

    two = [WaveComponent(omega=0.5, amplitude=1.0, phase=0.0, heading=0.0),
           WaveComponent(omega=1.0, amplitude=1.0, phase=0.0, heading=0.0)]
    out = {"dpz_two_components": {"omega_rad_s": [0.5, 1.0], "amplitude_m": [1.0, 1.0],
                                  "aperture_m": 1000.0,
                                  "horizon_s": dpz_horizon(two, aperture=1000.0)}}
    cases = (("zero_frequencies_refusal", synthesize_directional_forecast, (2.0, 8.0), {"n_freq": 0}),
             ("nan_mean_heading_refusal", synthesize_directional_forecast, (2.0, 8.0),
              {"mean_heading": float("nan"), "n_dir": 1}),
             ("nan_aperture_refusal", dpz_horizon, (two,), {"aperture": float("nan")}),
             ("zero_fraction_refusal", dpz_horizon, (two,),
              {"aperture": 1000.0, "energetic_fraction": 0.0}))
    for key, func, args, kwargs in cases:
        try:
            func(*args, **kwargs)
            out[key] = "accepted"
        except ValueError as exc:
            out[key] = str(exc)
    return out


def calculate_loop():
    """Skill and operability of the measured-motion loop on synthetic records [H]."""
    import numpy as np

    from digitalmodel.marine_ops.installation.go_no_go import DecisionState
    from digitalmodel.motion_forecast.feedback import operability_summary
    from digitalmodel.motion_forecast.measured import MeasuredMotion
    from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
    from digitalmodel.motion_forecast.skill import SkillRecord, aggregate_skill, error_vs_lead_time

    t = np.linspace(0.0, 10.0, 11)
    records = []
    for residual in (0.5, -0.25):
        zeros = {k: np.zeros_like(t) for k in DOF_NAMES}
        fc = MotionForecast(t=t, dof=dict(zeros), origin_time=0.0, horizon=10.0)
        measured = dict(zeros, heave=np.full_like(t, residual), yaw=np.full_like(t, np.nan))
        records.append(SkillRecord(fc, MeasuredMotion(t=t, dof=measured)))
    agg = aggregate_skill(records)
    names = ["GO", "GO", "MARGINAL", "NO_GO", "GO", "GO", "GO", "MARGINAL"]
    states = [DecisionState[n] for n in names]
    out = {"heave": {"n_samples": agg["heave"].n_samples, "bias_m": agg["heave"].bias,
                     "rmse_m": agg["heave"].rmse, "correlation_median": agg["heave"].correlation_median},
           "yaw": {"n_samples": agg["yaw"].n_samples, "rmse": agg["yaw"].rmse, "bias": agg["yaw"].bias,
                   "correlation_median": agg["yaw"].correlation_median},
           "states": names}
    for key, flag in (("go_only", False), ("with_marginal", True)):
        summary = operability_summary(states, marginal_operable=flag)
        out[key] = {"operable_fraction": summary.operable_fraction,
                    "waiting_on_weather_fraction": summary.waiting_on_weather_fraction,
                    "longest_operable_run": summary.longest_operable_run, "n": summary.n}
    for key, call in (("text_state_refusal", lambda: operability_summary(names)),
                      ("zero_bins_refusal", lambda: error_vs_lead_time(records, "heave", n_bins=0))):
        try:
            call()
            out[key] = "accepted"
        except ValueError as exc:
            out[key] = str(exc)
    return out


def inventory_rows():
    """Bind the inventory to the public top-level names of the seven core modules."""
    names = []
    for module in MODULES:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, (ast.Assign, ast.AnnAssign)):
                targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                found = [t.id for t in targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [(module, n) for n in found if not n.startswith("_") and n != "Offset"]
    if {n for _, n in names} != set(INVENTORY):
        raise ValueError(f"Public API inventory has drifted from the modules: {sorted({n for _, n in names} ^ set(INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def fmt(value, spec):
    return "never" if value is None else format(value, spec)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, c, d = data["inputs"], data["criterion"], data["decision"]
    wkf = data["workflow"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{p['amplitude_m']:.2f}</td><td>{p['peak_velocity_ms']:.4f}</td><td>{esc(p['state_now'])}</td>"
        f"<td>{fmt(p['lead_time_to_caution_s'], '.1f')}</td><td>{fmt(p['lead_time_to_no_go_s'], '.1f')}</td></tr>"
        for p in data["amplitude_sweep"])
    lp = data["loop"]
    ws = data["wave_source"]
    wf = data["wave_forecast"]
    rm = data["rao_mirror"]
    me = data["measured"]
    rc = data["reference_compare"]
    rk = data["recalibrate"]
    rr = data["reconcile"]
    ms = rr["measured_status"]
    tt = data["top_tension"]
    ir = data["irf"]
    cu = data["cummins"]
    loop_rows = "".join(
        f"<tr><td>{esc(label)}</td><td>{lp[key]['operable_fraction']:.3f}</td>"
        f"<td>{lp[key]['waiting_on_weather_fraction']:.3f}</td><td>{lp[key]['longest_operable_run']}</td>"
        f"<td>{lp[key]['n']}</td></tr>"
        for label, key in (("GO", "go_only"), ("GO and MARGINAL", "with_marginal")))
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Motion forecast module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Motion forecast module report</h1>
<p>Core of the short-horizon motion forecast: a phased wave forecast propagated to the asset, transferred through an RAO, turned into a governing quantity at a point on the vessel and screened by a rolling go/no-go; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For one synthetic 0.5 m, 10 s wave component phased 50 m up-wave of the vessel, the hand calculation gives a crane-tip vertical velocity amplitude of 0.3926 m/s at the 55 m outreach of the bundled <code>crane_lift</code> criterion, and the public API a sampled peak of {data['crane_tip_velocity_peak_ms']:.4f} m/s. The decision now is {esc(d['state_now'])} at {d['current_value_ms']:.4f} m/s (hand 0.0570 m/s, using the harmonic derivative, F8); the caution level of {c['caution']:.2f} m/s is reached {fmt(d['lead_time_to_caution_s'], '.1f')} s ahead (hand 1.52 s on a continuous record), and the {c['limit']:.2f} m/s limit is not reached within the 60 s horizon [H, S]. By hand the limit is first reached at a wave amplitude of 0.637 m; the sweep in section 7 crosses it between 0.60 and 0.65 m. The sampled peak leaves {c['limit'] - data['crane_tip_velocity_peak_ms']:.4f} m/s to the indicative limit. The governing threshold basis is not established (F2). Screening result. Verify with a qualified engineer before use.</p>
<p>The original grid query had a defect. <code>GridRAO.H</code> held the edge value outside the RAO grid. A component at 180 deg on a 0-90 deg grid took the 90 deg beam-sea transfer, and a 20 s component on a 5-10 s grid took the 10 s transfer, with no warning. It now raises ValueError; a heading one turn away (360 deg) wraps onto the grid. Section 8 records the numeric input and velocity fixes and the remaining limitations. The module screens a forecast; it sets no operational limit and approves no lift.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> contains the seven core modules covered here, from forecast to decision, and, from revision C, <code>skill</code> and <code>feedback</code> of the measured-motion loop (section 5.2), from revision D <code>wave_source</code> (section 5.3) from revision E <code>wave_forecast</code> (section 5.4), from revision G <code>measured</code> and <code>measured_source</code> (section 5.6), from revision H <code>reference_compare</code> (section 5.7) from revision I <code>recalibrate</code> (section 5.8) and from revision J <code>reconcile</code> (section 5.9): <code>conventions</code>, <code>models</code>, <code>rao_adapter</code>, <code>reconstruct</code>, <code>derived</code>, <code>criteria</code> and <code>decision</code> [S]. <code>top_tension</code> (section 5.10, revision M), <code>irf</code> (section 5.11, revision N) <code>cummins</code> (section 5.12, revision O) and <code>workflow</code> (section 5.13, revision P) include hand checks. The <a href="../../../../src/digitalmodel/motion_forecast/docs/agent-pack.md">knowledge pack</a> lists scope and limits [W].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The RAO is the committed two-period, two-heading test file <code>{FIXTURE}</code>, not a vessel. The criterion is the bundled <code>crane_lift</code> entry of <code>criteria_defaults.yml</code>, whose own comment calls its thresholds indicative screening values [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Wave amplitude; period; phase at reference; heading (going-to, from +x)</td><td>{i['amplitude_m']:.2f}; {i['period_s']:.1f}; {i['phase_rad']:.1f}; {i['heading_deg']:.1f}</td><td>m; s; rad; deg</td><td>[H]</td></tr>
<tr><td>Phase reference point; asset location</td><td>(0, 0); (50, 0)</td><td>m</td><td>[H]</td></tr>
<tr><td>Water depth</td><td>deep (None); 20 for the dispersion check</td><td>m</td><td>[H]</td></tr>
<tr><td>Horizon; time step</td><td>{i['horizon_s']:.0f}; {i['dt_s']:.1f}</td><td>s</td><td>[H]</td></tr>
<tr><td>RAO heave at 10 s, 0 deg</td><td>{data['rao_heave']['amplitude']:.2f} at {data['rao_heave']['phase_deg']:.0f} deg</td><td>m/m</td><td>[F] fixture</td></tr>
<tr><td>RAO pitch at 10 s, 0 deg</td><td>{data['rao_pitch']['amplitude_deg_per_m']:.2f} at {data['rao_pitch']['phase_deg']:.0f} deg</td><td>deg/m</td><td>[F] fixture</td></tr>
<tr><td>Crane-tip point (rx, ry, rz)</td><td>({c['poi_offset_m'][0]:g}, {c['poi_offset_m'][1]:g}, {c['poi_offset_m'][2]:g})</td><td>m</td><td>[S] package data</td></tr>
<tr><td>Caution; limit (vertical velocity magnitude)</td><td>{c['caution']:.2f}; {c['limit']:.2f}</td><td>m/s</td><td>[S] package data, indicative; basis text "{esc(c['basis'])}" names no clause or edition</td></tr>
<tr><td>g</td><td>9.80665</td><td>m/s2</td><td>[S] standard gravity</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Each component is propagated from the reference point to the asset with the linear dispersion relation omega2 = g k tanh(k h) (deep water k = omega2 / g) and transferred through the RAO: x(t) = sum a |H| cos(omega t + phi - k (d . dx) + arg H), with d the unit propagation vector [S]. Rotations are in degrees. A point on the vessel moves vertically by z = heave - rx pitch + ry roll (small angles, radians); rz is not used [S]. The governing velocity is |dz/dt| from the sum of the harmonic derivatives −omega a |H| sin(phase) at each sample. Sample-only histories use <code>numpy.gradient</code>. The rolling decision classifies the first sample (GO at or below caution, CAUTION up to the limit, NO-GO above it, equality to 1e-9 relative) and gives the time to the first sample beyond each level; invalid velocity histories raise before classification. Any non-finite governing result that reaches classification gives NO-GO now [S]. Times outside the predictable zone raise; RAO queries outside the grid now raise too.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public top-level names of the seven core modules.</p>
<h2 id="s5">5. Worked example</h2>
<p>Dispersion: omega = 2 pi / 10 = 0.628319 rad/s; deep water k = 0.394784 / 9.80665 = 0.0402568 1/m (API {data['wavenumber_deep_per_m']:.7f}). At 20 m depth the API gives k = {data['wavenumber_finite_depth_per_m']:.7f} 1/m; kh = 1.03675, tanh(kh) = 0.776599 and g k tanh(kh) = 0.394784 using unrounded values, which agrees with omega2 [H].</p>
<p>Propagation: the asset is 50 m down-wave, so the spatial phase is -k x 50 = -2.012839 rad. Heave = 0.5 x 0.80 cos(omega t - 2.012839 + 0.523599) = 0.4 cos(omega t - 1.489240) m, so heave at t = 0 is 0.4 x cos(-1.489240) = 0.03259 m (API {data['heave_at_t0_m']:.5f}). Pitch = 0.5 x 1.5 cos(omega t - 2.012839 + 1.570796) = 0.75 cos(omega t - 0.442043) deg, 0.6779 deg at t = 0 (API {data['pitch_at_t0_deg']:.4f}) [H].</p>
<p>Crane tip at rx = 55 m: the complex amplitude is 0.5 x (0.80 e^(i 30 deg) - 55 x 1.5 x pi / 180 x e^(i 90 deg)) = 0.5 x (0.692820 - 1.039897 i), modulus 0.624777 m. The vertical velocity amplitude is omega x 0.624777 = 0.392559 m/s, above the 0.35 m/s caution and below the 0.50 m/s limit. With phase psi = atan2(-1.039897, 0.692820) - 2.012839 = -2.995929 rad, v(t) = -0.392559 sin(omega t + psi); at t = 0 |v| = 0.05698 m/s, GO. |v| first exceeds 0.35 m/s when |sin| exceeds 0.891586, at omega t + psi = -pi + 1.100835 rad, t = 1.520 s. The API samples every 0.2 s and differentiates the harmonic components analytically. Its first sample beyond caution is at {fmt(d['lead_time_to_caution_s'], '.1f')} s and its peak is {data['crane_tip_velocity_peak_ms']:.4f} m/s. At t = 0 the API gives {data['crane_tip_velocity_at_t0_ms']:.4f} m/s against the hand 0.05698 m/s (F8) [H, S]. The continuous velocity equals the limit at a = 0.50 / 0.785118 = 0.637 m. Only an exceedance gives NO-GO [H].</p>
<p>Refusal: <code>GridRAO.H</code> at 180 deg on the 0-90 deg grid now raises "{esc(data['rao_refusals']['heading'])}"; at a 20 s period it raises "{esc(data['rao_refusals']['period'])}" [S].</p>
<h3>5.2 Measured-motion loop: skill and feedback</h3>
<p>Revision C covers <code>skill</code> (<code>SkillRecord</code>, <code>error_vs_lead_time</code>, <code>AggregateSkill</code>, <code>aggregate_skill</code>) and <code>feedback</code> (<code>OperabilitySummary</code>, <code>operability_summary</code>). Two synthetic records of 11 samples over 0 to 10 s each forecast zero motion. The measured heave is +0.5 m in the first and -0.25 m in the second, and yaw is not recorded (NaN) [H].</p>
<p>Pooled over 22 samples, the heave bias is (11 x 0.5 - 11 x 0.25) / 22 = 0.125 m (API {lp['heave']['bias_m']:.6f} m). The RMSE is sqrt((11 x 0.25 + 11 x 0.0625) / 22) = sqrt(0.15625) = 0.395285 m (API {lp['heave']['rmse_m']:.6f} m). The pooled RMSE is not the mean of the two record RMSEs, (0.5 + 0.25) / 2 = 0.375 m. The forecast and measured heave are both constant within each record, so the correlation is undefined and the median is {'None' if lp['heave']['correlation_median'] is None else lp['heave']['correlation_median']}. Yaw has {lp['yaw']['n_samples']} finite samples, so its RMSE and bias are None (F9) [H, S, T].</p>
<p>The state sequence {esc(" ".join(lp['states']))} has 5 GO in 8, so 0.625 is operable with a longest run of 3 samples. With MARGINAL counted as operable it is 7 / 8 = 0.875, and the longest run is GO GO GO MARGINAL, 4 samples (Table 5) [H]. The text form of the same states now raises "{esc(lp['text_state_refusal'][:90])}" (F10). A lead-time curve with zero bins raises "{esc(lp['zero_bins_refusal'])}" (F11) [S].</p>
<h3>5.3 Synthetic phased sea: wave_source</h3>
<p>Revision D covers <code>wave_source</code> (<code>jonswap_spectrum</code>, <code>bin_spectrum</code>, <code>synthesize_forecast</code>). Each component has amplitude a = (2 S d&omega;)<sup>0.5</sup>, and the bins are scaled so that the sum of a<sup>2</sup> / 2 is Hs<sup>2</sup> / 16. One bin from 0.5 to 1.0 rad/s therefore holds all of it: for Hs = 2 m the component is at the bin centre, 0.75 rad/s (API {ws['one_bin']['omega_rad_s']:.6f} rad/s), with a = (2 x 4 / 16)<sup>0.5</sup> = 0.707107 m (API {ws['one_bin']['amplitude_m']:.6f} m). For Hs = 3 m, Tp = 10 s over the default {ws['default_bins']['n_components']} bins the sum is 9 / 16 = 0.5625 m<sup>2</sup> (API {ws['default_bins']['variance_m2']:.6f} m<sup>2</sup>) [H, T]. Zero components are now refused ("{esc(ws['zero_components_refusal'])}"), and so is a NaN heading ("{esc(ws['nan_heading_refusal'])}") [T].</p>
<h3>5.4 Short-crested forecast and horizons: wave_forecast</h3>
<p>Revision E covers <code>wave_forecast</code> (<code>coherence_horizon</code>, <code>dpz_horizon</code>, <code>directional_spread</code>, <code>synthesize_directional_forecast</code>, <code>surface_elevation</code>). <code>dpz_horizon</code> takes the deep-water group velocity c<sub>g</sub> = g / (2 &omega;), so 1 / c<sub>g</sub> = 2 &omega; / g. Two equal components at 0.5 and 1.0 rad/s both fall in the default 0.9 energetic fraction, and a 1000 m aperture gives a group-arrival time spread &tau; = 1000 x (2 x 1.0 - 2 x 0.5) / 9.80665 = 101.971621 s. Without the location of the observed interval relative to the target, the prediction horizon is NOT_EVALUATED. Revision R assumes a 1000 m upstream aperture ending at the target. For this pair of frequencies the fastest group takes the same time to cross it, &tau; = 1000 x (2 x 0.5) / 9.80665 = 101.971621 s (API {wf['dpz_two_components']['horizon_s']:.6f} s) [H, T]. Zero frequency bins are now refused ("{esc(wf['zero_frequencies_refusal'])}"), and so are a NaN mean heading ("{esc(wf['nan_mean_heading_refusal'])}"), a NaN aperture ("{esc(wf['nan_aperture_refusal'][:80])}") and an energetic fraction of 0 ("{esc(wf['zero_fraction_refusal'])}") [T].</p>
<h3>5.5 Port-starboard mirror of a half-symmetric RAO: GridRAO</h3>
<p>Revision F fixes F7 with the option <code>mirror_xz</code> of <code>GridRAO</code>. For a hull symmetric about its xz plane, with both the RAO origin and phase origin on the centreline, the reflection y &rarr; -y sends the wave heading &beta; to -&beta;. Surge, heave and pitch keep their sign; sway, roll and yaw change it, so H(&omega;, -&beta;) = -H(&omega;, &beta;) for those three (derived here, not a cited clause). The two origins may differ along the centreline. If the grid lacks a PhaseOrigin, supply <code>phase_origin_y_m=0</code> only after checking the phase reference. Sway, roll and yaw must be zero at 0 and 180 deg. Mirroring requires distinct grid headings and one OrcaFlex YAML block per heading, including when <code>Headings</code> is supplied. Each block gives a finite direction and at most one row per frequency. For an explicit <code>Frequencies</code> or <code>Periods</code> axis, the reader matches each distinct row frequency (2&pi;/T) to exactly one node within 1e-9 relative tolerance. Zero matches only zero. The reader rejects unmatched rows, multiple candidates and distinct frequencies that would share one node. Missing period rows may still leave zero-filled cells. The parser records repeated direction-frequency pairs before a later row can hide an earlier response. Mirroring rejects these pairs in either row order, even if the values agree. Without mirroring, the last row still supplies the transfer. A grid passed in memory without parser metadata is refused for mirroring when two sorted frequencies lie within 1e-9 relative of each other, so the mirrored response cannot depend on row order. <code>from_unified</code> checks both origins in the displacement and the container metadata, and refuses two records that give different points. See <a href="https://www.orcina.com/webhelp/OrcaFlex/Content/html/Vesseltypes,Conventions.htm">OrcaFlex vessel symmetry conventions</a>. A grid from 0 to 180 deg is then extended to -180 to 180 deg, and 180 to 360 deg is reached by the existing 360 deg shift [S].</p>
<p>On a 0, 90 and 180 deg grid with sway 0.6 at 40 deg and yaw 0.2 at 100 deg at 90 deg, the mirrored transfer at 270 deg is sway {rm['sway_270']['amplitude']:.6f} at {rm['sway_270']['phase_deg']:.6f} deg (hand 0.6 at 40 - 180 = -140 deg) and yaw {rm['yaw_270']['amplitude']:.6f} at {rm['yaw_270']['phase_deg']:.6f} deg (hand 0.2 at -80 deg). Heave keeps {rm['heave_270']['amplitude']:.6f} at {rm['heave_270']['phase_deg']:.6f} deg [H, T]. Without the option the 270 deg query still raises "{esc(rm['unmirrored_270_refusal'][:80])}". A 0 to 90 deg grid is refused for mirroring ("{esc(rm['quarter_grid_refusal'][:72])}"), because its mirror would leave 90 to 270 deg uncovered [T]. The symmetry of the hull is the caller's statement and is not checked.</p>
<h3>5.6 Measured-motion record and ingest: measured and measured_source</h3>
<p>Revision G covers <code>measured</code> (<code>MeasuredMotion</code>, <code>now</code>, <code>at_now</code>, <code>window</code>) and <code>measured_source</code> (<code>MeasuredMotionSource</code>, <code>SyntheticMMS</code>, <code>from_csv</code>). A record's now is its last sample. A record from 100 to 160 s at 1 s with heave 0.01 t m, cut to a 20 s window, keeps t &ge; 160 - 20 = 140 s, so 160 - 140 + 1 = 21 samples (API {me['window']['n_samples']}, first {me['window']['first_t_s']:.1f} s, now {me['window']['now_s']:.1f} s), and heave now is 1.600 m (API {me['window']['heave_now_m']:.6f} m) [H, T]. A two-row CSV at 10.0 and 10.5 s has now = 10.5 s (API {me['csv']['now_s']:.1f} s) with the second row's heave 0.75 m and roll 1.5 deg (API {me['csv']['heave_now_m']:.2f} m, {me['csv']['roll_now_deg']:.1f} deg) [H, T].</p>
<p>An infinite time stamp is now refused ("{esc(me['infinite_time_refusal'])}") (F17). A NaN window length is refused by name ("{esc(me['nan_window_refusal'][:80])}"), and so is True ("{esc(me['bool_window_refusal'][:80])}") (F18). <code>SyntheticMMS</code> refuses a negative noise ("{esc(me['negative_noise_refusal'])}") and a NaN noise ("{esc(me['nan_noise_refusal'])}") (F19) [T]. The seeded noise draw itself is not checked by hand. A NaN in a DOF series is kept as a sensor dropout, which <code>aggregate_skill</code> already excludes (F9).</p>
<h3>5.7 Forecast against a reference surface: reference_compare</h3>
<p>Revision H covers <code>error_vs_lead</code>, which bins the forecast-minus-reference surface error at one point by lead time and normalises its RMS by the forecast standard deviation, nrmse = rms(&eta;<sub>f</sub> - &eta;<sub>ref</sub>) / &radic;m<sub>0</sub> with m<sub>0</sub> = &Sigma; a<sub>i</sub><sup>2</sup>/2 [S]. One component of 1 m and 10 s, sampled at 0.5 s from 0 to 39.5 s into the bins 0-20 s and 20-40 s, gives m<sub>0</sub> = 0.5 m<sup>2</sup>, 40 samples per bin (API {rc['count'][0]} and {rc['count'][1]}) and bin centres 10 and 30 s. Each bin holds two whole periods, so the mean of cos<sup>2</sup> is exactly 1/2. A reference of s &times; &eta;<sub>f</sub> leaves (1 - s) &eta;<sub>f</sub>, so nrmse = |1 - s|: 1 against a flat sea (API {rc['cases']['flat_sea']['nrmse'][0]:.12f}), 0 against itself (API {rc['cases']['itself']['nrmse'][0]:.12f}), 2 against its negative (API {rc['cases']['negative']['nrmse'][0]:.12f}) and 0.5 at half height (API {rc['cases']['half_height']['nrmse'][0]:.12f}), the same in both bins [H, T].</p>
<p>A component with a NaN phase ("{esc(rc['nan_phase_refusal'][:80])}"), a NaN heading ("{esc(rc['nan_heading_refusal'][:80])}"), an infinite amplitude ("{esc(rc['infinite_amplitude_refusal'][:80])}") or a boolean amplitude ("{esc(rc['bool_amplitude_refusal'][:80])}") is now refused (F20) [T]. The reference record itself is the caller's; no reference solver output is compared here.</p>
<h3>5.8 Output-space recalibration: recalibrate</h3>
<p>Revision I covers <code>fit_correction</code>, which fits x<sub>corr</sub> = gain x + bias per DOF by least squares over the pooled finite overlaps, gain = cov(x, m) / var(x) and bias = mean(m) - gain mean(x), with gain 1 when the forecast variance is at most 1e-12 [S]. A forecast x = sin(2&pi;t/10), sampled at 0.5 s from 0 to 19.5 s ({rk['samples']} samples, two whole periods), against a measured heave of 2x + 0.5 gives gain {rk['affine_heave']['gain']:.6f} and bias {rk['affine_heave']['bias']:.6f}, as by hand (2 and 0.5); surge, measured equal to the forecast, gives gain {rk['affine_surge']['gain']:.6f} and bias {rk['affine_surge']['bias']:.6f} [H]. A constant forecast of 0.25 m against 1.25 m falls back to gain {rk['constant_forecast_heave']['gain']:.1f} and bias {rk['constant_forecast_heave']['bias']:.6f} [H].</p>
<p>A DOF whose overlaps hold no finite measured and forecast pair is now refused ("{esc(rk['no_finite_overlap_refusal'][:80])}") (F21) [T]. The module's own caveat stands: an affine correction leaves the correlation unchanged, so a lower RMSE after it is not evidence of a better forecast.</p>
<h3>5.9 Measured against forecast: reconcile</h3>
<p>Revision J covers <code>seam_offset</code>, <code>overlap_residuals</code> and <code>overlap_error</code>. The forecast is linearly resampled onto the measured time stamps inside the overlap of the two records, with no extrapolation. Per-DOF RMSE and bias use the residual (measured minus resampled forecast). Correlation compares measured and resampled forecast values [S]. A forecast on the even nodes 0 to 10 s (heave t, roll t<sup>2</sup>, other DOFs zero) is compared with a measured record at 1 s from 2 to 8 s (heave 2t + 0.5, roll t<sup>2</sup>). The overlap holds 7 samples (API {rr['overlap_samples']}). The heave seam offset at now = 8 s is 16.5 &minus; 8 = 8.5 m (API {rr['seam_offset_heave']:.6f} m). The heave residual t + 0.5 runs from 2.5 to 8.5 m, so the bias is 5.5 m (API {rr['heave']['bias']:.6f} m) and the RMSE is &radic;(239.75 / 7) = 5.852350 m (API {rr['heave']['rmse']:.6f} m), with correlation 1 [H, T]. Linear resampling of t<sup>2</sup> at an odd t gives ((t &minus; 1)<sup>2</sup> + (t + 1)<sup>2</sup>) / 2 = t<sup>2</sup> + 1, for example 10 at 3 s (API {rr['roll_forecast_at_3_s']:.6f}). The roll residual is therefore &minus;1 at 3, 5 and 7 s and 0 elsewhere: bias &minus;3/7 = &minus;0.428571 (API {rr['roll']['bias']:.6f}) and RMSE &radic;(3/7) = 0.654654 (API {rr['roll']['rmse']:.6f}) [H, T]. The roll correlation is {rr['roll']['correlation']:.6f}. Surge is zero in both records, so its correlation is not defined (None) and its RMSE is 0. A measured now at 12 s, outside the forecast, is refused ("{esc(rr['seam_outside_refusal'][:80])}") [T].</p>
<p><code>min_overlap_samples</code> of True, 0, NaN or text is now refused, for example "{esc(rr['min_overlap_refusals']['zero'])}" (F22) [T]. F23 was left open in this revision and is fixed in revision K.</p>
<p>Revision L covers <code>measured_status</code>, which classifies the latest measured governing value with the same strict boundaries as the forecast mode: above the limit NO-GO, above the caution MARGINAL, NaN NO-GO [S]. A record at 1 s from 0 to 4 s with roll 0, 1, 2, 3, 3 deg and pitch 0, 0, 0, 4, 4 deg gives a helideck inclination of 0, 1, 2, 5 and 5 deg; against caution 3 and limit 4 deg the state now is {esc(ms['inclination_over_limit']['state'])} at {ms['inclination_over_limit']['current_value']:.6f} deg [H, T]. With pitch zero the latest 3 deg equals the caution and stays {esc(ms['inclination_at_caution']['state'])}; a latest 3.5 deg is {esc(ms['inclination_in_band']['state'])}. Heave of 0, 0, 0, 0.6 and 1.4 m has the one-sided second-order derivative (3 &times; 1.4 &minus; 4 &times; 0.6 + 0) / 2 = 0.9 m/s at 4 s (API {ms['heave_velocity']['current_value']:.6f} m/s) and central values 0.3 and 0.7 m/s at 2 and 3 s; against caution 0.5 and limit 1.0 m/s it is {esc(ms['heave_velocity']['state'])} [H, T]. A NaN roll at 4 s gives {esc(ms['latest_dropout']['state'])}, and a record of one sample is refused ("{esc(ms['one_sample_refusal'][:80])}") [T]. A NaN roll at 1 s with a finite latest 2 deg leaves the state {esc(ms['earlier_dropout']['state'])}, although that sample is classified {esc(ms['earlier_dropout']['states'][1])} (F24).</p>
<h3>5.10 Lumped dynamic top tension: top_tension</h3>
<p>Revision M covers <code>LumpedLine</code>, the two transmissibilities and <code>dynamic_tension</code>: a payload mass on the line stiffness k = EA/L, base-excited by the vertical motion at the deployment point, integrated by Newmark-beta (beta 1/4, gamma 1/2) with T = T<sub>static</sub> + k(z &minus; x) + c(z&#x27; &minus; x&#x27;) [S]. All inputs are assumed. A 9000 kg payload with 1000 kg added mass on EA = 4 &times; 10<sup>6</sup> N over 100 m and zeta 0.05 gives k = {tt['k_N_per_m']:.0f} N/m, wn = sqrt(40 000 / 10 000) = {tt['wn_rad_s']:.6f} rad/s and c = 2 &times; 0.05 &times; sqrt(4 &times; 10<sup>8</sup>) = {tt['c_Ns_per_m']:.3f} N s/m [H, T]. The base-excited transmissibility |X/Z| = sqrt((1 + (2 zeta r)<sup>2</sup>) / ((1 &minus; r<sup>2</sup>)<sup>2</sup> + (2 zeta r)<sup>2</sup>)) is sqrt(1.0025 / 0.565) = {tt['displacement_transmissibility_r_0_5']:.6f} at omega 1 rad/s (r = 0.5) and sqrt(101) = {tt['displacement_transmissibility_r_1']:.6f} at resonance; the force per metre of base heave, m omega<sup>2</sup> |X/Z|, is {tt['force_transmissibility_r_0_5_N_per_m']:.3f} and {tt['force_transmissibility_r_1_N_per_m']:.3f} N/m [H, T].</p>
<p>In the time domain a still record keeps T = {tt['still_water']['min_tension_N']:.3f} N with DAF {tt['still_water']['daf']:.6f}. A heave of 1 m at 1 rad/s over 300 s gives a steady tension amplitude of {tt['steady_r_0_5']['tension_amplitude_N']:.3f} N after 150 s, within 0.06 % of the hand value 13 320.421 N; its DAF of {tt['steady_r_0_5']['daf']:.6f} includes the start-up transient, against 1 + 13 320.421 / 50 000 = 1.266 in the steady state. A heave of 2 m at resonance gives a minimum tension of {tt['resonant_2_m']['min_tension_N']:.3f} N, so the line goes slack (snatch = {tt['resonant_2_m']['snatch']}) and the DAF is flagged not valid, as the module states: past first slack the linear model does not apply [S, T]. No defect is found. The snatch load itself, distributed line dynamics and the quadratic drag behind zeta are NOT_EVALUATED.</p>
<h3>5.11 Time-domain impulse response: irf</h3>
<p>Revision N covers <code>motion_irf</code> and <code>reconstruct_motion_irf</code>: h(tau) = (1/pi) &int;<sub>0</sub><sup>omega_max</sup> Re[H(omega) e<sup>i omega tau</sup>] d omega by the trapezoid rule, then x(t) = &int; h(tau) eta(t &minus; tau) d tau, issued only where the full window [&minus;T, T] lies inside the predictable zone. The sampled half-width is T = round(tau_max / dt) &times; dt. Component frequencies must be below omega_max &minus; pi/T and the frequency step must be below pi/T. Missing responses at integration or component frequencies invalidate the transfer check [S, T]. All inputs are assumed. For a flat heave RAO H = 0.5 m/m up to omega_max = 6 rad/s the integral is 0.5 sin(6 tau) / (pi tau), so h(0) = 3 / pi = 0.954930 and h(1 s) = 0.5 sin 6 / pi = &minus;0.044470 per second; the API gives {ir['h_0_per_s']:.6f} and {ir['h_1_s_per_s']:.6f} [H, T]. A 0.5 m wave of 10 s period convolved over tau_max = 60 s at dt = 0.2 s starts at t = {ir['first_time_s']:.1f} s, six periods in, where a |H| cos(omega t) = 0.25 m; the API gives {ir['heave_at_60_s_m']:.6f} m, peak {ir['heave_peak_m']:.6f} m over {ir['n_samples']} samples, and a discrete-transfer error of {ir['transfer_error']:.6f} of max|H| against the 0.01 tolerance [H, T]. A lightly damped resonance, H = 1 / (1 &minus; (omega/0.8)<sup>2</sup> + 0.02 i omega/0.8), has not decayed within 60 s (e<sup>&minus;0.008 &times; 60</sup> = 0.62), and the call is refused: &quot;{esc(ir['resonance_refusal'])}&quot; [T]. F25 is fixed (section 8). The windowed sinc ripple near omega_max, other window and step choices, are NOT_EVALUATED; the Cummins radiation-memory path is section 5.12.</p>
<h3>5.12 Radiation memory: cummins</h3>
<p>Revision O covers <code>retardation_kernel</code>, <code>added_mass_infinite</code>, <code>simulate_cummins</code>, <code>simulate_cummins_coupled</code> and <code>cummins_forecast</code>: (M + A<sub>inf</sub>) x&#x27;&#x27; + &int;<sub>0</sub><sup>t</sup> K(t &minus; s) x&#x27;(s) ds + C x = F(t), with K(t) = (2/pi) &int; B(omega) cos(omega t) d omega and Ogilvie&#x27;s A<sub>inf</sub> = A(omega) + (1/omega) &int; K(t) sin(omega t) dt, integrated by Newmark average acceleration with the memory by the trapezoid rule [S]. All inputs are assumed. A kernel that stays at kappa = 2000 N/m makes the memory integral kappa x(t), an added stiffness, so 2000 x&#x27;&#x27; + 8000 x = 8000 N from rest gives wn = sqrt(8000 / 2000) = {cu['wn_rad_s']:.6f} rad/s and x = 1 &minus; cos(2 t) m [H]. At dt = 0.01 s over 4 pi s the API peaks at {cu['step_peak_m']:.6f} m at {cu['step_peak_time_s']:.2f} s (pi/2 = 1.5708 s); it equals a run with stiffness 8000 N/m and no kernel within 10<sup>&minus;12</sup> m ({cu['constant_kernel_vs_stiffness_within_1e_12_m']}), because the trapezoid memory over Newmark velocities equals the displacement step; and it differs from the closed form by {cu['step_max_error_vs_closed_form_m']:.6f} m, within the Newmark period elongation (wn dt)<sup>2</sup> / 12 over four periods, 8.4 &times; 10<sup>&minus;4</sup> m [H, T]. A flat damping B = 500 up to 3 rad/s has K(t) = (1000/pi) sin(3 t) / t: K(0) = 2 &times; 500 &times; 3 / pi = 954.929659, K(1 s) = 44.919894 and K(2 s) = &minus;44.470358; the API gives {cu['kernel_0_s']:.6f}, {cu['kernel_1_s']:.6f} and {cu['kernel_2_s']:.6f} [H, T]. The same kernel, since &int;<sub>0</sub><sup>&infin;</sup> sin(3 t) sin(omega t) / t dt = (1/2) ln((3 + omega) / (3 &minus; omega)), belongs to A(omega) = A<sub>inf</sub> &minus; (500 / (pi omega)) ln((3 + omega) / (3 &minus; omega)); with A<sub>inf</sub> = 2000 at omega 0.5, 1.0 and 1.5 rad/s and the kernel to 400 s, Ogilvie&#x27;s relation returns {cu['a_inf_ogilvie']:.3f}, 0.012 % above, from the kernel cut at 400 s [H, T]. The coupled solver with diagonal matrices equals the one-DOF solver for each DOF within 10<sup>&minus;12</sup> m ({cu['coupled_diagonal_vs_single_within_1e_12_m']}). A flat 1000 N/m force RAO under a 0.5 m, 10 s wave gives F(0) = {cu['forecast_force_0_N']:.3f} N and F(2.5 s) = {cu['forecast_force_2_5_s_N']:.1e} N, a quarter period on, and the forecast is flagged to start at rest [T]. No defect is found. A kernel from a diffraction run, a state-space fit and a comparison with a solver time series are NOT_EVALUATED.</p>
<h3>5.13 Config entry point: workflow</h3>
<p>Revision P covers <code>router</code> and <code>generic_vessel_rao</code>. The generic RAO is a demonstration vessel, not a real one: each DOF is 1 / (1 &minus; r² + 2 i &zeta; r) with r = &omega; / &omega;<sub>n</sub>, times exp(&minus;(k l)²) for heave (T<sub>n</sub> 10 s, &zeta; 0.2, l 12 m) and pitch (12 s, 0.15, 15 m), and times k &times; 40 (pitch) or k &times; 60 (roll, 13 s, 0.06), with k = &omega;² / g [S]. At resonance r = 1 and the response is 1 / (2 i &zeta;). Heave at 10 s: k = 0.040256 1/m, so 2.5 &times; exp(&minus;(0.483 07)²) = {wkf['generic_rao_at_resonance']['heave']['amplitude']:.6f} m/m. Pitch at 12 s: k = 0.027956 1/m, so 0.027956 &times; 3.3333 &times; exp(&minus;(0.419 34)²) &times; 40 = {wkf['generic_rao_at_resonance']['pitch']['amplitude']:.6f} deg/m. Roll at 13 s: k = 0.023821 1/m, so 0.023821 &times; 8.3333 &times; 60 = {wkf['generic_rao_at_resonance']['roll']['amplitude']:.6f} deg/m. Each phase is {wkf['generic_rao_at_resonance']['heave']['phase_deg']:.1f} deg, a 90 deg lag. At 0.01 rad/s, heave is {wkf['heave_at_0_01_rad_s']:.6f} m/m, tending to 1 in long waves [H, S].</p>
<p>A router run with Hs 2 m, Tp 10 s, 16 components, a 60 s horizon, seed 1 and dt 0.5 s returns {wkf['router_run']['n_components']} components and {wkf['router_run']['n_samples']} samples from {wkf['router_run']['t_first']:g} to {wkf['router_run']['t_last']:g} s, which equals 60 / 0.5 + 1. Surge, sway and yaw are 0 because the generic RAO has no such term. The significant heave, {wkf['router_run']['significant']['heave']:.4f} m, depends on the random phases and is not checked by hand [H, S]. F26 and F27 are in section 8.</p>
<h2 id="s6">6. Checks</h2>
<p>Revision P: <code>tests/reporting/test_motion_forecast_workflow_report_7107.py</code> repeats section 5.13 from the closed form on the delivered results and on a fresh run; it failed on the revision O builder (4 failed) [T].</p>
<p><code>tests/motion_forecast/</code> asserts dispersion, propagation phase, predictable-zone refusals, RAO file values and phase sign, governing quantities and decision boundaries; <code>test_rao_file.py</code> now also refuses frequencies and headings outside the grid and checks the 360 deg wrap and an interior interpolation value. <code>tests/reporting/test_motion_forecast_module_report.py</code> repeats the hand oracle of section 5 on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. Revision J: <code>tests/motion_forecast/test_reconcile_inputs_7107.py</code> holds the reconcile hand cases and the F22 refusals; it failed on the unfixed code (8 failed, 6 passed). The report test repeats the seam offset, both biases and both RMSE values from the equations; it failed on the revision I builder (4 failed, 18 passed) [T]. The comparator class is hand arithmetic on a single component; no solver time series, model test or measured motion is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Wave amplitude [m]</th><th>Sampled peak velocity [m/s]</th><th>State now</th><th>Lead time to caution [s]</th><th>Lead time to NO-GO [s]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 4. Wave-amplitude sweep at the 55 m crane tip, caution 0.35 m/s, limit 0.50 m/s, 60 s horizon. The hand amplitude of the velocity is 0.785118 x a m/s.</p>
<table><thead><tr><th>Counted as operable</th><th>Operable fraction [-]</th><th>Waiting on weather [-]</th><th>Longest operable run [samples]</th><th>States</th></tr></thead><tbody>{loop_rows}</tbody></table>
<p class="caption">Table 5. Operability of the eight synthetic go/no-go states of section 5.2. Waiting on weather counts motion-driven downtime only.</p>
<p>The tables show rounded values. For reproducible builds across math libraries, <a href="results.json">results.json</a> records the resonance amplitudes of the generic vessel to 12 decimal places.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>GridRAO.H</code> held the edge value outside the RAO grid (agent pack items S17 and S18): frequency by <code>np.interp</code> end values, heading by clipping. A 180 deg component on a 0-90 deg grid read the 90 deg transfer. It now checks finite coordinates against each endpoint with 1e-9 relative tolerance and tries a one-turn shift for headings before raising ValueError [S, T].</li>
<li><b>F2, open.</b> The <code>criteria_defaults.yml</code> thresholds are called indicative in the file itself; the basis strings name DNV-ST-N001, DNV-RP-N103, DNV-ST-0358 and CAP 437 with no edition or clause. The thresholds are not established as code values; no edition or clause has been verified here [S].</li>
<li><b>F3, open.</b> <code>Criterion.alpha</code> is loaded (0.85 for the crane lift) but <code>rolling_decision</code> never applies it, so the forecast is compared with the full limit. Whether alpha should reduce the limit, as <code>subsea.rov.seastate_limits</code> does with alpha x limit, is a method decision [S].</li>
<li><b>F4, fixed.</b> The YAML loader now rejects booleans, text and non-finite numbers in thresholds, offsets and alpha [S, T].</li>
<li><b>F5, fixed.</b> One harmonic sample gives both displacement and velocity. Sample-only velocity requires at least two strictly increasing times. Both forecast paths reject unordered or repeated times and require one finite value per governing component at each time. Measured dropouts propagate to the measured status check [S, T].</li>
<li><b>F6, open.</b> The AQWA phase sign (lag, negated) is an assumption stated in <code>conventions</code> and not checked against a matched vessel; the sign matters for nonzero phase. The fixture assumes a phase lead in degrees relative to a crest. Check the source file conventions before applying this assumption to an OrcaFlex export [S].</li>
<li><b>F7, fixed (revision F).</b> A half-symmetric RAO (0-180 deg) was not mirrored for headings strictly between 180 and 360 deg, and those queries raised. <code>GridRAO(..., mirror_xz=True, phase_origin_y_m=0)</code> now mirrors it by the xz-plane sign rule of section 5.5; without the option the queries still raise [S, T].</li>
<li><b>F8, fixed.</b> The harmonic derivative gives {data['crane_tip_velocity_at_t0_ms']:.5f} m/s at t = 0. At amplitude 0.65 m with 1 s spacing it gives 0.50310 m/s at 2 s, above the limit of 0.50 m/s. The central difference gave 0.47064 m/s. Peaks between samples may still be missed [H, S, T].</li>
<li><b>F9, fixed.</b> <code>aggregate_skill</code> reported RMSE 0.0 and bias 0.0 for a DOF with no finite residual, such as an unrecorded MRU channel: a perfect skill from zero samples. Both are now None, with <code>n_samples</code> 0 [S, T].</li>
<li><b>F10, fixed.</b> <code>operability_summary</code> counted any value other than <code>DecisionState.GO</code> as not operable, so the text "GO" gave an operable fraction of 0 with no error. A value that is not a <code>DecisionState</code> now raises ValueError [S, T].</li>
<li><b>F11, fixed.</b> <code>error_vs_lead_time</code> returned an empty curve for <code>n_bins</code> 0, raised a numpy message for a negative count and read True as one bin. It now refuses any value that is not a positive integer [S, T].</li>
<li><b>F12, fixed.</b> <code>synthesize_forecast</code> returned a forecast with no components for <code>n_components</code> 0, so a 2 m sea reconstructed as flat water. A negative count raised a numpy message, and a float raised TypeError. It now refuses any value that is not an integer of 1 or more, True included [S, T].</li>
<li><b>F13, fixed.</b> A NaN or infinite <code>heading</code> was put on every component. It is now refused [S, T].</li>
<li><b>F14, fixed.</b> <code>synthesize_directional_forecast</code> returned a forecast with no components for <code>n_freq</code> 0, so a 2 m sea had the maximum coherence horizon and no surface. It now refuses any value that is not an integer of 1 or more, True included [S, T].</li>
<li><b>F15, fixed.</b> With <code>n_dir</code> 1 a NaN or infinite <code>mean_heading</code> was put on every component; with more headings it was reported only as a degenerate spread. It is now refused by name [S, T].</li>
<li><b>F16, fixed.</b> <code>dpz_horizon</code> passed a NaN <code>aperture</code> through its &gt; 0 check and returned a NaN horizon. An <code>energetic_fraction</code> of 0 kept one component and returned 0 s, and a fraction above 1 was accepted. Both inputs are now checked: the aperture must be finite and positive, and the fraction must lie in (0, 1] [S, T].</li>
<li><b>F17, fixed (revision G).</b> <code>MeasuredMotion</code> refused a NaN time stamp only through its ascending check, and accepted an infinite one, which then became now. Every time stamp must now be finite [S, T].</li>
<li><b>F18, fixed (revision G).</b> <code>window(NaN)</code> passed the &gt; 0 check and failed later with "t must be a non-empty 1-D array"; <code>window(True)</code> was read as 1 s. The length must now be a finite number above 0, and a boolean is refused [S, T].</li>
<li><b>F19, fixed (revision G).</b> <code>SyntheticMMS</code> with a negative or NaN <code>noise_std</code> returned the noiseless truth and recorded the bad value in its metadata; an infinite one gave infinite motions. The noise must now be finite and 0 or above [S, T].</li>
<li><b>F20, fixed (revision H).</b> <code>error_vs_lead</code> checked the time, reference and lead arrays but not the forecast components. A NaN phase or heading, or an infinite amplitude, returned NaN nrmse in a bin holding 40 samples, which reads like an empty bin; a boolean amplitude was read as 1 m. Each component's amplitude, phase and heading must now be a finite number [S, T].</li>
<li><b>F22, fixed (revision J).</b> <code>overlap_residuals</code> and <code>overlap_error</code> compared <code>min_overlap_samples</code> without a check: True, 0, &minus;1, 2.5 and NaN were accepted, and None or text raised TypeError. It shall now be an integer &ge; 1, and anything else raises ValueError naming the argument [S, T].</li>
<li><b>F24, open (revision L).</b> <code>measured_status</code> sets the state from the latest sample alone, so a dropout earlier in the record leaves it GO, while <code>rolling_decision</code> gives NO-GO for a non-finite value anywhere in the forecast. Whether a measured dropout before now blocks an operation is a method decision; no source for either rule is cited in the module [S].</li>
<li><b>F23, fixed (revision K).</b> A NaN in a measured or resampled forecast value at a measured timestamp gave NaN RMSE and bias from <code>overlap_error</code> without a warning. A missing forecast value matters only if it affects an aligned pair. Each affected pair is now dropped from its DOF, as <code>aggregate_skill</code> drops dropouts (F9), and counted in <code>dropped_samples</code>; a DOF with fewer than <code>min_overlap_samples</code> finite pairs gets None RMSE, bias and correlation. With the heave sample at 5 s lost, the heave bias is 33 / 6 = 5.5 m (API {rr['heave_dropout_at_5_s']['bias']:.6f} m) and the RMSE &radic;(209.5 / 6) = 5.909033 m (API {rr['heave_dropout_at_5_s']['rmse']:.6f} m), with {rr['heave_dropout_at_5_s']['dropped_samples']} sample dropped [H, T].</li>
<li><b>F21, fixed (revision I).</b> <code>fit_correction</code> and <code>holdout_report</code> pooled the finite overlap pairs of each DOF but did not check that any were left. With every sample a dropout, the gain, bias and RMSE were NaN with only a NumPy warning. The DOF is now refused by name [T].</li>
<li><b>F25, fixed (revision N).</b> <code>reconstruct_motion</code> and <code>reconstruct_motion_irf</code> summed each listed DOF into one output key, so <code>dofs=("heave", "heave")</code> returned twice the heave: 0.5 m for the 0.25 m case of section 5.11. A repeated DOF is now refused: <code>{esc(ir['f25_repeated_dof_refusal'])}</code> [S, T].</li>
<li><b>F26, open (revision P).</b> <code>router</code> fills every sea input it is not given: Hs 2.5 m, Tp 9 s, gamma 3.3, 48 components, a 90 s horizon and a fixed seed, and the analytic generic RAO. An empty config therefore returns a forecast ({wkf['f26_empty_config']['n_components']} components over {wkf['f26_empty_config']['horizon']:g} s, {wkf['f26_empty_config']['n_samples']} samples) for a sea that nobody stated. Refusing a missing Hs or Tp would break the smoke runs that rely on them, so the change is a method decision [S, T].</li>
<li><b>F27, open (revision P).</b> <code>generic_vessel_rao</code> ignores the heading. With <a href="https://www.orcina.com/webhelp/OrcaFlex/Content/html/Directionconventions.htm">wave travel measured from +x</a>, roll in head seas (180 deg) equals roll in beam seas (90 deg), ratio {wkf['f27_roll_head_over_beam']:g}. The docstring states it is not a real vessel, so it is not a defect in the demonstration. A heading-dependent result from it is not established, and a file RAO is needed [S, T].</li>
<li>NOT_EVALUATED: forecast skill against measured motion, large-angle kinematics, second-order and non-linear response, current and forward speed, the predictable-zone horizon itself (input here), and any acceptance of an operation.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 and F3 should be settled together: limits from a held edition with clause numbers, and a stated rule for alpha. The F7 mirror should be checked on a port-starboard pair from a diffraction run of a symmetric hull before it is used on solver output. Follow-up reports are recommended for the rest of the measured-motion loop (<code>reconcile</code>) and the top-tension transfer.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5. Formula checks use <a href="https://pypi.org/project/openraft/2.0.4/">RAFT 2.0.4</a>, <code>raft/helpers.py</code> (waveNumber, getWaveKin, SmallRotate and getKinematics), with the gravity value in Table 2. The complex lead convention and rectangular interpolation follow the definitions in <a href="https://pypi.org/project/waveresponse/1.4.1/">waveresponse 1.4.1</a>, RAO.from_amp_phase and RAO.reshape. Endpoint order follows <a href="https://numpy.org/doc/stable/reference/generated/numpy.gradient.html">NumPy gradient</a>.</li>
<li>[F] RAO test file <code>{FIXTURE}</code>.</li>
<li>[S] Module source; digests below.</li>
<li>[W] <a href="../../../../src/digitalmodel/motion_forecast/docs/agent-pack.md">Motion forecast knowledge pack</a>.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">calculation results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Compare sampled crossing times with higher-rate measurements to quantify missed peaks.</p>

<p>Compare directional responses with measured motions over a range of wave headings.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Motion forecast module report

The [module report](index.html) reviews the core of `{PACKAGE}`
(conventions, models, RAO adapter, reconstruction, governing quantities,
criteria and the rolling decision). It works one synthetic wave component by
hand through a two-period RAO test file to the crane-tip vertical velocity and
the go/no-go lead times, and sweeps the wave amplitude. It covers grid bounds,
finite criteria and harmonic derivatives. Section 8 lists the unresolved limitations.

Revision D reviews `wave_source`, the synthetic phased-sea fallback: one bin
carries the variance Hs^2 / 16, worked by hand, and two input faults are fixed
(F12: zero or non-integer component counts; F13: a non-finite heading).

Revision E checks the group-arrival time spread from `wave_forecast` for two
equal components (1000 / g = 101.971621 s for a 1000 m aperture). The prediction
horizon is NOT_EVALUATED. Three input faults are fixed (F14: zero frequency bins; F15: a non-finite
mean heading; F16: a NaN aperture or an energetic fraction outside (0, 1]).

Revision F fixes F7: `GridRAO(..., mirror_xz=True, phase_origin_y_m=0)` extends a 0-180 deg RAO
to the port side for an xz-symmetric hull with both the RAO origin and phase
origin on the centreline. Sway, roll and yaw change sign and must vanish at
0 and 180 deg. Mirroring requires distinct headings and one OrcaFlex YAML
direction block per heading, even when the file lists `Headings` separately.
A repeated period within a block prevents mirroring in either row order.
A grid supplied in memory with repeated frequencies (within 1e-9 relative)
is also refused for mirroring.
Ordinary reads keep the last row for each direction and frequency.
For explicit `Frequencies` or `Periods`, the reader matches each distinct row
frequency to one unique node within 1e-9 relative tolerance. Zero matches
only zero. Missing period rows can still leave zero-filled cells.
At 90 deg, yaw of 0.2 with a phase of 100 deg gives 0.2 with a phase of
-80 deg at 270 deg.

Revision G reviews `measured` and `measured_source`: a 20 s window on a
record from 100 to 160 s at 1 s keeps 21 samples, worked by hand, and three
input faults are fixed (F17: an infinite time stamp; F18: a NaN or boolean
window length; F19: a negative, NaN or infinite `noise_std`).

Revision H reviews `reference_compare`: a 1 m, 10 s cosine against s times
itself gives nrmse = |1 - s| in each 20 s bin. Before F20, a NaN phase or
heading or an infinite amplitude returned NaN in populated bins.
`amplitude=True` was read as 1 m and could give zero error against the
matching cosine. The comparator now rejects all these inputs.

Revision `I` reviews `recalibrate`: a measured heave of 2 x + 0.5 against the
forecast x gives gain 2 and bias 0.5, worked by hand, and F21 is fixed (a DOF
with no finite measured and forecast pair is refused instead of giving NaN
gain, bias and RMSE).

Revision J reviews `reconcile`: heave 2t + 0.5 against a forecast of t gives
the seam offset 8.5 m, bias 5.5 m and RMSE sqrt(239.75 / 7), and linear
resampling of t squared gives roll bias -3/7, worked by hand. F22 is fixed
(`min_overlap_samples` shall be an integer >= 1); F23 (NaN residuals without
a warning) stays open.

Revision K fixes F23: `overlap_error` drops an aligned pair with a non-finite
measured or resampled forecast value and counts it in `dropped_samples`. With the heave sample
at 5 s lost, the heave bias is 33 / 6 = 5.5 m and the RMSE sqrt(209.5 / 6),
worked by hand.

Revision L works `measured_status` by hand: helideck inclination 5 deg against
caution 3 and limit 4 deg is NO_GO, a latest 3 deg stays GO, and heave
0, 0, 0, 0.6, 1.4 m gives 0.9 m/s at 4 s (MARGINAL). F24 is open: an earlier
dropout leaves the measured state GO.

Revision M works `top_tension` by hand: m 10 000 kg on k 40 000 N/m with zeta
0.05 gives wn 2 rad/s, transmissibility sqrt(101) at resonance and a steady
tension amplitude of 13 320 N per metre of heave at 1 rad/s. A 2 m heave at
resonance goes slack and the DAF is flagged not valid. No defect is found.

Revision N works `irf` by hand: a flat 0.5 m/m heave RAO to 6 rad/s has
h(0) = 3 / pi per second, and a 0.5 m, 10 s wave gives 0.25 m at 60 s. A
lightly damped resonance is refused at tau_max 60 s. F25 is fixed: a DOF
listed twice was summed twice and is now refused.

Revision O works `cummins` by hand: a constant kernel of 2000 N/m acts as an
added stiffness, so a step of 8000 N on 2000 kg and 6000 N/m gives
x = 1 - cos(2 t) m, peak 2 m. A flat damping of 500 to 3 rad/s gives
K(0) = 3000 / pi, and Ogilvie's relation returns A_inf = 2000 within 0.012 %.
No defect is found.

Revision P works `workflow` by hand: the generic RAO at resonance has
amplitude 1 / (2 zeta), lagging by 90 deg, times its roll-off and wave-number
factors (heave 1.979656 m/m,
pitch 3.126409 deg/m, roll 11.910291 deg/m). The report rounds resonance
amplitudes and significant motions to 12 decimal places so that differences
in the last binary digits do not affect a rebuild. Two findings are open: F26, an
empty config runs a built-in sea, and F27, the generic RAO ignores the heading.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_motion_forecast_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_motion_forecast_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare sampled crossing times with higher-rate measurements to quantify missed peaks.

Compare directional responses with measured motions over a range of wave headings.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
