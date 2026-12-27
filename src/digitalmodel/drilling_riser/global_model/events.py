"""Event inputs of the drilling-riser campaign: the drift-off / drive-off vessel trajectory after a DP loss and the
anti-recoil tension schedule after an EDS disconnect (API RP 16Q / ISO 13624-1 event analyses).

**Drift-off / drive-off.** The vessel (fixed heading along global x) moves in surge and sway under the mean
environmental loads, all acting along the environment direction ``heading_deg`` (direction of travel, the OrcaFlex
convention; wind, waves and current collinear, ASSUMED):

* wind - ``0.5 rho_air U^2 C A`` on the frontal (x) and lateral (y) projected areas, weighted by cos / sin of the
  direction;
* current - quadratic drag on the relative velocity, ``0.5 rho_w C |u_r| u_r`` on B x T (x) and L x T (y), which also
  limits the drift speed;
* mean wave drift - the short-wave reflection limit ``rho_w g Hs^2 / 16`` per metre of reflecting length (half the
  beam in surge, the length in sway), reduced for long waves by ``R = 1 / (1 + (lambda_p / 2B)^2)`` (lambda_p the
  deep-water wavelength at Tp). Class-typical and ASSUMED (owner decision W326) until the diffraction coefficients
  arrive;
* thrust - zero after a drift-off; a drive-off thrust ramped linearly to ``thrust_n`` over ``drive_off_ramp_s`` along the
  environment direction (the adverse case).

Masses: displacement x (1 + added mass) per direction. The riser's own restoring force on the vessel is neglected
(two orders below the vessel inertia and environment loads over the event). The trajectory is integrated
(explicit Euler for velocity, trapezoidal for position) and then prescribed to the OrcaFlex vessel, with the
first-order RAO motion superimposed.

**Anti-recoil.** After the LMRP unlatches, the tensioner anti-recoil valves isolate the accumulators: the tension
falls linearly from the pre-disconnect value to the hold tension over the closure time and is then held (the
closure curve as piecewise-constant steps at the step midpoints, one OrcaFlex stage per step). With a failed valve
(``open_fraction`` of the tensioners, D-94) that share keeps the pre-disconnect tension.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Any
from digitalmodel.common import validate as _v

TIME_HISTORY_KEY = ("PrimaryTimeHistoryDataTime, PrimaryTimeHistoryDataX, PrimaryTimeHistoryDataY, "
                    "PrimaryTimeHistoryDataZ, PrimaryTimeHistoryDataR1, PrimaryTimeHistoryDataR2, "
                    "PrimaryTimeHistoryDataR3")
LMRP_LINE = "LMRPLine"  # recoil model: the LMRP as its own line (OrcaFlex names are case-insensitive and shared with the line types)
RHO_AIR = 1.225
RHO_W = 1025.0
G = 9.80665


@dataclass(frozen=True)
class DriftVessel:
    displacement_t: float
    added_mass_surge: float
    added_mass_sway: float
    length_m: float
    beam_m: float
    draft_m: float
    wind_cx: float
    wind_area_x_m2: float
    wind_cy: float
    wind_area_y_m2: float
    current_cx: float
    current_cy: float


@dataclass(frozen=True)
class DriftEnvironment:
    heading_deg: float
    wind_u10_m_s: float = 0.0
    current_m_s: float = 0.0
    hs_m: float = 0.0
    tp_s: float = 0.0


def _check_vessel(v: DriftVessel) -> None:
    """Refuse NaN and non-physical drift-vessel particulars (#5364)."""
    for name in ("displacement_t", "length_m", "beam_m", "draft_m"):
        _v.positive(f"v.{name}", getattr(v, name))
    for name in ("added_mass_surge", "added_mass_sway", "wind_cx", "wind_area_x_m2",
                 "wind_cy", "wind_area_y_m2", "current_cx", "current_cy"):
        _v.non_negative(f"v.{name}", getattr(v, name))


def wave_drift_force_n(v: DriftVessel, *, hs_m: float, tp_s: float, heading_deg: float) -> tuple[float, float]:
    """Mean wave-drift force (x, y), N, in irregular waves (class-typical, ASSUMED)."""
    _check_vessel(v)
    _v.non_negative("hs_m", hs_m)
    _v.non_negative("tp_s", tp_s)
    _v.finite("heading_deg", heading_deg)
    if hs_m <= 0:
        return 0.0, 0.0
    _v.positive("tp_s", tp_s)
    lam = G * tp_s ** 2 / (2 * math.pi)
    r = 1.0 / (1.0 + (lam / (2.0 * v.beam_m)) ** 2)
    q = RHO_W * G * hs_m ** 2 / 16.0 * r
    c, s = math.cos(math.radians(heading_deg)), math.sin(math.radians(heading_deg))
    return q * 0.5 * v.beam_m * c, q * v.length_m * s


def drift_trajectory(v: DriftVessel, env: DriftEnvironment, *, duration_s: float, dt_s: float = 0.05,
                     thrust_n: float = 0.0, drive_off_ramp_s: float = 15.0, initial_speed_m_s: float = 0.0) -> dict[str, Any]:
    """Vessel position and velocity (global x, y from the start position) after the DP loss at t = 0."""
    _check_vessel(v)
    _v.positive("duration_s", duration_s)
    _v.positive("dt_s", dt_s)
    _v.non_negative("thrust_n", thrust_n)
    _v.non_negative("drive_off_ramp_s", drive_off_ramp_s)
    _v.finite("initial_speed_m_s", initial_speed_m_s)
    _v.finite("env.heading_deg", env.heading_deg)
    _v.finite("env.current_m_s", env.current_m_s)
    _v.non_negative("env.wind_u10_m_s", env.wind_u10_m_s)
    c, s = math.cos(math.radians(env.heading_deg)), math.sin(math.radians(env.heading_deg))
    mx = v.displacement_t * 1000.0 * (1.0 + v.added_mass_surge)
    my = v.displacement_t * 1000.0 * (1.0 + v.added_mass_sway)
    q_air = 0.5 * RHO_AIR * env.wind_u10_m_s ** 2
    fwx, fwy = q_air * v.wind_cx * v.wind_area_x_m2 * c, q_air * v.wind_cy * v.wind_area_y_m2 * s
    fdx, fdy = wave_drift_force_n(v, hs_m=env.hs_m, tp_s=env.tp_s, heading_deg=env.heading_deg)
    ax_c, ay_c = 0.5 * RHO_W * v.current_cx * v.beam_m * v.draft_m, 0.5 * RHO_W * v.current_cy * v.length_m * v.draft_m
    ucx, ucy = env.current_m_s * c, env.current_m_s * s
    x = y = 0.0
    vx, vy = initial_speed_m_s * c, initial_speed_m_s * s
    n = math.ceil(duration_s / dt_s)
    out = {"t": [0.0], "x": [0.0], "y": [0.0], "vx": [vx], "vy": [vy]}
    for i in range(1, n + 1):
        t = out["t"][-1]
        end = min(i * dt_s, duration_s)
        if end <= t:
            break
        step = end - t
        # thrust at the step midpoint (exact for the linear ramp in the closed-form check)
        th = thrust_n * min(1.0, (t + 0.5 * step) / drive_off_ramp_s) if thrust_n else 0.0
        rx, ry = ucx - vx, ucy - vy
        fx = fwx + fdx + ax_c * abs(rx) * rx + th * c
        fy = fwy + fdy + ay_c * abs(ry) * ry + th * s
        vx0, vy0 = vx, vy
        vx += fx / mx * step
        vy += fy / my * step
        x += 0.5 * (vx0 + vx) * step
        y += 0.5 * (vy0 + vy) * step
        out["t"].append(end)
        out["x"].append(x)
        out["y"].append(y)
        out["vx"].append(vx)
        out["vy"].append(vy)
    out["forces_n"] = {"wind": (fwx, fwy), "wave_drift": (fdx, fdy), "thrust_max": thrust_n}
    return out


def anti_recoil_stages(*, t0_n: float, hold_n: float, closure_s: float = 2.5, step_s: float = 0.5,
                       open_fraction: float = 0.0) -> list[dict[str, Any]]:
    """Tensioner total tension per stage after the disconnect: the linear closure from ``t0_n`` to ``hold_n`` over
    ``closure_s`` as steps of ``step_s`` (midpoint values), then held (last stage, open-ended); ``open_fraction`` of
    the tensioners keeps ``t0_n`` (failed anti-recoil valve)."""
    _v.non_negative("t0_n", t0_n)
    _v.non_negative("hold_n", hold_n)
    _v.positive("closure_s", closure_s)
    _v.positive("step_s", step_s)
    _v.in_range("open_fraction", open_fraction, 0.0, 1.0)
    n = max(1, int(round(closure_s / step_s)))
    out = []
    for k in range(n):
        f = (k + 0.5) / n
        closed = t0_n + (hold_n - t0_n) * f
        out.append({"duration_s": closure_s / n, "tension_n": (1 - open_fraction) * closed + open_fraction * t0_n})
    out.append({"duration_s": None, "tension_n": (1 - open_fraction) * hold_n + open_fraction * t0_n})
    return out


def recoil_hold_tension_n(spec) -> float:
    """Anti-recoil hold tension: the submerged weight released at the LMRP connector (tension ring, riser and LMRP),
    so the tensioners hold the disconnected string once the valves have closed."""
    from .hand_checks import tension_references

    ref = tension_references(spec)
    lmrp = ref["stack_chain"][0]
    return ref["riser_top_n"] - ref["riser_bottom_n"] + ref["ring_weight_n"] + lmrp["submerged_weight_n"]
