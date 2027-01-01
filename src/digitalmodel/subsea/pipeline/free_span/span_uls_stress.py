# ABOUTME: ULS environmental stress and bending moment of a free span (#7298).
# ABOUTME: DNV-RP-F105 (February 2006) Sec. 2.5.7, 2.5.8 and 2.5.12 (values and locators only).
"""Environmental load effects for the ULS check, DNV-RP-F105 (February 2006) Sec. 2.5.

Equations (values and locators only, p. 17-18 of the public PDF):

- Sec. 2.5.7: ``M_E = sigma_E 2 I / (Ds - t)``.
- Sec. 2.5.8, in-line: ``sigma_E = 0.5 max(S_IL, 0.4 S_CF A_IL / A_CF) + sigma_FM,max``;
  cross-flow: ``sigma_E = 0.5 S_CF``. S_IL and S_CF are the return-period VIV
  stress ranges of Sec. 4.3 and 4.4, A_IL and A_CF the unit deflection stress
  amplitudes.
- Sec. 2.5.12 (simplified alternative to the Design Storm approach of 2.5.11):
  ``sigma_FM,max = kp kM sigma_s`` with ``kp = sqrt(2 ln(fv dT))``, dT the storm
  duration of 3 h, and ``kM = 1 + 0.5 (sigma_s / sigma_s,I - 1)``. sigma_s and
  sigma_s,I are the standard deviations of the direct-wave stress response with
  and without drag loading (time or frequency domain, Sec. 5).
- Table 2-3 comments: ULS load effects are computed without safety factors.

Not covered here: the local buckling check itself. Sec. 2.5.1 sends it to the
combined loading, load-controlled criterion of DNV-OS-F101 Sec. 5, with
functional and environmental moment, axial force and pressure. The static
bending moment and that check are not established in this module.

Module rules (not F105 text): ``fv dT`` must exceed 1 so that kp is real, and
this module assumes sigma_s >= sigma_s,I. Relative-velocity drag can add
damping and reduce the response near resonance. Such cases are outside scope.

Units: SI (Pa, m, Hz, N m). Every input is a caller input; nothing is defaulted.
"""

from __future__ import annotations

import math
from typing import Any

STANDARD = "DNV-RP-F105 (February 2006)"
STORM_DURATION_S = 3.0 * 3600.0  # Sec. 2.5.12: dT equal to 3 hours
CF_FRACTION_IN_LINE = 0.4  # Sec. 2.5.8: stress from 40 % of the CF VIV motion


def _finite(name: str, value: Any, *, minimum: float = 0.0, strict: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) \
            or not math.isfinite(value) or value < minimum or (strict and value == minimum):
        bound = "above" if strict else "at least"
        raise ValueError(f"{name} must be a finite number {bound} {minimum}, got {value!r}")
    return float(value)


def direct_wave_max_stress(*, vibration_frequency_hz: float, stress_std_pa: float,
                           stress_std_no_drag_pa: float) -> dict[str, Any]:
    """Maximum direct-wave stress sigma_FM,max [Pa], Sec. 2.5.12 simplified method."""
    fv = _finite("vibration_frequency_hz", vibration_frequency_hz, strict=True)
    s = _finite("stress_std_pa", stress_std_pa)
    s_i = _finite("stress_std_no_drag_pa", stress_std_no_drag_pa, strict=True)
    n = fv * STORM_DURATION_S
    if n <= 1.0:
        raise ValueError(f"fv * dT must exceed 1 for a real peak factor, got {n!r}")
    if s < s_i:
        raise ValueError("this method assumes stress_std_pa >= stress_std_no_drag_pa")
    kp = math.sqrt(2.0 * math.log(n))
    km = 1.0 + 0.5 * (s / s_i - 1.0)
    return {"peak_factor": kp, "drag_factor": km, "sigma_fm_max_pa": kp * km * s,
            "storm_duration_s": STORM_DURATION_S, "source": f"{STANDARD} Sec. 2.5.12"}


def in_line_environmental_stress(*, in_line_stress_range_pa: float,
                                 cross_flow_stress_range_pa: float,
                                 in_line_unit_amplitude_pa: float,
                                 cross_flow_unit_amplitude_pa: float,
                                 sigma_fm_max_pa: float) -> dict[str, Any]:
    """In-line maximum environmental stress sigma_E [Pa], Sec. 2.5.8."""
    s_il = _finite("in_line_stress_range_pa", in_line_stress_range_pa)
    s_cf = _finite("cross_flow_stress_range_pa", cross_flow_stress_range_pa)
    a_il = _finite("in_line_unit_amplitude_pa", in_line_unit_amplitude_pa, strict=True)
    a_cf = _finite("cross_flow_unit_amplitude_pa", cross_flow_unit_amplitude_pa, strict=True)
    s_fm = _finite("sigma_fm_max_pa", sigma_fm_max_pa)
    from_cf = CF_FRACTION_IN_LINE * s_cf * a_il / a_cf
    governing = "in_line_viv" if s_il >= from_cf else "cross_flow_40pct"
    return {"sigma_e_pa": 0.5 * max(s_il, from_cf) + s_fm,
            "in_line_range_from_cf_pa": from_cf, "governing": governing,
            "source": f"{STANDARD} Sec. 2.5.8"}


def cross_flow_environmental_stress(*, cross_flow_stress_range_pa: float) -> float:
    """Cross-flow maximum environmental stress sigma_E = S_CF / 2 [Pa], Sec. 2.5.8."""
    return 0.5 * _finite("cross_flow_stress_range_pa", cross_flow_stress_range_pa)


def environmental_bending_moment(*, sigma_e_pa: float, steel_od_m: float,
                                 steel_wt_m: float) -> float:
    """Environmental bending moment M_E = sigma_E 2 I / (Ds - t) [N m], Sec. 2.5.7.

    I is the steel pipe second moment of area, pi/64 (Ds^4 - (Ds - 2t)^4).
    """
    s = _finite("sigma_e_pa", sigma_e_pa)
    ds = _finite("steel_od_m", steel_od_m, strict=True)
    t = _finite("steel_wt_m", steel_wt_m, strict=True)
    if 2.0 * t >= ds:
        raise ValueError("steel_wt_m must be below half of steel_od_m")
    inertia = math.pi / 64.0 * (ds**4 - (ds - 2.0 * t) ** 4)
    return s * 2.0 * inertia / (ds - t)
