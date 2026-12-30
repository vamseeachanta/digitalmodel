# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Zheng et al. (2016) peak resistance of a spudcan in stiff-over-soft clay (#7713).

Empirical expressions fitted by Zheng, Hossain and Wang (2016) to 3D LDFE
analyses and the centrifuge tests of Hossain and Randolph (2010a).
Zheng (2016) Eq. 4 caps peak depth at the interface, as does Lee et al.
(2022) Eq. 2. Lee's extended Eq. 6 allows 3.2 times the crust thickness
and is outside this model. Related sources include the following.

- Lee, Hossain, Kim, Cassidy and Hu (2022), Ocean Engineering 266, 112657,
  accepted manuscript, Equations 2 and 3,
- J. Mar. Sci. Eng. 2025, 13, 1344 (CC BY 4.0), Equations 2 and 3.

    q_peak / s_ub = 6.35 + 5 [(s_ub/s_ut)^-1 (t/D)^0.75 (1 + kD/s_ub)^0.5]^0.77,
                    with q_peak >= q_u0 (Lee et al. Eq. 3)
    d_peak / D    = min(t/D, 1.3 (s_ub/s_ut)^1.5 (t/D) (1 + kD/s_ub)^0.5)

s_ut: stiff (top) clay strength; s_ub: soft clay strength at the layer
interface; k: soft-clay strength gradient; t: stiff-layer thickness; D: spudcan
diameter; q_u0: resistance with the spudcan base at the stiff-clay surface.

Calibration range (Lee et al. 2022, section 7, combined data, L/D = 0 subset
not separated): s_ub/s_ut 0.25-0.8, t/D 0.25-2.5, kD/s_ub 0-3.0.

Zheng (2016), Eqs. 3 and 5 and symbols, uses net bearing pressure. Peak
load is net pressure times plan area. Depth runs from mudline to the
lowest point of the largest cross-section.

The q_int and N_cd expressions of Lee et al. (one restatement only) are
not established here. The same applies to the ISO 19905-1:2016
punching formulation. JMSE 2025 Eq. 1 writes the ISO form as
3 (H/B) s_ut + N_c s_c (1 + 0.2 (D + H)/B) s_ub + p'_0 with N_c = 5.14; Lee et
al. describe the ISO plug base as fixed at the layer interface with the plug
height reducing with penetration. The two are not reconciled here, so the ISO
form is not executed. Education only, not site advice.
"""

from __future__ import annotations

import json
import math
from typing import Any

TOOL_NAME = "spudcan_stiff_over_soft_zheng_2016"
CALIBRATION_RANGE: dict[str, tuple[float, float]] = {
    "strength_ratio": (0.25, 0.8),   # s_ub / s_ut
    "thickness_ratio": (0.25, 2.5),  # t / D
    "gradient_ratio": (0.0, 3.0),    # k D / s_ub
}
_LABELS = {"strength_ratio": "s_ub/s_ut", "thickness_ratio": "t/D", "gradient_ratio": "kD/s_ub"}
REFERENCES = (
    "Zheng, Hossain and Wang (2016), Eqs. 3-5, symbols and Table 1 "
    "(https://api.research-repository.uwa.edu.au/ws/portalfiles/portal/18094301/"
    "Zheng_et_al_2016_Prediction_of_spudcan_penetration_resistance_profile_in_stiff_over_soft_clays.pdf)",
    "Lee et al. (2022), Ocean Engineering 266, 112657, accepted manuscript, Eqs. 2, 3, 6, 7 "
    "(https://api.research-repository.uwa.edu.au/ws/files/245732991/"
    "Full_Text_AAM_Mitigation_of_punch_through.pdf)",
    "J. Mar. Sci. Eng. 2025, 13, 1344, Eqs. 2 and 3 (https://doi.org/10.3390/jmse13071344)",
)
NOT_ESTABLISHED = (
    "q_int and N_cd expressions (Lee et al. 2022 only, one source)",
    "ISO 19905-1:2016 punching form (two restatements not reconciled)",
)
LIMITS = (
    "Generic spudcan, no skirt (L/D = 0); uniform stiff clay over soft clay, soft clay "
    "uniform or linear in depth.",
    "Empirical fit; published scatter is large, especially for d_peak.",
    "No safety factor; within_calibration is not an installation acceptance.",
)


def _number(name: str, value: Any, *, positive: bool) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number")
    value = float(value)
    if not math.isfinite(value) or (value <= 0.0 if positive else value < 0.0):
        raise ValueError(f"{name} must be finite and {'> 0' if positive else '>= 0'}")
    return value


def zheng_2016_normalised(*, strength_ratio: float, thickness_ratio: float,
                          gradient_ratio: float) -> tuple[float, float]:
    """Return (q_peak/s_ub, d_peak/D) from the normalised parameters."""
    r = _number("strength_ratio", strength_ratio, positive=True)
    t = _number("thickness_ratio", thickness_ratio, positive=True)
    g = _number("gradient_ratio", gradient_ratio, positive=False)
    if r >= 1.0:
        raise ValueError("strength_ratio s_ub/s_ut must be < 1 (soft below stiff)")
    x = (1.0 / r) * t ** 0.75 * math.sqrt(1.0 + g)
    return 6.35 + 5.0 * x ** 0.77, min(t, 1.3 * r ** 1.5 * t * math.sqrt(1.0 + g))


def zheng_2016_peak_screen(*, diameter_m: float, crust_thickness_m: float,
                           su_crust_kpa: float, su_soft_kpa: float,
                           soft_gradient_kpa_m: float = 0.0,
                           q_u0_kpa: float | None = None) -> dict[str, Any]:
    """MCP-ready peak resistance and depth over plain JSON numbers (SI units)."""
    d = _number("diameter_m", diameter_m, positive=True)
    t = _number("crust_thickness_m", crust_thickness_m, positive=True)
    s_t = _number("su_crust_kpa", su_crust_kpa, positive=True)
    s_b = _number("su_soft_kpa", su_soft_kpa, positive=True)
    k = _number("soft_gradient_kpa_m", soft_gradient_kpa_m, positive=False)
    ratios = {"strength_ratio": s_b / s_t, "thickness_ratio": t / d, "gradient_ratio": k * d / s_b}
    q_norm, d_norm = zheng_2016_normalised(**ratios)
    q_fit = q_norm * s_b
    in_crust = d_norm < ratios["thickness_ratio"]
    if q_u0_kpa is None:
        lower = {"status": "not applied: q_u0_kpa not supplied", "q_u0_kpa": None}
        q_peak = q_fit
    else:
        q_u0 = _number("q_u0_kpa", q_u0_kpa, positive=True)
        governs = q_u0 > q_fit
        lower = {"status": "governs" if governs else "does not govern", "q_u0_kpa": q_u0}
        q_peak = max(q_fit, q_u0)
    warnings = []
    for key, (lo, hi) in CALIBRATION_RANGE.items():
        if not lo <= ratios[key] <= hi:
            warnings.append(f"{_LABELS[key]} = {ratios[key]:.4g} is outside the calibration "
                            f"range {lo}-{hi}")
    result = {
        "tool": TOOL_NAME,
        "q_peak_kpa": q_peak, "q_peak_fit_kpa": q_fit, "q_peak_over_su_soft": q_peak / s_b,
        "d_peak_m": d_norm * d if in_crust else t, "d_peak_over_d": d_norm,
        "peak_in_crust": in_crust,
        "peak_load_kn": q_peak * math.pi / 4.0 * d * d,
        "normalised_inputs": ratios, "within_calibration": not warnings,
        "lower_bound": lower, "warnings": warnings,
        "method": {"name": "Zheng et al. (2016) empirical peak, L/D = 0",
                   "pressure_basis": "net", "load_basis": "net",
                   "depth_datum": "mudline to lowest point of largest cross-section",
                   "references": list(REFERENCES)},
        "not_established": list(NOT_ESTABLISHED), "limits": list(LIMITS),
    }
    json.dumps(result, allow_nan=False)
    return result
