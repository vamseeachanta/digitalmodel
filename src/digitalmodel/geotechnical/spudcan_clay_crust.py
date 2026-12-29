# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Spudcan screen for a thin stiff clay crust over soft clay (#7713).

Method executed: cylindrical punching through the crust into the soft clay,
open weak-layer paper (2015), equation 6, with 4*alpha = 3
(https://jack-up.citystgeorges.ac.uk/wp-content/uploads/2025/09/Jackup-2015-19.pdf):

    q_net(z) = min(N su_t, N su_b + 3 su_t (H - z) / D)   for z < H
    q_net(z) = N su_b                                      for z >= H
    q_gross = q_net + effective overburden at z

A soft-clay strength gradient k (kPa/m) is optional, su_b(z) = su_b + k (z - H).
With k > 0 the soft-clay net pressure at a bearing plane is the in-repo
half-space reference of Hu et al. (2015), equation 5, q = 6.34 su_b(z) + 0.56 k D
(``spudcan.clay_resistance_kpa``), and the crust punching branch rests on that
pressure at the interface. The 6.05 factor has no published gradient term in
this screen, so with k > 0 it is reported as not established.

Two general-shear factors N give the method spread: 6.34, the circular
reference inherited by ``spudcan.LayeredProfile`` (Hu et al. 2015, eq. 5), and
6.05, the weak-layer paper's own surface factor. The 6.34 branch equals the
two-layer ``spudcan.penetration_curve`` envelope. The lower peak governs
(screening choice: it is reached first by a preload).

Not established, and reported as such: the ISO 19905-1:2016 stiff-over-soft
clay formulation (clause TO CONFIRM; based on centrifuge work such as Hossain
and Randolph, and Zheng, Hossain and Wang) and the SNAME T&RB 5-5A Rev 3
Brown and Meyerhof punching form. Their coefficients have not been checked
against two or three public sources. Published centrifuge or field worked
cases are also not yet established.

Depth is the bearing plane (flat base, tip offset zero) below mudline. Static,
vertical, full-area screen; no dynamics, remoulding, backflow, cyclic loading
or leg interaction. Education only, not site advice.
"""

from __future__ import annotations

import json
import math
from dataclasses import dataclass
from typing import Any

from digitalmodel.geotechnical.spudcan import clay_resistance_kpa, finite

TOOL_NAME = "spudcan_clay_crust_punch_through"
FACTORS = {"punching_6.34": 6.34, "punching_6.05": 6.05}
WEAK_LAYER_PAPER = ("Theoretical Study on the Effect of a Weak Layer on the Vertical "
                    "Bearing Capacity of Spudcans in Clay (2015), equation 6")
WEAK_LAYER_URL = "https://jack-up.citystgeorges.ac.uk/wp-content/uploads/2025/09/Jackup-2015-19.pdf"
# Range quoted in #7713 for thin-crust cone correction (Ma et al. 2016): TO CONFIRM.
CONE_FACTOR_RANGE = (1.5, 1.9)
NOT_ESTABLISHED = {
    "iso_19905_1_2016": "ISO 19905-1:2016 stiff-over-soft clay method; clause and "
                        "coefficients not checked against public sources (TO CONFIRM).",
    "sname_5_5a_brown_meyerhof": "SNAME T&RB 5-5A Rev 3 (2008) punching form; bearing "
                                 "and shape factors not checked against public sources.",
}
GRADIENT_GAP = ("6.05 uniform-clay factor with a soft-clay strength gradient; no published "
                "gradient term for this factor is checked in this screen.")
MITIGATION_NOTE = (
    "Assumed mitigation options include preloading one leg at a time and perforation "
    "drilling. Their applicability and drilling location are not established. "
    "Education only. Site measures need an investigated soil profile and a qualified "
    "installation assessment.")
LIMITS = (
    "Static, vertical, full circular-area screen; bearing-plane depths, flat base.",
    "Excludes dynamics, soil backflow, remoulding, cyclic loading, scour and leg interaction.",
    "Constant crust strength; soft-clay strength constant or linear in depth (Hu 2015 eq. 5 reference).",
    "No safety factor is applied; a False flag is not an installation acceptance.",
)


@dataclass(frozen=True)
class StiffOverSoftClay:
    """Crust of thickness H (m) over soft clay to ``soft_bottom_m``.

    Strengths in kPa, submerged unit weights in kN/m3. ``crust_cone_factor``
    (default None, off) multiplies the measured crust strength.
    """

    crust_thickness_m: float
    su_crust_kpa: float
    su_soft_kpa: float
    soft_bottom_m: float
    crust_weight_kn_m3: float
    soft_weight_kn_m3: float
    crust_cone_factor: float | None = None
    soft_gradient_kpa_m: float = 0.0

    def validate(self) -> None:
        for name in ("crust_thickness_m", "su_crust_kpa", "su_soft_kpa", "soft_bottom_m"):
            finite(name, getattr(self, name), strict=True)
        finite("crust_weight_kn_m3", self.crust_weight_kn_m3)
        finite("soft_weight_kn_m3", self.soft_weight_kn_m3)
        finite("soft_gradient_kpa_m", self.soft_gradient_kpa_m)
        if self.crust_cone_factor is not None:
            finite("crust_cone_factor", self.crust_cone_factor, strict=True)
        if self.soft_bottom_m <= self.crust_thickness_m:
            raise ValueError("soft_bottom_m must lie below the crust")
        if self.su_crust_used_kpa <= self.su_soft_kpa:
            raise ValueError("crust must be stronger than the soft clay for this screen")

    @property
    def su_crust_used_kpa(self) -> float:
        return self.su_crust_kpa * (self.crust_cone_factor or 1.0)

    def _check_depth(self, depth_m: float) -> None:
        finite("depth_m", depth_m)
        if depth_m > self.soft_bottom_m:
            raise ValueError("depth_m extends below soft_bottom_m")

    def overburden_kpa(self, depth_m: float) -> float:
        self._check_depth(depth_m)
        crust = min(depth_m, self.crust_thickness_m)
        soft = max(0.0, depth_m - self.crust_thickness_m)
        return self.crust_weight_kn_m3 * crust + self.soft_weight_kn_m3 * soft


def net_pressure_kpa(profile: StiffOverSoftClay, diameter_m: float, depth_m: float,
                     factor: float) -> tuple[float, str]:
    """Net bearing pressure and mechanism at a bearing-plane depth."""
    profile.validate()
    profile._check_depth(depth_m)
    finite("diameter_m", diameter_m, strict=True)
    finite("factor", factor, strict=True)
    k = profile.soft_gradient_kpa_m
    finite("soft_gradient_kpa_m", k)
    if k > 0.0:
        if factor != FACTORS["punching_6.34"]:
            raise ValueError("a soft-clay gradient is defined for the 6.34 factor only")
        below = max(0.0, depth_m - profile.crust_thickness_m)
        lower = clay_resistance_kpa(profile.su_soft_kpa + k * below, k, diameter_m)
    else:
        lower = factor * profile.su_soft_kpa
    if depth_m >= profile.crust_thickness_m:
        return lower, "soft_clay_general_shear"
    general = factor * profile.su_crust_used_kpa
    punching = lower + 3 * profile.su_crust_used_kpa * (
        profile.crust_thickness_m - depth_m) / diameter_m
    return (punching, "crust_punching") if punching < general else (general, "crust_general_shear")


def _grid(profile: StiffOverSoftClay, depths: list[float] | None) -> list[float]:
    h, bottom = profile.crust_thickness_m, profile.soft_bottom_m
    base = [0.0, h, bottom] + [h * i / 10 for i in range(1, 10)]
    if depths is not None:
        if not isinstance(depths, list):
            raise ValueError("depths_m must be a list or null")
        for depth in depths:
            finite("depths_m", depth)
            if depth > bottom:
                raise ValueError("depths_m extends below soft_bottom_m (no extrapolation)")
        base += list(depths)
    return sorted(set(float(d) for d in base))


def clay_crust_screen(profile: StiffOverSoftClay, diameter_m: float, preload_kn: float,
                      depths_m: list[float] | None = None) -> dict[str, Any]:
    """Peak, interface and curve for both factors; the lower peak governs."""
    profile.validate()
    finite("diameter_m", diameter_m, strict=True)
    finite("preload_kn", preload_kn, strict=True)
    area = math.pi / 4 * diameter_m * diameter_m
    grid = _grid(profile, depths_m)
    h = profile.crust_thickness_m
    strength = profile.su_crust_used_kpa
    punching_slope = 3 * strength / diameter_m
    methods: dict[str, Any] = {}
    for name, factor in FACTORS.items():
        if profile.soft_gradient_kpa_m > 0.0 and name != "punching_6.34":
            methods[name] = {"status": "not established", "general_shear_factor": factor,
                             "gap": GRADIENT_GAP}
            continue
        # The two linear branches can meet between samples (equation 6).
        lower, _ = net_pressure_kpa(profile, diameter_m, h, factor)
        crossing = h - (factor * strength - lower) / punching_slope
        depths = sorted(set(grid) | {crossing}) if 0 < crossing < h else grid
        curve = []
        for depth in depths:
            net, branch = net_pressure_kpa(profile, diameter_m, depth, factor)
            gross = net + profile.overburden_kpa(depth)
            curve.append({"tip_depth_m": depth, "pressure_kpa": gross,
                          "load_kn": gross * area, "branch": branch})
        crust = [p for p in curve if p["tip_depth_m"] <= h]
        peak = max(crust, key=lambda p: p["load_kn"])
        interface = crust[-1]
        # Allow a few rounding steps in the two pressure sums and area products.
        drop = peak["load_kn"] - interface["load_kn"]
        methods[name] = {
            "status": "executed", "general_shear_factor": factor,
            "peak_load_kn": peak["load_kn"], "peak_tip_depth_m": peak["tip_depth_m"],
            "interface_load_kn": interface["load_kn"],
            "capacity_drop": (punching_slope > profile.crust_weight_kn_m3
                              and drop > 8 * math.ulp(peak["load_kn"])),
            "curve": curve,
        }
    for name, gap in NOT_ESTABLISHED.items():
        methods[name] = {"status": "not established", "gap": gap}
    executed = {k: v for k, v in methods.items() if v["status"] == "executed"}
    governing = min(executed, key=lambda k: executed[k]["peak_load_kn"])
    peaks = [v["peak_load_kn"] for v in executed.values()]
    gov = executed[governing]
    warnings = []
    factor = profile.crust_cone_factor
    if factor is not None and not CONE_FACTOR_RANGE[0] <= factor <= CONE_FACTOR_RANGE[1]:
        warnings.append(f"crust cone factor {factor} is outside the stated range "
                        f"{CONE_FACTOR_RANGE[0]}-{CONE_FACTOR_RANGE[1]} (TO CONFIRM)")
    if profile.crust_thickness_m / diameter_m > 1.0:
        warnings.append("crust thicker than one spudcan diameter: outside thin-crust intent")
    return {
        "methods": methods, "governing_method": governing,
        "spread_ratio": max(peaks) / min(peaks),
        "peak_load_kn": gov["peak_load_kn"], "peak_tip_depth_m": gov["peak_tip_depth_m"],
        "preload_kn": preload_kn, "preload_to_peak_ratio": preload_kn / gov["peak_load_kn"],
        "punch_through_margin_kn": gov["peak_load_kn"] - preload_kn,
        "punch_through_flag": gov["capacity_drop"] and preload_kn >= gov["peak_load_kn"],
        "assumptions": {"crust_cone_factor": factor,
                        "su_crust_measured_kpa": profile.su_crust_kpa,
                        "su_crust_used_kpa": profile.su_crust_used_kpa,
                        "soft_gradient_kpa_m": profile.soft_gradient_kpa_m,
                        "depth_datum": "bearing plane, flat base"},
        "warnings": warnings,
    }


def stiff_over_soft_clay_screen(
    *, diameter_m: float, crust_thickness_m: float, su_crust_kpa: float,
    su_soft_kpa: float, soft_bottom_m: float, crust_weight_kn_m3: float,
    soft_weight_kn_m3: float, preload_kn: float, crust_cone_factor: float | None = None,
    depths_m: list[float] | None = None, soft_gradient_kpa_m: float = 0.0,
) -> dict[str, Any]:
    """MCP-ready screen over plain JSON numbers (SI units); see module docstring."""
    values = {"diameter_m": diameter_m, "crust_thickness_m": crust_thickness_m,
              "su_crust_kpa": su_crust_kpa, "su_soft_kpa": su_soft_kpa,
              "soft_bottom_m": soft_bottom_m, "crust_weight_kn_m3": crust_weight_kn_m3,
              "soft_weight_kn_m3": soft_weight_kn_m3, "preload_kn": preload_kn,
              "soft_gradient_kpa_m": soft_gradient_kpa_m}
    if crust_cone_factor is not None:
        values["crust_cone_factor"] = crust_cone_factor
    for name, value in values.items():
        if isinstance(value, bool) or not isinstance(value, (int, float)):
            raise ValueError(f"{name} must be a number")
    profile = StiffOverSoftClay(
        crust_thickness_m=float(crust_thickness_m), su_crust_kpa=float(su_crust_kpa),
        su_soft_kpa=float(su_soft_kpa), soft_bottom_m=float(soft_bottom_m),
        crust_weight_kn_m3=float(crust_weight_kn_m3),
        soft_weight_kn_m3=float(soft_weight_kn_m3),
        crust_cone_factor=None if crust_cone_factor is None else float(crust_cone_factor),
        soft_gradient_kpa_m=float(soft_gradient_kpa_m))
    screen = clay_crust_screen(profile, float(diameter_m), float(preload_kn), depths_m)
    result = {
        "tool": TOOL_NAME, **screen,
        "curve": screen["methods"][screen["governing_method"]]["curve"],
        "mitigation_note": MITIGATION_NOTE,
        "method": {"name": "cylindrical punching, 4*alpha = 3", "reference": WEAK_LAYER_PAPER,
                   "url": WEAK_LAYER_URL},
        "limits": list(LIMITS),
    }
    json.dumps(result, allow_nan=False)
    return result
