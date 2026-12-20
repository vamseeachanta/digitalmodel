"""Top-tensioned riser (TTR) static screen, first slice (#3947).

Covers one uniform outer casing on a TLP or spar with optional inner strings
(inner casing, tubing) that add weight but no bending stiffness:

* submerged weight per metre by Archimedes' principle: steel and contents in
  air minus the seawater displaced by the outer diameter; all non-steel area
  inside the outer casing holds one contents density;
* effective tension ``T(z) = T_base + w_s z`` with ``z`` from the wellhead,
  and tension factor ``TF = T_top / (w_s L)``;
* lateral response from
  :func:`digitalmodel.drilling_riser.riser_response.solve_static_response`
  with pinned ends and the effective tension varying linearly from ``T_base``
  at the wellhead to ``T_top`` (#4860). ``screening_tension_n`` keeps the base
  tension, the lowest tension in the string;
* geometric stroke component ``sqrt(L^2 + X^2) - L``, evaluated as
  ``X^2 / (hypot(L, X) + L)`` to avoid cancellation.

API STD 2RD is the method basis. The minimum tension factor and the stroke
capacity are caller inputs; this module holds no engineering default.
SI units throughout.
"""
from __future__ import annotations

import math
from collections.abc import Sequence
from dataclasses import dataclass

import numpy as np

from digitalmodel.drilling_riser.riser_response import RiserResponse, solve_static_response
from digitalmodel.common.limits import within_limit

#: Standard acceleration of gravity [m/s^2], 3rd CGPM (1901).
STANDARD_GRAVITY = 9.80665

NOT_ESTABLISHED = (
    "Elastic stretch change under offset is not established; total stroke demand is not reported.",
    "Clamped stress joint at the wellhead is not established; both ends are pinned.",
    "Pressure end-cap and hoop stress and von Mises utilisation are not established.",
    "Dynamic tensioner response is not established.",
    "Keel-joint contact is not established.",
    "VIV and fatigue are not established.",
)


@dataclass(frozen=True)
class TTRScreenResult:
    """Static screen result (SI units)."""

    submerged_weight_n_per_m: float
    total_submerged_weight_n: float
    top_tension_n: float
    base_tension_n: float
    tension_factor: float
    minimum_tension_factor: float
    screening_tension_n: float
    effective_tension_n: np.ndarray
    response: RiserResponse
    geometric_stroke_m: float
    stroke_capacity_m: float
    not_established: tuple[str, ...] = NOT_ESTABLISHED

    @property
    def tension_factor_within_criterion(self) -> bool:
        return within_limit(self.minimum_tension_factor, self.tension_factor)

    @property
    def base_tension_positive(self) -> bool:
        return self.base_tension_n > 0.0

    @property
    def geometric_stroke_ratio(self) -> float:
        """Geometric stroke component over stroke capacity (not total demand)."""
        return self.geometric_stroke_m / self.stroke_capacity_m


def _annulus_area(od_m: float, wall_m: float) -> float:
    if od_m <= 0 or wall_m <= 0 or 2.0 * wall_m >= od_m:
        raise ValueError(f"wall thickness {wall_m} m must be positive and below half of OD {od_m} m")
    return math.pi / 4.0 * (od_m**2 - (od_m - 2.0 * wall_m) ** 2)


def submerged_weight_n_per_m(
    *,
    outer_diameter_m: float,
    wall_thickness_m: float,
    inner_strings: Sequence[tuple[float, float]],
    steel_density_kg_m3: float,
    contents_density_kg_m3: float,
    seawater_density_kg_m3: float,
) -> float:
    """Submerged weight per metre [N/m]; ``inner_strings`` holds (OD, wall) in m."""
    bore_d = outer_diameter_m - 2.0 * wall_thickness_m
    outer_steel = _annulus_area(outer_diameter_m, wall_thickness_m)
    inner_steel = 0.0
    for od, wall in inner_strings:
        if od >= bore_d:
            raise ValueError(f"inner string OD {od} m does not fit the {bore_d} m bore")
        inner_steel += _annulus_area(od, wall)
    contents = math.pi / 4.0 * bore_d**2 - inner_steel
    displaced = math.pi / 4.0 * outer_diameter_m**2
    mass = steel_density_kg_m3 * (outer_steel + inner_steel) + contents_density_kg_m3 * contents
    return STANDARD_GRAVITY * (mass - seawater_density_kg_m3 * displaced)


def screen_ttr(
    *,
    length_m: float,
    outer_diameter_m: float,
    wall_thickness_m: float,
    inner_strings: Sequence[tuple[float, float]],
    steel_density_kg_m3: float,
    youngs_modulus_pa: float,
    contents_density_kg_m3: float,
    seawater_density_kg_m3: float,
    top_offset_m: float,
    current_load_n_per_m: float,
    minimum_tension_factor: float,
    stroke_capacity_m: float,
    top_tension_n: float | None = None,
    tension_factor: float | None = None,
    n_nodes: int = 201,
) -> TTRScreenResult:
    """Screen one TTR; give exactly one of ``top_tension_n`` or ``tension_factor``."""
    if (top_tension_n is None) == (tension_factor is None):
        raise ValueError("give exactly one of top_tension_n or tension_factor")
    if length_m <= 0 or stroke_capacity_m <= 0:
        raise ValueError("length_m and stroke_capacity_m must be positive")
    w_s = submerged_weight_n_per_m(
        outer_diameter_m=outer_diameter_m, wall_thickness_m=wall_thickness_m,
        inner_strings=inner_strings, steel_density_kg_m3=steel_density_kg_m3,
        contents_density_kg_m3=contents_density_kg_m3,
        seawater_density_kg_m3=seawater_density_kg_m3)
    if w_s <= 0:
        raise ValueError(f"submerged weight {w_s:.3f} N/m is not positive; tension factor undefined")
    total = w_s * length_m
    t_top = float(top_tension_n) if top_tension_n is not None else float(tension_factor) * total
    t_base = t_top - total
    if t_base <= 0:
        raise ValueError(f"base effective tension {t_base:.1f} N is not positive")
    bore_d = outer_diameter_m - 2.0 * wall_thickness_m
    ei = youngs_modulus_pa * math.pi / 64.0 * (outer_diameter_m**4 - bore_d**4)
    response = solve_static_response(
        length_m=length_m, top_offset_m=top_offset_m, tension_n=t_top, ei_nm2=ei,
        current_load_n_per_m=current_load_n_per_m, n_nodes=n_nodes,
        bottom_tension_n=t_base)
    x = float(top_offset_m)
    return TTRScreenResult(
        submerged_weight_n_per_m=w_s,
        total_submerged_weight_n=total,
        top_tension_n=t_top,
        base_tension_n=t_base,
        tension_factor=t_top / total,
        minimum_tension_factor=float(minimum_tension_factor),
        screening_tension_n=t_base,
        effective_tension_n=t_base + w_s * response.z_m,
        response=response,
        geometric_stroke_m=x * x / (math.hypot(length_m, x) + length_m),
        stroke_capacity_m=float(stroke_capacity_m),
    )
