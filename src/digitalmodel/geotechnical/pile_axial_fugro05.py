# ABOUTME: Pile axial capacity in sand by the Fugro-05 CPT-based method, beside UWA-05 (#7316).
# ABOUTME: Shaft friction (Eqs. 6-8) and base resistance at 0.1 D (Eq. 13) from a qc profile.
"""Driven pile axial capacity in siliceous sand from a CPT profile, Fugro-05.

Primary source (named, not read here): Kolk, Baaijens and Senders (2005),
"Design criteria for pipe piles in silica sands", Proc. ISFOG, Perth. The
equations are taken from an open restatement: Prendergast, Gandina and Gavin
(2020), "Factors Influencing the Prediction of Pile Driveability Using
CPT-Based Approaches", Energies 13(12), 3128, doi:10.3390/en13123128,
Sec. 2.3.1, Eqs. 6-8 (shaft) and Sec. 2.3.2, Eq. 13 (base). Per unit of kPa
and m, with h the height above the tip:

* R* = (R^2 - Ri^2)^0.5, R and Ri the outer and inner radii (Eq. 4 notes).
* Compression, h / R* >= 4: tau_f = 0.08 qc (s'v / pref)^0.05 (h / R*)^-0.9 (Eq. 6).
* Compression, h / R* < 4: tau_f = 0.08 qc (s'v / pref)^0.05 4^-0.9 (h / 4R*) (Eq. 7).
* Tension: tau_f = 0.045 qc (s'v / pref)^0.15 max(h / R*, 4)^-0.85 (Eq. 8).
* qb0.1 = 8.5 qc,avg (pref / qc,avg)^0.5 Ar^0.25, Ar = 1 - (Di / D)^2 the
  area ratio (Eq. 10 notes); Q_base = qb0.1 pi D^2 / 4, compression only.

Not established here: the value of pref, which the paper does not state;
100 kPa, the reference stress pa that Gandina (2018) gives for UWA-05
(:mod:`digitalmodel.geotechnical.pile_axial_uwa05`), is the default and the
caller may change it. Also not established: the qc averaging rule Fugro-05
specifies for qc,avg (the mean qc within 1.5 D of the tip is used, as for the
UWA-05 module); a plugged-base variant, which the paper runs as an extreme
case without giving its expression; and ICP-05 and NGI-05.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import (
    finite_values, in_range, non_negative, non_negative_values, positive)
from digitalmodel.geotechnical.pile_axial_uwa05 import (
    SHAFT_GRID_LIMIT, _mean_qc, _shaft_grid, _trapezoid)

SOURCE = ("Fugro-05, Kolk, Baaijens and Senders (2005), as restated in Prendergast, Gandina "
          "and Gavin (2020), Energies 13, 3128, Sec. 2.3, Eqs. 6-8 (shaft) and 13 (base)")
P_REF_KPA = 100.0  # not stated in the Energies paper; pa of Gandina (2018) Table 2.1 notes
LIMITS = ("siliceous sand, driven piles; the method's own calibration range applies",
          "pref is not stated in the restating paper; 100 kPa is assumed unless supplied",
          "qc,avg is the mean qc within 1.5 D of the tip, not an averaging rule from the "
          "method",
          "base on the unplugged area ratio Ar = 1 - (Di/D)^2; no plugged variant",
          "tension: no base resistance; pile and plug weight not added",
          SHAFT_GRID_LIMIT)


@dataclass(frozen=True)
class Fugro05Capacity:
    """Static axial capacity of one pile, kN, with the values it was built from."""

    load_direction: str
    shaft_kn: float
    base_kn: float
    total_kn: float
    area_ratio: float
    equivalent_radius_m: float
    qc_avg_kpa: float
    reference_stress_kpa: float
    source: str = SOURCE
    limits: tuple[str, ...] = LIMITS


def _diameters(outer_diameter_m: float, inner_diameter_m: float) -> tuple[float, float]:
    diameter = positive("outer_diameter_m", outer_diameter_m)
    inner = in_range("inner_diameter_m", inner_diameter_m, 0.0, diameter, high_inclusive=False)
    return diameter, inner


def fugro05_equivalent_radius_m(outer_diameter_m: float, inner_diameter_m: float) -> float:
    """R* = (R^2 - Ri^2)^0.5 (m). Domain: D > 0; 0 <= Di < D (0 closed-ended)."""
    diameter, inner = _diameters(outer_diameter_m, inner_diameter_m)
    return math.sqrt((diameter / 2.0) ** 2 - (inner / 2.0) ** 2)


def fugro05_shaft_friction_kpa(qc_kpa, sigma_v_kpa, height_above_tip_m, outer_diameter_m: float,
                               inner_diameter_m: float, *, tension: bool = False,
                               reference_stress_kpa: float = P_REF_KPA) -> np.ndarray:
    """Local ultimate shaft friction tau_f (kPa), Fugro-05, at each point (Eqs. 6-8).

    Domain: qc, s'v and h finite and >= 0 (arrays of one shape); D > 0;
    0 <= Di < D; ``tension`` a bool; pref > 0.
    """
    qc = non_negative_values("qc_kpa", qc_kpa)
    sigma_v = non_negative_values("sigma_v_kpa", sigma_v_kpa)
    height = non_negative_values("height_above_tip_m", height_above_tip_m)
    radius = fugro05_equivalent_radius_m(outer_diameter_m, inner_diameter_m)
    p_ref = positive("reference_stress_kpa", reference_stress_kpa)
    if not isinstance(tension, (bool, np.bool_)):
        raise TypeError(f"tension must be a bool, got {tension!r}")
    if not qc.shape == sigma_v.shape == height.shape:
        raise ValueError("qc_kpa, sigma_v_kpa and height_above_tip_m must have one shape")
    h_r = height / radius
    stress = sigma_v / p_ref
    if tension:
        return 0.045 * qc * stress ** 0.15 * np.maximum(h_r, 4.0) ** -0.85
    shape = np.where(h_r >= 4.0, np.maximum(h_r, 4.0) ** -0.9, 4.0 ** -0.9 * h_r / 4.0)
    return 0.08 * qc * stress ** 0.05 * shape


def fugro05_base_resistance_kpa(qc_avg_kpa: float, area_ratio: float, *,
                                reference_stress_kpa: float = P_REF_KPA) -> float:
    """Unit base resistance qb0.1 (kPa) at 0.1 D, Fugro-05 (Eq. 13).

    Domain: qc,avg finite and >= 0; Ar in (0, 1]; pref > 0.
    """
    qc_avg = non_negative("qc_avg_kpa", qc_avg_kpa)
    are = in_range("area_ratio", area_ratio, 0.0, 1.0, low_inclusive=False)
    p_ref = positive("reference_stress_kpa", reference_stress_kpa)
    return 8.5 * math.sqrt(p_ref * qc_avg) * are ** 0.25


def fugro05_axial_capacity(depth_m, qc_kpa, sigma_v_kpa, *, outer_diameter_m: float,
                           inner_diameter_m: float, penetration_m: float,
                           load_direction: str = "compression",
                           reference_stress_kpa: float = P_REF_KPA) -> Fugro05Capacity:
    """Static axial capacity (kN) of a driven pile from a CPT profile, Fugro-05.

    Domain: depth (m below the mudline) finite, strictly increasing, first
    point 0, last point at or below L + 1.5 D; qc and s'v (kPa) finite, >= 0,
    one per depth; D > 0; 0 <= Di < D (0 closed-ended); L > 0;
    ``load_direction`` "compression" or "tension"; pref > 0.
    """
    if not isinstance(load_direction, str) or load_direction not in ("compression", "tension"):
        raise ValueError(f"load_direction must be 'compression' or 'tension', not {load_direction!r}")
    depth = finite_values("depth_m", depth_m)
    qc = non_negative_values("qc_kpa", qc_kpa)
    sigma_v = non_negative_values("sigma_v_kpa", sigma_v_kpa)
    if depth.ndim != 1 or depth.size < 2 or qc.shape != depth.shape or sigma_v.shape != depth.shape:
        raise ValueError("depth_m, qc_kpa and sigma_v_kpa must be 1-D with one value per depth")
    if np.any(np.diff(depth) <= 0) or depth[0] != 0.0:
        raise ValueError("depth_m must start at 0 (the mudline) and strictly increase")
    diameter, inner = _diameters(outer_diameter_m, inner_diameter_m)
    length = positive("penetration_m", penetration_m)
    p_ref = positive("reference_stress_kpa", reference_stress_kpa)
    bottom = length + 1.5 * diameter
    if depth[-1] < bottom and not math.isclose(depth[-1], bottom, rel_tol=1e-9):
        raise ValueError(f"CPT ends at {depth[-1]:g} m, above L + 1.5 D = {bottom:g} m")
    bottom = min(bottom, float(depth[-1]))

    tension = load_direction == "tension"
    radius = fugro05_equivalent_radius_m(diameter, inner)
    shaft_z = _shaft_grid(depth, length, (length - 4.0 * radius,))
    tau = fugro05_shaft_friction_kpa(np.interp(shaft_z, depth, qc),
                                     np.interp(shaft_z, depth, sigma_v), length - shaft_z,
                                     diameter, inner, tension=tension,
                                     reference_stress_kpa=p_ref)
    shaft = math.pi * diameter * float(_trapezoid(tau, shaft_z))
    are = 1.0 - (inner / diameter) ** 2
    qc_avg = _mean_qc(depth, qc, max(0.0, length - 1.5 * diameter), bottom)
    base = 0.0 if tension else (fugro05_base_resistance_kpa(qc_avg, are,
                                                            reference_stress_kpa=p_ref)
                                * math.pi * diameter ** 2 / 4.0)
    return Fugro05Capacity(load_direction, shaft, base, shaft + base, are, radius, qc_avg,
                           p_ref)
