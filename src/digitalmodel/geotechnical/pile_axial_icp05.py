# ABOUTME: Pile axial capacity in sand by the ICP-05 CPT-based method, beside UWA-05 and Fugro-05 (#7316).
# ABOUTME: Shaft friction with friction fatigue on h/R*, the plug criterion and base resistance at 0.1 D.
"""Driven pile axial capacity in siliceous sand from a CPT profile, ICP-05.

Primary source (named, not read here): Jardine, Chow, Overy and Standing
(2005), "ICP design methods for driven piles in sands and clays", Thomas
Telford. The equations are taken from an open restatement: Gandina (2018),
"CPT-based Axial Static Capacity Approaches to Evaluate Pile Driveability in
Sand", MSc thesis, Delft University of Technology (repository.tudelft.nl),
Table 2.1 (shaft, p. 13) and Table 2.2 (base, p. 15). Prendergast, Gandina
and Gavin (2020), Energies 13, 3128, Sec. 2.3.1 Eq. 4 and Sec. 2.3.2
Eqs. 9-11, prints the same shaft and base expressions. Per unit of kPa and m:

* tau_f = a (0.029 b qc (s'v / pref)^0.13 max(h / R*, 8)^-0.38 + ds'rd) tan delta_f;
  a = 0.9 for open-ended piles in tension, else 1; b = 0.8 in tension, else 1.
* R* = (R^2 - Ri^2)^0.5, as in :mod:`digitalmodel.geotechnical.pile_axial_fugro05`.
* ds'rd = (4 G0 / D) dy, dy = 0.02 mm, G0 = 185 qc qc1N^-0.7,
  qc1N = (qc / pref) / (s'v / pref)^0.5, pref = 100 kPa (Table 2.1 notes).
* Closed-ended: qb0.1 / qc,avg = max(1 - 0.5 log(D / D_CPT), 0.3), D_CPT = 0.036 m.
* Open-ended: unplugged if Di >= 2.0 (Dr - 0.3) or Di >= 0.083 (qc,avg / pref) D_CPT,
  then qb0.1 / qc,avg = Ar = 1 - (Di / D)^2; else plugged,
  qb0.1 / qc,avg = max(0.5 - 0.25 log(D / D_CPT), 0.15, Ar).
* qc,avg is the mean qc within 1.5 D of the tip (Table 2.2 notes).

Assumptions recorded, not established from the primary text: ``log`` is
read as log10; both restatements print "delta s'v0" inside the s'rc term,
and s'v (the in-situ effective vertical stress) is used; the Table 2.1 notes
give one ds'rd definition, the UWA-05 form, for the table as a whole, and it
is applied to ICP-05 here (the primary ICP-05 shear-modulus expression is
not read); Dr (relative density) is supplied by the caller, because the
printed Dr expression in the Table 2.2 notes cannot be read unambiguously.
Not established here: NGI-05, and the non-circular base value 0.7.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import (
    finite_values, in_range, non_negative, non_negative_values, positive)
from digitalmodel.geotechnical.pile_axial_fugro05 import fugro05_equivalent_radius_m
from digitalmodel.geotechnical.pile_axial_uwa05 import _mean_qc, _shaft_grid, _trapezoid

SOURCE = ("ICP-05, Jardine et al. (2005), as restated in Gandina (2018), TU Delft MSc thesis, "
          "Table 2.1 (shaft, p. 13) and Table 2.2 (base, p. 15)")
P_REF_KPA = 100.0  # pref, Table 2.1 notes
D_CPT_M = 0.036  # cone diameter, Table 2.2 notes
RADIAL_DISPLACEMENT_M = 0.02e-3  # dy = 0.02 mm, Table 2.1 notes
LIMITS = ("siliceous sand, driven piles; the method's own calibration range applies",
          "log in the base expressions read as log10",
          "ds'rd from the Table 2.1 notes (UWA-05 form); primary ICP-05 G expression not read",
          "relative density Dr for the plug test is a caller input",
          "tension: no base resistance; pile and plug weight not added")


@dataclass(frozen=True)
class Icp05Capacity:
    """Static axial capacity of one pile, kN, with the values it was built from."""

    load_direction: str
    shaft_kn: float
    base_kn: float
    total_kn: float
    plugged: bool | None  # None for a closed-ended pile
    equivalent_radius_m: float
    qc_avg_kpa: float
    delta_f_deg: float
    source: str = SOURCE
    limits: tuple[str, ...] = LIMITS


def icp05_shaft_friction_kpa(qc_kpa, sigma_v_kpa, height_above_tip_m, outer_diameter_m: float,
                             inner_diameter_m: float, *, delta_f_deg: float,
                             tension: bool = False) -> np.ndarray:
    """Local ultimate shaft friction tau_f (kPa), ICP-05, at each point (Table 2.1).

    Domain: qc, s'v and h finite and >= 0 (arrays of one shape); D > 0;
    0 <= Di < D (0 closed-ended); 0 < delta_f < 90 deg; ``tension`` a bool.
    """
    qc = non_negative_values("qc_kpa", qc_kpa)
    sigma_v = non_negative_values("sigma_v_kpa", sigma_v_kpa)
    height = non_negative_values("height_above_tip_m", height_above_tip_m)
    radius = fugro05_equivalent_radius_m(outer_diameter_m, inner_diameter_m)
    diameter = float(outer_diameter_m)
    delta = in_range("delta_f_deg", delta_f_deg, 0.0, 90.0, low_inclusive=False,
                     high_inclusive=False)
    if not isinstance(tension, (bool, np.bool_)):
        raise TypeError(f"tension must be a bool, got {tension!r}")
    if not qc.shape == sigma_v.shape == height.shape:
        raise ValueError("qc_kpa, sigma_v_kpa and height_above_tip_m must have one shape")
    a = 0.9 if (tension and inner_diameter_m > 0.0) else 1.0
    b = 0.8 if tension else 1.0
    sigma_rc = (0.029 * b * qc * (sigma_v / P_REF_KPA) ** 0.13
                * np.maximum(height / radius, 8.0) ** -0.38)
    # G0 = 185 qc qc1N^-0.7 = 185 qc^0.3 (pref s'v)^0.35; 0 at s'v = 0 or qc = 0
    shear_modulus = 185.0 * qc ** 0.3 * (P_REF_KPA * sigma_v) ** 0.35
    dilation = 4.0 * shear_modulus * RADIAL_DISPLACEMENT_M / diameter
    return a * (sigma_rc + dilation) * math.tan(math.radians(delta))


def icp05_is_plugged(inner_diameter_m: float, relative_density: float,
                     qc_avg_kpa: float) -> bool:
    """ICP-05 plug test for an open-ended pile (Table 2.2): False if unplugged.

    Unplugged if Di >= 2.0 (Dr - 0.3) or Di >= 0.083 (qc,avg / pref) D_CPT;
    equality is unplugged (Prendergast et al. 2020, Eq. 10). Each threshold
    is a float product that can round above its exact value (2.0 * (0.4 - 0.3)
    is 0.20000000000000007), so Di within 1e-9 (relative) or 1e-12 m of a
    threshold counts as equal to it.
    Domain: Di finite and > 0 (m); Dr finite in [0, 1]; qc,avg finite and
    >= 0 (kPa); each a real scalar (Python or NumPy), checked by
    :mod:`digitalmodel.common.validate`.
    """
    inner = positive("inner_diameter_m", inner_diameter_m)
    dr = in_range("relative_density", relative_density, 0.0, 1.0)
    qc_avg = non_negative("qc_avg_kpa", qc_avg_kpa)
    thresholds = (2.0 * (dr - 0.3), 0.083 * qc_avg / P_REF_KPA * D_CPT_M)
    return not any(_at_or_above(inner, limit) for limit in thresholds)


def _at_or_above(value: float, limit: float) -> bool:
    """value >= limit, with rounding-level differences read as equality."""
    return value >= limit or math.isclose(value, limit, rel_tol=1e-9, abs_tol=1e-12)


def icp05_base_resistance_kpa(qc_avg_kpa: float, outer_diameter_m: float,
                              inner_diameter_m: float, *,
                              relative_density: float | None = None) -> float:
    """Unit base resistance qb0.1 (kPa), ICP-05 (Table 2.2).

    Domain: qc,avg finite and >= 0; D > 0; 0 <= Di < D (0 closed-ended);
    Dr None or finite in [0, 1], required when Di > 0; each a real scalar,
    checked by :mod:`digitalmodel.common.validate`.
    """
    qc_avg = non_negative("qc_avg_kpa", qc_avg_kpa)
    diameter = positive("outer_diameter_m", outer_diameter_m)
    inner = in_range("inner_diameter_m", inner_diameter_m, 0.0, diameter, high_inclusive=False)
    if relative_density is not None:
        relative_density = in_range("relative_density", relative_density, 0.0, 1.0)
    scale = math.log10(diameter / D_CPT_M)
    if inner == 0.0:
        return qc_avg * max(1.0 - 0.5 * scale, 0.3)
    if relative_density is None:
        raise ValueError("relative_density is required for an open-ended pile (Di > 0), "
                         "for the ICP-05 plug test")
    area_ratio = 1.0 - (inner / diameter) ** 2
    if not icp05_is_plugged(inner, relative_density, qc_avg):
        return qc_avg * area_ratio
    return qc_avg * max(0.5 - 0.25 * scale, 0.15, area_ratio)


def icp05_axial_capacity(depth_m, qc_kpa, sigma_v_kpa, *, outer_diameter_m: float,
                         inner_diameter_m: float, penetration_m: float, delta_f_deg: float,
                         relative_density: float | None = None,
                         load_direction: str = "compression") -> Icp05Capacity:
    """Static axial capacity (kN) of a driven pile from a CPT profile, ICP-05.

    Domain: depth (m below the mudline) finite, strictly increasing, first
    point 0, last point at or below L + 1.5 D; qc and s'v (kPa) finite, >= 0,
    one per depth; D > 0; 0 <= Di < D (0 closed-ended); L > 0;
    0 < delta_f < 90 deg; Dr in [0, 1], required when Di > 0;
    ``load_direction`` "compression" or "tension".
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
    diameter = positive("outer_diameter_m", outer_diameter_m)
    inner = in_range("inner_diameter_m", inner_diameter_m, 0.0, diameter, high_inclusive=False)
    length = positive("penetration_m", penetration_m)
    if inner > 0.0 and relative_density is None:
        raise ValueError("relative_density is required for an open-ended pile (Di > 0), "
                         "for the ICP-05 plug test")
    bottom = length + 1.5 * diameter
    if depth[-1] < bottom and not math.isclose(depth[-1], bottom, rel_tol=1e-9):
        raise ValueError(f"CPT ends at {depth[-1]:g} m, above L + 1.5 D = {bottom:g} m")
    bottom = min(bottom, float(depth[-1]))

    tension = load_direction == "tension"
    radius = fugro05_equivalent_radius_m(diameter, inner)
    shaft_z = _shaft_grid(depth, length, (length - 8.0 * radius,))
    tau = icp05_shaft_friction_kpa(np.interp(shaft_z, depth, qc),
                                   np.interp(shaft_z, depth, sigma_v), length - shaft_z,
                                   diameter, inner, delta_f_deg=delta_f_deg, tension=tension)
    shaft = math.pi * diameter * float(_trapezoid(tau, shaft_z))
    qc_avg = _mean_qc(depth, qc, max(0.0, length - 1.5 * diameter), bottom)
    plugged = None if inner == 0.0 else icp05_is_plugged(inner, relative_density, qc_avg)
    base = 0.0 if tension else (icp05_base_resistance_kpa(qc_avg, diameter, inner,
                                                          relative_density=relative_density)
                                * math.pi * diameter ** 2 / 4.0)
    return Icp05Capacity(load_direction, shaft, base, shaft + base, plugged, radius, qc_avg,
                         float(delta_f_deg))
