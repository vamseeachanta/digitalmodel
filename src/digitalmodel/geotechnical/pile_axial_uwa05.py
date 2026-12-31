# ABOUTME: Pile axial capacity in sand by the UWA-05 CPT-based method (Lehane, Schneider and Xu 2005) (#7316).
# ABOUTME: Shaft friction with dilation from a qc profile and base resistance at 0.1 D, beside the Unified method.
"""Driven pile axial capacity in siliceous sand from a CPT profile, UWA-05.

Primary source (named, not read here): Lehane, Schneider and Xu (2005),
"The UWA-05 method for prediction of axial capacity of driven piles in sand",
Proc. ISFOG, Perth, pp. 683-689. The equations are taken from an open
restatement: Gandina (2018), "CPT-based Axial Static Capacity Approaches to
Evaluate Pile Driveability in Sand", MSc thesis, Delft University of
Technology (repository.tudelft.nl), Table 2.1 (shaft, p. 13) and Table 2.2
(base, p. 15). Lehane et al. (2020), the Unified paper of
:mod:`digitalmodel.geotechnical.pile_axial_cpt`, corroborates the 2 D cut-off
(p. 471) and the base form qb0.1 = qc,avg (0.15 + 0.45 Are) (Eq. 9b, p. 470).
Equations, per unit of kPa and m:

* Are = 1 - FR (Di / D)^2, FR the soil filling ratio (IFR for the shaft,
  FFR for the base; one value is used for both here); Are = 1 closed-ended.
* tau_f = (ft/fc) (s'rc + ds'rd) tan delta_f; ft/fc = 1 in compression and
  0.75 in tension.
* s'rc = 0.03 qc Are^0.3 max(h / D, 2)^-0.5, h the height above the tip.
* ds'rd = 4 G dy / D with dy = 0.02 mm and G = 185 qc qc1N^-0.7,
  qc1N = (qc / pa) / (s'v / pa)^0.5, pa = 100 kPa; evaluated as
  G = 185 qc^0.3 (pa s'v)^0.35, the same value, and 0 at s'v = 0 or qc = 0.
* qb0.1 = (0.15 + 0.45 Are) qc,avg; Q_base = qb0.1 pi D^2 / 4, compression
  only.

Not established here: the Dutch averaging of qc that UWA-05 specifies for
qc,avg (the mean qc within 1.5 D of the tip is used, the rule the thesis
gives for UWA-05 as an SRD input); a default delta_f (the caller supplies the
constant-volume interface angle); separate IFR and FFR; and the ICP-05,
Fugro-05 and NGI-05 methods. The thesis prints a factor b (0.8 in tension)
inside the UWA-05 shaft equation as well as ft/fc; only ft/fc is applied
here, because b is defined there for ICP-05 and applying both would reduce
tension twice. Confirming this against the primary paper is not established.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, non_negative_values, positive

SOURCE = ("UWA-05, Lehane, Schneider and Xu (2005), as restated in Gandina (2018), TU Delft "
          "MSc thesis, Table 2.1 (shaft, p. 13) and Table 2.2 (base, p. 15)")
P_ATM_KPA = 100.0  # reference stress pa, Table 2.1 notes
RADIAL_DISPLACEMENT_M = 0.02e-3  # dy = 0.02 mm, Table 2.1 notes
SHAFT_GRID_LIMIT = ("shaft: trapezoid on the CPT nodes, L, a uniform 4000-step grid and the "
                    "depth where tau_f changes form; this reduces, not removes, the "
                    "dependence on how densely the CPT is sampled")
LIMITS = ("siliceous sand, driven piles; the method's own calibration range applies",
          "qc,avg is the mean qc within 1.5 D of the tip, not the Dutch average UWA-05 "
          "specifies",
          "one filling ratio is used for the shaft (IFR) and the base (FFR)",
          "tension: no base resistance; pile and plug weight not added",
          SHAFT_GRID_LIMIT)
_trapezoid = getattr(np, "trapezoid", None) or np.trapz  # NumPy 2 renamed trapz


@dataclass(frozen=True)
class Uwa05Capacity:
    """Static axial capacity of one pile, kN, with the values it was built from."""

    load_direction: str
    shaft_kn: float
    base_kn: float
    total_kn: float
    effective_area_ratio: float
    qc_avg_kpa: float
    delta_f_deg: float
    source: str = SOURCE
    limits: tuple[str, ...] = LIMITS


def uwa05_area_ratio(outer_diameter_m: float, inner_diameter_m: float,
                     filling_ratio: float | None) -> float:
    """Effective area ratio Are = 1 - FR (Di / D)^2; 1 for a closed-ended pile (Di = 0).

    Domain: D > 0; 0 <= Di < D; FR in [0, 1], required when Di > 0 (no default
    filling ratio is assumed).
    """
    diameter = positive("outer_diameter_m", outer_diameter_m)
    inner = in_range("inner_diameter_m", inner_diameter_m, 0.0, diameter, high_inclusive=False)
    if inner == 0.0:
        return 1.0
    if filling_ratio is None:
        raise ValueError("filling_ratio is required for an open-ended pile (Di > 0); "
                         "1 is fully coring, 0 fully plugged")
    ratio = in_range("filling_ratio", filling_ratio, 0.0, 1.0)
    return 1.0 - ratio * (inner / diameter) ** 2


def uwa05_shaft_friction_kpa(qc_kpa, sigma_v_kpa, height_above_tip_m, outer_diameter_m: float,
                             area_ratio: float, *, delta_f_deg: float,
                             tension: bool = False) -> np.ndarray:
    """Local ultimate shaft friction tau_f (kPa), UWA-05, at each point.

    Domain: qc, s'v and h finite and >= 0 (arrays of one shape); D > 0;
    Are in (0, 1]; 0 < delta_f < 90 deg; ``tension`` a bool.
    """
    qc = non_negative_values("qc_kpa", qc_kpa)
    sigma_v = non_negative_values("sigma_v_kpa", sigma_v_kpa)
    height = non_negative_values("height_above_tip_m", height_above_tip_m)
    diameter = positive("outer_diameter_m", outer_diameter_m)
    are = in_range("area_ratio", area_ratio, 0.0, 1.0, low_inclusive=False)
    delta = in_range("delta_f_deg", delta_f_deg, 0.0, 90.0, low_inclusive=False,
                     high_inclusive=False)
    if not isinstance(tension, (bool, np.bool_)):
        raise TypeError(f"tension must be a bool, got {tension!r}")
    if not qc.shape == sigma_v.shape == height.shape:
        raise ValueError("qc_kpa, sigma_v_kpa and height_above_tip_m must have one shape")
    sigma_rc = 0.03 * qc * are ** 0.3 * np.maximum(height / diameter, 2.0) ** -0.5
    shear_modulus = 185.0 * qc ** 0.3 * (P_ATM_KPA * sigma_v) ** 0.35
    dilation = 4.0 * shear_modulus * RADIAL_DISPLACEMENT_M / diameter
    ratio = 0.75 if tension else 1.0
    return ratio * (sigma_rc + dilation) * math.tan(math.radians(delta))


SHAFT_GRID_INTERVALS = 4000  # uniform sub-intervals over 0..L, added to the CPT nodes


def _shaft_grid(depth: np.ndarray, length: float, kinks: tuple[float, ...]) -> np.ndarray:
    """Depths (m) for the shaft trapezoid: the CPT nodes above L, L itself, a uniform
    grid of :data:`SHAFT_GRID_INTERVALS` steps, and the depths where tau_f changes form.

    The CPT nodes alone are not enough: with a sparse profile tau_f can vanish at every
    node (s'v = 0 at the mudline, the taper at the tip) while the interpolated profile
    between them carries load (review r5060380318, #7316).
    """
    nodes = [depth[depth < length], [length], np.linspace(0.0, length, SHAFT_GRID_INTERVALS + 1),
             [z for z in kinks if 0.0 < z < length]]
    return np.unique(np.concatenate(nodes))


def _mean_qc(depth: np.ndarray, qc: np.ndarray, top: float, bottom: float) -> float:
    inside = (depth > top) & (depth < bottom)
    z = np.concatenate(([top], depth[inside], [bottom]))
    q = np.interp(z, depth, qc)
    return float(_trapezoid(q, z) / (bottom - top))


def uwa05_axial_capacity(depth_m, qc_kpa, sigma_v_kpa, *, outer_diameter_m: float,
                         inner_diameter_m: float, penetration_m: float, delta_f_deg: float,
                         filling_ratio: float | None = None,
                         load_direction: str = "compression") -> Uwa05Capacity:
    """Static axial capacity (kN) of a driven pile from a CPT profile, UWA-05.

    Domain: depth (m below the mudline) finite, strictly increasing, first
    point 0, last point at or below L + 1.5 D; qc and s'v (kPa) finite, >= 0,
    one per depth; D > 0; 0 <= Di < D (0 closed-ended); L > 0;
    0 < delta_f < 90 deg; ``filling_ratio`` as in :func:`uwa05_area_ratio`;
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
    length = positive("penetration_m", penetration_m)
    are = uwa05_area_ratio(diameter, inner_diameter_m, filling_ratio)
    bottom = length + 1.5 * diameter
    if depth[-1] < bottom and not math.isclose(depth[-1], bottom, rel_tol=1e-9):
        raise ValueError(f"CPT ends at {depth[-1]:g} m, above L + 1.5 D = {bottom:g} m")
    bottom = min(bottom, float(depth[-1]))

    tension = load_direction == "tension"
    shaft_z = _shaft_grid(depth, length, (length - 2.0 * diameter,))
    tau = uwa05_shaft_friction_kpa(np.interp(shaft_z, depth, qc),
                                   np.interp(shaft_z, depth, sigma_v), length - shaft_z,
                                   diameter, are, delta_f_deg=delta_f_deg, tension=tension)
    shaft = math.pi * diameter * float(_trapezoid(tau, shaft_z))
    qc_avg = _mean_qc(depth, qc, max(0.0, length - 1.5 * diameter), bottom)
    base = 0.0 if tension else (0.15 + 0.45 * are) * qc_avg * math.pi * diameter ** 2 / 4.0
    return Uwa05Capacity(load_direction, shaft, base, shaft + base, are, qc_avg,
                         float(delta_f_deg))
