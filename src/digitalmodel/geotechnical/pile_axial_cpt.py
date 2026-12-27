# ABOUTME: Pile axial capacity in sand by the Unified CPT-based method (Lehane et al. 2020) (#7316).
# ABOUTME: Shaft friction from a qc profile (Table 4) and base resistance at 0.1 D (Table 5).
"""Driven pile axial capacity in siliceous sand from a CPT profile, Unified method.

Source: Lehane et al., "A New 'Unified' CPT-Based Axial Pile Capacity Design
Method for Driven Piles in Sand", Proc. 4th Int. Symp. Frontiers in Offshore
Geotechnics (2020), pp. 462-477, Table 4 (shaft) and Table 5 (base); database
source S06 in ``data/geotechnical/geotech_database.yaml``. Equations, per unit
of kPa and m:

* PLR = tanh[0.3 (Di / dCPT)^0.5], dCPT = 35.7 mm; Are = 1 - PLR (Di / D)^2,
  and Are = 1 for a closed-ended pile (Di = 0).
* tau_f = (ft/fc) (s_rc + ds_rd) tan 29 deg; ft/fc = 1.0 in compression and
  0.75 in tension.
* s_rc = (qc / 44) Are^0.3 max(1, h / D)^-0.4, h the height above the tip.
* ds_rd = (qc / 10) (qc / s_v)^-0.33 (dCPT / D), evaluated here as
  0.1 qc^0.67 s_v^0.33 dCPT / D (the same value, and 0 at s_v = 0).
* q_b0.1 = (0.12 + 0.38 Are) qp, with qp the average qc within 1.5 D above
  and below the tip (the paper's rule for relatively homogeneous sand);
  Q_base = q_b0.1 pi D^2 / 4, compression only.
* ``qp_method="filtered"`` takes qp as the qc profile filtered at the tip by
  the Boulanger and DeJong (2018) model. The filter diameter is D sqrt(Are)
  (Lehane et al. 2020: the "imaginary cone" rule on p. 470 and Deq = D Are^0.5
  in Table 5, p. 475; Bittar 2022, Sec. 4.3.2, Eq. 4 is not rechecked).
  The base area still uses D.

The shaft trapezoids use CPT depths, 4000 equal intervals and the break at
L - D, with qc and s_v interpolated linearly. The paper limits the method to clean
siliceous sand, conventionally driven piles and a set-up of about 2 weeks; it
holds no data for D > 3 m. Not established here: the filter parameters of
Bittar et al. (2020) for qp (the Boulanger and DeJong baseline set is used),
measured filling ratios in place of the PLR expression, and the ICP-05, UWA-05,
Fugro-05 and NGI-05 methods.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, non_negative_values, positive
from digitalmodel.geotechnical.pile_axial_uwa05 import _shaft_grid

SOURCE = ("Lehane et al. (2020), Unified CPT-based method, Proc. 4th ISFOG pp. 462-477, "
          "Table 4 (shaft) and Table 5 (base)")
D_CPT_M = 0.0357  # standard cone diameter, Table 4
DELTA_F_DEG = 29.0  # constant-volume interface friction angle, Table 4
LIMITS = ("clean siliceous sand, driven piles, set-up of about 2 weeks; no data for D > 3 m",
          "qp is the mean qc within 1.5 D of the tip; filtered qp for layered sand not established",
          "tension: no base resistance; pile and plug weight not added")
FILTERED_LIMIT = ("qp uses the Boulanger and DeJong (2018) tip filter with d = D sqrt(Are) and "
                  "their baseline parameters; the parameters of Bittar et al. (2020) are not "
                  "established")
BD_SOURCE = ("Boulanger and DeJong (2018), Inverse filtering procedure to correct cone penetration "
             "data for thin-layer and transition effects, Proc. CPT'18, pp. 25-44, Eqs. (3)-(8)")
_trapezoid = getattr(np, "trapezoid", None) or np.trapz  # NumPy 2 renamed trapz


@dataclass(frozen=True)
class UnifiedCptCapacity:
    """Static axial capacity of one pile, kN, with the values it was built from."""

    load_direction: str
    shaft_kn: float
    base_kn: float
    total_kn: float
    plug_length_ratio: float
    effective_area_ratio: float
    qp_kpa: float
    source: str = SOURCE
    limits: tuple[str, ...] = LIMITS


def effective_area_ratio(outer_diameter_m: float, inner_diameter_m: float,
                         plug_length_ratio: float | None = None) -> tuple[float, float]:
    """Return (PLR, Are). Di = 0 is closed-ended: PLR is reported as 0 and Are = 1.

    Domain: D > 0; 0 <= Di < D; a given PLR in [0, 1], else Table 4's expression.
    """
    diameter = positive("outer_diameter_m", outer_diameter_m)
    inner = in_range("inner_diameter_m", inner_diameter_m, 0.0, diameter, high_inclusive=False)
    if plug_length_ratio is None:
        plr = math.tanh(0.3 * math.sqrt(inner / D_CPT_M))
    else:
        plr = in_range("plug_length_ratio", plug_length_ratio, 0.0, 1.0)
    if inner == 0.0:
        return 0.0, 1.0
    return plr, 1.0 - plr * (inner / diameter) ** 2


def unified_shaft_friction_kpa(qc_kpa, sigma_v_kpa, height_above_tip_m, outer_diameter_m: float,
                               area_ratio: float, *, tension: bool = False) -> np.ndarray:
    """Local ultimate shaft friction tau_f (kPa), Table 4, at each point.

    Domain: qc, s_v and h finite and >= 0 (arrays of one shape); D > 0;
    Are in (0, 1]; ``tension`` a bool.
    """
    qc = non_negative_values("qc_kpa", qc_kpa)
    sigma_v = non_negative_values("sigma_v_kpa", sigma_v_kpa)
    height = non_negative_values("height_above_tip_m", height_above_tip_m)
    diameter = positive("outer_diameter_m", outer_diameter_m)
    are = in_range("area_ratio", area_ratio, 0.0, 1.0, low_inclusive=False)
    if not isinstance(tension, (bool, np.bool_)):
        raise TypeError(f"tension must be a bool, got {tension!r}")
    if not qc.shape == sigma_v.shape == height.shape:
        raise ValueError("qc_kpa, sigma_v_kpa and height_above_tip_m must have one shape")
    sigma_rc = qc / 44.0 * are ** 0.3 * np.maximum(1.0, height / diameter) ** -0.4
    dilation = 0.1 * qc ** 0.67 * sigma_v ** 0.33 * D_CPT_M / diameter
    ratio = 0.75 if tension else 1.0
    return ratio * (sigma_rc + dilation) * math.tan(math.radians(DELTA_F_DEG))


def _mean_qc(depth: np.ndarray, qc: np.ndarray, top: float, bottom: float) -> float:
    inside = (depth > top) & (depth < bottom)
    z = np.concatenate(([top], depth[inside], [bottom]))
    q = np.interp(z, depth, qc)
    return float(_trapezoid(q, z) / (bottom - top))


def boulanger_dejong_filtered_qc(depth_m, qc_kpa, *, tip_depth_m: float, diameter_m: float,
                                 z50_ref: float = 4.0, m_z: float = 3.0, m_50: float = 0.5,
                                 m_q: float = 2.0) -> float:
    """qc at ``tip_depth_m`` filtered by the Boulanger and DeJong (2018) model, kPa.

    Eqs. (3)-(8): q_m = sum(q_t w_c) over the samples with
    w_c = w1 w2 / sum(w1 w2), z' = (z - z_tip) / d,
    w1 = C1 / (1 + (|z'| / z'50)^m_z) (C1 = 1 below the tip, 1 + z'/8 for
    -4 <= z' < 0, 0.5 above that), z'50 = 1 + 2 (C2 z'50,ref - 1)
    (1 - 1 / (1 + (q_tip / q_z)^m_50)) (C2 = 1 below the tip, 0.8 above) and
    w2 = (2 / (1 + (q_z / q_tip)^m_q))^0.5. The window is -30 <= z' <= 30,
    cut at the sounding limits (p. 30). Defaults are the paper's baseline
    set. The filter is asymmetric (Figure 3). Using |z'| in Eq. (5) is an
    assumption so weights decay in both directions. Between samples q_tip
    is interpolated linearly.

    Domain: depth finite, strictly increasing and evenly spaced (the paper
    sums samples of a uniform interval); qc finite and > 0, one per depth;
    the tip inside the sounding with at least one sample within 30 d of it;
    d > 0; parameters finite and > 0 and giving z'50 > 0.
    """
    depth = finite_values("depth_m", depth_m)
    qc = finite_values("qc_kpa", qc_kpa)
    if depth.ndim != 1 or depth.size < 2 or qc.shape != depth.shape:
        raise ValueError("depth_m and qc_kpa must be 1-D with one value per depth")
    step = np.diff(depth)
    if np.any(step <= 0) or not np.allclose(step, step[0], rtol=1e-6, atol=0.0):
        raise ValueError("depth_m must strictly increase at an even interval")
    if np.any(qc <= 0):
        raise ValueError("qc_kpa must be greater than 0 for the filter ratios")
    tip = in_range("tip_depth_m", tip_depth_m, float(depth[0]), float(depth[-1]))
    d = positive("diameter_m", diameter_m)
    z50_ref, m_z, m_50, m_q = (positive(name, value) for name, value in (
        ("z50_ref", z50_ref), ("m_z", m_z), ("m_50", m_50), ("m_q", m_q)))
    q_tip = float(np.interp(tip, depth, qc))
    z = (depth - tip) / d
    keep = np.abs(z) <= 30.0
    if not np.any(keep):
        raise ValueError("no CPT sample lies within 30 diameters of the tip; "
                         "the sampling interval is too coarse for the filter")
    z, q = z[keep], qc[keep]
    below = z >= 0.0
    c1 = np.where(below, 1.0, np.where(z >= -4.0, 1.0 + z / 8.0, 0.5))
    c2 = np.where(below, 1.0, 0.8)
    z50 = 1.0 + 2.0 * (c2 * z50_ref - 1.0) * (1.0 - 1.0 / (1.0 + (q_tip / q) ** m_50))
    if np.any(z50 <= 0.0):
        raise ValueError("z'50 must be greater than 0; raise z50_ref (C2 z50_ref >= 0.5 "
                         "keeps it positive)")
    w1 = c1 / (1.0 + (np.abs(z) / z50) ** m_z)
    w2 = np.sqrt(2.0 / (1.0 + (q / q_tip) ** m_q))
    w = w1 * w2
    return float(np.sum(q * w) / np.sum(w))


def unified_axial_capacity(depth_m, qc_kpa, sigma_v_kpa, *, outer_diameter_m: float,
                           inner_diameter_m: float, penetration_m: float,
                           load_direction: str = "compression",
                           plug_length_ratio: float | None = None,
                           qp_method: str = "mean_1.5d") -> UnifiedCptCapacity:
    """Static axial capacity (kN) of a driven pile from a CPT profile.

    Domain: depth (m below the mudline) finite, strictly increasing, first
    point 0, last point at or below L + 1.5 D; qc and s_v (kPa) finite, >= 0,
    one per depth; D > 0; 0 <= Di < D (0 closed-ended); L > 0;
    ``load_direction`` "compression" or "tension"; PLR as in
    :func:`effective_area_ratio`; ``qp_method`` "mean_1.5d" (mean qc within
    1.5 D of the tip) or "filtered" (:func:`boulanger_dejong_filtered_qc`
    with d = D sqrt(Are); needs evenly spaced depths and qc > 0).
    """
    if not isinstance(qp_method, str) or qp_method not in ("mean_1.5d", "filtered"):
        raise ValueError(f"qp_method must be 'mean_1.5d' or 'filtered', not {qp_method!r}")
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
    plr, are = effective_area_ratio(diameter, inner_diameter_m, plug_length_ratio)
    bottom = length + 1.5 * diameter
    if depth[-1] < bottom and not math.isclose(depth[-1], bottom, rel_tol=1e-9):
        raise ValueError(f"CPT ends at {depth[-1]:g} m, above L + 1.5 D = {bottom:g} m")
    bottom = min(bottom, float(depth[-1]))

    tension = load_direction == "tension"
    shaft_z = _shaft_grid(depth, length, (length - diameter,))
    tau = unified_shaft_friction_kpa(np.interp(shaft_z, depth, qc), np.interp(shaft_z, depth, sigma_v),
                                     length - shaft_z, diameter, are, tension=tension)
    shaft = math.pi * diameter * float(_trapezoid(tau, shaft_z))
    if qp_method == "filtered":
        qp = boulanger_dejong_filtered_qc(
            depth, qc, tip_depth_m=length, diameter_m=diameter * math.sqrt(are))
        limits = (LIMITS[0], FILTERED_LIMIT, LIMITS[2])
        source = f"{SOURCE}; qp filter: {BD_SOURCE}"
    else:
        qp = _mean_qc(depth, qc, max(0.0, length - 1.5 * diameter), bottom)
        limits, source = LIMITS, SOURCE
    base = 0.0 if tension else (0.12 + 0.38 * are) * qp * math.pi * diameter ** 2 / 4.0
    return UnifiedCptCapacity(load_direction, shaft, base, shaft + base, plr, are, qp,
                              source, limits)
