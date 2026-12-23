"""
ABOUTME: JAPAN Bulk Carrier (JBC) reference data and reductions for the
Tokyo 2015 CFD Workshop cases 1.1a, 1.3a and 1.5a (NMRI, model scale 1:40).

Every number here carries its source and access date. Values the workshop
publishes are kept separate from values DERIVED from them (the ITTC-57 split,
thrust deduction and effective wake by thrust identity), so a reader can tell
a measurement from an arithmetic consequence of one.

Coordinates. The case frame is the hull manifest frame: x forward from the
aft perpendicular, y to port, z up from the keel. The workshop frame has x/Lpp
measured AFT from the forward perpendicular (FP = 0, AP = 1) and z measured
from the still waterline. :func:`workshop_to_case` converts between them.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Dict, Iterable, Sequence, Tuple

import numpy as np

__all__ = [
    "ACCESS_DATE",
    "CASE_1_1A",
    "CASE_1_5A",
    "CONDITION",
    "FORM_FACTOR_EFD",
    "HULL",
    "OPEN_WATER",
    "PROPELLER",
    "SOURCES",
    "Attitude",
    "apply_attitude",
    "attitude_transform",
    "circumferential_mean",
    "derived_self_propulsion",
    "ittc57_cf",
    "percent_difference",
    "reference_components",
    "thrust_identity_j",
    "workshop_to_case",
]

ACCESS_DATE = "2026-12-16"

SOURCES: Dict[str, str] = {
    "geometry_page": "https://t2015.nmri.go.jp/jbc_gc.html",
    "geometry_iges": "https://t2015.nmri.go.jp/file/Geometry_IGES_files/jbc/JBC_IGES.zip",
    "case_1_1a": "https://t2015.nmri.go.jp/Instructions_JBC/Case_1-1a.html",
    "case_1_1a_efd": "https://t2015.nmri.go.jp/Instructions_JBC/instruction_JBC_files/[Identifier]_V&V_1-1a.xls",
    "case_1_3a": "https://t2015.nmri.go.jp/Instructions_JBC/Case_1-3a.html",
    "case_1_3a_spiv": "https://t2015.nmri.go.jp/Instructions_JBC/instruction_JBC_files/Case1.3a_SPIV.zip",
    "case_1_5a": "https://t2015.nmri.go.jp/Instructions_JBC/Case_1-5a.html",
    "case_1_5a_efd": "https://t2015.nmri.go.jp/Instructions_JBC/instruction_JBC_files/[Identifier]_V&V_1-5a.xls",
    "case_1_6a": "https://t2015.nmri.go.jp/Instructions_JBC/Case_1-6a.html",
    "open_water": "https://t2015.nmri.go.jp/Instructions_JBC/instruction_JBC_files/Open_Water_Tests_for_JBC_NMRI.txt",
    "propeller_particulars": "https://t2015.nmri.go.jp/file/Geometry_IGES_files/jbc/MP687_particulars.zip",
    "nmri_test_data": "https://t2015.nmri.go.jp/Presentations/Day1-AM2-JBC-TestData1-Hirata.pdf",
}

#: Model-scale hull particulars (geometry page; full scale divided by 40).
HULL: Dict[str, float] = {
    "scale": 40.0,
    "lpp_m": 7.0,
    "beam_m": 1.125,
    "draft_m": 0.4125,
    "displacement_m3": 178369.9 / 40.0**3,
    "wetted_surface_m2": 0.2494 * 7.0**2,  # S0/Lpp^2 = 0.2494, without ESD
    "cb": 0.858,
}

#: Towing condition shared by cases 1.1a, 1.3a and 1.5a (case pages).
CONDITION: Dict[str, float] = {
    "velocity_m_s": 1.179,
    "froude": 0.142,
    "reynolds": 7.46e6,
    "density_kg_m3": 998.2,
    "nu_m2_s": 1.107e-6,
    "g_m_s2": 9.80,
}

#: Case 1.1a EFD (V&V workbook): towed, free to heave and pitch, no rudder,
#: no propeller, no ESD. Sinkage upward positive, trim bow-up positive, both
#: in percent of Lpp.
CASE_1_1A: Dict[str, float] = {
    "ct": 4.289e-3,
    "ct_data_uncertainty_pct": 1.0,
    "sinkage_pct_lpp": -0.086,
    "trim_pct_lpp": -0.18,
}

#: Form factor NMRI states for the bare hull (test-data presentation, slide
#: "Ship resistance/self-propulsion test-1"): 1+K = 1.314 without duct.
FORM_FACTOR_EFD = 1.314

#: Case 1.5a EFD (V&V workbook): self-propelled at ship point, no rudder,
#: no ESD, skin-friction correction applied as a tow force.
CASE_1_5A: Dict[str, float] = {
    "ct_sp": 4.811e-3,
    "kt": 0.217,
    "kq": 0.0279,
    "n_rps": 7.8,
    "sfc_n": 18.2,
}

#: Model propeller MP687 (particulars file) and its location (geometry page).
PROPELLER: Dict[str, float] = {
    "diameter_m": 0.203,
    "hub_ratio": 0.18,
    "pitch_ratio": 0.75,
    "blades": 5,
    "x_from_fp_lpp": 0.985714,
    "z_below_wl_lpp": 0.0404214,
}

#: NMRI open-water test (J, KT, 10KQ), Rn = 4.0e5.
OPEN_WATER: Tuple[Tuple[float, float, float], ...] = (
    (0.10, 0.3267, 0.3748), (0.15, 0.3112, 0.3629), (0.20, 0.2949, 0.3500),
    (0.25, 0.2777, 0.3361), (0.30, 0.2598, 0.3210), (0.35, 0.2410, 0.3047),
    (0.40, 0.2214, 0.2871), (0.45, 0.2010, 0.2682), (0.50, 0.1798, 0.2479),
    (0.55, 0.1577, 0.2261), (0.60, 0.1349, 0.2027), (0.65, 0.1112, 0.1777),
    (0.70, 0.0867, 0.1509), (0.75, 0.0614, 0.1224), (0.80, 0.0353, 0.0921),
)


def ittc57_cf(reynolds: float) -> float:
    """ITTC 1957 correlation line, Cf0 = 0.075 / (log10 Re - 2)^2."""
    if not math.isfinite(reynolds) or reynolds <= 100.0:
        raise ValueError(f"Reynolds number must be finite and exceed 100, got {reynolds}")
    denom = math.log10(reynolds) - 2.0
    if denom <= 0.0:  # log10 rounds to 2 just above Re = 100 (e.g. 100.00000000000001)
        raise ValueError(f"ITTC-57 line is singular at Re = {reynolds!r}")
    return 0.075 / denom**2


def reference_components(
    ct: float = CASE_1_1A["ct"],
    reynolds: float = CONDITION["reynolds"],
    one_plus_k: float = FORM_FACTOR_EFD,
) -> Dict[str, float]:
    """The ITTC-57 split of the measured total, labelled as derived.

    cf0 is the correlation line, cv = (1+k) cf0 the viscous part, cw = ct - cv
    the wave part and cr = ct - cf0 the residuary part. None is measured.
    """
    cf0 = ittc57_cf(reynolds)
    cv = one_plus_k * cf0
    return {"ct": ct, "cf0": cf0, "cv": cv, "cw": ct - cv, "cr": ct - cf0,
            "one_plus_k": one_plus_k}


def percent_difference(computed: float, reference: float) -> float:
    """Signed (S - D) / D in percent; negative means the computation is low.

    The workshop's E%D = (D - S) / D is this with the sign reversed.
    """
    if reference == 0:
        raise ValueError("reference value is zero")
    return 100.0 * (computed - reference) / reference


def thrust_identity_j(kt: float, table: Sequence[Tuple[float, float, float]] = OPEN_WATER) -> float:
    """Advance ratio at which the open-water KT equals ``kt`` (linear)."""
    j = np.array([row[0] for row in table])
    k = np.array([row[1] for row in table])
    if not (k.min() <= kt <= k.max()):
        raise ValueError(f"KT {kt} lies outside the open-water table")
    return float(np.interp(kt, k[::-1], j[::-1]))


def derived_self_propulsion(
    kt: float = CASE_1_5A["kt"],
    n_rps: float = CASE_1_5A["n_rps"],
    sfc_n: float = CASE_1_5A["sfc_n"],
    ct_tow: float = CASE_1_1A["ct"],
    ct_sp: float = CASE_1_5A["ct_sp"],
) -> Dict[str, float]:
    """Thrust deduction and effective wake from the published EFD values.

    t = 1 - (R_T - SFC) / T with R_T the towed resistance (case 1.1a), and
    1 - w_T = J n D / U with J from thrust identity on the open-water curve.
    """
    rho, u = CONDITION["density_kg_m3"], CONDITION["velocity_m_s"]
    d = PROPELLER["diameter_m"]
    q_s = 0.5 * rho * u**2 * HULL["wetted_surface_m2"]
    thrust = kt * rho * n_rps**2 * d**4
    r_tow, r_sp = ct_tow * q_s, ct_sp * q_s
    j = thrust_identity_j(kt)
    one_minus_w = j * n_rps * d / u
    return {"thrust_n": thrust, "r_tow_n": r_tow, "r_sp_n": r_sp,
            "t": 1.0 - (r_tow - sfc_n) / thrust, "j_thrust_identity": j,
            "w_t": 1.0 - one_minus_w, "balance_residual_n": r_sp - thrust - sfc_n}


@dataclass(frozen=True)
class Attitude:
    """Hull placement for a fixed-attitude run at the measured sinkage/trim."""

    trim_rad: float          # bow-up positive
    sinkage_m: float         # upward positive, at midship
    lift_m: float            # added so the lowest keel point sits on z = 0
    waterline_z_m: float     # free-surface height in the case frame


def attitude_transform(
    points: np.ndarray,
    lpp: float = HULL["lpp_m"],
    draft: float = HULL["draft_m"],
    sinkage_pct_lpp: float = CASE_1_1A["sinkage_pct_lpp"],
    trim_pct_lpp: float = CASE_1_1A["trim_pct_lpp"],
) -> Tuple[np.ndarray, Attitude]:
    """Pitch about midship on the waterline, sink, then re-base the keel.

    ``trim_pct_lpp`` is (T_A - T_F) / Lpp in percent, bow-up positive, which is
    how the workbook states it; NMRI's dippings (12.3 mm at FP, -0.3 mm at AP)
    reproduce from these two numbers. Returns the moved points and the attitude.
    """
    pts = np.asarray(points, dtype=float)
    theta = math.atan(trim_pct_lpp / 100.0)
    xc, zc = lpp / 2.0, draft
    dx, dz = pts[:, 0] - xc, pts[:, 2] - zc
    moved = pts.copy()
    moved[:, 0] = xc + dx * math.cos(theta) - dz * math.sin(theta)
    moved[:, 2] = zc + dx * math.sin(theta) + dz * math.cos(theta)
    sink = sinkage_pct_lpp / 100.0 * lpp
    moved[:, 2] += sink
    lift = -float(moved[:, 2].min())
    moved[:, 2] += lift
    return moved, Attitude(theta, sink, lift, draft + lift)


def workshop_to_case(x_lpp_from_fp: Iterable[float], y_lpp: Iterable[float],
                     z_lpp_from_wl: Iterable[float], attitude: Attitude,
                     lpp: float = HULL["lpp_m"], draft: float = HULL["draft_m"]) -> np.ndarray:
    """Hull-fixed workshop coordinates to case coordinates.

    The SPIV planes are hull-fixed, so they follow the hull into its attitude
    through the same transform as the surface.
    """
    x = (1.0 - np.asarray(x_lpp_from_fp, float)) * lpp
    y = np.asarray(y_lpp, float) * lpp
    z = draft + np.asarray(z_lpp_from_wl, float) * lpp
    x, y, z = np.broadcast_arrays(x, y, z)
    pts = np.column_stack([x.ravel(), y.ravel(), z.ravel()])
    return apply_attitude(pts, attitude, lpp, draft)


def apply_attitude(points: np.ndarray, attitude: Attitude,
                   lpp: float = HULL["lpp_m"], draft: float = HULL["draft_m"]) -> np.ndarray:
    """Move hull-fixed points with a known attitude (same rotation, sinkage and
    lift as the hull), so appendages and sampling planes stay attached."""
    pts = np.asarray(points, dtype=float)
    theta, xc, zc = attitude.trim_rad, lpp / 2.0, draft
    dx, dz = pts[:, 0] - xc, pts[:, 2] - zc
    out = pts.copy()
    out[:, 0] = xc + dx * math.cos(theta) - dz * math.sin(theta)
    out[:, 2] = zc + dx * math.sin(theta) + dz * math.cos(theta) + attitude.sinkage_m + attitude.lift_m
    return out


def circumferential_mean(y: np.ndarray, z: np.ndarray, u: np.ndarray, centre: Tuple[float, float],
                         radii: Sequence[float], n_theta: int = 360) -> np.ndarray:
    """Mean of ``u`` around circles of the given radii, by linear interpolation.

    ``y, z, u`` are scattered plane samples. Points outside the convex hull of
    the samples are NaN and excluded; a circle with under 90 % coverage is NaN,
    so a partly measured radius cannot pass for a full one.
    """
    from scipy.interpolate import LinearNDInterpolator

    interp = LinearNDInterpolator(np.column_stack([y, z]), u)
    theta = np.linspace(0.0, 2.0 * np.pi, n_theta, endpoint=False)
    out = []
    for r in radii:
        vals = interp(centre[0] + r * np.cos(theta), centre[1] + r * np.sin(theta))
        ok = np.isfinite(vals)
        out.append(float(vals[ok].mean()) if ok.mean() >= 0.9 else float("nan"))
    return np.array(out)
