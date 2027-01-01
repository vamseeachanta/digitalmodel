"""
ABOUTME: KCS Holtrop-Mennen inputs at the measured running attitude of the
Tokyo 2015 Case 2.1 tank model, and the model CT difference there (issue 7715).

The Case 2.1 model was free to heave and pitch, while ``kcs_tank_comparison``
predicts at the even-keel design waterline. Here the committed workshop grid
(full scale, Lpp 230 m, X positive aft, origin at midship on the design
waterline) is put at a given attitude and every Holtrop input is integrated
again with the integrators of ``kcs_holtrop_inputs``:

* trim tau (degrees, positive bow up) rotates the hull about the origin,
  x' = x cos tau + z sin tau, z' = z cos tau - x sin tau;
* sinkage sigma (metres, positive up) then moves it vertically, z' += sigma.
  The FP and AP move by sigma +/- (Lpp / 2) sin tau, so their mean is sigma,
  as in the workbook's sigma = (Sf + Sa) / 2.

T is the mean of the drafts at FP and AP, T0 cos tau - sigma; TF is the draft
at FP. ABT and hB are taken where the running waterline meets the stem, LCB
on the running waterline length, and AT is the transom section below the
running waterline. Model sinkage is scaled to full scale by Lpp 230 / 7.2786
(Froude scaling); trim angles are the same at both scales.

This is a sensitivity, not a correction: the even-keel prediction stays the
primary result (see ``not_established``).
"""

from __future__ import annotations

import math
from functools import lru_cache
from typing import Dict, List, Tuple

import yaml

from digitalmodel.common import validate as v
from digitalmodel.naval_architecture import holtrop_mennen as hm
from digitalmodel.naval_architecture import kcs_geometry as kg
from digitalmodel.naval_architecture import kcs_holtrop_inputs as ki
from digitalmodel.naval_architecture import kcs_tank_comparison as kt

_LPP = ki.KCS_LPP_M


@lru_cache(maxsize=1)
def _hull() -> Tuple[tuple, float, float]:
    """Full-scale grid triangles, keel depth T0 and lid height [m]."""
    grid = kg.workshop_grid_dir()
    surf = kg.build_kcs_surface(grid / "kcs_bow2.dat", grid / "kcs_stn2.dat",
                                scale=_LPP)
    z_low, z_top = surf.check.bounds["z"]
    return tuple(surf.triangles), -z_low, z_top


def _strictly_inside(z: float, low: float, high: float) -> bool:
    """low < z < high, with a value within 1e-9 of an edge counted on it."""
    if math.isclose(z, low, rel_tol=1e-9) or math.isclose(z, high, rel_tol=1e-9):
        return False
    return low < z < high


def kcs_holtrop_inputs_at_attitude(sinkage_m: float, trim_deg: float) -> Dict:
    """KCS full-scale Holtrop inputs with the hull at sinkage and trim.

    ``sinkage_m``: finite real, positive up (the hull rises). ``trim_deg``:
    finite real in (-90, 90), positive bow up. The running waterline must cut
    the hull strictly between keel and the grid lid at both FP and AP.
    Returns ``hull_inputs`` (keys of ``kcs_holtrop_inputs``) and ``attitude``.
    """
    sigma = v.finite("sinkage_m", sinkage_m)
    trim = v.in_range("trim_deg", trim_deg, -90.0, 90.0,
                      low_inclusive=False, high_inclusive=False)
    tris, t0, z_top = _hull()
    tau = math.radians(trim)
    c, s = math.cos(tau), math.sin(tau)
    half = 0.5 * _LPP
    for name, x in (("FP", -half), ("AP", half)):
        z_w = (x * s - sigma) / c          # running waterline in hull axes
        if not _strictly_inside(z_w, -t0, z_top):
            raise ValueError(
                f"the running waterline at {name} must lie strictly between "
                f"the keel and the grid lid, got sinkage_m={sigma!r}, "
                f"trim_deg={trim!r}")
    placed: List = [tuple((p[0] * c + p[2] * s, p[1], p[2] * c - p[0] * s + sigma)
                          for p in tri) for tri in tris]
    wp = ki.waterplane(placed)
    lwl, beam = wp["length_m"], wp["beam_m"]
    vol = ki.volume_and_lcb(placed)
    draft = t0 * c - sigma
    tf = t0 * c - half * s - sigma
    ta = t0 * c + half * s - sigma
    mid = ki.section(placed, 0.0)
    x_stem = wp["x_min_m"]
    bulb = ki.section(placed, x_stem)
    keel_at_stem = sigma - t0 / c - x_stem * math.tan(tau)
    x_t = kg.KCS_TRANSOM_X * _LPP - 1e-9
    transom = ki.section(tris, x_t, (x_t * s - sigma) / c)
    x_mid_wl = 0.5 * (wp["x_min_m"] + wp["x_max_m"])
    return {
        "hull_inputs": {
            "length_waterline_m": lwl,
            "beam_m": beam,
            "draft_m": draft,
            "draft_forward_m": tf,
            "displacement_volume_m3": vol["volume_m3"],
            "midship_coefficient": mid["area_m2"] / (beam * draft),
            "waterplane_coefficient": wp["area_m2"] / (lwl * beam),
            "lcb_percent_lwl_forward": (x_mid_wl - vol["centroid_x_m"]) / lwl * 100.0,
            "bulb_transverse_area_m2": bulb["area_m2"],
            "bulb_centre_height_m": bulb["centroid_z_m"] - keel_at_stem,
            "transom_area_m2": transom["area_m2"],
        },
        "attitude": {"sinkage_m": sigma, "trim_deg": trim, "draft_aft_m": ta,
                     "lcb_x_m": vol["centroid_x_m"]},
    }


def _case_2_1_attitudes() -> List[Dict]:
    data = yaml.safe_load(kt._fixture_path().read_text(encoding="utf-8"))
    (row,) = [r for r in data["reference_rows"] if r["id"] == kt.CASE_2_1_ROW]
    return row["series"]["points"]


def kcs_attitude_comparison(cstern: float = 0) -> Dict:
    """Case 2.1 bare-hull CT at each measured attitude against the tank CT.

    ``cstern``: finite real in the H82 range [-10, 10] of ``holtrop_mennen``.
    Each point gives the attitude, the full-scale draft inputs, CT on S0 at
    that attitude and at even keel, and both percentage differences
    100 (CT_HM - CT_EFD) / CT_EFD. No rudder (RAPP) and no RA, as in
    ``kcs_tank_comparison``.
    """
    low, high = hm.CSTERN_RANGE
    cs = v.finite("cstern", cstern)
    for edge in (low, high):
        if math.isclose(cs, edge, rel_tol=1e-9):
            cs = float(edge)
    cs = v.in_range("cstern", cs, low, high)
    tank = kt.load_case_2_1()
    scale = _LPP / tank["lpp_m"]
    level = kt.kcs_tank_comparison(cstern_values=(cs,))
    even = level["cases"][0]["points"]
    points = []
    for row, bare in zip(_case_2_1_attitudes(), even):
        sigma = row["sinkage_cm"] / 100.0 * scale
        full = kcs_holtrop_inputs_at_attitude(sigma, row["trim_deg"])
        hull = kt._model_hull(scale, full["hull_inputs"])
        s_hm = hm.wetted_surface_holtrop(hull["lwl"], hull["beam"], hull["draft"],
                                         hull["cb"], hull["cm"], hull["cwp"],
                                         hull["abt"])
        k1 = hm.form_factor_k1(hull["lwl"], hull["beam"], hull["draft"],
                               hull["cp"], hull["lcb_pct"], cs)
        p = kt._predict_point(hull, s_hm, k1, cs, row["froude"], row["ct"], tank)
        h = full["hull_inputs"]
        points.append({
            "froude_lpp": row["froude"],
            "sinkage_cm": row["sinkage_cm"],
            "trim_deg": row["trim_deg"],
            "sinkage_full_scale_m": sigma,
            "draft_m": h["draft_m"],
            "draft_forward_m": h["draft_forward_m"],
            "transom_area_m2": h["transom_area_m2"],
            "form_factor_1_plus_k1": k1,
            "ct_holtrop": p["ct_holtrop"],
            "ct_even_keel": bare["ct_holtrop"],
            "ct_efd": row["ct"],
            "percent_difference": p["percent_difference"],
            "percent_difference_even_keel": bare["percent_difference"],
        })
    gaps = [g for g in kt._not_established(tank["readback_status"])
            if not g.startswith("sinkage")]
    gaps.insert(0, "attitude basis: whether the H82 regression expects "
                "static or running-attitude inputs is not established, so "
                "this is a sensitivity and the even-keel result stays primary")
    gaps.insert(1, "displacement at the running attitude is the volume below "
                "the running waterline, larger than at rest at the same weight")
    return {
        "method": ("Holtrop-Mennen 1982 at model scale at the measured "
                   "Case 2.1 sinkage and trim, without RAPP and RA"),
        "stern_shape_cstern": cs,
        "scale": scale,
        "points": points,
        "not_established": gaps,
        "references": level["references"] + [
            "Tokyo 2015 vary_Fr_2-1.xls Sheet1: sigma = (Sf + Sa) / 2, "
            "tau = arctan((Sf - Sa) / Lm), positive up and bow up",
        ],
    }
