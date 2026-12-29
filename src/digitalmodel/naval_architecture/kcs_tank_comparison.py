"""
ABOUTME: KCS Holtrop-Mennen calm-water CT at model scale against the Tokyo 2015
Case 2.1 towing-tank CT, with a stern-shape (Cstern) sensitivity (issue 7715).

The full-scale hull inputs come from ``kcs_holtrop_inputs`` (committed workshop
grid, Lpp 230 m) and are scaled geometrically to the tank model (Lpp 7.2786 m).
At each Case 2.1 Froude number (on Lpp) the model resistance is

    RT = (1 + k1) RF + RW + RB + RTR          (H82 p. 166, without RAPP and RA)

with RF from the ITTC-57 line at Re = V Lwl / nu, and rho, nu and the
normalising area S0 = 9.5531 m^2 as stated by the workshop. CT = RT /
(0.5 rho V^2 S0). The correlation allowance RA is left out because it is a
model-ship allowance and the comparator is a model test. Wave, bulb and
transom terms are proportional to rho, so they are rescaled from the
sea-water density of the H82 implementation to the tank density.

Comparator: ``tests/fixtures/test_vectors/marine/kcs_resistance_efd.yaml``,
row ``kcs_t2015_case_2_1_free_with_rudder`` (Tokyo 2015 Case 2.1 instructions,
https://t2015.nmri.go.jp/Instructions_KCS/Case_2.1/Case_2-1.html, data file
vary_Fr_2-1.xls). The fixture records the workbook readback of the six CT
points (Sheet1 D5:D10, source SHA-256 and status in ``series.readback``).
"""

from __future__ import annotations

import math
from pathlib import Path
from typing import Dict, Sequence

import yaml

from digitalmodel.naval_architecture import holtrop_mennen as hm
from digitalmodel.naval_architecture.holtrop_coefficients import G, RHO_SW
from digitalmodel.naval_architecture.kcs_holtrop_inputs import (
    KCS_LPP_M,
    kcs_holtrop_inputs,
)
from digitalmodel.naval_architecture.resistance import ittc_1957_cf

#: Fixture row holding the Case 2.1 conditions and CT series.
CASE_2_1_ROW = "kcs_t2015_case_2_1_free_with_rudder"


def _fixture_path() -> Path:
    here = Path(__file__).resolve()
    for parent in here.parents:
        cand = (parent / "tests" / "fixtures" / "test_vectors" / "marine" /
                "kcs_resistance_efd.yaml")
        if cand.is_file():
            return cand
    raise FileNotFoundError(
        "kcs_resistance_efd.yaml not found - requires a repo checkout with "
        "tests/fixtures/test_vectors/marine/"
    )


def load_case_2_1() -> Dict:
    """Tank conditions and the (Fr, CT) series of Tokyo 2015 Case 2.1."""
    data = yaml.safe_load(_fixture_path().read_text(encoding="utf-8"))
    (row,) = [r for r in data["reference_rows"] if r["id"] == CASE_2_1_ROW]
    vals = row["values"]
    return {
        "lpp_m": vals["lpp"]["value"],
        "rho_kg_m3": vals["rho"]["value"],
        "nu_m2_s": vals["nu"]["value"],
        "wetted_surface_m2": vals["wetted_surface"]["value"],
        "body_condition": row["body_condition"],
        "appendages": row["appendages"],
        "readback_status": row["series"]["readback"]["status"],
        "source_url": row["series"]["source_url"],
        "points": [(p["froude"], p["ct"]) for p in row["series"]["points"]],
    }


def _not_established(readback_status: str) -> list:
    gaps = [
        "rudder resistance: the tank CT includes the rudder; RAPP is "
        "omitted from this bare-hull prediction and reported over the "
        "H82 1+k2 span by kcs_rudder_sensitivity",
        "sinkage and trim: the model was free to heave and pitch; the "
        "prediction uses the even-keel design waterline, and "
        "kcs_attitude_comparison repeats it at the measured attitude",
        "Cstern for KCS: no sourced value; -10, 0 and +10 span the H82 "
        "p. 166 table",
    ]
    if readback_status != "verified":
        gaps.insert(2, "comparator readback: the fixture marks the six CT "
                    "points as inherited transcriptions "
                    f"(readback {readback_status})")
    return gaps


def _model_hull(scale: float, h: Dict | None = None) -> Dict:
    """Full-scale inputs ``h`` (default: the even-keel grid) scaled by 1/scale."""
    if h is None:
        h = kcs_holtrop_inputs()["hull_inputs"]
    lwl = h["length_waterline_m"] / scale
    beam = h["beam_m"] / scale
    draft = h["draft_m"] / scale
    vol = h["displacement_volume_m3"] / scale ** 3
    cb = vol / (lwl * beam * draft)
    cm = h["midship_coefficient"]
    return {
        "lwl": lwl, "beam": beam, "draft": draft, "cb": cb, "cm": cm,
        "cwp": h["waterplane_coefficient"], "cp": cb / cm,
        "lcb_pct": h["lcb_percent_lwl_forward"],
        "abt": h["bulb_transverse_area_m2"] / scale ** 2,
        "tf": h["draft_forward_m"] / scale,
        "hb": h["bulb_centre_height_m"] / scale,
        "at": h["transom_area_m2"] / scale ** 2,
    }


def _predict_point(hull: Dict, s_hm: float, k1: float, cstern: float,
                   fr: float, ct_efd: float, tank: Dict) -> Dict:
    """Model RT and CT of ``hull`` at Froude number ``fr`` (on the tank Lpp)."""
    rho, nu, s0 = tank["rho_kg_m3"], tank["nu_m2_s"], tank["wetted_surface_m2"]
    rho_ratio = rho / RHO_SW
    v = fr * math.sqrt(G * tank["lpp_m"])
    re = v * hull["lwl"] / nu
    cf = ittc_1957_cf(re)
    q = 0.5 * rho * v ** 2
    rf = q * s_hm * cf
    rw = hm.wave_resistance(speed_ms=v, cstern=cstern, **hull) * rho_ratio
    rb = hm.bulbous_bow_resistance(v, hull["abt"], hull["tf"],
                                   hull["hb"]) * rho_ratio
    rtr = hm.transom_resistance(v, hull["at"], hull["beam"], hull["cwp"],
                                hull["lwl"]) * rho_ratio
    rt = k1 * rf + rw + rb + rtr
    ct = rt / (q * s0)
    return {
        "froude_lpp": fr,
        "speed_m_s": v,
        "reynolds_lwl": re,
        "cf_ittc57": cf,
        "cw_holtrop_s": rw / (q * s_hm),
        "cb_bulb_holtrop_s": rb / (q * s_hm),
        "ctr_holtrop_s": rtr / (q * s_hm),
        "rt_n": rt,
        "ct_holtrop": ct,
        "ct_efd": ct_efd,
        "percent_difference": 100.0 * (ct - ct_efd) / ct_efd,
    }


def kcs_tank_comparison(
    cstern_values: Sequence[int] = (-10, 0, 10),
) -> Dict:
    """Holtrop-Mennen CT of the KCS model against Case 2.1, per Cstern value.

    Each point reports the speed, the Reynolds number on Lwl, CF (ITTC-57),
    the wave, bulb and transom coefficients on the Holtrop wetted surface
    (``cw_holtrop_s`` etc.), CT on S0 and the percentage difference
    100 (CT_HM - CT_EFD) / CT_EFD.
    """
    if not cstern_values:
        raise ValueError("cstern_values must contain at least one value")
    tank = load_case_2_1()
    scale = KCS_LPP_M / tank["lpp_m"]
    hull = _model_hull(scale)
    s_hm = hm.wetted_surface_holtrop(hull["lwl"], hull["beam"], hull["draft"],
                                     hull["cb"], hull["cm"], hull["cwp"],
                                     hull["abt"])
    cases = []
    low, high = hm.CSTERN_RANGE
    for cstern in cstern_values:
        if not low <= cstern <= high:
            raise ValueError(f"Cstern must be in [{low}, {high}], got {cstern}")
        k1 = hm.form_factor_k1(hull["lwl"], hull["beam"], hull["draft"],
                               hull["cp"], hull["lcb_pct"], cstern)
        points = [_predict_point(hull, s_hm, k1, cstern, fr, ct_efd, tank)
                  for fr, ct_efd in tank["points"]]
        cases.append({
            "stern_shape_cstern": cstern,
            "form_factor_1_plus_k1": k1,
            "points": points,
        })
    return {
        "method": "Holtrop-Mennen 1982 at model scale, without RAPP and RA",
        "scale": scale,
        "model_hull": hull,
        "wetted_surface_holtrop_m2": s_hm,
        "tank": {k: tank[k] for k in ("lpp_m", "rho_kg_m3", "nu_m2_s",
                                      "wetted_surface_m2", "body_condition",
                                      "appendages", "source_url",
                                      "readback_status")},
        "cases": cases,
        "not_established": _not_established(tank["readback_status"]),
        "references": list(hm.REFERENCES) + [
            "CFD Workshop Tokyo 2015, Case 2.1 instructions and vary_Fr_2-1.xls "
            "(rho 999.5 kg/m^3, nu 1.27e-6 m^2/s, S0/Lpp^2 = 0.1803 with rudder)",
        ],
    }


#: Rudder wetted area of the KCS tank model (MOERI, scale 31.599, Lpp
#: 7.2786 m), "S of rudder (m2)" on the SIMMAN 2008 KCS geometry page
#: (full scale 115 m^2; page retrieved 25 Dec 2026, SHA-256 4ba2e252...).
KCS_MODEL_RUDDER_AREA_M2 = 0.1152
KCS_RUDDER_SOURCE = (
    "SIMMAN 2008, KCS Geometry and Conditions, "
    "http://www.simman2008.dk/KCS/kcs_geometry.htm, row 'S of rudder (m2)', "
    "MOERI model column (scale 31.599); retrieved 2026-12-25, page SHA-256 "
    "4ba2e2525b6328a2c46af7f9abab4b60fb94d936486fbb8cbcc7525dae20947a"
)
#: H82 p. 167, table "Approximate 1+k2 values": rudder behind stern 1.3-1.5,
#: rudder behind skeg 1.5-2.0. The three values span both rows.
RUDDER_K2_SPAN = (1.3, 1.5, 2.0)


def kcs_rudder_sensitivity(
    rudder_k2_values: Sequence[float] = RUDDER_K2_SPAN,
    cstern: int = 0,
) -> Dict:
    """Case 2.1 comparison with the rudder resistance RAPP added.

    RAPP = 0.5 rho V^2 S_APP (1+k2) CF (H82 p. 167), with the model CF of
    the bare-hull prediction, the tank rho and the SIMMAN 2008 model rudder
    area. Each 1+k2 value gives RT = (1 + k1) RF + RAPP + RW + RB + RTR and
    CT on the workshop S0. The KCS semi-balanced horn rudder is neither row
    of the H82 table exactly, so the default factors span 1.3 to 2.0.

    With the defaults, adding the rudder raises predicted CT at all six speeds.
    The signed difference from tank CT rises by 0.989 to 2.136 percentage points.
    The absolute difference is smaller only at Fr 0.152 and 0.282.
    """
    if not rudder_k2_values:
        raise ValueError("rudder_k2_values must contain at least one value")
    for k2 in rudder_k2_values:
        if isinstance(k2, bool) or not isinstance(k2, (int, float)) \
                or not math.isfinite(k2) or k2 < 1.0:
            raise ValueError(f"1+k2 must be a finite number >= 1, got {k2!r}")
    bare = kcs_tank_comparison(cstern_values=(cstern,))
    rho = bare["tank"]["rho_kg_m3"]
    s0 = bare["tank"]["wetted_surface_m2"]
    s_r = KCS_MODEL_RUDDER_AREA_M2
    cases = []
    for k2 in rudder_k2_values:
        points = []
        for b in bare["cases"][0]["points"]:
            q = 0.5 * rho * b["speed_m_s"] ** 2
            rapp = q * s_r * k2 * b["cf_ittc57"]
            rt = b["rt_n"] + rapp
            ct = rt / (q * s0)
            points.append({
                "froude_lpp": b["froude_lpp"],
                "rapp_n": rapp,
                "rt_n": rt,
                "ct_holtrop": ct,
                "ct_efd": b["ct_efd"],
                "percent_difference": 100.0 * (ct - b["ct_efd"]) / b["ct_efd"],
            })
        cases.append({"rudder_1_plus_k2": float(k2), "points": points})
    gaps = [g for g in bare["not_established"] if not g.startswith("rudder")]
    gaps.insert(0, "rudder 1+k2: the KCS semi-balanced horn rudder is not a "
                "row of the H82 p. 167 table (behind stern 1.3-1.5, behind "
                "skeg 1.5-2.0), so the span is reported, not one value")
    return {
        "method": "Holtrop-Mennen 1982 at model scale with RAPP, without RA",
        "stern_shape_cstern": cstern,
        "rudder_wetted_area_m2": s_r,
        "rudder_source": KCS_RUDDER_SOURCE,
        "cases": cases,
        "not_established": gaps,
        "references": bare["references"] + [
            "H82 p. 167, table 'Approximate 1+k2 values'",
            KCS_RUDDER_SOURCE,
        ],
    }
