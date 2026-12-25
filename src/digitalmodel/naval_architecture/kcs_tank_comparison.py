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

#: Rudder wetted surface area of KCS Model 1 (cases 2.1, 2.5, 2.7), m^2.
#: Tokyo 2015 KCS page, https://t2015.nmri.go.jp/kcs_gc.html, main
#: particulars table, "Wetted surface area of rudder S_R" (retrieved 25 Dec
#: 2026). It equals S0 with rudder (9.5531) minus the hull-only 9.4379 m^2.
KCS_MODEL_1_RUDDER_WETTED_AREA_M2 = 0.1152

#: Tentative 1 + k2 of a rudder behind the stern, Holtrop and Mennen (1982),
#: International Shipbuilding Progress 29, p. 167, table of 1 + k2 values.
H82_RUDDER_BEHIND_STERN_1_PLUS_K2 = (1.3, 1.5)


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


def _not_established(readback_status: str,
                      rudder_form_factor: float | None = None) -> list:
    rudder = (
        "rudder resistance: the tank CT includes the rudder; RAPP is omitted "
        "from the prediction (give rudder_form_factor, H82 p. 167 rudder "
        "behind stern 1.3 to 1.5)"
        if rudder_form_factor is None else
        f"rudder 1+k2 = {rudder_form_factor:g}: assumed; which H82 p. 167 class "
        "fits the KCS rudder is not established, and the rudder behind stern "
        "range 1.3 to 1.5 is the stated bound"
    )
    gaps = [
        rudder,
        "sinkage and trim: the model was free to heave and pitch; the "
        "prediction uses the even-keel design waterline",
        "Cstern for KCS: no sourced value; -10, 0 and +10 span the H82 "
        "p. 166 table",
    ]
    if readback_status != "verified":
        gaps.insert(2, "comparator readback: the fixture marks the six CT "
                    "points as inherited transcriptions "
                    f"(readback {readback_status})")
    return gaps


def _model_hull(scale: float) -> Dict:
    """Full-scale grid inputs scaled to the model by lengths 1/scale."""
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


def kcs_tank_comparison(
    cstern_values: Sequence[int] = (-10, 0, 10),
    rudder_form_factor: float | None = None,
) -> Dict:
    """Holtrop-Mennen CT of the KCS model against Case 2.1, per Cstern value.

    Each point reports the speed, the Reynolds number on Lwl, CF (ITTC-57),
    the wave, bulb and transom coefficients on the Holtrop wetted surface
    (``cw_holtrop_s`` etc.), CT on S0 and the percentage difference
    100 (CT_HM - CT_EFD) / CT_EFD.

    With ``rudder_form_factor`` (1 + k2 of the rudder, an assumed input; see
    ``H82_RUDDER_BEHIND_STERN_1_PLUS_K2``) the rudder resistance
    RAPP = 1/2 rho V^2 S_R (1 + k2) CF (H82 p. 167) on the Model 1 rudder area
    ``KCS_MODEL_1_RUDDER_WETTED_AREA_M2`` is added; each point reports it as
    ``rapp_n`` (0 without the rudder).
    """
    if not cstern_values:
        raise ValueError("cstern_values must contain at least one value")
    if rudder_form_factor is not None and (
            isinstance(rudder_form_factor, bool)
            or not isinstance(rudder_form_factor, (int, float))
            or not math.isfinite(rudder_form_factor) or rudder_form_factor <= 0.0):
        raise ValueError("rudder_form_factor must be a finite number > 0, "
                         f"got {rudder_form_factor!r}")
    tank = load_case_2_1()
    scale = KCS_LPP_M / tank["lpp_m"]
    rho, nu, s0 = tank["rho_kg_m3"], tank["nu_m2_s"], tank["wetted_surface_m2"]
    hull = _model_hull(scale)
    s_hm = hm.wetted_surface_holtrop(hull["lwl"], hull["beam"], hull["draft"],
                                     hull["cb"], hull["cm"], hull["cwp"],
                                     hull["abt"])
    rho_ratio = rho / RHO_SW
    cases = []
    for cstern in cstern_values:
        k1 = hm.form_factor_k1(hull["lwl"], hull["beam"], hull["draft"],
                               hull["cp"], hull["lcb_pct"], cstern)
        points = []
        for fr, ct_efd in tank["points"]:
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
            rapp = (0.0 if rudder_form_factor is None else
                    q * KCS_MODEL_1_RUDDER_WETTED_AREA_M2 * float(rudder_form_factor) * cf)
            rt = k1 * rf + rapp + rw + rb + rtr
            ct = rt / (q * s0)
            points.append({
                "froude_lpp": fr,
                "speed_m_s": v,
                "reynolds_lwl": re,
                "cf_ittc57": cf,
                "cw_holtrop_s": rw / (q * s_hm),
                "cb_bulb_holtrop_s": rb / (q * s_hm),
                "ctr_holtrop_s": rtr / (q * s_hm),
                "rapp_n": rapp,
                "rt_n": rt,
                "ct_holtrop": ct,
                "ct_efd": ct_efd,
                "percent_difference": 100.0 * (ct - ct_efd) / ct_efd,
            })
        cases.append({
            "stern_shape_cstern": cstern,
            "form_factor_1_plus_k1": k1,
            "points": points,
        })
    return {
        "method": ("Holtrop-Mennen 1982 at model scale, without RAPP and RA"
                   if rudder_form_factor is None else
                   "Holtrop-Mennen 1982 at model scale, with rudder RAPP, without RA"),
        "rudder": None if rudder_form_factor is None else {
            "wetted_area_m2": KCS_MODEL_1_RUDDER_WETTED_AREA_M2,
            "form_factor_1_plus_k2": float(rudder_form_factor),
        },
        "scale": scale,
        "model_hull": hull,
        "wetted_surface_holtrop_m2": s_hm,
        "tank": {k: tank[k] for k in ("lpp_m", "rho_kg_m3", "nu_m2_s",
                                      "wetted_surface_m2", "body_condition",
                                      "appendages", "source_url",
                                      "readback_status")},
        "cases": cases,
        "not_established": _not_established(tank["readback_status"],
                                            rudder_form_factor),
        "references": list(hm.REFERENCES) + [
            "CFD Workshop Tokyo 2015, Case 2.1 instructions and vary_Fr_2-1.xls "
            "(rho 999.5 kg/m^3, nu 1.27e-6 m^2/s, S0/Lpp^2 = 0.1803 with rudder)",
        ],
    }
