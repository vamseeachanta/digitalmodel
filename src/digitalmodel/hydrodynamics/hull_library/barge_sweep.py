# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Parametric barge sweep: weight, hydrostatics, GM and Capytaine RAOs per variant (#5908).

The RAO step reuses ``parametric_rao_pilot.solve_case`` unchanged. The box
mass equals the displacement at the stated draft; the centre of gravity and
roll gyradius come from the loading condition of ``barge_structure``.
Roll RAOs are potential-flow only: no viscous roll damping is added, so the
roll peak is bounded by radiation damping and by the frequency grid alone.
"""

from __future__ import annotations

import csv
import html
import json
import math
import time
from dataclasses import asdict
from pathlib import Path

import numpy as np

from . import barge_structure as bs

ROLL_GYRADIUS_FRACTION_B = 0.35  # assumed; typical loaded deck barge
PITCH_YAW_GYRADIUS_FRACTION_L = 0.25  # assumed
PANEL_SIZE_M = 1.25  # assumed target panel edge; draft split in four
OMEGA_RAD_S = [round(0.2 + 0.05 * i, 2) for i in range(37)]  # 0.20-2.00 rad/s
HEADINGS_DEG = [0, 90]  # wave propagation along +x (head/following) and beam


REFERENCE_FIELDS = ("name", "type", "source", "length_m", "beam_m", "depth_m", "draft_m", "lightship_t")


def weight_check(references, **overrides):
    """Estimate vs published lightship for each reference; ratio published/estimate.

    A reference missing a field, or with a non-finite or non-positive lightship,
    raises ``ValueError`` naming the reference and the field.
    """
    rows = []
    if not references:
        raise ValueError("weight_check needs at least one reference")
    for ref in references:
        missing = [k for k in REFERENCE_FIELDS if k not in ref]
        if missing:
            raise ValueError(f"reference {ref.get('name', '?')!r} lacks {', '.join(missing)}")
        light = ref["lightship_t"]
        if isinstance(light, bool) or not isinstance(light, (int, float, np.integer, np.floating)) \
                or not math.isfinite(light) or light <= 0:
            raise ValueError(f"reference {ref['name']!r}: lightship_t must be a finite positive number")
        light = float(light)
        inp = bs.BargeInput(ref["length_m"], ref["beam_m"], ref["depth_m"], ref["draft_m"], **overrides)
        est = bs.estimate(inp)
        estimate = est.weights_t["lightship"]  # displayed
        ratio = float(light) / est.lightship_exact_t  # unrounded; summary uses this
        rows.append({"name": ref["name"], "length_m": ref["length_m"], "beam_m": ref["beam_m"],
                     "depth_m": ref["depth_m"], "published_lightship_t": float(light),
                     "estimated_lightship_t": estimate, "band_low_t": est.weight_band_t[0],
                     "band_high_t": est.weight_band_t[1],
                     "ratio_published_to_estimate": round(ratio, 3), "_ratio": ratio,
                     # Unrounded limits: the displayed 359.3 t must not admit 359.29 t above 359.272 t.
                     "within_band": bool(est.weight_band_exact_t[0] <= light <= est.weight_band_exact_t[1]),
                     "type": ref["type"], "source": ref["source"]})
    # Mean, extremes and errors from unrounded ratios; only the outputs are rounded.
    ratios = np.array([r.pop("_ratio") for r in rows])
    errors = 1 / ratios - 1  # (estimate - published) / published
    summary = {"n": len(rows), "mean_ratio": round(float(ratios.mean()), 3),
               "min_ratio": round(float(ratios.min()), 3), "max_ratio": round(float(ratios.max()), 3),
               "mean_error_pct": round(float(errors.mean() * 100), 1),
               "rms_error_pct": round(float(np.sqrt((errors ** 2).mean()) * 100), 1),
               "all_within_band": all(r["within_band"] for r in rows)}
    return rows, summary


def pilot_basis(inp: bs.BargeInput, loading):
    """Pilot basis for one box variant with the loading's KG and assumed gyradii."""
    zg = loading["kg_m"] - inp.draft_m  # above the waterline
    return {
        "box_gyradii_m": [ROLL_GYRADIUS_FRACTION_B * inp.beam_m,
                          PITCH_YAW_GYRADIUS_FRACTION_L * inp.length_m,
                          PITCH_YAW_GYRADIUS_FRACTION_L * inp.length_m],
        "reference_dimensions_m": [inp.length_m, inp.beam_m, inp.draft_m],
        "cog_draft_fraction": zg / inp.draft_m,
        "gravity_m_s2": bs.GRAVITY_M_S2,
        "rho_kg_m3": bs.SEAWATER_DENSITY_T_M3 * 1000,
        "water_depth_m": 500.0,  # assumed deep water
        "omega_rad_s": OMEGA_RAD_S,
        "heading_deg": HEADINGS_DEG,
        "irregular_frequency_lower_fraction": -0.01,
        "irregular_frequency_upper_fraction": 0.03,
    }


def box_case(inp: bs.BargeInput, case_id):
    res = [max(2, math.ceil(inp.length_m / PANEL_SIZE_M)), max(2, math.ceil(inp.beam_m / PANEL_SIZE_M)), 4]
    return {"case_id": case_id, "form": "box", "length_m": inp.length_m, "beam_m": inp.beam_m,
            "draft_m": inp.draft_m, "box_resolution": res, "ship_target_panels": 0}


def run_rao(inp: bs.BargeInput, loading, scratch: Path, case_id):
    """Solve one variant with the existing Capytaine pilot; return roll and heave peaks."""
    from . import parametric_rao_pilot as pilot

    scratch.mkdir(parents=True, exist_ok=True)
    basis = pilot_basis(inp, loading)
    criteria = scratch / f"{case_id}-criteria.json"
    pilot.write_json(criteria, {"purpose": "barge sweep #5908", "basis": basis})
    receipt = pilot.freeze_criteria(criteria, scratch / f"{case_id}-run.jsonl")
    case = box_case(inp, case_id)
    record = pilot.solve_case(case, basis, scratch, receipt)
    response = np.asarray(record["rao_real"]) + 1j * np.asarray(record["rao_imag"])
    omega = np.asarray(record["omega_rad_s"])
    keep = np.ones(len(omega), bool)
    keep[list(pilot.masked_indices(record))] = False
    beam = record["heading_deg"].index(90)
    roll = np.rad2deg(np.abs(response[:, beam, 3]))
    heave = np.abs(response[:, beam, 2])
    i_roll = int(np.argmax(np.where(keep, roll, -1)))
    i_heave = int(np.argmax(np.where(keep, heave, -1)))
    return {"panels": record["panel_count"], "solver_version": record["solver_version"],
            "roll_peak_deg_per_m": round(float(roll[i_roll]), 2), "roll_peak_omega_rad_s": float(omega[i_roll]),
            "heave_peak_m_per_m": round(float(heave[i_heave]), 3), "heave_peak_omega_rad_s": float(omega[i_heave]),
            "masked_points": int((~keep).sum()),
            "roll_deg_per_m": [round(float(v), 4) for v in roll], "omega_rad_s": omega.tolist()}


def run_sweep(lengths, beam, depth, draft, scratch: Path, rao=True, rao_budget_s=600.0, **kwargs):
    """Run every variant; RAOs stop for later variants if one exceeds ``rao_budget_s``."""
    rows = []
    for length in lengths:
        start = time.perf_counter()
        inp = bs.BargeInput(length, beam, depth, draft, **kwargs)
        est = bs.estimate(inp)
        lc = bs.loading_condition(inp, est)
        t_struct = time.perf_counter() - start
        row = {"length_m": length, "beam_m": beam, "depth_m": depth, "draft_m": draft,
               "bottom_mm": est.plates_mm["bottom"], "side_mm": est.plates_mm["side"],
               "deck_mm": est.plates_mm["deck"], "parts": est.part_count["total"],
               "steel_t": est.weights_t["steel"], "lightship_t": est.weights_t["lightship"],
               "band_low_t": est.weight_band_t[0], "band_high_t": est.weight_band_t[1],
               "hull_girder_utilisation": est.hull_girder["utilisation"],
               "displacement_t": lc["displacement_t"], "deck_cargo_t": lc["deck_cargo_t"],
               "kg_m": lc["kg_m"], "gm_m": lc["gm_m"], "structure_s": round(t_struct, 3)}
        if rao:
            t0 = time.perf_counter()
            result = run_rao(inp, lc, scratch, f"barge_l{int(round(length * 10)):04d}")
            row.update({k: v for k, v in result.items() if not isinstance(v, list)})
            row["rao_s"] = round(time.perf_counter() - t0, 1)
            row["_roll_curve"] = {"omega_rad_s": result["omega_rad_s"], "roll_deg_per_m": result["roll_deg_per_m"]}
            if row["rao_s"] > rao_budget_s:
                rao = False
        row["wall_s"] = round(time.perf_counter() - start, 1)
        rows.append(row)
    return rows


CSV_COLUMNS = ["length_m", "beam_m", "depth_m", "draft_m", "bottom_mm", "side_mm", "deck_mm", "parts",
               "steel_t", "lightship_t", "band_low_t", "band_high_t", "hull_girder_utilisation",
               "displacement_t", "deck_cargo_t", "kg_m", "gm_m", "panels", "roll_peak_deg_per_m",
               "roll_peak_omega_rad_s", "heave_peak_m_per_m", "heave_peak_omega_rad_s", "masked_points",
               "rao_s", "wall_s"]


def write_csv(rows, path: Path):
    with Path(path).open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=CSV_COLUMNS, extrasaction="ignore", lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


def _table(rows, columns):
    head = "".join(f"<th>{html.escape(c)}</th>" for c in columns)
    body = "".join("<tr>" + "".join(f"<td>{html.escape(str(r.get(c, '')))}</td>" for c in columns) + "</tr>"
                   for r in rows)
    return f"<table><thead><tr>{head}</tr></thead><tbody>{body}</tbody></table>"


def write_html(rows, checks, check_summary, hydro_checks, example, path: Path, meta):
    style = ("body{font-family:sans-serif;max-width:1200px;margin:2em auto}table{border-collapse:collapse;"
             "margin:1em 0}td,th{border:1px solid #bbb;padding:3px 6px;font-size:13px;text-align:right}"
             "caption{caption-side:bottom;font-size:12px;text-align:left}")
    parts = [f"<!doctype html><html><head><meta charset='utf-8'><title>Barge sweep #5908</title>"
             f"<style>{style}</style></head><body>",
             "<h1>Parametric barge sweep (#5908)</h1>",
             f"<p><b>{html.escape(meta['answer'])}</b></p>",
             "<h2>Sweep</h2>", _table(rows, CSV_COLUMNS),
             f"<p>{html.escape(meta['sweep_note'])}</p>",
             "<h2>Weight check against published lightship weights</h2>",
             _table(checks, ["name", "length_m", "beam_m", "depth_m", "published_lightship_t",
                             "estimated_lightship_t", "ratio_published_to_estimate", "within_band", "type",
                             "source"]),
             f"<p>Scatter: {html.escape(json.dumps(check_summary))}</p>",
             "<h2>Hydrostatics: panel mesh against closed-form box</h2>",
             _table(hydro_checks, list(hydro_checks[0])),
             "<h2>Example scantlings (first variant)</h2>",
             _table(example["members"], ["name", "clause", "required_sm_cm3", "section", "provided_sm_cm3",
                                         "area_cm2"]),
             _table(example["plate_list"], list(example["plate_list"][0])),
             "<h2>Assumptions</h2><ul>"
             + "".join(f"<li><b>{html.escape(k)}</b>: {html.escape(v)}</li>" for k, v in bs.ASSUMPTIONS.items())
             + "</ul>",
             f"<p>Rule: {html.escape(bs.RULE)}. Clause numbers and values are cited; no rule text is "
             "reproduced. Screening result for early design; scantlings are indicative until checked "
             "against the rules by a qualified engineer.</p></body></html>"]
    Path(path).write_text("\n".join(parts) + "\n", encoding="utf-8")


def hydrostatic_check(inp: bs.BargeInput):
    """Compare the pilot's box panel mesh with closed-form V, KB, BMt, BMl and Awp."""
    from .parametric_rao_pilot import geometry

    vertices, panels = geometry(box_case(inp, "check"))
    vertices = np.asarray(vertices)
    numeric = bs.mesh_hydrostatics(vertices, panels)
    closed = bs.box_hydrostatics_closed_form(inp.length_m, inp.beam_m, inp.draft_m)
    row = {"length_m": inp.length_m}
    worst = 0.0
    for key in closed:
        row[f"{key} closed"] = round(closed[key], 4)
        row[f"{key} mesh"] = round(numeric[key], 4)
        worst = max(worst, abs(numeric[key] - closed[key]) / abs(closed[key]))
    row["max_rel_diff"] = f"{worst:.1e}"
    return row, worst


def to_json(obj):
    return json.loads(json.dumps(obj, default=lambda o: asdict(o)))
