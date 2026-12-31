# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the riser results exchange module report (#7991)."""

import argparse
import ast
import copy
import hashlib
import html
import json
import os
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/riser_results"
MODULES = ("__init__.py", "__main__.py", "schema.py", "exporter.py", "native.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, a synthetic dynamic extreme case "
        "and a static functional case worked by hand through build_documents, "
        "and the validator's refusals of tampered documents. F1: an integer too "
        "large for a float raised OverflowError from number(), vector() and "
        "final_touchdown(), which the command line does not catch; it is now a "
        "ValueError. F2: a boolean case-row value was read as 1 or 0 by "
        "float(); a true fatigue_stationary_seconds accepted a 1 s history. It "
        "is now refused."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Contact uses line nodes and adjacent stress stations. The exchange checks stress identity and units, strength and fatigue summaries, and station, fibre and sea-state coverage on retry.",
}, {
    "revision": "C", "date": "2026-12-28",
    "change": (
        "Adapters must supply contact nodes even when they coincide with stress stations. "
        "The strength summary checks the contact bounds and records separate stations "
        "for peak utilisation and longitudinal range. Retry rejects obsolete summaries "
        "and checks the range against the fatigue histories when supplied."
    ),
}, {
    "revision": "D", "date": "2026-12-30",
    "change": (
        "Check the FAT80 slope and intercept by name or source and verify the touchdown "
        "bounds. Each fatigue document evaluates one sea state."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in MODULES] + [
    "src/digitalmodel/common/validate.py",
    "src/digitalmodel/structural/rainflow_cycles.py",
    "docs/domains/risers/results-exchange/README.md",
    "docs/domains/risers/results-exchange/basis-v1.md",
    "scripts/reports/build_riser_results_module_report.py",
    "tests/reporting/test_riser_results_module_report.py",
    "tests/riser_results/test_exchange.py",
    "tests/riser_results/test_native.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "read_document": ("JSON file path.", "Document dict; refuses duplicate keys, NaN and Infinity constants and non-object roots."),
    "validate_document": ("Document dict; kind 'strength' or 'fatigue'.", "None on success. Raises ValueError for failed checks listed in section 4."),
    "number": ("Value; label; optional minimum.", "Finite float; refuses booleans, text, non-finite and (F1) out-of-range integers."),
    "text": ("Value; label.", "Nonempty string."),
    "vector": ("Sequence; label; optional length.", "List of finite floats."),
    "ResultsAdapter": ("Protocol.", "read(result_file, case_row, options) returns a snapshot with explicit contact_nodes."),
    "build_documents": ("Snapshot; frozen case row; extraction options; run identity.", "Strength document [m, kN, kN.m, MPa, deg] and optional per-sea fatigue document."),
    "export_results": ("Simulation and input paths; case row; options; output dir; adapter.", "Paths of strength.json and fatigue-<sea>.json, written once with SHA-256 identity."),
    "final_touchdown": ("Arc lengths [m]; clearances [m]; tolerance [m].", "Start of the final grounded tail [m] and earlier contact arcs."),
    "NativeAdapter": ("An injected solver binding.", "Snapshot read from a completed simulation; not exercised here (licensed binding)."),
    "load_adapter": ("-", "NativeAdapter over the licensed binding; imported only when called."),
    "main": ("Command-line arguments: export --sim --case --out [--manifest].", "Exit code 0 or 2; never echoes paths or raw native errors."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a project riser.
CASE = {
    "case_id": "SYN-SCR-1", "outside_diameter_mm": "273.100",
    "wall_thickness_mm": "25.600", "checked_wall_mm": "19.4000",
    "fatigue_stationary_seconds": "3600", "fatigue_seas": "S1;S2",
}
DYNAMIC_OPTIONS = {
    "analysis_type": "dynamic", "load_condition": "extreme",
    "smys_MPa": 450, "design_case_factor": 1.2,
    "load_case": {"id": "synthetic-extreme", "wave": {"toward_deg": 180},
                  "current": {"speed_m_s": 0}, "offset": 0},
    "period_s": [150, 3750], "fibres_deg": [0, 180], "scf": 1.2,
    "sea_state": {"id": "S1", "Hs_m": 2.0, "Tp_s": 7.0,
                  "direction_deg": 180, "occurrence": 0.015},
}
STATIC_OPTIONS = {
    "analysis_type": "static", "load_condition": "functional",
    "smys_MPa": 450, "design_case_factor": 1.0,
    "load_case": {"id": "synthetic-functional", "wave": None,
                  "current": {"speed_m_s": 0}, "offset": 0},
}
RUN = {"input_sha256": "0" * 64, "result_file": "synthetic.sim",
       "date": "2026-12-25T00:00:00Z"}
TOUCHDOWN_KPA = [0, 40000, 10000, 50000, 0]
HANG_OFF_KPA = [0, 20000, 5000, 25000, 0]


def dynamic_snapshot():
    """Synthetic snapshot with coincident node and stress grids (m, kN, kN.m, kPa, deg)."""
    histories = []
    for name, arc, signal in (("hang_off", 0, HANG_OFF_KPA), ("touchdown", 20, TOUCHDOWN_KPA)):
        for fibre, sign in ((0, 1), (180, -1)):
            histories.append({"name": name, "arc_length": arc, "fibre_deg": fibre,
                              "stress": [sign * v for v in signal]})
    return {
        "data_basis": "synthetic", "software": {"name": "synthetic", "version": "report"},
        "units": {"length": "m", "force": "kN", "moment": "kN.m", "stress": "kPa", "angle": "deg"},
        "arc_length": [0, 10, 20, 30],
        "contact_nodes": [0, 10, 20, 30],
        "profiles": {
            "effective_tension": {"static": [2000, 1500, 1000, 500],
                                  "min": [1000, 500, -100, 0], "max": [3000, 2500, 2000, 500]},
            "bending_moment": {"static": [0, 100, 200, 0],
                               "min": [0, 0, 0, 0], "max": [0, 200, 400, 0]},
            "von_mises_stress": {"static": [90000, 100000, 120000, 0],
                                 "min": [80000, 90000, 100000, 0],
                                 "max": [120000, 150000, 180000, 0]},
        },
        "times_s": [150, 1050, 1950, 2850, 3750], "touchdown_arc_length": [20] * 5,
        "earlier_contacts": [[] for _ in range(5)],
        "top_angle": {"static": 10, "history": [8, 12, 10, 11, 9]},
        "hang_off_tension": {"static": 2000, "history": [1800, 2600, 2000, 3000, 2200]},
        "stress_geometry": {"outside_diameter_m": 0.2731, "checked_wall_m": 0.0194},
        "stress_histories": histories,
    }


def static_snapshot():
    snap = dynamic_snapshot()
    for profile in snap["profiles"].values():
        profile["min"] = profile["max"] = None
    snap.update({"times_s": [], "touchdown_arc_length": [20], "earlier_contacts": [[]],
                 "top_angle": {"static": 10, "history": []},
                 "hang_off_tension": {"static": 2000, "history": []},
                 "stress_histories": []})
    return snap


def refusals(strength):
    """Tamper with a valid strength document; each copy must be refused."""
    from digitalmodel.riser_results import validate_document

    def tamper(fn):
        doc = copy.deepcopy(strength)
        fn(doc)
        try:
            validate_document(doc, "strength")
        except ValueError as error:
            return {"refused": True, "message": str(error)}
        return {"refused": False, "message": ""}

    cases = {
        "utilisation at 20 m reduced from 0.5 to 0.4 without the stress": lambda d: d["von_mises_utilisation"].__setitem__(2, 0.4),
        "peak moved to the 10 m station": lambda d: d["max_utilisation"].__setitem__("arc_length_m", 10.0),
        "allowable set to zero": lambda d: d["utilisation_method"].__setitem__("allowable_MPa", 0),
        "touchdown placed between stations (15 m)": lambda d: d["touchdown"].__setitem__("arc_length_m", 15.0),
        "touchdown outside the 20 m sweep": lambda d: d["touchdown"].update(arc_length_m=30, utilisation=0),
        "boolean offset": lambda d: d["load_case"].__setitem__("offset", True),
        "integer beyond float range as offset (F1)": lambda d: d["load_case"].__setitem__("offset", 10**400),
    }
    return [{"check": k, **tamper(fn)} for k, fn in cases.items()]


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.riser_results.exporter import build_documents
    from digitalmodel.structural.rainflow_cycles import count_cycles

    strength, fatigue = build_documents(dynamic_snapshot(), CASE, DYNAMIC_OPTIONS, RUN)
    static, none = build_documents(static_snapshot(), CASE, STATIC_OPTIONS, RUN)
    assert none is None
    return {
        "inputs": {"case_row": CASE, "dynamic_options": DYNAMIC_OPTIONS,
                   "static_options": STATIC_OPTIONS, "run": RUN,
                   "dynamic_snapshot": dynamic_snapshot()},
        "rainflow_touchdown_MPa": [[c.range_value, c.count]
                                   for c in count_cycles([v / 1000 for v in TOUCHDOWN_KPA])],
        "dynamic_strength": strength, "dynamic_fatigue": fatigue, "static_strength": static,
        "refusals": refusals(strength),
    }


def public_names():
    """Public module-level names of the package, read from the source."""
    names = []
    for module in MODULES:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)) and not node.name.startswith("_"):
                names.append(node.name)
    return names


def inventory_rows():
    names = public_names()
    if set(names) != set(INVENTORY) or len(names) != len(set(names)):
        raise ValueError("Public API inventory has drifted from the package source")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def json_text(value):
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def histogram_text(bins):
    return "; ".join("{:.0f} MPa × {:g}".format(b["stress_range_MPa"], b["cycles"]) for b in bins)


def render(data):
    """Render the validated synthetic strength and fatigue results from calculate()."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    s, f, st = data["dynamic_strength"], data["dynamic_fatigue"], data["static_strength"]
    history = "".join(f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
                      for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    station_rows = "".join(
        f"<tr><td>{a:.0f}</td><td>{s['effective_tension_kN'][k]:.1f}</td><td>{s['bending_moment_kNm'][k]:.1f}</td>"
        f"<td>{s['von_mises_stress_MPa'][k]:.1f}</td><td>{s['von_mises_utilisation'][k]:.4f}</td>"
        f"<td>{st['von_mises_stress_MPa'][k]:.1f}</td><td>{st['von_mises_utilisation'][k]:.4f}</td></tr>"
        for k, a in enumerate(s["arc_length_m"]))
    hot_rows = "".join(
        f"<tr><td>{esc(h['name'])}</td><td>{h['arc_length_m']:.0f}</td><td>{h['fibre_deg']:.0f}</td>"
        f"<td>{histogram_text(h['range_histogram'])}</td>"
        f"<td>{h['cycles_per_year']:.1f}</td><td>{h['damage_per_year']:.6e}</td></tr>"
        for h in f["hot_spots"])
    refusal_rows = "".join(
        f"<tr><td>{esc(r['check'])}</td><td>{'refused' if r['refused'] else 'ACCEPTED'}</td>"
        f"<td><code>{esc(r['message'])}</code></td></tr>" for r in data["refusals"])
    rain = "; ".join(f"{r:.0f} MPa × {n:g}" for r, n in data["rainflow_touchdown_MPa"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Riser results exchange module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Riser results exchange module report</h1>
<p>Solver-independent strength and fatigue exchange documents for a riser, and their validator; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic four-station riser snapshot, <code>build_documents</code> gives a peak equivalent-stress utilisation of {s['max_utilisation']['value']:.4f} at {s['max_utilisation']['arc_length_m']:.0f} m ({esc(s['max_utilisation']['location'])}) in the dynamic extreme case, against the screening allowable {s['utilisation_method']['allowable_MPa']:.1f} MPa = (2/3) × 450 MPa × 1.2 [H, S, B]. The static functional case gives {st['max_utilisation']['value']:.4f} against {st['utilisation_method']['allowable_MPa']:.1f} MPa. The FAT80 single-slope screening damage for one sea state at 1.5 % annual occurrence is {f['damage_per_year']:.6e} per year at the touchdown station, a reciprocal of {f['life_years']:.0f} years [H, S, F]. Every value equals the closed form in section 5 to a relative tolerance of 1e-12 [T]. These are screening numbers on assumed factors; no riser is qualified by them.</p>
<p>The code review found two fail-opens, now fixed. F1: an integer too large for a float, such as 10**400, raised <code>OverflowError</code> from <code>number</code>, <code>vector</code> and <code>final_touchdown</code>; the command line catches <code>ValueError</code> but not <code>OverflowError</code>, so the export failed with a traceback. It is now a <code>ValueError</code>. F2: a boolean case-row value was read by <code>float()</code> as 1 or 0, so <code>"fatigue_stationary_seconds": true</code> accepted a 1 s history as a stationary hour. It is now refused. Four further findings are recorded in section 8 without a change in method.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> converts a completed riser simulation into two exchange documents, <code>strength.json</code> and <code>fatigue-&lt;sea&gt;.json</code>, and checks selected fields and calculations in both documents [S]. Its own <a href="../../../domains/risers/results-exchange/README.md">exchange README</a> and <a href="../../../domains/risers/results-exchange/basis-v1.md">screening basis v1</a> record the method and its assumptions [D, B]. This report covers every public module-level name, a dynamic and a static case built from synthetic snapshots, and the validator's refusals. The native adapter needs a licensed binding and is not run here.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The section (273.100 mm outside diameter, 25.600 mm nominal and 19.400 mm checked wall) and the 450 MPa SMYS repeat the example row of screening basis v1, which records them as assumed, not qualified [B].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Stations (arc length from hang-off)</td><td>0, 10, 20, 30</td><td>m</td><td>[H]</td></tr>
<tr><td>Equivalent stress, static / dynamic maximum</td><td>90, 100, 120, 0 / 120, 150, 180, 0</td><td>MPa (entered in kPa)</td><td>[H]</td></tr>
<tr><td>SMYS; basic factor; C<sub>f</sub> extreme, functional</td><td>450; 2/3; 1.2, 1.0</td><td>MPa; -; -</td><td>[B] assumed, based on previous experience</td></tr>
<tr><td>Signed longitudinal stress, touchdown 20 m, fibre 0°</td><td>0, 40, 10, 50, 0</td><td>MPa (entered in kPa)</td><td>[H]; fibre 180° is its negative</td></tr>
<tr><td>Signed longitudinal stress, hang-off 0 m, fibre 0°</td><td>0, 20, 5, 25, 0</td><td>MPa</td><td>[H]; fibre 180° is its negative</td></tr>
<tr><td>Recorded period; stationary duration required</td><td>150 to 3750; 3600</td><td>s</td><td>[H]</td></tr>
<tr><td>Sea-state annual occurrence; year basis</td><td>0.015; 8760</td><td>-; h</td><td>[H]; [S] 8760 h module constant</td></tr>
<tr><td>S-N curve: range at 2 × 10⁶ cycles; slope m; SCF</td><td>80; 3; 1.2</td><td>MPa; -; -</td><td>[F] FAT80, section 3.2.1 / Figure 16; SCF [H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Strength: the governing equivalent stress at each station is the larger of the static value and the dynamic maximum. Utilisation u = σ<sub>eq</sub> / σ<sub>a</sub> with σ<sub>a</sub> = C<sub>f</sub> × (2/3) × SMYS, the legacy WSD form labelled in the repository strategy for API RP 2RD [S, B]. The peak station is labelled hang-off at 0 m, touchdown at any other station in the swept zone including its bounding stress stations, and span otherwise. Units are converted by SI prefix (kPa × 0.001 = MPa) [S].</p>
<p>Fatigue: each touchdown and hang-off history at each fibre is rainflow counted with <code>structural/rainflow_cycles</code> into a range histogram. Annual damage D = Σ n<sub>i</sub> (SCF × S<sub>i</sub>)<sup>m</sup> / a × (8760 × 3600 / T) × p, with a = 2 × 10⁶ × 80<sup>m</sup>, m = 3, T the recorded duration and p the annual occurrence. The governing damage is the largest station damage; its reciprocal is reported as a benchmark life, not a service life [S, F].</p>
<p><code>validate_document</code> checks envelope ordering, each stress-to-allowable ratio, the peak value and station, each hot spot’s annual cycle count and damage from its histogram, and reciprocal life [S]. It checks the recorded touchdown bounds against the grid and selects the largest utilisation in the zone, including both stations bracketing contact. In Table 4 both contact bounds are 20 m. The validator rejects a summary moved to 10 m even with the correct local utilisation of 150 / 360 [T]. The separate <code>stress_range_arc_m</code> locates the largest longitudinal range. Retry requires both contact and range fields and checks that range against the fatigue histories when available.</p>
<p>For the 20 m contact bounds, reporting 30 m with zero utilisation also fails [T].</p>
<p>Validation and export retry enforce the FAT80 slope and intercept when either the curve name or its source contains <code>FAT80</code> or <code>FAT class 80</code>. The source can also identify the paper [F] by DOI <code>10.1016/j.matdes.2015.04.046</code> or either Strathprints address, <code>strathprints.strath.ac.uk/52862</code> or <code>strathprints.strath.ac.uk/id/eprint/52862</code>. Matching ignores case and excludes longer class numbers, record numbers and DOI endings with extra digits. Spaces, punctuation and underscores may separate FAT and 80. Adjacent letters are allowed, as in <code>IIWFAT80</code> and <code>FAT80MPa</code>.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public module-level names of the package; <code>__all__</code> exports <code>read_document</code> and <code>validate_document</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Strength, dynamic extreme: σ<sub>a</sub> = 450 × 2/3 × 1.2 = 360 MPa. Governing σ<sub>eq</sub> = max(90, 120), max(100, 150), max(120, 180), max(0, 0) = 120, 150, 180, 0 MPa; u = 0.3333, 0.4167, 0.5000, 0. The peak 0.5 is at 20 m, the final touchdown station, so it is labelled touchdown. Static functional: σ<sub>a</sub> = 450 × 2/3 × 1.0 = 300 MPa; u = 0.3000, 0.3333, 0.4000, 0 [H].</p>
<p>Rainflow, touchdown fibre 0°: reversals 0, 40, 10, 50, 0 MPa. The inner pair 40 to 10 closes one full cycle of range 30 MPa; the residue 0, 50, 0 gives two half cycles of 50 MPa. The API gives {esc(rain)}; the fibre at 180° is the negative signal and gives the same ranges [H, S]. Histogram: 30 MPa × 1 and 50 MPa × 1 per 3600 s.</p>
<p>Damage, touchdown: a = 2 × 10⁶ × 80³ = 1.024 × 10¹². Per record: (1.2 × 30)³ + (1.2 × 50)³ = 46 656 + 216 000 = 262 656, divided by a = 2.565 × 10⁻⁷. Annual multiplier 8760 × 3600 / 3600 × 0.015 = 131.4. D = 262 656 × 131.4 / 1.024 × 10¹² = 3.370410 × 10⁻⁵ per year; 1 / D = 29 670 years. Hang-off: (1.2 × 15)³ + (1.2 × 25)³ = 5832 + 27 000 = 32 832, D = 32 832 × 131.4 / 1.024 × 10¹² = 4.213013 × 10⁻⁶ per year. Annual cycles at each hot spot: 2 × 131.4 = 262.8 [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_riser_results_module_report.py</code> asserts the section 5 closed forms against the committed <a href="results.json">results.json</a> and a fresh API replay, checks that a 0.1 % change in damage fails the oracle, that every tampered document in Table 6 is refused, rebuilds the report byte for byte and checks the manifest digests. <code>tests/riser_results/test_exchange.py</code> pins F1 and F2; it and <code>tests/riser_results/test_native.py</code> also cover the exporter and native adapter with synthetic bindings [T]. The comparator class is closed-form hand calculation of the exporter's own arithmetic; no native solver run, measured response or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Arc [m]</th><th>T<sub>e</sub> max [kN]</th><th>M max [kN.m]</th><th>σ<sub>eq</sub> dynamic [MPa]</th><th>u extreme [-]</th><th>σ<sub>eq</sub> static [MPa]</th><th>u functional [-]</th></tr></thead><tbody>{station_rows}</tbody></table>
<p class="caption">Table 4. Strength documents by station; allowable 360.0 MPa (extreme) and 300.0 MPa (functional).</p>
<p>Top angle: static {s['top_angle_deg']['static']:.1f}°, dynamic {s['top_angle_deg']['dynamic_min']:.1f}° to {s['top_angle_deg']['dynamic_max']:.1f}° from vertical. Hang-off tension: static {s['hang_off_tension_kN']['static']:.1f} kN, dynamic maximum {s['hang_off_tension_kN']['dynamic_max']:.1f} kN. Touchdown stress range {s['touchdown']['stress_range_MPa']:.1f} MPa at {s['touchdown']['stress_range_arc_m']:.0f} m on fibre {s['touchdown']['fibre_deg']:.0f}° [S].</p>
<table><thead><tr><th>Hot spot</th><th>Arc [m]</th><th>Fibre [°]</th><th>Range histogram per record</th><th>Cycles per year</th><th>Damage per year</th></tr></thead><tbody>{hot_rows}</tbody></table>
<p class="caption">Table 5. Fatigue document hot spots for sea state S1; governing damage {f['damage_per_year']:.6e} per year.</p>
<table><thead><tr><th>Tampered strength document</th><th>Validator</th><th>Message</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 6. Validator outcomes on copies of the Table 4 extreme document, each with one change.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>number</code> called <code>math.isfinite</code> and <code>float</code> on an integer such as 10**400, which raise <code>OverflowError</code>. Inside <code>validate_document</code> and <code>build_documents</code> it was converted to <code>ValueError</code>, but <code>final_touchdown</code> in the native adapter and the command line's handler (which lists ValueError, KeyError, TypeError, OSError and ImportError) did not catch it. <code>number</code> now raises <code>ValueError</code> [S, T].</li>
<li><b>F2, fixed.</b> <code>_row_float</code> read case-row values with <code>float()</code>, so a JSON <code>true</code> became 1.0: a 1 mm diameter, or a 1 s minimum stationary duration that let a short history pass as an hour. Booleans and out-of-range integers are now refused; text such as "273.100" and numbers are still accepted [S, T].</li>
<li><b>F3, open.</b> The design-case factors 1.0 and 1.2 and the 450 MPa example SMYS are recorded as assumed, based on previous experience, in screening basis v1; no standard clause establishes them [B]. Utilisations here are screening values only.</li>
<li><b>F4, open.</b> The FAT80 curve is one slope with no endurance limit, no thickness correction (factor 1.0) and an assumed SCF; seawater or cathodic-protection curves are not offered. Damage is air-equivalent benchmark damage [S, F].</li>
<li><b>F5, open.</b> Fatigue covers one sea state per document; summing seas at the same station and fibre is left to the consumer, and buoyancy transitions, hog and sag are listed as not evaluated [S].</li>
<li><b>F6, open.</b> The native adapter converts nothing it cannot read back as SI, but the quantities it reads (equivalent stress basis, wall used for stress) are reconciled only by the frozen section check; engineering qualification of a native read-back is not established [S, D].</li>
<li>NOT_EVALUATED: any native solver run, wall-thickness or burst/collapse code check, combined-loading code check, VIV fatigue, multi-sea fatigue summation and service life.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F4 need a reviewed design basis before the documents can support a design decision: cited design-case factors and an S-N curve with environment, thickness and SCF basis. A multi-sea aggregation function, reading per-sea fatigue documents and summing damage at identical station and fibre, is recommended as the next slice because the documents already carry the identities it needs. A native read-back against a qualified reference model would close F6.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[B] <a href="../../../domains/risers/results-exchange/basis-v1.md">Results-exchange screening basis, version 1</a>, sections "Strength screening inputs" and "Fatigue screening inputs".</li>
<li>[F] <a href="https://strathprints.strath.ac.uk/52862/">Toumpis et al., section 3.2.1 and Figure 16</a> give the IIW FAT80 comparison at 80 MPa and 2 × 10⁶ cycles with slope m = 3. Extending that single slope across all stress ranges is a screening assumption [B].</li>
<li>[D] <a href="../../../domains/risers/results-exchange/README.md">Riser results exchange README</a>.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h2>Continual improvement</h2>
<p>Verify contact and the two governing stations against licensed native results across mesh and fibre refinements.</p>
<p>Assign stable curve identifiers in a future exchange format so that benchmark checks can follow a curve across display name changes.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Riser results exchange module report

The [module report](index.html) reviews `src/digitalmodel/riser_results`, works
a synthetic dynamic extreme case and a static functional case by hand through
`build_documents` (equivalent-stress utilisation, rainflow histogram and FAT80
screening damage), and shows the validator refusing tampered documents. It
records two fixed fail-opens (F1 integer overflow, F2 boolean case-row values)
and four open findings. The values are screening numbers on assumed factors.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_results_module_report.py --output-dir docs/reports/modules/riser_results
```

The builder uses the public package and its NumPy dependency. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_results_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare the synthetic examples with licensed readback across mesh refinements.
"""


def _check_destination(directory, names):
    """Only replace intact artifacts from an earlier build of this report."""
    manifest = directory / "manifest.json"
    targets = [manifest, *(directory / name for name in names)]
    if directory.is_symlink() or any(path.is_symlink() for path in targets):
        raise ValueError("--output-dir cannot use symlinks for the report or its files")
    existing = [path for path in targets if path.exists()]
    if not existing:
        return
    if not manifest.is_file() or any(not p.is_file() or p.stat().st_nlink != 1 for p in existing):
        raise ValueError("--output-dir contains unverified report files")
    try:
        previous = json.loads(manifest.read_text(encoding="utf-8"))
        if (previous["schema_version"] != 1 or not isinstance(previous["sources"], dict)
                or Path(__file__).resolve().relative_to(ROOT).as_posix() not in previous["sources"]
                or not isinstance(previous["artifacts"], dict) or set(previous["artifacts"]) != set(names)):
            raise ValueError
        for path in existing:
            if path != manifest and hashlib.sha256(path.read_bytes()).hexdigest() != previous["artifacts"][path.name]:
                raise ValueError
    except (KeyError, TypeError, ValueError) as exc:
        raise ValueError("--output-dir contains unrelated or modified report files") from exc


def build(output_dir):
    """Write to a nonblank text path (str or PathLike) distinct from the working directory.

    Existing components must be directories and each `..` must have an existing parent.
    The destination cannot be a symlink. Only intact report artifacts may be replaced.
    """
    # Keep the path as given. Non-strict resolve() can erase a missing
    # component before ".." and redirect writes through a broken link.
    output_dir = Path(output_dir)
    if not str(output_dir).strip() or "\0" in str(output_dir):
        raise ValueError("--output-dir must be a nonblank directory path without NUL")
    for part in (output_dir, *output_dir.parents):
        if part.name == ".." and not part.parent.is_dir():
            raise ValueError("--output-dir cannot traverse an unresolved directory")
        if os.path.lexists(part) and not part.is_dir():
            raise ValueError("--output-dir contains a broken link or a non-directory")
    # samefile() alone misses a link that reports its own file ID (seen on a
    # mounted-VHD Windows profile); strict resolve() of an existing path does not.
    if output_dir.exists() and (output_dir.samefile(".")
                                or output_dir.resolve(strict=True) == Path.cwd().resolve(strict=True)):
        raise ValueError("--output-dir cannot be the working directory")
    data = calculate()
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    _check_destination(output_dir, outputs)
    output_dir.mkdir(parents=True, exist_ok=True)
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
