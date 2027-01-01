# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea/riser_study module report (#7989)."""

import argparse
import ast
from copy import deepcopy
import hashlib
import html
import json
import os
from pathlib import Path
import re
import stat
import tempfile

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/riser_study"
OUT = "docs/reports/modules/riser_study"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review of results_exchange and riser_strength_runs, a "
        "twelve-case synthetic export batch worked by hand (U1 0.880 governing, wall delta "
        "-25.000 %, excursion ratio 0.300, SLWR/SCR touchdown delta -25.000 %). Fix F1: "
        "build_strength accepted a boolean touchdown window and raised TypeError for a text "
        "or None window or a reference pair that is not text. Fix F2: validate_result raised "
        "TypeError for an unhashable result kind and portable_path for a value that is not "
        "text; each is now ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": "Check touchdown samples within 1e-9 m and retain three decimals or more for screening ratios.",
},
    {"revision": "C", "date": "2026-12-27",
     "change": "Validate exported angles and tensions, preserve exceedances and show gaps in touchdown ratios. Withhold reports during CSV replacement and retain backups if rollback fails."}]
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", "results_exchange.py", "results_exchange.schema.json",
    "riser_strength_runs.py", "plotting.py", "riser_configuration_plot.py", "README.md",
)] + [
    "scripts/reports/build_riser_study_module_report.py",
    "tests/reporting/test_riser_study_module_report.py",
    "tests/subsea/riser_study/test_riser_study_inputs_7989.py",
    "tests/subsea/riser_study/test_riser_study.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "results_exchange.py": {
        "portable_path": ("Provenance path text.", "The path, or ValueError for an absolute, Windows, dotted or non-text path."),
        "validate_result": ("Mapping; kind 'strength' or 'fatigue'.", "The mapping unchanged after schema, finite-number and cross-field checks."),
        "load_result": ("JSON path; kind.", "The validated mapping read from the file."),
    },
    "riser_strength_runs.py": {
        "build_strength": ("Export folder; output folder; reference pair R08..R12-W1/W2; touchdown window [m].",
                           "SVG, CSV and Markdown artifacts, tokens.json and manifest.json for twelve cases."),
        "main": ("Command-line arguments.", "As build_strength."),
    },
    "plotting.py": {
        "element": ("SVG tag, attributes.", "XML element (inventoried, not worked)."),
        "label": ("Text.", "Display label (inventoried, not worked)."),
        "row": ("Token, case, series, x, y, units, source.", "One figure data row (inventoried, not worked)."),
        "write_json": ("Path; value.", "Stable JSON file (inventoried, not worked)."),
        "render_artifact": ("Output folder; token; rows; titles.", "SVG, CSV and manifest rows (inventoried, not worked)."),
        "render_table": ("Output folder; token; rows; title.", "Markdown and CSV table (inventoried, not worked)."),
    },
    "riser_configuration_plot.py": {
        "build_configuration": ("Geometry JSON; output folder; reference pair.", "SCH-01 schematic (inventoried, not worked)."),
        "main": ("Command-line arguments.", "As build_configuration."),
    },
}
# [H] ASSUMED synthetic export pattern of tests/subsea/riser_study/test_riser_study.py;
# not a solver result, a project case or a standard value.
INPUTS = {
    "smys_mpa": 450, "extreme_allowable_mpa": 360.0, "excursion_limit_deg": 10.0,
    "arc_length_m": [0, 50, 100],
    "static_fibre_mpa": {"inner": [120, 180, 150], "outer": [110, 210, 130]},
    "dynamic_max_fibre_mpa": {"inner": [144, 216, 180], "outer": [180, 288, 200]},
    "wall_scale": {"W1": 1.0, "W2": 0.75}, "slwr_scale": 1.1,
    "touchdown_range_mpa": {"SCR": 12, "SLWR": 9}, "w2_range_scale": 0.8,
    "dynamic_min_tension_kn": {"SCR": [110, 80, -2], "SLWR": [100, 70, 60]},
    "top_angle_deg": {"static": "10 + offset/90", "dynamic_min": 8, "dynamic_max": 13},
    "reference_angle_deg": 10, "reference_pair": "R08-W1", "touchdown_window_m": 50,
    "offsets_m": [-90, 0, 90], "directions_deg": [0, 180],
}
BASE = {
    "case_id": "R08-W1-SCR",
    "software": {"name": "synthetic", "version": "fixture"},
    "load_case": {"id": "synthetic-extreme", "wave": {"Hs_m": 0},
                  "current": {"speed_m_s": 0}, "offset": {"x_m": 0, "y_m": 0}},
    "arc_length_m": [0, 50, 100],
    "effective_tension_kN": [120, 90, 70],
    "bending_moment_kNm": [0, 2, 1],
    "von_mises_utilisation": [0.4, 0.6, 0.5],
    "method": "ASSUMED synthetic uniaxial von Mises stress / allowable",
    "allowable": {"value": 100, "unit": "MPa", "source": "ASSUMED synthetic"},
    "max_utilisation": {"value": 0.6, "arc_length_m": 50, "location": "touchdown"},
    "touchdown": {"arc_length_m": 50, "utilisation": 0.6, "stress_range_MPa": 12},
    "top_angle_deg": {"static": 10, "dynamic_min": 8, "dynamic_max": 13},
    "hang_off_tension_kN": {"static": 120, "dynamic_max": 140},
    "run": {"input_sha256": "a" * 64, "result_file": "exports/synthetic.json", "date": "2026-10-26"},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def record(size, wall, kind, condition, dynamic, offset, direction):
    """One ASSUMED export with independent fibre stresses and load histories."""
    i = INPUTS
    data = deepcopy(BASE)
    data["case_id"] = f"R{size}-W{wall}-{kind}"
    data["load_case"]["id"] = f"{condition}-{dynamic}-{offset}-{direction}"
    data["load_case"]["wave"]["direction_deg"] = direction
    data["load_case"]["offset"]["x_m"] = offset
    scale = i["wall_scale"][f"W{wall}"] * (i["slwr_scale"] if kind == "SLWR" else 1)
    fibres = {f: [v * scale for v in vals] for f, vals in i["static_fibre_mpa"].items()}
    extreme = {f: [v * scale for v in vals] for f, vals in i["dynamic_max_fibre_mpa"].items()}
    minimum = list(i["dynamic_min_tension_kn"][kind])
    data["top_angle_deg"]["static"] = 10 + offset / 90
    data["touchdown"]["stress_range_MPa"] = (
        i["touchdown_range_mpa"][kind] * (i["w2_range_scale"] if wall == "2" else 1) if dynamic else 0)
    data["screening"] = {
        "condition": condition, "dynamic": dynamic, "qualified": True,
        "u1": {"method": "API RP 2RD", "smys_MPa": i["smys_mpa"],
               "stress_MPa": {"static": fibres, "dynamic_max": extreme if dynamic else None}},
        "tension_envelope_kN": {"dynamic_min": minimum if dynamic else None,
                                "dynamic_max": [140, 110, 90] if dynamic else None},
        "hang_off_dynamic_min_kN": minimum[0] if dynamic else None,
        "excursion_reference_deg": i["reference_angle_deg"], "excursion_limit_deg": i["excursion_limit_deg"],
        "static_check": ({"analytical": {"top_tension_kN": 100, "top_angle_deg": 9, "touchdown_x_m": 99},
                          "software_touchdown_x_m": 100, "basis": "ASSUMED synthetic catenary"}
                         if condition == "functional" else None),
        "api_rp_1111": {"in_scope": True, "method": "ASSUMED exported combined-loading check",
                        "reason": "ASSUMED synthetic history",
                        "checks": [{"arc_length_m": 50, "utilisation": 0.4 * scale, "check": "combined loading"}]},
    }
    return data


def write_batch(results):
    """Twelve cases: nominal functional, six static extremes and two nominal dynamics."""
    i = INPUTS
    for size in ("08", "10", "12"):
        for wall in ("1", "2"):
            for kind in ("SCR", "SLWR"):
                conditions = [("functional", False, 0, 0)]
                conditions += [("extreme", False, x, d) for x in i["offsets_m"] for d in i["directions_deg"]]
                conditions += [("extreme", True, 0, d) for d in i["directions_deg"]]
                for condition, dynamic, offset, direction in conditions:
                    data = record(size, wall, kind, condition, dynamic, offset, direction)
                    folder = results / data["case_id"] / data["load_case"]["id"]
                    folder.mkdir(parents=True)
                    (folder / "strength.json").write_text(json.dumps(data), encoding="utf-8")


def _refusal(call):
    try:
        call()
    except (TypeError, ValueError) as exc:
        return f"{type(exc).__name__}: {exc}"
    return "accepted"


def calculate():
    """Run the public API on the synthetic batch in a temporary folder."""
    from digitalmodel.subsea.riser_study.results_exchange import portable_path, validate_result
    from digitalmodel.subsea.riser_study.riser_strength_runs import build_strength

    i = INPUTS
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        write_batch(tmp / "results")
        manifest = build_strength(tmp / "results", tmp / "out", reference_pair=i["reference_pair"],
                                  touchdown_window_m=i["touchdown_window_m"])
        tokens = {t["id"]: t["value"] for t in json.loads((tmp / "out/tokens.json").read_text(encoding="utf-8"))
                  if t["id"].startswith("V-")}
        artifacts = sorted(a["id"] for a in manifest["artifacts"])
        sta = next(r for a in manifest["artifacts"] if a["id"] == "TAB-STA-01" for r in a["rows"]
                   if r["case_id"] == "R08-W1-SCR" and r["measure"] == "top_tension")
        empty = tmp / "empty"
        empty.mkdir()
        refusals = {
            "touchdown_window_m True": _refusal(lambda: build_strength(
                empty, tmp / "x", reference_pair="R08-W1", touchdown_window_m=True)),
            "touchdown_window_m '50'": _refusal(lambda: build_strength(
                empty, tmp / "x", reference_pair="R08-W1", touchdown_window_m="50")),
            "touchdown_window_m 0": _refusal(lambda: build_strength(
                empty, tmp / "x", reference_pair="R08-W1", touchdown_window_m=0)),
            "reference_pair None": _refusal(lambda: build_strength(
                empty, tmp / "x", reference_pair=None, touchdown_window_m=50)),
            "reference_pair R14-W1": _refusal(lambda: build_strength(
                empty, tmp / "x", reference_pair="R14-W1", touchdown_window_m=50)),
            "validate_result kind ['strength']": _refusal(lambda: validate_result({}, ["strength"])),
            "portable_path None": _refusal(lambda: portable_path(None)),
            "portable_path '/abs/a.json'": _refusal(lambda: portable_path("/abs/a.json")),
            "strength max_utilisation 0.7 (samples 0.6)": _refusal(lambda: validate_result(
                {**deepcopy(BASE), "max_utilisation": {"value": 0.7, "arc_length_m": 50,
                                                       "location": "touchdown"}}, "strength")),
        }
    checked = validate_result(deepcopy(BASE), "strength")
    return {
        "inputs": deepcopy(i),
        "tokens": tokens,
        "artifacts": artifacts,
        "run_counts": manifest["run_counts"],
        "unresolved_ratio_count": len(manifest["unresolved_ratios"]),
        "u1_basis": manifest["u1_basis"],
        "static_check": {k: sta[k] for k in ("software", "analytical", "difference", "difference_pct", "unit")},
        "hand": {"functional_allowable_mpa": 2 / 3 * i["smys_mpa"],
                 "uniaxial_utilisation": checked["max_utilisation"]["value"]},
        "refusals": refusals,
    }


def inventory_rows():
    """Bind the inventory to the public top-level functions of each module."""
    rows = []
    for module, names in INVENTORY.items():
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        public = [n.name for n in tree.body if isinstance(n, ast.FunctionDef) and not n.name.startswith("_")]
        if set(public) != set(names):
            raise ValueError(f"public API inventory has drifted in {module}")
        rows += [f"<tr><td><code>{html.escape(module)}</code></td><td><code>{html.escape(n)}</code></td>"
                 f"<td>{html.escape(names[n][0])}</td><td>{html.escape(names[n][1])} [S]</td></tr>" for n in public]
    return "".join(rows)


def render(data):
    """Render the calculate() mapping for this fixed synthetic example.

    The worked inputs must match INPUTS, including complete real sample columns.
    Numeric results must be finite reals, counts nonnegative integers and labels
    nonblank text. Preserve the JSON representation of the original fixture.
    """
    from digitalmodel.common import validate

    data = deepcopy(data)
    i, t, c, s = data["inputs"], data["tokens"], data["run_counts"], data["static_check"]
    # The equations and table in the text are specific to this input basis.
    fields = [(i, INPUTS)]
    while fields:
        actual, basis = fields.pop()
        if not isinstance(actual, dict) or actual.keys() != basis.keys():
            raise ValueError("incomplete or unexpected worked inputs")
        for key, expected in basis.items():
            value = actual[key]
            if isinstance(expected, dict):
                fields.append((value, expected))
                continue
            if isinstance(expected, list):
                value = validate.finite_values(key, value).tolist()
            elif isinstance(expected, str):
                if not isinstance(value, str):
                    raise TypeError(f"{key} must be text")
            else:
                value = validate.finite(key, value)
            if value != expected:
                raise ValueError(f"{key} differs from the worked example")
    data["inputs"] = i = INPUTS
    labels = {"V-SW-VERSION", "V-STR-GOV-CASE", "V-STR-GOV-LOC", "V-STR-DYN-BASIS"}
    for values in ([t.get(k) for k in labels], [s["unit"]], data["artifacts"],
                   data["u1_basis"].values(), data["refusals"].values()):
        if not values or any(not isinstance(v, str) or not v.strip() or not v.isprintable() for v in values):
            raise ValueError("report labels must be nonblank printable text")
    for record, keys in ((c, c.keys()), (data, ["unresolved_ratio_count"]), (t, ["V-STR-COMP-COUNT"])):
        for key in keys:
            count = validate.non_negative(key, record[key])
            if not count.is_integer():
                raise ValueError(f"{key} must be an integer")
            record[key] = int(count)
    for record, keys in ((t, t.keys() - labels - {"V-STR-COMP-COUNT"}),
                         (s, s.keys() - {"unit"}), (data["hand"], data["hand"].keys())):
        for key in keys:
            number = validate.finite(key, record[key])
            if not isinstance(record[key], (int, float)):
                record[key] = number
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    token_rows = "".join(
        f"<tr><td><code>{esc(k)}</code></td><td>{(f'{v:.3f}' if isinstance(v, float) else esc(str(v)))}</td></tr>"
        for k, v in sorted(t.items()))
    refusal_rows = "".join(
        f"<tr><td>{esc(k)}</td><td><code>{esc(v)}</code></td></tr>" for k, v in data["refusals"].items())
    artifact_list = ", ".join(f"<code>{esc(a)}</code>" for a in data["artifacts"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Riser study export post-processing module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Riser study export post-processing module report</h1>
<p>Validation of exported riser results and the per-size strength screening tokens; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>On a twelve-case ASSUMED synthetic export batch (three sizes, two walls, SCR and SLWR), <code>build_strength</code> gives a governing U1 of {t['V-STR-UMAX-GOV']:.3f} in {esc(t['V-STR-GOV-CASE'])} at {esc(t['V-STR-GOV-LOC'])}; the hand value is 288 &times; 1.1 / 360 = 0.880 [H, S]. The SCR maximum is {t['V-STR-UMAX-SCR']:.3f} (288 / 360), the wall delta at the R08 reference is {t['V-STR-WT-DELTA']:.3f} % (100 &times; (0.660 &minus; 0.880) / 0.880), the maximum excursion ratio is {t['V-STR-UANG-MAX']:.3f} (|13 &minus; 10| / 10) and the SLWR/SCR touchdown stress-range delta is {t['V-STR-TDR-DELTA-REF']:.3f} % (100 &times; (9 &minus; 12) / 12) [H]. The tests check the exact set of value tokens and their text labels. Numeric tokens agree with the hand values to a relative tolerance of 1e-12 with no absolute allowance [T].</p>
<p>The code review found two input defects, now fixed. <code>build_strength</code> read a boolean touchdown window as 1 m and raised TypeError for a text or None window or a reference pair that is not text (F1). <code>validate_result</code> raised TypeError for an unhashable result kind, and <code>portable_path</code> for a value that is not text (F2). Each is now ValueError. The two reviewed modules validate and tabulate exports without solving for riser response. U1 screens against the study basis. Code acceptance remains outside the scope of this report.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This review covers two modules in <code>{PACKAGE}</code>. <code>results_exchange</code> validates exported strength and fatigue records against a JSON schema and cross-field rules. <code>riser_strength_runs</code> uses strength exports to calculate screening ratios and produce figures, tables and value tokens. Neither module imports a solver interface [S].</p>
<p>The inventory also lists <code>plotting</code> and <code>riser_configuration_plot</code>. The latter calls the internal static solvers <code>scr_offsets</code> and <code>lazy_wave_offsets</code> at zero offset to draw the SCR and SLWR profiles. This schematic requires no licensed solver run [S, T].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are ASSUMED synthetic exports following the module's own test pattern [H]. They are not a solver result, a riser design or a project case. The screening basis constants are module values [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>SMYS required by the batch check</td><td>{i['smys_mpa']}</td><td>MPa</td><td>[S] <code>_load_batch</code></td></tr>
<tr><td>Functional allowable (2/3) SMYS</td><td>{data['hand']['functional_allowable_mpa']:.3f}</td><td>MPa</td><td>[S, H]</td></tr>
<tr><td>Extreme allowable</td><td>{i['extreme_allowable_mpa']:.3f}</td><td>MPa</td><td>[S] <code>EXTREME_ALLOWABLE_MPA</code>, study basis; finding F3</td></tr>
<tr><td>Excursion screen</td><td>{i['excursion_limit_deg']:.3f}</td><td>deg</td><td>[S] <code>EXCURSION_SCREEN_DEG</code>, ASSUMED study basis</td></tr>
<tr><td>Static fibre stress, inner / outer, at 0, 50, 100 m</td><td>120, 180, 150 / 110, 210, 130</td><td>MPa</td><td>[H]</td></tr>
<tr><td>Dynamic maximum fibre stress, inner / outer</td><td>144, 216, 180 / 180, 288, 200</td><td>MPa</td><td>[H]</td></tr>
<tr><td>Stress scale: W2 wall; SLWR</td><td>0.75; 1.1</td><td>-</td><td>[H]</td></tr>
<tr><td>Dynamic touchdown stress range SCR / SLWR (W2 &times; 0.8)</td><td>12 / 9</td><td>MPa</td><td>[H]</td></tr>
<tr><td>Dynamic minimum tension SCR / SLWR</td><td>110, 80, &minus;2 / 100, 70, 60</td><td>kN</td><td>[H]</td></tr>
<tr><td>Top angle: static 10 + x/90; dynamic 8 to 13; reference 10</td><td>-</td><td>deg</td><td>[H]</td></tr>
<tr><td>Reference pair; touchdown window</td><td>{esc(i['reference_pair'])}; {i['touchdown_window_m']}</td><td>-; m</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>U1 = equivalent stress / allowable on both fibres at every arc station, with allowable (2/3) SMYS for the functional condition and 360 MPa for the extreme condition [S]. Excursion ratio = |angle &minus; nominal functional angle| / 10&deg;, taken over the dynamic minimum and maximum separately from the static angle [S]. The wall delta is 100 (W2 &minus; W1) / W1 on the maximum U1 over both configurations at the reference size; the touchdown delta is 100 (SLWR &minus; SCR) / SCR on the maximum dynamic stress range of the reference pair; a zero denominator gives &quot;not established&quot; [S]. Ties of the governing case resolve by sorted case identifier [S].</p>
<table><thead><tr><th>Module</th><th>Public function</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public functions of the package modules; the TypedDict record classes of <code>results_exchange</code> mirror the JSON schema.</p>
<h2 id="s5">5. Worked example</h2>
<p>Batch: {c['cases']} cases &times; 9 exports = {c['records']} records, of which {c['static']} static and {c['dynamic']} dynamic; all qualified [H, S]. U1 for R08-W1-SCR: functional static outer at 50 m, 210 / 300 = 0.700; extreme static 210 / 360 = 0.583; extreme dynamic outer at 50 m, 288 / 360 = 0.800, the case maximum. With the SLWR scale 1.1 the maximum is 0.880 and with the W2 scale 0.75 it is 0.600 (SCR) and 0.660 (SLWR) [H]. Wall delta at R08: 100 &times; (0.660 &minus; 0.880) / 0.880 = &minus;25.000 % [H]. Minimum effective tension &minus;2 kN in every SCR case, so six cases have compression [H]. Excursion: static at x = 90 m, |11 &minus; 10| / 10 = 0.100; dynamic, max(|8 &minus; 10|, |13 &minus; 10|) / 10 = 0.300 [H]. Touchdown delta at R08-W1: 100 &times; (9 &minus; 12) / 12 = &minus;25.000 % [H]. Static table: software top tension {s['software']} kN against the analytical {s['analytical']} kN, difference {s['difference']} kN ({s['difference_pct']:.3f} %) [H]. <code>validate_result</code> on the uniaxial base record returns the exported maximum 60 / 100 = {data['hand']['uniaxial_utilisation']:.3f} unchanged [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/subsea/riser_study/test_riser_study_inputs_7989.py</code> holds the F1 and F2 tests; it failed on the unfixed code (14 failed, 4 passed). <code>tests/reporting/test_riser_study_module_report.py</code> checks token names, text and numeric values in the committed <a href="results.json">results.json</a> and a fresh API run. It also checks a byte-identical rebuild and the manifest digests. Before the builder existed, this file recorded 7 failures.</p>
<p><code>tests/subsea/riser_study/test_riser_study.py</code> checks agreement among the SVG, CSV and manifest rows, verifies source hashes and compares each effective tension profile point with its export. For other figures it checks selected values against the synthetic example. It also tests the schema, semantic rejections and dynamic basis [T]. The hand calculation uses synthetic exports. No licensed solver output or independent implementation was compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Token</th><th>Value</th></tr></thead><tbody>{token_rows}</tbody></table>
<p class="caption">Table 4. Value tokens of <code>build_strength</code> on the synthetic batch (unit % for the two deltas, kN for the minimum tension).</p>
<table><thead><tr><th>Invalid input</th><th>Refusal from the public API</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 5. Refusals (F1, F2) and two existing checks.</p>
<p>The {data['unresolved_ratio_count']} static SLWR records (zero SCR stress range by construction) are listed by <code>build_strength</code> as &quot;ratio not established&quot;, not divided by zero [S]. Artifacts written: {artifact_list}. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>build_strength</code> checked the touchdown window with <code>math.isfinite</code>, which accepts a boolean: True passed as a 1 m window. A text or None window raised TypeError (&quot;must be real number&quot;), and a reference pair that is not text raised TypeError from <code>re.fullmatch</code>. Each is now refused with ValueError before any output is written (Table 5) [S, T].</li>
<li><b>F2, fixed.</b> <code>validate_result</code> raised TypeError (&quot;unhashable type&quot;) for a list or mapping as the result kind, and <code>portable_path</code> raised TypeError for None, a number, bytes or a Path. Each is now refused with ValueError (Table 5) [S, T].</li>
<li><b>F3, open.</b> The extreme allowable is the constant 360 MPa, not derived from the exported SMYS; it equals 0.8 &times; 450 MPa, and <code>_load_batch</code> refuses any SMYS other than 450 MPa, so the two stay consistent only through that guard. The API RP 2RD basis of 0.8 is not established here; the standard was not opened [S].</li>
<li><b>F4, open.</b> The touchdown window argument is required but enters no value; it is recorded in the manifest only, as the docstring states [S].</li>
<li>NOT_EVALUATED: riser response, stress combination and the API RP 2RD and API RP 1111 checks themselves (exported inputs, not computed), fatigue damage (<code>FatigueResult</code> is validated only), SVG rendering in <code>plotting</code> and the SCH-01 schematic of <code>riser_configuration_plot</code>, and any code acceptance.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 should be settled by deriving the extreme allowable from the exported SMYS and a cited design factor, or by recording the factor with the study basis. <code>plotting</code> and <code>riser_configuration_plot</code> should receive a report revision with a hand-checked figure coordinate and the schematic scale. A qualified solver export should replace the synthetic batch before any token is quoted in a deliverable.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] ASSUMED synthetic exports and the arithmetic in section 5.</li>
<li>[S] Module source, schema and docstrings; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h2>Continual improvement</h2>
<p>Extend independent comparisons with source exports to the other plotted quantities and verify the schematic against a reference geometry.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Riser study export post-processing module report

The [module report](index.html) reviews `results_exchange` and
`riser_strength_runs` in `{PACKAGE}`. It works a twelve-case synthetic export
batch by hand (governing U1 0.880, wall delta -25.000 %, excursion ratio 0.300,
SLWR/SCR touchdown delta -25.000 %) and records two fixed input defects (F1,
F2) and two open findings. The two reviewed modules post-process exports
without solving for riser response or establishing code acceptance.
The inventory also lists `plotting` and `riser_configuration_plot`.
The schematic uses internal static solvers at zero offset to draw the
profiles without a licensed solver run.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_study_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_study_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
Use a fresh directory or an intact copy of this report. The builder refuses
linked files, unrelated reports and locally edited artifacts.

## Continual improvement

Trace the remaining plotted quantities to their source exports and verify
the schematic against a reference geometry.
"""


def build(output_dir):
    """Write to a nonblank text path (str or PathLike) distinct from the working directory.

    Existing components must be directories and each `..` must have an existing parent.
    Report names must be unused or intact, single-link files from an earlier build.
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
    header = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
    }
    names = ("index.html", "results.json", "changes.json", "README.md")
    existing = set()
    for name in (*names, "manifest.json"):
        try:
            info = (output_dir / name).lstat()
        except FileNotFoundError:
            continue
        if (not stat.S_ISREG(info.st_mode) or info.st_nlink != 1
                or getattr(info, "st_file_attributes", 0) & stat.FILE_ATTRIBUTE_REPARSE_POINT):
            raise ValueError(f"--output-dir requires a single-link regular file for {name}")
        existing.add(name)
    if existing:
        if existing != {*names, "manifest.json"}:
            raise ValueError("--output-dir contains an incomplete or unrelated report")
        # Reconstruct the previous manifest from the delivered bytes. Its source
        # digests belong to the previous revision, not the current checkout.
        page = (output_dir / "index.html").read_text(encoding="utf-8")
        sources = dict(re.findall(
            r"<li><code>([^<]+)</code>; SHA-256: <code>([0-9a-f]{64})</code></li>", page))
        previous = {
            **header, "sources": sources,
            "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in names},
        }
        if (Path(__file__).resolve().relative_to(ROOT).as_posix() not in sources
                or (output_dir / "manifest.json").read_bytes() != json_text(previous).encode("utf-8")):
            raise ValueError("--output-dir contains unrelated or edited report files")

    data = calculate()
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    manifest = {
        **header,
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256(text.encode("utf-8")).hexdigest() for n, text in outputs.items()},
    }
    outputs["manifest.json"] = json_text(manifest)
    output_dir.mkdir(parents=True, exist_ok=True)
    # Stage on the destination filesystem. Rename replaces even a link inserted
    # after preflight without opening its target. Publish the manifest last.
    with tempfile.TemporaryDirectory(dir=output_dir) as directory:
        staging = Path(directory)
        for name, text in outputs.items():
            (staging / name).write_bytes(text.encode("utf-8"))
        for name in outputs:
            (staging / name).replace(output_dir / name)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
