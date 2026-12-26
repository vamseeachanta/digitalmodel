# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the code_sensitivity module report, core and towline worked example (#7108)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/code_sensitivity"
OUT = "docs/reports/modules/code_sensitivity"
MODULES = ("__init__.py", "core.py", "towline.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the core of code_sensitivity: code review, the "
        "comparison rules of run_module, and a towline worked example by hand (three "
        "class rules at a 60 t bollard pull, a 150 t line, one verdict that changes) "
        "with a bollard-pull sweep. The wind_basis entry had no input check, and the "
        "wind functions check only positive and finite, so True was read as 1 m/s, "
        "1 s or 1 kg/m3 and gave a force with no error; text and None raised "
        "TypeError. The five wind inputs now pass the shared finite-number check and "
        "a non-number raises ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Validate wind and pipe inputs before calculation. Refuse unresolved wind speeds "
        "and invalid wind forces. Apply the step tolerance to unexplained differences, "
        "retain disagreement when the chosen verdict is missing and show the sweep minimum."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in (*MODULES, "registry.py", "runners.py")] + [
    "src/digitalmodel/tug/towline.py",
    "src/digitalmodel/tug/constants.py",
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/wind/mooring.py",
    "tests/code_sensitivity/test_pipe_wall_codes.py",
    "tests/wind/test_wind_mooring.py",
    "scripts/reports/build_code_sensitivity_module_report.py",
    "tests/reporting/test_code_sensitivity_module_report.py",
    "tests/code_sensitivity/test_code_sensitivity.py",
    "tests/code_sensitivity/test_towline_codes.py",
    "tests/code_sensitivity/test_wind_basis.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "code_sensitivity": ("Module name; inputs mapping; chosen code.", "Per code: value, verdict, ratio to the chosen code, differing steps, main cause; lowest, highest, spread, most onerous code, verdict change."),
    "LOAD_FACTOR": ("-", "Step kind: load or safety factor."),
    "RESISTANCE": ("-", "Step kind: resistance formula."),
    "MATERIAL_FACTOR": ("-", "Step kind: material factor."),
    "DEFAULT_VALUE": ("-", "Step kind: default value."),
    "RESULT": ("-", "Step kind: intermediate result (never a main cause)."),
    "STEP_KINDS": ("-", "The five step kinds."),
    "NotAvailable": ("Reason text.", "Raised by a runner: the code cannot run this case."),
    "Step": ("Value; kind; unit.", "One named intermediate value; an unknown kind raises."),
    "CodeRun": ("Value; verdict or None; steps; basis; notes.", "What one code function returned."),
    "CodeEntry": ("Code label; function path; runner; safety format; not_comparable rule.", "One code of a module."),
    "OtherCode": ("Code label; reason.", "A code the module cannot run, listed with the reason."),
    "ModuleEntry": ("Module, title, quantity, unit, direction, inputs and units, codes, note, input check.", "One registered comparison."),
    "REQUIRED": ("-", "Marker of an input without a default."),
    "resolve_inputs": ("ModuleEntry; inputs mapping.", "Inputs with defaults; unknown or missing names raise; the module check runs."),
    "run_module": ("ModuleEntry; inputs; chosen code.", "The comparison; fewer than two codes, an unknown code or a chosen code that cannot answer raises."),
    "DNV_2020": ("-", "Label DNVGL-RU-SHIP Pt.5 Ch.10 (2020)."),
    "DNV_2010": ("-", "Label DNV Rules for Ships Pt.5 Ch.7 (2010)."),
    "ABS": ("-", "Label ABS Steel Vessels Under 90 m (2014)."),
    "INPUTS": ("-", "Towline inputs: bollard_pull_t (required), dynamic_factor 1.0, selected_mbl_t None."),
    "UNITS": ("-", "Towline input units."),
    "check_inputs": ("Towline inputs.", "Refuses a non-positive pull, a dynamic factor below 1 and a non-positive line."),
    "run": ("Code label.", "Runner that calls tug.towline.towline_load for that rule."),
    "TOWLINE_MBL": ("-", "The towline_mbl ModuleEntry."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a tug or a towline on file.
INPUTS = {"bollard_pull_t": 60.0, "dynamic_factor": 1.0, "selected_mbl_t": 150.0,
          "chosen_code": "DNVGL-RU-SHIP Pt.5 Ch.10 (2020)",
          "sweep_bollard_pull_t": [20.0, 40.0, 60.0, 90.0, 120.0],
          "wind_probe": {"speed_m_s": 30.0, "period_s": 600.0}}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.code_sensitivity import code_sensitivity

    i = INPUTS
    r = code_sensitivity("towline_mbl", {k: i[k] for k in ("bollard_pull_t", "dynamic_factor", "selected_mbl_t")},
                         i["chosen_code"])
    rows = [{k: c[k] for k in ("code", "value", "verdict", "ratio_to_chosen", "main_cause", "main_cause_kind",
                               "verdict_differs", "cause_not_separable", "basis")}
            | {"class_factor": c["steps"]["class factor on the design load"]["value"],
               "design_load_t": c["steps"]["towline design load"]["value"]} for c in r["codes"]]
    sweep = []
    for bp in i["sweep_bollard_pull_t"]:
        s = code_sensitivity("towline_mbl", {"bollard_pull_t": bp}, i["chosen_code"])
        sweep.append({"bollard_pull_t": bp, "spread_ratio": s["spread_ratio"],
                      "most_onerous_code": s["most_onerous_code"], "lowest": s["lowest"],
                      "required_mbl_t": {c["code"]: c["value"] for c in s["codes"]}})
    refusals = {}
    for name in ("speed_m_s", "period_s", "rho", "area_m2", "cf"):
        try:
            code_sensitivity("wind_basis", {**i["wind_probe"], name: True}, "BS 6349-1 (2000)")
            refusals[name] = "accepted"
        except ValueError as exc:
            refusals[name] = str(exc)
    errors = {}
    for key, args in (("one_code", ("on_bottom_stability", {}, "x")),
                      ("unknown_code", ("towline_mbl", {"bollard_pull_t": 60.0}, "Lloyd's Register")),
                      ("unknown_input", ("towline_mbl", {"bollard_pull_t": 60.0, "speed_kn": 4.0},
                                         i["chosen_code"]))):
        try:
            code_sensitivity(*args)
            errors[key] = "accepted"
        except ValueError as exc:
            errors[key] = str(exc)
    return {"inputs": i, "codes": rows,
            "lowest": r["lowest"], "highest": r["highest"], "spread_ratio": r["spread_ratio"],
            "most_onerous_code": r["most_onerous_code"], "verdict_changes": r["verdict_changes"],
            "codes_with_another_verdict": r["codes_with_another_verdict"], "not_comparable": r["not_comparable"],
            "statement": r["statement"], "sweep": sweep, "wind_boolean_refusals": refusals, "refusals": errors}


def inventory_rows():
    """Bind the inventory to the public top-level names of the three reviewed modules."""
    names = []
    for module in MODULES:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, (ast.Assign, ast.AnnAssign)):
                targets = node.targets if isinstance(node, ast.Assign) else [node.target]
                found = [t.id for t in targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [(module, n) for n in found if not n.startswith("_") and n != "Offset"]
    if {n for _, n in names} != set(INVENTORY):
        raise ValueError(f"Public API inventory has drifted from the modules: {sorted({n for _, n in names} ^ set(INVENTORY))}")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i = data["inputs"]
    rows = {r["code"]: r for r in data["codes"]}
    d20, d10, ab = (rows[k] for k in ("DNVGL-RU-SHIP Pt.5 Ch.10 (2020)", "DNV Rules for Ships Pt.5 Ch.7 (2010)",
                                      "ABS Steel Vessels Under 90 m (2014)"))
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    if any(type(r["verdict"]) is not bool for r in data["codes"]):
        raise ValueError("The worked example needs a verdict for each rule")
    code_rows = "".join(
        f"<tr><td>{esc(r['code'])}</td><td>{r['class_factor']:.6f}</td><td>{r['value']:.3f}</td>"
        f"<td>{'pass' if r['verdict'] else 'fail'}</td><td>{r['ratio_to_chosen']:.5f}</td>"
        f"<td>{esc(r['main_cause'] or '-')}</td><td>{esc(r['basis'])}</td></tr>" for r in data["codes"])
    labels = [r["code"] for r in data["codes"]]
    sweep_rows = "".join(
        f"<tr><td>{p['bollard_pull_t']:.0f}</td>" + "".join(f"<td>{p['required_mbl_t'][c]:.3f}</td>" for c in labels)
        + f"<td>{p['spread_ratio']:.4f}</td><td>{esc(p['lowest']['code'])}</td><td>{esc(p['most_onerous_code'])}</td></tr>" for p in data["sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Code sensitivity module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Code sensitivity module report</h1>
<p>Code choice as an input: one case run through every code a module holds, with the ratio to the chosen code, the step that causes each difference and whether the verdict changes; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a 60 t bollard pull and a 150 t towline, the three class rules held by <code>tug.towline</code> require {d20['value']:.3f} t (DNVGL-RU-SHIP 2020, the chosen code), {d10['value']:.3f} t (DNV 2010) and {ab['value']:.3f} t (ABS 2014). The spread is {data['spread_ratio']:.4f} and DNV 2010 is the most onerous. The 150 t line falls short by {d10['value'] - i['selected_mbl_t']:.3f} t under DNV 2010. Its margins under DNV 2020 and ABS are +{i['selected_mbl_t'] - d20['value']:.3f} t and +{i['selected_mbl_t'] - ab['value']:.3f} t. The cause is the class factor alone, since the design load is the same 60 t in every rule. Unrounded results agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [H, S, T].</p>
<p>Screening result. Verify with a qualified engineer before use. Confirm the governing rule and the line condition before selection. Section 8 covers the input checks and comparison limits.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> registers 27 comparisons in <code>registry.py</code>. Two have no runnable codes [S]. This report covers the entry point (<code>__init__.code_sensitivity</code>), the comparison rules in <code>core.py</code> and one complete adapter, <code>towline.py</code>, as the worked example. The wind_basis input check is fixed in <code>registry.py</code>. The other adapters (<code>berthing</code>, <code>bracelet_anode</code>, <code>corroded_pipe</code>, <code>fea_capacity</code>, <code>lift_point</code>, <code>morison</code>, <code>mooring_line_fatigue</code>, <code>padeye_fea</code>, <code>plate_buckling</code>, <code>splash_allowance</code>, <code>tank_acceleration</code>, <code>tubular_column</code>, <code>viv</code>), the runners in <code>registry.py</code> and <code>runners.py</code>, <code>report.py</code> and <code>workflow.py</code> are left to follow-up reports.</p>
<h2 id="s3">3. Input basis</h2>
<p>The inputs are synthetic and chosen for clean hand arithmetic [H]; they are not a tug or a towline on file. The rule factors are those that <code>tug.towline</code> holds, with the rule, edition and clause it names [S]; no text of the rules is reproduced.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Bollard pull; dynamic factor; selected line minimum breaking load</td><td>{i['bollard_pull_t']:.1f}; {i['dynamic_factor']:.1f}; {i['selected_mbl_t']:.1f}</td><td>t; -; t</td><td>[H]</td></tr>
<tr><td>g (bollard pull in kN for the DNV 2020 factor)</td><td>9.80665</td><td>m/s2</td><td>[S] tug.constants</td></tr>
<tr><td>DNVGL-RU-SHIP Pt.5 Ch.10 Sec.11 [3.6.3] (July 2020, amended October 2020) factor K</td><td>2.5 up to 200 kN; 2.625 - Tb/1600 up to 1000 kN; 2.0 above</td><td>-; Tb in kN</td><td>[S] tug.towline</td></tr>
<tr><td>DNV Rules for Classification of Ships Pt.5 Ch.7 Sec.2 D104 (January 2010) factor</td><td>3.0 below 40 t; 3.64 - 0.8 BP/50 up to 90 t; 2.2 above</td><td>-; BP in t</td><td>[S] tug.towline</td></tr>
<tr><td>ABS Steel Vessels Under 90 m (2014) 5-11-1/9.3 factor</td><td>2.0 (discretionary reduction above 51 tf not applied)</td><td>-</td><td>[S] tug.towline</td></tr>
<tr><td>Sweep bollard pulls</td><td>{", ".join(f"{b:g}" for b in i['sweep_bollard_pull_t'])}</td><td>t</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p><code>code_sensitivity</code> fills defaults and refuses unknown or missing inputs, then runs the module's input check. It calls every code with the same inputs. A code that cannot run the case (<code>NotAvailable</code>) or answers another question is listed with its reason and kept out of the lowest, highest and verdict comparison; it is never averaged [S]. For each code it reports the ratio of its value to the chosen code's value. It lists the steps whose values differ by more than 1e-9 relative, largest |ln ratio| first. The main cause is the first step that is not an intermediate result. A pairwise verdict differs only when both codes give one. The overall flag records any pass and fail among comparable results. A line passes when its MBL meets the requirement, allowing 1e-9 relative for rounding [S]. The spread is highest / lowest when the lowest is positive. The most onerous code is the highest for a utilisation and the lowest for a capacity or a life [S]. Fewer than two codes, an unknown code, or a chosen code that cannot answer raises ValueError [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public top-level names of <code>__init__</code>, <code>core</code> and <code>towline</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Design load: 60 t x dynamic factor 1.0 = 60 t for every rule. DNV 2020: Tb = 60 x 9.80665 = 588.399 kN, between 200 and 1000 kN, so K = 2.625 - 588.399 / 1600 = 2.257251. The required minimum breaking load is 60 x 2.257251 = 135.435 t, and 150 t is enough. DNV 2010: 60 t is between 40 and 90 t, so the factor is 3.64 - 0.8 x 60 / 50 = 2.680. It requires 160.800 t, and 150 t fails. ABS 2014: factor 2.0, 120.000 t required, pass [H].</p>
<p>Comparison with DNV 2020 chosen: ratio 160.8 / 135.435 = 1.18729 for DNV 2010 and 120 / 135.435 = 0.88603 for ABS. Spread 160.8 / 120 = 1.34000, most onerous DNV 2010 (higher is more onerous). The only step that differs is the class factor; the design load is equal and is an intermediate result, so it cannot be the main cause. One code gives another verdict, so <code>verdict_changes</code> is {str(data['verdict_changes']).lower()} [H]. Lloyd's Register is listed as not comparable: "{esc(data['not_comparable'][0]['reason'])}" [S].</p>
<p>Refusals: a boolean wind speed now raises "{esc(data['wind_boolean_refusals']['speed_m_s'])}". The towline module refuses an unknown code ("{esc(data['refusals']['unknown_code'][:120])}...") and an unknown input ("{esc(data['refusals']['unknown_input'][:110])}..."). A module with fewer than two codes raises "{esc(data['refusals']['one_code'][:110])}..." [S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/code_sensitivity/</code> asserts every registered comparison against its source functions; <code>test_towline_codes.py</code> asserts the three factors, and <code>test_wind_basis.py</code> now refuses boolean, text and missing wind inputs. <code>tests/reporting/test_code_sensitivity_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The independent arithmetic uses the factors in <code>tug.towline</code>. Agreement with the original DNV and ABS clauses is not established because the editions were unavailable for review.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Code</th><th>Class factor [-]</th><th>Required MBL [t]</th><th>150 t line</th><th>Ratio to chosen</th><th>Main cause</th><th>Basis returned</th></tr></thead><tbody>{code_rows}</tbody></table>
<p class="caption">Table 4. Towline comparison at a 60 t bollard pull, DNVGL-RU-SHIP 2020 chosen.</p>
<table><thead><tr><th>Bollard pull [t]</th>{"".join(f"<th>{esc(c)} [t]</th>" for c in labels)}<th>Spread</th><th>Lowest</th><th>Most onerous</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Required minimum breaking load over bollard pull, dynamic factor 1.0. The DNV 2010 factor is continuous at 40 t (3.0) and 90 t (2.2).</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> The five <code>wind_basis</code> inputs must be positive finite numbers. The wind comparison rejects an unresolved averaging conversion or a non-positive or non-finite force [S, T].</li>
<li><b>F2, fixed.</b> The pipe comparisons now check numeric inputs before unit conversion. Previously a boolean could enter the calculation as a pressure. <code>required_wall_thickness</code> checks the zone and requires internal pressure to exceed external pressure. <code>propagating_buckle</code> also checks numeric inputs. Two entries, <code>on_bottom_stability</code> and <code>tubular_joints</code>, have no codes and refuse comparison [S, T].</li>
<li><b>F3, fixed.</b> The result and its steps use the same relative tolerance of 1e-9. Round-off alone no longer sets <code>cause_not_separable</code> [S, T].</li>
<li><b>F4, fixed.</b> If the chosen code gives no verdict, <code>verdict_changes</code> still records disagreement among comparable codes. The list of verdicts differing from the chosen code stays empty [S, T].</li>
<li><b>F5, tie.</b> At 120 t, DNV 2020 and ABS both require 240 t (Table 5). The API returns the first listed code for a tied minimum or maximum, here DNV 2020 for the minimum [S, T].</li>
<li>NOT_EVALUATED: which code applies to a project, the rule factors against the rule texts (held by <code>tug.towline</code>), the dynamic factor for a given speed or sea state, and the line's condition and splice efficiency.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>Later work could list every tied code and extend the review to the other adapters named in section 2.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source, including the rule, edition and clause named in <code>src/digitalmodel/tug/towline.py</code>; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Code sensitivity module report

The [module report](index.html) reviews the entry point and the comparison
rules of `{PACKAGE}` and works the towline comparison by hand: three class
rules at a 60 t bollard pull and a 150 t line, with one verdict that changes.
The sweep shows how the required loads and their spread change with pull.
Section 8 covers wind and pipe input checks, comparison fixes and limits.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_code_sensitivity_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_code_sensitivity_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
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
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
