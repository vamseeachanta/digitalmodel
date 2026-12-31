# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the subsea/rov module report (#7988)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/rov"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, a synthetic launch-and-recovery, "
        "scatter, interface, tool-selection and campaign-planning example worked "
        "by hand, and an alpha sweep. seastate_operability accepted an infinite "
        "Hs limit and reported every finite sea state operable; it now refuses "
        "non-finite inputs. scatter_operability returned a NaN percentage for a "
        "NaN or infinite weight and now refuses it, and it counts a cell at the "
        "limit with the same 1e-9 relative tie rule as the single-sea-state check."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Scatter and single checks multiply the same converted inputs. "
        "Figure 1 shows only the evaluated points because operability changes "
        "in steps as each sea state qualifies."
    ),
}, {
    "revision": "C", "date": "2026-12-27",
    "change": "Compare each validated scatter height at the same precision as the single sea state.",
},
    {"revision": "D", "date": "2026-12-27",
     "change": "Integrate harmonic velocity over the full forecast and require finite velocity limits. Preserve task iterators and reject boolean ratings."}]
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", "interface_checks.py", "intervention_sequence.py",
    "seastate_limits.py", "tool_library.py",
)] + [
    "src/digitalmodel/common/limits.py",
    "scripts/reports/build_rov_module_report.py",
    "tests/reporting/test_rov_module_report.py",
    "tests/subsea/rov/test_review_7988.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "OperabilityResult": ("-", "Scatter result: operability [%], Hs operational limit [m], operable and total cell counts."),
    "SeaStateResult": ("-", "Single sea state: Hs and its operational limit [m], utilisation [-], margin [m], operable."),
    "scatter_operability": ("Cells of Hs [m] and weight [-]; Hs limit [m]; alpha [-].", "Weighted share of cells with Hs within alpha x limit."),
    "seastate_operability": ("Hs [m]; Hs limit [m]; alpha [-].", "SeaStateResult against alpha x limit."),
    "InterfaceKind": ("-", "Interface family labels; no geometry or capacity."),
    "InterfaceSpec": ("Kind, class label, box [m], approach clearance [m], location from the manipulator base [m].", "Available interface record."),
    "InterfaceResult": ("-", "Compatible flag and the failed categories."),
    "ToolInterface": ("Kind, class label, box [m], required approach [m].", "Interface demand of a tool."),
    "check_interface": ("Tool interface; target interface; spherical reach [m].", "Kind, class, envelope, approach and reach screen."),
    "TaskDuty": ("Kind; optional torque [N m], turns, flow [m³/s], pressure [Pa], line pull [N].", "Required capacities."),
    "ToolKind": ("-", "Tool function labels."),
    "ToolSpec": ("Name, kind, interface and caller ratings in SI units.", "Tool record; None means unknown."),
    "find_tools": ("Tools; duty.", "Tools meeting every stated capacity, in input order."),
    "InterventionPlan": ("-", "Schedule, unscheduled tasks with reasons, campaign duration [h] and waiting fraction [-]."),
    "InterventionTask": ("Labels; duration and weather-window sample counts; dependencies.", "Task record; from_operation_periods adds planned and contingency counts."),
    "ScheduledTask": ("-", "Task start and end [h] from the forecast origin."),
    "plan_intervention": ("Tasks; Hs samples [m]; Hs limit [m]; step [h]; alpha [-].", "Serial earliest-window schedule."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; no vessel, LARS or tool rating.
INPUTS = {
    "hs_m": 1.8, "hs_limit_m": 2.5, "alpha": 0.8,
    "scatter": [{"hs": 0.5, "probability": 0.10}, {"hs": 1.0, "probability": 0.25},
                {"hs": 1.5, "probability": 0.25}, {"hs": 2.0, "probability": 0.20},
                {"hs": 2.5, "probability": 0.12}, {"hs": 3.0, "probability": 0.08}],
    "sweep_alpha": [0.6, 0.7, 0.8, 0.9, 1.0],
    "reach_m": 1.8, "target_location_m": [1.2, 0.9, 0.0],
    "tool_box_m": [0.3, 0.3, 0.4], "target_box_m": [0.35, 0.35, 0.5],
    "required_approach_m": 0.6, "approach_clearance_m": 0.8,
    "duty_torque_nm": 2000.0, "duty_turns": 10.0,
    "tools": [{"name": "T-A", "torque_nm": 1500.0, "turns": 20.0},
              {"name": "T-B", "torque_nm": 2700.0, "turns": 10.0},
              {"name": "T-C", "torque_nm": 4000.0, "turns": None}],
    "plan_hs_m": [2.4, 1.6, 1.8, 2.2, 1.2, 1.4, 1.9, 1.7, 2.6, 1.1, 1.0, 1.3],
    "plan_step_h": 3.0, "plan_hs_limit_m": 2.0,
    "plan_tasks": [{"id": "survey", "duration": 2, "window": 2, "deps": []},
                   {"id": "valve", "duration": 2, "window": 3, "deps": ["survey"]},
                   {"id": "hot-stab", "duration": 1, "window": 2, "deps": ["valve"]}],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def _interface(result):
    return {"compatible": result.compatible, "reasons": list(result.reasons)}


def calculate():
    """Call the public API on the synthetic inputs."""
    from dataclasses import asdict

    from digitalmodel.subsea.rov import (
        InterfaceKind, InterfaceSpec, InterventionTask, TaskDuty, ToolInterface, ToolKind,
        ToolSpec, check_interface, find_tools, plan_intervention, scatter_operability,
        seastate_operability,
    )

    i = INPUTS
    tool_if = ToolInterface(InterfaceKind.TORQUE, "4", tuple(i["tool_box_m"]), i["required_approach_m"])
    target = InterfaceSpec(InterfaceKind.TORQUE, "4", tuple(i["target_box_m"]),
                           i["approach_clearance_m"], tuple(i["target_location_m"]))
    narrow = InterfaceSpec(InterfaceKind.TORQUE, "4", (0.25, 0.35, 0.5),
                           i["approach_clearance_m"], tuple(i["target_location_m"]))
    tools = [ToolSpec(t["name"], ToolKind.TORQUE, tool_if, torque_nm=t["torque_nm"], turns=t["turns"])
             for t in i["tools"]]
    duty = TaskDuty(ToolKind.TORQUE, torque_nm=i["duty_torque_nm"], turns=i["duty_turns"])
    tasks = [InterventionTask(t["id"], "work-class ROV", "torque", t["duration"], t["window"],
                              tuple(t["deps"])) for t in i["plan_tasks"]]
    plan = plan_intervention(tasks, i["plan_hs_m"], i["plan_hs_limit_m"], step_hours=i["plan_step_h"])
    return {
        "inputs": i,
        "seastate": asdict(seastate_operability(i["hs_m"], i["hs_limit_m"], i["alpha"])),
        "scatter": asdict(scatter_operability(i["scatter"], i["hs_limit_m"], i["alpha"])),
        "alpha_sweep": [asdict(scatter_operability(i["scatter"], i["hs_limit_m"], a)) for a in i["sweep_alpha"]],
        "interface": _interface(check_interface(tool_if, target, i["reach_m"])),
        "interface_narrow": _interface(check_interface(tool_if, narrow, i["reach_m"])),
        "interface_short_reach": _interface(check_interface(tool_if, target, 1.4)),
        "tools_found": [t.name for t in find_tools(tools, duty)],
        "plan": {
            "schedule": [{"task_id": s.task_id, "start_hours": s.start_hours, "end_hours": s.end_hours}
                         for s in plan.schedule],
            "unscheduled": [list(u) for u in plan.unscheduled],
            "complete": plan.complete,
            "campaign_duration_hours": plan.campaign_duration_hours,
            "waiting_on_weather_fraction": plan.waiting_on_weather_fraction,
        },
    }


def turns_text(tool):
    return "unknown" if tool["turns"] is None else f"{tool['turns']:.0f}"


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        targets = node.targets if isinstance(node, ast.Assign) else (
            [node.target] if isinstance(node, ast.AugAssign) else [])
        if any(isinstance(t, ast.Name) and t.id == "__all__" for t in targets):
            names += [e.value for e in node.value.elts]
    if set(names) != set(INVENTORY) or len(names) != len(INVENTORY):
        raise ValueError("Public API inventory has drifted from __all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, ss, sc, p = data["inputs"], data["seastate"], data["scatter"], data["plan"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(q)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / q).read_bytes()).hexdigest()}</code></li>"
        for q in SOURCES)
    scatter_rows = "".join(
        f"<tr><td>{c['hs']:.1f}</td><td>{c['probability']:.2f}</td>"
        f"<td>{'yes' if c['hs'] <= i['alpha'] * i['hs_limit_m'] else 'no'}</td></tr>" for c in i["scatter"])
    sweep_rows = "".join(
        f"<tr><td>{a:.1f}</td><td>{r['hs_oplim']:.2f}</td><td>{r['n_operable']} of {r['n_total']}</td>"
        f"<td>{r['operability_pct']:.1f}</td></tr>" for a, r in zip(i["sweep_alpha"], data["alpha_sweep"]))
    tool_rows = "".join(
        f"<tr><td>{esc(t['name'])}</td><td>{t['torque_nm']:.0f}</td>"
        f"<td>{turns_text(t)}</td>"
        f"<td>{'selected' if t['name'] in data['tools_found'] else 'not selected'}</td></tr>" for t in i["tools"])
    plan_rows = "".join(
        f"<tr><td>{esc(s['task_id'])}</td><td>{s['start_hours']:.1f}</td><td>{s['end_hours']:.1f}</td></tr>"
        for s in p["schedule"])
    hs_cells = "".join(f"<td>{h:.1f}</td>" for h in i["plan_hs_m"])
    ok_cells = "".join(f"<td>{'ok' if h <= i['plan_hs_limit_m'] else '-'}</td>" for h in i["plan_hs_m"])
    # Figure: operability against alpha.
    pts = [(a, r["operability_pct"]) for a, r in zip(i["sweep_alpha"], data["alpha_sweep"])]

    def xy(a, pct):
        return 70 + 500 * (a - 0.6) / 0.4, 180 - 1.5 * pct
    dots = "".join(f'<circle cx="{xy(a, q)[0]:.1f}" cy="{xy(a, q)[1]:.1f}" r="4" fill="currentColor"/>' for a, q in pts)
    figure = (f'<svg viewBox="0 0 640 215" role="img" aria-label="Scatter operability against alpha">'
              f'<line x1="70" y1="180" x2="570" y2="180" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="180" stroke="currentColor"/>'
              f'{dots}'
              f'<text x="60" y="184" text-anchor="end">0 %</text><text x="60" y="34" text-anchor="end">100 %</text>'
              f'<text x="70" y="200">alpha = 0.6</text><text x="520" y="200">1.0</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>ROV intervention module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>ROV intervention module report</h1>
<p>Launch-and-recovery sea-state screens, interface and tool selection, and serial campaign planning; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic Hs of 1.8 m against a caller limit of 2.5 m with alpha = 0.8, the operational limit is {ss['hs_oplim']:.2f} m, the utilisation {ss['utilisation']:.3f} and the margin {ss['margin']:.2f} m; the launch is operable on this screen [H, S]. Over a six-cell synthetic scatter the operability is {sc['operability_pct']:.1f} % ({sc['n_operable']} of {sc['n_total']} cells). The torque interface passes kind, class, envelope, approach and reach at a reach demand of 1.500 m against 1.8 m; tool T-B is the only tool meeting 2000 N m and 10 turns. A three-task campaign on twelve 3 h samples completes in {p['campaign_duration_hours']:.1f} h with a waiting fraction of {p['waiting_on_weather_fraction']:.4f} [H, S]. Every value equals the hand result of section 5 [T].</p>
<p>The code review found three defects, now fixed: an infinite Hs limit made every finite sea state operable (F1); a NaN or infinite scatter weight gave a NaN percentage (F2); the scatter counted a cell at the limit by a different tie rule from the single check (F3). Three findings are open in section 8. All limits, ratings and alpha factors are caller inputs; the package holds no standard value and makes no compliance check.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> screens whether a work-class ROV dive can start on significant wave height at the launch-and-recovery system, whether a tool fits an interface and reaches it, which caller-supplied tools meet a duty, and when serial tasks fit weather windows [S]. This report covers every public name in the package <code>__all__</code>. The module-level <code>rao_based_operability</code> path, which reuses <code>motion_forecast</code>, is not in <code>__all__</code> and is NOT_EVALUATED here.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. None is a vessel, LARS, tool or interface rating, and no value is taken from API 17H, IMCA guidance or DNV-ST-N001.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Sea state Hs; Hs limit; alpha</td><td>{i['hs_m']:.1f}; {i['hs_limit_m']:.1f}; {i['alpha']:.1f}</td><td>m; m; -</td><td>[H]</td></tr>
<tr><td>Scatter cells</td><td>six cells, Table 4</td><td>m; -</td><td>[H]; weights sum to 1.00</td></tr>
<tr><td>Target location from manipulator base</td><td>({i['target_location_m'][0]:.1f}, {i['target_location_m'][1]:.1f}, {i['target_location_m'][2]:.1f})</td><td>m</td><td>[H]</td></tr>
<tr><td>Manipulator reach</td><td>{i['reach_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Tool box; target box</td><td>0.30 × 0.30 × 0.40; 0.35 × 0.35 × 0.50</td><td>m</td><td>[H]</td></tr>
<tr><td>Required approach; approach clearance</td><td>{i['required_approach_m']:.1f}; {i['approach_clearance_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Duty torque; turns</td><td>{i['duty_torque_nm']:.0f}; {i['duty_turns']:.0f}</td><td>N m; -</td><td>[H]</td></tr>
<tr><td>Campaign Hs samples; step; limit</td><td>twelve samples, Table 7; {i['plan_step_h']:.0f}; {i['plan_hs_limit_m']:.1f}</td><td>m; h; m</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Single sea state: operable when Hs is within alpha × Hs<sub>limit</sub>; utilisation = Hs / (alpha Hs<sub>limit</sub>), margin = alpha Hs<sub>limit</sub> − Hs. Scatter: operability = 100 × Σ p<sub>i</sub>(operable) / Σ p<sub>i</sub>. Both use <code>common.limits.within_limit</code>, which treats equality to 1e-9 relative as within [S]. Interface: kinds and class labels must match, each tool box dimension must fit the target box, the approach clearance must cover the required approach, and the target distance from the manipulator base must be within the spherical reach. Tool selection keeps tools whose every stated rating meets the duty; an unknown rating fails a stated requirement. Planning orders tasks by dependency and starts each at the first run of operable samples as long as its window, after the previous task ends [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p><b>Single sea state.</b> alpha Hs<sub>limit</sub> = 0.8 × 2.5 = 2.0 m. Utilisation 1.8 / 2.0 = 0.900; margin 2.0 − 1.8 = 0.2 m; operable [H].</p>
<p><b>Scatter.</b> Cells at 0.5, 1.0, 1.5 and 2.0 m are within 2.0 m; their weights sum to 0.10 + 0.25 + 0.25 + 0.20 = 0.80 of 1.00, so the operability is 80.0 % with 4 of 6 cells [H].</p>
<p><b>Interface.</b> Reach demand √(1.2² + 0.9² + 0²) = √2.25 = 1.500 m within 1.8 m. Boxes 0.30 ≤ 0.35, 0.30 ≤ 0.35, 0.40 ≤ 0.50; approach 0.6 ≤ 0.8 m; kind torque and class label 4 match: compatible. A target box 0.25 m wide fails "envelope"; a reach of 1.4 m fails "reach" [H].</p>
<p><b>Tools.</b> T-A: 1500 &lt; 2000 N m, rejected. T-B: 2700 ≥ 2000 N m and 10 ≥ 10 turns, selected. T-C: 4000 N m but turns unknown, rejected because a stated requirement needs a stated rating [H].</p>
<p><b>Campaign.</b> Samples within 2.0 m (Table 7) are indices 1, 2, 4, 5, 6, 7, 9, 10 and 11. Survey needs a 2-sample window from index 0: first run 1-2, so 3 to 9 h. Valve needs 3 samples from index 3: 4-6, so 12 to 18 h (duration 2). Hot-stab needs 2 samples from index 6: 6-7, so 18 to 21 h. Duration 7 × 3 = 21 h; working 5 samples; waiting (7 − 5) / 7 = 0.2857 [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_rov_module_report.py</code> asserts each value of section 5 from the arithmetic written out there, checks the alpha sweep cell by cell, rebuilds the report byte for byte and checks the manifest digests. <code>tests/subsea/rov/test_review_7988.py</code> pins the three fixes; the other files in <code>tests/subsea/rov/</code> hold the existing checks [T]. The comparator is independent hand arithmetic; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Hs [m]</th><th>Weight [-]</th><th>Within 2.0 m</th></tr></thead><tbody>{scatter_rows}</tbody></table>
<p class="caption">Table 4. Synthetic scatter cells and the alpha = 0.8 screen.</p>
<table><thead><tr><th>alpha [-]</th><th>Operational limit [m]</th><th>Cells operable</th><th>Operability [%]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Alpha sweep over the synthetic scatter, Hs limit 2.5 m.</p>
<figure>{figure}<figcaption>Figure 1. Scatter operability against alpha from the public API [S].</figcaption></figure>
<table><thead><tr><th>Tool</th><th>Torque [N m]</th><th>Turns</th><th>Duty 2000 N m, 10 turns</th></tr></thead><tbody>{tool_rows}</tbody></table>
<p class="caption">Table 6. Synthetic tools and the selection by <code>find_tools</code>.</p>
<table><thead><tr><th>Sample</th>{''.join(f'<th>{k}</th>' for k in range(len(i['plan_hs_m'])))}</tr></thead><tbody><tr><td>Hs [m]</td>{hs_cells}</tr><tr><td>Within 2.0 m</td>{ok_cells}</tr></tbody></table>
<p class="caption">Table 7. Campaign Hs samples, 3 h each from the forecast origin.</p>
<table><thead><tr><th>Task</th><th>Start [h]</th><th>End [h]</th></tr></thead><tbody>{plan_rows}</tbody></table>
<p class="caption">Table 8. Schedule from <code>plan_intervention</code>; campaign {p['campaign_duration_hours']:.1f} h, waiting fraction {p['waiting_on_weather_fraction']:.4f}.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>seastate_operability(1.0, inf)</code> returned operable with utilisation 0 and margin inf; NaN inputs returned NaN results. Non-finite Hs, limit and alpha now raise ValueError. <code>plan_intervention</code> already refused them [S, T].</li>
<li><b>F2, fixed.</b> <code>scatter_operability</code> checked a weight only for sign; NaN or inf gave operability_pct = nan. It now raises ValueError [S, T].</li>
<li><b>F3, fixed.</b> The scatter compared Hs ≤ limit exactly while the single check used <code>within_limit</code>; Hs = 2.000000000001 m against 2 m was operable alone and not counted in the scatter. Both now use <code>within_limit</code> [S, T].</li>
<li><b>F4, export open.</b> The module function <code>rao_based_operability</code> requires a finite positive velocity limit and integrates the variance of the summed harmonic velocities over the full forecast. Depth must be positive and finite in metres, or <code>None</code> or <code>+inf</code> for deep water. The function remains outside <code>__all__</code> [S].</li>
<li><b>F5, open.</b> <code>find_tools</code> calls <code>name.strip()</code> without a type check; a non-string name raises AttributeError rather than ValueError [S].</li>
<li><b>F6, open.</b> The module docstrings name API 17H, IMCA R 004 and DNV-ST-N001 as the framework; their editions and clauses are marked unverified in the source, and no clause value is implemented [S].</li>
<li>NOT_EVALUATED: LARS dynamics and snatch loads, splash-zone vessel motion, wave period and current limits, tether management, manipulator kinematics and collisions, tool ratings, forecast alpha qualification and any standard compliance.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 remains an export decision. F5 is a small input-validation change. Rated Hs limits, alpha factors and tool ratings belong in a caller's qualified source; this package should keep taking them as inputs.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and <code>common/limits.py</code>; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# ROV intervention module report

The [module report](index.html) reviews `src/digitalmodel/subsea/rov` and works
one synthetic example by hand through every public function: the single
sea-state and scatter launch-and-recovery screens, the interface check, tool
selection and serial campaign planning, with an alpha sweep. It records three
fixed defects (infinite Hs limit accepted; NaN scatter weight accepted; tie
rule differed between the two screens) and three open findings. All limits and
ratings are caller inputs.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_rov_module_report.py --output-dir docs/reports/modules/rov
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_rov_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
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
        "sources": {q: hashlib.sha256((ROOT / q).read_bytes()).hexdigest() for q in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
