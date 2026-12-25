# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the weather-window module report (#7123)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/weather_window"
MODULES = ("workflow.py", "om_workability.py", "forecast.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, hand-calculated persistence and "
        "O&M access worked examples, and sweeps of Hs limit and required "
        "duration. A boolean required_workability_pct (True read as a 1 % "
        "target) and a text or list target now raise TypeError; True had "
        "been accepted and could pass the screen."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py", *MODULES, "docs/agent-pack.md")] + [
    "scripts/reports/build_weather_window_module_report.py",
    "tests/reporting/test_weather_window_module_report.py",
    "tests/weather_window/test_boolean_inputs.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "window_spans": ("Hs series [m]; Hs limit [m]; time step [h].",
                     "Each window's start and duration [h], in time order."),
    "window_lengths_hours": ("As window_spans.", "Window durations [h]."),
    "calm_hours_pct": ("Window durations [h]; record length [h].",
                       "Percentage of record hours at or below the limit, any window length."),
    "window_workability": ("Window durations [h]; required duration [h]; record length [h].",
                           "Count of usable windows and percentage of record hours inside them."),
    "assess_weather_window": (
        "Hs series [m]; Hs limit [m]; required duration [h]; time step [h]; optional workability target [%].",
        "Workability and calm-hours percentages, windows, persistence statistics, window fit and pass/fail."),
    "router": ("Engine configuration with a weather_window block.",
               "Configuration with the result and a JSON summary path."),
    "AccessLimits": ("Vessel name; Hs limit [m]; day rate; optional Tp [s] and wind [m/s] limits.",
                     "Validated access-limit record."),
    "workable_hours": ("Metocean table (hs_m, tp_s, wind_speed_ms); AccessLimits; alpha [-].",
                       "Boolean per row: every limit met."),
    "access_workability": ("As workable_hours.", "Workable fraction [-]."),
    "access_windows": ("As workable_hours; time step [h]; task duration [h].",
                       "Window durations, count, longest, usable count and usable percentage."),
    "om_tradeoff": ("Metocean table; vessels; task duration [h]; downtime cost per hour; optional time step [h]; alpha [-].",
                    "Per-vessel workability, calendar and standby hours and costs, cheapest first."),
    "assess_forecast_window": ("Forecast client; location [deg]; start and end times; Hs limit [m]; required duration [h].",
                               "assess_weather_window result, first viable window start [UTC] and forecast grid point."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a site record or design case.
INPUTS = {
    "hs_m": [1.0, 1.2, 1.5, 1.6, 0.8, 0.9, 1.1, 1.4, 1.3, 2.0, -99.0,
             1.0, 1.0, 1.0, 1.0, 1.0],
    "time_step_hours": 3.0, "hs_limit_m": 1.5, "required_duration_hours": 12.0,
    "required_workability_pct": 50.0,
    "sweep_hs_limit_m": [1.0, 1.2, 1.5, 2.0],
    "sweep_duration_hours": [3.0, 6.0, 9.0, 12.0, 15.0, 18.0],
    "om_metocean": {"hs_m": [0.8, 1.2, 1.6, 1.4, 2.2, 1.0, 0.9, 1.3],
                    "wind_speed_ms": [8.0, 10.0, 12.0, 16.0, 9.0, 7.0, 6.0, 11.0]},
    "om_vessels": [
        {"vessel": "CTV", "hs_max_m": 1.5, "day_rate": 6000.0},
        {"vessel": "SOV", "hs_max_m": 2.5, "wind_max_ms": 15.0, "day_rate": 24000.0},
    ],
    "om_task_hours": 4.0, "om_time_step_hours": 1.0, "om_downtime_cost_per_hour": 100.0,
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def screen(i, **override):
    from digitalmodel.weather_window.workflow import assess_weather_window

    args = {"hs_limit": i["hs_limit_m"], "required_duration_hours": i["required_duration_hours"],
            "time_step_hours": i["time_step_hours"],
            "required_workability_pct": i["required_workability_pct"], **override}
    return assess_weather_window(i["hs_m"], **args)


def calculate():
    """Call the public API on the synthetic inputs."""
    import pandas as pd

    from digitalmodel.weather_window.om_workability import AccessLimits, om_tradeoff

    i = INPUTS
    vessels = [AccessLimits(**v) for v in i["om_vessels"]]
    table = om_tradeoff(pd.DataFrame(i["om_metocean"]), vessels, task_hours=i["om_task_hours"],
                        downtime_cost_per_hour=i["om_downtime_cost_per_hour"],
                        time_step_hours=i["om_time_step_hours"])
    om = [{k: (bool(v) if k == "feasible" else v.item() if hasattr(v, "item") else v)
           for k, v in row.items()} for row in table.to_dict("records")]
    return {
        "inputs": i,
        "worked": screen(i),
        "limit_sweep": [screen(i, hs_limit=h) for h in i["sweep_hs_limit_m"]],
        "duration_sweep": [screen(i, required_duration_hours=d) for d in i["sweep_duration_hours"]],
        "om": om,
    }


def public_names():
    """Top-level public functions and classes of each module, in file order."""
    names = []
    for module in MODULES:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        names += [node.name for node in tree.body
                  if isinstance(node, (ast.FunctionDef, ast.ClassDef)) and not node.name.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the package's public definitions."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the package definitions")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def screen_cells(r):
    return (f"<td>{r['num_windows']}</td><td>{r['num_viable_windows']}</td>"
            f"<td>{r['longest_window_hours']:.1f}</td><td>{r['calm_hours_pct']:.2f}</td>"
            f"<td>{r['workability_pct']:.2f}</td><td>{r['screening_status']}</td>")


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    series = ", ".join(f"{h:g}" for h in i["hs_m"])
    head = ("<thead><tr><th>Case</th><th>Windows</th><th>Usable</th><th>Longest [h]</th>"
            "<th>Calm hours [%]</th><th>Workability [%]</th><th>Status</th></tr></thead>")
    limit_rows = "".join(f"<tr><td>Hs limit {h:.1f} m</td>{screen_cells(r)}</tr>"
                         for h, r in zip(i["sweep_hs_limit_m"], data["limit_sweep"]))
    dur_rows = "".join(f"<tr><td>Required {d:.0f} h</td>{screen_cells(r)}</tr>"
                       for d, r in zip(i["sweep_duration_hours"], data["duration_sweep"]))
    span_rows = "".join(
        f"<tr><td>{k + 1}</td><td>{s['start_hours']:.1f}</td><td>{s['duration_hours']:.1f}</td>"
        f"<td>{'yes' if s['duration_hours'] >= i['required_duration_hours'] else 'no'}</td></tr>"
        for k, s in enumerate(w["windows"]))
    om_rows = "".join(
        f"<tr><td>{esc(r['vessel'])}</td><td>{r['workability_pct']:.1f}</td><td>{r['calendar_hours']:.3f}</td>"
        f"<td>{r['standby_hours']:.3f}</td><td>{r['vessel_cost']:.0f}</td><td>{r['downtime_cost']:.0f}</td>"
        f"<td>{r['total_cost']:.0f}</td><td>{r['usable_window_count']}</td></tr>" for r in data["om"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Weather-window module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Weather-window module report</h1>
<p>Persistence screening of a significant wave height record against an operational limit, and O&amp;M vessel access workability; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic 48 h record at a 3 h step, an Hs limit of 1.5 m and a required window of 12 h, the public API finds {w['num_windows']} windows, of which {w['num_viable_windows']} are usable. Workability (hours inside usable windows) is {w['workability_pct']:.2f} % of record hours against a target of {i['required_workability_pct']:.0f} %, and calm hours (any window length) are {w['calm_hours_pct']:.2f} % [H, S]. The screen status is {w['screening_status']}. Every count and percentage agrees exactly with the hand count in section 5 [T].</p>
<p>The code review found one defect, now fixed: a boolean <code>required_workability_pct</code> was accepted, so <code>True</code> set a 1 % target and could pass the screen; a text or list target raised an unnamed comparison error. Both now raise TypeError naming the field. Three findings are recorded in section 8 without a change in method. The module counts persistence only; no alpha factor table, contingency time, vessel motion or forecast skill is evaluated.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> screens whether a marine operation of a given duration fits in a continuous spell of sea states at or below its Hs limit [S]. <code>workflow.py</code> holds the persistence screen and the engine router; <code>om_workability.py</code> holds multi-limit vessel access and the standby-cost trade-off; <code>forecast.py</code> applies the screen to a forecast client. This report covers every public function and class of the three modules, one persistence worked example, two single-variable sweeps and one O&amp;M access worked example. The <a href="../../../../src/digitalmodel/weather_window/docs/agent-pack.md">agent pack</a> describes the calling conventions [S].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand counting [H]. They are not a site record, a vessel specification, a charter rate or a design case.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Hs record (16 samples; −99 is a missing reading)</td><td>{series}</td><td>m</td><td>[H]</td></tr>
<tr><td>Time step</td><td>{i['time_step_hours']:.1f}</td><td>h</td><td>[H]</td></tr>
<tr><td>Hs limit</td><td>{i['hs_limit_m']:.1f}</td><td>m</td><td>[H]; caller value, any alpha reduction already applied</td></tr>
<tr><td>Required window</td><td>{i['required_duration_hours']:.1f}</td><td>h</td><td>[H]</td></tr>
<tr><td>Workability target</td><td>{i['required_workability_pct']:.1f}</td><td>%</td><td>[H]</td></tr>
<tr><td>O&amp;M record, Hs</td><td>{", ".join(f"{h:g}" for h in i['om_metocean']['hs_m'])}</td><td>m</td><td>[H], 1 h step</td></tr>
<tr><td>O&amp;M record, wind speed</td><td>{", ".join(f"{h:g}" for h in i['om_metocean']['wind_speed_ms'])}</td><td>m/s</td><td>[H]</td></tr>
<tr><td>CTV limits; day rate</td><td>Hs 1.5; 6000</td><td>m; currency unit/day</td><td>[H]</td></tr>
<tr><td>SOV limits; day rate</td><td>Hs 2.5, wind 15; 24000</td><td>m, m/s; currency unit/day</td><td>[H]</td></tr>
<tr><td>Task; downtime cost</td><td>{i['om_task_hours']:.1f}; {i['om_downtime_cost_per_hour']:.0f}</td><td>h; currency unit/h</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>A sample is calm when 0 ≤ Hs ≤ limit; equality passes to a relative tolerance of 1e-9 (<code>common.limits.within_limit</code>). A negative or NaN reading is missing: it ends a window and stays in the record length. A window is a run of consecutive calm samples; its duration is the sample count times the step. A window is usable when its duration is at least the required duration. With record length T = n × Δt: calm hours = 100 × Σ(all window durations) / T, and workability = 100 × Σ(usable window durations) / T. The screen passes when at least one window is usable and, when a target is given, workability meets it [S].</p>
<p>O&amp;M access: an hour is workable for a vessel when every limit the vessel sets is met (Hs against alpha × limit). With workable fraction p, expected calendar time for a task of t<sub>task</sub> workable hours is t<sub>task</sub> / p, standby is the difference, vessel cost is calendar hours / 24 × day rate and downtime cost is calendar hours × downtime rate. This estimate ignores persistence; the window columns count usable unbroken windows separately [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public functions and classes of <code>workflow.py</code>, <code>om_workability.py</code> and <code>forecast.py</code>. The package declares no <code>__all__</code> (finding F3).</p>
<h2 id="s5">5. Worked example</h2>
<p>Samples 1 to 3 (1.0, 1.2, 1.5) are calm; 1.5 equals the limit and passes. Sample 4 (1.6) breaks the run: window 1 starts at 0 h and lasts 3 × 3 = 9 h. Samples 5 to 9 (0.8 to 1.3) give window 2, starting at 4 × 3 = 12 h and lasting 15 h. Sample 10 (2.0) is above the limit and sample 11 (−99) is missing. Samples 12 to 16 give window 3, from 33 h, 15 h long. T = 16 × 3 = 48 h. Calm hours = 100 × (9 + 15 + 15) / 48 = 81.25 %. Usable windows (≥ 12 h) are windows 2 and 3: workability = 100 × 30 / 48 = 62.50 %, which meets the 50 % target, so the screen passes. Mean window 39 / 3 = 13 h [H].</p>
<table><thead><tr><th>Window</th><th>Start [h]</th><th>Duration [h]</th><th>Usable for 12 h</th></tr></thead><tbody>{span_rows}</tbody></table>
<p class="caption">Table 4. Worked-example windows from the public API.</p>
<p>O&amp;M: the CTV (Hs ≤ 1.5 m) is workable in hours 1, 2, 4, 6, 7 and 8, p = 6 / 8 = 0.75. Calendar time 4 / 0.75 = 5.333 h, standby 1.333 h, vessel cost 5.333 / 24 × 6000 = 1333, downtime 5.333 × 100 = 533, total 1867. Its windows are 2, 1 and 3 h, so none is usable for an unbroken 4 h task. The SOV (Hs ≤ 2.5 m, wind ≤ 15 m/s) fails only hour 4 (16 m/s), p = 7 / 8 = 0.875: calendar 4.571 h, standby 0.571 h, vessel cost 4571, downtime 457, total 5029; windows 3 and 4 h, one usable. The CTV is cheapest on expected cost but has no unbroken 4 h window in this record [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_weather_window_module_report.py</code> repeats the hand count on the committed <a href="results.json">results.json</a> and on a fresh API run, checks that a wrong value fails the oracle, rebuilds the report byte for byte and checks the manifest digests. <code>tests/weather_window/test_boolean_inputs.py</code> holds the F1 regression. The package suite under <code>tests/weather_window/</code> covers spans, workability, boolean inputs, O&amp;M access and the forecast path [T]. The comparator is a hand count of the same definition; no measured operation log or independent persistence tool is compared.</p>
<h2 id="s7">7. Results</h2>
<table>{head}<tbody><tr><td>Worked example</td>{screen_cells(w)}</tr></tbody></table>
<p class="caption">Table 5. Worked-example screen.</p>
<table>{head}<tbody>{limit_rows}</tbody></table>
<p class="caption">Table 6. Hs limit sweep, required window 12 h, target 50 %.</p>
<table>{head}<tbody>{dur_rows}</tbody></table>
<p class="caption">Table 7. Required window sweep, Hs limit 1.5 m, target 50 %. Calm hours do not depend on the required window; workability falls in steps as windows drop out.</p>
<table><thead><tr><th>Vessel</th><th>Workable [%]</th><th>Calendar [h]</th><th>Standby [h]</th><th>Vessel cost</th><th>Downtime cost</th><th>Total</th><th>Usable 4 h windows</th></tr></thead><tbody>{om_rows}</tbody></table>
<p class="caption">Table 8. O&amp;M access trade-off, cheapest first; costs in one synthetic currency unit.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>assess_weather_window</code> checked the target with <code>0 &lt;= target &lt;= 100</code>, so <code>True</code> became a 1 % target and <code>False</code> 0 %; with any usable window the screen passed. A text or list target raised a TypeError that did not name the field. The target now goes through <code>common.validate.in_range</code>, which refuses booleans and non-reals by name [S, T].</li>
<li><b>F2, open.</b> The result labels its basis "DNV-OS-H101 / Noble Denton 0027 (weather windows)" and the module docstring lists DNV-ST-N001, DNV-RP-H103 and API RP 2MET, but no clause, edition or factor from any of them is implemented. The method is a persistence count of the caller's limit. A reworded basis label is recommended; it changes a result string, so it is left for a decision.</li>
<li><b>F3, open.</b> The package <code>__init__.py</code> has no <code>__all__</code> and exports nothing; the public surface is defined by naming only. This report binds its inventory to the top-level public definitions of the three modules.</li>
<li><b>F4, open.</b> <code>assess_forecast_window</code> converts each reading with <code>float()</code>; a forecast record with <code>wave_height</code> None raises a TypeError from <code>float()</code>, not a ValueError naming the field, and is not treated as a missing reading as −99 is. Whether the Open-Meteo client returns None for gaps is not established; its response for a gap has not been sampled here.</li>
<li>NOT_EVALUATED: alpha factor values, planned operation and contingency time, reference period rules, Hs-to-motion or Tp limits for the persistence screen, seasonal or monthly statistics, forecast skill and lead-time degradation, and any marine warranty acceptance.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 and F4 need a decision on intended behaviour before results change: a basis label that names the method rather than standards, and whether a None forecast reading is a missing sample. F3 is recommended to be closed by declaring <code>__all__</code> with the names in Table 3. A persistence screen with an operation reference period and contingency would need the governing standard's clause and values from a held edition.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the hand counts in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Weather-window module report

The [module report](index.html) reviews `src/digitalmodel/weather_window`,
counts one synthetic Hs record by hand, sweeps the Hs limit and the required
window, and works one O&M vessel access trade-off. It records one fixed defect
(a boolean workability target accepted) and three open findings. It counts
persistence only; no standard's factors are applied.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_weather_window_module_report.py --output-dir docs/reports/modules/weather_window
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_weather_window_module_report.py` checks the hand count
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
