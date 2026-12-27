# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the weather_window module report (#7123)."""

import argparse
import ast
from datetime import datetime, timedelta
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/weather_window"
OUT = "docs/reports/modules/weather_window"
MODULES = ("workflow.py", "forecast.py", "om_workability.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, hand-calculated worked example "
        "(persistence screen, forecast window and O&M vessel trade-off) and an "
        "Hs-limit sweep. assess_forecast_window converted each forecast sample "
        "with float(), so True and the text \"1.0\" became calm hours and None "
        "raised TypeError; samples now pass the window_spans reading check "
        "(#6414) and a non-number raises ValueError."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Check forecast coverage in UTC, preserve measurement types through routing, and reject impossible window totals and boolean observations.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py", *MODULES, "docs/agent-pack.md")] + [
    "src/digitalmodel/orcaflex/weather_window.py",
    "src/digitalmodel/common/limits.py",
    "scripts/reports/build_weather_window_module_report.py",
    "tests/reporting/test_weather_window_module_report.py",
    "tests/weather_window/test_forecast_window.py",
    "tests/weather_window/test_screening_inputs.py",
    "tests/weather_window/test_workability.py",
    "tests/weather_window/test_om_workability.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "window_spans": ("Hs series [m]; Hs limit [m]; time step [h].", "Each window: start [h] and duration [h]; a missing reading (negative or NaN) ends a window."),
    "window_lengths_hours": ("As window_spans.", "Window durations [h]."),
    "WORKABILITY_BASIS": ("-", "Text definition of workability_pct and calm_hours_pct."),
    "calm_hours_pct": ("Window durations [h]; record length [h].", "Percentage of record hours at or below the limit."),
    "window_workability": ("Window durations [h]; required duration [h]; record length [h].", "Usable window count and percentage of record hours inside them."),
    "assess_weather_window": ("Hs series [m]; Hs limit [m]; required duration [h]; time step [h]; optional required workability [%].", "Workability, calm hours, persistence statistics, window fit and pass or fail."),
    "router": ("Workflow configuration with operation and metocean blocks.", "Configuration with the result and a summary JSON path."),
    "assess_forecast_window": ("Forecast client; location [deg]; start and end time; Hs limit [m]; required duration [h].", "assess_weather_window result, first viable window start (UTC) and forecast grid point."),
    "LIMIT_COLUMNS": ("-", "Metocean column for each access limit: hs_m, tp_s, wind_speed_ms."),
    "AccessLimits": ("Vessel name; Hs limit [m]; day rate; optional Tp [s] and wind [m/s] limits.", "Validated access-limit record."),
    "workable_hours": ("Metocean table; AccessLimits; alpha [-].", "Boolean per row: every limit met, Hs against alpha x limit."),
    "access_workability": ("As workable_hours.", "Workable fraction [-]."),
    "access_windows": ("As workable_hours; time step [h]; task duration [h].", "Window durations [h], counts and usable_window_pct [%]."),
    "om_tradeoff": ("Metocean table; vessels; task [h]; downtime cost per hour; optional time step [h]; alpha [-].", "Per-vessel workability, calendar and standby hours and costs, cheapest first."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a site, vessel or charter.
INPUTS = {
    "hs_m": [1.0, 1.2, 2.0, 1.4, 1.5, 1.3, 1.1, 2.5, 0.9, -99.0, 1.0, 1.0],
    "hs_limit_m": 1.5, "required_duration_hours": 9.0, "time_step_hours": 3.0,
    "required_workability_pct": 50.0,
    "forecast_start": "2026-01-01T00:00:00",
    "om": {
        "hs_m": [1.0, 1.2, 1.6, 2.0, 2.5, 1.4, 1.0, 3.5],
        "tp_s": [7.0] * 8,
        "wind_speed_ms": [8.0, 9.0, 10.0, 12.0, 14.0, 9.0, 8.0, 20.0],
        "vessels": [
            {"vessel": "CTV", "hs_max_m": 1.5, "wind_max_ms": 12.0, "day_rate": 3000.0},
            {"vessel": "SOV", "hs_max_m": 3.0, "wind_max_ms": 15.0, "day_rate": 30000.0},
        ],
        "task_hours": 12.0, "window_task_hours": 2.0, "downtime_cost_per_hour": 100.0,
        "step_hours": 1.0, "alpha": 0.8,
    },
    "sweep_hs_limit_m": [1.0, 1.2, 1.4, 1.5, 2.0, 2.5],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


class SeriesClient:
    """Forecast client returning the worked series as records from a fixed start."""

    def __init__(self, heights, start, step_hours):
        self.records = [{"timestamp": start + timedelta(hours=k * step_hours),
                         "latitude": 0.0, "longitude": 0.0, "wave_height": h}
                        for k, h in enumerate(heights)]

    def query_by_date(self, start, end, location, parameters):
        return iter(self.records)


def calculate():
    """Call the public API on the synthetic inputs."""
    import pandas as pd

    from digitalmodel.weather_window.forecast import assess_forecast_window
    from digitalmodel.weather_window.om_workability import (
        AccessLimits, access_windows, access_workability, om_tradeoff)
    from digitalmodel.weather_window.workflow import assess_weather_window

    i, o = INPUTS, INPUTS["om"]
    args = (i["hs_m"], i["hs_limit_m"], i["required_duration_hours"], i["time_step_hours"])
    screen = assess_weather_window(*args)
    target = assess_weather_window(*args, i["required_workability_pct"])
    start = datetime.fromisoformat(i["forecast_start"])
    end = start + timedelta(hours=i["time_step_hours"] * (len(i["hs_m"]) - 1))
    forecast = assess_forecast_window(
        SeriesClient(i["hs_m"], start, i["time_step_hours"]), {"lat": 0.0, "lon": 0.0},
        start, end, hs_limit=i["hs_limit_m"], required_duration_hours=i["required_duration_hours"])
    met = pd.DataFrame({k: o[k] for k in ("hs_m", "tp_s", "wind_speed_ms")})
    vessels = [AccessLimits(**v) for v in o["vessels"]]
    table = om_tradeoff(met, vessels, task_hours=o["task_hours"],
                        downtime_cost_per_hour=o["downtime_cost_per_hour"])
    return {
        "inputs": i,
        "screen": {k: screen[k] for k in (
            "record_hours", "windows", "workability_pct", "calm_hours_pct", "longest_window_hours",
            "num_windows", "num_viable_windows", "mean_window_hours", "screening_status")},
        "screen_with_target_status": target["screening_status"],
        "forecast_first_viable_window_start": forecast["first_viable_window_start"],
        "om_tradeoff": [{k: (bool(v) if k == "feasible" else v) for k, v in row.items()}
                        for row in table.to_dict(orient="records")],
        "om_windows": [
            {k: w[k] for k in ("vessel", "windows_hours", "usable_window_count", "usable_window_pct")}
            for w in (access_windows(met, v, time_step_hours=o["step_hours"],
                                     task_hours=o["window_task_hours"]) for v in vessels)],
        "om_ctv_alpha_workability": access_workability(met, vessels[0], alpha=o["alpha"]),
        "hs_limit_sweep": [
            {"hs_limit_m": lim, **{k: r[k] for k in (
                "calm_hours_pct", "workability_pct", "longest_window_hours", "screening_status")}}
            for lim, r in ((lim, assess_weather_window(
                i["hs_m"], lim, i["required_duration_hours"], i["time_step_hours"]))
                for lim in i["sweep_hs_limit_m"])],
    }


def inventory_rows():
    """Bind the inventory to the public top-level names of the three modules."""
    names = []
    for module in MODULES:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, ast.Assign):
                found = [t.id for t in node.targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [(module, n) for n in found if not n.startswith("_")]
    if {n for _, n in names} != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the modules")
    return "".join(
        f"<tr><td><code>{html.escape(m[:-3])}.{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for m, n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, o, s = data["inputs"], data["inputs"]["om"], data["screen"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    series = ", ".join(f"{h:g}" for h in i["hs_m"])
    span_rows = "".join(
        f"<tr><td>{w['start_hours']:.1f}</td><td>{w['duration_hours']:.1f}</td>"
        f"<td>{'yes' if w['duration_hours'] >= i['required_duration_hours'] else 'no'}</td></tr>"
        for w in s["windows"])
    om_rows = "".join(
        f"<tr><td>{esc(r['vessel'])}</td><td>{r['workability_pct']:.3f}</td><td>{r['calendar_hours']:.3f}</td>"
        f"<td>{r['standby_hours']:.3f}</td><td>{r['vessel_cost']:.2f}</td><td>{r['downtime_cost']:.2f}</td>"
        f"<td>{r['total_cost']:.2f}</td></tr>" for r in data["om_tradeoff"])
    sweep_rows = "".join(
        f"<tr><td>{p['hs_limit_m']:.1f}</td><td>{p['calm_hours_pct']:.3f}</td><td>{p['workability_pct']:.3f}</td>"
        f"<td>{p['longest_window_hours']:.1f}</td><td>{esc(p['screening_status'])}</td></tr>"
        for p in data["hs_limit_sweep"])
    win = {w["vessel"]: w for w in data["om_windows"]}
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Weather window module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Weather window module report</h1>
<p>Persistence screening of an Hs series against an operational limit, forecast windows and O&amp;M vessel access trade-off; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic 3-hourly series of 12 samples (36 h) and an Hs limit of 1.5 m, the public API finds {len(s['windows'])} windows; {s['calm_hours_pct']:.3f} % of record hours are at or below the limit, and {s['workability_pct']:.3f} % lie in windows at least 9 h long [H, S]. One window of {s['longest_window_hours']:.1f} h fits the 9 h operation, so the screen gives {esc(s['screening_status'])}; with a required workability of 50 % it gives {esc(data['screen_with_target_status'])}. The O&amp;M trade-off ranks the CTV first on total cost for a 12 h task. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: the forecast path converted each sample with <code>float()</code> before the reading check, so a boolean or the text "1.0" became a calm hour and an empty sample raised TypeError. Five further findings are recorded in section 8. The module screens a record or forecast; it does not set an operational limit, an alpha factor or a design criterion.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> has three modules. <code>workflow</code> screens an Hs series against a limit for an operation of a required duration. <code>forecast</code> applies the same screen to a forecast client and reports the first viable window start. <code>om_workability</code> ranks vessel types by expected standby and cost from their access limits [S]. The <a href="../../../../src/digitalmodel/weather_window/docs/agent-pack.md">knowledge pack</a> lists scope and limits [W]. This report covers the public names of the three modules, one worked example and an Hs-limit sweep.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a site record, a vessel specification or a charter rate. Costs share one unnamed currency unit.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Hs series (-99 is a missing reading)</td><td>{series}</td><td>m</td><td>[H]</td></tr>
<tr><td>Hs limit; required duration; time step</td><td>{i['hs_limit_m']:.1f}; {i['required_duration_hours']:.1f}; {i['time_step_hours']:.1f}</td><td>m; h; h</td><td>[H]</td></tr>
<tr><td>Required workability (second run)</td><td>{i['required_workability_pct']:.1f}</td><td>%</td><td>[H]</td></tr>
<tr><td>O&amp;M Hs series, hourly</td><td>{", ".join(f"{h:g}" for h in o['hs_m'])}</td><td>m</td><td>[H]</td></tr>
<tr><td>O&amp;M wind series, hourly</td><td>{", ".join(f"{h:g}" for h in o['wind_speed_ms'])}</td><td>m/s</td><td>[H]</td></tr>
<tr><td>CTV limits; day rate</td><td>Hs 1.5, wind 12; 3000</td><td>m, m/s; per day</td><td>[H]</td></tr>
<tr><td>SOV limits; day rate</td><td>Hs 3.0, wind 15; 30000</td><td>m, m/s; per day</td><td>[H]</td></tr>
<tr><td>Task; downtime cost; alpha</td><td>{o['task_hours']:.1f}; {o['downtime_cost_per_hour']:.0f}; {o['alpha']:.1f}</td><td>h; per hour; -</td><td>[H]; alpha is a caller value, no table is held</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>A sample is workable when 0 &le; Hs &le; limit (equality passes); a negative or NaN reading ends a window and stays in the record. A window is a run of workable samples; its duration is the sample count times the step. calm_hours_pct = 100 x sum of window durations / record hours; workability_pct = 100 x sum of durations of windows at least the required duration / record hours. The screen passes when one window is long enough and, if given, workability_pct meets the target [S]. O&amp;M: with workable fraction p, calendar hours = task / p, standby = calendar - task, vessel cost = calendar / 24 x day rate, downtime cost = calendar x cost per hour; p ignores how workable hours are grouped [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public top-level names of <code>workflow</code>, <code>forecast</code> and <code>om_workability</code>; the package <code>__init__</code> declares none.</p>
<h2 id="s5">5. Worked example</h2>
<p>Persistence: samples 1 and 2 are workable (6 h from 0 h); sample 3 (2.0 m) breaks; samples 4 to 7 (1.4, 1.5, 1.3, 1.1 m; 1.5 m passes on equality) give 12 h from 9 h; sample 8 (2.5 m) breaks; sample 9 gives 3 h from 24 h; sample 10 (-99) breaks; samples 11 and 12 give 6 h from 30 h. Calm hours (6 + 12 + 3 + 6) / 36 = 75.000 %. Only the 12 h window is at least 9 h: workability 12 / 36 = 33.333 %, below a 50 % target, so that run fails [H]. The forecast path on the same series from 00:00 gives the first viable start at 09:00 [H, S].</p>
<p>O&amp;M: the CTV is workable in hours 1, 2, 6 and 7, p = 4 / 8 = 0.5; calendar 12 / 0.5 = 24 h, standby 12 h, vessel cost 24 / 24 x 3000 = 3000, downtime 24 x 100 = 2400, total 5400. The SOV is workable in hours 1 to 7, p = 0.875; calendar 13.714 h, vessel cost 17142.86, downtime 1371.43, total 18514.29. With alpha 0.8 the CTV Hs limit is 1.2 m and p = 3 / 8 = 0.375. For a 2 h task the CTV has {win['CTV']['usable_window_count']} usable windows ({win['CTV']['usable_window_pct']:.3f} % of hours) and the SOV {win['SOV']['usable_window_count']} ({win['SOV']['usable_window_pct']:.3f} %) [H].</p>
<table><thead><tr><th>Start [h]</th><th>Duration [h]</th><th>At least 9 h</th></tr></thead><tbody>{span_rows}</tbody></table>
<p class="caption">Table 4. Windows of the worked series from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/weather_window/</code> asserts window spans, missing readings, equality at the limit, forecast trimming and steps, and the O&amp;M costs by hand; <code>test_forecast_window.py</code> now also refuses boolean, text and empty forecast samples. <code>tests/reporting/test_weather_window_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic; no measured operation log or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Vessel</th><th>Workability [%]</th><th>Calendar [h]</th><th>Standby [h]</th><th>Vessel cost</th><th>Downtime cost</th><th>Total cost</th></tr></thead><tbody>{om_rows}</tbody></table>
<p class="caption">Table 5. O&amp;M trade-off for a 12 h task, cheapest first.</p>
<table><thead><tr><th>Hs limit [m]</th><th>Calm hours [%]</th><th>Workability [%]</th><th>Longest window [h]</th><th>Screen</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Hs-limit sweep of the worked series, required duration 9 h.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>assess_forecast_window</code> converted each sample with <code>float()</code> before the <code>window_spans</code> reading check (#6414): True and "1.0" became calm hours, and None raised TypeError although the docstring promises ValueError. Samples now pass the reading check [S, T].</li>
<li><b>F2, fixed.</b> Both the router and <code>assess_weather_window</code> reject a boolean <code>required_workability_pct</code> [S, T].</li>
<li><b>F3, open.</b> The result carries the label "DNV-OS-H101 / Noble Denton 0027 (weather windows)" and the workflow docstring lists DNV-ST-N001, DNV-RP-H103 and API RP 2MET, but no clause of any of them is implemented or cited with a clause number; the screen is a persistence count [S].</li>
<li><b>F4, open.</b> <code>om_tradeoff</code> calendar time task / p ignores persistence; for a task that cannot be split the window columns, not the cost, show whether it fits [S].</li>
<li><b>F5, open.</b> <code>mean_window_hours</code>, <code>p10_window_hours</code> and <code>p90_window_hours</code> are the rounded values of the persistence helper; decisions use unrounded durations [S].</li>
<li><b>F6, open.</b> <code>router</code> writes its summary JSON to <code>results/weather_window</code> relative to the configuration folder or the working directory when none is given [S].</li>
<li>NOT_EVALUATED: operational limit setting, alpha factors, forecast uncertainty, planned operation period and contingency time, wave period and direction limits in the persistence screen, and any code acceptance of an operation.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 needs the clause references from the held editions before the label is kept in a result. A planned operation period with contingency, and the alpha factor applied inside the persistence screen, would bring the screen closer to the marine operations method; both need a cited source first.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[W] <a href="../../../../src/digitalmodel/weather_window/docs/agent-pack.md">Weather window knowledge pack</a>.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Weather window module report

The [module report](index.html) reviews `{PACKAGE}`, works one synthetic
3-hourly Hs series by hand (windows, calm hours, workability, window fit),
the forecast path on the same series and a two-vessel O&M trade-off, and
sweeps the Hs limit. It records two fixed defects and four open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_weather_window_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_weather_window_module_report.py` checks the hand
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
