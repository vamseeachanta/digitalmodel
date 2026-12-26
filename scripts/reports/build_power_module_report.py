# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the power module report: microgrid droop control core (#7106)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/power"
MODULE = "microgrid/droop_control"
OUT = "docs/reports/modules/power"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the power package core, microgrid droop "
        "control: code review, hand-calculated worked example and a load sweep. "
        "Four fail-opens are fixed. A NaN load returned 0 kW served with 0 kW "
        "unserved. A non-isochronous 0 % droop generator carried nothing while "
        "its rating counted as capacity (1500 kW load, 1000 kW served, 0 kW "
        "unserved). The droop-only solver returned the midpoint of the next "
        "interval instead of the converged point (1500 kW capacity served "
        "1492.45 kW at full load). A NaN target split gave a 10 % droop, and "
        "splits not summing to 1 were accepted."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Independent review corrected the positive infinity history and the "
        "zero-droop replay. The solver rejects invalid records, inconsistent "
        "nominal frequencies, negative loads and unconverged balances. "
        "Recommendations preserve the split or raise an error. The sweep "
        "adds 1450 kW to check operation with only B below rating."
    ),
}]
SOURCES = [
    f"{PACKAGE}/microgrid/droop_control.py",
    "scripts/reports/build_power_module_report.py",
    "tests/reporting/test_power_module_report.py",
    "tests/power/microgrid/test_droop_control.py",
    "tests/power/microgrid/test_droop_inputs_7106.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "GovernorDroop": ("Rated power [kW]; droop [%] in [0, 10]; nominal frequency [Hz].", "Settings record; ValueError outside the ranges."),
    "AVRDroop": ("Rated reactive power [kVAR]; droop [%] in [0, 10]; nominal voltage [V].", "Settings record; ValueError outside the ranges."),
    "Generator": ("Identifier; GovernorDroop; AVRDroop; isochronous flag.", "Generator record."),
    "power_at_frequency": ("GovernorDroop; frequency [Hz].", "P = P_r (f_nom - f) / (f_nom d) [kW], clipped to [0, P_r]."),
    "reactive_at_voltage": ("AVRDroop; voltage [V].", "Q = Q_r (V_nom - V) / (V_nom d) [kVAR], clipped to [0, Q_r]."),
    "parallel_load_sharing": ("Generators; load [kW]; nominal frequency [Hz].", "Frequency [Hz], output per generator [kW, % rated], unserved load [kW]."),
    "recommend_droop_settings": ("Generators; target load fractions summing to 1.", "Droop [%] per generator, average 5 %, refused outside [0.01, 10]."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "a": {"rated_kw": 1000.0, "droop_pct": 4.0}, "b": {"rated_kw": 500.0, "droop_pct": 5.0},
    "nominal_freq_hz": 60.0, "load_kw": 900.0, "curve_freq_hz": 59.0,
    "avr": {"rated_kvar": 600.0, "droop_pct": 4.0, "nominal_v": 480.0, "voltage_v": 470.4},
    "splits": [0.6, 0.4],
    "load_sweep_kw": [300.0, 600.0, 900.0, 1200.0, 1400.0, 1450.0, 1500.0, 1800.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.power.microgrid import droop_control as dc

    i = INPUTS

    def gen(name, iso=False, rated=None, droop=None):
        g = i[name]
        kw = g["rated_kw"] if rated is None else rated
        pct = g["droop_pct"] if droop is None else droop
        return dc.Generator(name, dc.GovernorDroop(kw, pct, i["nominal_freq_hz"]),
                            dc.AVRDroop(0.6 * kw, 4.0, 480.0), iso)

    pair = [gen("a"), gen("b")]
    av = i["avr"]
    try:
        dc.parallel_load_sharing([gen("a", droop=0.0), gen("b", rated=1000.0)], 1500.0)
        f2 = "accepted"
    except ValueError as exc:
        f2 = f"ValueError: {exc}"
    return {
        "inputs": i,
        "worked": {
            "curve_a_kw": dc.power_at_frequency(pair[0].governor, i["curve_freq_hz"]),
            "reactive_kvar": dc.reactive_at_voltage(dc.AVRDroop(av["rated_kvar"], av["droop_pct"], av["nominal_v"]),
                                                    av["voltage_v"]),
            "droop_only": dc.parallel_load_sharing(pair, i["load_kw"], i["nominal_freq_hz"]),
            "isochronous_a": dc.parallel_load_sharing([gen("a", iso=True), gen("b")], i["load_kw"],
                                                      i["nominal_freq_hz"]),
            "recommended_droop_pct": dc.recommend_droop_settings(
                [gen("a", rated=1000.0), gen("b", rated=1000.0)], i["splits"]),
            "f2_zero_droop": f2,
        },
        "load_sweep": [dc.parallel_load_sharing(pair, load, i["nominal_freq_hz"]) for load in i["load_sweep_kw"]],
    }


def public_names():
    """Module-level public names of droop_control, read from the source."""
    tree = ast.parse((ROOT / PACKAGE / f"{MODULE}.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, (ast.FunctionDef, ast.ClassDef)) and not node.name.startswith("_"):
            names.append(node.name)
    return names


def inventory_rows():
    """Bind the inventory to the module's public names."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the module source")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    d, iso = w["droop_only"], w["isochronous_a"]
    pa, pb = (o["power_kw"] for o in d["gen_outputs"])
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{load:.0f}</td><td>{r['frequency_hz']:.4f}</td><td>{r['gen_outputs'][0]['power_kw']:.2f}</td>"
        f"<td>{r['gen_outputs'][1]['power_kw']:.2f}</td><td>{r['unserved_kw']:.2f}</td></tr>"
        for load, r in zip(i["load_sweep_kw"], data["load_sweep"], strict=True))
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Power module report: microgrid droop control</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Power module report: microgrid droop control</h1>
<p>Governor and AVR droop curves, parallel load sharing of islanded generators and recommended droop settings; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For two synthetic droop generators on a 60 Hz island (1000 kW at 4 % droop and 500 kW at 5 %) carrying 900 kW, the public API gives a frequency of {d['frequency_hz']:.4f} Hz with {pa:.2f} kW and {pb:.2f} kW, and no unserved load [H, S]. The hand solution is 58.4571 Hz, 642.86 kW and 257.14 kW; the solver stops within 0.01 kW of the load, and the test holds it to that tolerance [T]. With the 1000 kW machine isochronous, it carries all 900 kW at 60 Hz, because in this module a droop machine produces nothing at nominal frequency [S].</p>
<p>Revision A addressed four faults. A NaN load returned 0 kW served and 0 kW unserved. A non-isochronous 0 % droop machine carried nothing while its rating counted as capacity, so a 1500 kW load on two 1000 kW machines served 1000 kW and reported 0 kW unserved. The droop-only solver returned the midpoint of the next interval instead of the converged point: at full load, 1500 kW of capacity served 1492.45 kW and reported 0 kW unserved. A NaN target split gave a 10 % droop recommendation. The solver now rejects invalid inputs and returns the converged point at full load. Revision B also rejects distorted splits and negative loads. Section 8 gives the limits.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds load flow, protection relay coordination, IEC 61850 GOOSE messages, commissioning sequences, a data-centre campus topology and cost model, and microgrid energy management [S]. This report covers its core calculation for islanded generation, <code>{MODULE}</code>. It includes the module's public names, one worked example and a load sweep. The other sub-packages are not covered by this revision and are listed as follow-up work on issue #7106. <code>protection/relay_coordination</code> already has a knowledge pack with retained diagnostic probes.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a generator data sheet or a design case.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Generator A rating; droop</td><td>1000; 4</td><td>kW; %</td><td>[H]</td></tr>
<tr><td>Generator B rating; droop</td><td>500; 5</td><td>kW; %</td><td>[H]</td></tr>
<tr><td>Nominal frequency; island load</td><td>60; 900</td><td>Hz; kW</td><td>[H]</td></tr>
<tr><td>AVR: rating; droop; nominal voltage; voltage</td><td>600; 4; 480; 470.4</td><td>kVAR; %; V; V</td><td>[H]</td></tr>
<tr><td>Target split for two 1000 kW machines</td><td>0.6; 0.4</td><td>-</td><td>[H]</td></tr>
<tr><td>Average droop of recommendations</td><td>5</td><td>%</td><td>[S] module choice, a normalization choice with no design criterion established</td></tr>
<tr><td>Solver power tolerance</td><td>0.01</td><td>kW</td><td>[S] upper bound, also limited to 0.1 % of the load within capacity</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For positive fractional droop d [D], P = P<sub>r</sub> (f<sub>nom</sub> - f) / (f<sub>nom</sub> d), clipped to [0, P<sub>r</sub>]. Zero output is therefore at nominal frequency, and rated output at f<sub>nom</sub> (1 - d). With droop machines only, the solver bisects on frequency until &Sigma;P is within the tolerance of the load capped at total rating. Failure to converge raises ValueError. Load above the total rating is reported as unserved. Isochronous machines hold nominal frequency and share the remainder in proportion to rating. Below saturation, output shares depend on rating divided by droop. For positive fractions summing to one within 1e-9, recommended droop is d<sub>i</sub> &prop; P<sub>r,i</sub> / s<sub>i</sub>, scaled to an average of 5 % [S]. Applicability of IEEE 1547.4-2011 section 5 is not established because the publisher text was unavailable. The clipping limits, zero output at zero droop in the standalone curves and isochronous dispatch are model choices [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>{MODULE}</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Curve: generator A at 59 Hz gives 1000 &times; 1 / (60 &times; 0.04) = {w['curve_a_kw']:.3f} kW. AVR: 600 &times; (480 - 470.4) / (480 &times; 0.04) = 600 &times; 9.6 / 19.2 = {w['reactive_kvar']:.3f} kVAR [H].</p>
<p>Sharing: below saturation &Sigma;P = &Delta;f / f<sub>nom</sub> &times; (1000 / 0.04 + 500 / 0.05) = 35,000 &Delta;f / 60. For 900 kW: &Delta;f = 900 &times; 60 / 35,000 = 1.542857 Hz, f = 58.457143 Hz, P<sub>A</sub> = 25,000 &times; 1.542857 / 60 = 642.857 kW and P<sub>B</sub> = 257.143 kW. The API gives {d['frequency_hz']:.6f} Hz, {pa:.3f} kW and {pb:.3f} kW [H, S]. A reaches its rating at &Delta;f = 2.4 Hz, where the load is 1400 kW. Above that, B alone takes the increment, and the full 1500 kW is reached at 57.0 Hz. At 1450 kW, B carries 450 kW and the frequency is 60 &minus; 3 &times; 450 / 500 = 57.3 Hz.</p>
<p>Isochronous A: B gives 0 kW at 60 Hz, so A carries {iso['gen_outputs'][0]['power_kw']:.3f} kW at {iso['frequency_hz']:.1f} Hz. Recommended droop for a 0.6 / 0.4 split of two 1000 kW machines: raw values 1000 / 0.6 = 1666.67 and 1000 / 0.4 = 2500, scale (1666.67 + 2500) / (2 &times; 5) = 416.667, droops {w['recommended_droop_pct'][0]:.3f} % and {w['recommended_droop_pct'][1]:.3f} % [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/power/microgrid/test_droop_inputs_7106.py</code> checks input limits, convergence and that served plus unserved load equals the load at full capacity. <code>tests/reporting/test_power_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call. Frequencies are checked to 1e-4 Hz below saturation, and every row is checked for a power balance within 0.01 kW and utilisation within 0.002 percentage points. The test also rebuilds the report byte for byte and checks the manifest digests [T]. The comparator is hand arithmetic on synthetic inputs; no measured island data or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Load [kW]</th><th>Frequency [Hz]</th><th>A [kW]</th><th>B [kW]</th><th>Unserved [kW]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 4. Load sweep, generators A and B in droop, 60 Hz nominal.</p>
<p>Frequency falls linearly at 60 / 35,000 Hz per kW until A saturates at 1400 kW. From there it falls faster, at 0.006 Hz per kW, because only B responds. At 1500 kW and above the frequency is not unique: every frequency at or below 57.0 Hz gives 1500 kW. The solver reports one point in that range, and the load above 1500 kW is unserved. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A NaN load returned nominal frequency and zero served and unserved load. Positive infinity gave infinite unserved load. The solver rejects non-finite loads, invalid generator records and non-positive or mismatched nominal frequencies [S, T].</li>
<li><b>F2, fixed.</b> A non-isochronous 0 % droop machine produced 0 kW at every frequency, while its rating counted as capacity. With 1500 kW of load on 1000 kW at 0 % plus 1000 kW at 5 %, the solver served 1000 kW and reported 0 kW unserved. It now raises <code>{esc(w['f2_zero_droop'])}</code> [S, T].</li>
<li><b>F3, fixed.</b> The droop-only bisection broke on the power tolerance after it had moved a bound. It then returned the midpoint of the new interval, not the point that met the tolerance. At 1500 kW on the 1500 kW pair it served 1492.45 kW and reported 0 kW unserved. The solver returns the converged point or raises ValueError if frequency resolution prevents a balance [S, T].</li>
<li><b>F4, fixed.</b> <code>recommend_droop_settings</code> turned a NaN split into a 10 % droop through its clamp, and accepted splits summing to 0.6. Both are now refused [S, T].</li>
<li><b>F5, fixed.</b> For equal ratings and fractions 0.9999 and 0.0001, a 5 % mean requires 0.001 % and 9.999 %. The former falls below 0.01 %. Recommendations outside [0.01, 10] % now raise ValueError because clipping changes the split [S, T].</li>
<li><b>F6, fixed.</b> The solver rejects negative load. Zero load gives zero output at nominal frequency [S, T].</li>
<li><b>F7, model limit.</b> All governors share the island nominal frequency. At that frequency a droop unit supplies 0 kW. In a mixed group, demand above isochronous capacity is unserved. The recommendation assumes droop units only [S].</li>
<li>NOT_EVALUATED: dynamics (inertia, governor time constants), reactive-power sharing between parallel machines, frequency limits of any grid code, and the sub-packages <code>analysis</code>, <code>commissioning</code>, <code>datacenter</code>, the rest of <code>microgrid</code>, <code>protection</code> and <code>protocols</code>.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A separate no-load speed setting would extend the model (F7). The other sub-packages should each receive a report revision. A frequency study for a real island should use the governor settings from the generator data sheets.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[D] <a href="https://github.com/NREL-Sienna/PowerSimulationsDynamics.jl/blob/03acde980eaae3e6c41a71958bce1556d05c1ab9/docs/src/component_models/outer_control.md#L36-L58">PowerSimulationsDynamics.jl, outer control, equations 2f and 2g</a>. With steady measurements, zero power references and per-unit slopes on the respective ratings, the active and reactive droop relations agree. This comparison of linear slopes does not validate a physical governor or AVR.</li>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and docstrings; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Power module report: microgrid droop control

The [module report](index.html) reviews `{MODULE}` in `{PACKAGE}`.
It works the droop curves by hand, shares an island load between two
generators and recommends droop settings for a target split. It also sweeps
the island load to the total rating and beyond. It records six corrected findings
and the common no-load frequency assumption. The other power sub-packages are not
covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_power_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_power_module_report.py` checks the hand calculation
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
