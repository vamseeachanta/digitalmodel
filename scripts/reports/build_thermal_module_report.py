# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the thermal module report: data-centre air side and ISO 8861 (#7116)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/thermal"
OUT = "docs/reports/modules/thermal"
MODULES = ("datacenter", "iso8861")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the data-centre air-side and ISO 8861 "
        "engine-room ventilation modules: code review, hand-calculated worked "
        "example and a liquid-cooling share sweep. rci counted a NaN inlet "
        "reading as inside the recommended range (four NaN readings scored "
        "RCI_HI = RCI_LO = 100 %); non-finite inlets are now refused."
    ),
}]
SOURCES = [f"{PACKAGE}/__init__.py"] + [f"{PACKAGE}/{m}.py" for m in MODULES] + [
    "scripts/reports/build_thermal_module_report.py",
    "tests/reporting/test_thermal_module_report.py",
    "tests/thermal/test_thermal_hand_calcs.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "datacenter.CP_AIR": ("-", "1006 J/(kg K)."),
    "datacenter.RHO_AIR": ("-", "1.19 kg/m3, about 22 C at sea level."),
    "datacenter.ASHRAE_RECOMMENDED": ("-", "Server inlet 18 to 27 C."),
    "datacenter.ASHRAE_A1_ALLOWABLE": ("-", "Server inlet 15 to 32 C."),
    "datacenter.ASHRAE_A2_ALLOWABLE": ("-", "Server inlet 10 to 35 C."),
    "datacenter.rack_mass_flow": ("Power [W]; rise [K]; cp [J/(kg K)].", "Air mass flow P / (cp dT) [kg/s]."),
    "datacenter.rci": ("Inlet temperatures [C]; recommended and allowable ranges.", "(RCI_HI, RCI_LO) [%]; ValueError for no or non-finite inlets."),
    "datacenter.rti": ("Return, supply [C]; equipment rise [K].", "RTI [%]."),
    "datacenter.classify": ("Inlet temperature [C].", "recommended, A1 allowable, A2 allowable or outside A2."),
    "datacenter.RowDesign": ("Racks; kW per rack; liquid share; rack rise [K]; supply [C]; supply ratio.", "Rack and supply air flow, mixed return [C] and RTI [%]."),
    "iso8861.RHO_AIR": ("-", "1.13 kg/m3 at 35 C."),
    "iso8861.CP_AIR": ("-", "1.01 kJ/(kg K)."),
    "iso8861.DT_DESIGN": ("-", "12.5 K design rise."),
    "iso8861.T_OUTSIDE_C": ("-", "35 C design outside air."),
    "iso8861.M_AD_TWO_STROKE": ("-", "0.0023 kg/(kW s) combustion air."),
    "iso8861.M_AD_FOUR_STROKE": ("-", "0.0020 kg/(kW s) combustion air."),
    "iso8861.HeatSource": ("Radiated heat [kW]; engine power [kW]; m_ad; generator kWe and efficiency; boiler.", "Heat [kW], combustion air and heat credit [kg/s]."),
    "iso8861.VentilationResult": ("-", "Combustion, heat and total air [m3/s], governing term, mixed rises [K]."),
    "iso8861.ventilation": ("Heat sources; dT [K]; rho; cp.", "VentilationResult; ValueError for non-positive dT, rho or cp."),
    "iso8861.typical_engine_room": ("-", "One 9 MW two-stroke main engine and two 1 MWe gensets (stated assumptions)."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "row": {"n_racks": 10, "rack_kw": 40.0, "liquid_fraction": 0.0, "rack_dt_k": 15.0,
            "supply_c": 20.0, "supply_ratio": 1.1},
    "inlets_c": [20.0, 22.0, 25.0, 28.0, 30.0, 16.0],
    "liquid_sweep": [0.0, 0.25, 0.5, 0.7, 0.8, 0.9],
    "sweep_rack_kw": 100.0,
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
    from digitalmodel.thermal import datacenter as dc
    from digitalmodel.thermal import iso8861 as iso

    i = INPUTS
    row = dc.RowDesign(**i["row"])
    hi, lo = dc.rci(i["inlets_c"])
    vent = iso.ventilation(iso.typical_engine_room())
    try:
        dc.rci([float("nan")] * 4)
        f1 = "accepted"
    except ValueError as exc:
        f1 = f"ValueError: {exc}"
    return {
        "inputs": i,
        "worked": {
            "row": row.as_dict(),
            "rci_hi_pct": hi, "rci_lo_pct": lo,
            "classes": [dc.classify(t) for t in i["inlets_c"]],
            "ventilation": vent.as_dict(),
            "f1_nan_inlets": f1,
        },
        "liquid_sweep": [
            dc.RowDesign(1, i["sweep_rack_kw"], x, 15.0, 20.0, 1.1).as_dict() for x in i["liquid_sweep"]
        ],
    }


def public_names():
    """Module-level public names of each module, read from the source."""
    names = []
    for m in MODULES:
        tree = ast.parse((ROOT / PACKAGE / f"{m}.py").read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, ast.Assign):
                found = [t.id for t in node.targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [f"{m}.{n}" for n in found if not n.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the package's module-level public names."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the package source")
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
    r, v = w["row"], w["ventilation"]
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    inlet_rows = "".join(
        f"<tr><td>{t:.1f}</td><td>{esc(c)}</td></tr>" for t, c in zip(i["inlets_c"], w["classes"]))
    source_rows = "".join(
        f"<tr><td>{esc(n)}</td><td>{s['heat_kw']:.3f}</td><td>{s['generator_loss_kw']:.3f}</td>"
        f"<td>{s['combustion_kg_s']:.4f}</td></tr>" for n, s in v["per_source"].items())
    sweep_rows = "".join(
        f"<tr><td>{p['liquid_fraction']:.2f}</td><td>{p['rack_air_kw']:.3f}</td><td>{p['rack_kg_s']:.4f}</td>"
        f"<td>{p['rack_m3_s']:.4f}</td><td>{p['return_c_hand']:.3f}</td></tr>" for p in data["liquid_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Thermal module report: data-centre air side and engine-room ventilation</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Thermal module report: data-centre air side and engine-room ventilation</h1>
<p>Rack air flow, Rack Cooling Index, Return Temperature Index and ISO 8861 engine-room ventilation air; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic pod (10 racks of 40 kW, all heat to air, 15 K rack rise, 20 C supply, supply ratio 1.1) each rack needs {r['rack_kg_s']:.4f} kg/s ({r['rack_m3_s']:.4f} m&sup3;/s) of air. The mixed return is {r['return_c_hand']:.3f} C and the RTI is {r['rti_hand_pct']:.3f} %, which indicates bypass air [H]. Six synthetic inlets give RCI<sub>HI</sub> {w['rci_hi_pct']:.3f} % and RCI<sub>LO</sub> {w['rci_lo_pct']:.3f} %; both are below the 90 % that the module docstring calls poor [H, S]. For the module's generic engine room the ISO 8861 supply air is {v['q_total_m3s']:.3f} m&sup3;/s, governed by {esc(v['governing'])} [H]. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: <code>rci</code> counted a NaN inlet reading as inside the recommended range, so four NaN readings scored RCI<sub>HI</sub> = RCI<sub>LO</sub> = 100 %. A missing sensor therefore read as a compliant room. Non-finite inlets are now refused. Four further findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds hand calculations behind the heat-transfer CFD cases: data-centre air side (<code>datacenter</code>), ISO 8861 engine-room ventilation (<code>iso8861</code>), a cold-plate resistance network, liquid cooling, a lumped resistance network and a subsea data-centre vessel [S]. This report covers the public names of <code>datacenter</code> and <code>iso8861</code>, one worked example and a liquid-cooling share sweep. <code>cold_plate</code>, <code>liquid_cooling</code>, <code>lumped_network</code> and <code>natick</code> are not covered by this revision and are listed as follow-up work on issue #7116.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The code values are module constants with the source the module docstring names [S]. Their editions and clause numbers have not been checked against publisher copies and are stated as the module gives them.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Pod: racks; kW per rack; liquid share</td><td>10; 40; 0</td><td>-; kW; -</td><td>[H]</td></tr>
<tr><td>Rack rise; supply; supply ratio</td><td>15; 20; 1.1</td><td>K; C; -</td><td>[H]</td></tr>
<tr><td>Air cp; density (data centre)</td><td>1006; 1.19</td><td>J/(kg K); kg/m&sup3;</td><td>[S] module constants</td></tr>
<tr><td>Inlets</td><td>{', '.join(f'{t:.0f}' for t in i['inlets_c'])}</td><td>C</td><td>[H]</td></tr>
<tr><td>Recommended; A1 allowable; A2 allowable inlet</td><td>18 to 27; 15 to 32; 10 to 35</td><td>C</td><td>[S] ASHRAE TC 9.9 Thermal Guidelines, 5th ed., as the module docstring states</td></tr>
<tr><td>RCI and RTI definitions</td><td>-</td><td>-</td><td>[S] Herrlin, ASHRAE Transactions 111(2), 2005, and Herrlin 2007, as the module docstring states</td></tr>
<tr><td>ISO 8861 air density; cp; design rise; outside air</td><td>1.13; 1.01; 12.5; 35</td><td>kg/m&sup3;; kJ/(kg K); K; C</td><td>[S] ISO 8861:1998 design basis, as the module docstring states</td></tr>
<tr><td>Combustion air, two-stroke; four-stroke</td><td>0.0023; 0.0020</td><td>kg/(kW s)</td><td>[S] ISO 8861:1998 default without maker data, as the module docstring states</td></tr>
<tr><td>Engine room: main engine; gensets; alternator efficiency</td><td>9,000 kW; 2 x 1,000 kWe; 0.96</td><td>-</td><td>[S] <code>typical_engine_room</code>, stated assumptions</td></tr>
<tr><td>Radiated heat: main engine; genset diesel</td><td>1.2 % of MCR; 3.0 % of output</td><td>-</td><td>[S] <code>typical_engine_room</code>, stated assumptions, not maker data</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Rack air: m = P (1 - liquid share) / (c<sub>p</sub> &Delta;T). Supply air = racks &times; m &times; supply ratio; mixed return T<sub>s</sub> + racks &times; P<sub>air</sub> / (m<sub>supply</sub> c<sub>p</sub>); RTI = (T<sub>return</sub> - T<sub>supply</sub>) / &Delta;T<sub>equipment</sub> &times; 100 %. RCI<sub>HI</sub> = [1 - &Sigma;(T<sub>x</sub> - T<sub>max,rec</sub>) / (n (T<sub>max,all</sub> - T<sub>max,rec</sub>))] &times; 100 % over inlets above the recommended maximum; RCI<sub>LO</sub> likewise below the minimum. ISO 8861: q<sub>c</sub> = &Sigma; P m<sub>ad</sub> / &rho;; q<sub>h</sub> = max(&Sigma;&Phi; / (&rho; c &Delta;T) - [0.4 (q<sub>dp</sub> + q<sub>dg</sub>) + q<sub>b</sub>], 0); q = max(q<sub>c</sub> + q<sub>h</sub>, 1.5 q<sub>c</sub>); generator loss P<sub>el</sub> (1 - &eta;) / &eta; [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>datacenter</code> and <code>iso8861</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Pod: m = 40,000 / (1006 &times; 15) = 40,000 / 15,090 = {r['rack_kg_s']:.4f} kg/s per rack, {r['rack_m3_s']:.4f} m&sup3;/s at 1.19 kg/m&sup3;. Supply 10 &times; 2.6508 &times; 1.1 = {r['supply_kg_s']:.4f} kg/s; return 20 + 15 / 1.1 = {r['return_c_hand']:.3f} C; RTI (15 / 1.1) / 15 = 1 / 1.1 = {r['rti_hand_pct']:.3f} % [H].</p>
<p>RCI: inlets above 27 C exceed by 1 and 3 K, sum 4 K; RCI<sub>HI</sub> = (1 - 4 / (6 &times; 5)) &times; 100 = {w['rci_hi_pct']:.3f} %. The 16 C inlet is 2 K below 18 C; RCI<sub>LO</sub> = (1 - 2 / (6 &times; 3)) &times; 100 = {w['rci_lo_pct']:.3f} % [H].</p>
<table><thead><tr><th>Inlet [C]</th><th>Class</th></tr></thead><tbody>{inlet_rows}</tbody></table>
<p class="caption">Table 4. Inlet classes from the public API.</p>
<p>Engine room: main engine radiated 0.012 &times; 9,000 = 108.000 kW, combustion 9,000 &times; 0.0023 = 20.700 kg/s. Each genset engine is 1,000 / 0.96 = 1,041.667 kW: radiated 31.250 kW, alternator loss 1,000 &times; 0.04 / 0.96 = 41.667 kW, combustion 2.0833 kg/s. Heat {v['heat_kw']:.3f} kW; q<sub>c</sub> = 24.8667 / 1.13 = {v['q_combustion_m3s']:.3f} m&sup3;/s; gross heat air 253.833 / (1.13 &times; 1.01 &times; 12.5) = {v['q_heat_gross_m3s']:.3f} m&sup3;/s; deduction 0.4 &times; 24.8667 / 1.13 = {v['q_heat_deduction_m3s']:.3f} m&sup3;/s; q<sub>h</sub> = {v['q_heat_m3s']:.3f} m&sup3;/s. q<sub>c</sub> + q<sub>h</sub> = 30.996 m&sup3;/s is below 1.5 q<sub>c</sub> = {v['q_total_m3s']:.3f} m&sup3;/s, which governs [H].</p>
<table><thead><tr><th>Source</th><th>Heat [kW]</th><th>Generator loss [kW]</th><th>Combustion air [kg/s]</th></tr></thead><tbody>{source_rows}</tbody></table>
<p class="caption">Table 5. ISO 8861 heat sources of <code>typical_engine_room</code> from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/thermal/test_thermal_hand_calcs.py</code> asserts the rack flow, RCI, RTI, classes and the ISO 8861 flows by hand, and the F1 refusal. <code>tests/reporting/test_thermal_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on synthetic inputs and module constants; no measured room data or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Liquid share [-]</th><th>Air heat [kW]</th><th>Air flow [kg/s]</th><th>Air flow [m&sup3;/s]</th><th>Return [C]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Air side of one 100 kW rack against the share of heat taken by direct liquid cooling (15 K rise, 20 C supply, supply ratio 1.1).</p>
<p>The air flow falls in proportion to the air share of the heat: at a liquid share of 0.8 a 100 kW rack needs the air of a 20 kW rack. The return temperature does not change with the share, because supply ratio and rack rise are fixed. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>rci([nan, nan, nan, nan])</code> returned (100.0, 100.0): a NaN fails both range comparisons and counted as inside. It now raises <code>{esc(w['f1_nan_inlets'])}</code> [S, T].</li>
<li><b>F2, open.</b> With combustion air ducted to the turbochargers, the module's own energy balance gives a room rise of {v['rise_exhaust_ducted_combustion_k']:.3f} K for the generic engine room, above the {v['rise_design_k']:.1f} K design rise; with room air drawn by the engines it gives {v['rise_mixed_room_air_combustion_k']:.3f} K. The result reports both rises but flags neither [S].</li>
<li><b>F3, open.</b> <code>RowDesign</code> does not check the liquid share (a share above 1 gives negative air heat) or the supply ratio (0 raises ZeroDivisionError) [S].</li>
<li><b>F4, open.</b> <code>HeatSource</code> does not check the generator efficiency: 0 raises ZeroDivisionError and a value above 1 gives a negative loss. Negative radiated heat is not refused [S].</li>
<li><b>F5, open.</b> The ASHRAE ranges, the RCI and RTI definitions and the ISO 8861 clause numbers and design values are stated as the module docstrings give them; they are not checked against publisher copies here [S].</li>
<li>NOT_EVALUATED: <code>cold_plate</code>, <code>liquid_cooling</code>, <code>lumped_network</code> and <code>natick</code>; humidity and dew point; air distribution and recirculation in a room; engine-room heat from maker data; class-society ventilation rules.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F4 are small input checks with a test each and are recommended as follow-up issues. F2 is recommended as a flag in <code>VentilationResult</code> when a computed rise exceeds the design rise. The four modules not covered here should each receive a report revision. A ventilation design should use maker heat-radiation data, not the generic percentages.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and docstrings; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Thermal module report: data-centre air side and engine-room ventilation

The [module report](index.html) reviews `datacenter` and `iso8861` in
`{PACKAGE}`, works a rack pod, the Rack Cooling Index and the ISO 8861
ventilation of a generic engine room by hand, and sweeps the liquid-cooling
share. It records one fixed defect (`rci` counted NaN inlets as compliant)
and four open findings. The other thermal modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_thermal_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_thermal_module_report.py` checks the hand calculation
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
