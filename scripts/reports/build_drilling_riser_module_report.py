# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the drilling_riser module report: the API RP 16Q tension chain (#7102)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re
from types import SimpleNamespace

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/drilling_riser"
OUT = "docs/reports/modules/drilling_riser"
MODULES = ("stackup", "assembly")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the tension core of drilling_riser (stackup "
        "and assembly): code review, hand-calculated slip-ring and minimum top "
        "tension with one tensioner lost, rig capability check and a mud-weight "
        "sweep. check_rig_capability counted a negative failure count as extra "
        "surviving units (7 of 6 installed) and read PASS; it now refuses a "
        "negative, fractional or non-finite count and a negative or non-finite "
        "demand. tensioner_system_factor truncated 1.5 failed units to 1; it now "
        "refuses a count with a fraction."
    ),
}]
SOURCES = [f"{PACKAGE}/__init__.py"] + [f"{PACKAGE}/{m}.py" for m in MODULES] + [
    "scripts/reports/build_drilling_riser_module_report.py",
    "tests/reporting/test_drilling_riser_module_report.py",
    "tests/drilling_riser/test_tension_chain_counts_7102.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "stackup.SAFETY_FACTOR_TENSION": ("-", "1.25, a project default; the module states it is not an API RP 16Q factor."),
    "stackup.F_WT_DEFAULT": ("-", "1.05 submerged weight tolerance factor."),
    "stackup.F_BT_DEFAULT": ("-", "0.96 buoyancy loss and tolerance factor."),
    "stackup.SAFETY_FACTOR_BARLOW": ("-", "1.5 wall thickness safety factor (default)."),
    "stackup.top_tension_required": ("Submerged weight [kN]; factor [-].", "Weight x factor [kN]; a flat screen."),
    "stackup.wall_thickness_required": ("OD [mm]; pressure [MPa]; SMYS [MPa]; SF [-].", "Barlow wall P OD SF / (2 SMYS) [mm]."),
    "stackup.effective_tension": ("Top tension [kN]; submerged weight [kN]; depth share [-].", "T_top - W depth share [kN]."),
    "stackup.minimum_slip_ring_tension": ("Ws, Bn [kN]; Ai [m2]; mud and seawater weight density [kN/m3] and column [m]; f_wt, f_bt.", "T_SRmin [kN]."),
    "assembly.StackupItem": ("Normalized component record; integer count >= 1.", "One component type of a stack-up."),
    "assembly.RiserStackupModel": ("StackupItem tuple; RSU and rig handles.", "Net, dry and gross weight, uplift and length; fails closed on missing data."),
    "assembly.tensioner_system_factor": ("Units N; failed n (whole numbers); efficiency Rf in (0, 1].", "N / (Rf (N - n)) [-]."),
    "assembly.minimum_top_tension_16q": ("T_SRmin [kN]; N; n; Rf; fleet-angle factor >= 1.", "Minimum top tension [kN]."),
    "assembly.RigCapabilityCheck": ("-", "Demand, capacity [kN], utilization, unit count, verdict, reason."),
    "assembly.check_rig_capability": ("Demand [kN]; rig interface row; n_fail (whole number >= 0).", "PASS, EXCEEDS or INSUFFICIENT_DATA."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "slip_ring": {"submerged_weight_kn": 2000.0, "buoyancy_uplift_kn": 1500.0,
                  "internal_area_m2": 0.18, "mud_density_kn_m3": 15.0, "mud_column_m": 1500.0,
                  "seawater_density_kn_m3": 10.05, "seawater_column_m": 1500.0},
    "tensioners": {"n_units": 6, "n_fail": 1, "efficiency": 0.9, "fleet_angle_factor": 1.0},
    "rig": {"rig_ref": "synthetic", "tensioner_type": "direct-acting", "n_tensioners": 6,
            "n_tension_wires": None, "tensioner_capacity_kips": 150.0,
            "tensioner_capacity_basis": "per_unit"},
    "barlow": {"od_mm": 533.4, "design_pressure_mpa": 10.0, "smys_mpa": 552.0},
    "depth_share": 0.5,
    "mud_sweep_kn_m3": [10.05, 12.0, 14.0, 16.0, 18.0, 20.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def _refusal(call):
    try:
        call()
    except (TypeError, ValueError) as exc:
        return f"{type(exc).__name__}: {exc}"
    return "accepted"


def _chain(slip, tens, rig):
    from digitalmodel.drilling_riser import assembly, stackup

    t_sr = stackup.minimum_slip_ring_tension(**slip)
    factor = assembly.tensioner_system_factor(tens["n_units"], tens["n_fail"], tens["efficiency"])
    t_min = assembly.minimum_top_tension_16q(t_sr, **tens)
    check = assembly.check_rig_capability(t_min, rig, n_fail=tens["n_fail"])
    return {"t_srmin_kn": t_sr, "system_factor": factor, "t_min_kn": t_min,
            "capacity_kn": check.capacity_kn, "utilization": check.utilization,
            "verdict": check.verdict}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.drilling_riser import assembly, stackup

    i = INPUTS
    rig = SimpleNamespace(**i["rig"])
    worked = _chain(i["slip_ring"], i["tensioners"], rig)
    net = i["slip_ring"]["submerged_weight_kn"] - i["slip_ring"]["buoyancy_uplift_kn"]
    worked["net_submerged_kn"] = net
    worked["flat_screen_kn"] = stackup.top_tension_required(net)
    worked["effective_tension_kn"] = stackup.effective_tension(worked["t_min_kn"], net, i["depth_share"])
    worked["barlow_wall_mm"] = stackup.wall_thickness_required(**i["barlow"])
    worked["f1_negative_n_fail"] = _refusal(lambda: assembly.check_rig_capability(worked["t_min_kn"], rig, n_fail=-1))
    worked["f1_negative_demand"] = _refusal(lambda: assembly.check_rig_capability(-5.0, rig, n_fail=1))
    worked["f2_fractional_n_fail"] = _refusal(lambda: assembly.tensioner_system_factor(8, 1.5, 0.9))
    worked["f3_depth_share_1_5_kn"] = stackup.effective_tension(1000.0, 800.0, 1.5)
    sweep = []
    for mud in i["mud_sweep_kn_m3"]:
        row = _chain(dict(i["slip_ring"], mud_density_kn_m3=mud), i["tensioners"], rig)
        row["mud_density_kn_m3"] = mud
        sweep.append(row)
    return {"inputs": i, "worked": worked, "mud_sweep": sweep}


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
            elif isinstance(node, ast.AnnAssign) and isinstance(node.target, ast.Name):
                found = [node.target.id]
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
    s = i["slip_ring"]
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{p['mud_density_kn_m3']:.2f}</td><td>{p['t_srmin_kn']:.1f}</td><td>{p['t_min_kn']:.1f}</td>"
        f"<td>{p['utilization']:.3f}</td><td>{esc(p['verdict'])}</td></tr>" for p in data["mud_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Drilling riser module report: API RP 16Q tension chain</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Drilling riser module report: API RP 16Q tension chain</h1>
<p>Minimum slip-ring tension, minimum top tension with tensioners lost, rig tensioner capacity check and the flat-factor screen; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic string (W<sub>s</sub> 2,000 kN, B<sub>n</sub> 1,500 kN, 15.0 kN/m&sup3; mud over 1,500 m) the minimum slip-ring tension is {w['t_srmin_kn']:.1f} kN and the minimum top tension with one of six tensioners lost at R<sub>f</sub> 0.90 is {w['t_min_kn']:.1f} kN [H]. Five surviving 150-kip units give {w['capacity_kn']:.1f} kN, a utilization of {w['utilization']:.3f} against the limit of 1.000; the verdict is {esc(w['verdict'])} [H, S]. The flat 1.25 screen on the net submerged weight gives {w['flat_screen_kn']:.1f} kN, {100 * w['flat_screen_kn'] / w['t_min_kn']:.1f} % of the 16Q value, because it carries no mud column and no tensioner loss; it is not a minimum tension [H]. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found two defects, now fixed. <code>check_rig_capability</code> with <code>n_fail=-1</code> counted 7 surviving units of 6 installed (4,670.631 kN) and read PASS; a negative demand also read PASS. <code>tensioner_system_factor</code> truncated a count of 1.5 failed units to 1. Both functions now refuse such inputs. Four further findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds about 70 modules: stack-up and tension, section properties, operability, tool passage, damping, heave and riser travel, conductor capacity, drift-off, campaign preparation and monitoring replay [S]. This report covers its tension core, the public names of <code>stackup</code> and <code>assembly</code>, with one worked example and a mud-weight sweep. The other modules are not covered by this revision and are listed as follow-up work on issue #7102.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The factors f<sub>wt</sub> and f<sub>bt</sub> are module defaults with the source the module docstring names [S]; their clause text has not been checked against a held edition of API RP 16Q, as the module itself states.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Submerged steel weight W<sub>s</sub>; buoyancy uplift B<sub>n</sub></td><td>{s['submerged_weight_kn']:.0f}; {s['buoyancy_uplift_kn']:.0f}</td><td>kN</td><td>[H]</td></tr>
<tr><td>Internal area A<sub>i</sub></td><td>{s['internal_area_m2']:.3f}</td><td>m&sup2;</td><td>[H]</td></tr>
<tr><td>Mud weight density; column</td><td>{s['mud_density_kn_m3']:.2f}; {s['mud_column_m']:.0f}</td><td>kN/m&sup3;; m</td><td>[H]</td></tr>
<tr><td>Seawater weight density; column</td><td>{s['seawater_density_kn_m3']:.2f}; {s['seawater_column_m']:.0f}</td><td>kN/m&sup3;; m</td><td>[H]</td></tr>
<tr><td>f<sub>wt</sub>; f<sub>bt</sub></td><td>1.05; 0.96</td><td>-</td><td>[S] ABS Guidance Notes on Drilling Riser Analysis (2017), Sec. 3, Subsec. 3, item iii), Eq. (3.2); API RP 16Q 2nd ed. (2017), as the module docstring states</td></tr>
<tr><td>Tensioner factor N / (R<sub>f</sub> (N - n))</td><td>-</td><td>-</td><td>[S] same ABS Guidance Notes, Eq. (3.1), as the module docstring states</td></tr>
<tr><td>Tensioners N; lost n; efficiency R<sub>f</sub>; fleet-angle factor</td><td>6; 1; 0.90; 1.00</td><td>-</td><td>[H] caller inputs; the module holds no default for R<sub>f</sub></td></tr>
<tr><td>Unit capacity, per-unit basis</td><td>150</td><td>kips</td><td>[H]; 1 kip = 4.44822 kN [S]</td></tr>
<tr><td>Flat screen factor</td><td>1.25</td><td>-</td><td>[S] project default, uncited, as the module states</td></tr>
<tr><td>Barlow: OD; pressure; SMYS; SF</td><td>533.4; 10.0; 552; 1.5</td><td>mm; MPa; MPa; -</td><td>[H]; SF is the module default [S]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>T<sub>SRmin</sub> = W<sub>s</sub> f<sub>wt</sub> - B<sub>n</sub> f<sub>bt</sub> + A<sub>i</sub> (d<sub>m</sub> H<sub>m</sub> - d<sub>w</sub> H<sub>w</sub>). T<sub>min</sub> = T<sub>SRmin</sub> N / (R<sub>f</sub> (N - n)) &times; fleet-angle factor. Capacity on a per-unit basis = (N - n) &times; unit rating; on a system basis = rating &times; (N - n) / N; an unstated basis gives INSUFFICIENT_DATA. Utilization = T<sub>min</sub> / capacity, PASS when at most 1.0 to 1e-9 relative. Flat screen T = W &times; 1.25. Effective tension T<sub>top</sub> - W &times; depth share. Barlow t = P OD SF / (2 SMYS) [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>stackup</code> and <code>assembly</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Slip ring: 2,000 &times; 1.05 = 2,100.0 kN; 1,500 &times; 0.96 = 1,440.0 kN; mud term 0.18 &times; (15.0 &times; 1,500 - 10.05 &times; 1,500) = 0.18 &times; 7,425 = 1,336.5 kN; T<sub>SRmin</sub> = 2,100.0 - 1,440.0 + 1,336.5 = {w['t_srmin_kn']:.1f} kN [H].</p>
<p>Top tension: 6 / (0.90 &times; 5) = {w['system_factor']:.6f}; T<sub>min</sub> = 1,996.5 &times; 1.333333 &times; 1.00 = {w['t_min_kn']:.1f} kN. Capacity 5 &times; 150 &times; 4.44822 = {w['capacity_kn']:.3f} kN; utilization 2,662.0 / 3,336.165 = {w['utilization']:.6f}, {esc(w['verdict'])} against 1.0 [H].</p>
<p>Flat screen: net weight 2,000 - 1,500 = {w['net_submerged_kn']:.1f} kN; 500 &times; 1.25 = {w['flat_screen_kn']:.1f} kN. Effective tension at mid-length: 2,662.0 - 500 &times; 0.5 = {w['effective_tension_kn']:.1f} kN. Barlow wall: 10.0 &times; 533.4 &times; 1.5 / (2 &times; 552) = 8,001 / 1,104 = {w['barlow_wall_mm']:.3f} mm [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/drilling_riser/test_tension_chain_counts_7102.py</code> asserts the capacity and utilization by hand and the F1 and F2 refusals; the existing <code>tests/drilling_riser/test_assembly.py</code> and <code>test_input_checks_and_small_values.py</code> assert the 16Q composition. <code>tests/reporting/test_drilling_riser_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on synthetic inputs and module constants; no rig data, riser analysis or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Mud weight density [kN/m&sup3;]</th><th>T<sub>SRmin</sub> [kN]</th><th>T<sub>min</sub>, one unit lost [kN]</th><th>Utilization [-]</th><th>Verdict</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 4. Tension chain of the synthetic string against mud weight (six 150-kip units, one lost, R<sub>f</sub> 0.90).</p>
<p>Each 1 kN/m&sup3; of mud adds 0.18 &times; 1,500 = 270 kN to the slip-ring tension and 360 kN to the top tension. With seawater in the riser the top tension is {data['mud_sweep'][0]['t_min_kn']:.1f} kN; from 18 kN/m&sup3; ({data['mud_sweep'][4]['t_min_kn']:.1f} kN, utilization {data['mud_sweep'][4]['utilization']:.3f}) the five surviving units are exceeded. The mud term governs the demand of this string. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>check_rig_capability(2662.0, rig, n_fail=-1)</code> returned capacity 4,670.631 kN from 7 surviving units of 6 and PASS; a demand of -5.0 kN read PASS and a NaN demand read EXCEEDS with no reason. Now: <code>{esc(w['f1_negative_n_fail'])}</code>; <code>{esc(w['f1_negative_demand'])}</code> [S, T].</li>
<li><b>F2, fixed.</b> <code>tensioner_system_factor(8, 1.5, 0.9)</code> truncated 1.5 to 1 and returned 1.270. Now: <code>{esc(w['f2_fractional_n_fail'])}</code>. Whole-number floats such as 8.0 are still accepted [S, T].</li>
<li><b>F3, open.</b> <code>effective_tension</code> accepts a depth share above 1: <code>effective_tension(1000, 800, 1.5)</code> returns {w['f3_depth_share_1_5_kn']:.1f} kN, a point below the mudline [S].</li>
<li><b>F4, open.</b> <code>RiserStackupModel.from_records</code> applies <code>int()</code> to a record's count, so a count of 1.5 becomes one joint before <code>StackupItem</code> checks it [S].</li>
<li><b>F5, open.</b> <code>top_tension_required</code> is a flat screen on submerged weight with an uncited 1.25 factor. In this example it gives {w['flat_screen_kn']:.1f} kN against {w['t_min_kn']:.1f} kN from the 16Q chain; its name reads as a requirement [S, H].</li>
<li><b>F6, open.</b> The API RP 16Q clause text and the ABS equation numbers are stated as the module docstrings give them; they are not checked against publisher copies here [S].</li>
<li>NOT_EVALUATED: dynamic tension, stroke and recoil; riser angles and stresses; the fleet-angle factor of a real wireline rig; every module outside <code>stackup</code> and <code>assembly</code>.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F4 are small input checks with a test each and are recommended as follow-up issues. F5 should be settled by renaming the flat screen or documenting it beside the 16Q chain in the public API. The other modules of the package should each receive a report revision. A tension design should use rig tensioner data and a held edition of API RP 16Q, not these synthetic values.</p>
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


README = f"""# Drilling riser module report: API RP 16Q tension chain

The [module report](index.html) reviews `stackup` and `assembly` in
`{PACKAGE}`, works the minimum slip-ring tension, the minimum top tension
with one tensioner lost and the rig capacity check by hand, and sweeps the mud
weight. It records two fixed defects (a negative failure count read PASS; a
fractional failure count was truncated) and four open findings. The other
drilling_riser modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_drilling_riser_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_drilling_riser_module_report.py` checks the hand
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
