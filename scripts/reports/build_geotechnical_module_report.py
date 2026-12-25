# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the geotechnical module report: alpha-method pile capacity (#7103)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/geotechnical"
OUT = "docs/reports/modules/geotechnical"
MODULES = ("pile_capacity",)
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the alpha-method axial pile capacity API "
        "(pile_capacity): code review, hand-calculated single-layer and "
        "three-layer capacities and an Su/sigma_v' sweep. alpha_method_capacity "
        "accepted a negative or NaN diameter (D = -1 m gave -1868.012 kN) and "
        "alpha_method_capacity_multilayer accepted a negative, zero or NaN "
        "layer thickness (a -10 m layer subtracted its friction); both are now "
        "refused."
    ),
}]
SOURCES = [f"{PACKAGE}/__init__.py", f"{PACKAGE}/pile_capacity.py", f"{PACKAGE}/piles.py",
    "scripts/reports/build_geotechnical_module_report.py",
    "tests/reporting/test_geotechnical_module_report.py",
    "tests/geotechnical/test_pile_capacity_inputs_7103.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "pile_capacity.PileCapacityResult": ("-", "Total, shaft and tip capacity [kN], alpha and unit friction [kPa] of the tip layer, standard and tip basis."),
    "pile_capacity.alpha_method_capacity": ("D [m]; L [m]; Su [kPa]; sigma_v' [kPa]; Nc; wall [m] or tip condition.", "PileCapacityResult for one uniform clay layer."),
    "pile_capacity.alpha_method_capacity_multilayer": ("D [m]; layers (thickness [m], Su [kPa], sigma_v' [kPa]) top to bottom; Nc; wall [m] or tip condition.", "PileCapacityResult; shaft summed over layers, tip from the last layer."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "single": {"D": 1.0, "L": 20.0, "Su": 50.0, "sigma_v": 100.0},
    "layers": [[10.0, 30.0, 60.0], [15.0, 60.0, 150.0], [5.0, 100.0, 80.0]],
    "wall_m": 0.025,
    "psi_sweep": [0.25, 0.5, 1.0, 2.0, 4.0],
    "sweep_sigma_v": 100.0,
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


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.geotechnical import pile_capacity as pc

    i = INPUTS
    s = i["single"]
    single = pc.alpha_method_capacity(s["D"], s["L"], s["Su"], s["sigma_v"], tip_condition="closed")
    layers = [tuple(x) for x in i["layers"]]
    multi = pc.alpha_method_capacity_multilayer(s["D"], layers, tip_condition="closed")
    walled = pc.alpha_method_capacity(s["D"], s["L"], s["Su"], s["sigma_v"], wall_thickness_m=i["wall_m"])
    per_layer = []
    for t, su, sv in layers:
        r = pc.alpha_method_capacity(s["D"], t, su, sv, tip_condition="closed")
        per_layer.append({"thickness_m": t, "su_kpa": su, "sigma_v_kpa": sv, "alpha": r.alpha,
                          "unit_friction_kpa": r.unit_skin_friction_kpa, "shaft_kn": r.skin_friction_kn})
    sweep = []
    for psi in i["psi_sweep"]:
        r = pc.alpha_method_capacity(s["D"], s["L"], psi * i["sweep_sigma_v"], i["sweep_sigma_v"],
                                     tip_condition="closed")
        sweep.append({"psi": psi, "alpha": r.alpha, "unit_friction_kpa": r.unit_skin_friction_kpa,
                      "shaft_kn": r.skin_friction_kn, "total_kn": r.total_capacity_kn})
    return {
        "inputs": i,
        "worked": {
            "single": vars(single), "multilayer": vars(multi), "walled": vars(walled),
            "per_layer": per_layer,
            "f1_negative_diameter": _refusal(lambda: pc.alpha_method_capacity(
                -1.0, 20.0, 50.0, 100.0, tip_condition="closed")),
            "f2_negative_layer": _refusal(lambda: pc.alpha_method_capacity_multilayer(
                1.0, [(20.0, 50.0, 100.0), (-10.0, 80.0, 200.0)], tip_condition="closed")),
        },
        "psi_sweep": sweep,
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
    w = data["worked"]
    s, m, wl = w["single"], w["multilayer"], w["walled"]
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    layer_rows = "".join(
        f"<tr><td>{k}</td><td>{p['thickness_m']:.1f}</td><td>{p['su_kpa']:.0f}</td><td>{p['sigma_v_kpa']:.0f}</td>"
        f"<td>{p['su_kpa'] / p['sigma_v_kpa']:.3f}</td><td>{p['alpha']:.5f}</td><td>{p['unit_friction_kpa']:.3f}</td>"
        f"<td>{p['shaft_kn']:.3f}</td></tr>" for k, p in enumerate(w["per_layer"], start=1))
    sweep_rows = "".join(
        f"<tr><td>{p['psi']:.2f}</td><td>{p['alpha']:.5f}</td><td>{p['unit_friction_kpa']:.3f}</td>"
        f"<td>{p['shaft_kn']:.1f}</td><td>{p['total_kn']:.1f}</td></tr>" for p in data["psi_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Geotechnical module report: alpha-method axial pile capacity in clay</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Geotechnical module report: alpha-method axial pile capacity in clay</h1>
<p>Shaft friction by the alpha method, tip bearing and their sum for one or several clay layers; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic 1.0 m closed-ended pile, 20 m in uniform clay with S<sub>u</sub> 50 kPa and &sigma;'<sub>v</sub> 100 kPa, the axial compression capacity is {s['total_capacity_kn']:.3f} kN: shaft {s['skin_friction_kn']:.3f} kN at &alpha; {s['alpha']:.5f}, tip {s['end_bearing_kn']:.3f} kN [H]. The same pile through three synthetic layers (30 m) has {m['total_capacity_kn']:.3f} kN [H]. These are unfactored capacities; no factor of safety or resistance factor is applied, and no design is accepted here. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found two defects, now fixed. <code>alpha_method_capacity</code> did not check the diameter: D = -1 m returned a capacity of -1,868.012 kN and NaN returned NaN. <code>alpha_method_capacity_multilayer</code> did not check layer thickness: a -10 m layer subtracted its friction from the shaft, and a NaN layer made the whole result NaN. Both are now refused. Four further findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds about 40 modules: CPT interpretation, soil profiles, axial and lateral pile capacity, p-y curves, pile drivability, scour, slope stability, spudcan penetration, mudmats, gravity bases, anchors and liquefaction [S]. This report covers <code>pile_capacity</code>, the alpha-method axial capacity API over the kernels in <code>piles.py</code>, with one worked example, a three-layer case and an S<sub>u</sub>/&sigma;'<sub>v</sub> sweep. The other modules are not covered by this revision and are listed as follow-up work on issue #7103.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The method and the default N<sub>c</sub> carry the sources the module docstrings name [S]; the API RP 2GEO clause numbers have not been checked against a held edition here.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Pile diameter; embedded length</td><td>1.0; 20</td><td>m</td><td>[H]</td></tr>
<tr><td>S<sub>u</sub>; &sigma;'<sub>v</sub> (single layer)</td><td>50; 100</td><td>kPa</td><td>[H]</td></tr>
<tr><td>Layers (thickness, S<sub>u</sub>, &sigma;'<sub>v</sub>)</td><td>(10, 30, 60); (15, 60, 150); (5, 100, 80)</td><td>m, kPa, kPa</td><td>[H]</td></tr>
<tr><td>Wall thickness at the tip (open-ended case)</td><td>0.025</td><td>m</td><td>[H]</td></tr>
<tr><td>&alpha; = 0.5 &psi;<sup>-0.5</sup> (&psi; &le; 1), 0.5 &psi;<sup>-0.25</sup> (&psi; &gt; 1), &alpha; &le; 1.0</td><td>-</td><td>-</td><td>[S] API RP 2GEO Sec. 8.1.3, as the module docstring states</td></tr>
<tr><td>End bearing factor N<sub>c</sub></td><td>9.0</td><td>-</td><td>[S] API RP 2A-WSD 21st ed. (2000) with Supplement 3 (2007), Eq. 6.4.2-3, recorded in <code>citations/edition_evidence.yaml</code>, as the module docstring states</td></tr>
<tr><td>Open-ended tip: lesser of plugged and unplugged</td><td>-</td><td>-</td><td>[S] API RP 2GEO Sec. 8.1.2, as <code>piles.tip_resistance</code> states</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>&psi; = S<sub>u</sub> / &sigma;'<sub>v</sub>; &alpha; as in Table 2; f = &alpha; S<sub>u</sub>; shaft Q<sub>f</sub> = &pi; D &Sigma; f<sub>i</sub> t<sub>i</sub>; tip Q<sub>p</sub> = N<sub>c</sub> S<sub>u,tip</sub> &pi; D&sup2; / 4 for a closed or plugged tip. An open-ended pile with a stated wall takes the lesser of Q<sub>p</sub> and the unplugged value Q<sub>p</sub> (1 - r&sup2;) + Q<sub>f</sub> r, r = 1 - 2 t<sub>w</sub> / D. Q = Q<sub>f</sub> + Q<sub>p</sub> [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>pile_capacity</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Single layer: &psi; = 50 / 100 = 0.5; &alpha; = 0.5 &times; 0.5<sup>-0.5</sup> = 0.5 &times; 1.414214 = {s['alpha']:.5f}; f = 0.707107 &times; 50 = {s['unit_skin_friction_kpa']:.3f} kPa. Shaft &pi; &times; 1.0 &times; 20 &times; 35.355 = {s['skin_friction_kn']:.3f} kN; tip 9 &times; 50 &times; &pi; / 4 = {s['end_bearing_kn']:.3f} kN; Q = {s['total_capacity_kn']:.3f} kN [H].</p>
<p>Open-ended with a 0.025 m wall: r = 0.95; unplugged 353.429 &times; (1 - 0.9025) + 2,221.441 &times; 0.95 = 2,144.829 kN, which exceeds the plugged 353.429 kN, so the tip is {esc(wl['tip_condition'])} and Q = {wl['total_capacity_kn']:.3f} kN [H].</p>
<table><thead><tr><th>Layer</th><th>Thickness [m]</th><th>S<sub>u</sub> [kPa]</th><th>&sigma;'<sub>v</sub> [kPa]</th><th>&psi; [-]</th><th>&alpha; [-]</th><th>f [kPa]</th><th>Shaft [kN]</th></tr></thead><tbody>{layer_rows}</tbody></table>
<p class="caption">Table 4. Shaft friction by layer from the public API (D = 1.0 m).</p>
<p>Three layers: shaft {m['skin_friction_kn']:.3f} kN, the sum of Table 4; tip 9 &times; 100 &times; &pi; / 4 = {m['end_bearing_kn']:.3f} kN from the last layer; Q = {m['total_capacity_kn']:.3f} kN [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/geotechnical/test_pile_capacity_inputs_7103.py</code> asserts the single-layer capacity by hand, the equality of the one-layer multilayer call and the F1 and F2 refusals; the existing <code>tests/geotechnical/test_pile_capacity_composite.py</code> covers the API further. <code>tests/reporting/test_geotechnical_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on synthetic inputs; no load test, site data or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>&psi; = S<sub>u</sub>/&sigma;'<sub>v</sub> [-]</th><th>&alpha; [-]</th><th>f [kPa]</th><th>Shaft [kN]</th><th>Q [kN]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Single-layer capacity of the 1.0 m, 20 m pile against &psi; at &sigma;'<sub>v</sub> 100 kPa.</p>
<p>At &psi; 0.25 the relation gives &alpha; = 1.0, the cap. The two branches meet at &psi; = 1 with &alpha; = 0.5, so the unit friction is continuous. Above &psi; = 1 the unit friction still rises with S<sub>u</sub>, but more slowly: a fourfold rise in S<sub>u</sub> from 100 to 400 kPa raises f by a factor of 2.83. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>alpha_method_capacity(-1.0, 20, 50, 100, tip_condition="closed")</code> returned -1,868.012 kN. Now: <code>{esc(w['f1_negative_diameter'])}</code> [S, T].</li>
<li><b>F2, fixed.</b> <code>alpha_method_capacity_multilayer</code> with layers (20, 50, 100) and (-10, 80, 200) returned 800.010 kN. Now: <code>{esc(w['f2_negative_layer'])}</code> [S, T].</li>
<li><b>F3, open.</b> A layer tuple of the wrong length raises Python's unpacking error (<code>too many values to unpack</code>) without naming the layer [S].</li>
<li><b>F4, open.</b> The single-layer form applies one &psi; to the whole length; for clay whose S<sub>u</sub> and &sigma;'<sub>v</sub> rise with depth it is a uniform-soil idealization, and the caller should use the multilayer form [S].</li>
<li><b>F5, open.</b> The result reports &alpha; and f of the tip layer only; the per-layer values are not returned [S].</li>
<li><b>F6, open.</b> The API RP 2GEO clause numbers are stated as the module docstrings give them; they are not checked against a publisher copy here [S].</li>
<li>NOT_EVALUATED: sand layers (<code>piles.axial_capacity</code>), tension capacity, set-up and cyclic degradation, factors of safety, lateral response and every module outside <code>pile_capacity</code>.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F5 are small API changes with a test each and are recommended as follow-up issues. The other modules of the package should each receive a report revision, starting with <code>piles</code> (sand and mixed profiles) and <code>cpt</code>. A pile design should use site S<sub>u</sub> and &sigma;'<sub>v</sub> profiles and the factors of the governing code, not these synthetic values.</p>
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


README = f"""# Geotechnical module report: alpha-method axial pile capacity in clay

The [module report](index.html) reviews `pile_capacity` in `{PACKAGE}`,
works a single-layer and a three-layer clay pile by hand and sweeps the ratio
Su/sigma_v'. It records two fixed defects (a negative diameter and a negative
layer thickness were accepted) and four open findings. The other geotechnical
modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_geotechnical_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_geotechnical_module_report.py` checks the hand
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
