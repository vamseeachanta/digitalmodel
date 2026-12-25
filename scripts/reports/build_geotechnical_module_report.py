# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the geotechnical module report: axial pile capacity in clay and sand (#7103)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/geotechnical"
OUT = "docs/reports/modules/geotechnical"
MODULES = ("pile_capacity", "piles")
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
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "Adds the piles module: API inventory of the clay, sand (Table 1) and "
        "tip kernels, a hand-calculated clay over medium dense over dense sand "
        "profile with an unplugged open-ended tip, a closed-tip variant and a "
        "dense-sand sigma_v' sweep that shows where the limiting friction and "
        "bearing govern. tip_resistance accepted a negative or non-finite "
        "diameter (D = -1 m gave +78.540 kN), a negative bearing (q = -100 kPa "
        "gave -78.540 kN) and a NaN shaft friction (the plugged value was "
        "returned silently); all are now refused."
    ),
}]
SOURCES = [f"{PACKAGE}/__init__.py", f"{PACKAGE}/pile_capacity.py", f"{PACKAGE}/piles.py",
    "scripts/reports/build_geotechnical_module_report.py",
    "tests/reporting/test_geotechnical_module_report.py",
    "tests/geotechnical/test_pile_capacity_inputs_7103.py",
    "tests/geotechnical/test_piles_inputs_7103.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "pile_capacity.PileCapacityResult": ("-", "Total, shaft and tip capacity [kN], alpha and unit friction [kPa] of the tip layer, standard and tip basis."),
    "pile_capacity.alpha_method_capacity": ("D [m]; L [m]; Su [kPa]; sigma_v' [kPa]; Nc; wall [m] or tip condition.", "PileCapacityResult for one uniform clay layer."),
    "pile_capacity.alpha_method_capacity_multilayer": ("D [m]; layers (thickness [m], Su [kPa], sigma_v' [kPa]) top to bottom; Nc; wall [m] or tip condition.", "PileCapacityResult; shaft summed over layers, tip from the last layer."),
    "piles.STANDARD": ("-", "Standard label carried by every result: API RP 2GEO."),
    "piles.DEFAULT_NC": ("-", "Clay end-bearing factor Nc = 9.0."),
    "piles.validate_pile_inputs": ("D [m]; L [m]; Su [kPa]; sigma_v' [kPa], each optional.", "None; raises ValueError outside the project's typical screening ranges (not code limits)."),
    "piles.SkinFrictionClayResult": ("-", "Unit friction [kPa] and alpha of one clay layer."),
    "piles.SandDesignParameters": ("beta; f_lim [kPa]; Nq; q_lim [kPa]; source text.", "Validated sand parameters; all four positive and finite, source required."),
    "piles.SAND_TABLE_SOURCE": ("-", "Citation text of the sand table."),
    "piles.SAND_TABLE_1": ("-", "(density, soil) to beta, f_lim [kPa], Nq, q_lim [kPa] for six sand and sand-silt classes."),
    "piles.sand_design_parameters": ("Relative density class; soil (sand or sand-silt).", "SandDesignParameters from Table 1; loose sand and silt refused."),
    "piles.SkinFrictionSandResult": ("-", "Unit friction [kPa], beta and whether the limit governs."),
    "piles.EndBearingResult": ("-", "Unit end bearing [kPa] and whether the limit governs."),
    "piles.AxialCapacityResult": ("-", "Total, shaft and tip capacity [kN], tip basis and sand parameter sources."),
    "piles.skin_friction_clay": ("Su [kPa]; sigma_v' [kPa]; validate flag.", "SkinFrictionClayResult, f = alpha Su."),
    "piles.skin_friction_sand": ("sigma_v' [kPa]; SandDesignParameters.", "SkinFrictionSandResult, f = min(beta sigma_v', f_lim)."),
    "piles.end_bearing_clay": ("Su at the tip [kPa]; Nc.", "EndBearingResult, q = Nc Su."),
    "piles.end_bearing_sand": ("sigma_v' at the tip [kPa]; SandDesignParameters.", "EndBearingResult, q = min(Nq sigma_v', q_lim)."),
    "piles.TIP_CONDITIONS": ("-", "Accepted stated tip conditions: closed, plugged, open_lower_bound."),
    "piles.tip_resistance": ("q [kPa]; D [m]; shaft friction [kN]; wall [m] or tip condition.", "Tip resistance [kN] and its basis (plugged, unplugged or stated)."),
    "piles.axial_capacity": ("D [m]; L [m]; clay and sand layer dicts top to bottom; wall [m] or tip condition.", "AxialCapacityResult; shaft summed over layers, tip from the last layer."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a design.
INPUTS = {
    "single": {"D": 1.0, "L": 20.0, "Su": 50.0, "sigma_v": 100.0},
    "layers": [[10.0, 30.0, 60.0], [15.0, 60.0, 150.0], [5.0, 100.0, 80.0]],
    "wall_m": 0.025,
    "psi_sweep": [0.25, 0.5, 1.0, 2.0, 4.0],
    "sweep_sigma_v": 100.0,
    "mixed": [
        {"type": "clay", "thickness_m": 10.0, "su_kpa": 30.0, "sigma_v_kpa": 40.0},
        {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 120.0, "relative_density": "medium dense"},
        {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 280.0, "relative_density": "dense"},
    ],
    "sand_sweep_sigma_v": [50.0, 100.0, 200.0, 250.0, 300.0],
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
    from digitalmodel.geotechnical import piles

    mixed = piles.axial_capacity(s["D"], 30.0, i["mixed"], wall_thickness_m=i["wall_m"])
    mixed_closed = piles.axial_capacity(s["D"], 30.0, i["mixed"], tip_condition="closed")
    mixed_layers = []
    for layer in i["mixed"]:
        if layer["type"] == "clay":
            r = piles.skin_friction_clay(layer["su_kpa"], layer["sigma_v_kpa"])
            f, coeff, limited = r.unit_friction_kpa, r.alpha, False
        else:
            par = piles.sand_design_parameters(layer["relative_density"])
            r = piles.skin_friction_sand(layer["sigma_v_kpa"], par)
            f, coeff, limited = r.unit_friction_kpa, r.beta, r.limited
        mixed_layers.append({"type": layer["type"], "thickness_m": layer["thickness_m"],
                             "sigma_v_kpa": layer["sigma_v_kpa"], "coefficient": coeff,
                             "unit_friction_kpa": f, "limited": limited,
                             "shaft_kn": f * math.pi * s["D"] * layer["thickness_m"]})
    dense = piles.sand_design_parameters("dense")
    sand_sweep = []
    for sv in i["sand_sweep_sigma_v"]:
        fr = piles.skin_friction_sand(sv, dense)
        q = piles.end_bearing_sand(sv, dense)
        sand_sweep.append({"sigma_v_kpa": sv, "unit_friction_kpa": fr.unit_friction_kpa,
                           "friction_limited": fr.limited, "unit_bearing_kpa": q.unit_bearing_kpa,
                           "bearing_limited": q.limited})
    return {
        "inputs": i,
        "piles": {
            "mixed": vars(mixed), "mixed_closed": vars(mixed_closed), "per_layer": mixed_layers,
            "dense_parameters": vars(dense),
            "f7_negative_diameter": _refusal(lambda: piles.tip_resistance(
                100.0, -1.0, 50.0, tip_condition="closed")),
            "f7_negative_bearing": _refusal(lambda: piles.tip_resistance(
                -100.0, 1.0, 50.0, wall_thickness_m=0.02)),
            "f7_nan_shaft": _refusal(lambda: piles.tip_resistance(
                100.0, 1.0, float("nan"), wall_thickness_m=0.02)),
        },
        "sand_sweep": sand_sweep,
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
    pl = data["piles"]
    mx, mc, dp = pl["mixed"], pl["mixed_closed"], pl["dense_parameters"]
    yes = {True: "yes", False: "no"}
    mixed_rows = "".join(
        f"<tr><td>{k}</td><td>{esc(p['type'])}</td><td>{p['thickness_m']:.1f}</td><td>{p['sigma_v_kpa']:.0f}</td>"
        f"<td>{p['coefficient']:.5f}</td><td>{p['unit_friction_kpa']:.3f}</td><td>{yes[p['limited']]}</td>"
        f"<td>{p['shaft_kn']:.3f}</td></tr>" for k, p in enumerate(pl["per_layer"], start=1))
    sand_rows = "".join(
        f"<tr><td>{p['sigma_v_kpa']:.0f}</td><td>{p['unit_friction_kpa']:.1f}</td><td>{yes[p['friction_limited']]}</td>"
        f"<td>{p['unit_bearing_kpa']:.0f}</td><td>{yes[p['bearing_limited']]}</td></tr>" for p in data["sand_sweep"])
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
<title>Geotechnical module report: axial pile capacity in clay and sand</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Geotechnical module report: axial pile capacity in clay and sand</h1>
<p>Shaft friction by the alpha method in clay and the beta method with limiting values in sand, tip bearing and their sum; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic 1.0 m closed-ended pile, 20 m in uniform clay with S<sub>u</sub> 50 kPa and &sigma;'<sub>v</sub> 100 kPa, the axial compression capacity is {s['total_capacity_kn']:.3f} kN: shaft {s['skin_friction_kn']:.3f} kN at &alpha; {s['alpha']:.5f}, tip {s['end_bearing_kn']:.3f} kN [H]. The same pile through three synthetic layers (30 m) has {m['total_capacity_kn']:.3f} kN [H]. These are unfactored capacities; no factor of safety or resistance factor is applied, and no design is accepted here. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found two defects, now fixed. <code>alpha_method_capacity</code> did not check the diameter: D = -1 m returned a capacity of -1,868.012 kN and NaN returned NaN. <code>alpha_method_capacity_multilayer</code> did not check layer thickness: a -10 m layer subtracted its friction from the shaft, and a NaN layer made the whole result NaN. Both are now refused. Four further findings are recorded in section 8.</p>
<p>Revision B adds <code>piles</code>. A synthetic 1.0 m open-ended pile with a 0.025 m wall, 30 m through clay over medium dense sand over dense sand, has an axial compression capacity of {mx['total_capacity_kn']:.3f} kN: shaft {mx['skin_friction_kn']:.3f} kN and an {esc(mx['tip_condition'])} tip of {mx['end_bearing_kn']:.3f} kN [H]. The dense-sand friction and bearing are both at their Table 1 limits. Closed-ended, the same pile has {mc['total_capacity_kn']:.3f} kN. <code>tip_resistance</code> accepted a negative diameter (D = -1 m gave +78.540 kN, because the square hides the sign), a negative unit bearing (-100 kPa gave -78.540 kN) and a NaN shaft friction (the plugged value was returned silently); these are now refused (F7).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds about 40 modules: CPT interpretation, soil profiles, axial and lateral pile capacity, p-y curves, pile drivability, scour, slope stability, spudcan penetration, mudmats, gravity bases, anchors and liquefaction [S]. This report covers <code>pile_capacity</code>, the alpha-method axial capacity API, with one worked example, a three-layer case and an S<sub>u</sub>/&sigma;'<sub>v</sub> sweep (revision A), and the kernels in <code>piles</code> for clay, sand and mixed profiles with a three-layer worked example and a dense-sand &sigma;'<sub>v</sub> sweep (revision B). The other modules are not covered by this revision and are listed as follow-up work on issue #7103.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The method and the default N<sub>c</sub> carry the sources the module docstrings name [S]; the API RP 2GEO clause numbers have not been checked against a held edition here.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Pile diameter; embedded length</td><td>1.0; 20</td><td>m</td><td>[H]</td></tr>
<tr><td>S<sub>u</sub>; &sigma;'<sub>v</sub> (single layer)</td><td>50; 100</td><td>kPa</td><td>[H]</td></tr>
<tr><td>Layers (thickness, S<sub>u</sub>, &sigma;'<sub>v</sub>)</td><td>(10, 30, 60); (15, 60, 150); (5, 100, 80)</td><td>m, kPa, kPa</td><td>[H]</td></tr>
<tr><td>Wall thickness at the tip (open-ended case)</td><td>0.025</td><td>m</td><td>[H]</td></tr>
<tr><td>&alpha; = 0.5 &psi;<sup>-0.5</sup> (&psi; &le; 1), 0.5 &psi;<sup>-0.25</sup> (&psi; &gt; 1), &alpha; &le; 1.0</td><td>-</td><td>-</td><td>[S] API RP 2GEO Sec. 8.1.3, as the module docstring states</td></tr>
<tr><td>End bearing factor N<sub>c</sub></td><td>9.0</td><td>-</td><td>[S] API RP 2A-WSD 21st ed. (2000) with Supplement 3 (2007), Eq. 6.4.2-3, recorded in <code>citations/edition_evidence.yaml</code>, as the module docstring states</td></tr>
<tr><td>Mixed profile (type, thickness, &sigma;'<sub>v</sub>)</td><td>clay 10 m, S<sub>u</sub> 30 kPa, 40 kPa; medium dense sand 10 m, 120 kPa; dense sand 10 m, 280 kPa</td><td>m, kPa</td><td>[H]</td></tr>
<tr><td>Medium dense sand: &beta;; f<sub>lim</sub></td><td>0.37; 81</td><td>-; kPa</td><td>[S] API RP 2GEO (2011) Sec. 8.1.4, Table 1, as <code>piles.SAND_TABLE_1</code> states</td></tr>
<tr><td>Dense sand: &beta;; f<sub>lim</sub>; N<sub>q</sub>; q<sub>lim</sub></td><td>{dp['beta']:.2f}; {dp['limiting_friction_kpa']:.0f}; {dp['nq']:.0f}; {dp['limiting_bearing_kpa']:,.0f}</td><td>-; kPa; -; kPa</td><td>[S] API RP 2GEO (2011) Sec. 8.1.4, Table 1, as <code>piles.SAND_TABLE_1</code> states</td></tr>
<tr><td>Open-ended tip: lesser of plugged and unplugged</td><td>-</td><td>-</td><td>[S] API RP 2GEO Sec. 8.1.2, as <code>piles.tip_resistance</code> states</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>&psi; = S<sub>u</sub> / &sigma;'<sub>v</sub>; &alpha; as in Table 2; f = &alpha; S<sub>u</sub>; shaft Q<sub>f</sub> = &pi; D &Sigma; f<sub>i</sub> t<sub>i</sub>; tip Q<sub>p</sub> = N<sub>c</sub> S<sub>u,tip</sub> &pi; D&sup2; / 4 for a closed or plugged tip. An open-ended pile with a stated wall takes the lesser of Q<sub>p</sub> and the unplugged value Q<sub>p</sub> (1 - r&sup2;) + Q<sub>f</sub> r, r = 1 - 2 t<sub>w</sub> / D. Q = Q<sub>f</sub> + Q<sub>p</sub> [S]. In sand (<code>piles</code>), f = min(&beta; &sigma;'<sub>v</sub>, f<sub>lim</sub>) and q = min(N<sub>q</sub> &sigma;'<sub>v</sub>, q<sub>lim</sub>) with the Table 1 values; <code>axial_capacity</code> sums the shaft over clay and sand layers and takes the tip from the last layer through <code>tip_resistance</code> [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of <code>pile_capacity</code> and <code>piles</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Single layer: &psi; = 50 / 100 = 0.5; &alpha; = 0.5 &times; 0.5<sup>-0.5</sup> = 0.5 &times; 1.414214 = {s['alpha']:.5f}; f = 0.707107 &times; 50 = {s['unit_skin_friction_kpa']:.3f} kPa. Shaft &pi; &times; 1.0 &times; 20 &times; 35.355 = {s['skin_friction_kn']:.3f} kN; tip 9 &times; 50 &times; &pi; / 4 = {s['end_bearing_kn']:.3f} kN; Q = {s['total_capacity_kn']:.3f} kN [H].</p>
<p>Open-ended with a 0.025 m wall: r = 0.95; unplugged 353.429 &times; (1 - 0.9025) + 2,221.441 &times; 0.95 = 2,144.829 kN, which exceeds the plugged 353.429 kN, so the tip is {esc(wl['tip_condition'])} and Q = {wl['total_capacity_kn']:.3f} kN [H].</p>
<table><thead><tr><th>Layer</th><th>Thickness [m]</th><th>S<sub>u</sub> [kPa]</th><th>&sigma;'<sub>v</sub> [kPa]</th><th>&psi; [-]</th><th>&alpha; [-]</th><th>f [kPa]</th><th>Shaft [kN]</th></tr></thead><tbody>{layer_rows}</tbody></table>
<p class="caption">Table 4. Shaft friction by layer from the public API (D = 1.0 m).</p>
<p>Three layers: shaft {m['skin_friction_kn']:.3f} kN, the sum of Table 4; tip 9 &times; 100 &times; &pi; / 4 = {m['end_bearing_kn']:.3f} kN from the last layer; Q = {m['total_capacity_kn']:.3f} kN [H].</p>
<h3>Mixed clay and sand profile (revision B)</h3>
<p>Clay: &psi; = 30 / 40 = 0.75; &alpha; = 0.5 &times; 0.75<sup>-0.5</sup> = 0.57735; f = 17.321 kPa. Medium dense sand: f = 0.37 &times; 120 = 44.400 kPa, below 81 kPa. Dense sand: 0.46 &times; 280 = 128.800 kPa exceeds 96 kPa, so f = 96 kPa [H].</p>
<table><thead><tr><th>Layer</th><th>Type</th><th>Thickness [m]</th><th>&sigma;'<sub>v</sub> [kPa]</th><th>&alpha; or &beta; [-]</th><th>f [kPa]</th><th>Limit governs</th><th>Shaft [kN]</th></tr></thead><tbody>{mixed_rows}</tbody></table>
<p class="caption">Table 4a. Shaft friction by layer of the mixed profile (D = 1.0 m).</p>
<p>Tip in dense sand: 40 &times; 280 = 11,200 kPa exceeds 10,000 kPa, so q = 10,000 kPa and the plugged tip is 10,000 &times; &pi; / 4 = {mc['end_bearing_kn']:.3f} kN. With the 0.025 m wall, r = 0.95 and the unplugged tip is 7,853.982 &times; 0.0975 + {mx['skin_friction_kn']:,.3f} &times; 0.95 = {mx['end_bearing_kn']:,.3f} kN, less than plugged, so the tip is {esc(mx['tip_condition'])} and Q = {mx['total_capacity_kn']:,.3f} kN [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/geotechnical/test_pile_capacity_inputs_7103.py</code> asserts the single-layer capacity by hand, the equality of the one-layer multilayer call and the F1 and F2 refusals; the existing <code>tests/geotechnical/test_pile_capacity_composite.py</code> covers the API further. <code>tests/geotechnical/test_piles_inputs_7103.py</code> asserts the mixed-profile capacity by hand and the F7 refusals. <code>tests/reporting/test_geotechnical_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on synthetic inputs; no load test, site data or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>&psi; = S<sub>u</sub>/&sigma;'<sub>v</sub> [-]</th><th>&alpha; [-]</th><th>f [kPa]</th><th>Shaft [kN]</th><th>Q [kN]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Single-layer capacity of the 1.0 m, 20 m pile against &psi; at &sigma;'<sub>v</sub> 100 kPa.</p>
<table><thead><tr><th>&sigma;'<sub>v</sub> [kPa]</th><th>f [kPa]</th><th>f<sub>lim</sub> governs</th><th>q [kPa]</th><th>q<sub>lim</sub> governs</th></tr></thead><tbody>{sand_rows}</tbody></table>
<p class="caption">Table 6. Unit shaft friction and end bearing in dense sand against &sigma;'<sub>v</sub>.</p>
<p>In dense sand the friction limit governs above &sigma;'<sub>v</sub> = 96 / 0.46 = 208.7 kPa and the bearing limit above 10,000 / 40 = 250 kPa (at 250 kPa the two are equal and the limit is not flagged). Below these stresses the unit values rise in proportion to &sigma;'<sub>v</sub>; above them, deeper embedment adds shaft at a constant unit friction and no tip.</p>
<p>At &psi; 0.25 the relation gives &alpha; = 1.0, the cap. The two branches meet at &psi; = 1 with &alpha; = 0.5, so the unit friction is continuous. Above &psi; = 1 the unit friction still rises with S<sub>u</sub>, but more slowly: a fourfold rise in S<sub>u</sub> from 100 to 400 kPa raises f by a factor of 2.83. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>alpha_method_capacity(-1.0, 20, 50, 100, tip_condition="closed")</code> returned -1,868.012 kN. Now: <code>{esc(w['f1_negative_diameter'])}</code> [S, T].</li>
<li><b>F2, fixed.</b> <code>alpha_method_capacity_multilayer</code> with layers (20, 50, 100) and (-10, 80, 200) returned 800.010 kN. Now: <code>{esc(w['f2_negative_layer'])}</code> [S, T].</li>
<li><b>F3, open.</b> A layer tuple of the wrong length raises Python's unpacking error (<code>too many values to unpack</code>) without naming the layer [S].</li>
<li><b>F4, open.</b> The single-layer form applies one &psi; to the whole length; for clay whose S<sub>u</sub> and &sigma;'<sub>v</sub> rise with depth it is a uniform-soil idealization, and the caller should use the multilayer form [S].</li>
<li><b>F5, open.</b> The result reports &alpha; and f of the tip layer only; the per-layer values are not returned [S].</li>
<li><b>F6, open.</b> The API RP 2GEO clause numbers are stated as the module docstrings give them; they are not checked against a publisher copy here [S].</li>
<li><b>F7, fixed.</b> <code>tip_resistance(100, -1.0, 50, tip_condition="closed")</code> returned +78.540 kN; with q = -100 kPa it returned -78.540 kN; a NaN shaft friction returned the plugged value. Now: <code>{esc(pl['f7_negative_diameter'])}</code>; <code>{esc(pl['f7_negative_bearing'])}</code>; <code>{esc(pl['f7_nan_shaft'])}</code> [S, T].</li>
<li><b>F8, open.</b> <code>axial_capacity</code> reads layer keys directly: a clay layer without <code>su_kpa</code> raises a bare <code>KeyError: 'su_kpa'</code> that does not name the layer [S].</li>
<li><b>F9, open.</b> The Table 1 sand values are for open-ended pipe piles driven unplugged in siliceous soil; the module applies them to closed-ended piles too and does not apply the higher &beta; the clause permits for full-displacement piles [S].</li>
<li><b>F10, open.</b> The sand Table 1 values are as <code>piles.SAND_TABLE_1</code> records them, with the edition evidence named in its docstring; they are not re-checked against a publisher copy here [S].</li>
<li>NOT_EVALUATED: <code>pile_resistance</code> (rigid-pile lateral and axial components), tension capacity, set-up and cyclic degradation, factors of safety, lateral response loose sand and silt (Table 1 gives no values; CPT-based methods are not covered) and every module outside <code>pile_capacity</code> and <code>piles</code>.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3, F5 and F8 are small API changes with a test each and are recommended as follow-up issues. The other modules of the package should each receive a report revision, starting with <code>pile_resistance</code> and <code>cpt</code>. A pile design should use site S<sub>u</sub> and &sigma;'<sub>v</sub> profiles and the factors of the governing code, not these synthetic values.</p>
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


README = f"""# Geotechnical module report: axial pile capacity in clay and sand

The [module report](index.html) reviews `pile_capacity` and `piles` in
`{PACKAGE}`. It works a single-layer and a three-layer clay pile and a clay
over sand profile by hand, and sweeps Su/sigma_v' in clay and sigma_v' in dense
sand. It records three fixed defects (a negative diameter and a negative layer
thickness were accepted, and `tip_resistance` accepted a negative diameter or
bearing and a NaN shaft friction) and seven open findings. The other
geotechnical modules are not covered yet.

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
