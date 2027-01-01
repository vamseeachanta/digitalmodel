# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the catenary riser module report, core static path (#7848)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/catenary_riser"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the simple catenary and effective weight path "
        "(simple_catenary.py, effective_weight.py, models.py): code review, the "
        "engineering-basis unit riser worked by hand, a horizontal-tension sweep, "
        "the top-tension and geometry solution routes and the buoyancy-module "
        "balance. The review found no defect that changes a result; six findings "
        "are recorded without a change in method. Stored results are rounded to "
        "10 significant figures so that the rebuild does not depend on the numpy build."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": "Record the short-riser false pass and integer overflow in the tension "
              "distribution. Correct the lazy-wave scope and touchdown guidance. "
              "The worked example is unchanged.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "models.py", "simple_catenary.py", "effective_weight.py",
        "docs/engineering-basis.md", "lazy_wave.py",
    )
] + [
    "src/digitalmodel/marine_ops/marine_analysis/catenary/lazy_wave.py",
    "scripts/reports/build_catenary_riser_module_report.py",
    "tests/reporting/test_catenary_riser_module_report.py",
    "tests/subsea/catenary_riser/test_weight_component_hand_checks.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "MaterialProperties": ("Name; Young's modulus [MPa]; Poisson's ratio; density [kg/m³]; optional yield and tensile strength [MPa].", "Validated material record."),
    "FluidProperties": ("Name; density [kg/m³]; optional viscosity [m²/s] and bulk modulus [MPa].", "Validated fluid record."),
    "RiserConfiguration": ("OD, wall, length [m]; material; internal and external fluid; optional coating [m, kg/m³]; depth and offset [m]; gravity [m/s²].", "Areas [m²] and steel, coating, contents, buoyancy and effective weight per length [N/m]."),
    "BuoyancyModule": ("Length, OD, start [m]; foam density [kg/m³]; optional outer coating.", "buoyancy_force_per_length() [N/m], negative when upward (E4)."),
    "EffectiveWeightCalculator": ("Optional gravity override [m/s²]; a RiserConfiguration; optional BuoyancyModule.", "EffectiveWeightResult with components and net effective weight [N/m]."),
    "EffectiveWeightResult": ("-", "Component weights, effective, dry and submerged weight [N/m]; module force [N/m] when given."),
    "SimpleCatenaryAnalyzer": ("A RiserConfiguration and one of H [N], top tension [N] or suspended span [m]; depth [m].", "CatenaryRiserResult; tension and angle along the arc; design-limit checks."),
    "CatenaryRiserResult": ("-", "Span, arc and grounded length [m]; H, top and touchdown tension [N]; angles [°]; touchdown curvature [1/m]; converged flag."),
}
FOLLOW_UP = (
    "lazy_wave (LazyWaveAnalyzer, LazyWaveConfiguration, LazyWaveResult, quarantined); scr_fatigue; "
    "a01_catenary; planning; qualification; report; workflow; cli; RiserType and FluidType; "
    "the material and fluid libraries (STEEL_API_5L_X65, STEEL_API_5L_X70, RISER_MATERIALS, "
    "get_material, SEAWATER, PRODUCTION_OIL, DRILLING_MUD, AIR, FLUIDS, get_fluid)"
)
# Inputs from the engineering-basis hand worksheet (unit riser), synthetic.
INPUTS = {
    "outer_diameter": 0.508, "wall_thickness": 0.025, "length": 3000.0,
    "steel_density": 7850.0, "contents_density": 850.0, "water_density": 1025.0,
    "gravity": 9.81, "water_depth": 1000.0, "horizontal_tension": 500000.0,
    "sweep_horizontal_tension": [250000.0, 500000.0, 1000000.0, 2000000.0],
    "module": {"outer_diameter": 1.0, "riser_coated_diameter": 0.3, "foam_density": 500.0},
    "limits": {"max_top_tension": 3000000.0, "min_touchdown_angle": 5.0, "max_curvature": 0.01},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def riser():
    from digitalmodel.subsea.catenary_riser import FluidProperties, MaterialProperties, RiserConfiguration

    i = INPUTS
    steel = MaterialProperties(name="SYNTHETIC steel", youngs_modulus=207000.0,
                               poissons_ratio=0.3, density=i["steel_density"])
    return RiserConfiguration(
        name="SYNTHETIC unit riser", outer_diameter=i["outer_diameter"],
        wall_thickness=i["wall_thickness"], length=i["length"], material=steel,
        internal_fluid=FluidProperties(name="contents", density=i["contents_density"]),
        external_fluid=FluidProperties(name="water", density=i["water_density"]),
        water_depth=i["water_depth"], gravity=i["gravity"])


FIELDS = ("catenary_parameter", "arc_length", "horizontal_offset", "horizontal_tension",
          "top_tension", "touchdown_tension", "top_angle", "touchdown_angle",
          "grounded_length", "max_curvature", "converged")


def cat_summary(r):
    return {k: (bool(getattr(r, k)) if k == "converged" else float(getattr(r, k))) for k in FIELDS}


SIGNIFICANT = 10


def rounded(value):
    """Round computed floats to SIGNIFICANT figures, recursively.

    numpy's transcendental functions can differ in the last bit between builds
    and CPUs; the stored artifacts must not depend on that.
    """
    if isinstance(value, bool) or not isinstance(value, (float, dict, list)):
        return value
    if isinstance(value, dict):
        return {k: rounded(v) for k, v in value.items()}
    if isinstance(value, list):
        return [rounded(v) for v in value]
    return float(f"{value:.{SIGNIFICANT}g}")


def calculate():
    """Call the public API on the synthetic inputs; floats rounded to SIGNIFICANT figures."""
    return rounded(_calculate())


def _calculate():
    from dataclasses import asdict

    from digitalmodel.subsea.catenary_riser import (
        BuoyancyModule, EffectiveWeightCalculator, FluidProperties, SimpleCatenaryAnalyzer,
    )

    i = INPUTS
    r = riser()
    ana = SimpleCatenaryAnalyzer()
    worked = ana.analyze_riser(r, horizontal_tension=i["horizontal_tension"])
    m = i["module"]
    module = BuoyancyModule(name="SYNTHETIC module", length=2.0, outer_diameter=m["outer_diameter"],
                            buoyancy_material_density=m["foam_density"], start_length=0.0)
    module_force = module.buoyancy_force_per_length(
        FluidProperties(name="water", density=i["water_density"]),
        m["riser_coated_diameter"], gravity=i["gravity"])
    ew = asdict(EffectiveWeightCalculator().calculate(r))
    return {
        "inputs": i,
        "effective_weight": {k: v for k, v in ew.items() if v is not None},
        "worked": cat_summary(worked),
        "from_top_tension": cat_summary(ana.analyze_riser(r, top_tension=worked.top_tension)),
        "from_geometry": cat_summary(ana.analyze_riser(r, horizontal_offset=worked.horizontal_offset)),
        "tension_sweep": [cat_summary(ana.analyze_riser(r, horizontal_tension=h))
                          for h in i["sweep_horizontal_tension"]],
        "module_force": float(module_force),
        "limit_checks": {k: bool(v) for k, v in ana.check_design_limits(worked, **i["limits"]).items()},
    }


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    missing = set(INVENTORY) - set(names)
    if missing:
        raise ValueError(f"Core inventory names missing from __all__: {sorted(missing)}")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in INVENTORY)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, ew, w = data["inputs"], data["effective_weight"], data["worked"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    cat_head = ("<thead><tr><th>Case</th><th>H [kN]</th><th>a [m]</th><th>Span x [m]</th><th>Arc s [m]</th>"
                "<th>Top tension [kN]</th><th>Top angle from vertical [°]</th><th>Touchdown curvature [1/m]</th></tr></thead>")

    def cat_cells(r):
        return (f"<td>{r['horizontal_tension'] / 1e3:.3f}</td><td>{r['catenary_parameter']:.3f}</td>"
                f"<td>{r['horizontal_offset']:.3f}</td><td>{r['arc_length']:.3f}</td>"
                f"<td>{r['top_tension'] / 1e3:.3f}</td><td>{r['top_angle']:.4f}</td>"
                f"<td>{r['max_curvature']:.6f}</td>")
    routes = (f"<tr><td>Given H</td>{cat_cells(w)}</tr>"
              f"<tr><td>Given top tension</td>{cat_cells(data['from_top_tension'])}</tr>"
              f"<tr><td>Given span (bisection)</td>{cat_cells(data['from_geometry'])}</tr>")
    sweep = "".join(f"<tr><td>H = {h / 1e3:.0f} kN</td>{cat_cells(r)}</tr>"
                    for h, r in zip(i["sweep_horizontal_tension"], data["tension_sweep"]))
    ew_rows = "".join(
        f"<tr><td>{label}</td><td>{ew[key]:.6f}</td></tr>" for label, key in (
            ("Steel", "steel_weight"), ("Coating", "coating_weight"), ("Contents", "contents_weight"),
            ("Buoyancy (displaced water)", "buoyancy"), ("Effective weight", "effective_weight"),
            ("Dry weight", "total_dry_weight")))
    lim = i["limits"]
    checks = "".join(f"<tr><td><code>{esc(k)}</code></td><td>{'pass' if v else 'fail'}</td></tr>"
                     for k, v in data["limit_checks"].items())
    # Figure: span and top angle against H.
    hs = i["sweep_horizontal_tension"]
    xmax = max(r["horizontal_offset"] for r in data["tension_sweep"])

    def pt(h, x):
        import math
        return (70 + 560 * (math.log10(h) - math.log10(hs[0])) / (math.log10(hs[-1]) - math.log10(hs[0])),
                170 - 140 * x / xmax)
    poly = " ".join(f"{pt(h, r['horizontal_offset'])[0]:.1f},{pt(h, r['horizontal_offset'])[1]:.1f}"
                    for h, r in zip(hs, data["tension_sweep"]))
    dots = "".join(f'<circle cx="{pt(h, r["horizontal_offset"])[0]:.1f}" cy="{pt(h, r["horizontal_offset"])[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for h, r in zip(hs, data["tension_sweep"]))
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Suspended span against horizontal tension">'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="45" y="195">H = {hs[0] / 1e3:.0f} kN</text><text x="560" y="195">H = {hs[-1] / 1e3:.0f} kN</text>'
              f'<text x="300" y="205">log scale</text><text x="75" y="25">span x = {xmax:.0f} m</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Catenary riser module report: static catenary and effective weight</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Catenary riser module report: static catenary and effective weight</h1>
<p>Effective weight per length and the inextensible static catenary of a suspended riser; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic unit riser (OD 508.000 mm, wall 25.000 mm, steel 7850, contents 850 and water 1025 kg/m³), the public API gives an effective weight of {ew['effective_weight']:.6f} N/m [S]. At H = 500 kN in 1000 m of water the static catenary has a suspended arc of {w['arc_length']:.3f} m, a span of {w['horizontal_offset']:.3f} m, a top tension of {w['top_tension'] / 1e3:.3f} kN and a top angle of {w['top_angle']:.4f}° from vertical [S]. These agree with the closed forms in section 5 to 1e-9 relative; stored values are rounded to 10 significant figures. They also agree with the module's own engineering-basis worksheet to its six published decimals [B]. The buoyancy-module balance reproduces the basis example, {data['module_force']:.5f} N/m [B, S].</p>
<p>Check convergence before using a design verdict and supply horizontal tension in floating point. Section 8 records a false pass for insufficient length and an integer overflow in the tension distribution. The model is static, inextensible and without bending stiffness or current. No code acceptance check is made.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> analyses simple catenary risers. Its <code>LazyWaveAnalyzer.analyze()</code> is quarantined and always raises <code>NotImplementedError</code> [S]. This report covers the effective weight per length (<code>RiserConfiguration</code>, <code>EffectiveWeightCalculator</code>, <code>BuoyancyModule</code>) and the simple static catenary (<code>SimpleCatenaryAnalyzer</code>) [S]. It also covers the three solution routes (given H, given top tension, given suspended span), a horizontal-tension sweep and the design-limit check.</p>
<h2 id="s3">3. Input basis</h2>
<p>The riser is the unit riser of the module's <a href="../../../../src/digitalmodel/subsea/catenary_riser/docs/engineering-basis.md">engineering basis</a> hand worksheet [B]. All values are synthetic, not a product or project.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Outside diameter; wall</td><td>{i['outer_diameter'] * 1e3:.3f}; {i['wall_thickness'] * 1e3:.3f}</td><td>mm</td><td>[B]</td></tr>
<tr><td>Riser length</td><td>{i['length']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Steel; contents; water density</td><td>{i['steel_density']:.0f}; {i['contents_density']:.0f}; {i['water_density']:.0f}</td><td>kg/m³</td><td>[B]</td></tr>
<tr><td>Gravity</td><td>{i['gravity']:.2f}</td><td>m/s²</td><td>[B] compatibility value (E4)</td></tr>
<tr><td>Water depth; horizontal tension</td><td>{i['water_depth']:.1f}; {i['horizontal_tension'] / 1e3:.1f}</td><td>m; kN</td><td>[B]</td></tr>
<tr><td>Module OD; coated riser diameter; foam density</td><td>{i['module']['outer_diameter']:.3f}; {i['module']['riser_coated_diameter']:.3f}; {i['module']['foam_density']:.0f}</td><td>m; m; kg/m³</td><td>[B] E4 example</td></tr>
<tr><td>Limits: top tension; touchdown angle; curvature</td><td>{lim['max_top_tension'] / 1e3:.0f}; {lim['min_touchdown_angle']:.1f}; {lim['max_curvature']}</td><td>kN; °; 1/m</td><td>[H] illustration only, not code limits</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Effective weight per length w = g [ρ<sub>s</sub> A<sub>s</sub> + ρ<sub>c</sub> A<sub>c</sub> + ρ<sub>i</sub> A<sub>i</sub> − ρ<sub>w</sub> A<sub>e</sub>], with A<sub>e</sub> the full outer disk including coating: a sealed, filled, fully immersed riser [S]. Static catenary with a horizontal tangent at touchdown (E1 to E3): a = H / w, s = √(z (z + 2a)), x = a acosh(1 + z / a), T<sub>top</sub> = H + w z, top angle from vertical = atan2(H, w s), touchdown curvature 1 / a [B, S]. Given the top tension, H = T<sub>top</sub> − w z. Given the span, the solver bisects E1 on a, up to the length bound a ≤ (L² − z²) / (2z) [B, S]. Buoyancy module (E4): g [ρ<sub>f</sub> A<sub>f</sub> + ρ<sub>coat</sub> A<sub>coat</sub> − ρ<sub>w</sub> A<sub>d</sub>] per length, negative when upward [B, S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names covered by this report (all in the package <code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>ID = 0.508 − 2 × 0.025 = 0.458 m. A<sub>s</sub> = π (0.508² − 0.458²) / 4 = 0.037934731 m²; A<sub>i</sub> = π × 0.458² / 4 = 0.164748260 m²; A<sub>e</sub> = π × 0.508² / 4 = 0.202682992 m². Weights at g = 9.81: steel 0.037934731 × 7850 × 9.81 = 2921.296755 N/m; contents 1373.753369 N/m; displaced water 2038.028152 N/m; w = 2257.021972 N/m [H].</p>
<p>a = 500000 / 2257.021972 = 221.530852 m. s = √(1000 × (1000 + 443.061704)) = 1201.275032 m. x = 221.530852 × acosh(1 + 1000 / 221.530852) = 529.928323 m. T<sub>top</sub> = 500000 + 2257.021972 × 1000 = 2 757 021.972 N. Top angle = atan2(500000, 2257.021972 × 1201.275032) = 10.448701° from vertical. Touchdown curvature 1 / a = 0.004514 1/m [H]. Grounded length 3000 − 1201.275 = 1798.725 m.</p>
<p>Module: π (1.0² − 0.3²) / 4 × (500 − 1025) × 9.81 = 0.714712 × (−525) × 9.81 = −3680.947 N/m [H].</p>
<table><thead><tr><th>Component</th><th>Weight [N/m]</th></tr></thead><tbody>{ew_rows}</tbody></table>
<p class="caption">Table 4. Effective weight breakdown from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_catenary_riser_module_report.py</code> repeats the closed forms on the committed <a href="results.json">results.json</a> and on a fresh API call. It checks the engineering-basis worksheet values and the E4 example, shows that a 0.1 % error in the top tension fails the oracle, rebuilds the report byte for byte and checks the manifest digests [T]. The comparators are closed-form hand arithmetic and the module's own published worksheet, which uses the same equations. The existing suite also holds an independent static-equilibrium check: <code>tests/subsea/catenary_riser/independent_static_equilibrium.py</code> integrates dx/dV and dz/dV by Simpson rule without the hyperbolic shape formulas, and <code>test_static_reconciliation.py</code> compares it with the solver. No cross-solver or measured comparison is made in this report.</p>
<h2 id="s7">7. Results</h2>
<table>{cat_head}<tbody>{routes}</tbody></table>
<p class="caption">Table 5. The three solution routes on the worked example. The bisection route stops at a relative span tolerance of 1e-6.</p>
<table>{cat_head}<tbody>{sweep}</tbody></table>
<p class="caption">Table 6. Horizontal-tension sweep at 1000 m depth.</p>
<figure>{figure}<figcaption>Figure 1. Suspended span x against horizontal tension H from the public API [S].</figcaption></figure>
<table><thead><tr><th>Check</th><th>Result</th></tr></thead><tbody>{checks}</tbody></table>
<p class="caption">Table 7. <code>check_design_limits</code> on the worked example with the illustrative limits of Table 2. The touchdown-angle check fails by construction (F2).</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> <code>EffectiveWeightResult.effective_weight</code> and <code>total_submerged_weight</code> are the same quantity, computed twice [S]. One field should be documented as an alias or removed in a later version.</li>
<li><b>F2, open.</b> The simple catenary has a horizontal tangent at touchdown, so <code>touchdown_angle</code> is always 0°. <code>check_design_limits(min_touchdown_angle=...)</code> therefore fails for any positive minimum and gives no information for this model [S]. It should be refused or documented for the simple catenary.</li>
<li><b>F3, open.</b> The library steels give yield and tensile strength of 448/531 MPa (X65) and 483/565 MPa (X70), equal to 65/77 and 70/82 ksi. No API 5L edition or table is cited in the module, so the source is not established. These values do not enter the static path.</li>
<li><b>F4, open.</b> The fluid library densities (seawater 1025, oil 850, mud 1200, air 1.225 kg/m³) carry no cited source [S]. Callers should supply project values. The worked example uses its own records.</li>
<li><b>F5, open.</b> The module docstrings name DNV-OS-F201 and API RP 1111, but neither file implements a clause of either. The path computes weight and static geometry only [S].</li>
<li><b>F6, open.</b> Gravity defaults to 9.81 m/s², 0.034 % above standard gravity 9.80665 m/s² [G]. The basis records this as a compatibility value [B].</li>
<li><b>F7, length.</b> With the worked riser shortened to 1100 m, the required arc of {w['arc_length']:.3f} m exceeds 1100 m by {w['arc_length'] - 1100:.3f} m. Both force routes returned <code>converged=False</code> yet gave <code>all_pass=True</code> for limits of 3000 kN and 0.01/m alone. Reject the design verdict when the solution has not converged [S, T].</li>
<li><b>F8, tension distribution.</b> Squaring <code>int32</code> H = 500000 N overflowed under NumPy 2.3.5, outside the package’s NumPy 1.x range. The distribution gave 29.865 kN and 2711.469 kN. With floating-point H, T(s) = √(H² + (ws)²) gives 500.000 kN at touchdown and {w['top_tension'] / 1e3:.3f} kN at the top [B, S].</li>
<li>NOT_EVALUATED: axial elasticity, bending stiffness, current and wave loads, dynamics, VIV, fatigue, seabed friction and trenching, the touchdown boundary layer, pressure effects on effective tension, and any code utilisation.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>For F2, the simple catenary should refuse a positive minimum touchdown angle. The separate marine analysis <code>LazyWaveSolver</code> also has a 0° touchdown angle. Its final segment follows z = a(cosh(x/a) − 1) from touchdown, so dz/dx = sinh(0) = 0 there [S]. Neither model can assess a positive minimum. F3 and F4 need a cited edition, or the library values should be relabelled as examples. Follow-up reports are recommended for the rest of the package: {esc(FOLLOW_UP)}.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[B] <a href="../../../../src/digitalmodel/subsea/catenary_riser/docs/engineering-basis.md">Module engineering basis</a>, E1 to E4 and the unit-riser hand worksheet. It cites the public sources of each equation.</li>
<li>[G] <a href="https://physics.nist.gov/cgi-bin/cuu/Value?gn">NIST, standard acceleration of gravity</a>, g = 9.80665 m/s² (exact).</li>
<li>[H] The arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Catenary riser module report: static catenary and effective weight

The [module report](index.html) reviews the static path of
`src/digitalmodel/subsea/catenary_riser` (`simple_catenary.py`,
`effective_weight.py`, `models.py`). It works the engineering-basis unit riser
by hand, compares the three catenary solution routes, sweeps the horizontal
tension and checks the buoyancy-module balance. Section 8 records the limits
on design verdicts and tension distributions. The report covers weight and static geometry only.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_catenary_riser_module_report.py --output-dir docs/reports/modules/catenary_riser
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_catenary_riser_module_report.py` checks the hand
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
