# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the production_engineering module report (#7109)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/production_engineering"
MODULE = f"{PACKAGE}/ipr_models.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the inflow performance models: code review, "
        "hand-calculated linear, Vogel, Fetkovich and composite worked examples "
        "and an IPR curve sweep. flowing_pressure now refuses a non-finite rate "
        "(a NaN rate had returned Pwf = Pr for Vogel and 0 psi for Fetkovich). "
        "CompositeIpr now refuses a reservoir pressure below bubble point; it "
        "had given 455.6 bopd at zero drawdown for Pr 2000, Pb 2500, PI 1."
    ),
}]
SOURCES = [
    f"{PACKAGE}/__init__.py", MODULE,
    "scripts/reports/build_production_engineering_module_report.py",
    "tests/reporting/test_production_engineering_module_report.py",
    "tests/production_engineering/test_review_findings_7109.py",
    "tests/production_engineering/test_ipr_models.py",
    "tests/production_engineering/test_ipr_validation.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
_PAIR = "flow_rate(Pwf [psi]) → q [bopd]; flowing_pressure(q [bopd]) → Pwf [psi]."
INVENTORY = {
    "ReservoirConditions": ("Pr [psi], Pb [psi], PI [bopd/psi].", "Record; no checks on construction (finding F5)."),
    "LinearIpr": ("ReservoirConditions; PI [bopd/psi].", "q = PI (Pr − Pwf). " + _PAIR),
    "VogelIpr": ("ReservoirConditions; qmax [bopd], or a PI, or one stabilized test.",
                 "q = qmax (1 − 0.2 r − 0.8 r²), r = Pwf / Pr. " + _PAIR),
    "FetkovichIpr": ("ReservoirConditions; C [bopd/psi^2n]; n.", "q = C (Pr² − Pwf²)^n. " + _PAIR),
    "CompositeIpr": ("ReservoirConditions with Pr ≥ Pb.",
                     "Linear above Pb, Vogel from q_b below Pb. " + _PAIR),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a field case.
INPUTS = {
    "undersaturated": {"pr_psi": 3000.0, "pb_psi": 2000.0, "pi_bopd_psi": 1.0},
    "saturated": {"pr_psi": 2000.0, "pb_psi": 2000.0, "test_rate_bopd": 800.0, "test_pwf_psi": 1200.0},
    "fetkovich": {"c_bopd_psi2n": 1.0e-3, "n": 0.8},
    "pwf_eval_psi": 1000.0, "vogel_eval_psi": 600.0, "inverse_rate_bopd": 1500.0,
    "vogel_inverse_rate_bopd": 1000.0,
    "sweep_pwf_psi": [0.0, 500.0, 1000.0, 1500.0, 2000.0, 2500.0, 3000.0],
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
    from digitalmodel.production_engineering import (
        CompositeIpr, FetkovichIpr, LinearIpr, ReservoirConditions, VogelIpr)

    i = INPUTS
    u, s, f = i["undersaturated"], i["saturated"], i["fetkovich"]
    res_u = ReservoirConditions(u["pr_psi"], u["pb_psi"], u["pi_bopd_psi"])
    res_s = ReservoirConditions(s["pr_psi"], s["pb_psi"], 0.0)
    linear = LinearIpr(res_u, u["pi_bopd_psi"])
    comp = CompositeIpr(res_u)
    fet = FetkovichIpr(res_u, f["c_bopd_psi2n"], f["n"])
    vog = VogelIpr.from_test_point(res_s, s["test_rate_bopd"], s["test_pwf_psi"])
    p = i["pwf_eval_psi"]
    worked = {
        "linear_q_bopd": linear.flow_rate(p),
        "composite_q_at_pb_bopd": comp.flow_rate(u["pb_psi"]),
        "composite_q_bopd": comp.flow_rate(p),
        "composite_aof_bopd": comp.flow_rate(0.0),
        "composite_pwf_at_rate_psi": comp.flowing_pressure(i["inverse_rate_bopd"]),
        "fetkovich_q_bopd": fet.flow_rate(p),
        "fetkovich_pwf_round_trip_psi": fet.flowing_pressure(fet.flow_rate(p)),
        "vogel_qmax_bopd": vog.qmax_bopd,
        "vogel_q_bopd": vog.flow_rate(i["vogel_eval_psi"]),
        "vogel_pwf_at_rate_psi": vog.flowing_pressure(i["vogel_inverse_rate_bopd"]),
    }
    sweep = [{"pwf_psi": x, "linear_bopd": linear.flow_rate(x),
              "composite_bopd": comp.flow_rate(x), "fetkovich_bopd": fet.flow_rate(x)}
             for x in i["sweep_pwf_psi"]]
    return {"inputs": i, "worked": worked, "sweep": sweep}


def inventory_rows():
    """Bind the inventory to the public classes of the IPR module."""
    tree = ast.parse((ROOT / MODULE).read_text(encoding="utf-8"))
    names = [n.name for n in tree.body if isinstance(n, ast.ClassDef) and not n.name.startswith("_")]
    init = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    exported = set()
    for node in init.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            exported = {e.value for e in node.value.elts}
    if set(names) != set(INVENTORY) or not set(names) <= exported:
        raise ValueError("IPR inventory has drifted from ipr_models.py or __all__")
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
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    sweep_rows = "".join(
        f"<tr><td>{r['pwf_psi']:.0f}</td><td>{r['linear_bopd']:.1f}</td><td>{r['composite_bopd']:.1f}</td>"
        f"<td>{r['fetkovich_bopd']:.1f}</td></tr>" for r in data["sweep"])

    def xy(q, p):
        return 70 + 560 * q / 3200.0, 170 - 140 * p / 3000.0
    lines = ""
    for key, dash in (("linear_bopd", "6 4"), ("composite_bopd", ""), ("fetkovich_bopd", "2 3")):
        pts = " ".join(f"{xy(r[key], r['pwf_psi'])[0]:.1f},{xy(r[key], r['pwf_psi'])[1]:.1f}" for r in data["sweep"])
        lines += (f'<polyline points="{pts}" fill="none" stroke="var(--brand)" stroke-width="2"'
                  + (f' stroke-dasharray="{dash}"' if dash else "") + "/>")
    figure = (f'<svg viewBox="0 0 720 215" role="img" aria-label="IPR curves, Pwf against rate">'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>{lines}'
              f'<text x="60" y="190">0</text><text x="590" y="190">3200 bopd</text>'
              f'<text x="280" y="208">liquid rate q [bopd]</text>'
              f'<text x="5" y="34">3000 psi</text><text x="20" y="174">0</text>'
              f'<text x="420" y="60">dashed: linear; solid: composite; dotted: Fetkovich</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Production engineering module report: inflow performance</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Production engineering module report: inflow performance</h1>
<p>Linear, Vogel, Fetkovich and composite inflow performance relationships; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic undersaturated oil well (Pr 3000 psi, Pb 2000 psi, PI 1.0 bopd/psi), the composite model gives {w['composite_q_at_pb_bopd']:.1f} bopd at the bubble point, {w['composite_q_bopd']:.3f} bopd at Pwf 1000 psi and an absolute open flow of {w['composite_aof_bopd']:.3f} bopd [H, S]. The linear model gives {w['linear_q_bopd']:.1f} bopd at 1000 psi. For a saturated well (Pr = Pb = 2000 psi) calibrated on 800 bopd at 1200 psi, Vogel gives qmax = {w['vogel_qmax_bopd']:.3f} bopd. Fetkovich with C = 1e-3 bopd/psi^1.6 and n = 0.8 gives {w['fetkovich_q_bopd']:.3f} bopd at 1000 psi. Each forward value equals the hand arithmetic in section 5 to a relative tolerance of 1e-12; the closed-form inverses match to 1e-9 and the composite inverse to its solver tolerance of 0.1 psi [T]. The comparator is hand arithmetic on the models' own equations. It is a representation check, not a field or cross-simulator validation.</p>
<p>The code review found two defects, now fixed. <code>flowing_pressure</code> turned a non-finite rate into a pressure: a NaN rate gave Pwf = Pr (shut in) for Vogel and 0 psi for Fetkovich; +∞ gave 0 psi and −∞ gave Pr for the composite model. With Pr below Pb, <code>CompositeIpr</code> produced 455.6 bopd at zero drawdown (Pr 2000, Pb 2500, PI 1). Both now raise ValueError. Five findings stay open (section 8).</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> scores production tests, models inflow and outflow and finds the nodal operating point [S]. This report covers its inflow core, <code>ipr_models.py</code>, which the nodal solver and the reconciliation workflow call. Out of scope, for follow-up reports: <code>vlp_correlations</code> and <code>nodal_solver</code>; <code>test_quality_scorer</code>, <code>nonlinearity_flags</code>, <code>gigo_detector</code> and <code>reconciliation_workflow</code>; <code>pi_diagnostics</code>, <code>method_selector</code>, <code>esp_pump_hydraulics</code>, <code>marginal_well_economics</code> and <code>workflow</code>.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a field, well or test record. Pressures share one datum; the module does not distinguish gauge from absolute [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Undersaturated case: Pr; Pb; PI</td><td>3000; 2000; 1.0</td><td>psi; psi; bopd/psi</td><td>[H]</td></tr>
<tr><td>Saturated case: Pr = Pb</td><td>2000</td><td>psi</td><td>[H]</td></tr>
<tr><td>Saturated case: stabilized test</td><td>800 at 1200</td><td>bopd at psi</td><td>[H]</td></tr>
<tr><td>Fetkovich C; n</td><td>1.0e-3; 0.8</td><td>bopd/psi^1.6; -</td><td>[H]</td></tr>
<tr><td>Vogel coefficients</td><td>0.2; 0.8</td><td>-</td><td>[V] Vogel (1968), Eq. (1), p. 88, as cited by the module [S]</td></tr>
<tr><td>Composite join, qmax − q_b = PI Pb / 1.8</td><td>1.8</td><td>-</td><td>[H] from dq/dPwf of the Vogel form at Pwf = Pb, set equal to PI; [R] record assumed</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Linear: q = PI (Pr − Pwf). Vogel: q = qmax (1 − 0.2 r − 0.8 r²) with r = Pwf / Pr; from one test, qmax = q<sub>t</sub> / ((1 − r<sub>t</sub>)(1 + 0.8 r<sub>t</sub>)). Fetkovich: q = C (Pr² − Pwf²)^n. Composite: above Pb, q = PI (Pr − Pwf); below Pb, q = q<sub>b</sub> + (qmax − q<sub>b</sub>)(1 − 0.2 s − 0.8 s²) with s = Pwf / Pb, q<sub>b</sub> = PI (Pr − Pb) and qmax − q<sub>b</sub> = PI Pb / 1.8. The last relation follows from dq/dPwf at Pwf = Pb: (qmax − q<sub>b</sub>)(0.2 + 1.6) / Pb = PI [H]. Inverses: linear and Fetkovich in closed form, Vogel by the quadratic formula, composite by Brent's method with a 0.1 psi tolerance [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public classes of <code>ipr_models.py</code>, all exported by the package <code>__all__</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Linear at 1000 psi: 1.0 × (3000 − 1000) = 2000.0 bopd. Composite: q<sub>b</sub> = 1.0 × (3000 − 2000) = 1000.0 bopd; qmax = 1000 + 2000 / 1.8 = 2111.111 bopd. At 1000 psi, s = 0.5, Vogel factor 1 − 0.1 − 0.2 = 0.7, q = 1000 + 1111.111 × 0.7 = 1777.778 bopd. Inverse at 1500 bopd: factor = 500 / 1111.111 = 0.45, so 0.8 s² + 0.2 s − 0.55 = 0, s = (−0.2 + √1.80) / 1.6 = 0.713525, Pwf = 1427.051 psi; the API returns {w['composite_pwf_at_rate_psi']:.3f} psi, within its 0.1 psi tolerance [H, S].</p>
<p>Vogel from the test: r<sub>t</sub> = 1200 / 2000 = 0.6, factor (0.4)(1.48) = 0.592, qmax = 800 / 0.592 = 1351.351 bopd. At 600 psi, r = 0.3, factor 1 − 0.06 − 0.072 = 0.868, q = 1172.973 bopd. Inverse at 1000 bopd: 0.8 r² + 0.2 r − 0.26 = 0, r = (−0.2 + √0.872) / 1.6 = 0.458631, Pwf = 917.262 psi [H].</p>
<p>Fetkovich at 1000 psi: Pr² − Pwf² = 9.0e6 − 1.0e6 = 8.0e6 psi², q = 1e-3 × (8.0e6)^0.8 = 333.021 bopd; the inverse returns {w['fetkovich_pwf_round_trip_psi']:.6f} psi [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_production_engineering_module_report.py</code> repeats the arithmetic of section 5 on the committed <a href="results.json">results.json</a>, checks every sweep row against the closed forms, rebuilds the report byte for byte and checks the manifest digests. <code>tests/production_engineering/test_review_findings_7109.py</code> holds the tests for F1 and F2; they failed on the unfixed code (13 failed, 5 passed). The existing <code>test_ipr_validation.py</code> checks the Vogel calibration against the stabilized-test example cited in the module docstring [T]. No field-data or cross-simulator comparison is made here.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Pwf [psi]</th><th>Linear [bopd]</th><th>Composite [bopd]</th><th>Fetkovich [bopd]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 4. IPR sweep for the undersaturated case (Pr 3000 psi, Pb 2000 psi, PI 1.0 bopd/psi; Fetkovich C 1e-3, n 0.8).</p>
<figure>{figure}<figcaption>Figure 1. IPR curves from the public API for the inputs of Table 4. The composite curve follows the linear one down to Pb = 2000 psi and bends below it [H, S].</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>flowing_pressure</code> clamped a non-finite rate into a pressure. NaN gave Pwf = Pr for Vogel, because <code>min(pr, nan)</code> returns <code>pr</code>, and 0 psi for Fetkovich, because <code>max(0.0, nan)</code> returns 0.0. For the composite model +∞ gave 0 psi and −∞ gave Pr. All four models now raise ValueError, as <code>flow_rate</code> already did for a non-finite Pwf (issue 5983) [S, T].</li>
<li><b>F2, fixed.</b> <code>CompositeIpr</code> normalises its Vogel branch by Pb. With Pr below Pb it gave flow at zero drawdown: Pr 2000, Pb 2500, PI 1 gave (2500 / 1.8)(1 − 0.16 − 0.512) = 455.6 bopd at Pwf = Pr. It now raises ValueError and names <code>VogelIpr</code> for a saturated reservoir. Pr = Pb remains valid and is the pure Vogel case [S, T].</li>
<li><b>F3, open.</b> <code>LinearIpr.flowing_pressure</code> returns a negative pressure for a rate above PI × Pr (3500 bopd gives −500 psi), while Vogel and composite return 0 psi for a rate above qmax. Neither states that the rate is not deliverable. The nodal solver brackets on these values, so a change needs a decision on the solver's behaviour.</li>
<li><b>F4, open.</b> Fetkovich does not check C or n. A negative C gives a negative rate; n outside 0.5 to 1.0 is accepted, and the module docstring states the reported test range 0.568 to 1.000 is not a validity range [S].</li>
<li><b>F5, open.</b> <code>ReservoirConditions</code>, <code>LinearIpr</code> and <code>VogelIpr(qmax)</code> accept zero, negative or non-finite pressures, PI and qmax on construction. <code>VogelIpr.from_test_point</code> is the only path that checks its inputs.</li>
<li><b>F6, open.</b> The composite attribution (Brown 1984, Neely 1976) is not checked, as the module says [S]. The repository source check records the join qmax = q<sub>b</sub> + J Pb / 1.8 as assumed, with one public lecture source after a ratio correction [R]; section 4 derives it from continuity of slope.</li>
<li><b>F7, open.</b> The composite inverse uses a 0.1 psi tolerance; the round trip at 1500 bopd differs from the closed form by 0.025 psi.</li>
<li>NOT_EVALUATED: skin, non-Darcy flow, gas wells, water cut effects on inflow, transient inflow, future IPR prediction and any field validation.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F5 need a decision on refusing rates above the open flow and invalid reservoir records; the nodal solver tests should move with that change. F6 should be closed by a source record checked against the cited texts. Follow-up reports are recommended for the outflow and nodal solver, the test-quality chain and the diagnostics and economics modules listed in section 2.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[V] Vogel, J.V. (1968), Inflow performance relationships for solution-gas drive wells, JPT 20(1), 83-92, <a href="https://doi.org/10.2118/1476-PA">doi:10.2118/1476-PA</a>, Eq. (1), p. 88, as cited in the module docstring; the paper was not re-opened for this report.</li>
<li>[R] <a href="../../../standards/code-provision-source-check-process-thermal-corrosion-economics.yaml">Code provision source check</a>, records <code>prod.ipr.vogel_coefficients</code> (confirmed) and <code>prod.ipr.composite_join</code> (assumed).</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Production engineering module report: inflow performance

The [module report](index.html) reviews the inflow performance models in
`src/digitalmodel/production_engineering/ipr_models.py`, works linear, Vogel,
Fetkovich and composite cases by hand and sweeps the IPR curve. It records two
fixed defects (non-finite rates turned into pressures; composite flow at zero
drawdown below bubble point) and five open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_production_engineering_module_report.py --output-dir docs/reports/modules/production_engineering
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_production_engineering_module_report.py` checks the hand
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
