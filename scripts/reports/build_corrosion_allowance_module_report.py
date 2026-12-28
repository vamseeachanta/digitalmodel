# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the corrosion allowance module report (#7122)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/corrosion_allowance"
OUT = "docs/reports/modules/corrosion_allowance"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, hand-calculated worked example "
        "(reference-case allowances, ASME B31.4 wall, API 570 remaining life, "
        "API 579 FCA) and a design-life sweep. spread_summary raised KeyError "
        "at a design life of 17.5 years or less, where the NORSOK thick-coating "
        "row holds no minimum, and divided by zero at zero life; a ratio with a "
        "missing term or a zero denominator is now None."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": "Mark the pipeline limit, its clause attribution and its use for riser screening as assumed. Compare the allowance with that limit and report the remaining wall separately.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "allowance.py", "remaining_life.py", "lookup.py", "sources.py",
        "data/corrosion_basis_register.yml",
    )
] + [
    "src/digitalmodel/asset_integrity/inspection_planning.py",
    "scripts/reports/build_corrosion_allowance_module_report.py",
    "tests/reporting/test_corrosion_allowance_module_report.py",
    "tests/corrosion_allowance/test_corrosion_allowance.py",
    "docs/domains/corrosion/README.md",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "REFERENCE_CASE": ("-", "Reference case: OD 323.9 mm, wall 12.700 mm, design life 25 yr."),
    "RULES": ("-", "Map (zone, service) to the code bases held; a missing pair has no rule."),
    "SERVICES": ("-", "pipeline, riser, structure, mooring_chain."),
    "ZONES": ("-", "splash, submerged_cp, submerged_free, internal."),
    "AllowanceBasis": ("Code, rule kind, register key, note, coating.", "Basis record."),
    "AllowanceRow": ("-", "One evaluated row: rate [mm/yr], allowance [mm], what governs, NORSOK maximum flag, clause status, citation."),
    "allowance_from_rate": ("Rate [mm/yr]; design life [yr]; coating credit [yr].", "Allowance [mm] = rate x (life - credit), credit capped at the life."),
    "allowance_table": ("Zone; service; design life [yr]; coating credit [yr].", "AllowanceRow per basis held for the pair."),
    "b314_nominal_wall": ("Pressure-design wall [mm]; allowance [mm].", "Nominal wall t_n = t + A [mm]."),
    "b314_pressure_wall": ("Internal pressure [MPa]; OD [mm]; SMYS [MPa]; weld joint factor [-].", "Pressure-design wall t = P D / (2 F E SMYS) [mm]."),
    "bases_for": ("Zone; service.", "Bases held for the pair; ValueError for an unknown zone or service."),
    "norsok_splash_allowance": ("Design life [yr]; coating thin or thick.", "Allowance [mm] or None, and what governs."),
    "reference_spread": ("Design life [yr]; wall [mm].", "Reference-case rows with the wall left after the allowance for pipe rows [mm]."),
    "spread_summary": ("Reference-case rows.", "Splash minimum and maximum [mm] and ratios; None where a term is not held."),
    "spread_table_markdown": ("Reference-case rows.", "Markdown table."),
    "RemainingLife": ("-", "Rate [mm/yr], inspection plan, remaining life [yr] and clause references."),
    "future_corrosion_allowance": ("Rate [mm/yr]; years.", "FCA [mm] = rate x years."),
    "rate_from_readings": ("Two wall readings [mm]; years between.", "Wall-loss rate [mm/yr]."),
    "remaining_life_api570": ("Two wall readings [mm]; years between; required wall [mm]; maximum interval [yr].", "RemainingLife; ValueError for a wall gain."),
    "CodeValue": ("-", "Register entry: value, document, edition, clause, status."),
    "MissingCodeValue": ("-", "Raised when a calculation needs a null register value."),
    "load_register": ("Optional register path.", "Register entries by key."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product or design.
INPUTS = {
    "design_life_yr": 25.0, "wall_mm": 12.7,
    "b314": {"p_internal_mpa": 10.0, "outer_diameter_mm": 323.9, "smys_mpa": 448.0,
             "weld_joint_factor": 1.0},
    "api570": {"t_previous_mm": 12.7, "t_actual_mm": 11.5, "years_between": 6.0,
               "t_required_mm": 8.0},
    "sweep_life_yr": [0.0, 10.0, 15.0, 17.5, 20.0, 25.0, 30.0, 40.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def row_dict(s):
    r = s.row
    return {
        "zone": r.zone, "service": r.service, "code": r.basis.code, "key": r.basis.key,
        "coating": r.basis.coating, "governs": r.governs, "rate_mm_per_yr": r.rate_mm_per_yr,
        "allowance_mm": r.allowance_mm, "wall_after_mm": s.wall_after_mm,
        "above_norsok_max": r.above_norsok_max, "clause_status": r.clause_status,
    }


def calculate():
    """Call the public API on the synthetic inputs."""
    import digitalmodel.corrosion_allowance as ca

    i = INPUTS
    t = ca.b314_pressure_wall(**i["b314"])
    rows = ca.reference_spread(i["design_life_yr"], i["wall_mm"])
    life = ca.remaining_life_api570(**i["api570"])
    return {
        "inputs": i,
        "worked": {
            "rows": [row_dict(s) for s in rows],
            "summary": ca.spread_summary(rows),
            "b314_pressure_wall_mm": t,
            "b314_nominal_wall_mm": ca.b314_nominal_wall(t, 3.0),
            "api570_rate_mm_per_yr": life.rate_mm_per_yr,
            "api570_remaining_life_yr": life.remaining_life_yr,
            "api570_interval_yr": life.plan.next_inspection_interval_years,
            "api579_fca_mm": ca.future_corrosion_allowance(
                life.rate_mm_per_yr, life.plan.next_inspection_interval_years),
        },
        "life_sweep": [
            {"design_life_yr": y, "summary": ca.spread_summary(ca.reference_spread(y, i["wall_mm"])),
             "rows": [row_dict(s) for s in ca.reference_spread(y, i["wall_mm"]) if s.row.zone == "splash"]}
            for y in i["sweep_life_yr"]
        ],
    }


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    tree = ast.parse((ROOT / PACKAGE / "__init__.py").read_text(encoding="utf-8"))
    names = []
    for node in tree.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names = [e.value for e in node.value.elts]
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from __all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def mm(v, fmt="{:.3f}"):
    return "-" if v is None else fmt.format(v)


def render(data):
    """Render the reference case and life sweep returned by calculate()."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    s = w["summary"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    worked_rows = "".join(
        f"<tr><td>{esc(r['zone'])}</td><td>{esc(r['service'])}</td>"
        f"<td>{esc(r['code'])}{' (' + esc(r['coating']) + ' coating)' if r['coating'] else ''}</td>"
        f"<td>{esc(r['governs'])}</td><td>{mm(r['rate_mm_per_yr'], '{:.2f}')}</td>"
        f"<td>{mm(r['allowance_mm'])}</td><td>{mm(r['wall_after_mm'])}</td>"
        f"<td>{esc(r['clause_status'])}</td></tr>" for r in w["rows"])
    keys = [("riser", "f101.ca.riser_splash_min", ""), ("structure", "norsok.splash.rate", "thin"),
            ("structure", "norsok.splash.rate", "thick"), ("structure", "j101.rate.splash_low", ""),
            ("structure", "j101.rate.splash_high", ""), ("mooring_chain", "norsok.chain.rate_splash", "")]

    def pick(rows, k):
        return next(r["allowance_mm"] for r in rows if (r["service"], r["key"], r["coating"]) == k)
    sweep_rows = "".join(
        f"<tr><td>{p['design_life_yr']:.1f}</td>"
        + "".join(f"<td>{mm(pick(p['rows'], k))}</td>" for k in keys)
        + f"<td>{mm(p['summary']['splash_ratio'])}</td></tr>" for p in data["life_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Corrosion allowance module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Corrosion allowance module report</h1>
<p>Corrosion allowance across codes, ASME B31.4 wall with allowance, API 570 remaining life and API 579 future corrosion allowance; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the reference case (12.700 mm wall, 25-year design life) the splash-zone allowance ranges from {s['splash_min_mm']:.3f} mm (DNV-OS-F101 C-Mn riser minimum) to {s['splash_max_mm']:.3f} mm (DNV-OS-J101 upper rate, 0.5 mm/yr x 25 yr), a ratio of {s['splash_ratio']:.3f} [H, S, R]. NORSOK M-001 gives {pick(w['rows'], keys[1]):.3f} mm with thin coating and {pick(w['rows'], keys[2]):.3f} mm with thick coating. The riser keeps {w['rows'][0]['wall_after_mm']:.3f} mm of wall after the 3.000 mm minimum. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed: <code>spread_summary</code> raised KeyError at a design life of 17.5 years or less, because the NORSOK thick-coating row holds no minimum there, and divided by zero at zero life. Ratios with a missing term or a zero denominator are now None. Four further findings are recorded in section 8. Clause statuses are as the register gives them; rows marked <code>to verify</code> are not checked against the publisher copy.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> gives the corrosion allowance of carbon and C-Mn steel by zone and service from the code values in its register, the ASME B31.4 pressure-design wall with an allowance, and the API 570 rate and remaining life from two wall readings [S]. The method, the reference case and the editions read are in <a href="../../../domains/corrosion/README.md">the corrosion domain README</a> [D]. This report covers the public names in the package <code>__all__</code>, one worked example and a design-life sweep. Corroded-defect capacity (DNV-RP-F101, B31G) is outside the package.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. Code values come from the register with their clause and status [R]; no value is added by this report.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Design life</td><td>{i['design_life_yr']:.1f}</td><td>yr</td><td>[H]; module reference case</td></tr>
<tr><td>Nominal wall</td><td>{i['wall_mm']:.3f}</td><td>mm</td><td>[H]; module reference case</td></tr>
<tr><td>B31.4 pressure; OD; SMYS; E</td><td>{i['b314']['p_internal_mpa']:.1f}; {i['b314']['outer_diameter_mm']:.1f}; {i['b314']['smys_mpa']:.0f}; {i['b314']['weld_joint_factor']:.1f}</td><td>MPa; mm; MPa; -</td><td>[H]</td></tr>
<tr><td>B31.4 design factor F</td><td>0.72</td><td>-</td><td>[R] <code>b314.design_factor</code>, para. 403.3.1, to verify</td></tr>
<tr><td>API 570 readings; interval; required wall</td><td>{i['api570']['t_previous_mm']:.3f} to {i['api570']['t_actual_mm']:.3f}; {i['api570']['years_between']:.1f}; {i['api570']['t_required_mm']:.3f}</td><td>mm; yr; mm</td><td>[H]</td></tr>
<tr><td>API 570 Class 2 maximum interval</td><td>10</td><td>yr</td><td>[R] <code>api570.interval.class2_max</code>, Table 1, to verify</td></tr>
<tr><td>NORSOK M-001 splash rate; X thin; X thick; threshold; thin minimum</td><td>0.4; 5; 10; 17.5; 5</td><td>mm/yr; yr; yr; yr; mm</td><td>[R] 4.3.4, confirmed</td></tr>
<tr><td>DNV-OS-J101 splash rate</td><td>0.3 to 0.5</td><td>mm/yr</td><td>[R] Sec. 11 B200, confirmed</td></tr>
<tr><td>NORSOK M-001 chain rate, splash; submerged</td><td>0.4; 0.1</td><td>mm/yr</td><td>[R] 5.9, confirmed</td></tr>
<tr><td>DNV-OS-F101 C-Mn minimum, riser splash and internal</td><td>3</td><td>mm</td><td>[R] Sec. 6 D204 and D203, confirmed</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Rate rule: CA = r (L - X), the coating credit X capped at the life L. NORSOK M-001 splash rule for structures: thin coating max(5, (L - 5) x 0.4) mm; thick coating (L - 10) x 0.4 mm above 17.5 years, no value held at or below it. Minimum and fixed rules return the register value. ASME B31.4: t = P D / (2 F E SMYS) and t<sub>n</sub> = t + A. API 570: r = (t<sub>previous</sub> - t<sub>actual</sub>) / &Delta;t, remaining life (t<sub>actual</sub> - t<sub>required</sub>) / r, next interval min(remaining life / 2, class maximum). API 579 Annex 2C: FCA = r x future time [S, D].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Reference case, L = 25 yr. NORSOK thin: (25 - 5) x 0.4 = 8.000 mm, above the 5.000 mm minimum. NORSOK thick: (25 - 10) x 0.4 = 6.000 mm. DNV-OS-J101: 0.3 x 25 = 7.500 mm and 0.5 x 25 = 12.500 mm. Chain: 0.4 x 25 = 10.000 mm splash, 0.1 x 25 = 2.500 mm submerged. Spread 12.5 / 3.0 = 4.167; thin over thick 8 / 6 = 1.333; J101 high over low 0.5 / 0.3 = 1.667 [H].</p>
<p>The register [R] lists a 10.000 mm maximum for carbon-steel submarine pipelines. The value and its attribution to NORSOK M-001 Rev. 4, clause 4.3.1 are assumed because the original clause was unavailable for verification. This limit is assumed for riser screening. The 3.000 mm riser allowance is below this limit. Remaining wall is 12.700 − 3.000 = 9.700 mm [H].</p>
<p>ASME B31.4: t = 10 x 323.9 / (2 x 0.72 x 1.0 x 448) = 3239 / 645.12 = {w['b314_pressure_wall_mm']:.3f} mm; with a 3.000 mm allowance t<sub>n</sub> = {w['b314_nominal_wall_mm']:.3f} mm [H].</p>
<p>API 570: r = (12.7 - 11.5) / 6 = {w['api570_rate_mm_per_yr']:.3f} mm/yr; remaining life (11.5 - 8.0) / 0.2 = {w['api570_remaining_life_yr']:.3f} yr; interval min(8.75, 10) = {w['api570_interval_yr']:.3f} yr. API 579 FCA to the next inspection 0.2 x 8.75 = {w['api579_fca_mm']:.3f} mm [H].</p>
<table><thead><tr><th>Zone</th><th>Service</th><th>Code</th><th>Rule</th><th>Rate [mm/yr]</th><th>Allowance [mm]</th><th>Wall left [mm]</th><th>Clause status</th></tr></thead><tbody>{worked_rows}</tbody></table>
<p class="caption">Table 4. Reference-case rows from the public API, 25-year life, 12.700 mm wall.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/corrosion_allowance/test_corrosion_allowance.py</code> asserts the reference-case rows, the NORSOK rule either side of 17.5 years, the B31.4 wall, the API 570 life and the API 579 FCA by hand, and the spread summary at 15 and 0 years. <code>tests/reporting/test_corrosion_allowance_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on register values; no measured wall-loss data or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Life [yr]</th><th>F101 riser [mm]</th><th>NORSOK thin [mm]</th><th>NORSOK thick [mm]</th><th>J101 low [mm]</th><th>J101 high [mm]</th><th>Chain [mm]</th><th>Max / min [-]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Splash-zone allowance against design life. A dash is a value not held (NORSOK thick coating at or below 17.5 years) or a ratio with a zero denominator.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>spread_summary(reference_spread(design_life_yr=15))</code> raised <code>KeyError: ('structure', 'norsok.splash.rate', 'thick')</code>; at zero life the ratios divided by zero. Ratios with a missing term or a zero denominator are now None [S, T].</li>
<li><b>F2, open.</b> <code>reference_spread</code> reports a negative wall left when the allowance exceeds the wall (wall 1.000 mm: riser splash -2.000 mm). The value is reported, not refused; a caller should read a negative value as an allowance larger than the wall [S].</li>
<li><b>F3, open.</b> <code>allowance_table</code> raises TypeError, not ValueError, for a string design life; numeric checks elsewhere raise ValueError [S].</li>
<li><b>F4, open.</b> The NORSOK M-001 thick-coating splash minimum and the carbon-steel minimum allowance are null in the register (value not transcribed); the thick-coating row returns no allowance at 17.5 years or less [R].</li>
<li><b>F5, open.</b> The ASME B31.4, ASME B31.8, API RP 1111, API 570, API 579 and DNV-RP-B401 entries are <code>to verify</code>: their clause numbers and values are not checked against the publisher copies [R].</li>
<li>NOT_EVALUATED: pitting and localised corrosion, corroded-defect capacity, erosion, microbial corrosion, corrosion-resistant alloys, coating breakdown, CP design and any code acceptance of a project allowance.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 and F5 need the publisher copies; until then the affected rows are screening values. F2 is recommended to become a flag in <code>SpreadRow</code> rather than a refusal, so that the sweep still runs. A project allowance should come from a corrosion assessment; the minimum rules give a floor, not the design value.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[R] <code>{PACKAGE}/data/corrosion_basis_register.yml</code>: document, edition, clause and status of every code value.</li>
<li>[D] <a href="../../../domains/corrosion/README.md">Corrosion domain README</a>: method, reference case and editions read.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The two test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h2>Continual improvement</h2>
<p>Check future revisions of the register against the publisher editions and record any clause that establishes a riser-specific maximum.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Corrosion allowance module report

The [module report](index.html) reviews `{PACKAGE}`, works the reference
case (12.700 mm wall, 25-year life) by hand across NORSOK M-001, DNV-OS-J101 and
DNV-OS-F101, an ASME B31.4 wall, an API 570 remaining life and an API 579 FCA,
and sweeps the design life. It records one fixed defect (`spread_summary`
KeyError at 17.5 years or less) and four open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_corrosion_allowance_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_corrosion_allowance_module_report.py` checks the hand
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
