# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the riser fatigue module report: touchdown-zone core (#7867)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/riser_fatigue"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the touchdown-zone core: code review, a "
        "hand-calculated two-bin worked example on both S-N segments, and "
        "wall-thickness and SCF sweeps. A design fatigue factor below 1 was "
        "accepted and set the allowable damage above 1, so a design-life damage "
        "of 6.430 read PASS at DFF 0.1. assess_touchdown_fatigue now raises "
        "ValueError for a DFF below 1."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "The DFF limit now covers VIV-only segments. The touchdown check refuses "
        "numeric text and SCF below unity. The calculation shows the actual "
        "knee continuation, histogram duration check and usage margin."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": "The touchdown calculation rejects masked bins. Reports preserve short histogram periods and fractional cycles.",
}, {
    "revision": "D", "date": "2026-12-27",
    "change": "The S-N lookup now rejects missing and non-text identifiers. The worked results for named curves are unchanged.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py", "touchdown.py", "validation.py")] + [
    f"{PACKAGE}/workflow.py",
    "src/digitalmodel/riser_database/getters.py",
    "src/digitalmodel/common/limits.py",
    "src/digitalmodel/fatigue/_deterministic.py",
    "src/digitalmodel/fatigue/c203_sn_tables.py",
    "src/digitalmodel/fatigue/damage.py",
    "src/digitalmodel/fatigue/sn_curves.py",
    "scripts/reports/build_riser_fatigue_module_report.py",
    "tests/reporting/test_riser_fatigue_module_report.py",
    "tests/riser_fatigue/test_dff_below_one.py",
    "tests/riser_fatigue/test_touchdown.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "RiserSection": (
        "Outer diameter and wall thickness [mm]; material label.",
        "Section record; the wall sets the thickness correction, the diameter is informational.",
    ),
    "TouchdownFatigueInput": (
        "Stress-range bins [MPa] and cycles per histogram period; S-N class and environment; SCF; "
        "design life [yr]; DFF; histogram period [yr]; reference thickness [mm]; evidence bases.",
        "Input record; every verdict-driving value and its basis is required.",
    ),
    "BinResult": ("-", "Per-bin nominal and corrected stress range [MPa], cycles, allowable cycles and damage."),
    "TouchdownFatigueResult": (
        "-",
        "Period, annual and design-life damage, D = 1 life [yr], allowable damage 1/DFF, usage factor and PASS or FAIL.",
    ),
    "assess_touchdown_fatigue": (
        "TouchdownFatigueInput.",
        "TouchdownFatigueResult; ValueError for missing evidence or invalid input.",
    ),
    "report_markdown": ("Input, result and location label.", "Markdown summary of inputs, per-bin damage and verdict."),
}
# [H] synthetic inputs; not a riser, a sea state or a design case.
INPUTS = {
    "outer_diameter_mm": 323.9, "wall_thickness_mm": 32.0,
    "stress_ranges_mpa": [50.0, 15.0], "cycles": [1.0e3, 5.0e5],
    "sn_class": "F1", "environment": "seawater_cp", "scf": 1.2,
    "design_life_years": 25.0, "dff": 10.0, "histogram_period_years": 1.0,
    "sweep_wall_mm": [20.0, 25.0, 32.0, 40.0, 50.0],
    "sweep_scf": [1.0, 1.1, 1.2, 1.3, 1.5],
}
# [D] DNV-RP-C203 (October 2011) Table 2-2, class F1 in seawater with cathodic
# protection, as held in src/digitalmodel/fatigue/c203_sn_tables.py.
F1_CP = {"m1": 3.0, "log_a1": 11.299, "m2": 5.0, "log_a2": 14.832, "k": 0.25, "n_knee": 1e6}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def run(wall=None, scf=None):
    """Call the public API on the synthetic inputs with one value changed."""
    from digitalmodel.riser_fatigue import (
        RiserSection, TouchdownFatigueInput, assess_touchdown_fatigue)

    i = INPUTS
    inp = TouchdownFatigueInput(
        section=RiserSection(i["outer_diameter_mm"], i["wall_thickness_mm"] if wall is None else wall),
        stress_ranges_mpa=i["stress_ranges_mpa"], cycles=i["cycles"],
        sn_class=i["sn_class"], environment=i["environment"],
        scf=i["scf"] if scf is None else scf,
        scf_basis="Synthetic girth-weld concentration factor [H]",
        sn_basis="Synthetic F1 girth weld with cathodic protection [H]",
        histogram_basis={"period_years": i["histogram_period_years"],
                         "evidence": "Synthetic annual cycle counts [H]"},
        design_life_years=i["design_life_years"], dff=i["dff"],
        histogram_period_years=i["histogram_period_years"],
    )
    r = assess_touchdown_fatigue(inp)
    return {
        "bins": [{"stress_range_mpa": b.stress_range_mpa, "stress_corrected_mpa": b.stress_corrected_mpa,
                  "cycles": b.cycles, "allowable_cycles": b.allowable_cycles, "damage": b.damage}
                 for b in r.bins],
        "period_damage": r.period_damage, "annual_damage": r.annual_damage,
        "design_life_damage": r.design_life_damage, "fatigue_life_years": r.fatigue_life_years,
        "allowable_damage": r.allowable_damage, "usage_factor": r.usage_factor,
        "pass_fail": r.pass_fail, "thickness_exponent": r.thickness_exponent,
    }


def calculate():
    """Worked case and two single-variable sweeps."""
    i = INPUTS
    return {
        "inputs": i,
        "worked": run(),
        "wall_sweep": [run(wall=t) for t in i["sweep_wall_mm"]],
        "scf_sweep": [run(scf=s) for s in i["sweep_scf"]],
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


def sweep_row(label, r):
    return (f"<tr><td>{label}</td><td>{r['bins'][0]['stress_corrected_mpa']:.3f}</td>"
            f"<td>{r['annual_damage']:.5e}</td><td>{r['fatigue_life_years']:.1f}</td>"
            f"<td>{r['usage_factor']:.4f}</td><td>{r['pass_fail']}</td></tr>")


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    b1, b2 = w["bins"]
    factor = max(1, i["wall_thickness_mm"] / 25) ** F1_CP["k"]
    knee = (10 ** F1_CP["log_a1"] / F1_CP["n_knee"]) ** (1 / F1_CP["m1"])
    s1, s2 = b1["stress_corrected_mpa"], b2["stress_corrected_mpa"]
    if not s2 < knee <= s1:
        raise ValueError("The worked example requires one bin on each S-N segment")
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(q)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / q).read_bytes()).hexdigest()}</code></li>"
        for q in SOURCES)
    bin_rows = "".join(
        f"<tr><td>{b['stress_range_mpa']:.3f}</td><td>{b['stress_corrected_mpa']:.3f}</td>"
        f"<td>{b['cycles']:.0f}</td><td>{b['allowable_cycles']:.6e}</td><td>{b['damage']:.6e}</td></tr>"
        for b in w["bins"])
    head = ("<thead><tr><th>Case</th><th>Corrected ΔS, bin 1 [MPa]</th><th>Annual damage [-]</th>"
            "<th>D = 1 life [yr]</th><th>Usage factor [-]</th><th>Verdict</th></tr></thead>")
    wall_rows = "".join(sweep_row(f"t = {t:.3f} mm", r) for t, r in zip(i["sweep_wall_mm"], data["wall_sweep"]))
    scf_rows = "".join(sweep_row(f"SCF = {s:.2f}", r) for s, r in zip(i["sweep_scf"], data["scf_sweep"]))
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Riser fatigue module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Riser fatigue module report: touchdown-zone core</h1>
<p>Stress-histogram fatigue of an SCR or SLWR touchdown zone with DNV-RP-C203 S-N curves and a design fatigue factor; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic two-bin histogram on a {i['wall_thickness_mm']:.3f} mm wall with class F1 in seawater with cathodic protection, SCF {i['scf']:g} and the class thickness exponent 0.25, the public API gives an annual damage of {w['annual_damage']:.5e} and a design-life damage of {w['design_life_damage']:.5f} over 25 years [H, S]. With DFF {i['dff']:g} the allowable damage is {w['allowable_damage']:g}, the usage factor is {w['usage_factor']:.4f} and the verdict is {w['pass_fail']} against the criterion usage ≤ 1 [S]. The margin (1 − usage) is {1 - w['usage_factor']:.4f}. The unfactored life (D = 1) is {w['fatigue_life_years']:.1f} years. The first bin lies on the m = 3 segment and the second on the m = 5 segment beyond the 10⁶-cycle knee; both agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>Screening result. Verify with a qualified engineer before use. A DFF below unity formerly allowed damage above 1 to pass. The check now rejects such factors for both wave and VIV-only cases. Section 8 records the input checks and method limits.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> exports the touchdown-zone assessment <code>assess_touchdown_fatigue</code>, which takes a stress-range histogram from an upstream solver, applies the SCF and the DNV-RP-C203 thickness correction, reads allowable cycles from the core <code>digitalmodel.fatigue</code> S-N engine and accumulates Palmgren-Miner damage [S]. This report covers the six names in <code>__all__</code>. The package also holds <code>workflow.py</code> (the configuration router, reported in the existing <a href="../riserfatigue/report.html">riser fatigue workflow report</a>), <code>buoyancy_screening.py</code>, <code>excursion_response.py</code> and <code>arc_profile.py</code>; these are not covered here and are listed as follow-ups on the issue.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen to place one bin on each S-N segment [H]. They are not a riser, a sea state or a design case. The S-N constants are the module's DNV-RP-C203 (October 2011) Table 2-2 values for class F1 with cathodic protection [D].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Outer diameter; wall thickness t</td><td>{i['outer_diameter_mm']:.3f}; {i['wall_thickness_mm']:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Stress ranges; cycles a year</td><td>50, 15; 1 000, 500 000</td><td>MPa; -</td><td>[H]</td></tr>
<tr><td>SCF</td><td>{i['scf']:.2f}</td><td>-</td><td>[H]</td></tr>
<tr><td>Design life; histogram period</td><td>25; 1</td><td>yr</td><td>[H]</td></tr>
<tr><td>DFF</td><td>{i['dff']:.1f}</td><td>-</td><td>[H]; DNV-OS-F201 High safety class value held in <code>riser_database</code> [S]</td></tr>
<tr><td>F1, seawater with CP: m1, log a1; m2, log a2</td><td>3, 11.299; 5, 14.832</td><td>-</td><td>[D] Table 2-2; the engine evaluates the m2 segment from the knee (F6)</td></tr>
<tr><td>Knee; thickness exponent k; reference thickness</td><td>10⁶ cycles; 0.25; 25.000 mm</td><td>-</td><td>[D] section 2.4, Table 2-2</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Corrected stress range ΔS = ΔS<sub>nom</sub> · SCF · (t / t<sub>ref</sub>)<sup>k</sup> for t &gt; t<sub>ref</sub>, with no correction for t ≤ t<sub>ref</sub>. At or above the knee stress, log₁₀ N = log₁₀ a1 − m1 log₁₀ ΔS. Below it the engine continues from the knee with N = 10⁶ × (ΔS<sub>knee</sub> / ΔS)⁵ [Q]. Damage per period D = Σ n<sub>i</sub>/N<sub>i</sub>; annual damage D / period; design-life damage D<sub>a</sub> · life; D = 1 life 1 / D<sub>a</sub>; usage factor D<sub>life</sub> · DFF; PASS when the usage factor is at most 1 with relative tolerance 1e-9 for floating-point equality [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>The thickness factor is ({i['wall_thickness_mm']:g}/25)<sup>0.25</sup> = {factor:.6f}. The knee stress is 10<sup>(11.299 − 6)/3</sup> = {knee:.3f} MPa. Calculations use unrounded values [H, D].</p>
<p>Bin 1 gives ΔS = {b1['stress_range_mpa']:g} × {i['scf']:g} × {factor:.6f} ≈ {s1:.3f} MPa. Above the knee, N = 10<sup>11.299</sup> / ΔS³ = {b1['allowable_cycles']:.6e} and D = {b1['cycles']:g} / N = {b1['damage']:.6e} [H].</p>
<p>Bin 2 gives ΔS = {b2['stress_range_mpa']:g} × {i['scf']:g} × {factor:.6f} ≈ {s2:.3f} MPa. Below the knee, N = 10⁶ × (ΔS<sub>knee</sub> / ΔS)⁵ = {b2['allowable_cycles']:.6e} and D = {b2['cycles']:g} / N = {b2['damage']:.6e} [H].</p>
<p>Annual damage is {w['annual_damage']:.6e}. Over {i['design_life_years']:g} years damage reaches {w['design_life_damage']:.6f}. Multiplication by DFF {i['dff']:g} gives usage {w['usage_factor']:.6f} against a limit of 1, hence {w['pass_fail']}. Unfactored life is {w['fatigue_life_years']:.2f} years [H].</p>
<table><thead><tr><th>Nominal ΔS [MPa]</th><th>Corrected ΔS [MPa]</th><th>Cycles [-]</th><th>Allowable N [-]</th><th>Damage [-]</th></tr></thead><tbody>{bin_rows}</tbody></table>
<p class="caption">Table 4. Worked-example bins from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/riser_fatigue/test_dff_below_one.py</code> shows a DFF of 0.1 is refused and DFF 1 gives the unfactored FAIL at a design-life damage of 6.430; on the unfixed code the refusal test failed with "DID NOT RAISE ValueError". <code>tests/riser_fatigue/test_touchdown.py</code> holds the existing single-bin hand check. <code>tests/reporting/test_riser_fatigue_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator is hand arithmetic on the tabulated S-N constants; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table>{head}<tbody>{wall_rows}</tbody></table>
<p class="caption">Table 5. Wall-thickness sweep, other inputs as the worked example. Walls at or below 25.000 mm take no correction.</p>
<table>{head}<tbody>{scf_rows}</tbody></table>
<p class="caption">Table 6. SCF sweep at t = 32.000 mm.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> A DFF below 1 was accepted. Allowable damage 1/DFF then exceeded 1, and a design-life damage of 6.430 read PASS at DFF 0.1. The repository assigns DFFs of 3, 6 and 10 to DNV-OS-F201 (2010), section 5. DFF 1 is the unfactored Miner check. A DFF below 1 now raises ValueError even when wave loading is excluded [S, T].</li>
<li><b>F2, open.</b> An explicit thickness exponent may not be below the class value, so k = 0.10 for tubular butt welds made from one side cannot be applied; <code>c203_sn_tables</code> lists that value as not covered, and its clause locator is not established here; a single-sided girth weld therefore takes the class k [S].</li>
<li><b>F3, fixed.</b> The typed touchdown assessment rejects numeric text and booleans. SCF below 1 could reduce stress and bypass the evidence required at unity. Both SCF and DFF must now be at least 1 [S, T].</li>
<li><b>F4, evidence limit.</b> The check requires a positive <code>histogram_period_years</code> equal to <code>histogram_basis.period_years</code> and a non-empty evidence description. The actual observation period, hot-spot basis and rainflow counts are not established by these checks [S].</li>
<li><b>F5, open.</b> The S-N constants are the October 2011 edition; later-edition differences are recorded only as reported values in <code>c203_sn_tables.LATER_EDITION_REPORTED</code> [D].</li>
<li><b>F6, rounding agreement.</b> The core S-N engine runs the m = 5 segment on from the m = 3 knee stress (58.389 MPa for F1 with CP) rather than from the tabulated log a2 = 14.832, whose own knee stress is 58.398 MPa. For bin 2 the tabulated form gives N 0.077 % higher. The difference is consistent with rounding of the intercepts [D, S].</li>
<li>NOT_EVALUATED: stress extraction from a global riser model, rainflow counting, VIV and installation fatigue, the low-cycle cap below 10⁵ cycles, fracture mechanics and any code acceptance beyond the usage-factor check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 needs a decision on whether a caller may apply k = 0.10 with a stated basis. The remaining package files (buoyancy screening, excursion response, arc profile) are recommended for their own report sections or reports.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in sections 4 and 5.</li>
<li>[D] DNV-RP-C203 Fatigue design of offshore steel structures, October 2011: section 2.4 and Table 2-2, as values held in <code>src/digitalmodel/fatigue/c203_sn_tables.py</code>; no text is reproduced.</li>
<li>[Q] <a href="https://pypi.org/project/qats/5.5.0/">QATS 5.5.0</a>, <code>qats.fatigue.sn.SNCurve</code> and <code>minersum</code>, cross-check the knee, thickness factor and cumulative damage equations. The edition-specific DNV tables and clause references were not independently confirmed. The SCF and DFF floors are assessment input limits [S].</li>
<li>[S] Module source and repository safety-class mapping. Digests appear below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Riser fatigue module report

The [module report](index.html) reviews the touchdown-zone core of
`src/digitalmodel/riser_fatigue`, works a synthetic two-bin histogram by hand
on both DNV-RP-C203 S-N segments, and sweeps wall thickness and SCF. It
records the DFF and SCF limits, the typed input checks and the remaining
limits of the evidence.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_fatigue_module_report.py --output-dir docs/reports/modules/riser_fatigue
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_fatigue_module_report.py` checks the hand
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
        "sources": {q: hashlib.sha256((ROOT / q).read_bytes()).hexdigest() for q in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
