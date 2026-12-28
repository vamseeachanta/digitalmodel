# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the BHA database module report (#7869)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/bha_database"
LBF_N = 4.4482216152605  # exact by definition of the pound-force [U]
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, hand-calculated worked example for "
        "the three synthetic teaching assemblies and a mud-weight sweep. The "
        "available weight-on-bit sum stopped only at HWDP, so an assembly with "
        "no HWDP counted its drill pipe as weight on bit (bit, collar and drill "
        "pipe gave 15 634 N against 7 945 N for the bit and collar). The sum now stops "
        "at the first HWDP or drill pipe."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "The pendulum advisory includes the bit and collar (31 ft). "
        "Mud weights in lb/bbl now use 42 US gallons per oilfield barrel [B]. "
        "The worked example uses lb/gal and its results are unchanged."
    ),
}, {
    "revision": "C", "date": "2026-12-28",
    "change": (
        "The catalogue now converts bbl, bbls, barrel and barrels as 42 US "
        "gallons in either direction [B]. Mixing lb/bbl and lb/bbls used to "
        "overstate available weight on bit and pass the 1 820 lbf test case. "
        "R7 now reports EXCEEDED."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in (
    "__init__.py", "__main__.py", "calcs.py", "checks.py", "iso_table14.py",
    "loader.py", "schema.py",
)] + [
    "data/bha_database/examples.yml",
    "data/bha_database/manifest.yaml",
    "scripts/reports/build_bha_database_module_report.py",
    "tests/reporting/test_bha_database_module_report.py",
    "tests/bha_database/test_database.py",
    "tests/bha_database/test_wob_weight_scope.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "BhaDatabaseError": ("-", "ValueError subclass; message carries rule R1 to R6 when an assembly rule fails."),
    "load_database": (
        "Folder holding examples.yml and manifest.yaml (default data/bha_database).",
        "Database with sources, components and assemblies; sections(bha_id) and summary(bha_id) give SI values [m, N] with formula and source keys.",
    ),
}
ASSEMBLIES = ("SYNTHETIC-PENDULUM", "SYNTHETIC-BUILDING", "SYNTHETIC-MOTOR")
# [H] assumed mud weights for the sweep; not a well or a design case.
SWEEP_PPG = [8.6, 10.0, 12.0, 14.0, 16.0]


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def plain(summary):
    """Unrounded values of one summary, without the provenance wrappers."""
    out = {k: (v["value"] if isinstance(v, dict) and "value" in v else v)
           for k, v in summary.items() if k not in ("r7", "warnings")}
    out["r7_state"] = summary["r7"]["state"]
    out["available_wob_N"] = summary["r7"].get("available_wob_N", {}).get("value")
    out["warnings"] = summary["warnings"]
    return out


def calculate():
    """Call the public API on the committed synthetic catalogue."""
    from digitalmodel.bha_database import load_database
    from digitalmodel.bha_database.calcs import Database
    from digitalmodel.bha_database.iso_table14 import audit_table14

    db = load_database()
    sweep = []
    base = db.assembly("SYNTHETIC-PENDULUM")
    for ppg in SWEEP_PPG:
        mud = base.mud_weight_basis.model_copy(update={"value": ppg, "as_published": str(ppg)})
        varied = base.model_copy(update={"mud_weight_basis": mud})
        one = Database(db.sources, db.components, {base.bha_id: varied})
        sweep.append({"mud_weight_ppg": ppg, **plain(one.summary(base.bha_id))})
    audit = audit_table14()
    return {
        "assemblies": {k: plain(db.summary(k)) for k in ASSEMBLIES},
        "sections": {k: [{"component_id": s["component_id"], "osdc_type": s["osdc_type"],
                          "length_m": s["length"]["value"],
                          "distance_from_bit_m": s["distance_from_bit"]["value"]}
                         for s in db.sections(k)] for k in ASSEMBLIES},
        "mud_weight_sweep": sweep,
        "table14_audit": {"status": audit["status"], "counts": audit["counts"]},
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


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    a, p = data["assemblies"], data["assemblies"]["SYNTHETIC-PENDULUM"]
    audit = data["table14_audit"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(q)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / q).read_bytes()).hexdigest()}</code></li>"
        for q in SOURCES)
    asm_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{s['total_length_m']:.4f}</td><td>{s['air_weight_N']:.1f}</td>"
        f"<td>{s['buoyed_weight_N']:.1f}</td><td>{s['available_wob_N']:.1f}</td>"
        f"<td>{esc(s['r7_state'])}</td></tr>" for k, s in a.items())
    sec_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{esc(' / '.join(r['component_id'] for r in rows))}</td>"
        f"<td>{esc(' / '.join(format(r['distance_from_bit_m'], '.4f') for r in rows))}</td></tr>"
        for k, rows in data["sections"].items())
    sweep_rows = "".join(
        f"<tr><td>{s['mud_weight_ppg']:.1f}</td><td>{1 - s['mud_weight_ppg'] / 65.5:.5f}</td>"
        f"<td>{s['buoyed_weight_N']:.1f}</td><td>{s['available_wob_N']:.1f}</td>"
        f"<td>{s['available_wob_N'] / LBF_N:.1f}</td></tr>" for s in data["mud_weight_sweep"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>BHA database module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>BHA database module report</h1>
<p>Provenance-bearing bottom hole assembly catalogue: assembly rules, lengths, weights and a weight-on-bit advisory; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic pendulum assembly (bit 1 ft, collar 30 ft, HWDP 30 ft, drill pipe 30 ft, all at an assumed 80 lbf/ft), the public API gives a length of {p['total_length_m']:.4f} m, an air weight of {p['air_weight_N']:.1f} N (7 280 lbf) and a buoyed weight of {p['buoyed_weight_N']:.1f} N in 10 lb/gal mud [H, S]. The available weight on bit includes the bit and collar below the HWDP. After buoyancy and the assumed 15 % margin it is {p['available_wob_N']:.1f} N (1 786.2 lbf) [H, S]. The planned 100 lbf is within that assumed limit. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The weight-on-bit sum now stops at the first HWDP or drill pipe (F1). The catalogue also uses 42 US gallons for both singular and plural oilfield barrels (F7). In the mixed-unit check, the planned 1 820 lbf exceeds the assumed limit. Five findings remain open in section 8. All catalogue values are synthetic assumptions. Screening result. Verify with a qualified engineer before use.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> loads a fixed-file YAML catalogue of components and assemblies, binds it to a SHA-256 manifest, validates every quantity's unit and source key, applies assembly rules R1 to R6 and computes section positions, total length, maximum OD, air and buoyed weight and the R7 weight-on-bit advisory [S]. A separate loader reads nominal drill-collar rows of ISO 10424-1:2004 Table 14 and reports their comparison coverage; no Table 14 value is reproduced in this report. Component type names map to the Open Source Drilling Community DrillString types [O]. This report covers the public names in <code>__all__</code>, the three committed assemblies and a mud-weight sweep.</p>
<h2 id="s3">3. Input basis</h2>
<p>All catalogue inputs are synthetic teaching values marked <code>SYNTHETIC-EXAMPLE</code> with source key <code>SYNTHETIC-DESIGN-v1</code> [C]. They are not a vendor component, a well or a design case.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Hole size and bit OD</td><td>12</td><td>in</td><td>[C] assumed</td></tr>
<tr><td>Collar, HWDP, drill pipe, MWD and motor body OD; bore</td><td>6; 2</td><td>in</td><td>[C] assumed</td></tr>
<tr><td>Near-bit stabilizer blade OD; blade length</td><td>11; 2</td><td>in; ft</td><td>[C] assumed</td></tr>
<tr><td>Lengths: bit, stabilizer, MWD, motor, collar, HWDP, drill pipe</td><td>1, 3, 10, 15, 30, 30, 30</td><td>ft</td><td>[C] assumed</td></tr>
<tr><td>Weight per length, every component</td><td>80</td><td>lbf/ft</td><td>[C] assumed</td></tr>
<tr><td>Mud weight basis</td><td>10</td><td>lb/gal</td><td>[C] assumed; swept in Table 6 [H]</td></tr>
<tr><td>Material density</td><td>65.5</td><td>lb/gal</td><td>[C] assumed; 7 848.6 kg/m³ [H]</td></tr>
<tr><td>Planned WOB; margin</td><td>100; 0.15</td><td>lbf; -</td><td>[C] assumed</td></tr>
<tr><td>Pound-force</td><td>4.4482216152605</td><td>N</td><td>[U] exact</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Section length L<sub>i</sub> = length × count; distance from bit = sum of the lengths below. Air weight W = Σ L<sub>i</sub> w<sub>i</sub>. Buoyancy factor K<sub>b</sub> = 1 − ρ<sub>mud</sub>/ρ<sub>material</sub>, one material density for the whole string. Buoyed weight W<sub>b</sub> = K<sub>b</sub> W. Available weight on bit = K<sub>b</sub> (1 − margin) Σ L<sub>i</sub> w<sub>i</sub> over the components below the first HWDP or drill pipe; R7 is EXCEEDED when the planned WOB is above it [S]. Rules R1 to R6 check bit position, near-bit stabilizer placement, OD against hole size, collar-HWDP-drill pipe order, repeated-joint and adjacent thread label and gender, and unknown component IDs [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Pendulum: length 1 + 30 + 30 + 30 = 91 ft = 91 × 0.3048 = 27.7368 m. Air weight 91 × 80 = 7 280 lbf = 7 280 × 4.4482216 = 32 383.05 N. K<sub>b</sub> = 1 − 10/65.5 = 0.847328; buoyed weight 0.847328 × 32 383.05 = 27 439.08 N. Below the HWDP: bit and collar, 31 ft × 80 = 2 480 lbf; available 2 480 × 0.847328 × 0.85 = 1 786.17 lbf = 7 945.27 N; planned 100 lbf, within the assumed limit [H].</p>
<p>Building: 1 + 3 + 10 + 30 + 30 = 74 ft = 22.5552 m; available 44 ft × 80 × 0.847328 × 0.85 = 2 535.20 lbf = 11 277.16 N. Motor: 1 + 15 + 10 + 30 + 30 = 86 ft = 26.2128 m; available 56 ft × 80 × 0.847328 × 0.85 = 3 226.63 lbf = 14 352.75 N [H].</p>
<table><thead><tr><th>Assembly</th><th>Components, bit up</th><th>Distance from bit [m]</th></tr></thead><tbody>{sec_rows}</tbody></table>
<p class="caption">Table 4. Section positions from the public API.</p>
<h2 id="s6">6. Checks</h2>
<p>In <code>tests/bha_database/test_database.py</code>, the synthetic pendulum uses 420 lb/bbl mud and 2 751 lb/bbls material. Dividing both by 42 gives 10 and 65.5 lb/gal [B]. With the same 15 % margin, 1 820 lbf × 4.4482216152605 N/lbf = 8 095.76 N exceeds the available {p['available_wob_N']:,.2f} N from section 5. The test reloads the catalogue with the two spellings exchanged and checks conversion back to the original units [T].</p>
<p><code>tests/bha_database/test_wob_weight_scope.py</code> asserts the pendulum available weight on bit from the hand value above and builds the pendulum without its HWDP to show the drill pipe is not counted; on the unfixed code it failed with 15 634.2 N against 7 945.3 N. <code>tests/reporting/test_bha_database_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a>, rebuilds the report byte for byte and checks the manifest digests [T]. The existing <code>tests/bha_database</code> suite covers rules R1 to R6, tamper and provenance checks and the Table 14 loader. The comparator is hand arithmetic; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Assembly</th><th>Length [m]</th><th>Air weight [N]</th><th>Buoyed weight [N]</th><th>Available WOB [N]</th><th>R7</th></tr></thead><tbody>{asm_rows}</tbody></table>
<p class="caption">Table 5. Summaries of the three synthetic assemblies.</p>
<table><thead><tr><th>Mud weight [lb/gal]</th><th>K<sub>b</sub> [-]</th><th>Buoyed weight [N]</th><th>Available WOB [N]</th><th>Available WOB [lbf]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Mud-weight sweep on the pendulum assembly, other inputs unchanged [H].</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> The R7 weight-on-bit sum stopped only at the first HWDP. An assembly without HWDP counted its drill pipe as weight on bit (15 634 N against 7 945 N for the bit and collar). The sum now stops at HWDP or drill pipe, and the formula label reads <code>below_HWDP_or_drill_pipe_air_weight</code> [S, T].</li>
<li><b>F2, open.</b> HWDP is always excluded from the weight on bit. Some directional practice runs HWDP in compression; whether to allow it is a design decision, not a defect [S].</li>
<li><b>F3, open.</b> One material density is applied to the whole string; a string with non-magnetic collars or other alloys needs a per-component density [S].</li>
<li><b>F4, open.</b> <code>max_od_m</code> includes the bit, so it always equals the hole size for a valid assembly; it does not give the largest OD above the bit [S].</li>
<li><b>F5, open.</b> ISO 10424-1:2004 Table 14 comparison coverage is {audit['counts']['recorded']} of {audit['counts']['total']} cells recorded ({audit['counts']['pending']} pending, {audit['counts']['unspecified']} unspecified); status {esc(audit['status'])}. The stored collar weight is an assumed computation, not a published value [S].</li>
<li><b>F6, open.</b> No neutral point, buckling, tensile, torsional or connection capacity check is made. The 15 % margin is an assumption, not a criterion from a cited standard.</li>
<li><b>F7, fixed.</b> The catalogue used 42 US gallons for bbl and 31.5 for bbls. This gave 8 303.17 N of available weight on bit in the mixed-unit check. Both now use the oilfield barrel [B, S, T].</li>
<li>NOT_EVALUATED: drill-string buckling, neutral point, connection make-up and fatigue, stabilizer placement mechanics, directional tendency, hydraulics and any code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 and F3 need a decision on intended behaviour before results change. F5 needs the maintainer's comparison of every Table 14 cell against the licensed source before the rows are used as nominal data. A capacity check (tension, torsion, buckling) is recommended to read lengths and weights from this module rather than recompute them.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Hand arithmetic in sections 4 and 5 and the assumed sweep values.</li>
<li>[C] Committed synthetic catalogue <code>data/bha_database/examples.yml</code>.</li>
<li>[U] 1 lbf = 0.45359237 kg × 9.80665 m/s² = 4.4482216152605 N, from the exact definitions of the pound and of standard gravity; <a href="https://www.nist.gov/pml/special-publication-811">NIST SP 811</a>, appendix B.</li>
<li>[B] <a href="https://glossary.slb.com/en/terms/b/bbl_or_bbl">SLB Energy Glossary, BBL or bbl</a> and <a href="https://www.sec.gov/Archives/edgar/data/1404973/000114420417010398/v459327_10kt.htm">Form 10-K, Industry Terms, Bbls</a> both give 42 US gallons.</li>
<li>[O] <a href="https://github.com/Open-Source-Drilling-Community/DrillString">Open Source Drilling Community DrillString</a>, terminology only.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h2>Continual improvement</h2>
<p>Future catalogue revisions should record material density per component for strings that combine alloys (F3).</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# BHA database module report

The [module report](index.html) reviews `src/digitalmodel/bha_database`,
works the three synthetic teaching assemblies by hand and sweeps mud weight
on the pendulum assembly. The weight-on-bit check excludes drill pipe even
without HWDP and uses 42 U.S. gallons for singular and plural oilfield barrels.
Five findings remain open. Every catalogue value is synthetic.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_bha_database_module_report.py --output-dir docs/reports/modules/bha_database
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_bha_database_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

For strings that combine alloys, record material density per component (F3).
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
