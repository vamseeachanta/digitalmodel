# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: manifold selection over supplied candidates (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("subsea_architecture.py",)
OUT = "docs/reports/modules/field_development_subsea_architecture"
CHANGES = [{
    "revision": "A", "date": "2026-12-29",
    "change": (
        "Initial module report for field_development/subsea_architecture.py: public API review of "
        "PlanarPoint, ManifoldCandidate, FlowlineLeg, CandidateEvaluation, ArchitectureResult and "
        "optimize_manifold, worked by hand on a synthetic two-well star layout (centre 14 m, west "
        "9 + sqrt 52 = 16.211 m, at-host 2 sqrt 73 = 17.088 m; centre chosen), an exact tie decided "
        "by identifier and the same layout in km. No defect found; no code change."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "examples/field_development/subsea_architecture.py",
    "tests/field_development/test_subsea_architecture.py",
    "scripts/reports/build_field_development_subsea_architecture_module_report.py",
    "tests/reporting/test_field_development_subsea_architecture_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "PlanarPoint": ("identifier (trimmed, nonempty text); coordinates (x, y) [m or km], finite reals, "
                    "no booleans; units 'm' or 'km'.", "Frozen record; a coordinate list is copied to a tuple of floats."),
    "ManifoldCandidate": ("As PlanarPoint, plus provenance (nonempty text).",
                          "Candidate location; provenance is kept verbatim and is not evidence of feasibility."),
    "FlowlineLeg": ("-", "source_id, target_id and straight planar length [result units]."),
    "CandidateEvaluation": ("-", "A candidate and its total length [result units]."),
    "ArchitectureResult": ("-", "Chosen candidate, well legs and one host leg sorted by identifier, "
                                "objective, units and every candidate evaluation."),
    "optimize_manifold": ("wells (PlanarPoint, nonempty); host (PlanarPoint); candidates (ManifoldCandidate, "
                          "nonempty); one unit tag; identifiers unique across all records.",
                          "Minimum of sum of hypot(well - candidate) + hypot(candidate - host) over the "
                          "supplied candidates; an exact tie takes the smallest identifier."),
}
# [H] synthetic coordinates chosen for arithmetic only; not a field.
WELLS = [["well-a", [0.0, 0.0]], ["well-b", [6.0, 0.0]]]
HOST = ["host", [3.0, 8.0]]
CANDIDATES = [["west", [0.0, 4.0], "synthetic west option"],
              ["centre", [3.0, 4.0], "synthetic centre option"],
              ["at-host", [3.0, 8.0], "synthetic host option"]]
TIE = {"wells": [["w1", [0.0, 0.0]], ["w2", [2.0, 0.0]]], "host": ["h", [1.0, 10.0]],
       "candidates": [["option-b", [1.0, 1.0], "synthetic"], ["option-a", [1.0, 1.0], "synthetic"]]}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic layouts, and on refused inputs."""
    from digitalmodel.field_development.subsea_architecture import (
        ManifoldCandidate,
        PlanarPoint,
        optimize_manifold,
    )

    def refusal(call):
        try:
            call()
            return "accepted"
        except (TypeError, ValueError) as exc:
            return f"{type(exc).__name__}: {exc}"

    def layout(wells, host, candidates, units="m", scale=1.0):
        return ([PlanarPoint(i, [c * scale for c in xy], units) for i, xy in wells],
                PlanarPoint(host[0], [c * scale for c in host[1]], units),
                [ManifoldCandidate(i, [c * scale for c in xy], units, p) for i, xy, p in candidates])

    def summary(result):
        return {
            "chosen": result.chosen_candidate.identifier,
            "chosen_provenance": result.chosen_candidate.provenance,
            "objective": result.objective,
            "units": result.units,
            "well_legs": [[leg.source_id, leg.target_id, leg.length] for leg in result.well_legs],
            "host_leg": [result.host_leg.source_id, result.host_leg.target_id, result.host_leg.length],
            "evaluations": [[e.candidate.identifier, e.objective] for e in result.evaluations],
        }

    wells, host, candidates = layout(WELLS, HOST, CANDIDATES)
    km = layout(WELLS, HOST, CANDIDATES, "km", 0.001)
    reversed_order = optimize_manifold(wells[::-1], host, candidates[::-1])
    w, h, c = wells, host, candidates
    return {
        "inputs": {"wells": WELLS, "host": HOST, "candidates": CANDIDATES, "tie": TIE},
        "star": summary(optimize_manifold(w, h, c)),
        "star_reversed_input": summary(reversed_order),
        "star_km": summary(optimize_manifold(*km)),
        "tie": summary(optimize_manifold(*layout(TIE["wells"], TIE["host"], TIE["candidates"]))),
        "refusals": {
            "duplicate_identifier": refusal(lambda: optimize_manifold(
                w, h, [ManifoldCandidate("well-a", (1.0, 1.0), "m", "synthetic")])),
            "mixed_units": refusal(lambda: optimize_manifold(
                w, PlanarPoint("host", (0.003, 0.008), "km"), c)),
            "boolean_coordinate": refusal(lambda: PlanarPoint("p", (True, 0.0), "m")),
            "nan_coordinate": refusal(lambda: PlanarPoint("p", (float("nan"), 0.0), "m")),
            "three_coordinates": refusal(lambda: PlanarPoint("p", (0.0, 0.0, 0.0), "m")),
            "geographic_units": refusal(lambda: PlanarPoint("p", (0.0, 0.0), "deg")),
            "empty_candidates": refusal(lambda: optimize_manifold(w, h, [])),
            "host_as_tuple": refusal(lambda: optimize_manifold(w, (3.0, 8.0), c)),
            "blank_provenance": refusal(lambda: ManifoldCandidate("x", (0.0, 0.0), "m", " ")),
            "leg_overflow": refusal(lambda: optimize_manifold(
                [PlanarPoint("far", (-1.0e308, 0.0), "m")], PlanarPoint("h", (0.0, 0.0), "m"),
                [ManifoldCandidate("c", (1.0e308, 0.0), "m", "synthetic")])),
        },
    }


def public_names():
    """Top-level public classes and functions of the core module, in file order."""
    names = []
    for module in CORE:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        names += [n.name for n in tree.body
                  if isinstance(n, (ast.FunctionDef, ast.ClassDef)) and not n.name.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the core module's public definitions."""
    names = public_names()
    if set(names) != set(INVENTORY) or len(names) != len(INVENTORY):
        raise ValueError("Public API inventory has drifted from the core module")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    s, k, t, r = data["star"], data["star_km"], data["tie"], data["refusals"]
    ev = dict(s["evaluations"])
    hand = {"centre": "5 + 5 + 4 = 14", "west": "4 + sqrt 52 + 5 = 9 + 7.211103 = 16.211103",
            "at-host": "sqrt 73 + sqrt 73 + 0 = 17.088007"}
    eval_rows = "".join(
        f"<tr><td>{esc(name)}</td><td>{ev[name]:.6f}</td><td>{esc(hand[name])}</td></tr>"
        for name in ("centre", "west", "at-host"))
    leg_rows = "".join(
        f"<tr><td>{esc(a)}</td><td>{esc(b)}</td><td>{length:.6f}</td></tr>"
        for a, b, length in (*s["well_legs"], s["host_leg"]))
    refusal_rows = "".join(f"<tr><td>{esc(label)}</td><td>{esc(r[key])}</td></tr>" for label, key in (
        ("Candidate named like a well", "duplicate_identifier"),
        ("Host in km, wells and candidates in m", "mixed_units"),
        ("Boolean coordinate", "boolean_coordinate"),
        ("NaN coordinate", "nan_coordinate"),
        ("Three coordinates", "three_coordinates"),
        ("Unit tag 'deg' (geographic)", "geographic_units"),
        ("No candidates", "empty_candidates"),
        ("Host given as a bare tuple", "host_as_tuple"),
        ("Blank provenance", "blank_provenance"),
        ("Leg of 2e308 m", "leg_overflow")))
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: manifold selection over supplied candidates</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: manifold selection over supplied candidates</h1>
<p>Total straight-line flowline length of a star layout for each manifold location the caller supplies, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For two synthetic wells at (0, 0) and (6, 0) m and a host at (3, 8) m, <code>optimize_manifold</code> chooses the <code>{esc(s['chosen'])}</code> candidate at (3, 4) m with a total planar length of {s['objective']:.6f} m (5 + 5 + 4 by hand). The west candidate gives {ev['west']:.6f} m and the at-host candidate {ev['at-host']:.6f} m. Each value equals the hand value in Table 3 to 1e-12 relative [H, S, T]. The same layout in km gives {k['objective']:.6f} km. Reversing the input order gives the same result, and an exact tie takes the smaller identifier (<code>{esc(t['chosen'])}</code>).</p>
<p>No defect was found and no code changed. The module ranks only the candidates supplied; it does not generate locations or check routes [S].</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>subsea_architecture.py</code> in <code>src/digitalmodel/field_development</code>, one of the subsea modules issue #7104 lists as not yet in a report. The module scores each candidate manifold location by the sum of straight well-to-manifold legs and one manifold-to-host leg, and returns the shortest [S]. <code>subsea_bridge.py</code> and <code>architecture_patterns.py</code> are outside this report.</p>
<h2 id="s3">3. Input basis</h2>
<p>Wells well-a (0, 0) m and well-b (6, 0) m; host (3, 8) m; candidates west (0, 4), centre (3, 4) and at-host (3, 8) m. The same layout is scaled by 0.001 to km. The tie case has wells at (0, 0) and (2, 0) m, a host at (1, 10) m and two candidates, option-a and option-b, both at (1, 1) m. All coordinates are synthetic, chosen for arithmetic only [H]; <a href="results.json">results.json</a> holds them.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For candidate c, wells w and host h the objective is &Sigma; hypot(w<sub>x</sub> &minus; c<sub>x</sub>, w<sub>y</sub> &minus; c<sub>y</sub>) + hypot(c<sub>x</sub> &minus; h<sub>x</sub>, c<sub>y</sub> &minus; h<sub>y</sub>), summed with <code>math.fsum</code> after sorting by identifier. The smallest objective wins; exactly equal totals take the smallest identifier in code-point order, with no tolerance [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 2. Top-level public names of subsea_architecture.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Centre (3, 4): each well leg is hypot(3, 4) = 5 m and the host leg is 8 &minus; 4 = 4 m, so the total is 14 m. West (0, 4): well-a 4 m, well-b hypot(6, 4) = sqrt 52 = 7.211103 m, host hypot(3, 4) = 5 m, so the total is 16.211103 m. At-host (3, 8): each well leg is hypot(3, 8) = sqrt 73 = 8.544004 m and the host leg is 0, so the total is 17.088007 m. The centre candidate is shortest by 2.211103 m. In km every length scales by 0.001, so the total is 0.014 km. In the tie case both candidates give 2 sqrt 2 + 9 = 11.828427 m, and option-a is chosen because "option-a" sorts before "option-b" [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_subsea_architecture_module_report.py</code> writes the hand values out independently and checks them against the API replay and the committed <a href="results.json">results.json</a>. A result that chose the west candidate, or a host leg dropped from the total, must fail the oracle. The report must rebuild byte for byte, and the manifest digests must match [T]. <code>tests/field_development/test_subsea_architecture.py</code> holds the module's own tests, and <code>examples/field_development/subsea_architecture.py</code> runs the same three-candidate layout [S]. The comparator is planar geometry by hand; no installed route is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Candidate</th><th>API total [m]</th><th>Hand calculation [m]</th></tr></thead><tbody>{eval_rows}</tbody></table>
<p class="caption">Table 3. Total planar length of each supplied candidate against the hand calculation.</p>
<table><thead><tr><th>From</th><th>To</th><th>Length [m]</th></tr></thead><tbody>{leg_rows}</tbody></table>
<p class="caption">Table 4. Legs of the chosen candidate.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 5. Refusals from the public API.</p>
<p><a href="results.json">results.json</a> keeps the unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li>No defect was found in the reviewed paths: the objective, the order-independent sum, the identifier tie rule, the unit and identifier checks and the refusals in Table 5 [S, T].</li>
<li>The search is over the supplied candidates only. A location between candidates can be shorter, for example the geometric median of the wells and host; the module does not search for it [S].</li>
<li>A ManifoldCandidate record is also accepted as a well, because it is a PlanarPoint; its provenance is then ignored [S].</li>
<li>NOT_EVALUATED: seabed routing, bathymetry, crossings, flowline sizing, pressure and thermal limits, installation feasibility and cost. The objective is a planar length, not a qualified route.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A worked case on a cited public field layout should follow once one is held. The remaining #7104 groups include <code>subsea_bridge.py</code>, <code>architecture_patterns.py</code>, the layout and schematic modules, <code>benchmarks.py</code> and <code>fdp_summary</code>.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and example; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: manifold selection over supplied candidates

The [module report](index.html) reviews
`src/digitalmodel/field_development/subsea_architecture.py`: the total
straight-line flowline length of a star layout for each manifold location the
caller supplies. It works one synthetic two-well layout by hand and through the
public API (centre 14 m, west 16.211 m, at-host 17.088 m; centre chosen), the
same layout in km and an exact tie. No defect was found and no code changed.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_subsea_architecture_module_report.py --output-dir docs/reports/modules/field_development_subsea_architecture
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_subsea_architecture_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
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
