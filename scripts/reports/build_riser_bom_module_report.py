# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the riser BOM module report (#7996)."""

import argparse
import ast
from dataclasses import dataclass
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/riser_bom"
EXAMPLE = ROOT / "examples/riser_bom"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, the synthetic five-line roll-up "
        "worked by hand, a riser-length sweep across whole-joint steps and a "
        "solved lazy-wave length through the adapter. Quantities and rates "
        "outside the float range are now refused with ValueError; exact "
        "arithmetic on an exponent such as 1E+1000000 had taken 13 s in the "
        "whole-joint ceiling."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "The adapter resolves joint boundaries from higher precision catenary lengths. Boolean geometry, malformed decimal rates and non-text citation notes are refused.",
}, {
    "revision": "C", "date": "2026-12-27",
    "change": (
        "Installed length and cost now use independent decimal contexts. "
        "A caller's exponent limit could reduce the joint count or the total."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py", "adapters.py", "costing.py", "loader.py")
] + [
    "examples/riser_bom/synthetic_cost_basis.json",
    "examples/riser_bom/wikis/engineering/concepts/synthetic-bom.md",
    "examples/riser_bom/worked_example.py",
    "scripts/reports/build_riser_bom_module_report.py",
    "tests/reporting/test_riser_bom_module_report.py",
    "tests/riser_bom/test_costing.py",
    "tests/riser_bom/test_adapter.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "Configuration": (
        "Installed riser length, joint length and coated length [m]; buoyancy-module and ancillary counts; installation duration [day]; a Citation.",
        "Frozen quantity record; no defaults are inferred.",
    ),
    "CostBasis": ("Currency, revision, data kind (synthetic or private) and five Rates.", "Frozen rate-schedule record."),
    "Rate": ("Component, unit, value [currency per unit] and a Citation.", "Frozen rate record."),
    "cost_bom": (
        "Configuration, CostBasis and the root that citation pages resolve against.",
        "Breakdown of quantity × rate per component, total as an exact decimal string, citation sidecar and limitations.",
    ),
    "load_cost_basis": ("Path to a JSON basis outside the repository.", "Validated CostBasis; refuses repository paths, duplicate fields and unknown fields."),
    "configuration_from_lazy_wave": (
        "Solved suspended length [m] or a LazyWaveConfiguration; grounded length [m] and the other quantities.",
        "Configuration with installed length = suspended + grounded.",
    ),
}
# [H] synthetic quantities, chosen for clean hand arithmetic; not a project or a design.
INPUTS = {
    "worked": {"riser_length_m": "25", "joint_length_m": "10", "coated_length_m": "25",
               "buoyancy_module_count": 4, "ancillary_count": 2, "installation_days": "1.5"},
    "sweep_length_m": ["10", "10.001", "20", "25", "30", "30.5"],
    "adapter": {"suspended_length_m": "1234.5", "grounded_length_m": "100.5",
                "joint_length_m": "12", "buoyancy_module_count": 40,
                "ancillary_count": 6, "installation_days": "3.5"},
}


@dataclass(frozen=True)
class SolvedLength:
    """A solved lazy-wave length, the adapter's protocol input."""

    total_arc_length: str


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def synthetic_basis():
    """The public synthetic schedule built in memory; load_cost_basis refuses repository paths."""
    from digitalmodel.citations import Citation
    from digitalmodel.riser_bom import CostBasis, Rate

    data = json.loads((EXAMPLE / "synthetic_cost_basis.json").read_text(encoding="utf-8"))
    rates = tuple(Rate(r["component"], r["unit"], r["value"], Citation(**r["citation"]))
                  for r in data["rates"])
    return CostBasis(data["currency"], data["revision"], data["data_kind"], rates)


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.riser_bom import Configuration, configuration_from_lazy_wave, cost_bom

    basis = synthetic_basis()
    citation = basis.rates[0].citation

    def run(**quantities):
        result = cost_bom(Configuration(citation=citation, **quantities), basis,
                          citation_root=EXAMPLE)
        return {k: result[k] for k in ("breakdown", "total", "currency", "data_kind",
                                        "basis_revision", "limitations")}

    i = INPUTS
    sweep = []
    for length in i["sweep_length_m"]:
        quantities = dict(i["worked"], riser_length_m=length, coated_length_m=length)
        sweep.append({"riser_length_m": length, **run(**quantities)})
    a = i["adapter"]
    adapted = configuration_from_lazy_wave(
        SolvedLength(a["suspended_length_m"]), grounded_length_m=a["grounded_length_m"],
        joint_length_m=a["joint_length_m"], coated_length_m="1335",
        buoyancy_module_count=a["buoyancy_module_count"], ancillary_count=a["ancillary_count"],
        installation_days=a["installation_days"], citation=citation)
    adapter_cost = cost_bom(adapted, basis, citation_root=EXAMPLE)
    return {
        "inputs": i,
        "rates": {r.component: {"unit": r.unit, "value": r.value} for r in basis.rates},
        "worked": run(**i["worked"]),
        "length_sweep": sweep,
        "adapter": {"installed_length_m": str(adapted.riser_length_m),
                    "coated_length_m": "1335",
                    "breakdown": adapter_cost["breakdown"], "total": adapter_cost["total"]},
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


def breakdown_rows(rows):
    return "".join(
        f"<tr><td>{html.escape(r['component'])}</td><td>{r['quantity']}</td><td>{html.escape(r['unit'])}</td>"
        f"<td>{r['unit_rate']}</td><td>{r['subtotal']}</td></tr>" for r in rows)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w, ad = data["inputs"], data["worked"], data["adapter"]
    q = i["worked"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    rate_rows = "".join(
        f"<tr><td>{esc(c)} rate</td><td>{r['value']}</td><td>TEST/{esc(r['unit'])}</td><td>[F]</td></tr>"
        for c, r in data["rates"].items())
    head = ("<thead><tr><th>Component</th><th>Quantity</th><th>Unit</th><th>Rate [TEST/unit]</th>"
            "<th>Subtotal [TEST]</th></tr></thead>")
    sweep_rows = "".join(
        f"<tr><td>{s['riser_length_m']}</td><td>{s['breakdown'][0]['quantity']}</td>"
        f"<td>{s['breakdown'][0]['subtotal']}</td><td>{s['breakdown'][1]['subtotal']}</td><td>{s['total']}</td></tr>"
        for s in data["length_sweep"])
    a = i["adapter"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Riser BOM module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Riser bill-of-materials module report</h1>
<p>Quantity-times-rate costing of a steel lazy-wave riser bill of materials, with a citation for every input; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic schedule (rates 2, 3, 5, 7 and 11 in the test currency TEST) and a 25 m riser in 10 m joints, <code>cost_bom</code> gives a total of {w['total']} TEST, equal to the hand sum 3 × 2 + 25 × 3 + 4 × 5 + 2 × 7 + 1.5 × 11 [H, S]. A length sweep shows the whole-joint step: 10.000 m needs one joint and 10.001 m needs two [H, S]. A solved lazy-wave length of {a['suspended_length_m']} m plus {a['grounded_length_m']} m grounded passes through <code>configuration_from_lazy_wave</code> as {ad['installed_length_m']} m installed and costs {ad['total']} TEST [H, S]. Every number is synthetic; no price, vendor quote or project quantity is used.</p>
<p>The code review found one defect, now fixed: quantities and rates outside the float range were costed exactly, and an exponent such as 1E+1000000 took 13 s in the whole-joint ceiling (1E+10000000 ran past 47 s). Such values now raise ValueError, the rule the lazy-wave adapter already applied to its own geometry inputs. Two findings are open in section 8. Structural adequacy, fatigue, escalation, tax, contingency and currency conversion are NOT_EVALUATED.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> rolls up five bill-of-materials lines (riser joints, coating, buoyancy modules, ancillaries and installation spread) as quantity × unit rate in exact decimal arithmetic. Rate tables are never bundled: <code>load_cost_basis</code> reads a JSON basis from outside the repository only, and every rate and the quantity schedule carry a Citation that must resolve when the cost is computed [S]. This report covers the public names in the package <code>__all__</code>, the synthetic example of <code>examples/riser_bom/</code>, a length sweep and the solved-length adapter path.</p>
<h2 id="s3">3. Input basis</h2>
<p>All quantities are synthetic and chosen for clean hand arithmetic [H]. The rates are the invented public fixture <code>examples/riser_bom/synthetic_cost_basis.json</code>, cited to its synthetic source page [F]. They are not prices.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Installed riser length (worked example)</td><td>{q['riser_length_m']}</td><td>m</td><td>[H]</td></tr>
<tr><td>Joint length</td><td>{q['joint_length_m']}</td><td>m</td><td>[H]</td></tr>
<tr><td>Coated length</td><td>{q['coated_length_m']}</td><td>m</td><td>[H]</td></tr>
<tr><td>Buoyancy modules; ancillaries</td><td>{q['buoyancy_module_count']}; {q['ancillary_count']}</td><td>count</td><td>[H]</td></tr>
<tr><td>Installation spread</td><td>{q['installation_days']}</td><td>day</td><td>[H]</td></tr>
{rate_rows}
<tr><td>Sweep lengths (coated length equal to riser length)</td><td>{", ".join(i['sweep_length_m'])}</td><td>m</td><td>[H]</td></tr>
<tr><td>Adapter: suspended and grounded length</td><td>{a['suspended_length_m']}; {a['grounded_length_m']}</td><td>m</td><td>[H]</td></tr>
<tr><td>Adapter: joint length; coated length</td><td>{a['joint_length_m']}; 1335</td><td>m</td><td>[H]</td></tr>
<tr><td>Adapter: modules; ancillaries; days</td><td>{a['buoyancy_module_count']}; {a['ancillary_count']}; {a['installation_days']}</td><td>count; count; day</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources. TEST is the fixture's test currency.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Each line subtotal is quantity × unit rate, and the total is their sum (OpenStax, Prealgebra 2e, 2020, section 5.6, Unit Rate / Unit Price) [O]. The joint count is the least integer that covers the installed length, ⌈L / L<sub>joint</sub>⌉, computed on exact fractions; this is a declared procurement convention, not a design equation [S]. Buoyancy-module and ancillary counts must be whole, and at least one module is required. Arithmetic runs at a precision that keeps every supplied digit, independent of the caller's decimal context [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Joints: ⌈25 / 10⌉ = ⌈2.5⌉ = 3, × 2 = 6. Coating: 25 × 3 = 75. Buoyancy modules: 4 × 5 = 20. Ancillaries: 2 × 7 = 14. Installation: 1.5 × 11 = 16.5. Total: 6 + 75 + 20 + 14 + 16.5 = 131.5 TEST [H].</p>
<table>{head}<tbody>{breakdown_rows(w['breakdown'])}</tbody></table>
<p class="caption">Table 4. Worked-example breakdown from <code>cost_bom</code>; total {w['total']} TEST.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_riser_bom_module_report.py</code> recomputes every subtotal and total of the worked example, the sweep and the adapter case by hand, with an independent ceiling, and asserts them against the committed <a href="results.json">results.json</a> and a fresh API call. It also rebuilds the report byte for byte and checks the manifest digests [T]. <code>tests/riser_bom/</code> covers input refusals, citation resolution, the external loader and the example script, including finding F1 [T]. The comparator class is hand arithmetic on synthetic inputs; no procurement record or second costing tool is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Riser length [m]</th><th>Joints</th><th>Joint subtotal [TEST]</th><th>Coating subtotal [TEST]</th><th>Total [TEST]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Riser-length sweep, other quantities as the worked example and coated length equal to riser length. The joint count steps at each whole multiple of 10 m.</p>
<p>Adapter case: installed length {a['suspended_length_m']} + {a['grounded_length_m']} = {ad['installed_length_m']} m; joints ⌈1335 / 12⌉ = ⌈111.25⌉ = 112 [H].</p>
<table>{head}<tbody>{breakdown_rows(ad['breakdown'])}</tbody></table>
<p class="caption">Table 6. Solved lazy-wave length through <code>configuration_from_lazy_wave</code>; total {ad['total']} TEST. The suspended length is a supplied number, not a solver run.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>number()</code> accepted any finite decimal. A riser length of 1E+1000000 made <code>ceil(Fraction(L) / Fraction(L_joint))</code> build a million-digit integer in 13 s, and 1E+10000000 ran past 47 s; values such as 1E+400 were costed. Quantities and rates outside the float range (above about 1.8e308, or nonzero and below about 4.9e-324) now raise ValueError, the rule <code>configuration_from_lazy_wave</code> already applied to its geometry inputs [S, T].</li>
<li><b>F2, open.</b> The number of digits is not bounded: a joint length of 9.999… with 10<sup>6</sup> nines took 10 s in the joint ceiling. A bound would be a new input limit, so it is left for a decision [S].</li>
<li><b>F3, open.</b> <code>number()</code> parses <code>str(value)</code> with <code>Decimal</code>, which also accepts surrounding spaces and digit-group underscores: <code>"1_0"</code> is read as 10 [S].</li>
<li>Limit: <code>load_cost_basis</code> refuses paths inside the repository, so this report builds the synthetic CostBasis in memory; the loader itself is exercised by the example script test [S, T].</li>
<li>NOT_EVALUATED: real rates and their dates, structural adequacy, fatigue, buoyancy-module sizing, escalation, tax, contingency, currency conversion and installation vessel selection.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F2 and F3 should be decided together as an input contract for quantity strings: a digit limit and a strict numeric grammar would make the refusals predictable for a Deckhand tool. Real rate tables stay external and private; a public cost tool would need a published, dated and cited basis before any value is shown.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic quantities and the hand sums in sections 5 and 7.</li>
<li>[F] Synthetic rate fixture <code>examples/riser_bom/synthetic_cost_basis.json</code> and its source page <code>examples/riser_bom/wikis/engineering/concepts/synthetic-bom.md</code>.</li>
<li>[O] <a href="https://openstax.org/books/prealgebra-2e/pages/5-6-ratios-and-rate">OpenStax, Prealgebra 2e (2020), section 5.6, Unit Rate / Unit Price</a>.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Riser BOM module report

The [module report](index.html) reviews `src/digitalmodel/riser_bom`, works the
synthetic five-line roll-up by hand, sweeps riser length across whole-joint
steps and passes a solved lazy-wave length through the adapter. It records one
fixed defect (values outside the float range were costed, and huge exponents
stalled the joint ceiling) and two open findings. Every number is synthetic;
no price is shown.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_riser_bom_module_report.py --output-dir docs/reports/modules/riser_bom
```

The builder uses the standard library, the public package and the synthetic
fixture in `examples/riser_bom/`. It writes `index.html`, `results.json`,
`changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_riser_bom_module_report.py` checks the hand sums against
`results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    if isinstance(output_dir, str) and not output_dir.strip():
        raise ValueError("output_dir must not be blank")
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    for name in (*outputs, "manifest.json"):
        target = output_dir / name
        if target.is_symlink() or (target.exists() and target.stat().st_nlink > 1):
            raise ValueError(f"refusing linked report target {name}")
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
    parser.add_argument("--output-dir", required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
