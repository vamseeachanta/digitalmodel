# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: topsides cost from cited inputs (#7104)."""

import argparse
import ast
import hashlib
import html
import json
import os
from pathlib import Path
import re
import tempfile

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("cost_estimation.py",)
OUT = "docs/reports/modules/field_development_cost_estimation"
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/cost_estimation.py: public API review "
        "of estimate_topsides_cost and TopsidesCostEstimate, worked by hand on invented "
        "cited inputs: 10 t x 20 USD/t x 1.5 = 300.00 USD, exact decimal products, "
        "half-even rounding to cents and the refusals for a missing citation, wrong units, "
        "a future price base year and a total that rounds to zero. No code change and no "
        "published value change; two open findings are recorded."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "src/digitalmodel/citations/schema.py",
    "tests/field_development/test_topsides_cost.py",
    "scripts/reports/build_field_development_cost_estimation_module_report.py",
    "tests/reporting/test_field_development_cost_estimation_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "TopsidesCostEstimate": ("-", "Frozen result: total_usd (Decimal, USD cents at the price base year), "
                             "weight_tonnes (Decimal, t), the two cited inputs unchanged, price_base_year, "
                             "and a citations sidecar keyed by input."),
    "estimate_topsides_cost": ("weight_tonnes [t, dry topsides mass]; usd_per_tonne [USD/tonne, CitedValue]; "
                               "complexity_factor [1, CitedValue]; price_base_year (whole year, 1 to today); "
                               "today (date, optional).",
                               "weight x rate x complexity in exact decimals, rounded once to cents half-even."),
}
# [H] invented arithmetic inputs; no market rate, complexity factor or facility is implied.
TODAY = (2026, 6, 30)


def plain(value):
    """JSON-ready copy: NumPy arrays to lists, class keys to strings."""
    if isinstance(value, dict):
        return {str(k): plain(v) for k, v in value.items()}
    if hasattr(value, "tolist"):
        return value.tolist()
    if isinstance(value, (list, tuple)):
        return [plain(v) for v in value]
    return value


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on invented cited inputs, with a local fixture wiki."""
    from datetime import date
    from decimal import Decimal

    from digitalmodel.citations.schema import Citation, CitationResolutionError, CitedValue
    from digitalmodel.field_development.cost_estimation import estimate_topsides_cost

    saved = os.environ.get("LLM_WIKI_PATH")
    with tempfile.TemporaryDirectory() as tmp:
        os.environ["LLM_WIKI_PATH"] = tmp
        try:
            folder = Path(tmp) / "wikis" / "cost-fixture"
            folder.mkdir(parents=True)
            cites = {}
            for name in ("rate", "complexity"):
                (folder / f"{name}.md").write_text(
                    f"---\ncode_id: INVENTED-{name}\npublisher: Invented fixture\nrevision: report-only\n---\n"
                    "Invented values, not an industry source.\n", encoding="utf-8", newline="\n")
                cites[name] = Citation(code_id=f"INVENTED-{name}", publisher="Invented fixture",
                                       revision="report-only", section="Invented arithmetic fixture",
                                       wiki_path=f"wikis/cost-fixture/{name}.md", source_sibling="generic")

            def run(weight, rate, factor, year=2024, units=("USD/tonne", "1"), cite=True):
                return estimate_topsides_cost(
                    weight_tonnes=weight,
                    usd_per_tonne=CitedValue(rate, cites["rate"] if cite else None, units[0]),
                    complexity_factor=CitedValue(factor, cites["complexity"], units[1]),
                    price_base_year=year, today=date(*TODAY))

            def refusal(*args, **kwargs):
                try:
                    run(*args, **kwargs)
                    return "accepted"
                except (ValueError, CitationResolutionError) as exc:
                    return f"{type(exc).__name__}: {exc}"

            base = run(10.0, 20.0, 1.5)
            exact = run(0.1, 0.2, 3.0)
            half_down = run(Decimal("0.125"), 1.0, 1.0)
            half_up = run(Decimal("0.135"), 1.0, 1.0)
            return {
                "today": "-".join(f"{v:02d}" for v in TODAY),
                "base": {"weight_tonnes": 10.0, "usd_per_tonne": 20.0, "complexity_factor": 1.5,
                         "total_usd": str(base.total_usd), "price_base_year": base.price_base_year,
                         "citations": sorted(base.citations)},
                "exact_decimal": {"inputs": [0.1, 0.2, 3.0], "total_usd": str(exact.total_usd),
                                  "float_product": repr(0.1 * 0.2 * 3.0)},
                "half_even": {"0.125": str(half_down.total_usd), "0.135": str(half_up.total_usd)},
                "refusals": {
                    "missing_citation": refusal(10.0, 20.0, 1.5, cite=False),
                    "rate_units_usd_per_t": refusal(10.0, 20.0, 1.5, units=("USD/t", "1")),
                    "future_base_year": refusal(10.0, 20.0, 1.5, year=2027),
                    "boolean_weight": refusal(True, 20.0, 1.5),
                    "rounds_to_zero": refusal(0.001, 1.0, 1.0),
                },
            }
        finally:
            if saved is None:
                os.environ.pop("LLM_WIKI_PATH", None)
            else:
                os.environ["LLM_WIKI_PATH"] = saved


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
    b, x, h, r = data["base"], data["exact_decimal"], data["half_even"], data["refusals"]
    refusal_rows = "".join(f"<tr><td>{esc(label)}</td><td>{esc(r[key])}</td></tr>" for label, key in (
        ("Rate without a citation", "missing_citation"),
        ("Rate in USD/t", "rate_units_usd_per_t"),
        ("Price base year 2027, today 2026-06-30", "future_base_year"),
        ("Weight True", "boolean_weight"),
        ("0.001 t at 1 USD/t", "rounds_to_zero")))
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: topsides cost from cited inputs</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: topsides cost from cited inputs</h1>
<p>Topsides cost as dry weight × a cited USD/tonne rate × a cited complexity factor, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For invented inputs of 10 t, 20 USD/tonne and a complexity factor of 1.5, <code>estimate_topsides_cost</code> returns {esc(b['total_usd'])} USD at a 2024 price base, equal to the hand product 10 × 20 × 1.5 = 300.00 [H, S, T]. The product is taken in exact decimals and rounded once to cents half-even: 0.1 × 0.2 × 3 gives {esc(x['total_usd'])} where binary floating point gives {esc(x['float_product'])}, and 0.125 and 0.135 USD round to {esc(h['0.125'])} and {esc(h['0.135'])} [H].</p>
<p>No defect needed a code change. Two open findings are recorded in section 8. The module bundles no cost rate or factor; every number here is invented and implies no market basis.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>cost_estimation.py</code> in <code>src/digitalmodel/field_development</code>, one of the follow-up groups listed for issue #7104. The method multiplies caller-supplied numbers; the rate and the factor must each carry a citation that resolves to a wiki page, but whether the cited page supports the value is a basis review, not a check of the code [S]. Currency conversion, escalation, allowances and complete facility CAPEX are outside the method.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are invented [H]: a dry topsides weight of 10 t, 20 USD/tonne, a complexity factor of 1.5, a 2024 price base and a calculation date of {esc(data['today'])}. The two citations point at local fixture pages written by the builder in a temporary wiki, which say "Invented values, not an industry source"; no wiki content is published.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>total_usd = weight × rate × complexity. Each input is converted once with <code>Decimal(str(value))</code>; the product is exact in a context wide enough for the inputs and then quantized to 0.01 USD with ROUND_HALF_EVEN. Weight, rate and factor must be positive and finite; booleans are refused. The rate units must be <code>USD/tonne</code> and the factor units <code>1</code> or <code>dimensionless</code>. The price base year must be a whole year from 1 to the calculation year. A total above the largest float, or one that rounds to 0.00, is refused [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 2. Top-level public names of cost_estimation.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Base case: 10 t × 20 USD/tonne = 200 USD; × 1.5 = 300 USD, held as 300.00 (API {esc(b['total_usd'])}); the result keeps the 2024 base year (API {b['price_base_year']}) and a citation for each of {esc(', '.join(b['citations']))} [H, S].</p>
<p>Exact decimals: 0.1 × 0.2 = 0.02, × 3 = 0.06 USD exactly (API {esc(x['total_usd'])}); the same product in binary floating point is {esc(x['float_product'])} [H].</p>
<p>Rounding: 0.125 lies halfway between 0.12 and 0.13 and rounds to the even cent, 0.12 (API {esc(h['0.125'])}); 0.135 lies halfway between 0.13 and 0.14 and rounds to 0.14 (API {esc(h['0.135'])}). Half-up rounding would give 0.13 for the first [H].</p>
<p>A total of 0.001 t × 1 × 1 = 0.001 USD rounds to 0.00 and is refused rather than reported as zero cost [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_cost_estimation_module_report.py</code> writes the products and the rounding out independently and checks them against the API replay and the committed <a href="results.json">results.json</a>. A perturbed total must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_topsides_cost.py</code> covers the input refusals, the citation sidecar, the date rules and the decimal range [T]. The comparator is a hand calculation of the same product; no published cost is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Invalid input</th><th>Refusal</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 3. Refusals from estimate_topsides_cost on the invented base case.</p>
<p><a href="results.json">results.json</a> keeps the totals as decimal strings.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> The citation check resolves the wiki page and its metadata, but it does not tie the cited value or its price year to the page: a rate quoted in 2015 dollars can be passed with <code>price_base_year=2024</code>. The docstring states this; a basis review is needed for every use [S].</li>
<li><b>F2, open.</b> The weight basis (dry topsides mass, without operating fluids) and the rate basis must match, and the method cannot check this. A rate per operating tonne applied to a dry weight understates the cost by the fluid fraction [S].</li>
<li>NOT_EVALUATED: any market rate or complexity factor (none bundled); escalation to another year; complete facility CAPEX, which the aggregate estimators cover separately.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A cited rate table with its price year, and a check that the price base year matches the rate's year, should precede any quoted cost. The remaining #7104 groups include <code>concept_selection.py</code>, <code>concept_screening.py</code>, <code>screening.py</code>, the layout and schematic modules, <code>benchmarks.py</code> and the subsea modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Invented inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: topsides cost from cited inputs

The [module report](index.html) reviews
`src/digitalmodel/field_development/cost_estimation.py`: topsides cost as dry
weight x a cited USD/tonne rate x a cited complexity factor, in exact decimals
rounded once to cents half-even. It works invented inputs by hand and through
the public API. No code change; two open findings are recorded. No cost data
is bundled.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_cost_estimation_module_report.py --output-dir docs/reports/modules/field_development_cost_estimation
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_cost_estimation_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    if output_dir == "":
        raise ValueError("output_dir must not be empty")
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
    parser.add_argument("--output-dir", required=True)
    args = parser.parse_args()
    if not args.output_dir:
        parser.error("--output-dir must not be empty")
    build(args.output_dir)


if __name__ == "__main__":
    main()
