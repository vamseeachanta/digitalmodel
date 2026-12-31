# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field development economics and money-year report (#7104)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("economics.py", "_money_year.py")
REPORT = "docs/reports/modules/field_development_economics"
CHANGES = [{
    "revision": "A", "date": "2026-12-26",
    "change": (
        "Charge outstanding capital at shutdown for a one-year life. Previously the "
        "last 20% was omitted. Reject invalid inputs, missing NPV, failed tax "
        "calculations and unusable index factors. Identify pre-tax results."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "Keep NPV when capital is never recovered. Accept NumPy integer field lives "
        "and zero shape for exponential and linear decline. Use the Norwegian tax total "
        "once and require an annual USD participation schedule for the Brazil tax screen."
    ),
}, {
    "revision": "C", "date": "2026-12-27",
    "change": "Distinguish capital paid through shutdown from capital passed to the fiscal calculator.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    f"{PACKAGE}/production_profile.py",
    "scripts/reports/build_field_development_economics_module_report.py",
    "tests/reporting/test_field_development_economics_module_report.py",
    "tests/field_development/test_economics_screen_7104.py",
    "tests/field_development/test_economics.py",
    "tests/field_development/test_cost_money_year.py",
    "tests/field_development/test_economics_schedule_money_year.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
REFERENCES = {
    "H": "Synthetic assumptions and hand calculation in section 5, revision A.",
    "S": "economics.py and _money_year.py at the source digests in the manifest.",
    "T": "Hand calculations and regression tests listed in the manifest.",
    "P": ("NumPy Financial 1.0.0, npv and irr, Notes and Examples. "
          "https://github.com/numpy/numpy-financial/blob/v1.0.0/numpy_financial/_financial.py"),
}
INVENTORY = {
    "DeclineType": ("Production model", "Linear, exponential, hyperbolic or harmonic"),
    "FiscalRegime": ("Jurisdiction selector", "Optional calculator selection"),
    "AnnualPrices": ("USD/bbl, USD/Mcf, retained fraction", "One year of sales inputs"),
    "EconomicsInput": ("Depth [m], capacity [bbl/d], life [y], costs and annual rates", "Screening case"),
    "CostEstimates": ("Capital and abandonment [USD MM], operations [USD MM/y]", "Amounts and cost basis"),
    "EvaluationMetrics": ("Annual flows and rate", "NPV [USD MM], rates and payback [y] where defined"),
    "EconomicsResult": ("Field, regime, costs and metrics", "Screen with fiscal basis"),
    "internal_rates_of_return": ("Signed periodic amounts", "Distinct real rates above −1"),
    "select_internal_rate": ("Candidate rates", "Selected and other rates, or error on ambiguity"),
    "evaluate_economics": ("EconomicsInput", "EconomicsResult, pre-tax if fiscal module or Brazil schedule absent"),
    "build_economics_schedule": ("Case, optional amounts [USD MM] and money year", "Pre-tax USD and tCO₂ by year"),
    "carbon_sensitivity": ("Case, discount rate and USD/tCO₂ grid", "External NPV curve"),
    "DeclineSensitivityResult": ("Sweep outputs", "Rate grid, NPVs [USD MM] and optional crossing"),
    "decline_sensitivity": ("Case, model, rates [/y] and discount rate", "First bracketed zero or exact root"),
    "Restatement": ("Multiplier and index evidence", "Basis text and availability flag"),
    "restatement": ("Optional calendar year", "Restatement, with extrapolation refused"),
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
    """Use the local pre-tax path even when optional providers are installed."""
    import numpy as np

    from digitalmodel.field_development import economics as ec
    from digitalmodel.field_development._money_year import HELD_BASIS_YEAR, restatement

    # [H] Assumed values in held-year units. No market observations.
    inputs = dict(
        field_name="Synthetic", host_type="TLP", water_depth_m=1000,
        production_capacity_bopd=1e6 / 365, oil_price_usd_per_bbl=12,
        opex_usd_per_bbl=2, capex_usd_mm=10, abex_usd_mm=1,
        fiscal_regime=ec.FiscalRegime.US, discount_rate=0.1,
        decline_type=ec.DeclineType.HARMONIC, decline_rate=1,
    )
    cases = []
    for years in (1, 2):
        case = ec.EconomicsInput(field_life_years=years, **inputs)
        flows = ec._build_annual_cashflows(
            case, case.capex_usd_mm, ec._estimate_opex_mm_per_yr(case), case.abex_usd_mm
        )
        metrics = ec._numpy_financial_metrics(flows, case.discount_rate)
        margin = metrics["npv"]
        cases.append({
            "life_years": years, "cashflows_usd_mm": flows.tolist(),
            "npv_usd_mm": margin, "irr": round(metrics["irr_annual"], 12),
            "decision": "Below limit" if margin < 0 else "At or above limit",
            "source": "H, S",
        })

    # [P] NumPy Financial 1.0.0, npv and irr, Examples (first example each).
    npv_flows = [-40000, 5000, 8000, 12000, 30000]
    irr_flows = [-100, 39, 59, 55, 20]
    npv = ec._numpy_financial_metrics(np.array(npv_flows), 0.08)["npv"]
    irr, _ = ec.select_internal_rate(ec.internal_rates_of_return(irr_flows))
    return {
        "assumed_inputs": inputs, "limit_usd_mm": 0, "cases": cases,
        "money_year": {"basis": HELD_BASIS_YEAR, "factor": restatement(None).factor,
                       "index_adjustment": "NOT_EVALUATED", "source": "S"},
        "published": {
            "npv": {"flows": npv_flows, "rate": 0.08, "computed": npv, "reference": 3065.22267},
            "irr": {"flows": irr_flows, "computed": round(irr, 12), "reference": 0.28095},
        },
        "references": REFERENCES,
    }


def check(data):
    """Stop publication on a changed sign, invalid number or missed reference."""
    def require(actual, expected, tolerance=1e-10):
        if (type(actual) not in (float, int)
                or not math.isclose(actual, expected, rel_tol=0, abs_tol=tolerance)):
            raise ValueError(f"Expected {expected}, got {actual!r}")

    require(data["money_year"]["factor"], 1)
    require(data["limit_usd_mm"], 0)
    for case, flows in zip(data["cases"], ([-3, 2], [-3, 5, 2]), strict=True):
        for actual, expected in zip(case["cashflows_usd_mm"], flows, strict=True):
            require(actual, expected)
        npv = sum(cf / 1.1**t for t, cf in enumerate(flows))
        require(case["npv_usd_mm"], npv)
        require(case["irr"], -1 / 3 if len(flows) == 2 else 1)
        if case["decision"] != ("Below limit" if npv < 0 else "At or above limit"):
            raise ValueError("Decision disagrees with cash flows")
    for item in data["published"].values():
        require(item["computed"], item["reference"], 5e-6)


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
    short, extended = data["cases"]
    cases = "".join(
        f"<tr><td>{c['life_years']}</td><td>{esc(str(c['cashflows_usd_mm']))}</td>"
        f"<td>{c['npv_usd_mm']:+.6f}</td><td>{c['irr']:.4%}</td>"
        f"<td>{esc(c['decision'])}</td><td>[H, S]</td></tr>" for c in data["cases"])
    published = "".join(
        f"<tr><td>{name.upper()}</td><td>{esc(str(p['flows']))}</td>"
        f"<td>{p['computed']:.8f}</td><td>{p['reference']:.5f}</td><td>[P]</td></tr>"
        for name, p in data["published"].items())
    refs = "".join(f"<li>[{key}] {esc(value)}</li>" for key, value in REFERENCES.items())
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Field development economics | Capital recovery at shutdown</title><style>{brand}\n{layout}
pre, code, td, li {{ overflow-wrap: anywhere; white-space: normal; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Field development economics</h1>
<p>Synthetic field · Capital recovery at shutdown · Revision {CHANGES[-1]['revision']} · {CHANGES[-1]['date']} · Digital Model Project · Draft for review</p></header>
<nav aria-label="Report sections"><a href="#s1">Decision</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p><strong>Reject the one-year case on pre-tax value.</strong> At a 10% annual discount rate its net present value (NPV) is {short['npv_usd_mm']:+.6f} million USD against an assumed zero limit. Extending production for a second year raises the margin to {extended['npv_usd_mm']:+.6f} million USD [H, S]. The investment decision remains open because tax and field data are not established.</p>
<p>Screening result. Verify with a qualified engineer before use.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>Change</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Calculation and report revisions.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The review covers <code>field_development/economics.py</code> and <code>_money_year.py</code>. It asks whether discounted production covers capital, operating and abandonment charges. The builder runs the local annual cash-flow and NumPy routines to keep the fiscal basis fixed. The regression tests also exercise the public evaluator and the schedule bridge [T]. See the <a href="../field_development/index.html">production profile</a> and <a href="../field_development_timeline/index.html">timeline</a> reports for separate questions.</p>
<h2 id="s3">3. Input basis</h2>
<p>The same assumed TLP at 1,000 m produces 1,000,000/365 bbl/day at plateau. All amounts use assumed 2024 USD. Synthetic oil revenue and operating cost per barrel are 12 and 2 USD respectively. Initial capital totals 10 million USD. Abandonment costs 1 million USD at shutdown. Gas, carbon charges and tax are excluded. The US selector supplies no fiscal evidence [H].</p>
<p>Only field life varies. Harmonic decline at 1 per year follows a plateau of max(1, floor(0.6 × life)) years. Both cases have one plateau year [H, S].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Discount each year-end net flow by (1 + rate) raised to its year number. Year zero enters in full. The internal rate of return (IRR) sets this sum to zero [P]. The engine keeps distinct roots above −1. If several exist, selection requires a single nonnegative root within numerical tolerance [S]. NPV governs this screen [H].</p>
<table><thead><tr><th>Public name</th><th>Input or role</th><th>Output or rule</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 2. Public definitions in the reviewed files [S]. MM denotes millions.</p>
<h2 id="s5">5. Worked example</h2>
<p>At plateau the net operating inflow is 1 × (12 − 2) = 10 million USD. The assumed capital payments are 30%, 50% and 20% in years 0, 1 and 2 [H, S]. The assumed settlement rule brings the outstanding 20% forward if shutdown occurs in year 1.</p>
<p><strong>One year.</strong> Pay 3 at time zero and 7 at shutdown. After abandonment the final flow is 10 − 7 − 1 = 2. NPV = −3 + 2/1.1 = −1.181818 million USD. IRR = 2/3 − 1. Omitting the last 2 of capital gave −3 + 4/1.1 = +0.636364 million USD and reversed the decision [H, T].</p>
<p><strong>Two years.</strong> Year 1 returns 10 − 5 = 5. Year 2 produces at 1/(1 + 1) of plateau and returns 5 − 2 − 1 = 2. NPV = −3 + 5/1.1 + 2/1.1² = +3.198347 million USD. At a rate of 100%, −3 + 5/2 + 2/4 = 0 [H, T].</p>
<p><strong>Money year.</strong> With no adjustment the held-year factor is {data['money_year']['factor']:.1f}. Supplied costs remain as given. For a separate assumed index ratio of 1.25, a 2024 benchmark of 4 billion USD becomes 4 × 1.25 = 5 billion USD in 2026 [T]. The ratio is a test input. Actual escalation is NOT_EVALUATED.</p>
<h2 id="s6">6. Independent checks</h2>
<p>The first published NPV example discounts USD at 8% per period. The IRR example uses the same period spacing and gives a fractional rate. The absolute tolerance is half the last published decimal place (0.000005) [P, T].</p>
<table><thead><tr><th>Metric</th><th>Cash flows from time zero</th><th>Engine</th><th>Published</th><th>Source</th></tr></thead><tbody>{published}</tbody></table>
<p class="caption">Table 3. External arithmetic checks [P]. Field performance is not established by these examples.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Life [y]</th><th>Flows [USD MM]</th><th>NPV margin [USD MM]</th><th>Annual IRR</th><th>NPV vs zero</th><th>Source</th></tr></thead><tbody>{cases}</tbody></table>
<p class="caption">Table 4. Pre-tax results at 10% [H, S]. Calculations use full precision. The record rounds IRR to 12 decimals [T].</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul><li>Capital [S, T]. The cash flows and USD schedule include all capital through shutdown. The fiscal calculator skips years without revenue and excludes the initial 3 million USD in both cases. Including abandonment, it receives 8 million USD in the one-year case and 5 then 3 million USD in the two-year case. An invalid fiscal charge or missing NPV stops evaluation. Missing fiscal modules leave the result explicitly pre-tax.</li>
<li>Fixed [S, T]. The one-year case closes with a cumulative loss of 1 million USD. Payback is absent. NPV and IRR remain defined. A stream without both positive and negative flows has no modified IRR.</li>
<li>Fiscal screens [S, T]. Norway uses the provider’s total tax once. Brazil remains pre-tax without an explicit annual USD participation schedule. The illustrative concession screen does not establish quarterly liability.</li>
<li>Fixed [S, T]. Numeric inputs reject booleans, text and nonfinite values. None is reserved for omitted optional inputs. The assumed index interface range is 1970 to 2040 even when the provider is absent. An actual adjustment needs a positive finite factor and covered years. An unavailable index cannot relabel benchmark costs in a schedule.</li>
<li>Open [S]. An automatically fitted decline can exceed recoverable volume if plateau production already exhausts the target. These cases specify decline directly.</li>
<li>NOT_EVALUATED. Live index data, fiscal regimes, external carbon curves and calibrated project costs. No governing standard edition or regulatory clause is established for this synthetic decision. No licensed solver was used.</li></ul>
<h2 id="s9">9. Way forward</h2>
<p>Confirm the contract payment dates, recoverable volume, cost basis and jurisdiction before comparing after-tax cases. The cost estimator review remains a separate item under #7104.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>{refs}</ul>
<p><a href="results.json">Numbers and sources</a> · <a href="changes.json">Revisions</a> · <a href="manifest.json">Manifest</a> · <a href="README.md">Rebuild instructions</a></p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Field development economics

The [module report](index.html) reviews `economics.py` and `_money_year.py`.
It compares one and two producing years, checks capital recovery at shutdown
and reproduces the NumPy Financial 1.0.0 NPV and IRR examples.
Inputs are synthetic and assumed. Tax and actual escalation are NOT_EVALUATED.

Rebuild from the repository root with the project environment.

```sh
uv run --frozen python scripts/reports/build_field_development_economics_module_report.py
```

Run `tests/reporting/test_field_development_economics_module_report.py` to
check the [numbers](results.json), revision history, manifest and byte reproduction.
See the [module index](../README.md) for related reports.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    data = calculate()
    check(data)
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "references": REFERENCES,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, default=ROOT / REPORT)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
