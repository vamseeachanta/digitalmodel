# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: CAPEX and OPEX screening estimators (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("capex_estimator.py", "opex_estimator.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-27",
    "change": (
        "Initial module report for field_development/capex_estimator.py and "
        "opex_estimator.py: public API review and eight synthetic cases worked by hand "
        "(host and tieback CAPEX, OPEX capacity and age factors). F1 is fixed: "
        "estimate_opex now coerces a host-type string as estimate_capex does, where it "
        "raised AttributeError (KeyError for an unknown name). No published value changes; "
        "four open findings are recorded."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    f"{PACKAGE}/_money_year.py",
    "scripts/reports/build_field_development_cost_estimators_module_report.py",
    "tests/reporting/test_field_development_cost_estimators_module_report.py",
    "tests/field_development/test_opex_host_type_coercion.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "CAPEXEstimate": ("-", "Host type, low, base and high CAPEX [USD bn] and the basis text."),
    "reference_capex_range": ("HostType.", "Unscaled low and high table CAPEX [USD bn, 2024 basis]."),
    "estimate_capex": ("HostType, capacity [bopd], water depth [m], tieback distance [km], money_year.",
                       "CAPEXEstimate [USD bn]."),
    "OPEXEstimate": ("-", "Host type, low, base and high OPEX [USD MM/yr], base OPEX per barrel [USD/bbl] and the basis text."),
    "estimate_opex": ("HostType, capacity [bopd], field age [y], money_year.", "OPEXEstimate [USD MM/yr]."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; no real field or facility.
CAPEX_CASES = [
    {"case": "C1", "host_type": "TLP", "capacity_bopd": 100000, "water_depth_m": 900, "tieback_km": None},
    {"case": "C2", "host_type": "Semi", "capacity_bopd": 50000, "water_depth_m": 2500, "tieback_km": None},
    {"case": "C3", "host_type": "Subsea_Tieback", "capacity_bopd": 100000, "water_depth_m": 500, "tieback_km": 15},
    {"case": "C4", "host_type": "Subsea_Tieback", "capacity_bopd": 200000, "water_depth_m": 500, "tieback_km": 30},
]
OPEX_CASES = [
    {"case": "O1", "host_type": "FPSO", "capacity_bopd": 100000, "field_age_y": 5},
    {"case": "O2", "host_type": "TLP", "capacity_bopd": 50000, "field_age_y": 0},
    {"case": "O3", "host_type": "Spar", "capacity_bopd": 100000, "field_age_y": 15},
    {"case": "O4", "host_type": "Subsea_Tieback", "capacity_bopd": 100000, "field_age_y": 5.5},
]


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic cases, with host types given as strings."""
    from digitalmodel.field_development.capex_estimator import estimate_capex, reference_capex_range
    from digitalmodel.field_development.concept_selection import HostType
    from digitalmodel.field_development.opex_estimator import estimate_opex

    capex = {}
    for c in CAPEX_CASES:
        e = estimate_capex(c["host_type"], c["capacity_bopd"], c["water_depth_m"], c["tieback_km"])
        capex[c["case"]] = {"host_type": e.host_type.value, "low_usd_bn": e.low_usd_bn,
                            "base_usd_bn": e.base_usd_bn, "high_usd_bn": e.high_usd_bn, "basis": e.basis}
    opex = {}
    for c in OPEX_CASES:
        e = estimate_opex(c["host_type"], c["capacity_bopd"], c["field_age_y"])
        opex[c["case"]] = {"host_type": e.host_type.value, "low_usd_mm_per_yr": e.low_usd_mm_per_yr,
                           "base_usd_mm_per_yr": e.base_usd_mm_per_yr,
                           "high_usd_mm_per_yr": e.high_usd_mm_per_yr,
                           "opex_per_bbl_usd": e.opex_per_bbl_usd, "basis": e.basis}
    reference = {h.value: list(reference_capex_range(h)) for h in HostType}
    return {"inputs": {"capex": CAPEX_CASES, "opex": OPEX_CASES},
            "capex": capex, "opex": opex, "reference_capex_range_usd_bn": reference}


def public_names():
    """Top-level public classes and functions of the core modules, in file order."""
    names = []
    for module in CORE:
        tree = ast.parse((ROOT / PACKAGE / module).read_text(encoding="utf-8"))
        names += [n.name for n in tree.body
                  if isinstance(n, (ast.FunctionDef, ast.ClassDef)) and not n.name.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the core modules' public definitions."""
    names = public_names()
    if set(names) != set(INVENTORY) or len(names) != len(INVENTORY):
        raise ValueError("Public API inventory has drifted from the core modules")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def none(value):
    return "None" if value is None else str(value)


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
    capex_inputs = "".join(
        f"<tr><td>{c['case']}</td><td>{esc(c['host_type'])}</td><td>{c['capacity_bopd']}</td>"
        f"<td>{c['water_depth_m']}</td><td>{none(c['tieback_km'])}</td></tr>" for c in CAPEX_CASES)
    opex_inputs = "".join(
        f"<tr><td>{c['case']}</td><td>{esc(c['host_type'])}</td><td>{c['capacity_bopd']}</td>"
        f"<td>{c['field_age_y']}</td></tr>" for c in OPEX_CASES)
    capex_rows = "".join(
        f"<tr><td>{k}</td><td>{esc(v['host_type'])}</td><td>{v['low_usd_bn']:.3f}</td>"
        f"<td>{v['base_usd_bn']:.3f}</td><td>{v['high_usd_bn']:.3f}</td></tr>" for k, v in data["capex"].items())
    opex_rows = "".join(
        f"<tr><td>{k}</td><td>{esc(v['host_type'])}</td><td>{v['low_usd_mm_per_yr']:.2f}</td>"
        f"<td>{v['base_usd_mm_per_yr']:.2f}</td><td>{v['high_usd_mm_per_yr']:.2f}</td>"
        f"<td>{v['opex_per_bbl_usd']:.2f}</td></tr>" for k, v in data["opex"].items())
    c2, c4, o2, o3 = data["capex"]["C2"], data["capex"]["C4"], data["opex"]["O2"], data["opex"]["O3"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: CAPEX and OPEX screening estimators</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: CAPEX and OPEX screening estimators</h1>
<p>Low, base and high CAPEX for floating hosts and subsea tiebacks, and annual OPEX with capacity and field-age factors, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic 50,000 bopd semi-submersible in 2500 m, the base CAPEX is {c2['base_usd_bn']:.3f} USD bn: 7.0 × 0.5<sup>0.6</sup> × 1.15 [H, S]. A 30 km tieback at 200,000 bopd has a base CAPEX of {c4['base_usd_bn']:.3f} USD bn. A 15-year-old Spar at 100,000 bopd has a base OPEX of {o3['base_usd_mm_per_yr']:.2f} USD MM/yr: 175 × 1.025<sup>10</sup>. Every value agrees with the hand calculation in section 5 to the module's rounding [T]. All table values are screening assumptions on a 2024 basis and are not sourced; this report checks the arithmetic, not the cost levels.</p>
<p>One defect was found and fixed (F1): <code>estimate_opex</code> raised AttributeError for a host-type string such as <code>"TLP"</code>, and KeyError for an unknown name, while <code>estimate_capex</code> accepts the string and raises ValueError for an unknown name. It now coerces the same way. No published value changes. Four open findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>capex_estimator.py</code> and <code>opex_estimator.py</code> in <code>src/digitalmodel/field_development</code>, one of the follow-up groups listed for issue #7104. The money-year restatement in <code>_money_year.py</code> is reviewed in <a href="../field_development_economics/index.html">the economics report</a>; every case here uses <code>money_year=None</code>, factor 1.0 [S]. <code>cost_estimation.py</code> (cited topsides cost) is not covered here.</p>
<h2 id="s3">3. Input basis</h2>
<p>All cases are synthetic and chosen for clean hand arithmetic [H]. Host types are passed as strings, which also exercises F1. O4 has a non-integer field age, which the code accepts (F4).</p>
<table><thead><tr><th>Case</th><th>Host type</th><th>Capacity [bopd]</th><th>Water depth [m]</th><th>Tieback distance [km]</th></tr></thead><tbody>{capex_inputs}</tbody></table>
<p class="caption">Table 2. Synthetic CAPEX inputs [H].</p>
<table><thead><tr><th>Case</th><th>Host type</th><th>Capacity [bopd]</th><th>Field age [y]</th></tr></thead><tbody>{opex_inputs}</tbody></table>
<p class="caption">Table 3. Synthetic OPEX inputs [H].</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>CAPEX, floating hosts: table value (low, base, high) at 100,000 bopd and 1500 m, times (Q / 100,000)<sup>0.6</sup>, times 1 + 0.00015 × max(0, d − 1500), rounded to 0.001 USD bn [S]. CAPEX, tiebacks: (0.10, 0.35, 0.50) USD bn below 10 km; linear to (0.50, 0.85, 1.20) at 20 km; beyond 20 km, 0.012, 0.020 and 0.028 USD bn per km; the band is rounded to 0.001, then multiplied by (Q / 100,000)<sup>0.4</sup> and rounded again. Water depth is not applied [S]. OPEX: table value at 100,000 bopd and age 5, times (Q / 100,000)<sup>0.7</sup>, times the age factor max(0.85, 1 − 0.03 (5 − a)) for a ≤ 5 and 1.025<sup>a − 5</sup> above, rounded to 0.01 USD MM/yr. OPEX per barrel is the rounded base divided by 365 Q [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Top-level public names of capex_estimator.py and opex_estimator.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>C2: (50,000 / 100,000)<sup>0.6</sup> = 0.659754 and 1 + 0.00015 × 1000 = 1.15, so the product is 0.758717. Low 4 × 0.758717 = 3.035, base 7 × 0.758717 = 5.311, high 10 × 0.758717 = 7.587 USD bn [H].</p>
<p>C3: 15 km is halfway between the bands, so the band is (0.30, 0.60, 0.85) USD bn at 100,000 bopd [H]. C4: 10 km beyond 20 km gives (0.50 + 0.12, 0.85 + 0.20, 1.20 + 0.28) = (0.62, 1.05, 1.48); 2<sup>0.4</sup> = 1.319508 gives (0.818, 1.385, 1.953) USD bn [H].</p>
<p>O2: 0.5<sup>0.7</sup> = 0.615572 and the age factor at year 0 is 0.85, so the product is 0.523236. Base 160 × 0.523236 = 83.72 USD MM/yr, and 83.72 × 10<sup>6</sup> / (50,000 × 365) = {o2['opex_per_bbl_usd']:.2f} USD/bbl [H]. O3: 1.025<sup>10</sup> = 1.280085, so the base is 175 × 1.280085 = 224.01 USD MM/yr [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_cost_estimators_module_report.py</code> writes the scaling rules out independently of the module and checks every case against the API replay and the committed <a href="results.json">results.json</a>, with C2, C4, O2 and O3 also as written-out numbers. A perturbed value must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_opex_host_type_coercion.py</code> pins F1 [T]. The comparator is a hand calculation of the same rules; no published cost benchmark is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Case</th><th>Host type</th><th>Low [USD bn]</th><th>Base [USD bn]</th><th>High [USD bn]</th></tr></thead><tbody>{capex_rows}</tbody></table>
<p class="caption">Table 5. CAPEX from estimate_capex, 2024 basis.</p>
<table><thead><tr><th>Case</th><th>Host type</th><th>Low [USD MM/yr]</th><th>Base [USD MM/yr]</th><th>High [USD MM/yr]</th><th>Base per barrel [USD/bbl]</th></tr></thead><tbody>{opex_rows}</tbody></table>
<p class="caption">Table 6. OPEX from estimate_opex, 2024 basis.</p>
<p><a href="results.json">results.json</a> keeps the API outputs, the basis strings and <code>reference_capex_range</code> for every host type.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>estimate_opex("TLP", ...)</code> found the table row, because <code>HostType</code> is a string enum, and then raised AttributeError at <code>host_type.value</code>; <code>"Barge"</code> raised KeyError. It now calls <code>HostType(host_type)</code> as <code>estimate_capex</code> does [S, T].</li>
<li><b>F2, open.</b> The tieback band is rounded to 0.001 USD bn before the capacity factor is applied, and the result is rounded again. The double rounding can move the last digit [S].</li>
<li><b>F3, open.</b> Below 10 km the tieback CAPEX does not depend on distance: a 0 km and a 9.9 km tieback cost the same [S].</li>
<li><b>F4, open.</b> <code>field_age_years</code> is documented as an integer but any finite non-negative number is accepted; O4 at 5.5 years uses 1.025<sup>0.5</sup> [S].</li>
<li><b>F5, open.</b> The tieback OPEX per barrel divides the incremental tieback OPEX by the tieback's own capacity. It is not comparable with a host's per-barrel figure [S].</li>
<li>NOT_EVALUATED: the cost levels and exponents themselves (screening assumptions, not sourced), and the money-year restatement with the worldenergydata index.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A cited source should replace each table value and exponent before any figure is used outside screening. F2 should be settled by rounding once, with a test. The remaining #7104 groups include <code>cost_estimation.py</code> and the concept-selection modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: CAPEX and OPEX screening estimators

The [module report](index.html) reviews
`src/digitalmodel/field_development/capex_estimator.py` and `opex_estimator.py`:
low, base and high CAPEX for floating hosts and subsea tiebacks, and annual
OPEX with capacity and field-age factors. It works eight synthetic cases by
hand and through the public API. One defect is fixed (F1, a host-type string
in `estimate_opex`); four open findings are recorded. The cost levels are
screening assumptions, not sourced.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_cost_estimators_module_report.py --output-dir docs/reports/modules/field_development_cost_estimators
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_cost_estimators_module_report.py` checks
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
