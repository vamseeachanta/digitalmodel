# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: stranded and deferred barrels (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("stranded_barrels.py",)
OUT = "docs/reports/modules/field_development_stranded_barrels"
CHANGES = [{
    "revision": "A", "date": "2026-12-28",
    "change": (
        "Initial module report for field_development/stranded_barrels.py: public API review of "
        "FieldRecovery, StrandedBarrels, aggregate_stranded_barrels, load_field_recoveries, "
        "ResourceCheck and reconcile_with_resource, worked by hand on two synthetic fields "
        "(stranded 25 to 85 MMbbl, 1.25 to 6.8 billion USD at 50 to 80 USD/bbl, 0.027778 to "
        "0.2125 of a 400 to 900 MMboe resource). One fix: finite inputs whose stranded volume, "
        "value or share overflows a float returned inf (F1) and now raise ValueError."
    ),
}, {
    "revision": "B", "date": "2027-01-01",
    "change": "Added the fleet intervention deferral range to the API inventory. "
              "Its volumes can overlap the field recovery gap and are reported separately.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "src/digitalmodel/common/validate.py",
    "tests/field_development/test_stranded_barrels.py",
    "tests/field_development/test_stranded_barrels_7104.py",
    "tests/field_development/test_intervention_deferral.py",
    "scripts/reports/build_field_development_stranded_barrels_module_report.py",
    "tests/reporting/test_field_development_stranded_barrels_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "FieldRecovery": ("name [text]; ooip_mmbbl [MMbbl, > 0]; observed_recovery, analog_recovery_low, "
                      "analog_recovery_high [fraction 0 to 1, low <= high]; deferred_mmbbl [MMbbl, >= 0].",
                      "One field; stranded_range_mmbbl() gives (max(low - observed, 0) OOIP, "
                      "max(high - observed, 0) OOIP)."),
    "StrandedBarrels": ("-", "Frozen result: stranded low and high [MMbbl], deferred [MMbbl], value low "
                             "and high [billion USD] and the per-field ranges."),
    "aggregate_stranded_barrels": ("fields (FieldRecovery, unique names); price_low_usd_per_bbl, "
                                   "price_high_usd_per_bbl [USD/bbl, >= 0, low <= high].",
                                   "Sums of the per-field ranges; value = volume x price / 1e3; deferred "
                                   "volume summed apart."),
    "load_field_recoveries": ("YAML path with a top-level fields list.",
                              "FieldRecovery list; YAML 1.2 decimal numbers only."),
    "InterventionDeferral": ("-", "Deferred oil [MMbbl] and gross value [billion USD], low and high."),
    "intervention_deferral": (
        "Deferred wells by nested pressure class and year, annual low and high bbl/well "
        "still deferred at the horizon, and low and high prices [USD/bbl].",
        "Multiplies each year's largest class shortfall in wells by that year's bbl/well "
        "bounds and values the totals at the corresponding prices. Count each missed job once."),
    "ResourceCheck": ("-", "Frozen result: share_low, share_high [fraction] and exceeds_resource."),
    "reconcile_with_resource": ("StrandedBarrels; resource_low_mmboe, resource_high_mmboe [MMboe, > 0, "
                                "low <= high].",
                                "share_low = stranded low / resource high; share_high = stranded high / "
                                "resource low; 1 bbl taken as 1 boe."),
}
# [H] synthetic fields chosen for arithmetic only; not real fields.
FIELDS = [("A", 500.0, 0.25, 0.30, 0.40, 0.0), ("B", 200.0, 0.45, 0.40, 0.50, 3.0)]
PRICES = (50.0, 80.0)
RESOURCE = (400.0, 900.0)


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic fields and the refused inputs."""
    from dataclasses import asdict

    from digitalmodel.field_development.stranded_barrels import (
        FieldRecovery, aggregate_stranded_barrels, reconcile_with_resource)

    def refusal(call):
        try:
            call()
            return "accepted"
        except (TypeError, ValueError) as exc:
            return f"{type(exc).__name__}: {exc}"

    fields = [FieldRecovery(*row) for row in FIELDS]
    result = aggregate_stranded_barrels(fields, *PRICES)
    check = reconcile_with_resource(result, *RESOURCE)
    stranded = asdict(result)
    stranded["per_field"] = {k: list(v) for k, v in stranded["per_field"].items()}
    return {
        "inputs": {"fields": [dict(zip(("name", "ooip_mmbbl", "observed_recovery", "analog_recovery_low",
                                        "analog_recovery_high", "deferred_mmbbl"), row)) for row in FIELDS],
                   "prices_usd_per_bbl": list(PRICES), "resource_mmboe": list(RESOURCE)},
        "stranded": stranded,
        "resource_check": asdict(check),
        "refusals": {
            "f1_value_overflow": refusal(lambda: aggregate_stranded_barrels(
                [FieldRecovery("A", 1e300, 0.0, 0.5, 1.0)], 0.0, 1e300)),
            "f1_volume_sum_overflow": refusal(lambda: aggregate_stranded_barrels(
                [FieldRecovery("A", 1e308, 0.0, 1.0, 1.0), FieldRecovery("B", 1e308, 0.0, 1.0, 1.0)], 1.0, 1.0)),
            "f1_share_overflow": refusal(lambda: reconcile_with_resource(result, 1e-320, 900.0)),
            "analog_low_above_high": refusal(lambda: FieldRecovery("A", 100.0, 0.2, 0.5, 0.4)),
            "recovery_above_one": refusal(lambda: FieldRecovery("A", 100.0, 1.2, 0.3, 0.4)),
            "duplicate_name": refusal(lambda: aggregate_stranded_barrels(fields + [fields[0]], *PRICES)),
            "price_low_above_high": refusal(lambda: aggregate_stranded_barrels(fields, 80.0, 50.0)),
            "no_fields": refusal(lambda: aggregate_stranded_barrels([], *PRICES)),
            "resource_low_above_high": refusal(lambda: reconcile_with_resource(result, 900.0, 400.0)),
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
    s, c, r = data["stranded"], data["resource_check"], data["refusals"]
    input_rows = "".join(
        f"<tr><td>{esc(f['name'])}</td><td>{f['ooip_mmbbl']:g}</td><td>{f['observed_recovery']:g}</td>"
        f"<td>{f['analog_recovery_low']:g} to {f['analog_recovery_high']:g}</td><td>{f['deferred_mmbbl']:g}</td></tr>"
        for f in data["inputs"]["fields"])
    a_low, a_high = s["per_field"]["A"]
    b_low, b_high = s["per_field"]["B"]
    result_rows = "".join(f"<tr><td>{esc(label)}</td><td>{value}</td><td>{esc(hand)}</td></tr>" for label, value, hand in (
        ("Field A stranded, low and high [MMbbl]", f"{a_low:.3f} to {a_high:.3f}", "0.05 x 500 = 25; 0.15 x 500 = 75"),
        ("Field B stranded, low and high [MMbbl]", f"{b_low:.3f} to {b_high:.3f}", "0.40 < 0.45 gives 0; 0.05 x 200 = 10"),
        ("Stranded total [MMbbl]", f"{s['stranded_low_mmbbl']:.3f} to {s['stranded_high_mmbbl']:.3f}", "25 + 0 = 25; 75 + 10 = 85"),
        ("Deferred, reported apart [MMbbl]", f"{s['deferred_mmbbl']:.3f}", "0 + 3 = 3"),
        ("Gross value [billion USD]", f"{s['value_low_busd']:.3f} to {s['value_high_busd']:.3f}", "25 x 50 / 1e3 = 1.25; 85 x 80 / 1e3 = 6.8"),
        ("Share of the resource [-]", f"{c['share_low']:.6f} to {c['share_high']:.6f}", "25 / 900 = 0.027778; 85 / 400 = 0.2125"),
        ("Exceeds the resource", f"{c['exceeds_resource']}", "85 > 400 is False")))
    refusal_rows = "".join(f"<tr><td>{esc(label)}</td><td>{esc(r[key])}</td></tr>" for label, key in (
        ("OOIP 1e300 MMbbl at 1e300 USD/bbl (F1)", "f1_value_overflow"),
        ("Two fields of 1e308 MMbbl stranded (F1)", "f1_volume_sum_overflow"),
        ("Resource low bound 1e-320 MMboe (F1)", "f1_share_overflow"),
        ("Analog low 0.5 above high 0.4", "analog_low_above_high"),
        ("Observed recovery 1.2", "recovery_above_one"),
        ("Field A listed twice", "duplicate_name"),
        ("Price low 80 above high 50", "price_low_above_high"),
        ("No fields", "no_fields"),
        ("Resource low 900 above high 400", "resource_low_above_high")))
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: stranded and deferred barrels</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: stranded and deferred barrels</h1>
<p>Stranded oil across a set of fields as a low and high range, its gross value at a price range and its share of a basin resource, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For two synthetic fields, <code>aggregate_stranded_barrels</code> returns {s['stranded_low_mmbbl']:.3f} to {s['stranded_high_mmbbl']:.3f} MMbbl stranded, {s['deferred_mmbbl']:.3f} MMbbl deferred (reported apart) and {s['value_low_busd']:.3f} to {s['value_high_busd']:.3f} billion USD gross at 50 to 80 USD/bbl. Against a 400 to 900 MMboe resource, <code>reconcile_with_resource</code> gives a share of {c['share_low']:.6f} to {c['share_high']:.6f}. Each equals the hand value in Table 4 [H, S, T].</p>
<p>One defect is fixed. Finite inputs whose stranded volume, value or share overflows a float returned inf without an error (F1); they now raise ValueError. The value is gross (no royalty, cost or discounting), and the share treats 1 bbl as 1 boe, so it is a screening check [S].</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>stranded_barrels.py</code> in <code>src/digitalmodel/field_development</code>, one of the modules issue #7104 lists as not yet in a report. The module sums, over a set of fields, the oil a current plan leaves behind against an analog recovery range (issue #894). It holds no field data; every input is the caller's [S]. Reserves classification, decline forecasts, costs and discounting are outside the module.</p>
<h2 id="s3">3. Input basis</h2>
<p>The two fields in Table 2 are synthetic, chosen for arithmetic only [H]. Field B's observed recovery lies inside its analog range, so its low gap is zero and does not offset field A. Prices are 50 and 80 USD/bbl and the resource is 400 to 900 MMboe, also synthetic.</p>
<table><thead><tr><th>Field</th><th>OOIP [MMbbl]</th><th>Observed recovery [-]</th><th>Analog recovery [-]</th><th>Deferred [MMbbl]</th></tr></thead><tbody>{input_rows}</tbody></table>
<p class="caption">Table 2. Synthetic field inputs.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For each field, stranded = max(R<sub>analog</sub> &minus; R<sub>observed</sub>, 0) &times; OOIP, once with the low and once with the high analog recovery, so the result is a range. The observed recovery is the expected ultimate recovery under the current plan, not the volume recovered to date. Deferred volume is summed apart and not added to the gap. Value is volume &times; price / 10<sup>3</sup> billion USD, low volume at the low price and high volume at the high price. The resource share is stranded low / resource high to stranded high / resource low [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Top-level public names of stranded_barrels.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>Field A: (0.30 &minus; 0.25) &times; 500 = 25 MMbbl and (0.40 &minus; 0.25) &times; 500 = 75 MMbbl. Field B: 0.40 &minus; 0.45 is negative, so the low gap is 0; (0.50 &minus; 0.45) &times; 200 = 10 MMbbl. The totals are 25 and 85 MMbbl, with 3 MMbbl deferred. Value: 25 &times; 50 / 1000 = 1.25 and 85 &times; 80 / 1000 = 6.8 billion USD. Share: 25 / 900 = 0.027778 and 85 / 400 = 0.2125; 85 MMbbl is below the 400 MMboe low bound, so the stranded range does not exceed the resource [H]. The API values are in Table 4.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_stranded_barrels_module_report.py</code> writes the hand values out independently and checks them against the API replay and the committed <a href="results.json">results.json</a>. A field B low gap allowed to go negative must fail the oracle, the report must rebuild byte for byte and the manifest digests must match [T]. <code>tests/field_development/test_stranded_barrels_7104.py</code> holds the hand case and the F1 tests; the F1 tests failed on the unfixed code (3 failed, 1 passed). The comparator is a hand calculation of the same relations; no field data are compared.</p>
<p><code>tests/field_development/test_intervention_deferral.py</code> checks the separate fleet calculation against a synthetic case where the binding pressure class changes between years [T].</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Quantity</th><th>API</th><th>Hand calculation</th></tr></thead><tbody>{result_rows}</tbody></table>
<p class="caption">Table 4. Synthetic fields through the public API against the hand calculation.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 5. Refusals from the public API.</p>
<p><a href="results.json">results.json</a> keeps the unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> The inputs were checked for finiteness but the results were not: an OOIP of 1e300 MMbbl at 1e300 USD/bbl returned an inf value, two fields of 1e308 MMbbl returned an inf total, and a 1e-320 MMboe resource bound returned an inf share. <code>aggregate_stranded_barrels</code> and <code>reconcile_with_resource</code> now raise ValueError for a non-finite result [S, T].</li>
<li>The share treats 1 bbl of oil as 1 boe of resource, so a resource quoted in oil equivalent including gas gives a lower share than an oil-only resource would [S].</li>
<li>NOT_EVALUATED: any analog recovery basis or field data (the caller's); royalty, cost and discounting of the value; overlap between the recovery gap and the deferred volume, which the module reports apart and does not reconcile.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A worked case on cited field inputs should follow once a public analog recovery set is held. The remaining #7104 groups include the layout and schematic modules, <code>benchmarks.py</code> and the subsea modules.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h2>Continual improvement</h2>
<p>Check the relation between missed interventions and oil deferred through the forecast horizon against public field histories as they become available.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: stranded and deferred barrels

The [module report](index.html) reviews
`src/digitalmodel/field_development/stranded_barrels.py`: stranded oil across a
set of fields as a low and high range, its gross value at a price range and its
share of a basin resource. It works two synthetic fields by hand and through
the public API (25 to 85 MMbbl stranded, 1.25 to 6.8 billion USD, 0.027778 to
0.2125 of a 400 to 900 MMboe resource). It fixes F1 (a stranded volume, value
or share that overflowed a float returned inf).

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_stranded_barrels_module_report.py --output-dir docs/reports/modules/field_development_stranded_barrels
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_stranded_barrels_module_report.py` checks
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
