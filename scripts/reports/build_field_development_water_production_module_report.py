# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: conditional water and liquid rates (#7104)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/field_development"
CORE = ("water_production.py",)
OUT = "docs/reports/modules/field_development_water_production"
CHANGES = [{
    "revision": "A", "date": "2026-12-29",
    "change": (
        "Initial module report for field_development/water_production.py: public API review of "
        "WaterProductionRates, water_rates_at_time and water_volume, worked by hand on one synthetic "
        "well (1,000 bbl/day plateau) and a watercut rising linearly from 0 to 0.5 over 1 MMbbl of "
        "oil: watercut 0.15, water 176.471 and liquid 1,176.471 bbl/day at 300 days; water volume "
        "386,294.361 bbl over the curve and 172,944.473 bbl from 0.25 to 0.75 MMbbl. No defect "
        "found; no code change."
    ),
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "src/digitalmodel/field_development/production_schedule.py",
    "tests/field_development/test_water_production.py",
    "scripts/reports/build_field_development_water_production_module_report.py",
    "tests/reporting/test_field_development_water_production_module_report.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "WaterProductionRates": ("-", "Frozen result: cumulative_oil_bbl [bbl], oil_rate_bbl_per_day, "
                                  "water_rate_bbl_per_day, liquid_rate_bbl_per_day [bbl/day] and "
                                  "watercut_fraction [water / liquid, 0 to < 1]."),
    "water_rates_at_time": ("time_days [day]; wells (WellSchedule); watercut_knots [(cumulative oil bbl, "
                            "watercut fraction)], volumes strictly increasing, 0 <= f < 1, at least two.",
                            "Field oil rate and cumulative oil from production_schedule; f linear in "
                            "cumulative oil between knots; q_w = q_o f / (1 - f); q_l = q_o + q_w."),
    "water_volume": ("start_oil_bbl, end_oil_bbl [bbl, inside the curve, start <= end]; watercut_knots.",
                     "Water volume [bbl] = integral of f / (1 - f) dN, per segment "
                     "(right - left) x (log1p(|b - a| / (1 - max(a, b))) / |b - a| - 1)."),
}
# [H] synthetic well and watercut curve chosen for arithmetic only; not field data.
WELL = {"start_day": 0.0, "ramp_duration_days": 0.0, "plateau_duration_days": 1000.0,
        "plateau_rate_bbl_per_day": 1000.0, "decline_rate_per_day": 0.001}
KNOTS = [(0.0, 0.0), (1.0e6, 0.5)]
TIME_DAYS = 300.0
PARTIAL = (2.5e5, 7.5e5)
FLAT = [(0.0, 0.2), (1.0e5, 0.2)]
FALLING = [(0.0, 0.5), (1.0e6, 0.0)]


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic well and curve, and on refused inputs."""
    from dataclasses import asdict

    from digitalmodel.field_development.production_schedule import WellSchedule
    from digitalmodel.field_development.water_production import water_rates_at_time, water_volume

    def refusal(call):
        try:
            call()
            return "accepted"
        except (TypeError, ValueError) as exc:
            return f"{type(exc).__name__}: {exc}"

    well = WellSchedule(**WELL)
    return {
        "inputs": {"well": WELL, "watercut_knots": [list(k) for k in KNOTS], "time_days": TIME_DAYS,
                   "partial_interval_bbl": list(PARTIAL), "flat_knots": [list(k) for k in FLAT],
                   "falling_knots": [list(k) for k in FALLING]},
        "rates": asdict(water_rates_at_time(TIME_DAYS, [well], KNOTS)),
        "volumes": {
            "whole_curve_bbl": water_volume(0.0, 1.0e6, KNOTS),
            "partial_bbl": water_volume(*PARTIAL, KNOTS),
            "flat_bbl": water_volume(0.0, 1.0e5, FLAT),
            "falling_bbl": water_volume(0.0, 1.0e6, FALLING),
            "empty_interval_bbl": water_volume(5.0e5, 5.0e5, KNOTS),
        },
        "refusals": {
            "watercut_one": refusal(lambda: water_volume(0.0, 1.0, [(0.0, 0.0), (1.0, 1.0)])),
            "volumes_not_increasing": refusal(lambda: water_volume(0.0, 1.0, [(1.0, 0.1), (1.0, 0.2)])),
            "one_knot": refusal(lambda: water_volume(0.0, 0.0, [(0.0, 0.1)])),
            "boolean_knot": refusal(lambda: water_volume(0.0, 1.0, [(0.0, True), (1.0, 0.2)])),
            "cumulative_beyond_curve": refusal(lambda: water_rates_at_time(
                TIME_DAYS, [well], [(0.0, 0.0), (1.0e5, 0.5)])),
            "interval_beyond_curve": refusal(lambda: water_volume(0.0, 2.0e6, KNOTS)),
            "interval_reversed": refusal(lambda: water_volume(7.5e5, 2.5e5, KNOTS)),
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
    q, v, r = data["rates"], data["volumes"], data["refusals"]
    result_rows = "".join(f"<tr><td>{esc(label)}</td><td>{value}</td><td>{esc(hand)}</td></tr>" for label, value, hand in (
        ("Cumulative oil at 300 days [bbl]", f"{q['cumulative_oil_bbl']:.3f}", "1000 x 300 = 300,000"),
        ("Oil rate [bbl/day]", f"{q['oil_rate_bbl_per_day']:.3f}", "plateau 1,000"),
        ("Watercut [-]", f"{q['watercut_fraction']:.6f}", "0.5 x 300,000 / 1,000,000 = 0.15"),
        ("Water rate [bbl/day]", f"{q['water_rate_bbl_per_day']:.3f}", "1000 x 0.15 / 0.85 = 176.471"),
        ("Liquid rate [bbl/day]", f"{q['liquid_rate_bbl_per_day']:.3f}", "1000 + 176.471 = 1,176.471"),
        ("Water volume, 0 to 1 MMbbl [bbl]", f"{v['whole_curve_bbl']:.3f}", "2e6 (ln 2 - 0.5) = 386,294.361"),
        ("Water volume, 0.25 to 0.75 MMbbl [bbl]", f"{v['partial_bbl']:.3f}",
         "2e6 [(-0.375 - ln 0.625) - (-0.125 - ln 0.875)] = 172,944.473"),
        ("Water volume, flat 0.2 over 0.1 MMbbl [bbl]", f"{v['flat_bbl']:.3f}", "1e5 x 0.2 / 0.8 = 25,000"),
        ("Water volume, falling 0.5 to 0 over 1 MMbbl [bbl]", f"{v['falling_bbl']:.3f}",
         "the mirror of the rising curve: 386,294.361"),
        ("Water volume, empty interval [bbl]", f"{v['empty_interval_bbl']:.3f}", "0")))
    refusal_rows = "".join(f"<tr><td>{esc(label)}</td><td>{esc(r[key])}</td></tr>" for label, key in (
        ("Watercut 1.0 at a knot", "watercut_one"),
        ("Two knots at the same volume", "volumes_not_increasing"),
        ("One knot", "one_knot"),
        ("Boolean watercut", "boolean_knot"),
        ("Cumulative oil 300,000 bbl beyond a 100,000 bbl curve", "cumulative_beyond_curve"),
        ("Interval to 2 MMbbl beyond a 1 MMbbl curve", "interval_beyond_curve"),
        ("Interval start above end", "interval_reversed")))
    page = f"""<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: conditional water and liquid rates</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: conditional water and liquid rates</h1>
<p>Water and liquid rates and water volumes from a scheduled oil profile and a watercut table supplied by the caller, through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For one synthetic well on a 1,000 bbl/day plateau and a watercut rising linearly from 0 to 0.5 over 1 MMbbl of oil, <code>water_rates_at_time</code> at 300 days returns a watercut of {q['watercut_fraction']:.6f}, water {q['water_rate_bbl_per_day']:.3f} bbl/day and liquid {q['liquid_rate_bbl_per_day']:.3f} bbl/day. <code>water_volume</code> returns {v['whole_curve_bbl']:.3f} bbl over the whole curve and {v['partial_bbl']:.3f} bbl from 0.25 to 0.75 MMbbl. Each equals the closed-form hand value in Table 3 to 1e-12 relative [H, S, T].</p>
<p>No defect was found and no code changed. The watercut table is the caller's; the module does not forecast water [S].</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>This report covers <code>water_production.py</code> in <code>src/digitalmodel/field_development</code>, one of the modules issue #7104 lists as not yet in a report. The module turns a field oil schedule from <code>production_schedule.py</code> and a watercut table against cumulative oil into water and liquid rates, and integrates water volume over a cumulative-oil interval [S]. Oil and water volumes must share one volume basis; formation volume factors, gas and injection are outside the module.</p>
<h2 id="s3">3. Input basis</h2>
<p>One well: start at day 0, no ramp, a 1,000-day plateau at 1,000 bbl/day (decline 0.001 per day after the plateau, not reached here). Watercut knots (0 bbl, 0) and (1,000,000 bbl, 0.5). A flat curve at 0.2 over 100,000 bbl and the falling mirror (0.5 to 0) check the constant and decreasing segment forms. All inputs are synthetic, chosen for arithmetic only [H]; <a href="results.json">results.json</a> holds them.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Watercut f is water over total liquid, so q<sub>w</sub> = q<sub>o</sub> f / (1 &minus; f) and q<sub>l</sub> = q<sub>o</sub> + q<sub>w</sub>. Between knots f is linear in cumulative oil N, neither clamped nor extrapolated. Water volume is the integral of f / (1 &minus; f) dN; on a segment where f runs from a to b it is (N<sub>2</sub> &minus; N<sub>1</sub>) [ln((1 &minus; min) / (1 &minus; max)) / |b &minus; a| &minus; 1], written with log1p, and (N<sub>2</sub> &minus; N<sub>1</sub>) a / (1 &minus; a) on a flat segment [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 2. Top-level public names of water_production.py.</p>
<h2 id="s5">5. Worked example</h2>
<p>At 300 days on the plateau the well has produced 1,000 &times; 300 = 300,000 bbl, so f = 0.5 &times; 300,000 / 1,000,000 = 0.15. Water is 1,000 &times; 0.15 / 0.85 = 176.471 bbl/day and liquid 1,176.471 bbl/day. With f = N / 2,000,000, the water volume is 2,000,000 [&minus;f &minus; ln(1 &minus; f)] between the end fractions: from 0 to 0.5 this is 2,000,000 (ln 2 &minus; 0.5) = 386,294.361 bbl, and from 0.125 to 0.375 (0.25 to 0.75 MMbbl) it is 2,000,000 &times; 0.086472 = 172,944.473 bbl. The flat curve gives 100,000 &times; 0.2 / 0.8 = 25,000 bbl. The falling curve covers the same fractions in reverse order, so it gives the same 386,294.361 bbl [H]. The API values are in Table 3.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_water_production_module_report.py</code> writes the hand values out independently and checks them against the API replay and the committed <a href="results.json">results.json</a>. A watercut read as water over oil (0.15 / 0.85 in place of 0.15) must fail the oracle. The report must rebuild byte for byte, and the manifest digests must match [T]. The comparator is a closed-form integration of the same relation by hand; no field data are compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Quantity</th><th>API</th><th>Hand calculation</th></tr></thead><tbody>{result_rows}</tbody></table>
<p class="caption">Table 3. Synthetic well and curves through the public API against the hand calculation.</p>
<table><thead><tr><th>Invalid input</th><th>Refusal</th></tr></thead><tbody>{refusal_rows}</tbody></table>
<p class="caption">Table 4. Refusals from the public API.</p>
<p><a href="results.json">results.json</a> keeps the unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li>No defect was found in the reviewed paths: the rate relation, the linear interpolation, the per-segment integral for rising, falling and flat segments, and the refusals in Table 4 [S, T].</li>
<li>The watercut is linear in cumulative oil between knots; a caller whose table is linear in time, or in water/oil ratio, gets a different curve between knots, and the module does not detect the difference [S].</li>
<li>A watercut of 1 is refused (f &lt; 1), so a well that produces water only cannot be represented [S].</li>
<li>NOT_EVALUATED: any field watercut table (the caller's); reservoir-condition volumes and formation volume factors; gas; water injection and handling capacity.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A worked case on a cited public watercut history should follow once one is held. The remaining #7104 groups include the layout and schematic modules, <code>benchmarks.py</code>, <code>fdp_summary</code> and the subsea modules.</p>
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
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>"""
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: conditional water and liquid rates

The [module report](index.html) reviews
`src/digitalmodel/field_development/water_production.py`: water and liquid
rates and water volumes from a scheduled oil profile and a watercut table
supplied by the caller. It works one synthetic well and watercut curve by hand
and through the public API (watercut 0.15, water 176.471 and liquid 1,176.471
bbl/day at 300 days; 386,294.361 bbl of water over 1 MMbbl of oil). No defect
was found and no code changed.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_water_production_module_report.py --output-dir docs/reports/modules/field_development_water_production
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_water_production_module_report.py` checks
the hand calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    if isinstance(output_dir, str) and not output_dir.strip():
        raise ValueError("output directory cannot be empty")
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
    if not args.output_dir.strip():
        parser.error("--output-dir cannot be empty")
    build(args.output_dir)


if __name__ == "__main__":
    main()
