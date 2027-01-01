# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the well intervention module report (#7995)."""

import argparse
import ast
from datetime import date, timedelta
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/well/intervention"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: public API inventory, a synthetic harmonic "
        "decline with a persistent 20 % shortfall worked by hand through "
        "candidate screen, gap uplift and constant-uplift economics, and the "
        "coiled-tubing reference duration as cited in the module. "
        "screen_economics now refuses a boolean or text net price (F1: True "
        "was read as 1 USD/bbl and '50' as 50 USD/bbl)."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Refuse blank output directories and durations as net prices. "
              "Distinguish the synthetic check from the BSEE production example.",
}, {
    "revision": "C", "date": "2026-12-27",
    "change": "Convert foreign oil rates through litres per day before using petroleum barrels. "
              "This avoids differences in gallon and barrel definitions. State the payback conditions.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py", "screening.py", "methods.py", "conveyance.py")
] + [
    "src/digitalmodel/well/completion/pump_down/_validation.py",
    "src/digitalmodel/units.py",
    "scripts/reports/build_intervention_module_report.py",
    "tests/reporting/test_intervention_module_report.py",
    "tests/well/intervention/test_review_7995.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "Band": ("Low and high bounds, nonnegative, units named by the receiving field.", "Validated closed interval."),
    "DeclineFit": ("qi [bbl/day], nominal Di [1/day], b in [0, 1], start date, basis.", "Supplied Arps fit; rate_on(date) gives q [bbl/day]."),
    "RatePoint": ("Date, rate [bbl/day], source.", "One sourced rate observation."),
    "CandidateResult": ("-", "Candidate flag, reason, predicted and measured rate [bbl/day], shortfall fraction, sources."),
    "candidate_screen": (
        "Fit, history; shortfall fraction, consecutive points, as-of date, maximum age and gap [day].",
        "CandidateResult against caller criteria.",
    ),
    "uplift_from_shortfall": ("CandidateResult; recovery fraction Band in [0, 1].", "Uplift Band [bbl/day]."),
    "PaybackBand": ("-", "Best and worst payback [day]; None where no finite payback."),
    "EconomicsResult": ("-", "Deferred oil [bbl], incremental oil [bbl], net cash [USD], payback bands [day], pay-out flag."),
    "screen_economics": (
        "Baseline [bbl/day]; uplift [bbl/day], cost [USD], duration [day] Bands; net price [USD/bbl]; horizon [day]; basis.",
        "EconomicsResult over the eight endpoint scenarios, undiscounted.",
    ),
    "Problem": ("-", "Enum of eight well problems."),
    "Method": ("-", "Enum of five downhole methods and three subsea access classes."),
    "MethodOption": ("-", "Method, purpose, diagnostic flag, access classes, sources, optional conveyance."),
    "method_options": ("Problem; subsea and wireline-retrievable-valve flags; optional wireline inputs.", "Tuple of MethodOption."),
    "ReferenceEstimate": ("-", "Duration [day], day rate [USD/day] and unit-hire sensitivity [USD] Bands, sources, readiness."),
    "reference_estimate": ("Method; optional duration Band [day] with a basis.", "ReferenceEstimate; subsea methods refused."),
    "ConveyanceResult": ("-", "Status, line speed [m/s], resistance [N], limitations."),
    "wireline_conveyance": ("Casing, tool and drift sizes [m], clearance, rate, density, weights, length, inclination, mu, eccentricity, K.", "ConveyanceResult from the pump-down core."),
}
# [H] synthetic inputs chosen for clean hand arithmetic; not a field, well or quote.
START = date(2026, 1, 1)
FIT = {"qi_bopd": 1000.0, "di_per_day": 0.002, "b": 1.0}
HISTORY = [(300, 500.0), (400, 440.0), (500, 400.0)]
SCREEN = {"shortfall_fraction": 0.15, "consecutive_points": 3, "as_of_day": 510,
          "max_age_days": 30.0, "max_gap_days": 120.0}
RECOVERY = (0.5, 1.0)
ECONOMICS = {"baseline_bopd": 400.0, "cost_usd": (300000.0, 500000.0),
             "duration_days": (4.0, 14.0), "net_price_usd_per_bbl": 50.0, "horizon_days": 365.0}
INPUTS = {"start_date": START.isoformat(), "fit": FIT, "history": HISTORY, "screen": SCREEN,
          "recovery_fraction": RECOVERY, "economics": ECONOMICS}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.well.intervention import (
        Band, DeclineFit, Method, Problem, RatePoint, candidate_screen, method_options,
        reference_estimate, screen_economics, uplift_from_shortfall)

    fit = DeclineFit(**FIT, start_date=START, basis="report-7995 synthetic fit")
    history = [RatePoint(START + timedelta(days=t), q, f"synthetic day {t}") for t, q in HISTORY]
    result = candidate_screen(
        fit, history, shortfall_fraction=SCREEN["shortfall_fraction"],
        consecutive_points=SCREEN["consecutive_points"],
        as_of=START + timedelta(days=SCREEN["as_of_day"]),
        max_age_days=SCREEN["max_age_days"], max_gap_days=SCREEN["max_gap_days"])
    uplift = uplift_from_shortfall(result, Band(*RECOVERY))
    econ = screen_economics(
        baseline_bopd=ECONOMICS["baseline_bopd"], uplift_bopd=uplift,
        cost_usd=Band(*ECONOMICS["cost_usd"]), duration_days=Band(*ECONOMICS["duration_days"]),
        net_price_usd_per_bbl=ECONOMICS["net_price_usd_per_bbl"],
        horizon_days=ECONOMICS["horizon_days"], basis="report-7995 synthetic economics")
    ref = reference_estimate(Method.COILED_TUBING)
    options = method_options(Problem.SAND, subsea=True)
    return {
        "inputs": INPUTS,
        "fit_rates_bopd": [fit.rate_on(START + timedelta(days=t)) for t, _ in HISTORY],
        "candidate": {"candidate": result.candidate, "reason": result.reason,
                      "predicted_bopd": result.predicted_bopd, "measured_bopd": result.measured_bopd,
                      "shortfall_fraction": result.shortfall_fraction},
        "uplift_bopd": [uplift.low, uplift.high],
        "economics": {
            "deferred_oil_bbl": [econ.deferred_oil_bbl.low, econ.deferred_oil_bbl.high],
            "incremental_oil_bbl": list(econ.incremental_oil_bbl),
            "net_cash_usd": list(econ.net_cash_usd),
            "payback_after_restart_days": [econ.payback_after_restart_days.low,
                                           econ.payback_after_restart_days.high],
            "payback_from_start_days": [econ.payback_from_start_days.low,
                                        econ.payback_from_start_days.high],
            "pays_out_in_all_cases": econ.pays_out_in_all_cases},
        "coiled_tubing_reference": {
            "duration_days": [ref.duration_days.low, ref.duration_days.high],
            "readiness": ref.duration_readiness, "sources": list(ref.sources)},
        "sand_options_subsea": [{"method": o.method.value, "purpose": o.purpose,
                                 "access": [a.value for a in o.access_classes]} for o in options],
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
    c, e, r = data["candidate"], data["economics"], data["coiled_tubing_reference"]
    up = data["uplift_bopd"]
    history = "".join(
        f"<tr><td>{esc(x['revision'])}</td><td>{esc(x['date'])}</td><td>{esc(x['change'])}</td></tr>"
        for x in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    hist_rows = "".join(
        f"<tr><td>{t}</td><td>{q:.3f}</td><td>{f:.3f}</td><td>{1 - q / f:.4f}</td><td>[H]</td></tr>"
        for (t, q), f in zip(HISTORY, data["fit_rates_bopd"]))
    econ_inputs = (
        f"<tr><td>Baseline (no-job) rate</td><td>{ECONOMICS['baseline_bopd']:.1f} bbl/day</td><td>[H]</td></tr>"
        f"<tr><td>Direct job cost</td><td>{ECONOMICS['cost_usd'][0]:,.0f} to {ECONOMICS['cost_usd'][1]:,.0f} USD</td><td>[H]</td></tr>"
        f"<tr><td>Outage duration</td><td>{ECONOMICS['duration_days'][0]:.0f} to {ECONOMICS['duration_days'][1]:.0f} day</td><td>[H]; equal to the coiled-tubing reference duration of section 5</td></tr>"
        f"<tr><td>Net price</td><td>{ECONOMICS['net_price_usd_per_bbl']:.2f} USD/bbl</td><td>[H]; not a market price</td></tr>"
        f"<tr><td>Horizon</td><td>{ECONOMICS['horizon_days']:.0f} day</td><td>[H]</td></tr>"
        f"<tr><td>Recovery fraction of the gap</td><td>{RECOVERY[0]:.2f} to {RECOVERY[1]:.2f}</td><td>[H]</td></tr>")
    econ_rows = "".join(
        f"<tr><td>{esc(label)}</td><td>{lo:,.3f}</td><td>{hi:,.3f}</td></tr>"
        for label, (lo, hi) in (
            ("Uplift [bbl/day]", up), ("Deferred oil [bbl]", e["deferred_oil_bbl"]),
            ("Incremental oil over horizon [bbl]", e["incremental_oil_bbl"]),
            ("Net cash over horizon [USD]", e["net_cash_usd"]),
            ("Payback after restart [day]", e["payback_after_restart_days"]),
            ("Payback from job start [day]", e["payback_from_start_days"])))
    option_rows = "".join(
        f"<tr><td>{esc(o['method'])}</td><td>{esc(o['purpose'])}</td><td>{esc(', '.join(o['access']))}</td></tr>"
        for o in data["sand_options_subsea"])
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Well intervention module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Well intervention module report</h1>
<p>Decline shortfall screen, gap uplift, undiscounted intervention economics, method options and reference envelopes; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>A synthetic well on a supplied harmonic decline (qi 1000 bbl/day, Di 0.002 1/day) produces 400 bbl/day against a fitted 500 bbl/day, a shortfall of {c['shortfall_fraction']:.3f}. The last three points all fall more than the caller's 0.15 criterion below the fit, so <code>candidate_screen</code> returns {esc(c['reason'])} [H, S]. Recovering 50 % to 100 % of the 100 bbl/day gap gives an uplift of {up[0]:.3f} to {up[1]:.3f} bbl/day. At a synthetic net price of 50 USD/bbl and a 4 to 14 day outage, the 365-day net cash lies between {e['net_cash_usd'][0]:,.3f} and {e['net_cash_usd'][1]:,.3f} USD, and payback from job start falls between {e['payback_from_start_days'][0]:.3f} and {e['payback_from_start_days'][1]:.3f} days. Every endpoint scenario pays out within the horizon [H, S]. Each value agrees with the hand arithmetic of section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found one defect, now fixed. <code>screen_economics</code> read the net price with a bare <code>float()</code>, so <code>True</code> became 1 USD/bbl and the text <code>"50"</code> became 50 USD/bbl without error (F1). Booleans, durations and other non-price inputs now raise ValueError. Four findings stay open (section 8). The economics are undiscounted, constant-uplift screening identities. No reservoir diagnosis, treatment efficacy, field cost or well-barrier acceptance is established.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> has three parts [S]. <code>screening.py</code> evaluates a supplied Arps fit, flags a persistent shortfall, converts a recovered gap into uplift and bounds the economics. <code>methods.py</code> maps a well problem to bounded intervention options, citing the 2003 rigless-intervention article and RPSEA 08121-1502 Tables 5 to 6, and returns cited reference envelopes. <code>conveyance.py</code> adapts the existing pump-down package for deviated wireline access. This report covers every public name. It works the screening chain and one reference envelope by hand. The conveyance adapter is covered by the pump-down package and is NOT_EVALUATED here.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a field, a well, a price forecast or a vendor quote. The fit starts on {esc(INPUTS['start_date'])}; history days count from that date, and the screen is run on day {SCREEN['as_of_day']} with a maximum age of {SCREEN['max_age_days']:.0f} days and a maximum gap of {SCREEN['max_gap_days']:.0f} days [H].</p>
<table><thead><tr><th>Day</th><th>Measured [bbl/day]</th><th>Fit [bbl/day]</th><th>Shortfall [-]</th><th>Source</th></tr></thead><tbody>{hist_rows}</tbody></table>
<p class="caption">Table 2. Rate history against the supplied fit.</p>
<table><thead><tr><th>Economics input</th><th>Value</th><th>Source</th></tr></thead><tbody>{econ_inputs}</tbody></table>
<p class="caption">Table 3. Economics inputs.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>The decline is Arps: q = qi exp(−Di t) for b = 0 and q = qi (1 + b Di t)<sup>−1/b</sup> otherwise, from the public derivation in Texas A&amp;M PETE 613, Lecture 8 (2023), Appendix B, as cited in the module [S]. The shortfall is 1 − q<sub>measured</sub> / q<sub>fit</sub>. A candidate needs the last N points to be positive and strictly below q<sub>fit</sub> (1 − threshold); N and the threshold are caller criteria, not published damage thresholds [S]. Uplift is u = max(q<sub>fit</sub> − q<sub>measured</sub>, 0) × recovery fraction. The economics use deferred = q0 d, incremental oil = u max(H − d, 0) − q0 min(d, H), net cash = p × oil − C and payback after restart = (C + p q0 d) / (p u) only when p &gt; 0 and u &gt; 0. Otherwise there is no finite payback. Simple payback follows the DOE definition (investment / net benefit rate, 31 March 2010, item 1), as cited in the module [S]. The bounds come from the eight endpoint combinations of cost, duration and uplift.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 4. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Fit, harmonic (b = 1): q(300) = 1000 / (1 + 0.002 × 300) = 625.000; q(400) = 1000 / 1.8 = 555.556; q(500) = 1000 / 2.0 = 500.000 bbl/day. Criterion limits q (1 − 0.15): 531.250, 472.222, 425.000 bbl/day. The measured 500, 440 and 400 are each below their limit, the gaps of 100 days are within 120, and the last point is 10 days old (within 30), so the result is a persistent shortfall. Latest shortfall 1 − 400 / 500 = 0.200 [H].</p>
<p>Uplift: gap 500 − 400 = 100 bbl/day; × 0.5 to 1.0 = 50 to 100 bbl/day [H].</p>
<p>Economics, H = 365 day, q0 = 400 bbl/day, p = 50 USD/bbl. Deferred oil 400 × 4 = 1,600 to 400 × 14 = 5,600 bbl. Incremental oil: least is u = 50, d = 14: 50 × 351 − 5,600 = 11,950 bbl; most is u = 100, d = 4: 100 × 361 − 1,600 = 34,500 bbl. Net cash: least 50 × 11,950 − 500,000 = 97,500 USD; most 50 × 34,500 − 300,000 = 1,425,000 USD. Payback after restart: shortest (300,000 + 50 × 400 × 4) / (50 × 100) = 76 day; longest (500,000 + 50 × 400 × 14) / (50 × 50) = 312 day. From job start: 80 to 326 day, below the 365-day horizon, so every case pays out [H].</p>
<p>Reference envelope for coiled tubing, as cited in the module: duration 4 to 14 day (RPSEA Task 2 (2010) Table 6, sand wash 4 d; IATMI22-187 Table 1, 14 d) [S]. <code>reference_estimate</code> also returns a cited US-onshore unit day-rate band and a unit-hire sensitivity (duration × rate at the band ends). This report does not reproduce those vendor prices; they are in the module source with their citation [S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_intervention_module_report.py</code> checks the committed <a href="results.json">results.json</a> and a fresh API call against the numbers of section 5. It shows that a 0.1 % error fails that check, rebuilds the report byte for byte and checks the manifest digests. <code>tests/well/intervention/test_review_7995.py</code> holds the F1 counterexamples [T]. The comparator class is closed-form hand calculation. This synthetic report has no measured-production or independent economic-tool comparison. Separately, <code>test_public_bsee_example</code> in <code>tests/well/intervention/test_screening.py</code> compares April production from BSEE Report 4081 (20.5 bbl/day over two producing days) with a fitted 53.938 bbl/day. The shortfall is 61.99 %. The intervention outcomes remain unvalidated.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Quantity</th><th>Low</th><th>High</th></tr></thead><tbody>{econ_rows}</tbody></table>
<p class="caption">Table 5. Uplift and economics bounds from the public API. Pays out in all cases: {'yes' if e['pays_out_in_all_cases'] else 'no'}.</p>
<table><thead><tr><th>Method</th><th>Purpose</th><th>Subsea access classes</th></tr></thead><tbody>{option_rows}</tbody></table>
<p class="caption">Table 6. <code>method_options(Problem.SAND, subsea=True)</code>. These are screening associations; the module does not rank them by efficacy.</p>
<p>Coiled-tubing reference duration from <code>reference_estimate</code>: {r['duration_days'][0]:.0f} to {r['duration_days'][1]:.0f} day, readiness {esc(r['readiness'])}; the rate band is not reproduced here. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>screen_economics</code> converted the net price with <code>float()</code>, which accepts <code>True</code> (1.0), <code>False</code> (0.0) and numeric text. Booleans, durations and other non-price inputs now raise ValueError. NumPy reals are still accepted [S, T].</li>
<li><b>F2, open.</b> <code>deferred_oil_bbl</code> is q0 × d even when the outage exceeds the horizon, while the incremental oil uses min(d, H). The two outputs then use different windows [S].</li>
<li><b>F3, open.</b> <code>uplift_from_shortfall</code> accepts any candidate result, including a stale or insufficient history. The caller must check <code>candidate</code> first [S].</li>
<li><b>F4, open.</b> The reference day rates are US-onshore unit rates. The module refuses subsea methods rather than transfer them offshore. No offshore spread cost is available [S].</li>
<li><b>F5, open.</b> The economics are undiscounted, with constant uplift. They model no decline of the uplift, no success probability and no gas revenue [S].</li>
<li>NOT_EVALUATED: wireline conveyance (pump-down package), damage diagnosis, treatment efficacy, well control and barrier acceptance, offshore vessel or rig cost, and discounting.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F5 is recommended next: a declining-uplift case (the same Arps form applied to the uplift) would remove the largest optimism in the economics. F2 needs a decision on whether deferred oil should be clipped to the horizon. A Deckhand tool should expose the screening chain with the candidate reason shown beside the economics.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source and the references it cites: Texas A&amp;M PETE 613 Lecture 8 (2023) Appendix B; DOE Simple Photovoltaic Economic Calculations (2010) item 1; 'Well intervention using rigless techniques' (2003); RPSEA 08121-1502 Task 2 (2010) Tables 5 to 6; IATMI22-187 Table 1; Beyond Petroleum Equipment (2026) Table 1. Links are in the module source. This report has not re-read them.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Well intervention module report

The [module report](index.html) reviews `src/digitalmodel/well/intervention`.
It works one synthetic harmonic decline with a persistent 20 % shortfall by
hand, through the candidate screen, gap uplift and undiscounted economics, plus
the coiled-tubing reference duration cited in the module; vendor prices are
not reproduced. It records one fixed
defect (a boolean or text net price) and four open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_intervention_module_report.py --output-dir docs/reports/modules/intervention
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_intervention_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""

def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    if isinstance(output_dir, str) and not output_dir.strip():
        raise ValueError("output directory must not be blank")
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
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
