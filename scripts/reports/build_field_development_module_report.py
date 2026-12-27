# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the field_development module report: production-profile core (#7104)."""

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
CORE = ("production_profile.py", "production_schedule.py", "water_production.py")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the field_development production-profile core "
        "(production_profile, production_schedule, water_production): public API "
        "review, one synthetic well and a two-well field worked by hand with Arps "
        "decline, watercut water, gas and reserves categories, and an Arps exponent "
        "sweep. No correctness defect was found in the reviewed functions, so no code "
        "is changed; five open findings are recorded."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Widen production inputs before arithmetic and retain the rate at the economic limit.",
}, {
    "revision": "C", "date": "2026-12-27",
    "change": "Distinguish interpolated quantiles from scenario exceedances and document fluid defaults and constant production.",
}]
SOURCES = [f"{PACKAGE}/{name}" for name in CORE] + [
    "src/digitalmodel/marine_ops/arps.py",
    "scripts/reports/build_field_development_module_report.py",
    "tests/reporting/test_field_development_module_report.py",
    "tests/field_development/test_production_profile.py",
    "tests/field_development/test_production_schedule.py",
    "tests/field_development/test_field_recovery_limits.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "rate_at_time": ("Time [d]; ramp and plateau durations [d]; plateau rate [bbl/d]; nominal initial decline D [1/d]; Arps b [-]; economic limit [bbl/d].", "Instantaneous rate [bbl/d]; zero before start and after the economic limit."),
    "cumulative_production": ("As rate_at_time.", "Analytic cumulative oil from t = 0 [bbl]."),
    "GasCap": ("Start day [d]; initial rate [scf/d]; D [1/d]; b [-].", "Free-gas withdrawal record; cumulative_scf(day) [scf]."),
    "ProductionPeriod": ("-", "Interval oil, water, associated, solution and gas-cap volumes [bbl, scf] with rates and watercut."),
    "generate_production_profile": ("WellSchedule iterable; period ends [d]; optional watercut knots (cumulative oil [bbl], fraction [-]); associated and solution GOR [scf/bbl]; optional GasCap.", "Tuple of ProductionPeriod."),
    "generate_type_curve": ("Analog rate histories on a common age grid; target peak [bbl/d].", "Mean peak-normalised shape scaled to the target peak [bbl/d]."),
    "Reserves": ("-", "Remaining 1P, 2P, 3P [bbl]."),
    "classify_reserves": ("Equally likely EUR samples [bbl]; produced volume [bbl].", "Reserves from the 0.1, 0.5 and 0.9 quantiles of the remaining volume."),
    "WellSchedule": ("Start day [d] plus the rate_at_time profile parameters.", "Immutable well record."),
    "field_rate_at_time": ("Field time [d]; WellSchedule iterable.", "Summed rate [bbl/d]."),
    "field_cumulative_production": ("Field time [d]; WellSchedule iterable.", "Summed cumulative oil [bbl]."),
    "estimated_ultimate_recovery": ("WellSchedule iterable; optional field end day [d].", "EUR [bbl] to end day, economic limit or asymptote; refuses an unbounded total."),
    "optimize_plateau": ("Candidate WellSchedule profiles; minimum recovery [bbl]; optional end day [d].", "Candidate with the highest plateau rate meeting the minimum recovery."),
    "WaterProductionRates": ("-", "Cumulative oil [bbl], oil, water and liquid rates [bbl/d], watercut [-]."),
    "water_rates_at_time": ("Field time [d]; WellSchedule iterable; watercut knots.", "WaterProductionRates at that time."),
    "water_volume": ("Start and end cumulative oil [bbl]; watercut knots.", "Water volume [bbl], integral of f/(1 - f) dN."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a field or a forecast.
WELL = {"ramp_days": 90.0, "plateau_days": 365.0, "plateau_rate": 20000.0,
        "decline_per_day": 0.0012, "b": 0.5, "limit": 1500.0}
INPUTS = {
    "well": WELL, "second_well_start_day": 180.0,
    "period_ends_days": [365.0, 730.0, 1095.0, 1460.0, 1825.0],
    "watercut_knots": [[0.0, 0.05], [80000000.0, 0.85]],
    "associated_gor": 800.0, "solution_gor": 500.0,
    "gas_cap": {"start_day": 365.0, "rate": 5000000.0, "decline_per_day": 0.0005, "b": 0.0},
    "sweep_b": [0.0, 0.25, 0.5, 0.75, 1.0],
    "analog_rates": [[1.0, 2.0, 4.0, 3.0], [10.0, 5.0, 2.0]], "type_curve_peak": 100.0,
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def profile(b=None):
    w = WELL
    return dict(ramp_duration_days=w["ramp_days"], plateau_duration_days=w["plateau_days"],
                plateau_rate_bbl_per_day=w["plateau_rate"], decline_rate_per_day=w["decline_per_day"],
                b_factor=w["b"] if b is None else b, economic_limit_bbl_per_day=w["limit"])


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.field_development.production_profile import (
        GasCap, classify_reserves, cumulative_production, generate_production_profile,
        generate_type_curve, rate_at_time,
    )
    from digitalmodel.field_development.production_schedule import (
        WellSchedule, estimated_ultimate_recovery,
    )

    w, i = WELL, INPUTS
    r, p = w["ramp_days"], w["plateau_days"]
    eur = estimated_ultimate_recovery([WellSchedule(0.0, **profile())])
    ramp = cumulative_production(r, **profile())
    plateau = cumulative_production(r + p, **profile()) - ramp

    def shut_in_day(b=None):
        """First day the rate is zero, bracketed by bisection on the public API."""
        lo, hi = r + p, r + p + 100000.0
        for _ in range(200):
            mid = (lo + hi) / 2
            lo, hi = (mid, hi) if rate_at_time(mid, **profile(b)) > 0 else (lo, mid)
        return hi

    hi = shut_in_day()
    wells = [WellSchedule(0.0, **profile()), WellSchedule(i["second_well_start_day"], **profile())]
    cap = i["gas_cap"]
    periods = generate_production_profile(
        wells, period_ends_days=i["period_ends_days"],
        watercut_knots=[tuple(k) for k in i["watercut_knots"]],
        associated_gor_scf_per_bbl=i["associated_gor"], solution_gor_scf_per_bbl=i["solution_gor"],
        gas_cap=GasCap(cap["start_day"], cap["rate"], cap["decline_per_day"], cap["b"]),
    )
    field_periods = [{
        "start_day": x.start_day, "end_day": x.end_day, "oil_bbl": x.oil_bbl,
        "cumulative_oil_bbl": x.cumulative_oil_bbl, "water_bbl": x.water_bbl,
        "associated_gas_scf": x.associated_gas_scf, "solution_gas_scf": x.solution_gas_scf,
        "gas_cap_scf": x.gas_cap_scf, "watercut_fraction": x.watercut_fraction,
        "oil_rate_bbl_per_day": x.oil_rate_bbl_per_day,
    } for x in periods]
    b_sweep = []
    for b in i["sweep_b"]:
        b_sweep.append({"b": b, "eur_bbl": estimated_ultimate_recovery([WellSchedule(0.0, **profile(b))]),
                        "days_to_limit_after_plateau": shut_in_day(b) - r - p})
    produced = cumulative_production(i["period_ends_days"][-1], **profile())
    reserves = classify_reserves([row["eur_bbl"] for row in b_sweep], produced_bbl=produced)
    return {
        "inputs": i,
        "worked": {
            "ramp_bbl": ramp, "plateau_bbl": plateau, "tail_bbl": eur - ramp - plateau,
            "eur_bbl": eur, "days_to_limit_after_plateau": hi - r - p,
            "rate_day_1000": rate_at_time(1000.0, **profile()),
            "rate_after_limit": rate_at_time(hi + 1.0, **profile()),
        },
        "field_periods": field_periods,
        "b_sweep": b_sweep,
        "reserves": {"produced_bbl": produced, "one_p_bbl": reserves.one_p_bbl,
                     "two_p_bbl": reserves.two_p_bbl, "three_p_bbl": reserves.three_p_bbl},
        "type_curve": {"rates": list(generate_type_curve(i["analog_rates"],
                                                         peak_rate_bbl_per_day=i["type_curve_peak"]))},
    }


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


def mm(value):
    return f"{value / 1e6:.3f}"


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w, wk = data["inputs"], data["inputs"]["well"], data["worked"]
    res = data["reserves"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    period_rows = "".join(
        f"<tr><td>{r['start_day']:.0f} to {r['end_day']:.0f}</td><td>{mm(r['oil_bbl'])}</td>"
        f"<td>{mm(r['cumulative_oil_bbl'])}</td><td>{mm(r['water_bbl'])}</td><td>{r['watercut_fraction']:.3f}</td>"
        f"<td>{r['associated_gas_scf'] / 1e9:.3f}</td><td>{r['gas_cap_scf'] / 1e9:.3f}</td></tr>"
        for r in data["field_periods"])
    b_rows = "".join(
        f"<tr><td>{r['b']:.2f}</td><td>{mm(r['eur_bbl'])}</td><td>{r['days_to_limit_after_plateau']:.1f}</td>"
        f"<td>{r['days_to_limit_after_plateau'] / 365.25:.2f}</td></tr>" for r in data["b_sweep"])
    sweep = data["b_sweep"]
    e_min, e_max = sweep[0]["eur_bbl"], sweep[-1]["eur_bbl"]

    def xy(b, e):
        return 70 + 560 * b, 180 - 150 * (e - e_min) / (e_max - e_min)
    line = " ".join("{:.1f},{:.1f}".format(*xy(r["b"], r["eur_bbl"])) for r in sweep)
    figure = (f'<svg viewBox="0 0 720 220" role="img" aria-label="Single-well EUR against the Arps exponent b">'
              f'<polyline points="{line}" fill="none" stroke="var(--brand)" stroke-width="2"/>'
              f'<line x1="70" y1="180" x2="630" y2="180" stroke="currentColor"/>'
              f'<text x="60" y="200">b = 0</text><text x="600" y="200">b = 1</text>'
              f'<text x="80" y="170">{mm(e_min)} MMbbl</text><text x="520" y="24">{mm(e_max)} MMbbl</text></svg>')
    tail_hand = math.sqrt(w["plateau_rate"]) / (w["b"] * w["decline_per_day"]) * (
        math.sqrt(w["plateau_rate"]) - math.sqrt(w["limit"]))
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>field_development module report: production-profile core</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>field_development module report: production-profile core</h1>
<p>Ramp, plateau and Arps decline well profiles, field interval volumes, watercut water, gas and reserves categories through the public API; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic well with a {w['ramp_days']:.0f} d linear ramp to {w['plateau_rate']:.0f} bbl/d, a {w['plateau_days']:.0f} d plateau and hyperbolic decline (D = {w['decline_per_day']} 1/d, b = {w['b']}) to an economic limit of {w['limit']:.0f} bbl/d, the EUR is {mm(wk['eur_bbl'])} MMbbl: {mm(wk['ramp_bbl'])} in the ramp, {mm(wk['plateau_bbl'])} on the plateau and {mm(wk['tail_bbl'])} in the tail [H, S]. The well reaches the limit {wk['days_to_limit_after_plateau']:.1f} d after the plateau ends. Across b = 0 to 1 the EUR ranges from {mm(e_min)} to {mm(e_max)} MMbbl, so the Arps exponent changes the recovery by a factor {e_max / e_min:.2f} for the same initial decline [H, S]. Every value agrees with the Arps rate-form closed solution in section 5 to a relative 1e-11 [T].</p>
<p>Widen production inputs before arithmetic and retain the rate at the economic limit. The reserves categories are a screening quantile split, not a reserves booking (F3). The other field_development modules are listed in section 9 as follow-up work.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p><code>src/digitalmodel/field_development</code> has 43 Python files: layout schematics, concept selection and screening, CAPEX and OPEX estimators, an economics facade over worldenergydata, benchmarks, onshore and offshore layout models, rig and supply screens, and the production profile [S]. The package is too large for one report. This report covers the production-profile core that the economics and schedule modules consume: every top-level public name in <code>production_profile.py</code>, <code>production_schedule.py</code> and <code>water_production.py</code>, and the shared Arps kernel <code>marine_ops/arps.py</code> they call.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. Decline is supplied by the caller. Omitting watercut knots gives dry oil. Solution GOR defaults to zero and associated GOR defaults to solution GOR [S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Ramp duration R</td><td>{w['ramp_days']:.0f}</td><td>d</td><td>[H]</td></tr>
<tr><td>Plateau duration P</td><td>{w['plateau_days']:.0f}</td><td>d</td><td>[H]</td></tr>
<tr><td>Plateau rate qi</td><td>{w['plateau_rate']:.0f}</td><td>bbl/d</td><td>[H]</td></tr>
<tr><td>Nominal initial decline D</td><td>{w['decline_per_day']}</td><td>1/d</td><td>[H]</td></tr>
<tr><td>Arps exponent b</td><td>{w['b']} (sweep 0 to 1)</td><td>-</td><td>[H]; valid range 0 to 1 [S]</td></tr>
<tr><td>Economic limit</td><td>{w['limit']:.0f}</td><td>bbl/d</td><td>[H]</td></tr>
<tr><td>Second well start</td><td>{i['second_well_start_day']:.0f}</td><td>d</td><td>[H]</td></tr>
<tr><td>Watercut knots (cumulative oil, f)</td><td>(0, {i['watercut_knots'][0][1]}); ({mm(i['watercut_knots'][1][0])} MMbbl, {i['watercut_knots'][1][1]})</td><td>bbl, -</td><td>[H]</td></tr>
<tr><td>Associated GOR; solution GOR</td><td>{i['associated_gor']:.0f}; {i['solution_gor']:.0f}</td><td>scf/bbl</td><td>[H]</td></tr>
<tr><td>Gas cap start; rate; D; b</td><td>{i['gas_cap']['start_day']:.0f}; {i['gas_cap']['rate']:.0f}; {i['gas_cap']['decline_per_day']}; {i['gas_cap']['b']}</td><td>d; scf/d; 1/d; -</td><td>[H]</td></tr>
<tr><td>Period ends</td><td>365 to 1825 in 365 steps</td><td>d</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>A well rate rises linearly from zero to qi over R, holds qi for P and then follows the Arps decline, which the module writes as q = qi exp(−x) with x = ln(1 + b D t) / b, and x = D t at b = 0 [S, R1]. Cumulative volume is the analytic integral of each segment: the ramp triangle qi R / 2, the plateau rectangle qi P and the tail integral cut where the rate reaches the economic limit [S, R2]. A field total is the sum of wells, each offset by its start day [S]. Water volume integrates f / (1 − f) against cumulative oil, with f piecewise linear in cumulative oil between the caller's knots; associated and solution gas are oil volume times the caller's GOR; gas-cap production is a separate Arps decline [S]. Reserves categories are the 0.1, 0.5 and 0.9 linear quantiles of the remaining volume over equally likely EUR samples. These interpolated estimates do not guarantee discrete exceedance probabilities [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Top-level public names of the three core modules.</p>
<h2 id="s5">5. Worked example</h2>
<p>The check uses Arps' rate form, which is written independently of the module's log form [R1]: q(t) = qi / (1 + b D t)^(1/b), and the volume to rate q is Np = qi^b / ((1 − b) D) × (qi^(1−b) − q^(1−b)).</p>
<p>Ramp: 20000 × 90 / 2 = 900 000 bbl. Plateau: 20000 × 365 = 7 300 000 bbl [H].</p>
<p>Tail, b = 0.5: qi^0.5 = 141.421 and q^0.5 = 38.730 at 1500 bbl/d. Np = 141.421 / (0.5 × 0.0012) × (141.421 − 38.730) = 235 702.3 × 102.692 = {tail_hand:,.0f} bbl. EUR = {mm(wk['eur_bbl'])} MMbbl [H].</p>
<p>Time to the limit: t = ((qi / q)^b − 1) / (b D) = ((20000 / 1500)^0.5 − 1) / 0.0006 = (3.651 − 1) / 0.0006 = {wk['days_to_limit_after_plateau']:.1f} d after the plateau [H]. Rate at day 1000, 545 d into decline: 20000 / (1 + 0.0006 × 545)^2 = 20000 / 1.761 = {wk['rate_day_1000']:.2f} bbl/d [H].</p>
<p>Water, with f = f0 + s N: the integral of f / (1 − f) dN is [−ln(1 − f) − f] / s between the two cumulative volumes. Gas cap: Gp = q / D × (1 − exp(−D (t − t0))) for b = 0 [H].</p>
<p>Reserves: the five b-sweep EURs are used as five equally likely realisations, which is a synthetic illustration only. Remaining volume is EUR minus the {mm(res['produced_bbl'])} MMbbl produced by day 1825. With five sorted samples, the 0.1, 0.5 and 0.9 linear quantiles sit at positions 0.4, 2 and 3.6. 1P = {mm(res['one_p_bbl'])}, 2P = {mm(res['two_p_bbl'])} and 3P = {mm(res['three_p_bbl'])} MMbbl [H, S]. Only 4 of 5 scenarios (80%) reach the interpolated 1P value. A 90% threshold requires all five, giving {mm(min(row['eur_bbl'] for row in data['b_sweep']) - res['produced_bbl'])} MMbbl.</p>
<p>Type curve: analogs (1, 2, 4, 3) and (10, 5, 2) share three periods. Their shapes are (0.25, 0.5, 1) and (1, 0.5, 0.2), the mean is (0.625, 0.5, 0.6) and the result scaled to a 100 bbl/d peak is ({', '.join(f'{v:.0f}' for v in data['type_curve']['rates'])}) [H, S].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_field_development_module_report.py</code> writes the Arps rate form, the segment areas, the watercut integral and the quantile positions out independently. It checks the worked well, every field period, the b sweep, the reserves and the type curve against the API replay and against the committed <a href="results.json">results.json</a>. A perturbed value must fail the oracle, the report must rebuild byte for byte and the manifest digests must match. <code>tests/field_development/test_production_profile.py</code> and <code>tests/field_development/test_production_schedule.py</code> cover input refusals and segment edges [T]. The comparator is a closed-form hand calculation of the same model. No field history or reservoir simulation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Days</th><th>Oil [MMbbl]</th><th>Cumulative oil [MMbbl]</th><th>Water [MMbbl]</th><th>Watercut [-]</th><th>Associated gas [Bscf]</th><th>Gas cap [Bscf]</th></tr></thead><tbody>{period_rows}</tbody></table>
<p class="caption">Table 4. Two-well field, annual intervals, from the public API.</p>
<table><thead><tr><th>b [-]</th><th>EUR [MMbbl]</th><th>Decline days to limit [d]</th><th>Decline years to limit [y]</th></tr></thead><tbody>{b_rows}</tbody></table>
<p class="caption">Table 5. Single well against the Arps exponent; other inputs as the worked example.</p>
<figure>{figure}<figcaption>Figure 1. Single-well EUR against b from the public API [S].</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs. Decline days are bracketed by bisection on <code>rate_at_time</code>.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, open.</b> Rates are scalar per well with no facility cap, interference or pressure support; a field total is a plain sum [S]. Plateau length and decline are caller inputs, not derived from reservoir properties.</li>
<li><b>F2, open.</b> The watercut curve is neither clamped nor extrapolated. A cumulative oil outside the knots is refused, so the caller must extend the last knot past the forecast horizon [S].</li>
<li><b>F3, open.</b> <code>classify_reserves</code> returns quantiles of caller samples. Commercial eligibility, the dependence between field scenarios and the PRMS classification criteria [R3] were not checked against the PRMS text in this run. The result is a screening split, not a reserves booking [S].</li>
<li><b>F4, open.</b> Without an end day, <code>optimize_plateau</code> refuses the whole search when any one candidate has an unbounded EUR (zero decline, or a harmonic tail with no economic limit), instead of ranking the bounded candidates. A declining harmonic tail can be bounded by a positive economic limit. With zero decline, positive constant production requires a finite end day. At 20,000 bbl/d the 1,500 bbl/d cutoff is never reached. Day 1,825 gives 20,000 × (1,825 − 45) = 35.600 MMbbl [S, H].</li>
<li><b>F5, open.</b> <code>generate_type_curve</code> gives each analog equal weight and uses only the periods that every analog has. A short analog truncates the curve [S].</li>
<li>NOT_EVALUATED: rate-transient or material-balance forecasting, gas-well deliverability, injection, facility constraints, and reserves booking.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F4 should be settled by a decision on whether an unbounded candidate is refused or skipped, recorded in the docstring with a test. Follow-up reports are recommended for the other field_development groups: <code>economics.py</code> with <code>_money_year.py</code>; <code>capex_estimator.py</code>, <code>opex_estimator.py</code> and <code>cost_estimation.py</code>; <code>concept_selection.py</code>, <code>concept_screening.py</code> and <code>screening.py</code>; <code>layout_model.py</code>, <code>onshore_layout.py</code> and <code>visualization.py</code>; <code>benchmarks.py</code> and <code>timeline.py</code>; <code>rig_capability.py</code>, <code>hp_modu_supply.py</code> and <code>depth_workability.py</code>; <code>subsea_architecture.py</code> and <code>subsea_bridge.py</code>; and the remaining helpers.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[R1] J. J. Arps, Analysis of Decline Curves, Trans. AIME 160 (1945), <code>https://doi.org/10.2118/945228-G</code>; rate and cumulative forms as cited in <code>marine_ops/arps.py</code>.</li>
<li>[R2] OpenStax Calculus Volume 1, sections 5.2 and 6.8, as cited in <code>production_profile.py</code>.</li>
<li>[R3] SPE/WPC/AAPG/SPEE/SEG/SPWLA/EAGE Petroleum Resources Management System, §2.2.1.2 is outside this screening calculation (F3).</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# field_development module report: production-profile core

The [module report](index.html) reviews the production-profile core of
`src/digitalmodel/field_development`: `production_profile.py`,
`production_schedule.py` and `water_production.py`. It works one synthetic
ramp-plateau-Arps well and a two-well field by hand and through the public API,
with watercut water, gas, reserves categories and an Arps exponent sweep. No
correctness defect was found; five open findings are recorded. The other
field_development modules are not covered yet.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_field_development_module_report.py --output-dir docs/reports/modules/field_development
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_field_development_module_report.py` checks the hand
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
