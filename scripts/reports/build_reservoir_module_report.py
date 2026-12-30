# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the reservoir module report (#7118)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/reservoir"
OUT = "docs/reports/modules/reservoir"
MODULES = ("volumetrics", "cutoffs", "facies_analysis", "well_correlation", "stratigraphic")
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, hand-calculated worked example "
        "(volumetric OOIP and recovery, petrophysical cutoffs on an unevenly "
        "sampled log, formation-top isochores and thickness trend) and a "
        "porosity-cutoff sweep. pay_zones placed zone edges at d +/- dz/2, "
        "which is not the sample midpoint when spacing is uneven (depths 0, 1, "
        "3, 4 m, the 1 m sample flagged: 0.25 to 1.75 m instead of 0.5 to "
        "2.0 m); edges now come from the midpoints used by sample_thickness."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": (
        "Text only: the barrel is 42 US gal = 5.614583 ft3 (NIST SP 811 B.9), "
        "not 5.615 ft3, so an acre-foot is 7,758.37 bbl and the 7,758 constant "
        "makes OOIP low by 4.7e-5, not high by 2.7e-5 (F4). No computed value "
        "changes."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": (
        "Split sample thickness at zone tops and break beds and transitions at missing facies "
        "(F2). Map rock codes to their assigned colors at midpoint depths. Check successive "
        "known picks, exclude invalid fractions and missing flags, and reject boolean volumes "
        "and factors."
    ),
}, {
    "revision": "D", "date": "2026-12-28",
    "change": (
        "Require finite zone tops before splitting intervals. Preserve adjacent pay flags "
        "when a sample is blank. The worked results are unchanged."
    ),
}]
SOURCES = [f"{PACKAGE}/__init__.py"] + [f"{PACKAGE}/{m}.py" for m in MODULES] + [
    "scripts/reports/build_reservoir_module_report.py",
    "tests/reporting/test_reservoir_module_report.py",
    "tests/reservoir/test_reservoir_expansion.py",
    "tests/reservoir/test_volumetrics.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "volumetrics.BBL_PER_ACRE_FT": ("-", "7758 bbl per acre-ft: 43,560 ft3 / 5.614583 ft3/bbl (42 US gal) = 7,758.37, rounded to 4 figures; OOIP low by 4.7e-5."),
    "volumetrics.VolumetricInputs": ("Area [acre]; net pay [ft]; porosity [-]; So [-]; Boi [rb/STB].", "Input record."),
    "volumetrics.ooip_stb": ("VolumetricInputs.", "OOIP [STB] = 7758 A h phi So / Boi; ValueError outside the ranges."),
    "volumetrics.recoverable_stb": ("OOIP [STB]; recovery factor [-].", "Recoverable oil [STB]."),
    "volumetrics.incremental_recovery_stb": ("OOIP [STB]; RF from, RF to [-].", "OOIP x (RF to - RF from) [STB]; negative when RF falls (F3)."),
    "cutoffs.sample_thickness": ("Depth, strictly increasing [length].", "Per-sample thickness between midpoints [length]."),
    "cutoffs.net_flag": ("Porosity [-]; Vsh [-]; phi_min 0.10; vsh_max 0.40.", "Net-reservoir flag; NaN fails."),
    "cutoffs.pay_flag": ("Porosity; Sw; Vsh [-]; phi_min 0.10; sw_max 0.60; vsh_max 0.40.", "Net-pay flag; NaN fails."),
    "cutoffs.net_to_gross": ("Increasing finite depths and aligned flags.", "Flagged thickness / gross thickness [-]."),
    "cutoffs.pay_zones": ("Increasing finite depths, aligned flags and a finite nonnegative minimum thickness.", "Contiguous intervals: top, base, thickness [length]."),
    "cutoffs.cutoff_summary": ("Depth; porosity; Sw; Vsh; cutoffs.", "Gross, net, pay [length], N/G, pay/gross and thickness-weighted pay porosity and Sw."),
    "facies_analysis.facies_proportions": ("Depth; facies codes; weighting.", "Facies fraction over valid samples; sums to 1."),
    "facies_analysis.proportions_by_group": ("{well: (depth, facies)}.", "Facies thickness fraction per well."),
    "facies_analysis.proportions_by_zone": ("Increasing finite depths, aligned facies and finite zone tops.", "Facies thickness fraction per zone."),
    "facies_analysis.facies_thickness_stats": ("Depth; facies.", "Bed count, total, mean and maximum bed thickness per facies (F2)."),
    "facies_analysis.transition_matrix": ("Facies sequence.", "Vertical transition counts or row probabilities."),
    "well_correlation.Tops": ("-", "Type alias {well: {formation: depth}}."),
    "well_correlation.tops_table": ("Tops; formation order.", "Wells x formations depth table; missing picks NaN."),
    "well_correlation.check_order": ("Tops table.", "(well, upper, lower) where a deeper formation is picked shallower."),
    "well_correlation.isochores": ("Tops table.", "Zone thickness top to next top; NaN for a missing pick."),
    "well_correlation.flatten_on_datum": ("Tops table; datum formation.", "Depths relative to the datum top."),
    "well_correlation.thickness_trend": ("Tops table; well coordinate; upper; lower.", "Least-squares slope, intercept and well count."),
    "well_correlation.plot_correlation": ("Tops table; datum.", "Matplotlib axes; plot, not evaluated."),
    "stratigraphic.REQUIRED_LOG_COLUMNS": ("-", "Log columns the plots require."),
    "stratigraphic.REQUIRED_TOPS_COLUMNS": ("-", "Tops columns the plots require."),
    "stratigraphic.plot_gr_track": ("Log frame; axes.", "Gamma-ray track; plot, not evaluated."),
    "stratigraphic.plot_rt_track": ("Log frame; axes.", "Resistivity track; plot, not evaluated."),
    "stratigraphic.plot_rhob_nphi_track": ("Log frame; axes.", "Density-neutron track; plot, not evaluated."),
    "stratigraphic.plot_facies_track": ("Log frame; axes.", "Facies track; plot, not evaluated."),
    "stratigraphic.create_cross_section": ("Logs; tops; wells.", "Multi-well figure; plot, not evaluated."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a field or a design.
INPUTS = {
    "volumetric": {"area_acres": 1000.0, "net_pay_ft": 50.0, "porosity": 0.20,
                   "oil_saturation": 0.75, "formation_volume_factor": 1.2},
    "rf_primary": 0.22, "rf_secondary": 0.30,
    "log": {
        "depth_m": [1000.0, 1001.0, 1002.0, 1004.0, 1006.0, 1007.0, 1008.0],
        "porosity": [0.08, 0.15, 0.20, 0.18, 0.12, 0.09, 0.22],
        "sw": [0.70, 0.50, 0.30, 0.40, 0.70, 0.50, 0.35],
        "vsh": [0.50, 0.30, 0.10, 0.20, 0.30, 0.60, 0.20],
    },
    "tops_m": {"W1": {"A": 1000.0, "B": 1040.0, "C": 1100.0},
               "W2": {"A": 1010.0, "B": 1060.0, "C": 1115.0},
               "W3": {"A": 1020.0, "B": 1080.0}},
    "well_x_m": {"W1": 0.0, "W2": 1000.0, "W3": 2000.0},
    "phi_min_sweep": [0.08, 0.10, 0.12, 0.15, 0.18, 0.20, 0.25],
    "f1_counterexample": {"depth_m": [0.0, 1.0, 3.0, 4.0], "flag": [False, True, False, False]},
    "f2_counterexample": {"depth_m": [0.0, 1.0, 2.0, 3.0, 4.0], "facies": ["A", "A", None, "A", "A"]},
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def nan_none(v):
    v = float(v)
    return None if v != v else v


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.reservoir import cutoffs as co
    from digitalmodel.reservoir import facies_analysis as fa
    from digitalmodel.reservoir import volumetrics as vo
    from digitalmodel.reservoir import well_correlation as wc

    i = INPUTS
    ooip = vo.ooip_stb(vo.VolumetricInputs(**i["volumetric"]))
    log = i["log"]
    d, phi, sw, vsh = log["depth_m"], log["porosity"], log["sw"], log["vsh"]
    pay = co.pay_flag(phi, sw, vsh)
    table = wc.tops_table(i["tops_m"], order=["A", "B", "C"])
    iso = wc.isochores(table)
    f1 = i["f1_counterexample"]
    f2 = i["f2_counterexample"]
    f2_stats = fa.facies_thickness_stats(f2["depth_m"], f2["facies"])
    return {
        "inputs": i,
        "worked": {
            "ooip_stb": ooip,
            "recoverable_primary_stb": vo.recoverable_stb(ooip, i["rf_primary"]),
            "recoverable_secondary_stb": vo.recoverable_stb(ooip, i["rf_secondary"]),
            "incremental_stb": vo.incremental_recovery_stb(ooip, i["rf_primary"], i["rf_secondary"]),
            "sample_thickness_m": [float(x) for x in co.sample_thickness(d)],
            "net_flag": [bool(x) for x in co.net_flag(phi, vsh)],
            "pay_flag": [bool(x) for x in pay],
            "summary": {k: nan_none(v) for k, v in co.cutoff_summary(d, phi, sw, vsh).items()},
            "pay_zones": co.pay_zones(d, pay),
            "isochores_m": {w: {c: nan_none(iso.loc[w, c]) for c in iso.columns} for w in iso.index},
            "check_order": [list(t) for t in wc.check_order(table)],
            # polyfit's last bits depend on the platform's LAPACK; round so rebuilds match byte for byte.
            "trend_a_b": {k: round(v, 9) if isinstance(v, float) else v
                          for k, v in wc.thickness_trend(table, i["well_x_m"], "A", "B").items()},
            "f1_pay_zones": co.pay_zones(f1["depth_m"], f1["flag"]),
            "f2_beds": {f: {k: float(f2_stats.loc[f, k]) for k in f2_stats.columns} for f in f2_stats.index},
        },
        "phi_min_sweep": [
            {"phi_min": p, **{k: nan_none(v) for k, v in co.cutoff_summary(d, phi, sw, vsh, phi_min=p).items()}}
            for p in i["phi_min_sweep"]
        ],
    }


def public_names():
    """Module-level public names of each module, read from the source."""
    names = []
    for m in MODULES:
        tree = ast.parse((ROOT / PACKAGE / f"{m}.py").read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, (ast.FunctionDef, ast.ClassDef)):
                found = [node.name]
            elif isinstance(node, ast.Assign):
                found = [t.id for t in node.targets if isinstance(t, ast.Name)]
            else:
                found = []
            names += [f"{m}.{n}" for n in found if not n.startswith("_")]
    return names


def inventory_rows():
    """Bind the inventory to the package's module-level public names."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the package source")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def f(v, fmt="{:.3f}"):
    return "-" if v is None else fmt.format(v)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    s, log = w["summary"], i["log"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    log_rows = "".join(
        f"<tr><td>{log['depth_m'][k]:.1f}</td><td>{w['sample_thickness_m'][k]:.3f}</td>"
        f"<td>{log['porosity'][k]:.2f}</td><td>{log['sw'][k]:.2f}</td><td>{log['vsh'][k]:.2f}</td>"
        f"<td>{'yes' if w['net_flag'][k] else 'no'}</td><td>{'yes' if w['pay_flag'][k] else 'no'}</td></tr>"
        for k in range(len(log["depth_m"])))
    zone_rows = "".join(
        f"<tr><td>{z['top']:.3f}</td><td>{z['base']:.3f}</td><td>{z['thickness']:.3f}</td></tr>"
        for z in w["pay_zones"])
    iso_rows = "".join(
        f"<tr><td>{esc(wl)}</td><td>{f(r['A-B'], '{:.1f}')}</td><td>{f(r['B-C'], '{:.1f}')}</td></tr>"
        for wl, r in w["isochores_m"].items())
    sweep_rows = "".join(
        f"<tr><td>{p['phi_min']:.2f}</td><td>{p['net']:.3f}</td><td>{p['pay']:.3f}</td>"
        f"<td>{p['net_to_gross']:.4f}</td><td>{p['pay_to_gross']:.4f}</td>"
        f"<td>{f(p['mean_porosity_pay'], '{:.4f}')}</td><td>{f(p['mean_sw_pay'], '{:.4f}')}</td></tr>"
        for p in data["phi_min_sweep"])
    t = w["trend_a_b"]
    z1 = w["f1_pay_zones"][0]
    bed = w["f2_beds"]["A"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Reservoir module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Reservoir module report</h1>
<p>Volumetric oil in place and recovery, petrophysical cutoffs, facies statistics and formation-top correlation; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic volumetric case (1,000 acre, 50 ft net pay, porosity 0.20, So 0.75, Boi 1.2 rb/STB) the OOIP is {w['ooip_stb']:,.0f} STB; raising the recovery factor from 0.22 to 0.30 adds {w['incremental_stb']:,.0f} STB [H]. On the unevenly sampled synthetic log the default cutoffs (porosity 0.10, Vsh 0.40, Sw 0.60) give {s['gross']:.3f} m gross, {s['net']:.3f} m net and {s['pay']:.3f} m pay, N/G {s['net_to_gross']:.4f} [H]. All values agree with the hand arithmetic in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The original <code>pay_zones</code> placed zone edges at d &plusmn; dz/2, which is not the sample midpoint where spacing is uneven. Depths 0, 1, 3 and 4 m with the 1 m sample flagged gave 0.25 to 1.75 m; the edges are now {z1['top']:.3f} to {z1['base']:.3f} m. Zone thickness was right; zone positions were shifted. Four further findings are recorded in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> gives the volumetric OOIP in field units with recovery-factor arithmetic, porosity, Vsh and Sw cutoffs on depth-sampled logs, facies proportions and bed statistics, formation-top isochores with datum flattening and a thickness trend, and multi-well log plots [S]. The knowledge pack <a href="../../../../src/digitalmodel/reservoir/docs/agent-pack.md">agent-pack.md</a> records the volumetric contract [D]. This report covers the module-level public names of the five modules (the package has no <code>__all__</code>), one worked example and a porosity-cutoff sweep. The plots are listed but not evaluated. The separate <code>marine_ops/reservoir</code> package is outside this report.</p>
<h2 id="s3">3. Input basis</h2>
<p>Only true or numeric 1 counts as pay. A blank, null or masked flag contributes no pay thickness and leaves adjacent flags intact. A missing zone top is an error because the interval boundary is unknown.</p>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. The volumetric case is the one in <code>tests/reservoir/test_volumetrics.py</code> [T]. The cutoff defaults are the function defaults [S]; they are screening values, not values from a cited standard or a field study.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Area; net pay</td><td>1,000; 50</td><td>acre; ft</td><td>[H]</td></tr>
<tr><td>Porosity; So; Boi</td><td>0.20; 0.75; 1.2</td><td>-; -; rb/STB</td><td>[H]</td></tr>
<tr><td>Recovery factor, primary; secondary</td><td>0.22; 0.30</td><td>-</td><td>[H]</td></tr>
<tr><td>Barrels per acre-foot</td><td>7,758</td><td>bbl/acre-ft</td><td>[S] 43,560 ft&sup3; / 5.614583 ft&sup3;/bbl (42 US gal) = 7,758.37; the constant is 7,758 [N]</td></tr>
<tr><td>Cutoffs: porosity; Vsh; Sw</td><td>0.10; 0.40; 0.60</td><td>-</td><td>[S] function defaults</td></tr>
<tr><td>Log depths</td><td>{', '.join(f'{x:.0f}' for x in log['depth_m'])}</td><td>m</td><td>[H]; uneven spacing</td></tr>
<tr><td>Tops A, B, C: W1; W2; W3</td><td>1000, 1040, 1100; 1010, 1060, 1115; 1020, 1080, not picked</td><td>m</td><td>[H]</td></tr>
<tr><td>Well coordinate W1; W2; W3</td><td>0; 1,000; 2,000</td><td>m</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>OOIP = 7758 A h &phi; S<sub>o</sub> / B<sub>oi</sub> [STB]; recoverable = OOIP &times; RF; incremental = OOIP (RF<sub>to</sub> - RF<sub>from</sub>). Sample thickness is the distance between the midpoints of neighbouring depths, the first and last samples bounded by the end depths. Net: &phi; &ge; &phi;<sub>min</sub> and V<sub>sh</sub> &le; V<sub>sh,max</sub>; pay adds S<sub>w</sub> &le; S<sub>w,max</sub>; a NaN value fails. N/G = &Sigma; dz<sub>net</sub> / &Sigma; dz. Pay porosity and S<sub>w</sub> are thickness-weighted. Isochore = top<sub>i+1</sub> - top<sub>i</sub>; the trend is a least-squares line of isochore against well coordinate [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Module-level public names of the package.</p>
<h2 id="s5">5. Worked example</h2>
<p>Volumetrics: OOIP = 7758 &times; 1000 &times; 50 &times; 0.20 &times; 0.75 / 1.2 = 58,185,000 / 1.2 = {w['ooip_stb']:,.0f} STB. Recoverable at RF 0.22: {w['recoverable_primary_stb']:,.0f} STB; at RF 0.30: {w['recoverable_secondary_stb']:,.0f} STB; incremental 48,487,500 &times; 0.08 = {w['incremental_stb']:,.0f} STB [H].</p>
<p>Cutoffs: midpoint edges 1000, 1000.5, 1001.5, 1003, 1005, 1006.5, 1007.5 and 1008 m give dz = 0.5, 1.0, 1.5, 2.0, 1.5, 1.0 and 0.5 m; gross 8.000 m. Net excludes 1000 m (porosity 0.08) and 1007 m (porosity 0.09): 1.0 + 1.5 + 2.0 + 1.5 + 0.5 = {s['net']:.3f} m, N/G 6.5 / 8 = {s['net_to_gross']:.4f}. Pay also excludes 1006 m (Sw 0.70): 1.0 + 1.5 + 2.0 + 0.5 = {s['pay']:.3f} m, pay/gross {s['pay_to_gross']:.4f}. Pay porosity (0.15 &times; 1.0 + 0.20 &times; 1.5 + 0.18 &times; 2.0 + 0.22 &times; 0.5) / 5 = 0.92 / 5 = {s['mean_porosity_pay']:.4f}; pay Sw 1.925 / 5 = {s['mean_sw_pay']:.4f} [H].</p>
<table><thead><tr><th>Depth [m]</th><th>dz [m]</th><th>Porosity [-]</th><th>Sw [-]</th><th>Vsh [-]</th><th>Net</th><th>Pay</th></tr></thead><tbody>{log_rows}</tbody></table>
<p class="caption">Table 4. Synthetic log, sample thickness and flags from the public API.</p>
<table><thead><tr><th>Top [m]</th><th>Base [m]</th><th>Thickness [m]</th></tr></thead><tbody>{zone_rows}</tbody></table>
<p class="caption">Table 5. Pay zones: 1000.5 to 1005 m (4.5 m) and 1007.5 to 1008 m (0.5 m) by hand [H]; sum 5.000 m, equal to the pay thickness.</p>
<p>Correlation: isochore A-B is 40, 50 and 60 m in W1, W2 and W3; B-C is 60 and 55 m in W1 and W2 and not established in W3, where C is not picked. The A-B trend over x = 0, 1,000 and 2,000 m has slope {t['slope']:.4f} m/m and intercept {t['intercept']:.3f} m from {t['n']} wells (exact fit, 10 m per 1,000 m) [H].</p>
<table><thead><tr><th>Well</th><th>A-B [m]</th><th>B-C [m]</th></tr></thead><tbody>{iso_rows}</tbody></table>
<p class="caption">Table 6. Isochores from the public API; a dash is a missing pick.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reservoir/test_volumetrics.py</code> and <code>tests/reservoir/test_reservoir_expansion.py</code> assert the volumetric, cutoff, facies and correlation values by hand, including the uneven-spacing case of F1. <code>tests/reporting/test_reservoir_module_report.py</code> repeats the hand oracle on the committed <a href="results.json">results.json</a> and on a fresh API call, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is hand arithmetic on synthetic inputs; no field data, core data or second implementation is compared.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Porosity cutoff [-]</th><th>Net [m]</th><th>Pay [m]</th><th>N/G [-]</th><th>Pay/gross [-]</th><th>Pay porosity [-]</th><th>Pay Sw [-]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 7. Net and pay of the synthetic log against the porosity cutoff (Vsh 0.40 and Sw 0.60 fixed). A dash is a mean over no pay.</p>
<p>The pay thickness stays at 5.000 m for porosity cutoffs up to 0.15, falls to 4.000 m at 0.18 and 2.000 m at 0.20, and is zero at 0.25, where no sample passes; the cutoff is an engineering input that changes the result more than any arithmetic choice in the module. Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>pay_zones([0, 1, 3, 4], [False, True, False, False])</code> returned top 0.25 m and base 1.75 m; the midpoint edges are 0.5 and 2.0 m. Edges now come from the same midpoints as <code>sample_thickness</code> [S, T].</li>
<li><b>F2, fixed.</b> <code>facies_thickness_stats</code> now ends a bed at a missing sample. At depths 0 to 4 m, facies A, A, missing, A, A yield {bed['beds']:.0f} beds of {bed['mean']:.3f} m each. The unknown interval from 1.5 to 2.5 m contributes no observed thickness [S, T].</li>
<li><b>F3, open.</b> <code>incremental_recovery_stb</code> returns a negative volume when RF<sub>to</sub> is below RF<sub>from</sub>, without a flag or refusal [S].</li>
<li><b>F4, open.</b> <code>BBL_PER_ACRE_FT</code> is 7,758. A barrel is 42 US gal &times; 231 in&sup3; = 9,702 in&sup3; = 5.614583 ft&sup3;, so an acre-foot is 43,560 / 5.614583 = 7,758.37 bbl [N]; the constant is that value rounded to 4 figures, and OOIP is low by 4.7e-5 of its value. The rounded value is the one in common field-unit use; the rounding is recorded, not changed [S].</li>
<li><b>F5, open.</b> The package has no <code>__all__</code> and its initializer imports nothing; the inventory is read from module-level names [S].</li>
<li>NOT_EVALUATED: the plots in <code>stratigraphic</code> and <code>plot_correlation</code>, Sw from resistivity, gas and condensate in place, probabilistic volumes, net-pay cutoffs for a given field, reserves classification and any reservoir simulation.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 remains open for review. Cutoffs for a project should come from core and test data for that reservoir; the defaults are screening values. Volumes from this package are deterministic estimates and should not be reported as reserves.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[D] <a href="../../../../src/digitalmodel/reservoir/docs/agent-pack.md">Reservoir knowledge pack</a>: volumetric contract and open gaps.</li>
<li>[S] Module source; digests below.</li>
<li>[N] NIST, <a href="https://www.nist.gov/pml/special-publication-811/nist-guide-si-appendix-b-conversion-factors/nist-guide-si-appendix-b9">SP 811 Appendix B.9</a>: barrel (42 gal) = 1.589 873 E-01 m&sup3;; cubic foot = 2.831 685 E-02 m&sup3;.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>Check screening cutoffs against core and well-test measurements before applying them to a field.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = f"""# Reservoir module report

The [module report](index.html) reviews `{PACKAGE}`, works a volumetric OOIP
and recovery case, petrophysical cutoffs on an unevenly sampled log and a
formation-top correlation by hand, and sweeps the porosity cutoff. It records
the fixes to zone edges and beds across missing samples, and three open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_reservoir_module_report.py --output-dir {OUT}
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_reservoir_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.

## Continual improvement

Compare field cutoffs with core and well-test measurements.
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
