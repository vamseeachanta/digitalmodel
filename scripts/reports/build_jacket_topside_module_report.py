# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/jacket_topside module report from committed code and synthetic inputs.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions are executed; no licensed solver is run.
Every figure is an inline SVG drawn here from the computed results.
"""
import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/structural/jacket_topside"
REVIEWED_REVISION = "3bf22882c8eca0153300680b09f1d3da557e6412"
PACK = f"{PACKAGE}/docs/agent-pack.md"
REVIEWED_MODULES = ["member_checks", "joint_checks"]
INVENTORIED_MODULES = ["hydrostatic_checks", "dented_axial_screen", "damaged_member_screen", "workflow"]
MEMBER_TEST = "tests/structural/jacket_topside/test_member_checks_api_rp_2a.py"
JOINT_TEST = "tests/structural/jacket_topside/test_joint_strength.py"
REPORT_TEST = "tests/reporting/test_jacket_topside_module_report.py"
STYLE = ["docs/api/_assets/brand.css", "docs/api/cfd/turbulent-flat-plate-verification.html"]
LIMITS = "src/digitalmodel/common/limits.py"
SOURCES = [f"{PACKAGE}/{name}.py" for name in ["__init__", *REVIEWED_MODULES, *INVENTORIED_MODULES]] + [
    LIMITS, PACK, MEMBER_TEST, JOINT_TEST, REPORT_TEST, *STYLE,
]
CHANGES = [{"revision": "A", "date": "2026-12-22", "change":
            "Initial module report for #3307: public API inventory, synthetic member and T/Y joint "
            "worked examples against hand calculations, two builder-drawn sweeps, review findings "
            "F1 to F3 open."},
            {"revision": "B", "date": "2026-12-26", "change":
             "Pin the reviewed package on main. The manifest binds the updated shared limit checks by digest. Worked values are unchanged."},
            {"revision": "C", "date": "2026-12-26", "change":
             "Reports the governing axial allowable, LRFD units and the length at unity."}]

# All inputs are synthetic illustrations chosen for this report. They are not
# a project member, a project load case or a qualified material basis.
INPUTS = {
    "member": {"outer_diameter_in": 36.0, "wall_thickness_in": 1.0, "yield_strength_ksi": 50.0,
               "elastic_modulus_ksi": 29000.0, "effective_length_in": 480.0,
               "fa_ksi": 10.0, "fb_ksi": 12.0, "Cm": 0.85, "hydrostatic_pressure_ksi": 0.0,
               "sweep_effective_length_in": [0.0, 120.0, 240.0, 360.0, 480.0, 600.0, 720.0,
                                             840.0, 960.0, 1080.0, 1200.0]},
    "joint": {"chord_od_in": 36.0, "chord_wt_in": 1.0, "brace_od_in": 20.0, "brace_wt_in": 0.625,
              "brace_angle_deg": 45.0, "chord_fy_ksi": 50.0, "chord_fu_ksi": 65.0,
              "brace_axial_kip": 150.0, "brace_ipb_kip_in": 500.0, "brace_opb_kip_in": 300.0,
              "chord_axial_kip": -500.0, "chord_ipb_kip_in": 1000.0, "chord_opb_kip_in": 0.0,
              "sweep_chord_axial_kip": [-3000.0, -2000.0, -1000.0, -500.0, 0.0, 1000.0, 2000.0,
                                        3000.0]},
}


def json_text(value):
    """Canonical evidence encoding; no paths, clocks or non-finite numbers."""
    return json.dumps(value, sort_keys=True, indent=2, ensure_ascii=False, allow_nan=False) + "\n"


def _member_row(result):
    return {"status": result.status, "unity_check": result.unity_check,
            "allowable_ksi": result.allowable_stress}


def calculate(scratch):
    """Run the public jacket_topside functions on the synthetic basis."""
    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    from digitalmodel.structural.jacket_topside import (
        ChordLoads, JointGeometry, JointLoads, MemberLoads, TubularSection,
        axial_compression_uc, joint_strength_uc, member_checks,
    )

    m, j = INPUTS["member"], INPUTS["joint"]

    def section(kl):
        return TubularSection(m["outer_diameter_in"], m["wall_thickness_in"], m["yield_strength_ksi"],
                              m["elastic_modulus_ksi"], kl)

    loads = MemberLoads(fa=m["fa_ksi"], fb=m["fb_ksi"], Cm=m["Cm"],
                        hydrostatic_pressure=m["hydrostatic_pressure_ksi"])
    sec = section(m["effective_length_in"])
    checks = member_checks(sec, loads)
    comp, comb = checks["axial_compression"], checks["combined"]
    member = {
        "area_in2": sec.cross_sectional_area, "inertia_in4": sec.moment_of_inertia,
        "radius_of_gyration_in": sec.radius_of_gyration, "slenderness": sec.slenderness_ratio,
        "dt_ratio": sec.dt_ratio, "Cc": comp.details["Cc"], "Fa_ksi": comp.details["Fa"],
        "Fb_ksi": checks["bending"].allowable_stress, "Fe_prime_ksi": comb.details["Fe"],
        "uc_eq1": comb.details["uc_eq1"], "uc_eq2": comb.details["uc_eq2"],
        "checks": {name: _member_row(r) for name, r in checks.items() if name != "governing"},
        "governing": {"check_type": checks["governing"].check_type,
                      "unity_check": checks["governing"].unity_check,
                      "status": checks["governing"].status,
                      "equation": comb.details["governing_equation"]},
        # F1: the default effective length of zero gives the squash allowable 0.6 Fy.
        "Fa_default_effective_length_ksi": axial_compression_uc(
            TubularSection(m["outer_diameter_in"], m["wall_thickness_in"], m["yield_strength_ksi"],
                           m["elastic_modulus_ksi"]), m["fa_ksi"]).allowable_stress,
    }
    sweep = []
    for kl in m["sweep_effective_length_in"]:
        r = member_checks(section(kl), loads)
        sweep.append({"effective_length_in": kl, "slenderness": section(kl).slenderness_ratio,
                      "Fa_ksi": r["axial_compression"].allowable_stress,
                      "combined_uc": r["combined"].unity_check,
                      "equation": r["combined"].details["governing_equation"]})
    member["sweep"] = sweep
    for left, right in zip(sweep, sweep[1:]):
        if left["combined_uc"] <= 1 < right["combined_uc"]:
            lo, hi = left["effective_length_in"], right["effective_length_in"]
            for _ in range(40):
                mid = (lo + hi) / 2
                if member_checks(section(mid), loads)["combined"].unity_check > 1:
                    hi = mid
                else:
                    lo = mid
            member["crossing_ft"] = (lo + hi) / 2 / 12
            break

    geometry = JointGeometry(j["chord_od_in"], j["chord_wt_in"], [j["brace_angle_deg"]],
                             [j["brace_od_in"]], [j["brace_wt_in"]])
    brace = JointLoads(j["brace_axial_kip"], j["brace_ipb_kip_in"], j["brace_opb_kip_in"])

    def joint(pc):
        return joint_strength_uc(geometry, brace, j["chord_fy_ksi"],
                                 ChordLoads(pc, j["chord_ipb_kip_in"], j["chord_opb_kip_in"]),
                                 chord_fu=j["chord_fu_ksi"])

    r = joint(j["chord_axial_kip"])
    d = r.details
    joint_data = {
        "beta": d["beta"], "gamma": d["gamma"], "Fyc_ksi": d["Fyc"], "safety_factor": d["safety_factor"],
        "Qu_axial": d["Qu_axial"]["T/Y"], "Qf_axial": d["Qf_axial"]["T/Y"],
        "Qu_ipb": d["Qu_ipb"], "Qu_opb": d["Qu_opb"], "Qf_moment": d["Qf_moment"],
        "Pa_kip": r.allowable_axial, "Ma_ipb_kip_in": r.allowable_ipb_moment,
        "Ma_opb_kip_in": r.allowable_opb_moment, "interaction_ratio": r.unity_check,
        "passes": r.passes, "joint_type": r.joint_type.value, "assumptions": list(d["assumptions"]),
        "sweep": [{"chord_axial_kip": pc, "Pa_kip": joint(pc).allowable_axial,
                   "Qf_axial": joint(pc).details["Qf_axial"]["T/Y"],
                   "interaction_ratio": joint(pc).unity_check}
                  for pc in j["sweep_chord_axial_kip"]],
    }
    data = {"inputs": INPUTS, "member": member, "joint": joint_data}
    (scratch / "calculation.json").write_text(json_text(data), encoding="utf-8", newline="\n")
    return data


def canonical_results(data):
    """Encode computed floats to 13 significant digits; keep flags, labels and inputs."""
    def walk(value):
        if isinstance(value, bool) or isinstance(value, (int, str)) or value is None:
            return value
        if isinstance(value, float):
            if not math.isfinite(value):
                raise ValueError("Computed results must be finite")
            return float(f"{value:.13g}")
        if isinstance(value, dict):
            return {key: walk(item) for key, item in value.items()}
        if isinstance(value, (list, tuple)):
            return [walk(item) for item in value]
        raise TypeError(f"unexpected result type {type(value).__name__}")

    return {"inputs": data["inputs"], **{k: walk(data[k]) for k in ("member", "joint")}}


def source_link(path, label=None):
    """Link a repository file from the delivered report folder."""
    return f'<a href="../../../../{html.escape(path, quote=True)}">{html.escape(label or path)}</a>'


UNITS = {
    "member_checks": "inches, ksi; applied stresses fa, fb in ksi; shear force V in kips, torsional moment Mt in kip-in → allowable ksi, unity check, PASS/FAIL/NOT_EVALUATED",
    "joint_checks": "inches, degrees, kips, kip-in, ksi → Pa kips, Ma kip-in, interaction ratio, assumptions",
    "hydrostatic_checks": "WSD uses inches, ksi and ft of head. The LRFD hoop check uses mm and MPa. Both return dimensionless unity checks.",
    "dented_axial_screen": "dimensionless ratios → normalized residual capacity (inventoried, not worked here)",
    "damaged_member_screen": "campaign configuration → screening rows (inventoried, not worked here)",
    "workflow": "YAML configuration → JSON and CSV summaries (inventoried, not worked here)",
}


def inventory():
    """Read public functions and classes from source without executing them."""
    rows = []
    for name in [*REVIEWED_MODULES, *INVENTORIED_MODULES]:
        path = f"{PACKAGE}/{name}.py"
        tree = ast.parse((ROOT / path).read_text(encoding="utf-8"))
        callables = []
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                args = ", ".join(arg.arg for arg in [*node.args.args, *node.args.kwonlyargs])
                callables.append(f"{node.name}({args}) [line {node.lineno}]")
            elif isinstance(node, ast.ClassDef) and not node.name.startswith("_"):
                callables.append(f"{node.name} [line {node.lineno}]")
        entries = "<br>".join(html.escape(item) for item in callables)
        rows.append(f'<tr><td>{source_link(path, name)}</td><td><code>{entries}</code></td>'
                    f'<td>{html.escape(UNITS[name])}</td></tr>')
    return "".join(rows)


def _rows(values):
    """Table rows of (label, value, unit, basis, format)."""
    return "".join(f'<tr><td>{html.escape(label)}</td><td>{format(value, fmt)}</td>'
                   f'<td>{html.escape(unit)}</td><td>{basis}</td></tr>'
                   for label, value, unit, basis, fmt in values)


# ---------------------------------------------------------------- figures
COLORS = ["#1f5f8b", "#c4612b", "#5c7d2e", "#7a4f9a"]


def _ticks(lo, hi, count=5):
    """Evenly spaced linear ticks with a round step."""
    raw = (hi - lo) / count
    mag = 10 ** math.floor(math.log10(raw))
    step = min((k * mag for k in (1, 2, 2.5, 5, 10) if k * mag >= raw), default=10 * mag)
    first = math.ceil(lo / step) * step
    return [first + i * step for i in range(int((hi - first) / step + 1e-9) + 1)]


def svg_chart(fig_id, title, xlabel, ylabel, series, *, xlim, ylim, hlines=(), vlines=()):
    """Return an inline SVG line chart. series: (label, xs, ys, dashed)."""
    width, height, left, right, top, bottom = 640, 340, 78, 20, 20, 70
    pw, ph = width - left - right, height - top - bottom

    def px(x):
        return left + (x - xlim[0]) / (xlim[1] - xlim[0]) * pw

    def py(y):
        return top + ph - (y - ylim[0]) / (ylim[1] - ylim[0]) * ph

    out = [f'<svg id="{fig_id}" role="img" aria-labelledby="{fig_id}-t" viewBox="0 0 {width} {height}" '
           f'width="100%" style="max-width:{width}px;background:#fff">',
           f'<title id="{fig_id}-t">{html.escape(title)}</title>',
           f'<rect x="{left}" y="{top}" width="{pw}" height="{ph}" fill="none" stroke="#555"/>']
    for x in _ticks(*xlim):
        out.append(f'<line x1="{px(x):.2f}" y1="{top + ph}" x2="{px(x):.2f}" y2="{top + ph + 5}" stroke="#555"/>'
                   f'<text x="{px(x):.2f}" y="{top + ph + 18}" font-size="11" text-anchor="middle">{x:g}</text>')
    for y in _ticks(*ylim):
        out.append(f'<line x1="{left - 5}" y1="{py(y):.2f}" x2="{left + pw}" y2="{py(y):.2f}" stroke="#ddd"/>'
                   f'<text x="{left - 8}" y="{py(y) + 4:.2f}" font-size="11" text-anchor="end">{y:g}</text>')
    for value, label in hlines:
        out.append(f'<line x1="{left}" y1="{py(value):.2f}" x2="{left + pw}" y2="{py(value):.2f}" '
                   f'stroke="#999" stroke-dasharray="2 3"/><text x="{left + pw - 4}" y="{py(value) - 4:.2f}" '
                   f'font-size="10" text-anchor="end" fill="#444">{html.escape(label)}</text>')
    for value, label in vlines:
        out.append(f'<line x1="{px(value):.2f}" y1="{top}" x2="{px(value):.2f}" y2="{top + ph}" '
                   f'stroke="#999" stroke-dasharray="2 3"/><text x="{px(value) + 4:.2f}" y="{top + 12}" '
                   f'font-size="10" fill="#444">{html.escape(label)}</text>')
    for i, (label, xs, ys, dashed) in enumerate(series):
        color = COLORS[i % len(COLORS)]
        points = " ".join(f"{px(x):.2f},{py(y):.2f}" for x, y in zip(xs, ys))
        dash = ' stroke-dasharray="6 4"' if dashed else ""
        out.append(f'<polyline points="{points}" fill="none" stroke="{color}" stroke-width="2"{dash}/>')
        out.extend(f'<circle cx="{px(x):.2f}" cy="{py(y):.2f}" r="3" fill="{color}"/>'
                   for x, y in zip(xs, ys))
        out.append(f'<line x1="{left + 10 + 250 * i}" y1="{height - 14}" x2="{left + 34 + 250 * i}" '
                   f'y2="{height - 14}" stroke="{color}" stroke-width="2"{dash}/>'
                   f'<text x="{left + 40 + 250 * i}" y="{height - 10}" font-size="11">{html.escape(label)}</text>')
    out.append(f'<text x="{left + pw / 2}" y="{top + ph + 36}" font-size="12" text-anchor="middle">'
               f'{html.escape(xlabel)}</text>')
    out.append(f'<text transform="translate(16 {top + ph / 2}) rotate(-90)" font-size="12" '
               f'text-anchor="middle">{html.escape(ylabel)}</text></svg>')
    return "".join(out)


def figures(data):
    """Two figures drawn from the canonical results only."""
    ms = data["member"]["sweep"]
    kl = [r["effective_length_in"] / 12 for r in ms]
    fy = data["inputs"]["member"]["yield_strength_ksi"]
    fig1 = svg_chart("fig1", "Allowable compression and combined unity check against effective length",
                     "Effective length kL (ft)", "Fa / Fy and combined unity check (dimensionless)",
                     [("Fa / Fy (Eq. 3.2.2-1)", kl, [r["Fa_ksi"] / fy for r in ms], False),
                      ("combined UC (Sec. 3.3.1)", kl, [r["combined_uc"] for r in ms], True)],
                     xlim=(0, 100), ylim=(0, 1.5), hlines=[(1.0, "UC = 1")],
                     vlines=[(data["inputs"]["member"]["effective_length_in"] / 12, "worked case")])
    js = data["joint"]["sweep"]
    fig2 = svg_chart("fig2", "T/Y joint axial capacity against chord axial load",
                     "Chord axial load Pc (kips, tension positive)", "Allowable brace axial load Pa (kips)",
                     [("Pa = Qu Qf Fyc T² / (FS sin θ)", [r["chord_axial_kip"] for r in js],
                       [r["Pa_kip"] for r in js], False)],
                     xlim=(-3000, 3000), ylim=(0, 800),
                     hlines=[(data["inputs"]["joint"]["brace_axial_kip"], "brace load 150 kips")],
                     vlines=[(data["inputs"]["joint"]["chord_axial_kip"], "worked case")])
    return fig1, fig2


def render(data):
    """Render every result cell and figure from the canonical results."""
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / STYLE[0]).read_text(encoding="utf-8"), flags=re.S)
    exemplar = (ROOT / STYLE[1]).read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = "\n".join(line.rstrip() for line in brand.splitlines())
    layout = "\n".join(line.rstrip() for line in layout.splitlines())
    history = "".join("<tr>" + "".join(f"<td>{html.escape(row[key])}</td>"
                      for key in ("revision", "date", "change")) + "</tr>" for row in CHANGES)
    i, m, j = data["inputs"], data["member"], data["joint"]
    mi, ji = i["member"], i["joint"]
    gov = m["governing"]
    fig1, fig2 = figures(data)
    member_rows = _rows([
        ("Area A", m["area_in2"], "in²", "[M, H1]", ".3f"),
        ("Second moment I", m["inertia_in4"], "in⁴", "[M, H1]", ".1f"),
        ("Radius of gyration r", m["radius_of_gyration_in"], "in", "[M, H1]", ".3f"),
        ("Slenderness kL/r", m["slenderness"], "dimensionless", "[M, H1]", ".3f"),
        ("Column threshold Cc", m["Cc"], "dimensionless", "[M, H2]", ".3f"),
        ("Allowable compression Fa (Eq. 3.2.2-1)", m["Fa_ksi"], "ksi", "[M, H2]", ".3f"),
        ("Allowable bending Fb (Eq. 3.2.3-1b)", m["Fb_ksi"], "ksi", "[M, H3]", ".3f"),
        ("Euler stress over safety factor F'e", m["Fe_prime_ksi"], "ksi", "[M, H4]", ".3f"),
        ("Eq. 3.3.1-1 interaction", m["uc_eq1"], "dimensionless", "[M, H4]", ".3f"),
        ("Eq. 3.3.1-2 interaction", m["uc_eq2"], "dimensionless", "[M, H4]", ".3f"),
        ("Fa with effective length left at its default", m["Fa_default_effective_length_ksi"], "ksi", "[M, F1]", ".3f"),
    ])
    check_rows = "".join(
        f'<tr><td>{html.escape(name)}</td><td>{html.escape(row["status"])}</td>'
        f'<td>{format(row["unity_check"], ".3f")}</td>'
        f'<td>{"n/a" if row["allowable_ksi"] is None else format(row["allowable_ksi"], ".3f")}</td></tr>'
        for name, row in m["checks"].items())
    joint_rows = _rows([
        ("β = d/D", j["beta"], "dimensionless", "[J, H5]", ".4f"),
        ("γ = D/(2T)", j["gamma"], "dimensionless", "[J, H5]", ".3f"),
        ("Fyc = min(Fy, 0.8 Fu)", j["Fyc_ksi"], "ksi", "[J, H5]", ".3f"),
        ("Qu, axial compression, T/Y", j["Qu_axial"], "dimensionless", "[J, H5]", ".4f"),
        ("Qf, axial", j["Qf_axial"], "dimensionless", "[J, H6]", ".4f"),
        ("Qu, in-plane bending", j["Qu_ipb"], "dimensionless", "[J, H5]", ".4f"),
        ("Qu, out-of-plane bending", j["Qu_opb"], "dimensionless", "[J, H5]", ".4f"),
        ("Qf, moment", j["Qf_moment"], "dimensionless", "[J, H6]", ".4f"),
        ("Pa (Eq. 4.3-1a)", j["Pa_kip"], "kips", "[J, H7]", ".3f"),
        ("Ma, in-plane (Eq. 4.3-1b)", j["Ma_ipb_kip_in"], "kip-in", "[J, H7]", ".1f"),
        ("Ma, out-of-plane (Eq. 4.3-1b)", j["Ma_opb_kip_in"], "kip-in", "[J, H7]", ".1f"),
        ("Interaction ratio IR (Eq. 4.3-5)", j["interaction_ratio"], "dimensionless", "[J, H7]", ".3f"),
    ])
    sweep_rows = "".join(
        f'<tr><td>{r["chord_axial_kip"]:.0f}</td><td>{r["Qf_axial"]:.4f}</td><td>{r["Pa_kip"]:.3f}</td>'
        f'<td>{r["interaction_ratio"]:.3f}</td></tr>' for r in j["sweep"])
    assumptions = "".join(f"<li>{html.escape(a)}</li>" for a in j["assumptions"])
    references = "".join(f'<li>{source_link(path)}; SHA-256: '
                         f'<code>{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>'
                         for path in SOURCES)
    payload = json_text(data).replace("<", "\\u003c").replace("&", "\\u0026")
    fa_gain = 100 * (m["Fa_default_effective_length_ksi"] / m["Fa_ksi"] - 1)
    peak = max(j["sweep"], key=lambda r: r["Pa_kip"])
    low = min(j["sweep"], key=lambda r: r["Pa_kip"])
    first_fail = next((r for r in m["sweep"] if r["combined_uc"] > 1.0), None)
    fail_text = ("no length in the sweep exceeds a unity check of 1" if first_fail is None else
                 f"UC reaches 1 at {m['crossing_ft']:.4f} ft. The first failing sample is {first_fail['effective_length_in'] / 12:.0f} ft")
    return f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Jacket and topside module analysis</title><style>{brand}\n{layout}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>Jacket and topside module analysis</h1><p>API RP 2A-WSD tubular member and simple joint checks</p></header>
<nav aria-label="Evidence"><a href="results.json">Canonical results</a> · <a href="manifest.json">Byte manifest</a> · <a href="README.md">Rebuild instructions</a> · <a href="#changes-panel">Change history</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic {mi["outer_diameter_in"]:.0f} in × {mi["wall_thickness_in"]:.3f} in tubular member (Fy = {mi["yield_strength_ksi"]:.0f} ksi, kL = {mi["effective_length_in"]:.0f} in) carrying fa = {mi["fa_ksi"]:.3f} ksi compression and fb = {mi["fb_ksi"]:.3f} ksi bending, the governing check is the Eq. {html.escape(gov["equation"])} combined interaction with unity check {gov["unity_check"]:.3f} against the limit 1.0 ({html.escape(gov["status"])}). For the synthetic T/Y joint (36 in × 1.000 in chord, 20 in × 0.625 in brace at {ji["brace_angle_deg"]:.0f}°) with {ji["brace_axial_kip"]:.0f} kips brace compression and {abs(ji["chord_axial_kip"]):.0f} kips chord compression, the Eq. 4.3-5 interaction ratio is {j["interaction_ratio"]:.3f} against 1.0. The public functions reproduce independent hand values for every number in this report [H1 to H7]. Two review findings are open (F1 and F2). F1 is a default that overstates the compression allowable by {fa_gain:.1f} % for this member when the effective length is omitted. Qualification of the clause text against the licensed API RP 2A-WSD copy is NOT_EVALUATED.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Report revisions; the same rows are in <a href="changes.json">changes.json</a>.</p>
<h2 id="s2">2. Context and scope</h2>
<p>Reviewed source revision: <code>{REVIEWED_REVISION}</code>; the manifest binds the exact source bytes. The package supplies working-stress unity checks for tubular members to API RP 2A-WSD, 21st edition, Sec. 3.2 and 3.3 [M], and the simple tubular joint strength check of Sec. 4.3 as revised by Supplement 2 (2005) and Supplement 3 (October 2007) [J]. The worked examples here cover <code>member_checks</code> and <code>joint_strength_uc</code>. The hydrostatic collapse module, the dented and damaged member screens and the workflow are inventoried below and are NOT_EVALUATED in this report; the hydrostatic checks are exercised only with zero net external pressure. The package carries no global frame analysis; member stresses and joint loads are caller inputs (knowledge pack [A], section 1).</p>
<table><thead><tr><th>Source</th><th>Public functions and classes (parameter names)</th><th>Input → output and units</th></tr></thead><tbody>{inventory()}</tbody></table>
<p class="caption">Table 2. Public API of <code>structural/jacket_topside</code>, read from source.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for this report. None is a project member, load case or certified material; each would need a project basis before use.</p>
<table><thead><tr><th>Input</th><th>Value and units</th><th>Basis</th></tr></thead><tbody>
<tr><td>Member outside diameter, wall thickness</td><td>{mi["outer_diameter_in"]:.3f} in, {mi["wall_thickness_in"]:.3f} in</td><td>Synthetic</td></tr>
<tr><td>Member yield strength, elastic modulus</td><td>{mi["yield_strength_ksi"]:.3f} ksi, {mi["elastic_modulus_ksi"]:.0f} ksi</td><td>Synthetic; modulus stated, not inherited from the code default</td></tr>
<tr><td>Effective length kL</td><td>{mi["effective_length_in"]:.0f} in</td><td>Synthetic; already includes the effective length factor</td></tr>
<tr><td>Applied axial compressive stress fa, resultant bending stress fb, Cm</td><td>{mi["fa_ksi"]:.3f} ksi, {mi["fb_ksi"]:.3f} ksi, {mi["Cm"]}</td><td>Synthetic; Cm stated, not inherited from the code default</td></tr>
<tr><td>Net external pressure</td><td>{mi["hydrostatic_pressure_ksi"]:.3f} ksi</td><td>Synthetic: member above water, so Sec. 3.2.5 and 3.3.4 are trivially satisfied</td></tr>
<tr><td>Chord outside diameter, wall; brace outside diameter, wall; brace angle</td><td>{ji["chord_od_in"]:.3f} in, {ji["chord_wt_in"]:.3f} in; {ji["brace_od_in"]:.3f} in, {ji["brace_wt_in"]:.3f} in; {ji["brace_angle_deg"]:.0f}°</td><td>Synthetic; one brace, no thickened can</td></tr>
<tr><td>Chord yield and tensile strength</td><td>{ji["chord_fy_ksi"]:.3f} ksi, {ji["chord_fu_ksi"]:.3f} ksi</td><td>Synthetic</td></tr>
<tr><td>Brace axial (compression positive), in-plane and out-of-plane moment</td><td>{ji["brace_axial_kip"]:.0f} kips, {ji["brace_ipb_kip_in"]:.0f} kip-in, {ji["brace_opb_kip_in"]:.0f} kip-in</td><td>Synthetic</td></tr>
<tr><td>Chord axial (tension positive), in-plane and out-of-plane moment</td><td>{ji["chord_axial_kip"]:.0f} kips, {ji["chord_ipb_kip_in"]:.0f} kip-in, {ji["chord_opb_kip_in"]:.0f} kip-in</td><td>Synthetic</td></tr>
</tbody></table>
<p class="caption">Table 3. Synthetic input basis.</p>
<details><summary>Machine-readable inputs</summary><pre>{html.escape(json_text(i))}</pre></details>
<h2 id="s4">4. Method</h2>
<p>[M] Column allowable Fa = [1 − (kL/r)²/(2Cc²)] Fy / [5/3 + 3(kL/r)/(8Cc) − (kL/r)³/(8Cc³)] for kL/r &lt; Cc = (2π²E/Fy)^½, otherwise 12π²E/(23(kL/r)²) (Eq. 3.2.2-1 and -2); for D/t &gt; 60 the local buckling stress replaces Fy (Sec. 3.2.2.b). Bending allowable Fb from Eq. 3.2.3-1a to -1c by D/t against 1500/Fy and 3000/Fy (Fy in ksi). Combined compression and bending: when fa/Fa &gt; 0.15 both Eq. 3.3.1-1, fa/Fa + Cm fb/[(1 − fa/F′e) Fb] ≤ 1, and Eq. 3.3.1-2, fa/(0.6Fy) + fb/Fb ≤ 1, with F′e = 12π²E/(23(kL/r)²); otherwise Eq. 3.3.1-3. Limits are compared with 1e-9 relative equality [L]. [J] Pa = Qu Qf Fyc T²/(FS sin θ) and Ma = Qu Qf Fyc T² d/(FS sin θ) (Eq. 4.3-1a and -1b), FS = 1.60 (Sec. 4.3.2); Qu from Table 4.3-1; Qf = 1 + C1(FS Pc/Py) − C2(FS M_ipb/Mp) − C3 A², A² = (FS Pc/Py)² + (FS Mc/Mp)², with C1 to C3 from Table 4.3-2, Py = Fyc A and Mp = Fyc (D³ − (D − 2T)³)/6 (Eq. 4.3-2 and -3); IR = |P/Pa| + (M/Ma)²_ipb + |M/Ma|_opb (Eq. 4.3-5). The equation and clause attributions are those stated in the module docstrings; the knowledge pack records that clause text is not checked against the licensed copy [A, section 3].</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H1] Inner diameter 36 − 2 × 1 = 34 in. A = π/4 (36² − 34²) = 35π in²; I = π/64 (36⁴ − 34⁴) = 5363.75π in⁴; r = (I/A)^½; kL/r = 480/r.</p>
<p>[H2] Cc = (2π² × 29000/50)^½. D/t = 36 ≤ 60, so Fy is not reduced for local buckling. With ρ = (kL/r)/Cc, Fa = (1 − ρ²/2) × 50/(5/3 + 3ρ/8 − ρ³/8).</p>
<p>[H3] 1500/50 = 30 &lt; D/t = 36 ≤ 3000/50 = 60, so Eq. 3.2.3-1b applies: Fb = (0.84 − 1.74 × 50 × 36/29000) × 50 = (0.84 − 0.108) × 50 = 36.6 ksi.</p>
<p>[H4] fa/Fa = 10/Fa &gt; 0.15, so both interactions apply. F′e = 12π² × 29000/(23 (kL/r)²). Eq. 3.3.1-1: 10/Fa + 0.85 × 12/[(1 − 10/F′e) × 36.6]. Eq. 3.3.1-2: 10/30 + 12/36.6 = 0.333 + 0.328.</p>
<p>[H5] β = 20/36 = 5/9, γ = 36/2 = 18, θ = 45°. Fyc = min(50, 0.8 × 65 = 52) = 50 ksi. T/Y compression: Qu = 2.8 + min(20 + 0.8 × 18, 36) β^1.6 = 2.8 + 34.4 β^1.6. In-plane: Qu = (5 + 0.7 × 18) β^1.2 = 17.6 β^1.2. Out-of-plane: Qu = 2.5 + (4.5 + 0.2 × 18) β^2.6 = 2.5 + 8.1 β^2.6.</p>
<p>[H6] Py = 50 × 35π kips; Mp = 50 × (36³ − 34³)/6 = 50 × 7352/6 kip-in. FS Pc/Py = 1.6 × (−500)/Py; FS M/Mp = 1.6 × 1000/Mp for both the in-plane and the resultant chord moment. T/Y axial (C1, C2, C3) = (0.3, 0.0, 0.8); moment (0.2, 0.0, 0.4).</p>
<p>[H7] Fyc T²/(FS sin θ) = 50/(1.6 sin 45°) kips; Pa = Qu Qf × that; Ma = Qu Qf × that × 20 in. IR = 150/Pa + (500/Ma_ipb)² + 300/Ma_opb.</p>
<h2 id="s6">6. Checks</h2>
<p>The report tests [Q] evaluate H1 to H7 in their own code, from the closed forms above, and compare them with the canonical results and with a fresh run of the public functions. Relative tolerance is 1e-12, which covers floating-point and 13-digit serialization roundoff. A negative control changes a delivered value, regenerates an internally consistent report and manifest, and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The existing clause tests [T] cover each equation branch separately.</p>
<h2 id="s7">7. Results</h2>
<p>Every cell and figure is formatted from the canonical results; values carry 13 significant digits in <a href="results.json">results.json</a>.</p>
<table><thead><tr><th>Member quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{member_rows}</tbody></table>
<p class="caption">Table 4. Section properties, allowables and interactions for the synthetic member.</p>
<table><thead><tr><th>Check</th><th>Status</th><th>Unity check</th><th>Allowable (ksi)</th></tr></thead><tbody>{check_rows}</tbody></table>
<p class="caption">Table 5. Member check statuses from <code>member_checks</code>; governing {html.escape(gov["check_type"])}, Eq. {html.escape(gov["equation"])}, unity check {gov["unity_check"]:.3f} against 1.0. n/a: the check returns no allowable stress at zero pressure.</p>
<figure>{fig1}<figcaption>Figure 1. Fa/Fy and the combined unity check against effective length for the synthetic member and stresses; {fail_text}. At kL = 0 the allowable is 0.6 Fy, the value a caller receives when the effective length is omitted (F1).</figcaption></figure>
<table><thead><tr><th>Joint quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{joint_rows}</tbody></table>
<p class="caption">Table 6. T/Y joint strength factors, capacities and interaction ratio ({"PASS" if j["passes"] else "FAIL"} against IR ≤ 1.0).</p>
<p>Assumptions the function reports from inputs that were not given:</p><ul>{assumptions}</ul>
<table><thead><tr><th>Chord axial (kips)</th><th>Qf, axial</th><th>Pa (kips)</th><th>IR</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 7. Axial capacity and interaction ratio against chord axial load (tension positive), other loads as in Table 3.</p>
<figure>{fig2}<figcaption>Figure 2. Allowable brace axial load against chord axial load. Chord compression lowers Qf through both the linear C1 term and the quadratic C3 A² term; chord tension raises it through C1 until the quadratic term governs. In this sweep Pa peaks at Pc = {peak["chord_axial_kip"]:.0f} kips ({peak["Pa_kip"]:.3f} kips) and is lowest at Pc = {low["chord_axial_kip"]:.0f} kips ({low["Pa_kip"]:.3f} kips).</figcaption></figure>
<details><summary>Canonical calculation data</summary><pre>{html.escape(json_text(data))}</pre></details>
<h2 id="s8">8. Limits / NOT_EVALUATED and review findings</h2>
<p>Open, recorded without changing the method:</p>
<ul><li>F1. <code>TubularSection.effective_length</code> defaults to 0.0, which gives kL/r = 0 and Fa = 0.6 Fy. For the worked member that is {m["Fa_default_effective_length_ksi"]:.3f} ksi instead of {m["Fa_ksi"]:.3f} ksi, {fa_gain:.1f} % higher, with no flag in the result. A compression member checked without a stated length is reported against its squash allowable. The knowledge pack records the default [A, section 2]; making the length required changes the public signature and is left to a separate change.</li>
<li>F2. <code>MemberLoads.Cm</code> defaults to 0.85 and <code>TubularSection.elastic_modulus</code> to 29,000 ksi. Cm depends on the end restraint and the moment distribution (Sec. 3.3.1), so a single default can understate amplification for a member with unrestrained ends. The worked example states both values.</li>
<li>F3, fixed. When Eq. 3.3.1-2 governs, the reported axial allowable is 0.6 Fy (30 ksi here) for both compression and tension.</li></ul>
<p>Not evaluated: the clause text, the table coefficients and the edition statements against the licensed API RP 2A-WSD copy; hydrostatic collapse with a non-zero pressure (Sec. 3.2.5, 3.3.3, 3.3.4); K and X joints, the gap factor, thickened cans and load-path classification (Sec. 4.2.4); overlapping and grouted joints (Sec. 4.4, 4.5) and the minimum joint capacity rule (Sec. 4.2.3), which the module does not implement; the one-third increase; the dented and damaged member screens; the workflow files. No global analysis produced the stresses, so the results say nothing about a real structure.</p>
<h2 id="s9">9. Way forward</h2>
<p>A K joint and an X joint worked example with a stated gap and load split, and a member with non-zero hydrostatic pressure, are the next additions to this report. F1 is recommended to be closed by making <code>effective_length</code> a required input of the compression path, with a test that fails on the current default; F2 remains open. Project use needs member stresses from a frame analysis, a stated effective length factor and Cm per member, and verification of each equation against the licensed edition.</p>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[M] {source_link(f"{PACKAGE}/member_checks.py")}: member allowables and interactions, API RP 2A-WSD 21st edition, Sec. 3.2.1 to 3.2.3 and 3.3.1, as cited in the module.</li>
<li>[J] {source_link(f"{PACKAGE}/joint_checks.py")}: joint strength, API RP 2A-WSD 21st edition with Errata and Supplement 3 (October 2007), Sec. 4.3, Eq. 4.3-1 to 4.3-5, Tables 4.3-1 and 4.3-2, as cited in the module.</li>
<li>[L] {source_link(LIMITS)}: limit comparison with 1e-9 relative equality.</li>
<li>[A] {source_link(PACK)}: module knowledge pack with source dispositions and open items.</li>
<li>[T] {source_link(MEMBER_TEST)} and {source_link(JOINT_TEST)}: existing clause tests.</li>
<li>[Q] {source_link(REPORT_TEST)}: hand checks, negative control, links and byte rebuild.</li>
<li>[H1] to [H7]: hand calculations in section 5. [F1] to [F3]: findings in section 8.</li></ul>
<p>Source register bound by the manifest:</p><ul>{references}</ul>
<details id="changes-panel"><summary>Change history</summary><pre>{html.escape(json_text(CHANGES))}</pre><a href="changes.json">Machine-readable change history</a></details>
<script id="calculation" type="application/json">{payload}</script>
</main></body></html>
'''


def readme():
    """Return the deterministic delivery guide."""
    return """# Jacket and topside module analysis

[index.html](index.html) inventories the public API of
`src/digitalmodel/structural/jacket_topside`, works one synthetic tubular
member (API RP 2A-WSD Sec. 3.2 and 3.3) and one synthetic T/Y joint (Sec. 4.3,
Supplement 3) by hand against the public functions, and records the two open
findings F1 and F2 and the correction to F3. All inputs are synthetic; clause verification against the
licensed API RP 2A-WSD copy is `NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_jacket_topside_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/jacket_topside
```

Scratch must be outside the checkout. Both arguments are required. The output
directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. Figures are inline SVG inside `index.html`.
[results.json](results.json) holds computed values at 13 significant digits.
[manifest.json](manifest.json) binds the delivered files, the builder and every
source file by SHA-256; it excludes itself. [changes.json](changes.json)
matches the revision table.

Run `tests/reporting/test_jacket_topside_module_report.py`. Its expected values
are hand calculations, not builder output, so a coherently regenerated wrong
value fails even when every digest matches. A change to a bound source file
requires a rebuild.
"""


def build(scratch, output_dir):
    """Calculate in scratch, then write the five deterministic deliverables."""
    data = canonical_results(calculate(scratch))
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": readme()}
    for name, content in outputs.items():
        (output_dir / name).write_text(content, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1,
        "digest_convention": "SHA-256 over exact UTF-8 delivered bytes with LF line endings; manifest excludes itself.",
        "reviewed_source_revision": REVIEWED_REVISION,
        "generator": Path(__file__).resolve().relative_to(ROOT).as_posix(),
        "generator_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "sources": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest() for path in SOURCES},
        "artifacts": {name: hashlib.sha256((output_dir / name).read_bytes()).hexdigest() for name in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    """Parse explicit calculation and delivery locations."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    build(args.scratch, args.output_dir)


if __name__ == "__main__":
    main()
