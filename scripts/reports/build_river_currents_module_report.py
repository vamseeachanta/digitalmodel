# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the river_currents module report from committed code and inputs.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions are executed; no licensed solver is run.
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
PACKAGE = "src/digitalmodel/hydrodynamics/river_currents"
REVIEWED_REVISION = "0c3b4e260b81da34943354fb26a68660d576d862"
BASIS = "examples/hydrodynamics/river_currents/basis.json"
PROFILE_TEST = "tests/hydrodynamics/river_currents/test_profiles.py"
FIX_TEST = "tests/hydrodynamics/river_currents/test_review_fixes_3328.py"
REPORT_TEST = "tests/reporting/test_river_currents_module_report.py"
OCIMF = "src/digitalmodel/hydrodynamics/ocimf_loading.py"
PACK = f"{PACKAGE}/docs/agent-pack.md"
REVIEWED_MODULES = ["profiles", "bank_effects", "extremes", "vessel_forces", "examples"]
STYLE = ["docs/api/_assets/brand.css", "docs/api/cfd/turbulent-flat-plate-verification.html"]
SOURCES = [f"{PACKAGE}/{name}.py" for name in ["__init__", *REVIEWED_MODULES]] + [
    BASIS, OCIMF, PACK, PROFILE_TEST, FIX_TEST, REPORT_TEST, *STYLE,
]
CHANGES = [{"revision": "A", "date": "2026-12-20", "change":
            "Initial module report for #3328: public API inventory, hand-checked profile, "
            "bank, extreme and towing values, and review findings F1 to F3 corrected."}]
# Synthetic fixture values of the existing profile tests [T]; not a measured river.
PROFILE_INPUTS = {
    "power_law": {"total_depth_m": 10.0, "surface_velocity_m_s": 2.0, "exponent_m": 6.0,
                  "height_above_bed_m": 5.0},
    "log_law": {"total_depth_m": 10.0, "shear_velocity_m_s": 0.1, "roughness_height_m": 0.01,
                "von_karman": 0.41, "height_above_bed_m": 1.0},
}


def json_text(value):
    """Canonical evidence encoding; no paths, clocks or non-finite numbers."""
    return json.dumps(value, sort_keys=True, indent=2, ensure_ascii=False, allow_nan=False) + "\n"


def calculate(scratch):
    """Run the public profile functions and the committed worked-example basis."""
    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    from digitalmodel.hydrodynamics.river_currents import (
        log_law_depth_averaged, log_law_profile, power_law_depth_averaged, power_law_profile,
    )
    from digitalmodel.hydrodynamics.river_currents.examples import compute

    p, g = PROFILE_INPUTS["power_law"], PROFILE_INPUTS["log_law"]
    basis = json.loads((ROOT / BASIS).read_text(encoding="utf-8"))
    data = {
        "profile_inputs": PROFILE_INPUTS,
        "profiles": {
            "power_law_speed_m_s": power_law_profile(
                p["height_above_bed_m"], p["total_depth_m"], p["surface_velocity_m_s"],
                p["exponent_m"]),
            "power_law_depth_average_m_s": power_law_depth_averaged(
                p["total_depth_m"], p["surface_velocity_m_s"], p["exponent_m"]),
            "log_law_speed_m_s": log_law_profile(
                g["height_above_bed_m"], g["shear_velocity_m_s"], g["roughness_height_m"],
                g["von_karman"]),
            "log_law_depth_average_m_s": log_law_depth_averaged(
                g["total_depth_m"], g["shear_velocity_m_s"], g["roughness_height_m"],
                g["von_karman"]),
        },
        "basis_revision": basis["revision"],
        "worked_example": compute(basis),
    }
    (scratch / "calculation.json").write_text(json_text(data), encoding="utf-8", newline="\n")
    return data


def canonical_results(data):
    """Encode computed floats to 13 significant digits; keep counts, flags and inputs."""
    def walk(value):
        if isinstance(value, bool) or isinstance(value, (int, str)) or value is None:
            return value
        if isinstance(value, float):
            if not math.isfinite(value):
                raise ValueError("Computed results must be finite")
            return float(f"{value:.13g}")
        if isinstance(value, dict):
            return {key: walk(item) for key, item in value.items()}
        raise TypeError(f"unexpected result type {type(value).__name__}")

    return {"profile_inputs": data["profile_inputs"], "basis_revision": data["basis_revision"],
            "profiles": walk(data["profiles"]), "worked_example": walk(data["worked_example"])}


def source_link(path, label=None):
    """Link a repository file from the delivered report folder."""
    return f'<a href="../../../../{html.escape(path, quote=True)}">{html.escape(label or path)}</a>'


def inventory():
    """Read public functions and parameters from source without executing them."""
    units = {
        "profiles": "heights and depth m, speeds m/s, exponent and kappa dimensionless → speed m/s or (heights m, speeds m/s)",
        "bank_effects": "positions, widths, depths, beam, draft, radius m; speed m/s; gravity m/s² → dimensionless factors or water-level rise m",
        "extremes": "speeds or discharges in any one unit; return period years → dimensionless Weibull shape plus Gumbel location, both scales and return levels in the input unit",
        "vessel_forces": "vessel m, profile m/s, density kg/m³, direction deg → surge and sway N, yaw N m; capacities N and N m → verdict",
        "examples": "basis JSON in SI units → results dictionary, HTML page, SHA-256 manifest",
    }
    rows = []
    for name in REVIEWED_MODULES:
        path = f"{PACKAGE}/{name}.py"
        tree = ast.parse((ROOT / path).read_text(encoding="utf-8"))
        callables = []
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                args = ", ".join(arg.arg for arg in [*node.args.args, *node.args.kwonlyargs])
                callables.append(f"{node.name}({args}) [line {node.lineno}]")
            elif isinstance(node, ast.ClassDef) and not node.name.startswith("_"):
                callables.append(f"{node.name} [line {node.lineno}]")
                for method in node.body:
                    if isinstance(method, ast.FunctionDef) and not method.name.startswith("_"):
                        args = ", ".join(a.arg for a in method.args.args if a.arg != "self")
                        callables.append(f"{node.name}.{method.name}({args}) [line {method.lineno}]")
        entries = "<br>".join(html.escape(item) for item in callables)
        rows.append(f'<tr><td>{source_link(path, name)}</td><td><code>{entries}</code></td>'
                    f'<td>{html.escape(units[name])}</td></tr>')
    return "".join(rows)


def _rows(values):
    """Table rows of (label, value, unit, basis); values shown to three decimals."""
    return "".join(f'<tr><td>{html.escape(label)}</td><td>{value:.3f}</td>'
                   f'<td>{html.escape(unit)}</td><td>{basis}</td></tr>'
                   for label, value, unit, basis in values)


def render(data, basis):
    """Render every result cell from the canonical results."""
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / STYLE[0]).read_text(encoding="utf-8"), flags=re.S)
    exemplar = (ROOT / STYLE[1]).read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = "\n".join(line.rstrip() for line in brand.splitlines())
    layout = "\n".join(line.rstrip() for line in layout.splitlines())
    history = "".join("<tr>" + "".join(f"<td>{html.escape(row[key])}</td>"
                      for key in ("revision", "date", "change")) + "</tr>" for row in CHANGES)
    pr, b = data["profiles"], data["worked_example"]["bank_and_extremes"]
    t = data["worked_example"]["towing"]
    bi, ei, ti = basis["bank"], basis["extremes"], basis["towing"]
    profile_rows = _rows([
        ("Power law, speed at 5 m above bed", pr["power_law_speed_m_s"], "m/s", "[P, T, H1]"),
        ("Power law, depth average", pr["power_law_depth_average_m_s"], "m/s", "[P, T, H1]"),
        ("Log law, speed at 1 m above bed", pr["log_law_speed_m_s"], "m/s", "[P, T, H2]"),
        ("Log law, depth average", pr["log_law_depth_average_m_s"], "m/s", "[P, T, H2]"),
    ])
    bank_rows = _rows([
        ("Lateral factor, centre", b["centre_factor"], "dimensionless", "[K, B, H3]"),
        ("Lateral factor, quarter width", b["quarter_width_factor"], "dimensionless", "[K, B, H3]"),
        ("Confinement factor A/(A-A_v)", b["confinement_factor"], "dimensionless", "[K, B, H3]"),
        ("Outer-bank bias factor", b["outer_bank_bias_factor"], "dimensionless", "[K, B, H3]"),
        ("Bend superelevation", b["superelevation_m"], "m", "[K, B, H3]"),
        ("Weibull shape", b["weibull_shape"], "dimensionless", "[X, B, H4]"),
        ("Weibull scale", b["weibull_scale_m_s"], "m/s", "[X, B, H4]"),
        ("Weibull 10-year level", b["weibull_10_year_m_s"], "m/s", "[X, B, H4]"),
        ("Gumbel location", b["gumbel_location_m_s"], "m/s", "[X, B, H4]"),
        ("Gumbel scale", b["gumbel_scale_m_s"], "m/s", "[X, B, H4]"),
        ("Gumbel 10-year level", b["gumbel_10_year_m_s"], "m/s", "[X, B, H4]"),
    ])
    a = t["assessment"]
    tow_rows = _rows([
        ("Section mean speed Q/(WH)", t["section_mean_m_s"], "m/s", "[E, B, H5]"),
        ("Corrected surface speed", t["surface_speed_m_s"], "m/s", "[E, B, H5]"),
        ("Slot drag multiplier [H/(H-T)]²", t["shallow_drag_factor"], "dimensionless", "[V, B, H5]"),
        ("Surge, uniform surface speed", t["uniform_surface_loads"]["Fx_surge_N"] / 1000, "kN", "[V, O, H5]"),
        ("Surge, integrated profile", t["loads"]["Fx_surge_N"] / 1000, "kN", "[V, O, H5]"),
        ("Surge reduction by the profile", t["surge_reduction_percent"], "%", "[V, H5]"),
        ("Required nominal pull", a["required_bollard_pull_N"] / 1000, "kN", "[V, B, H5]"),
        ("Required nominal pull without slot multiplier", t["required_bollard_pull_without_slot_N"] / 1000, "kN", "[E, H5]"),
        ("Available nominal pull", ti["available_pull_N"] / 1000, "kN", "[B]"),
    ])
    seasons = "".join(f'<tr><td>{html.escape(name)}</td><td>{row["count"]}</td>'
                      f'<td>{row["mean"]:.3f}</td><td>{row["maximum"]:.3f}</td></tr>'
                      for name, row in b["seasons"].items())
    verdict = "GO" if a["go"] else "NO-GO"
    verdict_without = "GO" if t["go_without_slot"] else "NO-GO"
    references = "".join(f'<li>{source_link(path)}; SHA-256: '
                         f'<code>{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>'
                         for path in SOURCES)
    external = "".join(f'<li><a href="{html.escape(s["url"], quote=True)}">{html.escape(s["title"])}</a>, '
                       f'opened {html.escape(s["retrieved_utc"][:10])}, as recorded in [B].</li>'
                       for s in basis["sources"])
    payload = json_text(data).replace("<", "\\u003c").replace("&", "\\u0026")
    ratio = t["loads"]["Fx_surge_N"] / t["uniform_surface_loads"]["Fx_surge_N"]
    return f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>River currents module analysis</title><style>{brand}\n{layout}</style></head>
<body class="hs-doc"><main class="wrap">
<header><h1>River currents module analysis</h1><p>Profiles, bank corrections, extremes and steady towing loads</p></header>
<nav aria-label="Evidence"><a href="results.json">Canonical results</a> · <a href="manifest.json">Byte manifest</a> · <a href="README.md">Rebuild instructions</a> · <a href="#changes-panel">Change history</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The public functions of <code>hydrodynamics/river_currents</code> reproduce independent hand values for every number in this report: the power-law and log-law profiles [H1, H2], the bank and bend factors [H3], the Weibull and Gumbel fits [H4] and the steady towing load ratio [H5]. The synthetic towing case gives {verdict}: required nominal pull {a["required_bollard_pull_N"] / 1000:.3f} kN against {ti["available_pull_N"] / 1000:.3f} kN available. Without the unvalidated slot multiplier of {t["shallow_drag_factor"]:.3f} the verdict is {verdict_without}, so the verdict depends on that hypothesis. The code review corrected three defects (F1 to F3, section 8). Physical validation against a measured river and calibrated hull coefficients is NOT_EVALUATED.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<h2 id="s2">2. Context and scope</h2>
<p>Reviewed source revision: <code>{REVIEWED_REVISION}</code> with the corrections of this report. The manifest binds the exact source bytes. The package supplies bed-referenced vertical profiles for rivers and shallow waterways, rectangular-channel screening corrections, probability-plot extreme fits and depth-integrated steady current loads for barge towing. Tidal reversal, unsteady flow, calibrated hull coefficients, tug resistance and thrust at speed and passing-vessel interaction are outside the package scope (#2000, #2002).</p>
<table><thead><tr><th>Source</th><th>Public functions and classes (parameter names)</th><th>Input → output and units</th></tr></thead><tbody>{inventory()}</tbody></table>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic. The profile inputs are the fixture values of the existing profile tests [T]. The bank, extreme and towing inputs are the committed worked-example basis [B], revision {html.escape(data["basis_revision"])}, which states: "{html.escape(basis["basis"])}" No measured river record or hull calibration is used.</p>
<table><thead><tr><th>Input</th><th>Value and units</th><th>Basis</th></tr></thead><tbody>
<tr><td>Power law: depth H, surface speed u_s, exponent m, height</td><td>10 m, 2 m/s, 6, 5 m</td><td>Synthetic fixture [T]</td></tr>
<tr><td>Log law: depth H, shear velocity u*, roughness z0, κ, height</td><td>10 m, 0.1 m/s, 0.01 m, 0.41, 1 m</td><td>Synthetic fixture [T]; κ = 0.41 is the package constant [P]</td></tr>
<tr><td>Bank channel: width, depth, obstruction beam and draft</td><td>{bi["width_m"]} m, {bi["depth_m"]} m, {bi["beam_m"]} m, {bi["draft_m"]} m</td><td>Synthetic [B]</td></tr>
<tr><td>Bank retardation r, outer bias a, bend radius R, speed, g</td><td>{bi["bank_retardation"]}, {bi["outer_bias"]}, {bi["bend_radius_m"]} m, {bi["surface_speed_m_s"]} m/s, {bi["gravity_m_s2"]} m/s²</td><td>Synthetic [B]; g is the standard value used in the repository tug module</td></tr>
<tr><td>Extreme series</td><td>10 speeds and 10 annual maxima; return period {ei["return_period_years"]} years, {ei["independent_samples_per_year"]} sample per year</td><td>Synthetic quantiles [B]</td></tr>
<tr><td>Towing channel: width, depth, discharge, position</td><td>{ti["width_m"]} m, {ti["depth_m"]} m, {ti["discharge_m3_s"]} m³/s, {ti["bank_position_m"]} m</td><td>Synthetic [B]</td></tr>
<tr><td>Barge: length, beam, draft; density</td><td>{ti["length_m"]} m, {ti["beam_m"]} m, {ti["draft_m"]} m; {ti["density_kg_m3"]} kg/m³</td><td>Synthetic [B]</td></tr>
<tr><td>Tug: available pull, efficiency, reserve factor, yaw capacity</td><td>{ti["available_pull_N"]} N, {ti["efficiency"]}, {ti["reserve_factor"]}, {ti["yaw_capacity_Nm"]} N m</td><td>Synthetic [B]</td></tr>
</tbody></table>
<details><summary>Machine-readable profile inputs</summary><pre>{html.escape(json_text(data["profile_inputs"]))}</pre></details>
<h2 id="s4">4. Method</h2>
<p>[P] Power law u(z) = u_s (z/H)^(1/m) with depth average u_s m/(m+1); log law u(z) = (u*/κ) ln(z/z0), zero below z0, with depth average u*/(κH) [H ln(H/z0) − (H − z0)]. Heights are measured from the bed. [K] The lateral shape 1 − r + 6 r x (1 − x) has unit mean over the width; the bend bias 1 + a (2x − 1) is an assumed shape; confinement is continuity A/(A − A_v); superelevation is u²/g ln((R + W/2)/(R − W/2)) from radial equilibrium. [X] Weibull and Gumbel fits are least-squares lines through the probability plot at (rank − 0.5)/n; a return level solves F(x)^n = 1 − 1/T. [V] The steady load integrates signed u|u| over the draft by midpoint slices with a grid refinement check, scales the repository's approximate current coefficients [O] and multiplies by the slot hypothesis [H/(H − T)]². The calculation doubles the requested slice count as needed to reach at least 1000 slices, preserving the original layer boundaries. For each slice it compares the midpoint value with the average of two values just inside the ends. It doubles the grid until the mean absolute difference is at most the larger of 1e-7 times the magnitude of the signed mean and 1e-12 m²/s². This checks for jumps within slices even when successive grids give the same mean. If another doubling would exceed 131072 slices, an unresolved load is refused. A narrower feature between sample points can still go undetected. Required pull is hypot(Fx, Fy) × reserve / efficiency; yaw is compared separately.</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H1] u(5) = 2 × 0.5^(1/6) m/s; depth average 2 × 6/7 = 12/7 m/s. [H2] u(1) = (0.1/0.41) ln(100) m/s; depth average 0.1/(0.41 × 10) × (10 ln 1000 − 9.99) m/s. [H3] With r = 1 the centre factor is 1 − 1 + 6 × 0.25 = 1.5 and the quarter-width factor 6 × 0.25 × 0.75 = 1.125; confinement 1/(1 − 20 × 2.5/(100 × 5)) = 10/9; outer bank bias 1 + 0.2 = 1.2; superelevation 2²/9.80665 × ln(250/150) m.</p>
<p>[H4] The ten Weibull speeds are exact quantiles: x_i = λ(−ln(1 − p_i))^(1/k) with p_i = (i + 0.5)/10. The first and last points give k = ln(ln(1 − p_9)/ln(1 − p_0))/ln(x_9/x_0) = 2 and λ = 2 m/s, and all ten points lie on that line, so the least-squares fit must return them. The 10-year level with one sample per year is λ (ln 10)^(1/k) = 2 √(ln 10) m/s. The annual maxima are Gumbel quantiles with μ = 3 m/s and β = 0.5 m/s; the 10-year level is μ − β ln(−ln 0.9) m/s.</p>
<p>[H5] Section mean 600/(100 × 3) = 2 m/s; surface speed 2 × 7/6 = 7/3 m/s; centre factor 1.5 times confinement 1/(1 − 10 × 2/300) = 15/14, so the corrected surface speed is 7/3 × 45/28 = 15/4 m/s. The slot multiplier is (3/(3 − 2))² = 9. Over the draft, from 1 m to 3 m above the bed, the mean of (z/3)^(1/3) is (9/8)(1 − 3^(−4/3)), so the integrated surge is {ratio:.6f} of the uniform-surface surge, a reduction of {t["surge_reduction_percent"]:.3f} %. For head current [O] gives Fx = ½ ρ u² B T (0.45 + 0.1); the uniform-surface surge is therefore ½ × 1000 × (15/4)² × 10 × 2 × 0.55 × 9 N. Sway and yaw are zero at 0°. Required pull is Fx × 1.2/0.8.</p>
<h2 id="s6">6. Checks</h2>
<p>The report tests [Q] compare the canonical results and a fresh run of the public functions with H1 to H5. Relative tolerance is 1e-12 for closed forms and fits, which covers floating-point and 13-digit serialization roundoff, and 1e-6 for the midpoint integral over 1000 slices, which covers its discretization error. Absolute tolerance is zero. A negative control changes a delivered value, regenerates an internally consistent report and manifest, and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The review fixes have their own tests [F]; each fails on the reviewed revision.</p>
<h2 id="s7">7. Results</h2>
<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href="results.json">results.json</a> and are shown here to three decimals.</p>
<table><thead><tr><th>Profile quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{profile_rows}</tbody></table>
<table><thead><tr><th>Bank and extreme quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{bank_rows}</tbody></table>
<table><thead><tr><th>Season</th><th>Count</th><th>Mean (m/s)</th><th>Maximum (m/s)</th></tr></thead><tbody>{seasons}</tbody></table>
<table><thead><tr><th>Towing quantity</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>{tow_rows}</tbody></table>
<p>Verdict under the steady force and yaw criteria of [V]: {verdict} with the slot multiplier, {verdict_without} without it.</p>
<details><summary>Canonical calculation data</summary><pre>{html.escape(json_text(data))}</pre></details>
<h2 id="s8">8. Limits / NOT_EVALUATED and review findings</h2>
<p>Corrected in this revision, each with a test that fails on the reviewed revision [F]:</p>
<ul><li>F1. <code>river_velocity_profile(model="log_law")</code> returned an all-zero profile when the roughness length was at or above the flow depth, because every height was clamped to z0. A zero profile gives a zero current load without a message. It now refuses that input, as <code>log_law_depth_averaged</code> already did.</li>
<li>F2. A non-integer <code>n_points</code> reached <code>numpy.linspace</code> and raised a TypeError; it is now refused with a ValueError that names the input.</li>
<li>F3. The worked-example figure drew the profile with the default exponent 6 whatever exponent the basis gave (knowledge pack [A], item S27). It now uses the basis exponent; the committed basis uses 6, so the published figure is unchanged.</li></ul>
<p>Open items carried from the knowledge pack [A]: the lateral shape and bend bias are assumed, not calibrated; the slot multiplier is a screening hypothesis that ignores side bypass and diverges at grounding; the current coefficients of [O] are approximate and not a licensed table; extreme fits give no uncertainty interval, declustering or trend; a missing yaw capacity passes only a zero moment. Physical validation against a measured river, calibrated hull coefficients, tug resistance and thrust at speed, tidal reversal and unsteady flow are NOT_EVALUATED.</p>
<h2 id="s9">9. Way forward</h2>
<p>A measured velocity profile with its discharge record should replace the synthetic profile inputs before any site use. A measured barge resistance or model-test coefficient is required before the slot multiplier or the approximate coefficients carry an operational verdict (#2002). Tidal and unsteady flow remain with #2000.</p>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[P] {source_link(f"{PACKAGE}/profiles.py")}: profile laws; Chow (1959), Open-Channel Hydraulics; Chen (1991), J. Hydraul. Eng. 117(3); Julien (2002), River Mechanics, Ch. 4, pp. 92, 95.</li>
<li>[K] {source_link(f"{PACKAGE}/bank_effects.py")}: bank, confinement and bend corrections.</li>
<li>[X] {source_link(f"{PACKAGE}/extremes.py")}: Weibull and Gumbel fits.</li>
<li>[V] {source_link(f"{PACKAGE}/vessel_forces.py")}: draft-integrated load and towing verdict.</li>
<li>[E] {source_link(f"{PACKAGE}/examples.py")}: worked-example calculation.</li>
<li>[O] {source_link(OCIMF)}: approximate current coefficients reused by [V].</li>
<li>[B] {source_link(BASIS)}: synthetic basis with its revision history and sources.</li>
<li>[T] {source_link(PROFILE_TEST)}: synthetic profile fixture values.</li>
<li>[F] {source_link(FIX_TEST)}: tests of findings F1 to F3.</li>
<li>[A] {source_link(PACK)}: module knowledge pack with its open items.</li>
<li>[Q] {source_link(REPORT_TEST)}: hand checks, negative control, links and byte rebuild.</li>
<li>[H1] to [H5]: hand calculations in section 5.</li></ul>
<p>External sources recorded in the basis:</p><ul>{external}</ul>
<p>Source register bound by the manifest:</p><ul>{references}</ul>
<details id="changes-panel"><summary>Change history</summary><pre>{html.escape(json_text(CHANGES))}</pre><a href="changes.json">Machine-readable change history</a></details>
<script id="calculation" type="application/json">{payload}</script>
</main></body></html>
'''


def readme():
    """Return the deterministic delivery guide."""
    return """# River currents module analysis

[index.html](index.html) inventories the public API of
`src/digitalmodel/hydrodynamics/river_currents`, checks every reported number
against an independent hand calculation and records review findings F1 to F3,
which are corrected. All inputs are synthetic; physical validation is
`NOT_EVALUATED`.

## Rebuild

From the repository root, in the project test environment:

```sh
PYTHONPATH=src python scripts/reports/build_river_currents_module_report.py --scratch <external-scratch> --output-dir docs/reports/modules/river_currents
```

Scratch must be outside the checkout. Both arguments are required. The output
directory receives `index.html`, `results.json`, `changes.json`, `README.md`
and `manifest.json` only. [results.json](results.json) holds computed values at
13 significant digits. [manifest.json](manifest.json) binds the delivered
files, the builder and every source file by SHA-256; it excludes itself.
[changes.json](changes.json) matches the revision table.

Run `tests/reporting/test_river_currents_module_report.py`. Its expected values
are hand calculations, not builder output, so a coherently regenerated wrong
value fails even when every digest matches. A change to a bound source file
requires a rebuild.
"""


def build(scratch, output_dir):
    """Write deterministic deliverables, then bind their exact bytes."""
    basis = json.loads((ROOT / BASIS).read_text(encoding="utf-8"))
    data = canonical_results(calculate(scratch))
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data, basis), "results.json": json_text(data),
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
