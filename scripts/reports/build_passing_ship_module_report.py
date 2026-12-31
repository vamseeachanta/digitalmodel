# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the passing-ship force calculator module report with external scratch only.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Normal public imports require NumPy and SciPy. No licensed solver is run.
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
PACKAGE = "src/digitalmodel/hydrodynamics/passing_ship"
REVIEWED_REVISION = "4ee637112ffa856e418b14085de19a95ab8ba9dd"
CROSS_CHECK = "docs/domains/passing_ship/wang_benchmark/REPORT.md"
WANG_PORT = "src/digitalmodel/hydrodynamics/wang_passing_ship.py"
SLICE = "docs/reports/modules/passing_ship/build_worked_example.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-18",
    "change": "Initial module report added to expose the input, method and answer chain, "
              "the closed-form abeam sway check, the Wang scaling finding and the review "
              "fixes to the result-cache key and moment unit mapping.",
}, {
    "revision": "B", "date": "2026-12-19",
    "change": "Rebuilt on the merged input checks of #5002 and #5145. Findings F4 and F5 "
              "are closed and F3 and F8 partly closed; no computed load changed.",
}, {
    "revision": "C", "date": "2026-12-19",
    "change": "Finding F3: a finite depth is refused unless the placeholder factor is "
              "accepted; no computed load changed.",
}, {
    "revision": "D", "date": "2026-12-19",
    "change": "Findings F7 and F8 are closed. The integrals use the configured tolerance, "
              "1e-6 by default instead of a fixed 1e-4. Yaw at stagger 40 m changes from "
              "393514.8771 to 393514.8767 N m in deep water and from 393515.1122 to "
              "393515.1118 N m with the placeholder depth factor; no other load changed.",
}, {
    "revision": "E", "date": "2026-12-26",
    "change": "Corrected deep-water force coefficients and the yaw integral. The finite-depth placeholder remains unqualified.",
}, {
    "revision": "F", "date": "2026-12-27",
    "change": "Use independent midship areas with volume-matched block coefficients. Require speed and complete separated hulls.",
}, {
    "revision": "G", "date": "2026-12-29",
    "change": "The Wang reference uses ceil(64 D/h) image pairs per station, where D is "
              "the maximum horizontal distance between centreline endpoints and h is water "
              "depth. This avoids stopping early when loads cancel. The omitted tail bound "
              "falls as the inverse fourth power of the cutoff distance. Automatic counts "
              "above 32768 pairs are refused. Images beyond twice the longer hull length "
              "use Gauss-Legendre quadrature. At 12 m depth abeam sway changes from "
              "95198.67 to 95447.38 N.",
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "formulations.py", "calculator.py", "configuration.py",
        "force_time_history.py", "mooring_response.py", "analysis.py",
        "benchmark_report.py", "workflow.py", "CONVENTIONS.md",
    )
] + [
    WANG_PORT, CROSS_CHECK, SLICE,
    "scripts/reports/build_passing_ship_module_report.py",
    "tests/reporting/test_passing_ship_module_report.py",
    "tests/hydrodynamics/passing_ship/test_review_fixes_3326.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
# [H] Generic hulls of the repository cross-check (CROSS_CHECK, Reproduction).
INPUTS = {
    "moored": {"length_m": 160, "beam_m": 20, "draft_m": 8, "midship_coefficient": 0.8, "block_coefficient": 2 * 0.8 / 3},
    "passing": {"length_m": 120, "beam_m": 15, "draft_m": 6, "midship_coefficient": 0.8, "block_coefficient": 2 * 0.8 / 3},
    "density_kg_m3": 1025, "speed_m_s": 4, "doubled_speed_m_s": 8,
    "separation_m": 48, "stagger_m": [0, 40],
    "separation_sweep_m": [48, 96, 192, 1600], "finite_depth_m": 12,
    "current_m_s": 0,
}
# Inventory describes implementation, not standards conformance. [S] in the report.
FUNCTIONS = {
    ("formulations.py", "s1_function"): ("Station x [m], length L [m].", "Parabolic area shape 1-(2x/L)^2 [-]; zero outside the hull. Evaluated (worked-example slice)."),
    ("formulations.py", "s2_function"): ("x [m], L [m].", "S1 times 2x/L [-]. Not used by the force path. NOT_EVALUATED."),
    ("formulations.py", "ds1_dx"): ("x [m], L [m].", "Slope -8x/L^2 [1/m]. Evaluated (worked-example slice)."),
    ("formulations.py", "ds2_dx"): ("x [m], L [m].", "Product-rule slope of S2 [1/m]. NOT_EVALUATED."),
    ("formulations.py", "f_kernel"): ("Hull stations xi, eta [m], stagger x [m], separation y [m], L1, L2 [m].", "S1'(xi) S1'(eta) y / r^3 [1/m^4]; sway integrand. Evaluated through the force integrals."),
    ("formulations.py", "g_kernel"): ("As f_kernel.", "S1'(xi) S1'(eta) (x+xi-eta) / r^3 [1/m^4]; surge integrand. Evaluated through the surge integral."),
    ("formulations.py", "calculate_surge_force_infinite"): ("U [m/s], y, x [m], rho [kg/m^3], L1, L2 [m], A1, A2 [m^2] (or legacy L, B, T, Cb with optional Cm).", "Surge force [N] = rho U^2/(2 pi) A1 A2 times the double integral of g_kernel. Evaluated."),
    ("formulations.py", "calculate_sway_force_infinite"): ("As surge.", "Sway force [N], twice the surge prefactor with f_kernel. Evaluated against a closed form."),
    ("formulations.py", "calculate_yaw_moment_infinite"): ("As surge.", "Yaw moment [N m], uses the derivative of eta times the sectional area. Checked by quadrature."),
    ("formulations.py", "require_placeholder_accepted"): ("Acceptance flag, name of the setting.", "None; raises NotImplementedError unless the flag is True (F3). NOT_EVALUATED."),
    ("formulations.py", "finite_depth_correction"): ("Depth h, draft T, length L, separation y [m], mode.", "Multiplicative factor [-]. Uncited placeholder (F3). NOT_EVALUATED."),
    ("formulations.py", "calculate_forces_with_depth"): ("Legacy L, B, T, Cb and optional Cm. Explicit U, y, x dict, depth [m]; rho.", "(surge N, sway N, yaw N m) with the placeholder factor. NOT_EVALUATED."),
    ("calculator.py", "from_config_file"): ("YAML path.", "Calculator from a validated PassingShipConfig. NOT_EVALUATED here; covered by existing tests."),
    ("calculator.py", "from_imperial"): ("Hull dimensions [ft], depth [ft], density [slug/ft^3].", "Calculator in SI. NOT_EVALUATED here."),
    ("calculator.py", "calculate_forces"): ("Separation, stagger [m], speed [m/s], cache flag.", "Dict surge [N], sway [N], yaw [N m]; relative speed U - current. Evaluated; cache key fixed (PS-09)."),
    ("calculator.py", "calculate_batch"): ("List of scenario dicts; thread pool flag.", "List of force dicts in input order. NOT_EVALUATED beyond existing tests."),
    ("calculator.py", "parametric_study"): ("Parameter name, values, base scenario.", "Values and force arrays by component. NOT_EVALUATED here."),
    ("calculator.py", "clear_cache"): ("None.", "Empties the result cache."),
    ("calculator.py", "get_cache_stats"): ("None.", "Cache size, hits, misses, hit rate. Evaluated in the PS-09 test."),
    ("force_time_history.py", "generate_time_history"): ("Calculator, speed [m/s], separation [m], dt [s], start/end factors of moored length.", "ForceTimeHistory of stagger, time [s] and loads. Exercised by the repository cross-check; not re-run here."),
    ("mooring_response.py", "solve_response"): ("MooredVesselSpec with line stiffness [N/m], ForceTimeHistory, ResponseSettings.", "Quasi-static taut-line motions, tensions [N], fender loads [N]. NOT_EVALUATED here; see the response worked example."),
    ("analysis.py", "wind_force"): ("PassingShipSpec with wind areas [m^2], coefficients, speed [m/s], direction [deg].", "[Fx N, Fy N, Mz N m] from quadratic drag. NOT_EVALUATED here."),
    ("analysis.py", "run_analysis_cases"): ("PassingShipSpec, time grid [s], start stagger [m].", "AnalysisResult per named case. NOT_EVALUATED here."),
    ("benchmark_report.py", "generate_benchmark_report"): ("Optional output path, response results.", "Timestamped HTML benchmark page. Its reference value comes from a non-public document. NOT_EVALUATED."),
    ("workflow.py", "router"): ("Engine config dict with passing_ship section.", "Single-scenario forces and a CSV. NOT_EVALUATED here; a finite depth is refused unless the placeholder is accepted, and the returned label then says so (F3)."),
}
FINDINGS = [
    ("F1", "The common force prefactor overstated surge and sway.", "Fixed. Deep-water coefficients follow Varyani et al. (2003), Eqs. 2.4 and 2.5."),
    ("F2", "Yaw omitted the sectional-area term.", "Fixed. The moment uses the full product derivative in Eq. 2.6."),
    ("F3", "finite_depth_correction is a self-declared placeholder with uncited coefficients and a step at h/T = 5 (#4979 PS-04). The reference image sum changes sway at h = 12 m by a factor of about 3.7; the placeholder by less than 1e-5.", "Open. Since #5002 the result reports placeholder_unqualified and a depth at or below the draft raises. A finite depth is now refused unless the caller sets accept_placeholder_depth_factor; a qualified formulation inside this package is not established."),
    ("F4", "calculate_forces(velocity=None) substituted 5.0 m/s and ignored CalculationConfig.passing_velocity (PS-01).", "Fixed by #5002: the configured speed is used, and a missing speed raises."),
    ("F5", "The force integrals caught every exception and returned 0.0 (PS-02); separation and speed had no domain validation (PS-03).", "Failed quadrature raises. Speed is required and may be zero. Separation must be positive and exceed the combined half-beams when beams are known. Area-only callers must check hull clearance. Supplying L2 requires A2."),
    ("F6", "The result-cache key omitted beam, draft, Cb, density and current; mutated configs returned stale forces (PS-09).", "Fixed here; tests/hydrodynamics/passing_ship/test_review_fixes_3326.py."),
    ("F7", "UnitConverter mapped 'moment' to 'lbf.ft', which was not in its table, so SI moments were returned unchanged under an Imperial label (PS-11).", "Fixed here (lbf.ft = 4.44822 N x 0.3048 m). An unknown or mismatched unit now raises (#4979)."),
    ("F8", "Relative speed is U - current, a scalar subtraction whose sign is lost through U^2 (PS-08). CLI exit status (PS-07), time-history window checks (PS-10), schema Cb and density defaults (PS-12) and unused CalculationConfig fields (PS-21).", "Fixed for #4979: a current at or above the passing speed raises, a failed file gives exit code 1, the window is checked, Cb is required, a derived displacement uses the site density, the tolerance and harmonic count are applied, and the two settings without effect warn. The CLI scenario defaults (PS-06) were removed by #5002."),
]


def json_text(value):
    """Use stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def number(value):
    """Encode computed outputs at 10 significant digits and 1e-8 absolute.

    The adaptive quadrature meets the hand values to about 1e-11 relative here;
    10 digits removes backend roundoff from delivered bytes and stays below
    the 1e-6 oracle tolerance. Rounding to 1e-8 (N, N m or -) also removes
    roundoff residues of exact zeros, such as abeam surge of order 1e-12 N.
    """
    value = float(value)
    if not math.isfinite(value):
        raise ValueError("Computed results must be finite")
    return float(f"{round(value, 8):.10g}") + 0.0


def calculate(scratch):
    """Call normal public APIs with the generic cross-check inputs [H]."""
    from digitalmodel.hydrodynamics.passing_ship import (
        CalculationConfig, EnvironmentalConfig, PassingShipCalculator, VesselConfig,
    )
    from digitalmodel.hydrodynamics.wang_passing_ship import WangVessel, wang_forces_scalar

    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)

    def vessel(spec):
        return VesselConfig(length=spec["length_m"], beam=spec["beam_m"],
                            draft=spec["draft_m"], block_coefficient=spec["block_coefficient"],
                            midship_coefficient=spec["midship_coefficient"])

    moored, passing = vessel(INPUTS["moored"]), vessel(INPUTS["passing"])
    rho, speed, sep = INPUTS["density_kg_m3"], INPUTS["speed_m_s"], INPUTS["separation_m"]
    deep = PassingShipCalculator(moored, passing, EnvironmentalConfig(
        water_density=rho, current_velocity=INPUTS["current_m_s"]))
    shallow = PassingShipCalculator(moored, passing, EnvironmentalConfig(
        water_depth=INPUTS["finite_depth_m"], water_density=rho,
        current_velocity=INPUTS["current_m_s"]),
        calculation_config=CalculationConfig(accept_placeholder_depth_factor=True))

    def forces(calc, separation, stagger, velocity):
        row = calc.calculate_forces(separation, stagger, velocity, use_cache=False)
        return {"surge_n": number(row["surge"]), "sway_n": number(row["sway"]),
                "yaw_nm": number(row["yaw"])}

    def wang(stagger, depth):
        values = wang_forces_scalar(
            float(stagger), float(sep), WangVessel(moored.length, moored.midship_area),
            WangVessel(passing.length, passing.midship_area), float(speed), float(rho), depth)
        return dict(zip(("surge_n", "sway_n", "yaw_nm"), map(number, values)))

    stations = []
    for stagger in INPUTS["stagger_m"]:
        stations.append({
            "stagger_m": stagger,
            "calculator_deep": forces(deep, sep, stagger, speed),
            "wang_deep": wang(stagger, None),
            "calculator_finite": forces(shallow, sep, stagger, speed),
            "wang_finite": wang(stagger, float(INPUTS["finite_depth_m"])),
        })
    raw_abeam = deep.calculate_forces(sep, 0, speed, use_cache=False)["sway"]
    raw_double = deep.calculate_forces(sep, 0, INPUTS["doubled_speed_m_s"], use_cache=False)["sway"]
    sweep = [{"separation_m": y, "sway_n": number(
        deep.calculate_forces(y, 0, speed, use_cache=False)["sway"])}
        for y in INPUTS["separation_sweep_m"]]
    return {
        "inputs": INPUTS,
        "areas_m2": {"moored": number(moored.midship_area), "passing": number(passing.midship_area)},
        "stations": stations,
        "speed_doubling_sway_ratio": number(raw_double / raw_abeam),
        "separation_sweep": sweep,
    }


def inventory_rows():
    """Bind the human inventory to the public functions and calculator methods in source."""
    rows, names = [], set()
    for filename in sorted({key[0] for key in FUNCTIONS}):
        tree = ast.parse((ROOT / PACKAGE / filename).read_text(encoding="utf-8"))
        nodes = list(tree.body)
        for node in tree.body:
            if isinstance(node, ast.ClassDef) and node.name == "PassingShipCalculator":
                nodes = node.body
        for node in nodes:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                key = (filename, node.name)
                names.add(key)
                inputs, outputs = FUNCTIONS[key]
                rows.append(
                    f'<tr><td><code>{html.escape(node.name)}</code><br>{html.escape(filename)}</td>'
                    f'<td>{html.escape(inputs)}</td><td>{html.escape(outputs)} [S]</td></tr>'
                )
    if names != set(FUNCTIONS):
        raise ValueError("Public function inventory has drifted")
    return "".join(rows)


def kn(value):
    return f"{value / 1000:.3f}"


def render(data):
    """Render a self-contained report using the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    escape = html.escape
    history = "".join(
        f'<tr><td>{escape(row["revision"])}</td><td>{escape(row["date"])}</td><td>{escape(row["change"])}</td></tr>'
        for row in CHANGES
    )
    provenance = "".join(
        f'<li><code>{escape(path)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / path).read_bytes()).hexdigest()}</code></li>'
        for path in SOURCES
    )
    findings = "".join(
        f"<tr><td>{tag}</td><td>{escape(text)}</td><td>{escape(status)}</td></tr>"
        for tag, text, status in FINDINGS
    )
    abeam, staggered = data["stations"]
    deep0, wang0 = abeam["calculator_deep"], abeam["wang_deep"]
    deep1, wang1 = staggered["calculator_deep"], staggered["wang_deep"]
    a1, a2 = data["areas_m2"]["moored"], data["areas_m2"]["passing"]
    station_rows = "".join(
        f'<tr><td>{row["stagger_m"]}</td><td>{label}</td>'
        f'<td>{kn(row[key]["surge_n"])}</td><td>{kn(row[key]["sway_n"])}</td>'
        f'<td>{kn(row[key]["yaw_nm"])}</td><td>{basis}</td></tr>'
        for row in data["stations"]
        for key, label, basis in (
            ("calculator_deep", "Calculator, deep", "[S]; sway at 0 m also [H]; 40 m [H, N]"),
            ("wang_deep", "Wang reference port, deep", "[R]"),
            ("calculator_finite", "Calculator, 12 m (placeholder factor)", "[S]"),
            ("wang_finite", "Wang reference port, 12 m (image sum)", "[R]"),
        )
    )
    sweep_rows = "".join(
        f'<tr><td>{row["separation_m"]}</td><td>{row["sway_n"]:.4f}</td><td>[S, H]</td></tr>'
        for row in data["separation_sweep"]
    )
    ratio_rows = "".join(
        f"<tr><td>{name}</td><td>{calc / ref:.6f}</td><td>{expected}</td><td>{basis}</td></tr>"
        for name, calc, ref, expected, basis in (
            ("Sway, abeam", deep0["sway_n"], wang0["sway_n"], "1", "[H, R]"),
            ("Sway, stagger 40 m", deep1["sway_n"], wang1["sway_n"], "1", "[H, R]"),
            ("Surge, stagger 40 m", deep1["surge_n"], wang1["surge_n"], "1", "[H, R]"),
            ("Yaw, stagger 40 m", deep1["yaw_nm"], wang1["yaw_nm"], "1", "[R]"),
        )
    )
    numbers = "".join(
        f"<tr><td>{escape(name)}</td><td>{value}</td><td>{unit}</td><td>{basis}</td></tr>"
        for name, value, unit, basis in (
            ("Midship area A1 = B T Cm", f"{a1:g}", "m²", "[H, S]"),
            ("Midship area A2", f"{a2:g}", "m²", "[H, S]"),
            ("Abeam sway integral I0", "1/1875", "1/m²", "[H]"),
            ("Calculator sway, abeam", f"{deep0['sway_n']:.2f}", "N", "[H, S]"),
            ("Calculator surge and yaw, abeam", f"{deep0['surge_n']:g}; {deep0['yaw_nm']:g}", "N; N m", "[H, S]"),
            ("Sway ratio at doubled speed", f"{data['speed_doubling_sway_ratio']:g}", "-", "[H, S]"),
            ("Wang reference sway, abeam", f"{wang0['sway_n']:.2f}", "N", "[H, R]"),
            ("Calculator sway, stagger 40 m", f"{deep1['sway_n']:.2f}", "N", "[H, S]"),
            ("Calculator surge, stagger 40 m", f"{deep1['surge_n']:.2f}", "N", "[N, S]"),
            ("Calculator yaw, stagger 40 m", f"{deep1['yaw_nm']:.1f}", "N m", "[N, S]"),
            ("Placeholder depth factor on sway, abeam, 12 m", f"{abeam['calculator_finite']['sway_n'] / deep0['sway_n']:.7f}", "-", "[S]"),
            ("Reference image-sum factor on sway, abeam, 12 m", f"{abeam['wang_finite']['sway_n'] / wang0['sway_n']:.4f}", "-", "[R]"),
            ("Finite-depth loads", "NOT_EVALUATED", "-", "F3"),
        )
    )
    # Diagram positions are presentation coordinates, not dimensions or results.
    scale = 400 / deep0["sway_n"]
    figure = f'''<svg viewBox="0 0 720 200" role="img" aria-label="Calculated abeam sway force against the reference port">
<rect x="250" y="35" width="{deep0['sway_n'] * scale:.1f}" height="35" fill="var(--brand)"/>
<rect x="250" y="100" width="{wang0['sway_n'] * scale:.1f}" height="35" fill="var(--panel-2)" stroke="currentColor"/>
<text x="15" y="60">Calculator {kn(deep0['sway_n'])} kN</text><text x="15" y="125">Wang port {kn(wang0['sway_n'])} kN</text>
<text x="250" y="175">Ratio = {deep0['sway_n'] / wang0['sway_n']:.4f} [H, S, R]</text></svg>'''
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Passing-ship force calculator module analysis</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
p.caption {{ font-size: 0.9em; margin-top: 0.3em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Passing-ship force calculator module analysis</h1>
<p>Slender-body interaction loads on a moored hull from a parallel passing hull; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Calculation</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the generic hulls of the repository cross-check at 48 m separation and 4 m/s, the calculator returns an abeam sway force of {deep0['sway_n']:.2f} N. The closed-form hand integral derived in section 5 gives ρU²A1A2/(1875π m²) = 25658.73 N; the two agree within the 1e-6 relative oracle tolerance [H, S]. Surge and yaw are zero at abeam, as antisymmetry requires, and sway scales exactly with U² [H, S].</p>
<p>Deep-water surge, sway and yaw agree with the Wang reference port for these hulls [R]. The finite-depth placeholder misses the reference image sum at 12 m (F3). Physical validation is not established.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history; <a href="changes.json">changes.json</a> holds the same rows.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package computes surge, sway and yaw on a moored hull from a parallel passing hull with parabolic sectional areas, with configuration, batch, time-history, quasi-static mooring response, export and plotting layers. Reviewed source revision: <code>{REVIEWED_REVISION}</code> [S]. The manifest binds the exact reviewed bytes.</p>
<p>Scope is the infinite-depth force integrals and their calculator path, checked against hand closed forms, an independent quadrature and the repository's Wang reference port. Mooring response, wind, export, CLI and plotting are inventoried only. The existing <a href="README.md">section-shape worked example</a> (builder <code>build_worked_example.py</code>) is kept and checks <code>s1_function</code> and <code>ds1_dx</code> separately.</p>
<h2 id="s3">3. Input basis</h2>
<p>[H] All inputs are the generic hulls and passage of the repository cross-check (<a href="../../../domains/passing_ship/wang_benchmark/REPORT.md">REPORT.md</a>, Reproduction). They are arithmetic test values, not a project vessel, berth or site.</p>
<table><thead><tr><th>Input</th><th>Value</th><th>Unit</th><th>Basis</th></tr></thead><tbody>
<tr><td>Moored hull L1, B, T, Cm</td><td>160, 20, 8, 0.8</td><td>m, m, m, -</td><td>[H]</td></tr>
<tr><td>Passing hull L2, B, T, Cm</td><td>120, 15, 6, 0.8</td><td>m, m, m, -</td><td>[H]</td></tr>
<tr><td>Water density ρ</td><td>1025</td><td>kg/m³</td><td>[H] input choice, not a measured property</td></tr>
<tr><td>Passing speed U; doubled check</td><td>4; 8</td><td>m/s</td><td>[H]</td></tr>
<tr><td>Centreline separation y</td><td>48; sweep 48, 96, 192, 1600</td><td>m</td><td>[H]</td></tr>
<tr><td>Stagger x (passing midship ahead of moored midship)</td><td>0, 40</td><td>m</td><td>[H]; sign per CONVENTIONS.md</td></tr>
<tr><td>Water depth</td><td>infinite; 12</td><td>m</td><td>[H]</td></tr>
<tr><td>Current</td><td>0</td><td>m/s</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Inputs. Exact values follow as JSON.</p>
<pre>{escape(json_text(data['inputs']))}</pre>
<h2 id="s4">4. Method and public function inventory</h2>
<p>With S(x) = A(1 − (2x/L)²) on each hull, the code evaluates, over the moored hull η ∈ [−L1/2, L1/2] and the passing hull ξ ∈ [−L2/2, L2/2], with d = x + ξ − η and r² = d² + y²:</p>
<pre>F_y = (1/π) ρ U² A1 A2 ∬ S1'(ξ) S1'(η) y / r³ dη dξ
F_x = 1/(2π) ρ U² A1 A2 ∬ S1'(ξ) S1'(η) d / r³ dη dξ
M_z = (1/π) ρ U² A1 A2 ∬ S1'(ξ) [η S1'(η) + S1(η)] y / r³ dη dξ</pre>
<p>Here S1' = −8x/L² is the slope of the unit shape, so S1'(ξ)S1'(η) = 4ξη/(a²b²) with a = L1/2 and b = L2/2. SciPy <code>dblquad</code> evaluates the integrals with absolute and relative tolerance 1e-6, the default of <code>CalculationConfig.integration_tolerance</code> [S]. The reference port evaluates Wang's form with ρU²/(2π) for surge, ρU²/π for sway and x S' + S in the yaw integrand [R]. Finite depth multiplies the deep loads by <code>finite_depth_correction</code> [S].</p>
<table><thead><tr><th>Public function / source</th><th>Inputs and units</th><th>Output and evaluated scope</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public functions and calculator methods, bound to the source by the builder.</p>
<p>Public types: ForceResults, ResultCache, PassingShipCalculator; VesselConfig, EnvironmentalConfig, CalculationConfig, PassingShipConfig, YAMLConfigParser, UnitConverter, ConfigurationMerger; ForceTimeHistory; MooringResponse; AnalysisResult; the input_schemas models; ResultExporter; and the visualization classes. CLI, preparation and plotting entry points are outside this report [S].</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H] The midship coefficient Cm = 0.8 gives A1 = 20 × 8 × 0.8 = 128 m² and A2 = 15 × 6 × 0.8 = 72 m². Integrating the parabola gives volume 2 A L / 3, so both block coefficients are Cb = 2 Cm / 3 = 0.53333. A volume-matched parabola cannot represent Cb &gt; 2/3.</p>
<p>[H] Abeam sway integral. Write K(u) = y/(u² + y²)^(3/2) and its antiderivatives M1 = u/(yR), M2 = R/y, M3 = (uR/2 + (y²/2) asinh(u/y))/y and M4 = (R³/6 + (y²/2)(u asinh(u/y) − R))/y, with R = √(u² + y²). Integrating ∬ ξη K(ξ − η) by parts, first in η and then in ξ, the asinh terms cancel at x = 0 and</p>
<pre>J = ∬ ξ η K(ξ − η) dη dξ = (2/(3y)) [R₊ (a² − ab + b² + y²) − R₋ (a² + ab + b² + y²)],   R± = √((a ± b)² + y²)
I0 = 4 J / (a² b²)</pre>
<p>With a = 80 m, b = 60 m and y = 48 m: R₊ = √(140² + 48²) = 148 m and R₋ = √(20² + 48²) = 52 m. Then a² − ab + b² + y² = 7504 m², a² + ab + b² + y² = 17104 m², and J = (2/144)(148 × 7504 − 52 × 17104) = (2/144)(221184) = 3072 m². So I0 = 4 × 3072/(6400 × 3600) = 1/1875 m⁻².</p>
<p>[H] Abeam sway equals 1025 × 16 × 9216/(1875π) = 25658.73 N. Abeam surge and yaw vanish because their integrands change sign under (ξ, η) → (−ξ, −η).</p>
<p>[H] At stagger 40 m the same by-parts expression, evaluated at the shifted arguments, keeps asinh terms; the test evaluates it directly. For surge and yaw at stagger the test uses an independent 96 × 96 Gauss–Legendre product rule [N].</p>
<p>[H] Far field, y ≫ L: expanding K = y⁻²(1 − (3/2)d²/y² + (15/8)d⁴/y⁴ − …), using ∫S1' dx = 0, ∫x S1' dx = −2L/3 and ∫x³ S1' dx = −L³/10 gives I ≈ (4/3) L1 L2 y⁻⁴ [1 − (3/8)(L1² + L2²)/y²]. At y = 1600 m (L/y = 0.1), the neglected terms are of order (L/y)⁴ = 1e-4.</p>
<figure>{figure}<figcaption>Generated bar diagram of the abeam sway force; bar lengths are proportional to computed forces, not dimensions [H, S, R].</figcaption></figure>
<h2 id="s6">6. Checks</h2>
<p>The dedicated test derives every expected value above without importing the package or the builder: areas, I0 = 1/1875 m⁻², abeam sway and zero surge and yaw, exact U² scaling, the general closed form at 40 m stagger and across the separation sweep, the far-field series at 1600 m within 1e-3 relative, Gauss–Legendre surge and yaw at 40 m, and the calculator/reference ratios of one. The force tolerance is 1e-6 relative; this bounds quadrature and the 10-significant-digit encoding, not an engineering acceptance limit [T].</p>
<p>Separate checks compare API replay, two clean external rebuilds and committed bytes, and verify manifest digests by independent readback. Negative controls change a result and coherently regenerate HTML and hashes: internal agreement passes the integrity check but fails the hand oracle [T]. These are regression and freshness checks, not physical validation.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Stagger [m]</th><th>Path</th><th>Surge [kN]</th><th>Sway [kN]</th><th>Yaw [kN m]</th><th>Basis</th></tr></thead><tbody>{station_rows}</tbody></table>
<p class="caption">Table 4. Loads at 48 m separation and 4 m/s. Display is rounded; <a href="results.json">results.json</a> holds 10 significant digits, rounded to 1e-8 absolute.</p>
<table><thead><tr><th>Quantity</th><th>Calculator / reference</th><th>Hand-derived ratio</th><th>Basis</th></tr></thead><tbody>{ratio_rows}</tbody></table>
<p class="caption">Table 5. Deep-water calculator loads divided by the Wang reference loads.</p>
<table><thead><tr><th>Separation [m]</th><th>Calculator abeam sway [N]</th><th>Basis</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Abeam sway against separation; each value matches the closed form of section 5, and the 1600 m value the far-field series.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>{numbers}</tbody></table>
<p class="caption">Table 7. Numbers in this report and their sources (section 10 tags).</p>
<h2 id="s8">8. Limits / NOT_EVALUATED and review findings</h2>
<table><thead><tr><th>ID</th><th>Finding</th><th>Status</th></tr></thead><tbody>{findings}</tbody></table>
<p class="caption">Table 8. Code-review findings; PS identifiers are those of audit #4979.</p>
<ul><li>Agreement with the reference port covers the sampled deep-water cases [R].</li>
<li>Finite-depth loads are NOT_EVALUATED: the placeholder factor has no cited source (F3).</li>
<li>Physical validation is NOT_EVALUATED. No measured passing-ship series is compared; the perpendicular-passage experiment named in REPORT.md is not modelled by this calculator.</li>
<li>Mooring response, wind, current, export, CLI, benchmark page and plotting are NOT_EVALUATED in this report. The non-public reference behind <code>generate_benchmark_report</code> is not cited here.</li>
<li>Slender-body assumptions apply: parabolic sectional area, parallel tracks, no free surface, no hull-shape data. Mooring or operability acceptance is not assessed.</li></ul>
<h2 id="s9">9. Way forward</h2>
<p>The finite-depth placeholder remains unqualified. A depth-dependent prediction needs the image sum and a physical comparison (F3).</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{escape(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[H] Hand derivations in section 5: areas, by-parts closed form, antisymmetry, U² scaling and the far-field series. Expected values are recomputed independently in the dedicated test.</li>
<li>[N] Independent 96 × 96 Gauss–Legendre product quadrature in <code>tests/reporting/test_passing_ship_module_report.py</code>, used where the closed form keeps asinh terms.</li>
<li>[R] Repository reference port <code>{WANG_PORT}</code> and its cross-check <a href="../../../domains/passing_ship/wang_benchmark/REPORT.md">REPORT.md</a>, which cites <a href="https://doi.org/10.1061/AWHCAR.0000283">Wang (1975)</a> as given by <a href="https://www.zaidan.info/seikabutsu/2003/00574/contents/0479.htm">Varyani, Krishnankutty and Vantorre (2003), Eqs. (2.4)–(2.9) and (2.13)–(2.14)</a>. The original equation attribution is assumed. The port is checked there against a direct double integral; it is not experimental validation.</li>
<li>[S] Public package source at revision <code>{REVIEWED_REVISION}</code>, with the two review fixes; exact hashes follow. Docstrings describe code, not standards conformance.</li>
<li>[T] <code>tests/reporting/test_passing_ship_module_report.py</code> (oracle, negative controls, replay, rebuild, manifest and link checks) and <code>tests/hydrodynamics/passing_ship/test_review_fixes_3326.py</code> (F6, F7). Executing the builder alone does not assert a passing test run.</li>
<li>Findings: audit issue <a href="https://github.com/vamseeachanta/digitalmodel/issues/4979">#4979</a>, cross-check issue <a href="https://github.com/vamseeachanta/digitalmodel/issues/4672">#4672</a>, merged input checks <a href="https://github.com/vamseeachanta/digitalmodel/pull/5002">#5002</a>.</li></ul>
<p>Delivery files: <a href="results.json">results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest. Digests are SHA-256 over exact UTF-8 bytes with LF line endings. No runtime timestamps, absolute paths or environment identities enter the evidence.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Passing-ship force calculator module analysis

The [module report](index.html) inventories the public API of
`src/digitalmodel/hydrodynamics/passing_ship`, checks the deep-water force
integrals against a closed-form hand integral, an independent quadrature and the
repository's Wang reference port, and records the review findings. The calculator
matches the reference in the deep-water comparison.
Finite-depth qualification and physical
validation are `NOT_EVALUATED`.

## Rebuild

```sh
PYTHONPATH=src uv run --no-project --with numpy --with scipy --with pydantic --with pyyaml python scripts/reports/build_passing_ship_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/passing_ship
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required. Only the five delivery files (`index.html`,
`results.json`, `changes.json`, `manifest.json`, `README.md`) are written to the
output directory; `build_worked_example.py` is not touched. The
[results](results.json) hold computed outputs at 10 significant digits, rounded to 1e-8 absolute. The
[manifest](manifest.json) binds all other delivered bytes and the exact source,
builder, styles and tests; it excludes itself. The
[change history](changes.json) matches the report revision table.

Run `tests/reporting/test_passing_ship_module_report.py`. Its hand values are
independent of API replay and byte-rebuild checks; coherently regenerated wrong
values fail the numerical oracle even when all manifest digests match.

## Section-shape worked example

`build_worked_example.py` builds `worked_example.html`, a synthetic check of
`s1_function` and `ds1_dx` against the polynomial S(x) = 1 - x^2/4 at
stations x = -2, -1, 0, 1, 2 m for L = 4 m (hand calculation H1). It writes only
that file to the selected directory:

```sh
PYTHONPATH=src uv run --no-project --with numpy --with scipy python docs/reports/modules/passing_ship/build_worked_example.py --output-dir "$TMPDIR/worked-example"
```

H1 requires S(-2 m) = S(2 m) = 0 and S(0) = 1 for S = a x^2 + b x + c, which
gives c = 1, b = 0 and a = -1/4 m^-2, so S = 1 - x^2/(4 m^2) and
dS/dx = -x/(2 m^2). Direct substitution gives S = (0, 3/4, 1, 3/4, 0) and
slopes (1, 1/2, 0, -1/2, -1) m^-1; the endpoint slopes are one-sided limits
from the interior. `tests/hydrodynamics/passing_ship/test_worked_example.py`
reads the rendered tables against H1 and checks identical rebuild bytes. S is a
dimensionless shape, not an area or a force.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| Initial | 2026-10-25 | Added the synthetic polynomial example and subprocess readback tests to expose its numerical basis and limits. |
| A | 2026-12-18 | Added the full module report, builder and rebuild test for #3326. |
"""


def build(scratch, output_dir):
    """Write deterministic artifacts and bind their actual bytes in a manifest."""
    data = calculate(scratch)
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {
        "index.html": render(data), "results.json": json_text(data),
        "changes.json": json_text(CHANGES), "README.md": README,
    }
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        "schema_version": 1, "reviewed_source_revision": REVIEWED_REVISION,
        "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
        "sources": {path: hashlib.sha256((ROOT / path).read_bytes()).hexdigest() for path in SOURCES},
        "artifacts": {name: hashlib.sha256((output_dir / name).read_bytes()).hexdigest() for name in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    """Require explicit calculation scratch and delivery destinations."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output-dir", type=Path, required=True)
    args = parser.parse_args()
    build(args.scratch, args.output_dir)


if __name__ == "__main__":
    main()
