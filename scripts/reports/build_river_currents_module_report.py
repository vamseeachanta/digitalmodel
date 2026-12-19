# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the river-currents module report with external scratch only."""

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
REVIEWED_REVISION = "bb41176db30a370ebfc59edf892e3fd067f7672f"
CHANGES = [{
    "revision": "A", "date": "2026-12-18",
    "change": "Initial module report (#3328): public API inventory, synthetic hand-checked worked example, "
              "and review fixes for non-finite profile parameters, log-law sampler depth, NumPy seasonal "
              "input and the example figure exponent.",
}]
MODULE_FILES = ("profiles.py", "bank_effects.py", "extremes.py", "vessel_forces.py", "examples.py")
SOURCES = [f"{PACKAGE}/{name}" for name in ("__init__.py",) + MODULE_FILES] + [
    "src/digitalmodel/hydrodynamics/ocimf_loading.py",
    "scripts/reports/build_river_currents_module_report.py",
    "tests/reporting/test_river_currents_module_report.py",
    "tests/hydrodynamics/river_currents/test_review_fixes.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
# Inventory describes implementation, not standards conformance. [S] in the report.
INVENTORY = {
    "power_law_profile": ("Height above bed z [m], depth H [m], surface speed u_s [m/s], exponent m [-].",
                          "u = u_s (z/H)^(1/m) [m/s]; z clipped to [0, H]. Evaluated."),
    "power_law_depth_averaged": ("H [m], u_s [m/s], m [-].", "u_s m/(m+1) [m/s]. Evaluated."),
    "log_law_profile": ("z [m], shear velocity u* [m/s], roughness z0 [m], kappa [-].",
                        "u = (u*/kappa) ln(max(z, z0)/z0) [m/s], zero below z0. Evaluated."),
    "log_law_depth_averaged": ("H [m] > z0, u* [m/s], z0 [m], kappa [-].",
                               "(u*/(kappa H)) [H ln(H/z0) − (H − z0)] [m/s]. Evaluated."),
    "river_velocity_profile": ("Point count, H [m], model selector and model parameters.",
                               "Evenly spaced heights [m] and speeds [m/s]. Evaluated (power law)."),
    "lateral_factor": ("Position from left bank [m], width W [m], retardation r [-] in [0, 1].",
                       "1 − r + 6 r x (1 − x), x = position/W [-]; assumed shape. Evaluated."),
    "blockage_factor": ("Width, depth, beam, draft [m].", "1/(1 − B T/(W H)) [-]; continuity. Evaluated."),
    "bend_factor": ("Position [m], width [m], outer bias a [-] in [0, 1).",
                    "1 + a (2x − 1) [-]; assumed shape, right bank outer. Evaluated."),
    "bend_superelevation": ("Speed [m/s], width [m], centreline radius [m], gravity [m/s²].",
                            "u²/g ln((R + W/2)/(R − W/2)) [m]. Evaluated."),
    "corrected_profile": ("Profile callback [m/s], nonnegative factor [-].",
                          "Callback returning factor × profile [m/s]. Evaluated."),
    "fit_weibull": ("At least three positive, nonconstant observations.",
                    "WeibullFit(shape [-], scale [input unit]); least squares at (i − 0.5)/n. Evaluated."),
    "fit_gumbel": ("At least three nonnegative, nonconstant annual maxima.",
                   "GumbelFit(location, scale [input unit]); least squares at (i − 0.5)/n. Evaluated."),
    "seasonal_summary": ("Values and equal-length season labels.",
                         "Count, mean and maximum per season. Evaluated."),
    "shallow_drag_factor": ("Water depth H [m], draft T [m], H > T.",
                            "[H/(H − T)]² [-]; full-width slot hypothesis. Evaluated."),
    "current_load": ("VesselProperties, profile callback [m/s], depth [m], direction [deg], density [kg/m³], vessel speed [m/s], slices.",
                     "Fx, Fy [N], Mz [N m] from repository coefficients × slot factor. Evaluated."),
    "towing_assessment": ("Loads [N, N m], available pull [N], efficiency, reserve [-], yaw capacity [N m].",
                          "Required pull hypot(Fx, Fy) × reserve/efficiency [N], yaw and go flags. Evaluated."),
    "compute": ("Basis dictionary of the existing synthetic example.",
                "Bank, extreme and towing results. Not re-run here; covered by existing tests."),
    "profile_svg": ("Depth [m], surface speed [m/s], exponent [-].", "Inline SVG text. Fixed in this revision."),
    "render": ("Basis and results dictionaries.", "Example HTML text. Not re-run here."),
    "build": ("Basis path, output directory.", "Example HTML, results and manifest. Not re-run here."),
    "main": ("Command-line arguments.", "Runs build. Not re-run here."),
}
# Repository coefficient values used by OCIMFLoading.current_load; [S], provenance not established.
CX_HEAD, CY_BEAM, CMZ_BEAM = 0.55, 1.2, 0.4


def json_text(value):
    """Use stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def canonical(value):
    """Encode floats to 12 significant digits so bytes do not depend on libm last bits."""
    if isinstance(value, bool) or value is None or isinstance(value, (int, str)):
        return value
    if isinstance(value, float):
        if not math.isfinite(value):
            raise ValueError("non-finite result")
        return float(f"{value:.12g}")
    if isinstance(value, dict):
        return {key: canonical(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [canonical(item) for item in value]
    return canonical(float(value))


def calculate(scratch):
    """Call normal public APIs using explicitly synthetic inputs [H]."""
    from digitalmodel.hydrodynamics.models import VesselProperties
    from digitalmodel.hydrodynamics.river_currents import (
        bend_factor, bend_superelevation, blockage_factor, corrected_profile, current_load,
        fit_gumbel, fit_weibull, lateral_factor, log_law_depth_averaged, log_law_profile,
        power_law_depth_averaged, power_law_profile, river_velocity_profile,
        seasonal_summary, shallow_drag_factor, towing_assessment,
    )

    scratch = Path(scratch).resolve()
    if scratch == ROOT or ROOT in scratch.parents:
        raise ValueError("Calculation scratch must be outside the checkout")
    scratch.mkdir(parents=True, exist_ok=True)
    n = 10
    positions = [(i + 0.5) / n for i in range(n)]
    # [H] Synthetic series placed exactly on the plotting-position quantiles of
    # Weibull(shape 2, scale 1 m/s) and Gumbel(location 3 m/s, scale 0.5 m/s).
    weibull_series = [(-math.log1p(-p)) ** 0.5 for p in positions]
    gumbel_series = [3 - 0.5 * math.log(-math.log(p)) for p in positions]
    inputs = {
        "profile": {"depth_m": 4.0, "surface_speed_m_s": 2.0, "exponent_m": 6.0,
                    "heights_m": [0.0, 1.0, 2.0, 3.0, 4.0], "shear_velocity_m_s": 0.1,
                    "roughness_m": 0.01, "von_karman": 0.41},
        "bank": {"width_m": 100.0, "depth_m": 5.0, "beam_m": 20.0, "draft_m": 2.5,
                 "retardation": 1.0, "positions_m": [0.0, 25.0, 50.0], "outer_bias": 0.2,
                 "speed_m_s": 2.0, "radius_m": 200.0, "gravity_m_s2": 9.80665},
        "extremes": {"weibull_series_m_s": weibull_series, "gumbel_series_m_s": gumbel_series,
                     "return_period_years": 10.0, "samples_per_year": [1.0, 2.0],
                     "seasonal_values_m_s": [1.0, 2.0, 3.0, 4.0],
                     "season_labels": ["dry", "dry", "flood", "flood"]},
        "vessel": {"length_m": 40.0, "beam_m": 10.0, "draft_m": 2.0, "displacement_t": 500.0,
                   "water_depth_m": 3.0, "density_kg_m3": 1000.0, "uniform_speed_m_s": 2.0,
                   "profile_surface_speed_m_s": 2.0, "profile_exponent_m": 6.0, "slices": 1000,
                   "available_pull_n": [300000.0, 250000.0], "efficiency": 0.8,
                   "reserve_factor": 1.2, "yaw_capacity_nm": 0.0},
    }
    p, b, e, v = inputs["profile"], inputs["bank"], inputs["extremes"], inputs["vessel"]
    heights, sampled = river_velocity_profile(len(p["heights_m"]), p["depth_m"],
                                              surface_velocity=p["surface_speed_m_s"],
                                              exponent_m=p["exponent_m"])
    profile = {
        "power_speeds_m_s": [power_law_profile(z, p["depth_m"], p["surface_speed_m_s"], p["exponent_m"])
                             for z in p["heights_m"]],
        "sampler_heights_m": heights.tolist(), "sampler_speeds_m_s": sampled.tolist(),
        "power_mean_m_s": power_law_depth_averaged(p["depth_m"], p["surface_speed_m_s"], p["exponent_m"]),
        "log_surface_speed_m_s": log_law_profile(p["depth_m"], p["shear_velocity_m_s"],
                                                 p["roughness_m"], p["von_karman"]),
        "log_mean_m_s": log_law_depth_averaged(p["depth_m"], p["shear_velocity_m_s"],
                                               p["roughness_m"], p["von_karman"]),
    }
    lateral = [lateral_factor(x, b["width_m"], b["retardation"]) for x in b["positions_m"]]
    blockage = blockage_factor(b["width_m"], b["depth_m"], b["beam_m"], b["draft_m"])
    corrected = corrected_profile(
        lambda z: power_law_profile(z, p["depth_m"], p["surface_speed_m_s"], p["exponent_m"]),
        lateral[2] * blockage)
    bank = {
        "lateral_factors": lateral, "blockage_factor": blockage,
        "bend_factors": [bend_factor(x, b["width_m"], b["outer_bias"]) for x in (0.0, 50.0, 100.0)],
        "superelevation_m": bend_superelevation(b["speed_m_s"], b["width_m"], b["radius_m"], b["gravity_m_s2"]),
        "corrected_surface_speed_m_s": corrected(p["depth_m"]),
    }
    w, g = fit_weibull(e["weibull_series_m_s"]), fit_gumbel(e["gumbel_series_m_s"])
    extremes = {
        "weibull_shape": w.shape, "weibull_scale_m_s": w.scale,
        "weibull_return_levels_m_s": [w.return_level(e["return_period_years"], rate)
                                      for rate in e["samples_per_year"]],
        "gumbel_location_m_s": g.location, "gumbel_scale_m_s": g.scale,
        "gumbel_return_level_m_s": g.return_level(e["return_period_years"]),
        "seasons": seasonal_summary(e["seasonal_values_m_s"], e["season_labels"]),
    }
    vessel = VesselProperties("synthetic barge", v["length_m"], v["beam_m"], v["draft_m"], v["displacement_t"])
    uniform = lambda z: v["uniform_speed_m_s"]  # noqa: E731
    head = current_load(vessel, uniform, v["water_depth_m"], water_density=v["density_kg_m3"])
    beam = current_load(vessel, uniform, v["water_depth_m"], direction_deg=90,
                        water_density=v["density_kg_m3"])
    profiled = current_load(
        vessel, lambda z: power_law_profile(z, v["water_depth_m"], v["profile_surface_speed_m_s"],
                                            v["profile_exponent_m"]),
        v["water_depth_m"], water_density=v["density_kg_m3"], n_slices=v["slices"])
    towing = [towing_assessment(head, pull, efficiency=v["efficiency"], reserve_factor=v["reserve_factor"],
                                yaw_capacity_Nm=v["yaw_capacity_nm"]) for pull in v["available_pull_n"]]
    loads = {"slot_factor": shallow_drag_factor(v["water_depth_m"], v["draft_m"]),
             "head_uniform": head, "beam_uniform": beam, "head_power_law": profiled,
             "towing": towing}
    return canonical({"inputs": inputs, "profile": profile, "bank": bank,
                      "extremes": extremes, "loads": loads})


def numbers(data):
    """Every reported answer with its unit, hand expression and source tag."""
    pr, bk, ex, ld = data["profile"], data["bank"], data["extremes"], data["loads"]
    return [
        ("Power-law speed at z = 2 m", pr["power_speeds_m_s"][2], "m/s", "2 (1/2)^(1/6)", "H, S"),
        ("Power-law depth mean", pr["power_mean_m_s"], "m/s", "2 × 6/7", "H, S"),
        ("Log-law speed at z = 4 m", pr["log_surface_speed_m_s"], "m/s", "(0.1/0.41) ln 400", "H, S"),
        ("Log-law depth mean", pr["log_mean_m_s"], "m/s", "0.1/(0.41 × 4) (4 ln 400 − 3.99)", "H, S"),
        ("Lateral factor, bank", bk["lateral_factors"][0], "-", "1 − 1 + 0", "H, S"),
        ("Lateral factor, quarter width", bk["lateral_factors"][1], "-", "6 × 1/4 × 3/4 = 9/8", "H, S"),
        ("Lateral factor, centre", bk["lateral_factors"][2], "-", "6 × 1/4 = 3/2", "H, S"),
        ("Blockage factor", bk["blockage_factor"], "-", "1/(1 − 50/500) = 10/9", "H, C1, S"),
        ("Bend factor, outer bank", bk["bend_factors"][2], "-", "1 + 0.2", "H, S"),
        ("Superelevation", bk["superelevation_m"], "m", "4/9.80665 × ln(250/150)", "H, C2, G, S"),
        ("Corrected surface speed", bk["corrected_surface_speed_m_s"], "m/s", "2 × 3/2 × 10/9 = 10/3", "H, S"),
        ("Weibull shape", ex["weibull_shape"], "-", "2 (series on exact quantiles)", "H, C3, S"),
        ("Weibull scale", ex["weibull_scale_m_s"], "m/s", "1", "H, C3, S"),
        ("Weibull 10-year level, 1 sample/yr", ex["weibull_return_levels_m_s"][0], "m/s", "(ln 10)^(1/2)", "H, C3, S"),
        ("Weibull 10-year level, 2 samples/yr", ex["weibull_return_levels_m_s"][1], "m/s",
         "(−ln(1 − 0.9^(1/2)))^(1/2)", "H, C3, S"),
        ("Gumbel location", ex["gumbel_location_m_s"], "m/s", "3", "H, C4, S"),
        ("Gumbel scale", ex["gumbel_scale_m_s"], "m/s", "0.5", "H, C4, S"),
        ("Gumbel 10-year level", ex["gumbel_return_level_m_s"], "m/s", "3 − 0.5 ln(−ln 0.9)", "H, C4, S"),
        ("Slot drag factor", ld["slot_factor"], "-", "(3/(3 − 2))² = 9", "H, C1, S"),
        ("Head surge, uniform 2 m/s", ld["head_uniform"]["Fx_surge_N"], "N", "½ × 1000 × 4 × 20 × 0.55 × 9", "H, S"),
        ("Beam sway, uniform 2 m/s", ld["beam_uniform"]["Fy_sway_N"], "N", "½ × 1000 × 4 × 80 × 1.2 × 9", "H, S"),
        ("Beam yaw, uniform 2 m/s", ld["beam_uniform"]["Mz_yaw_Nm"], "N m", "½ × 1000 × 4 × 80 × 40 × 0.4 × 9", "H, S"),
        ("Head surge, power law", ld["head_power_law"]["Fx_surge_N"], "N",
         "½ × 1000 × 9(1 − 3^(−4/3))/2 × 20 × 0.55 × 9", "H, S"),
        ("Required nominal pull", ld["towing"][0]["required_bollard_pull_N"], "N", "198000 × 1.2/0.8", "H, S"),
    ]


def inventory_rows():
    """Bind the human inventory to all public module functions in the source."""
    rows, names = [], set()
    for filename in MODULE_FILES:
        tree = ast.parse((ROOT / PACKAGE / filename).read_text(encoding="utf-8"))
        for node in tree.body:
            if isinstance(node, ast.FunctionDef) and not node.name.startswith("_"):
                names.add(node.name)
                inputs, outputs = INVENTORY[node.name]
                rows.append(
                    f'<tr><td><code>{html.escape(node.name)}</code><br>{html.escape(filename)}</td>'
                    f'<td>{html.escape(inputs)}</td><td>{html.escape(outputs)} [S]</td></tr>'
                )
    if names != set(INVENTORY):
        raise ValueError("Public function inventory has drifted")
    return "".join(rows)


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
    number_rows = "".join(
        f'<tr><td>{escape(label)}</td><td>{value:.6g}</td><td>{escape(unit)}</td>'
        f'<td>{escape(expr)}</td><td>[{source}]</td></tr>'
        for label, value, unit, expr, source in numbers(data)
    )
    towing = data["loads"]["towing"]
    tow_rows = "".join(
        f'<tr><td>{row["available_bollard_pull_N"]:.0f}</td><td>{row["required_bollard_pull_N"]:.0f}</td>'
        f'<td>{row["required_yaw_capacity_Nm"]:.0f}</td><td>{row["yaw_ok"]}</td><td>{row["go"]}</td><td>[H, S]</td></tr>'
        for row in towing
    )
    p = data["inputs"]["profile"]
    pts = " ".join(f"{80 + 300 * u / p['surface_speed_m_s']:.1f},{220 - 180 * z / p['depth_m']:.1f}"
                   for z, u in zip(data["profile"]["sampler_heights_m"], data["profile"]["sampler_speeds_m_s"]))
    # Diagram positions are presentation coordinates, not dimensions or results.
    figure = f'''<svg viewBox="0 0 460 260" role="img" aria-label="Sampled synthetic power-law profile">
<path d="M80 40 V220 H400" fill="none" stroke="currentColor"/>
<polyline points="{pts}" fill="none" stroke="var(--brand)" stroke-width="2"/>
<text x="180" y="250">speed / surface speed</text><text x="10" y="30">height above bed</text>
<text x="60" y="224">0</text><text x="370" y="236">1</text></svg>'''
    pr, bk, ld = data["profile"], data["bank"], data["loads"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>River-currents module analysis</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>River-currents module analysis</h1>
<p>Velocity profiles, bank and bend corrections, extreme fits and steady vessel loads; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Calculation</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>The public river-currents API reproduces every hand-derived value in the numbers table for the synthetic inputs below [H, S]. The head-current case with a 2 m/s uniform current needs a nominal pull of {towing[0]["required_bollard_pull_N"]:.0f} N, so the steady force comparison passes against a supplied 300000 N and fails against 250000 N [H, S]. These are arithmetic checks of the implemented equations; they establish no river navigation, towing or design qualification.</p>
<p>The review found four correctness defects, fixed in this revision with regression tests: NaN or infinite profile parameters passed the validation and returned non-finite or silently finite speeds; the log-law sampler accepted a nonpositive depth; <code>seasonal_summary</code> rejected NumPy arrays; and the example figure ignored the calculation exponent. Open findings that need an owner decision are listed in section 8.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<h2 id="s2">2. Context and scope</h2>
<p>The package supplies bed-referenced vertical profiles, assumed lateral and bend shapes, a continuity blockage factor, constant-speed bend superelevation, probability-plot extreme fits and steady draft-integrated vessel loads with a tug capacity comparison. Reviewed source revision: <code>{REVIEWED_REVISION}</code> plus the fixes of this revision [S]. The manifest binds the exact reviewed file bytes. A rebuild checks the current bytes; a matching replay alone is not independent numerical evidence.</p>
<p>Scope is the public functions of the package, each called with synthetic inputs. The existing synthetic example in <a href="../../../domains/hydrodynamics/river_currents/river-current-analysis.html">docs/domains/hydrodynamics/river_currents</a> and its own basis file are preserved and separately tested [W]. Tidal reversal, unsteady flow, calibrated hull coefficients and tug performance at speed are outside the module (#2000, #2002).</p>
<h2 id="s3">3. Input basis</h2>
<p>[H] defines every numerical input below as a synthetic arithmetic value chosen so that each answer has a closed form. No input is a measured river, a selected design basis or a calibrated coefficient. The extreme-value series are generated, not observed: each value is the exact quantile of the stated distribution at plotting position (i − 0.5)/10. [G] supplies standard gravity.</p>
<table><thead><tr><th>Input</th><th>Unit</th><th>Basis</th></tr></thead><tbody>
<tr><td>Depth 4, surface speed 2, exponent 6, heights 0 to 4</td><td>m; m/s; -; m</td><td>Synthetic [H]. The exponent is the module default; its suitability for a river is NOT_EVALUATED.</td></tr>
<tr><td>Shear velocity 0.1, roughness 0.01, von Karman 0.41</td><td>m/s; m; -</td><td>Synthetic [H]; 0.41 equals the module constant <code>VON_KARMAN</code> [S] and is used as an input value, not independently cited here.</td></tr>
<tr><td>Channel 100 × 5, obstruction 20 × 2.5, retardation 1, outer bias 0.2</td><td>m; m; -; -</td><td>Synthetic [H]; the lateral and bend shapes are assumed shapes in the code, not calibrations [S].</td></tr>
<tr><td>Bend speed 2, centreline radius 200, gravity 9.80665</td><td>m/s; m; m/s²</td><td>Synthetic [H]; standard gravity [G].</td></tr>
<tr><td>Weibull series (shape 2, scale 1); Gumbel series (location 3, scale 0.5); T = 10; 1 and 2 samples per year</td><td>m/s; years; 1/year</td><td>Synthetic exact-quantile series [H]; distribution definitions [C3, C4].</td></tr>
<tr><td>Barge 40 × 10 × 2, displacement 500, water depth 3, density 1000</td><td>m; t; m; kg/m³</td><td>Synthetic [H]; displacement is stored but unused by the load.</td></tr>
<tr><td>Uniform 2 m/s; power law 2 m/s, exponent 6; 1000 slices</td><td>m/s; -; -</td><td>Synthetic [H].</td></tr>
<tr><td>Available pull 300000 and 250000, efficiency 0.8, reserve 1.2, yaw capacity 0</td><td>N; -; -; N m</td><td>Synthetic comparison values [H]; not tug data.</td></tr>
</tbody></table>
<p>Table 1. Synthetic input register. Exact values follow; key suffixes give SI units.</p>
<pre>{escape(json_text(data["inputs"]))}</pre>
<h2 id="s4">4. Method and public function inventory</h2>
<p>Profiles: power law u = u_s (z/H)^(1/m), whose depth integral gives u_s m/(m + 1); log law u = (u*/κ) ln(z/z0), whose integral from z0 to H with ∫ln(z/z0)dz = z ln(z/z0) − z gives (u*/(κH))[H ln(H/z0) − (H − z0)] [S, H].</p>
<p>Bank and bend: the lateral shape 1 − r + 6 r x(1 − x) integrates to one over 0 ≤ x ≤ 1; the bend bias 1 + a(2x − 1) also integrates to one [S, H]. Continuity Q = uA through the area remaining beside a rectangular obstruction gives 1/(1 − BT/(WH)) [C1]. Radial equilibrium ρu²/r = ρg dη/dr for constant speed, integrated across the bend, gives η_out − η_in = (u²/g) ln((R + W/2)/(R − W/2)) [C2].</p>
<p>Extremes: the Weibull CDF F = 1 − exp(−(x/λ)^k) linearises to ln(−ln(1 − F)) = k ln x − k ln λ [C3]; the Gumbel CDF F = exp(−exp(−(x − μ)/β)) linearises to −ln(−ln F) = (x − μ)/β [C4]. Both are fitted by ordinary least squares at F = (i − 0.5)/n. The return level solves F(x)^n = 1 − 1/T for n samples per year [S].</p>
<p>Vessel loads: <code>current_load</code> calls the repository <code>OCIMFLoading.current_load</code> at unit speed, which uses q = ½ρV², areas BT (surge) and LT (sway, yaw × L) and coefficients Cx = 0.45 + 0.1|cos θ|, Cy = 1.2 + 0.4|cos θ|, Cmz = 0.4 sin θ (1 + |cos θ|) [S]. It multiplies by the draft mean of u|u| (midpoint rule) and by the slot factor [H/(H − T)]² [C1]. <code>towing_assessment</code> requires hypot(Fx, Fy) × reserve/efficiency ≤ available pull and |Mz| ≤ yaw capacity [S].</p>
<table><thead><tr><th>Public function / source</th><th>Inputs and units</th><th>Output and evaluated scope</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p>Table 2. Public function inventory, generated from the source and checked for drift. <code>WeibullFit.return_level</code> and <code>GumbelFit.return_level</code> are evaluated through the fits [S].</p>
<h2 id="s5">5. Worked calculation</h2>
<p>[H] Profiles, H = 4 m, u_s = 2 m/s, m = 6: u(2) = 2 × (1/2)^(1/6) = {pr["power_speeds_m_s"][2]:.6g} m/s; mean = 2 × 6/7 = {pr["power_mean_m_s"]:.6g} m/s. Log law with u* = 0.1 m/s, z0 = 0.01 m, κ = 0.41: u(4) = (0.1/0.41) ln 400 = {pr["log_surface_speed_m_s"]:.6g} m/s; mean = 0.1/(0.41 × 4) × (4 ln 400 − 3.99) = {pr["log_mean_m_s"]:.6g} m/s.</p>
<p>[H] Bank: with r = 1, x = 0, 1/4 and 1/2 give 0, 9/8 and 3/2. Blockage: 20 × 2.5 = 50 m² of 100 × 5 = 500 m², so 1/(1 − 0.1) = 10/9. The corrected surface speed at the centre is 2 × 3/2 × 10/9 = 10/3 m/s. Bend: outer bank factor 1.2; superelevation (2²/9.80665) × ln(250/150) = {bk["superelevation_m"]:.6g} m.</p>
<p>[H] Extremes: because each series value lies exactly on the transformed line, least squares returns the generating parameters (shape 2, scale 1 m/s; location 3 m/s, scale 0.5 m/s). Ten-year levels: Weibull one sample per year (ln 10)^(1/2) = {data["extremes"]["weibull_return_levels_m_s"][0]:.6g} m/s; two samples per year, F = 0.9^(1/2), (−ln(1 − 0.9^(1/2)))^(1/2) = {data["extremes"]["weibull_return_levels_m_s"][1]:.6g} m/s; Gumbel 3 − 0.5 ln(−ln 0.9) = {data["extremes"]["gumbel_return_level_m_s"]:.6g} m/s.</p>
<p>[H] Loads, L = 40 m, B = 10 m, T = 2 m, H = 3 m, ρ = 1000 kg/m³: slot factor (3/1)² = 9. Head current θ = 0, uniform 2 m/s: Fx = ½ × 1000 × 2² × (10 × 2) × 0.55 × 9 = 198000 N. Beam current θ = 90°: Fy = ½ × 1000 × 4 × (40 × 2) × 1.2 × 9 = 345600 N; Mz = ½ × 1000 × 4 × 80 × 40 × 0.4 × 9 = 2304000 N m. Power-law head current, u = 2(z/3)^(1/6) over z from 1 to 3 m: mean u² = (1/2) ∫ 4(z/3)^(1/3) dz = 9(1 − 3^(−4/3))/2 m²/s², giving Fx = {ld["head_power_law"]["Fx_surge_N"]:.6g} N. Towing: required pull 198000 × 1.2/0.8 = 297000 N, which passes against 300000 N and fails against 250000 N; Mz = 0 meets the zero yaw capacity.</p>
<figure>{figure}<figcaption>Figure 1. Sampled power-law profile from <code>river_velocity_profile</code> at the five synthetic heights [H, S]; coordinates are normalised.</figcaption></figure>
<h2 id="s6">6. Checks</h2>
<p>The dedicated report test recomputes every value in the numbers table from the closed forms of section 5 without calling the package. Relative tolerance is 1e-10 for closed-form results, covering 12-significant-digit encoding and floating-point roundoff, and 1e-6 for the power-law load, which bounds the midpoint-rule error with 1000 slices (estimated below 1e-7 relative). Decision flags are compared exactly. These are not uncertainty allowances [T].</p>
<p>Negative controls change a result value, regenerate a coherent report and manifest, and require the hand oracle to fail. Two clean external rebuilds must match the committed bytes, and manifest digests are read back independently [T]. The review fixes have their own regression tests, each of which fails on the pre-fix source [T].</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Quantity</th><th>Value</th><th>Unit</th><th>Hand expression</th><th>Source</th></tr></thead><tbody>{number_rows}</tbody></table>
<p>Table 3. Numbers table. Values are API outputs shown to six significant digits; <a href="results.json">results.json</a> retains twelve. Coefficients 0.55, 1.2 and 0.4 are repository values [S].</p>
<table><thead><tr><th>Available pull [N]</th><th>Required pull [N]</th><th>|Mz| [N m]</th><th>yaw_ok</th><th>go</th><th>Basis</th></tr></thead><tbody>{tow_rows}</tbody></table>
<p>Table 4. Steady towing comparison for the uniform head-current case. The go flag addresses only the supplied force and yaw capacities.</p>
<h2 id="s8">8. Limits / NOT_EVALUATED</h2>
<ul><li>Open finding O1: <code>current_load</code> always applies the full-width slot factor [H/(H − T)]². It is a continuity hypothesis that ignores side bypass and diverges as T approaches H; in this example it multiplies every load by 9. Whether to make it optional or replace it with a measured shallow-water coefficient needs an owner decision (#2002) [S].</li>
<li>Open finding O2: the current coefficients in <code>OCIMFLoading.current_load</code> (Cx, Cy, Cmz forms above) carry no traceable source in the code; their agreement with any published coefficient set is NOT_EVALUATED [S].</li>
<li>Open finding O3: the power law clips heights outside [0, H] and the log law returns zero below z0 without warning; callers cannot detect a height-unit error [S].</li>
<li>The power-law exponent default 6, the von Karman constant 0.41 and the log-law sampler defaults are module defaults, not calibrated values; their applicability to a given river is NOT_EVALUATED.</li>
<li>Lateral and bend shapes are assumed distributions; secondary flow, friction and velocity redistribution in bends are NOT_EVALUATED. The superelevation formula assumes constant speed across the bend.</li>
<li>Extreme fits use a fixed plotting position and least squares, a zero-location Weibull, and no declustering, confidence interval or trend; independence and sampling rate are caller assumptions.</li>
<li>Tug self-resistance, thrust at speed, wind, waves, passing-vessel interaction, unsteady and tidal flow and all operational acceptance are NOT_EVALUATED.</li></ul>
<h2 id="s9">9. Way forward</h2>
<p>Resolve O1 to O3 in separate issues. Before engineering use, supply measured river profiles and roughness, a sourced or measured current-coefficient set, a validated shallow-water and confinement correction and measured tug capacity at speed. Keep the hand-checked numbers table as the regression baseline when the methods change.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{escape(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul><li>[H] Independent hand derivations in section 5. Every synthetic input is defined in the input register and pinned in the dedicated test.</li>
<li>[C1] <a href="https://www.grc.nasa.gov/www/k-12/airplane/mass.html">NASA Glenn Research Center: Conservation of Mass</a>; constant-density continuity ρAV = constant, used for the blockage and slot factors; cited in the module source, re-checked 2026-12-18.</li>
<li>[C2] <a href="https://openstax.org/books/university-physics-volume-1/pages/6-3-centripetal-force">OpenStax University Physics Volume 1, section 6.3, equation 6.3</a> (centripetal force F_c = mv²/r) and <a href="https://openstax.org/books/university-physics-volume-1/pages/14-1-fluids-density-and-pressure">section 14.1, equation 14.4</a> (p = p₀ + ρhg); radial and hydrostatic balance; cited in the module source, re-checked 2026-12-18.</li>
<li>[C3] <a href="https://www.itl.nist.gov/div898/handbook/eda/section3/eda3668.htm">NIST/SEMATECH e-Handbook, section 1.3.6.6.8, Weibull distribution</a>; standard-form CDF F(x) = 1 − exp(−x^γ), applied here with x → x/λ and γ = k; cited in the module source, re-checked 2026-12-18.</li>
<li>[C4] <a href="https://www.itl.nist.gov/div898/handbook/eda/section3/eda366g.htm">NIST/SEMATECH e-Handbook, section 1.3.6.6.16, Extreme Value Type I distribution</a>; standard-form maximum CDF F(x) = exp(−exp(−x)), applied here with x → (x − μ)/β; cited in the module source, re-checked 2026-12-18.</li>
<li>[G] <a href="https://physics.nist.gov/cgi-bin/cuu/Value?gn">NIST: standard acceleration of gravity</a>, g = 9.80665 m/s², listed as exact; re-checked 2026-12-18.</li>
<li>[S] Public package source at the reviewed revision plus this revision's fixes; exact source hashes follow. Docstrings describe code, not standards qualification.</li>
<li>[W] Existing synthetic river current example, built by <code>examples.py</code> from <code>examples/hydrodynamics/river_currents/basis.json</code>; unchanged by this report.</li>
<li>[T] <code>tests/reporting/test_river_currents_module_report.py</code> (hand oracle, negative controls, rebuild, manifest and links) and <code>tests/hydrodynamics/river_currents/test_review_fixes.py</code> (defect regressions).</li></ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest. Digests are SHA-256 over exact UTF-8 bytes with LF line endings. No runtime timestamps, absolute paths or environment identities enter the evidence.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# River-currents module analysis

The [module report](index.html) inventories the public API of
`src/digitalmodel/hydrodynamics/river_currents` and checks velocity profiles,
bank and bend corrections, extreme fits and steady vessel loads against hand
calculations with synthetic inputs. Physical and operational qualification
remain `NOT_EVALUATED`.

Rebuild with normal source imports and caller-selected external scratch:

```sh
PYTHONPATH=src uv run --no-project --with numpy python scripts/reports/build_river_currents_module_report.py --scratch "$REPORT_SCRATCH" --output-dir docs/reports/modules/river_currents
```

Set `REPORT_SCRATCH` to a writable directory outside the checkout. Both
arguments are required; only the five delivery files are written to the
output directory.

The [results](results.json) hold inputs and public API outputs at twelve
significant digits. The [manifest](manifest.json) binds the other deliverable
bytes and the exact source, builder, styles and tests; it excludes itself.
The [change history](changes.json) matches the report revision table.

Run `tests/reporting/test_river_currents_module_report.py`. Its hand
calculation is independent of the API replay and byte-rebuild checks.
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
