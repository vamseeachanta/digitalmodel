# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the walk-to-work gangway module report (#7999)."""

import argparse
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/marine_ops/w2w_gangway"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for marine_ops/w2w_gangway: code review, the "
        "relative landing RAO and the heave, inclination and velocity limits "
        "worked by hand, the weighted operability of a synthetic scatter, a "
        "persistence count and a peak-period sweep. GangwayEnvelope, "
        "LandingPoint and gangway_operability_table now refuse booleans; True "
        "was taken as 1 (a 1 deg slew, a 1 m lever arm, a Pierson-Moskowitz "
        "shape for gamma, a 1 h time step)."
    ),
}]
SOURCES = [
    f"{PACKAGE}/__init__.py", f"{PACKAGE}/gangway_models.py",
    f"{PACKAGE}/relative_motion.py", f"{PACKAGE}/operability.py",
    "scripts/reports/build_w2w_gangway_module_report.py",
    "tests/reporting/test_w2w_gangway_module_report.py",
    "src/digitalmodel/marine_ops/envelope_numerics.py",
    "tests/marine_ops/w2w_gangway/test_operability.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
PUBLIC = {
    "LandingPoint": ("SOV and target lever arms [m] from each RAO origin to the landing, common axes.",
                     "Frozen model; refuses non-finite values and booleans."),
    "GangwayEnvelope": ("Telescope minimum, nominal and maximum [m]; slew [deg]; heave allowance [m]; "
                        "velocity [m/s]; acceleration [m/s²]; ramp inclination [deg].",
                        "Frozen model; nominal length strictly inside the telescope limits."),
    "RelativeMotionRAO": ("Frequencies [rad/s], headings [deg], complex tip-minus-target xyz [m/m], "
                          "SOV pitch [rad/m].", "Validated container."),
    "compute_relative_rao": ("Two six-DOF RAOSet (m/m, deg/m), LandingPoint, optional body origins [m].",
                             "RelativeMotionRAO at the landing, rigid-body transfer then complex subtraction."),
    "gangway_operability_table": ("ScatterDiagram, GangwayEnvelope, RelativeMotionRAO; optional paired "
                                  "Hs [m] and Tp [s] records, time step [h], JONSWAP gamma [-].",
                                  "Hs limit per Tp with governing criterion and heading, operable mask, "
                                  "weighted operability [%], optional persistence [h]."),
    "GangwayOperabilityTable": ("Result of gangway_operability_table.", "Dataclass."),
    "PeriodLimit": ("Tp [s], Hs limit [m], criterion, heading [deg].", "Dataclass."),
}
# [H] synthetic constant, in-phase RAOs and limits, chosen for clean hand
# arithmetic. They are not a vessel, a floater or an equipment rating.
INPUTS = {
    "frequencies_rad_s": [0.001, 0.5, 1.0, 15.0], "headings_deg": [0.0, 90.0],
    "water_depth_m": 200.0,
    "sov_rao": {"heave_m_per_m": 1.1, "pitch_deg_per_m": 0.5729577951308232},
    "target_rao": {"heave_m_per_m": 0.4},
    "landing": {"sov_xyz_m": [20.0, 0.0, 0.0], "floater_xyz_m": [-5.0, 0.0, 12.0]},
    "gangway": {"telescope_min_m": 17.0, "nominal_length_m": 20.0, "telescope_max_m": 22.0,
                "slew_deg": 5.0, "heave_comp_m": 0.55, "max_velocity_mps": 0.46,
                "max_acceleration_mps2": 3.0, "inclination_deg": 10.0},
    "scatter": {"hs_bins": [1.0, 2.0, 3.0], "tp_bins": [6.0, 12.0],
                "occurrences": [[10.0, 15.0], [20.0, 30.0], [15.0, 10.0]]},
    "gamma": 3.3,
    "records": {"hs_m": [2.0, 2.0, 2.0, 2.0, 2.0], "tp_s": [12.0, 11.0, 6.0, 6.0, 12.0],
                "time_step_hours": 1.5},
    "sweep_tp_s": [5.0, 6.0, 7.0, 8.0, 10.0, 12.0, 14.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def rao_set(name, amplitudes):
    """Constant, zero-phase six-DOF RAOs on the synthetic grid."""
    import numpy as np
    from digitalmodel.hydrodynamics.diffraction.output_schemas import (
        DOF, FrequencyData, HeadingData, RAOComponent, RAOSet)

    i = INPUTS
    frequencies = FrequencyData(np.array(i["frequencies_rad_s"]), None, 0, 0, 0)
    headings = HeadingData(np.array(i["headings_deg"]), 0, 0, 0)
    shape = (len(i["frequencies_rad_s"]), len(i["headings_deg"]))
    components = {}
    for dof in DOF:
        key = dof.name.lower()
        unit = "m_per_m" if key in ("surge", "sway", "heave") else "deg_per_m"
        value = amplitudes.get(f"{key}_{unit}", 0.0)
        magnitude = np.full(shape, value, dtype=float)
        components[key] = RAOComponent(dof, magnitude, np.zeros(shape), frequencies, headings, "")
    return RAOSet(name, "synthetic", i["water_depth_m"], **components, created_date="")


def jonswap_moment(tp, order, cut, gamma=3.3):
    """Spectral moment of a unit-Hs JONSWAP spectrum truncated at cut x wp.

    Own quadrature of the Hasselmann et al. (1973) form, normalised to
    m0 = 1/16 m^2 over 0.01 to 200 wp; independent of the module's spectrum.
    """
    import numpy as np

    trapezoid = getattr(np, "trapezoid", None) or np.trapz
    wp = 2 * np.pi / tp
    w = np.linspace(0.01 * wp, 200 * wp, 2_000_001)
    sigma = np.where(w <= wp, 0.07, 0.09)
    shape = w**-5 * np.exp(-1.25 * (wp / w) ** 4) * gamma ** np.exp(
        -((w - wp) ** 2) / (2 * sigma**2 * wp**2))
    shape = shape * (1 / 16) / trapezoid(shape, w)
    keep = w <= cut * wp
    return float(trapezoid((w**order * shape)[keep], w[keep]))


def cutoff_study():
    """Velocity and acceleration limits at Tp 6 s against the spectral cut-off."""
    i, g = INPUTS, INPUTS["gangway"]
    rows = []
    for cut in (8, 20, 60, 200):
        # Resultant spectrum is 0.5^2 S, so 2 sqrt(m_n) x 0.5 = sqrt(m_n) per metre of Hs.
        rows.append({"cut_over_wp": cut,
                     "velocity_hs_limit_m": g["max_velocity_mps"] / jonswap_moment(6.0, 2, cut, i["gamma"]) ** 0.5,
                     "acceleration_hs_limit_m": g["max_acceleration_mps2"] / jonswap_moment(6.0, 4, cut, i["gamma"]) ** 0.5})
    return rows


def stable(value):
    """Round floats to 12 significant digits.

    The last binary digits of the spectral quadrature differ between numpy
    builds; rounding keeps the rebuild byte-identical across platforms.
    """
    if isinstance(value, float):
        return float(f"{value:.12g}")
    if isinstance(value, dict):
        return {k: stable(v) for k, v in value.items()}
    if isinstance(value, list):
        return [stable(v) for v in value]
    return value


def limit_row(p):
    return {"tp_s": float(p.tp_s), "hs_limit_m": float(p.hs_limit_m),
            "criterion": p.criterion, "heading_deg": p.heading_deg}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.marine_ops.w2w_gangway import (
        GangwayEnvelope, LandingPoint, compute_relative_rao, gangway_operability_table)
    from digitalmodel.orcaflex.weather_window import ScatterDiagram

    i = INPUTS
    relative = compute_relative_rao(
        rao_set("SOV", i["sov_rao"]), rao_set("target", i["target_rao"]),
        LandingPoint(**{k: tuple(v) for k, v in i["landing"].items()}))
    gangway = GangwayEnvelope(**i["gangway"])
    table = gangway_operability_table(
        ScatterDiagram(**i["scatter"]), gangway, relative,
        hs_timeseries=i["records"]["hs_m"], tp_timeseries=i["records"]["tp_s"],
        time_step_hours=i["records"]["time_step_hours"], gamma=i["gamma"])
    sweep = gangway_operability_table(
        ScatterDiagram(hs_bins=[1.0], tp_bins=i["sweep_tp_s"],
                       occurrences=[[1.0] * len(i["sweep_tp_s"])]),
        gangway, relative, gamma=i["gamma"])
    xyz = relative.xyz[1, 0]
    stats = table.persistence
    return stable({
        "inputs": i,
        "relative_rao_heading_0": {
            "x_m_per_m": float(xyz[0].real), "y_m_per_m": float(xyz[1].real),
            "z_m_per_m": float(xyz[2].real),
            "sov_pitch_rad_per_m": float(relative.sov_pitch_rad_per_m[1, 0].real)},
        "limits": [limit_row(p) for p in table.limits],
        "operable": table.operable.tolist(),
        "operability_pct": float(table.operability_pct),
        "persistence": {k: float(getattr(stats, k)) for k in (
            "mean_window_hours", "max_window_hours", "total_hours_below")}
        | {"num_windows": int(stats.num_windows)},
        "sweep": [limit_row(p) for p in sweep.limits],
        "cutoff_study_tp_6s": cutoff_study(),
        "citation": {"code_id": table.citation.code_id, "revision": table.citation.revision,
                     "section": table.citation.section},
    })


def inventory_rows():
    """Bind the inventory to the package exports."""
    from digitalmodel.marine_ops import w2w_gangway

    if set(w2w_gangway.__all__) != set(PUBLIC):
        raise ValueError("Public API inventory has drifted from w2w_gangway.__all__")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(PUBLIC[n][0])}</td>"
        f"<td>{html.escape(PUBLIC[n][1])} [S]</td></tr>" for n in sorted(PUBLIC))


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, g, r = data["inputs"], data["inputs"]["gangway"], data["relative_rao_heading_0"]
    short, long = data["limits"]
    stats = data["persistence"]
    history = "".join(
        f"<tr><td>{esc(c['revision'])}</td><td>{esc(c['date'])}</td><td>{esc(c['change'])}</td></tr>"
        for c in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    limit_rows = "".join(
        f"<tr><td>{p['tp_s']:.1f}</td><td>{p['hs_limit_m']:.4f}</td><td>{esc(str(p['criterion']))}</td>"
        f"<td>{p['heading_deg']:.0f}</td></tr>" for p in data["limits"])
    sweep_rows = "".join(
        f"<tr><td>{p['tp_s']:.1f}</td><td>{p['hs_limit_m']:.4f}</td><td>{esc(str(p['criterion']))}</td></tr>"
        for p in data["sweep"])
    mask_rows = "".join(
        f"<tr><td>{hs:.1f}</td>" + "".join(
            f"<td>{n:g} ({'operable' if ok else 'stopped'})</td>" for n, ok in zip(occ, row, strict=True))
        + "</tr>"
        for hs, occ, row in zip(i["scatter"]["hs_bins"], i["scatter"]["occurrences"], data["operable"], strict=True))

    def xy(tp, hs):
        return 70 + 560 * (tp - 4) / 11, 170 - 140 * min(hs, 3.0) / 3.0
    pts = [xy(p["tp_s"], p["hs_limit_m"]) for p in data["sweep"]]
    poly = " ".join(f"{x:.1f},{y:.1f}" for x, y in pts)
    dots = "".join(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4" fill="var(--brand)"/>' for x, y in pts)
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Limiting Hs against peak period">'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="190">4 s</text><text x="610" y="190">15 s</text>'
              f'<text x="10" y="35">3 m</text><text x="300" y="205">peak period Tp</text></svg>')
    cite = data["citation"]
    cut_rows = "".join(
        f"<tr><td>{c['cut_over_wp']}</td><td>{c['velocity_hs_limit_m']:.4f}</td>"
        f"<td>{c['acceleration_hs_limit_m']:.4f}</td></tr>" for c in data["cutoff_study_tp_6s"])
    c8, c60 = data["cutoff_study_tp_6s"][0], data["cutoff_study_tp_6s"][2]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Walk-to-work gangway module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Walk-to-work gangway module report</h1>
<p>Relative motion at the gangway landing and the significant-amplitude operability screen of a motion-compensated gangway; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic service vessel and target with constant, in-phase RAOs, the landing has a relative vertical RAO of {r['z_m_per_m']:.4f} m/m [H, S]. With a heave allowance of {g['heave_comp_m']:.2f} m the heave criterion governs at Tp = {long['tp_s']:.0f} s and stops operation at Hs = {long['hs_limit_m']:.4f} m, equal to the hand value 0.55 / (2 × 0.5 / 4) = 2.2 m [H]. At Tp = {short['tp_s']:.0f} s the {esc(short['criterion'])} criterion governs at Hs = {short['hs_limit_m']:.4f} m. An independent quadrature of the JONSWAP shape cut off at 8 ωp, as the module does, gives {c8['velocity_hs_limit_m']:.4f} m [H, T]; without the cut-off the limit is lower (finding F7). The synthetic scatter is {data['operability_pct']:.1f} % operable, the hand count 55 of 100 occurrences [H].</p>
<p>The code review found one defect class, now fixed, and one open numerical finding (F7): the response moments stop at 8 ωp, which leaves the velocity limit at Tp = 6 s {100 * (c8['velocity_hs_limit_m'] / c60['velocity_hs_limit_m'] - 1):.1f} % above the value at 60 ωp, and the acceleration moment m₄ of the ω⁻⁵ tail does not converge, so the acceleration limit is set by the cut-off. The fixed defect: <code>GangwayEnvelope</code>, <code>LandingPoint</code> and <code>gangway_operability_table</code> took True as 1, so a boolean gave a 1 deg slew, a 1 m lever arm, a Pierson-Moskowitz spectrum (gamma 1) or a 1 h time step without notice. Five further findings are recorded in section 8 without a change in method. Every equipment limit, including the ramp inclination, is an input; the module states no DNV-ST-0358 value and approves no operation.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds four Python files: the input models, the relative-motion transfer and the operability screen [S]. This report covers all of them. The screen compares the significant single amplitude (2σ) of six demands with the corresponding allowance; the module cites {esc(cite['code_id'])} {esc(cite['revision'])}, {esc(cite['section'])}, for the ramp inclination, the operating envelope and the treatment of reaching a telescope limit as a stop [S]. No clause text is reproduced here.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are the same as the module's test fixture <code>tests/marine_ops/w2w_gangway/fixtures/sov_spar_scenario.yml</code>, and are not a vessel, a floater or an equipment rating.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>SOV heave RAO; pitch RAO</td><td>1.1; 0.5729578 (0.01 rad/m)</td><td>m/m; deg/m</td><td>[H] constant over 0.001 to 15 rad/s, headings 0 and 90 deg, zero phase</td></tr>
<tr><td>Target heave RAO</td><td>0.4</td><td>m/m</td><td>[H]</td></tr>
<tr><td>Lever arms SOV; target</td><td>(20, 0, 0); (−5, 0, 12)</td><td>m</td><td>[H]</td></tr>
<tr><td>Telescope minimum, nominal, maximum</td><td>{g['telescope_min_m']:.1f}, {g['nominal_length_m']:.1f}, {g['telescope_max_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Slew; inclination</td><td>{g['slew_deg']:.1f}; {g['inclination_deg']:.1f}</td><td>deg</td><td>[H] inputs, not DNV-ST-0358 values</td></tr>
<tr><td>Heave allowance</td><td>{g['heave_comp_m']:.2f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Velocity; acceleration limit</td><td>{g['max_velocity_mps']:.2f}; {g['max_acceleration_mps2']:.2f}</td><td>m/s; m/s²</td><td>[H]</td></tr>
<tr><td>JONSWAP gamma</td><td>{i['gamma']:.1f}</td><td>-</td><td>[H]; spectrum form of Hasselmann et al. (1973), σ 0.07 and 0.09</td></tr>
<tr><td>Scatter Hs upper edges; Tp</td><td>1, 2, 3; 6, 12</td><td>m; s</td><td>[H] occurrences 10, 15 / 20, 30 / 15, 10</td></tr>
<tr><td>Records Hs; Tp; step</td><td>2 × 5; 12, 11, 6, 6, 12; {i['records']['time_step_hours']:.1f}</td><td>m; s; h</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Each six-DOF RAO is transferred rigidly to the landing, u + θ × r with θ in rad/m, and the target response is subtracted as a complex number [S]. For each Tp the JONSWAP spectrum at Hs = 1 m gives the response spectra; the significant single amplitude is 2√m₀ for travel, 2√m₂ for velocity and 2√m₄ for acceleration of the summed x, y, z spectra [S]. The allowances are the shorter telescope stroke, L sin(slew), the heave allowance, the linearised ramp travel L × inclination [rad] from the pedestal (tip heave plus L × pitch), and the two rate limits. Linear response scales with Hs, so the limit is the smallest allowance ÷ demand per metre over all criteria and headings; operation passes only strictly below it [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names exported by <code>marine_ops.w2w_gangway</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Relative RAO. The SOV pitch 0.01 rad/m about y at arm (20, 0, 0) gives θ × r = (0, 0, −20 × 0.01) = (0, 0, −0.2) m/m. Tip heave 1.1 − 0.2 = 0.9 m/m; target heave 0.4 m/m with no rotation; relative z = 0.9 − 0.4 = 0.5 m/m; x = y = 0 [H]. The API gives z = {r['z_m_per_m']:.4f} m/m and pitch {r['sov_pitch_rad_per_m']:.4f} rad/m.</p>
<p>Heave. At Hs = 1 m, m₀ = Hs² / 16 = 0.0625 m², so the significant amplitude per metre of Hs is 2 × 0.5 × √0.0625 = 0.25 m. Limit 0.55 / 0.25 = 2.2 m at both periods [H].</p>
<p>Inclination. Pedestal heave 0.5 + 20 × 0.01 = 0.7 m/m, amplitude 0.7 × 0.5 = 0.35 m per metre of Hs; allowance 20 × 10π/180 = 3.4907 m; limit 9.97 m, so it does not govern [H].</p>
<p>Velocity. 2 × 0.5 × √m₂ = √m₂ per metre of Hs, with m₂ of the unit-Hs JONSWAP spectrum. The API limit at Tp = 6 s is {short['hs_limit_m']:.4f} m, below the heave limit; an independent quadrature cut off at 8 ωp gives 0.46 / √m₂ = {c8['velocity_hs_limit_m']:.4f} m. m₂ scales as 1/Tp², so the velocity limit grows in proportion to Tp (Table 6) and heave governs from 10 s [H, T].</p>
<table><thead><tr><th>Tp [s]</th><th>Hs limit [m]</th><th>Governing criterion</th><th>Heading [deg]</th></tr></thead><tbody>{limit_rows}</tbody></table>
<p class="caption">Table 4. Limits from the public API at the scatter periods.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/marine_ops/w2w_gangway/test_operability.py</code> asserts the boolean fix. <code>tests/reporting/test_w2w_gangway_module_report.py</code> repeats the hand values and an independent JONSWAP quadrature on the committed <a href="results.json">results.json</a> and on a fresh API run, shows that a wrong value fails, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is closed-form hand calculation and an independent quadrature of the same spectrum; no measured or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Hs upper edge [m]</th><th>Tp 6 s</th><th>Tp 12 s</th></tr></thead><tbody>{mask_rows}</tbody></table>
<p class="caption">Table 5. Scatter occurrences and verdicts. Operable: 10 + 15 + 30 = 55 of 100, {data['operability_pct']:.1f} %.</p>
<p>Persistence over the five 1.5 h records at Hs = 2 m: Tp 12 and 11 s pass (heave limit 2.2 m), the two 6 s records stop (limit {short['hs_limit_m']:.4f} m), the last 12 s record passes. Windows {stats['num_windows']}, longest {stats['max_window_hours']:.1f} h, total {stats['total_hours_below']:.1f} h [H, S].</p>
<table><thead><tr><th>Tp [s]</th><th>Hs limit [m]</th><th>Governing criterion</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Peak-period sweep, same vessel pair and envelope.</p>
<figure>{figure}<figcaption>Figure 1. Limiting Hs against peak period from the public API, clipped at 3 m [S].</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps API outputs to 12 significant digits.</p>
<table><thead><tr><th>Cut-off [× ωp]</th><th>Velocity Hs limit [m]</th><th>Acceleration Hs limit [m]</th></tr></thead><tbody>{cut_rows}</tbody></table>
<p class="caption">Table 7. Independent quadrature at Tp = 6 s against the upper integration limit; the module uses 8 ωp (finding F7) [H].</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>GangwayEnvelope</code> and <code>LandingPoint</code> took True as 1 (a 1 deg slew, a 1 m heave allowance, a 1 m lever arm), and <code>gangway_operability_table</code> took <code>gamma=True</code> as a Pierson-Moskowitz shape and <code>time_step_hours=True</code> as 1 h. Booleans now raise ValueError [S, T].</li>
<li><b>F2, recorded.</b> The screen is at the significant single amplitude. For a narrow-band Gaussian response exp(−2) = 13.5 % of cycles exceed it, so a passing sea state can still reach an end stop; the module docstring says so [S].</li>
<li><b>F3, recorded.</b> The inclination check is linearised about a horizontal gangway (allowance L × inclination in rad). At 10 deg the exact vertical offset is L sin α for a fixed ramp length and L tan α for a fixed horizontal distance; α / sin α = 1.0051 and α / tan α = 0.9899, so the linear allowance is 0.5 % above the first and 1.0 % below the second [H].</li>
<li><b>F4, recorded.</b> The velocity and acceleration screens use twice the vector RMS. The sum of the three axis mean squares gives the mean squared magnitude for any correlation. That sum alone cannot determine the distribution of resultant peaks [S].</li>
<li><b>F5, recorded.</b> The result names only the governing criterion per period. The margin of the other criteria is not returned, so the inclination and acceleration values in section 5 come from hand arithmetic, not from the API.</li>
<li><b>F6, recorded.</b> The spectrum is JONSWAP for every period, with one gamma. Swell, bimodal seas and directional spreading are not represented.</li>
<li><b>F7, open.</b> The response moments are integrated up to 8 ωp (<code>envelope_numerics.spectrum</code>). For velocity the truncated m₂ leaves the Hs limit at Tp = 6 s {100 * (c8['velocity_hs_limit_m'] / c60['velocity_hs_limit_m'] - 1):.1f} % above the 60 ωp value ({c8['velocity_hs_limit_m']:.4f} against {c60['velocity_hs_limit_m']:.4f} m). For acceleration the integrand of m₄ falls as ω⁻¹, so m₄ grows without bound with the cut-off and the limit falls from {c8['acceleration_hs_limit_m']:.4f} m at 8 ωp to {c60['acceleration_hs_limit_m']:.4f} m at 60 ωp (Table 7). The acceleration criterion therefore depends on an unstated spectral cut-off, and a short-period acceleration verdict is not established [H].</li>
<li>NOT_EVALUATED: gangway structural capacity, end-stop impact, DP capability, second-order and low-frequency motion, a measured RAO or scatter, and any DNV-ST-0358 or class acceptance of an operating envelope.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F7 needs a stated basis before acceleration verdicts are relied on: a cited high-frequency cut-off or tail for the wave spectrum, or a measured or vessel-specific RAO roll-off that bounds m₄. F5 should be closed by returning the demand and allowance of every criterion per period, so a report can state each margin from the API. A cited vessel and target RAO pair and a cited scatter diagram are needed before a real operability figure can be stated; until then the operability of any real operation is not established.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in sections 5 and 7.</li>
<li>[S] Module source; digests below. The module cites DNV-ST-0358 ({esc(cite['revision'])}), {esc(cite['section'])}.</li>
<li>[T] The two test files named in section 6.</li>
<li>Hasselmann, K. et al. (1973). Measurements of wind-wave growth and swell decay during the Joint North Sea Wave Project (JONSWAP). Deutsche Hydrographische Zeitschrift, Reihe A, Nr. 12. Spectrum form and σ values only.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Walk-to-work gangway module report

The [module report](index.html) reviews `marine_ops/w2w_gangway`: the landing
lever arms, the gangway envelope, the relative landing RAO and the
significant-amplitude operability screen. It works a synthetic vessel pair by
hand (relative RAO, heave, inclination and velocity limits, weighted
operability and persistence) and sweeps the peak period. It records one fixed
defect (booleans taken as 1) five recorded findings and one open finding (acceleration moment set by
the 8 ωp spectral cut-off). Every equipment limit
is an input; the report approves no operation.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_w2w_gangway_module_report.py --output-dir docs/reports/modules/w2w_gangway
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_w2w_gangway_module_report.py` checks the hand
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
