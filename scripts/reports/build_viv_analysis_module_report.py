# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the VIV analysis module report, vortex shedding core (#7850)."""

import argparse
import ast
import hashlib
import html
import json
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/subsea/viv_analysis"
CORE = f"{PACKAGE}/vortex_shedding.py"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the vortex shedding core: code review, "
        "hand-calculated shedding frequency, Reynolds number and profile "
        "statistics, and a velocity sweep. analyze_with_profile now passes a "
        "surface condition to the automatic Strouhal selection; it always took "
        "the smooth value. shedding_frequency now refuses booleans; True was "
        "taken as 1 and gave a frequency."
    ),
}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Reject empty output paths and preserve unrelated or edited files during rebuilds.",
}, {
    "revision": "C", "date": "2026-12-30",
    "change": (
        "Finding F3 now states the module's regime bounds (subcritical below 2 × 10⁵, supercritical above "
        "3.5 × 10⁶): the worked example at Re = 5 × 10⁵ lies between them, not in the module's supercritical "
        "range. It cites Pasam et al. (2023) for the smooth-cylinder transition near 4 × 10⁵ and marks the "
        "regime as assumed. The checks now cover every published Reynolds number, Strouhal number and velocity. "
        "No computed value changed."
    ),
}, {
    "revision": "D", "date": "2027-01-01",
    "change": (
        "Current profiles refuse Boolean quantities before interpolation or arithmetic. "
        "Linear profiles resolve cancellation at still water. A computed Reynolds "
        "number one rounding step below 1000 uses the inclusive boundary."
    ),
}]
MANIFEST_HEADER = {
    "schema_version": 1,
    "digest_convention": "SHA-256 over exact UTF-8 bytes with LF line endings; manifest excludes itself.",
}
SOURCES = [
    CORE, f"{PACKAGE}/models.py", f"{PACKAGE}/validation.py", f"{PACKAGE}/__init__.py",
    "scripts/reports/build_viv_analysis_module_report.py",
    "tests/reporting/test_viv_analysis_module_report.py",
    "tests/subsea/viv_analysis/test_vortex_shedding_review_7850.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "__init__": ("FluidProperties (density [kg/m³], kinematic viscosity [m²/s]); seawater default.",
                 "Analyzer bound to one fluid."),
    "shedding_frequency": ("Diameter D [m], velocity V [m/s], Strouhal number St [-].",
                           "f_s = St V / D [Hz]."),
    "reynolds_number": ("Diameter D [m], velocity V [m/s].", "Re = V D / ν [-]."),
    "strouhal_from_reynolds": ("Re [-]; surface key smooth, rough, straked or helical_strake.",
                               "Tabulated St [-] for Re ≥ 1000; refuses Re below 1000."),
    "analyze_member": ("TubularMember; V [m/s]; optional St; optional depth [m]; surface key.",
                       "VortexSheddingResult: D, V, St, f_s, Re, depth."),
    "analyze_with_profile": ("TubularMember; CurrentProfile; n_points; optional St; surface key.",
                             "One result per point at 0 to member length [m] along the member."),
    "dominant_shedding_frequency": ("List of results.", "Maximum f_s [Hz] (finding F5)."),
    "rms_shedding_frequency": ("List of results.", "√(mean f_s²) [Hz]."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a product or design.
INPUTS = {
    "outer_diameter_m": 0.5, "wall_thickness_m": 0.02, "length_m": 50.0,
    "youngs_modulus_mpa": 207000.0, "steel_density": 7850.0,
    "kinematic_viscosity_m2_s": 1.0e-6, "velocity_m_s": 1.0,
    "profile_surface_velocity_m_s": 1.0, "profile_gradient_1_s": -0.01, "profile_points": 6,
    "sweep_velocity_m_s": [0.0, 0.25, 0.5, 1.0, 1.5, 2.0],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026").replace("<", "\\u003c").replace(">", "\\u003e")


def row(result):
    return {"velocity_m_s": float(result.current_velocity), "strouhal": float(result.strouhal_number),
            "frequency_hz": float(result.shedding_frequency),
            "reynolds": float(result.reynolds_number),
            "depth_m": None if result.depth is None else float(result.depth)}


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.subsea.viv_analysis import VortexSheddingAnalyzer
    from digitalmodel.subsea.viv_analysis.models import (
        CurrentProfile, CurrentProfileType, FluidProperties, MaterialProperties, TubularMember)

    i = INPUTS
    member = TubularMember(
        name="synthetic", length=i["length_m"], outer_diameter=i["outer_diameter_m"],
        wall_thickness=i["wall_thickness_m"],
        material=MaterialProperties(youngs_modulus=i["youngs_modulus_mpa"], density=i["steel_density"]))
    analyzer = VortexSheddingAnalyzer(FluidProperties(kinematic_viscosity=i["kinematic_viscosity_m2_s"]))
    profile = CurrentProfile(CurrentProfileType.LINEAR, surface_velocity=i["profile_surface_velocity_m_s"],
                             velocity_gradient=i["profile_gradient_1_s"])
    along = analyzer.analyze_with_profile(member, profile, n_points=i["profile_points"])
    return {
        "inputs": i,
        "worked": {surface: row(analyzer.analyze_member(member, i["velocity_m_s"], surface_condition=surface))
                   for surface in ("smooth", "rough", "straked", "helical_strake")},
        "profile": [row(r) for r in along],
        "profile_dominant_hz": float(analyzer.dominant_shedding_frequency(along)),
        "profile_rms_hz": float(analyzer.rms_shedding_frequency(along)),
        "velocity_sweep": [row(analyzer.analyze_member(member, v)) for v in i["sweep_velocity_m_s"]],
    }


def inventory_rows():
    """Bind the inventory to the analyzer's public methods."""
    tree = ast.parse((ROOT / CORE).read_text(encoding="utf-8"))
    cls = next(n for n in tree.body if isinstance(n, ast.ClassDef) and n.name == "VortexSheddingAnalyzer")
    names = [n.name for n in cls.body if isinstance(n, ast.FunctionDef)
             and (not n.name.startswith("_") or n.name == "__init__")]
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from VortexSheddingAnalyzer")
    return "".join(
        f"<tr><td><code>{html.escape(n)}</code></td><td>{html.escape(INVENTORY[n][0])}</td>"
        f"<td>{html.escape(INVENTORY[n][1])} [S]</td></tr>" for n in names)


def render(data):
    """Render a self-contained report in the existing house typography."""
    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    i, w = data["inputs"], data["worked"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    surface_rows = "".join(
        f"<tr><td>{esc(k)}</td><td>{r['strouhal']:.2f}</td><td>{r['frequency_hz']:.4f}</td>"
        f"<td>{r['reynolds']:.4g}</td></tr>" for k, r in w.items())
    profile_rows = "".join(
        f"<tr><td>{r['depth_m']:.1f}</td><td>{r['velocity_m_s']:.3f}</td><td>{r['reynolds']:.4g}</td>"
        f"<td>{r['frequency_hz']:.4f}</td></tr>" for r in data["profile"])
    sweep_rows = "".join(
        f"<tr><td>{r['velocity_m_s']:.2f}</td><td>{r['reynolds']:.4g}</td><td>{r['strouhal']:.2f}</td>"
        f"<td>{r['frequency_hz']:.4f}</td></tr>" for r in data["velocity_sweep"])

    def xy(v, f):
        return 70 + 560 * v / 2.0, 170 - 140 * f / 0.8
    pts = [xy(r["velocity_m_s"], r["frequency_hz"]) for r in data["velocity_sweep"]]
    poly = " ".join(f"{x:.1f},{y:.1f}" for x, y in pts)
    dots = "".join(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4" fill="var(--brand)"/>' for x, y in pts)
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Shedding frequency against current velocity">'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<line x1="70" y1="30" x2="70" y2="170" stroke="currentColor"/>'
              f'<text x="60" y="190">0</text><text x="610" y="190">2.0 m/s</text>'
              f'<text x="10" y="35">0.8 Hz</text><text x="300" y="205">current velocity V</text></svg>')
    s = w["smooth"]
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>VIV analysis module report: vortex shedding core</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>VIV analysis module report: vortex shedding core</h1>
<p>Strouhal shedding frequency and Reynolds number of a tubular member in current; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For the synthetic member of outside diameter 0.5 m in a 1.0 m/s current, with a kinematic viscosity of 1.0 × 10⁻⁶ m²/s, the public API gives Re = {s['reynolds']:.4g} and, with the smooth Strouhal number {s['strouhal']:.2f}, a shedding frequency of {s['frequency_hz']:.4f} Hz [H, S]. Along a linear profile from 1.0 m/s at the top to 0.5 m/s at 50 m, the maximum frequency is {data['profile_dominant_hz']:.4f} Hz and the root-mean-square frequency {data['profile_rms_hz']:.5f} Hz. All values agree with the closed forms in section 5 to a relative tolerance of 1e-12 [T].</p>
<p>The code review found two defects, now fixed. <code>analyze_with_profile</code> had no surface-condition input, so the automatic Strouhal number along a profile was always the smooth value (0.20 for a rough member instead of 0.21). <code>shedding_frequency</code> accepted booleans, taking True as 1. Four further findings are recorded in section 8 without a change in method. The core computes the shedding frequency only; lock-in, response amplitude and fatigue are in other modules of the package and are not covered by this report.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds 20 Python files: vortex shedding, natural frequencies, tensioned-beam modes, screening, fatigue, measured-response tools and legacy wrappers [S]. This report covers the core sub-module <code>vortex_shedding.py</code> (class <code>VortexSheddingAnalyzer</code>), one worked example, the four surface keys, a current profile and a velocity sweep. The other sub-modules are listed as follow-up in the issue.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a catalogue member or a design case. The kinematic viscosity 1.0 × 10⁻⁶ m²/s is supplied explicitly; the module default 1.19 × 10⁻⁶ m²/s is not used (finding F4).</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Outside diameter D</td><td>{i['outer_diameter_m'] * 1000:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Wall thickness (enters no shedding value)</td><td>{i['wall_thickness_m'] * 1000:.3f}</td><td>mm</td><td>[H]</td></tr>
<tr><td>Member length</td><td>{i['length_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Kinematic viscosity ν</td><td>1.0e-6</td><td>m²/s</td><td>[H]</td></tr>
<tr><td>Current velocity V</td><td>{i['velocity_m_s']:.2f}</td><td>m/s</td><td>[H]</td></tr>
<tr><td>Linear profile: top velocity; gradient</td><td>{i['profile_surface_velocity_m_s']:.2f}; {i['profile_gradient_1_s']:.2f}</td><td>m/s; 1/s</td><td>[H]; {i['profile_points']} points from 0 to 50 m</td></tr>
<tr><td>Strouhal numbers smooth, rough, straked, helical strake</td><td>0.20, 0.21, 0.17, 0.16</td><td>-</td><td>[S] module table; no source cited (finding F4)</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>Strouhal relation f_s = St V / D and Reynolds number Re = V D / ν [S]. For Re ≥ 1000 the Strouhal number is the surface-key table value, independent of Re; below 1000 the automatic selection raises, and zero current gives f_s = 0 [S]. Along a profile the velocity is evaluated at n equally spaced points from 0 to the member length; the maximum and the root-mean-square of the frequencies are reported [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public methods of <code>VortexSheddingAnalyzer</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Re = 1.0 × 0.5 / 1.0e-6 = 5.0 × 10⁵. Smooth: f_s = 0.20 × 1.0 / 0.5 = 0.4000 Hz; rough 0.21 → 0.4200 Hz; straked 0.17 → 0.3400 Hz; helical strake 0.16 → 0.3200 Hz [H].</p>
<p>Profile: V(z) = 1.0 − 0.01 z at z = 0, 10, 20, 30, 40, 50 m gives V = 1.0, 0.9, 0.8, 0.7, 0.6, 0.5 m/s and, with St / D = 0.20 / 0.5 = 0.4 m⁻¹, f_s = 0.4 V = 0.40, 0.36, 0.32, 0.28, 0.24, 0.20 Hz. Maximum 0.4000 Hz. Σ V² = 3.55 m²/s², mean 0.591667, so f_rms = 0.4 × √0.591667 = 0.4 × 0.769199 = 0.30768 Hz [H].</p>
<table><thead><tr><th>Surface key</th><th>St [-]</th><th>f_s [Hz]</th><th>Re [-]</th></tr></thead><tbody>{surface_rows}</tbody></table>
<p class="caption">Table 4. Worked example from the public API, V = 1.0 m/s.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/subsea/viv_analysis/test_vortex_shedding_review_7850.py</code> asserts the two fixes. <code>tests/reporting/test_viv_analysis_module_report.py</code> repeats the closed forms on the committed <a href="results.json">results.json</a> and on a fresh API run, shows that a wrong value fails, rebuilds the report byte for byte and checks the manifest digests [T]. The comparator class is closed-form hand calculation; no measured or cross-solver comparison exists for this core.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>z [m]</th><th>V [m/s]</th><th>Re [-]</th><th>f_s [Hz]</th></tr></thead><tbody>{profile_rows}</tbody></table>
<p class="caption">Table 5. Linear profile along the member, smooth surface. Maximum {data['profile_dominant_hz']:.4f} Hz; root-mean-square {data['profile_rms_hz']:.5f} Hz.</p>
<table><thead><tr><th>V [m/s]</th><th>Re [-]</th><th>St [-]</th><th>f_s [Hz]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 6. Velocity sweep, smooth surface, D = 500.000 mm.</p>
<figure>{figure}<figcaption>Figure 1. Shedding frequency against current velocity from the public API; the line is f_s = 0.4 V [H, S].</figcaption></figure>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>analyze_with_profile</code> had no surface-condition input, so <code>analyze_member</code> always took the smooth Strouhal number: a rough member gave St 0.20 instead of 0.21 along a profile. A <code>surface_condition</code> argument, default smooth, is now passed through [S, T].</li>
<li><b>F2, fixed.</b> <code>shedding_frequency</code> accepted True as a diameter, velocity or Strouhal number and returned a frequency. Booleans now raise ValueError, as <code>strouhal_from_reynolds</code> already does for Re (#6233) [S, T].</li>
<li><b>F3, open.</b> The Strouhal number is constant for every Re ≥ 1000. The module's comment names subcritical flow as Re &lt; 2 × 10⁵ and supercritical flow as Re &gt; 3.5 × 10⁶, where St can vary; it names no regime between those bounds, and no regime change is represented. The worked example, Re = 1.0 × 0.5 / 1.0e-6 = 5 × 10⁵, lies between the two bounds, not in the module's supercritical range. Pasam et al. (2023) place the smooth-cylinder supercritical regime at Re ≳ 4 × 10⁵ and state that the transition Reynolds numbers depend on the turbulence intensity of the incoming flow and on surface roughness; roughness lowers the critical Reynolds number [P]. The regime at Re = 5 × 10⁵ is therefore assumed, not established: on that classification a smooth cylinder in low-turbulence flow lies just above the transition, and roughness or turbulence moves the transition. The example uses the module table value St = 0.20 for every regime; its agreement with measured data is not established.</li>
<li><b>F4, open.</b> The Strouhal table (0.20, 0.21, 0.17, 0.16) and the default kinematic viscosity 1.19 × 10⁻⁶ m²/s carry no cited source in the module [S]. Callers should supply cited values.</li>
<li><b>F5, open.</b> <code>dominant_shedding_frequency</code> is the maximum along the length, which is the frequency at the fastest point, not a mode-weighted or power-in frequency [S].</li>
<li><b>F6, recorded.</b> In <code>analyze_with_profile</code> the depth is the distance along the member from a top at the surface; an inclined member or a top below the surface is not represented. The docstring now says so [S].</li>
<li>NOT_EVALUATED: lock-in, cross-flow and in-line amplitude, natural frequencies, mode shapes, fatigue damage, strake efficiency and any code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 and F4 need cited data before results change: a Strouhal-against-Reynolds curve with its source and edition, and a cited seawater viscosity with its temperature and salinity. The other sub-modules (natural frequencies, tensioned-beam modes, screening, fatigue and the measured-response tools) should each be reported in a follow-up.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The two test files named in section 6.</li>
<li>[P] A. Pasam, D. Tudball Smith, J. D. Holmes, D. Burton and M. C. Thompson, "The influence of surface roughness on postcritical flow over circular cylinders revisited", <i>Journal of Fluid Mechanics</i> 975, A36 (2023), <a href="https://doi.org/10.1017/jfm.2023.846">doi:10.1017/jfm.2023.846</a>; regime bounds from its introduction.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# VIV analysis module report: vortex shedding core

The [module report](index.html) reviews `VortexSheddingAnalyzer` in
`src/digitalmodel/subsea/viv_analysis/vortex_shedding.py`, works one synthetic
member by hand (Strouhal frequency, Reynolds number, a linear current profile)
and sweeps current velocity. It records two fixed defects (profile surface
condition ignored; booleans accepted) and four open or recorded findings. It
computes the shedding frequency only, not lock-in, amplitude or fatigue.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_viv_analysis_module_report.py --output-dir docs/reports/modules/viv_analysis
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
Use an empty destination or an intact previous build. The builder checks
the previous manifest against all four artifacts and the source digests in
the page before writing. Save any edits separately before rebuilding.
`tests/reporting/test_viv_analysis_module_report.py` checks the hand
calculation against `results.json`, a byte-identical rebuild and the manifest.
"""


def _check_outputs(directory, names):
    """Accept an unused target set or a complete, unedited VIV report.

    directory is a Path and names are the four artifact filenames. Reconstruct
    the previous manifest from those files so a source update can still rebuild.
    """
    manifest = directory / "manifest.json"
    targets = [directory / name for name in names] + [manifest]
    for path in targets:
        if path.is_symlink() or (path.exists() and (not path.is_file() or path.stat().st_nlink > 1)):
            raise ValueError(f"Unsafe report target: {path.name}")
    if not any(path.exists() for path in targets):
        return
    if not all(path.is_file() for path in targets):
        raise ValueError("Incomplete VIV report or missing manifest")
    page = (directory / "index.html").read_text(encoding="utf-8")
    sources = dict(re.findall(
        r"<li><code>([^<]+)</code>; SHA-256: <code>([0-9a-f]{64})</code></li>", page))
    if sources.keys() != set(SOURCES):
        raise ValueError("Unexpected VIV report sources in manifest or page")
    expected = {
        **MANIFEST_HEADER,
        "sources": sources,
        "artifacts": {name: hashlib.sha256((directory / name).read_bytes()).hexdigest()
                      for name in names},
    }
    if manifest.read_bytes() != json_text(expected).encode("utf-8"):
        raise ValueError("Edited VIV report artifact or manifest")


def build(output_dir):
    """Write deterministic artifacts and bind their bytes in a manifest."""
    if not str(output_dir).strip():
        raise ValueError("Empty output directory")
    data = calculate()
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    outputs = {"index.html": render(data), "results.json": json_text(data),
               "changes.json": json_text(CHANGES), "README.md": README}
    _check_outputs(output_dir, outputs.keys())
    for name, text in outputs.items():
        (output_dir / name).write_text(text, encoding="utf-8", newline="\n")
    manifest = {
        **MANIFEST_HEADER,
        "sources": {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", required=True)
    try:
        build(parser.parse_args().output_dir)
    except ValueError as exc:
        parser.error(str(exc))


if __name__ == "__main__":
    main()
