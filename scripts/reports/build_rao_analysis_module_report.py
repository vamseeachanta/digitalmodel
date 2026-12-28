# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hydrodynamics RAO-analysis module report (#7863)."""

import argparse
import ast
import copy
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/hydrodynamics/rao_analysis"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: public API inventory and the five vessel-type RAO "
        "checks worked by hand on a synthetic long-wave row (T 40 s, heading 45 deg, "
        "deep water), with a short-period row screened out and a 20 % heave error "
        "judged implausible. check_phases now refuses a boolean "
        "minimum_heading_factor (F1: True was read as 1)."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "Both displacement plots stay in the result folder even when the stem "
        "starts with a separator (#711). The plots omit infinite-period endpoints "
        "and reuse colours across headings. The workflow rejects duplicate plot "
        "names before writing. Corrected "
        "the short-wave wavelength rounding without changing the screen."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in ("__init__.py", "rao_analysis.py", "rao_checks.py")
] + [
    "src/digitalmodel/hydrodynamics/diffraction/long_wave_limits.py",
    "scripts/reports/build_rao_analysis_module_report.py",
    "tests/reporting/test_rao_analysis_module_report.py",
    "tests/hydrodynamics/rao_analysis/test_rao_review_7863.py",
    "tests/hydrodynamics/rao_analysis/test_rao_read_across_711.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "RAOAnalysis": (
        "An OrcaFlex vessel type (VesselTypes entry) and caller limits: body length [m], "
        "relative amplitude tolerance [-], phase tolerance [deg], water depth [m].",
        "check_units, check_definitions, check_locations, check_amplitudes and check_phases "
        "results (verdict not_implausible, implausible or not_applicable); plotting and "
        "sea-state RAO filtering helpers driven by a configuration.",
    ),
}
G = 9.80665  # standard gravity, as long_wave_limits uses [G]
HEADER = (
    "RAOPeriodOrFrequency, RAOSurgeAmp, RAOSurgePhase, RAOSwayAmp, RAOSwayPhase, "
    "RAOHeaveAmp, RAOHeavePhase, RAORollAmp, RAORollPhase, RAOPitchAmp, RAOPitchPhase, "
    "RAOYawAmp, RAOYawPhase"
)
# [H] synthetic inputs: one heading, a long and a short period, deep water.
INPUTS = {"heading_deg": 45.0, "long_period_s": 40.0, "short_period_s": 10.0,
          "body_length_m": 50.0, "tolerance": 0.05, "phase_tolerance_deg": 10.0,
          "heave_error_factor": 1.2}


def hand_row(period_s, heading_deg):
    """Long-wave OrcaFlex row (degrees, lags) written from the closed forms."""
    k = (2 * math.pi / period_s) ** 2 / G
    c, s = math.cos(math.radians(heading_deg)), math.sin(math.radians(heading_deg))
    return [period_s, abs(c), 90.0, abs(s), 90.0, 1.0, 0.0,
            math.degrees(k * abs(s)), 90.0, math.degrees(k * abs(c)), 270.0, 0.0, 0.0]


def vessel(rows):
    return {
        "Name": "Synthetic vessel", "RAOResponseUnits": "degrees", "RAOWaveUnit": "amplitude",
        "WavesReferredToBy": "period (s)", "RAOPhaseConvention": "lags",
        "RAOPhaseUnitsConvention": "degrees", "RAOPhaseRelativeToConvention": "crest",
        "SurgePositive": "forward", "SwayPositive": "port", "HeavePositive": "up",
        "RollPositiveStarboard": "down", "PitchPositiveBow": "down", "YawPositiveBow": "port",
        "Draughts": [{"Name": "Draught1", "DisplacementRAOs": {
            "RAOOrigin": [0, 0, 0], "PhaseOrigin": [0, 0, 0],
            "RAOs": [{"RAODirection": INPUTS["heading_deg"], HEADER: rows}]}}],
    }


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def calculate():
    """Call the public API on the synthetic vessel type."""
    from digitalmodel.hydrodynamics.rao_analysis import RAOAnalysis

    i, api = INPUTS, RAOAnalysis()
    rows = [hand_row(i["long_period_s"], i["heading_deg"]),
            hand_row(i["short_period_s"], i["heading_deg"])]
    good = vessel(rows)
    bad = copy.deepcopy(good)
    bad["Draughts"][0]["DisplacementRAOs"]["RAOs"][0][HEADER][0][5] *= i["heave_error_factor"]
    limits = {"body_length_m": i["body_length_m"], "tolerance": i["tolerance"]}
    plimits = {"body_length_m": i["body_length_m"], "phase_tolerance_deg": i["phase_tolerance_deg"]}
    keep = ("verdict", "compared", "implausible", "long_wave_periods")
    amps = api.check_amplitudes(good, **limits)
    phases = api.check_phases(good, **plimits)
    bad_amps = api.check_amplitudes(bad, **limits)
    return {
        "inputs": i,
        "rows": rows,
        "conventions_read": len(api.check_units(good)),
        "locations": api.check_locations(good),
        "amplitudes": {k: amps[k] for k in keep},
        "amplitude_results": [{k: r[k] for k in ("dof", "observed", "expected", "unit", "verdict")}
                              for r in amps["results"]],
        "phases": {k: phases[k] for k in keep},
        "phase_results": [{k: r[k] for k in ("dof", "observed_lag_deg", "expected_lag_deg",
                                             "error_deg", "verdict")} for r in phases["results"]],
        "heave_error": {k: bad_amps[k] for k in keep},
        "heave_error_failures": [r["dof"] for r in bad_amps["failures"]],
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
    i, a, p, h = data["inputs"], data["amplitudes"], data["phases"], data["heave_error"]
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(s)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / s).read_bytes()).hexdigest()}</code></li>"
        for s in SOURCES)
    amp_rows = "".join(
        f"<tr><td>{esc(r['dof'])}</td><td>{r['observed']:.6e}</td><td>{r['expected']:.6e}</td>"
        f"<td>{esc(r['unit'])}</td><td>{esc(r['verdict'])}</td></tr>" for r in data["amplitude_results"])
    phase_rows = "".join(
        f"<tr><td>{esc(r['dof'])}</td><td>{r['observed_lag_deg']:.3f}</td><td>{r['expected_lag_deg']:.3f}</td>"
        f"<td>{r['error_deg']:.3f}</td><td>{esc(r['verdict'])}</td></tr>" for r in data["phase_results"])
    summary_rows = "".join(
        f"<tr><td>{label}</td><td>{esc(s['verdict'])}</td><td>{s['compared']}</td>"
        f"<td>{s['implausible']}</td><td>{s['long_wave_periods']}</td></tr>"
        for label, s in (("Amplitudes", a), ("Phases", p), ("Amplitudes, heave x 1.2", h)))
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>RAO analysis module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>RAO analysis module report</h1>
<p>Plausibility checks of OrcaFlex vessel-type displacement RAOs against the long-wave limits; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>A synthetic RAO row written from the long-wave closed forms at a 40 s period and a 45 deg heading in deep water is judged <code>{esc(a['verdict'])}</code> on {a['compared']} amplitudes and <code>{esc(p['verdict'])}</code> on {p['compared']} phases, with a 5 % amplitude and a 10 deg phase tolerance [H, S]. The 10 s row is screened out: its wavelength, 156.1 m, is below 10 body lengths of 50 m. Raising the 40 s heave amplitude by 20 % gives <code>{esc(h['verdict'])}</code> on {h['implausible']} motion ({', '.join(data['heave_error_failures'])}) [H, S, T].</p>
<p>The code review found one input defect, now fixed: <code>check_phases</code> read <code>minimum_heading_factor=True</code> as 1 (F1). Three findings stay open (section 8). A <code>not_implausible</code> verdict is a long-wave consistency screen; it does not validate the RAOs at wave periods near resonance, which no check here covers.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> exports <code>RAOAnalysis</code>. Its five check methods call <code>rao_checks.py</code>, which reads one OrcaFlex vessel type and compares its long-wave rows with <code>hydrodynamics.diffraction.long_wave_limits</code> [S]. The plotting and sea-state filtering methods need configuration files and data files; they are inventoried, not worked. This report covers the five checks on one synthetic vessel type.</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic [H]; they are not a vessel or a diffraction result. Gravity is standard gravity, 9.80665 m/s², as in <code>long_wave_limits</code> [G, S].</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Heading (wave travel from +x)</td><td>{i['heading_deg']:.1f}</td><td>deg</td><td>[H]</td></tr>
<tr><td>Long and short period</td><td>{i['long_period_s']:.1f}; {i['short_period_s']:.1f}</td><td>s</td><td>[H]</td></tr>
<tr><td>Body length</td><td>{i['body_length_m']:.1f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Wavelength screen</td><td>10</td><td>body lengths</td><td>[S] module default of <code>minimum_wavelength_ratio</code></td></tr>
<tr><td>Amplitude tolerance; phase tolerance</td><td>{i['tolerance']:.2f}; {i['phase_tolerance_deg']:.1f}</td><td>-; deg</td><td>[H] caller limits; no default exists</td></tr>
<tr><td>Water depth</td><td>infinite</td><td>m</td><td>[S] default</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>In waves much longer than the body a free-floating body follows the surface: per metre of wave amplitude, heave 1, surge |cos β|, sway |sin β|, roll k |sin β| and pitch k |cos β| rad/m, with k = ω² / g in deep water [S]. For η = a cos(ωt) at the phase origin the lags after the crest are heave 0 deg, surge and sway 90 deg for a positive heading component, roll as sway, and pitch 270 deg for cos β &gt; 0 [S]. Amplitudes are judged with a relative tolerance; phases with an absolute tolerance on the wrapped error. Phases are compared only where the heading component is at least 0.5 [S].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>T = 40 s: ω = 2π / 40 = 0.157080 rad/s; k = ω² / g = 0.0246740 / 9.80665 = 2.516049e-3 rad/m; wavelength 2π / k = 2497.243 m, above 500 m, so the row is compared. Surge and sway: cos 45° = sin 45° = 0.707107 m/m. Heave: 1 m/m. Roll and pitch: k × 0.707107 = 1.779115e-3 rad/m, entered as 0.101936 deg/m. Lags: surge, sway and roll 90 deg; heave 0 deg; pitch 270 deg [H].</p>
<p>T = 10 s: k = 4.025678e-2 rad/m; wavelength 156.078 m, below 500 m, so the row is not compared [H]. Heave × 1.2 at 40 s: observed 1.2 against 1.0 is a 20 % difference, above the 5 % tolerance [H].</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_rao_analysis_module_report.py</code> checks the committed <a href="results.json">results.json</a> and a fresh API call against the numbers of section 5, shows that a 0.1 % error fails that check, rebuilds the report byte for byte and checks the manifest digests. <code>tests/hydrodynamics/rao_analysis/test_rao_review_7863.py</code> holds the F1 counterexample. <code>tests/hydrodynamics/rao_analysis/test_rao_read_across_711.py</code> checks plot destinations and heave amplitudes and phases on synthetic inputs [T]. The comparator class is the closed-form long-wave limit; no diffraction-solver comparison is made here.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Check</th><th>Verdict</th><th>Compared</th><th>Implausible</th><th>Long-wave periods</th></tr></thead><tbody>{summary_rows}</tbody></table>
<p class="caption">Table 4. Check summaries from the public API.</p>
<table><thead><tr><th>Motion</th><th>Observed</th><th>Expected</th><th>Unit</th><th>Verdict</th></tr></thead><tbody>{amp_rows}</tbody></table>
<p class="caption">Table 5. Amplitudes at 40 s; rotations are converted from deg/m to rad/m by the module.</p>
<table><thead><tr><th>Motion</th><th>Observed lag [deg]</th><th>Expected lag [deg]</th><th>Error [deg]</th><th>Verdict</th></tr></thead><tbody>{phase_rows}</tbody></table>
<p class="caption">Table 6. Phases at 40 s.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>check_phases</code> accepted <code>minimum_heading_factor=True</code> as 1; the other limits already refused booleans. A boolean is now refused [S, T].</li>
<li><b>F2, open.</b> Yaw is not compared; <code>long_wave_limits</code> gives only an approximate slender-body comparator for it [S].</li>
<li><b>F3, open.</b> The plot tests check heave values and output locations. This report does not check the sea-state filtering outputs [S, T].</li>
<li><b>F4, open.</b> The check covers the long-wave tail only. Resonant roll and pitch, short-wave decay and any heading between table rows are NOT_EVALUATED.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>A comparison against a published diffraction result at intermediate periods would be the next evidence class; it should use a free published case with locators.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the arithmetic in section 5.</li>
<li>[G] <a href="https://physics.nist.gov/cuu/Constants/Table/allascii.txt">NIST, standard acceleration of gravity</a>, g = 9.80665 m/s² (exact).</li>
<li>[S] Module source, including <code>long_wave_limits.py</code>; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h2>Continual improvement</h2>
<p>Extend the synthetic workflow checks to cover the values in filtered sea-state exports.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# RAO analysis module report

The [module report](index.html) reviews `src/digitalmodel/hydrodynamics/rao_analysis`
and works its five vessel-type RAO checks by hand on one synthetic long-wave
row (40 s, 45 deg heading, deep water). It records one fixed input defect
(a boolean heading factor) and three open findings. The checks are a
long-wave consistency screen, not a validation of the RAOs.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_rao_analysis_module_report.py --output-dir docs/reports/modules/rao_analysis
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_rao_analysis_module_report.py` checks the hand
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
        "sources": {s: hashlib.sha256((ROOT / s).read_bytes()).hexdigest() for s in SOURCES},
        "artifacts": {n: hashlib.sha256((output_dir / n).read_bytes()).hexdigest() for n in outputs},
    }
    (output_dir / "manifest.json").write_text(json_text(manifest), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    build(parser.parse_args().output_dir)


if __name__ == "__main__":
    main()
