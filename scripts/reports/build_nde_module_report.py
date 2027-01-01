# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the NDE module report (#7997)."""

import argparse
import ast
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/nde"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report: code review, a synthetic pulse travel time "
        "worked by hand and a sampling-interval sweep. pulse_peak_time now "
        "raises ValueError for an integer beyond the float range (it raised "
        "OverflowError, outside its documented contract) and TypeError for "
        "booleans and non-real samples ([False, True] had returned 1.0 s)."
    ),
}, {
    "revision": "B", "date": "2026-12-27",
    "change": (
        "Reject duration ticks and mappings as pulse samples. The loader counts "
        "backend windows, which can overlap in time."
    ),
}, {
    "revision": "C", "date": "2027-01-01",
    "change": (
        "Limit the half-interval timing bound to the sampled Gaussian fixture."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "pulse_timing.py", "docs/agent-pack.md",
        "well_acoustic/__init__.py", "well_acoustic/acoustic_scattering_loader.py",
    )
] + [
    "scripts/reports/build_nde_module_report.py",
    "tests/reporting/test_nde_module_report.py",
    "tests/nde/test_pulse_timing.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "pulse_peak_time": (
        "Receiver timestamps [s] relative to a caller emission reference; signed, baseline-corrected pressure in any consistent unit.",
        "Timestamp [s] of the unique largest absolute sample; sample resolution only.",
    ),
    "AcousticScatteringLoader": (
        "Variant: basic, maze or inclusions; n_steps, an item count.",
        "dataset_kwargs(split) for the_well WellDataset; stream_sample(n_steps) returns unmodified backend items with variant, dataset name, count and attribution.",
    ),
    "WELL_AVAILABLE": ("-", "True when the optional the_well package imports; False on ImportError."),
    "THE_WELL_ATTRIBUTION": ("-", "CC BY 4.0 attribution string of The Well dataset, kept in every sample."),
}
# [H] synthetic inputs, chosen for clean hand arithmetic; not a material, probe or flaw.
INPUTS = {
    "distance_m": 6.0, "speed_m_s": 2.0, "emission_s": 1.0,
    "worked_times_s": [1.0, 1.5, 3.0, 4.0, 5.5],
    "pulse_width_s": 0.5,
    "sweep_distance_m": 6.06, "sweep_emission_s": 0.5, "sweep_width_s": 0.2,
    "sweep_dt_s": [0.5, 0.25, 0.1, 0.05, 0.01],
    "sweep_end_s": 6.0,
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def gaussian(t, centre, width):
    return math.exp(-(((t - centre) / width) ** 2))


def calculate():
    """Call the public API on the synthetic inputs."""
    from digitalmodel.nde.pulse_timing import pulse_peak_time
    from digitalmodel.nde.well_acoustic import AcousticScatteringLoader, THE_WELL_ATTRIBUTION

    i = INPUTS
    arrival = i["emission_s"] + i["distance_m"] / i["speed_m_s"]
    times = i["worked_times_s"]
    pressures = [-gaussian(t, arrival, i["pulse_width_s"]) for t in times]
    worked = {
        "arrival_s": arrival, "times_s": times, "pressure": pressures,
        "peak_time_s": pulse_peak_time(times, pressures),
    }
    sweep_arrival = i["sweep_emission_s"] + i["sweep_distance_m"] / i["speed_m_s"]
    sweep = []
    for dt in i["sweep_dt_s"]:
        n = round(i["sweep_end_s"] / dt)
        grid = [k * dt for k in range(n + 1)]
        trace = [gaussian(t, sweep_arrival, i["sweep_width_s"]) for t in grid]
        peak = pulse_peak_time(grid, trace)
        sweep.append({"dt_s": dt, "samples": len(grid), "peak_time_s": peak,
                      "error_s": peak - sweep_arrival})
    loaders = {v: AcousticScatteringLoader(variant=v).dataset_kwargs()
               for v in ("basic", "maze", "inclusions")}
    return {"inputs": i, "worked": worked, "sweep_arrival_s": sweep_arrival,
            "sampling_sweep": sweep, "loader_kwargs": loaders,
            "attribution": THE_WELL_ATTRIBUTION}


def public_names():
    """Public names: top-level functions of pulse_timing and well_acoustic __all__."""
    timing = ast.parse((ROOT / PACKAGE / "pulse_timing.py").read_text(encoding="utf-8"))
    names = [n.name for n in timing.body
             if isinstance(n, ast.FunctionDef) and not n.name.startswith("_")]
    acoustic = ast.parse((ROOT / PACKAGE / "well_acoustic/__init__.py").read_text(encoding="utf-8"))
    for node in acoustic.body:
        if isinstance(node, ast.Assign) and any(
                isinstance(t, ast.Name) and t.id == "__all__" for t in node.targets):
            names += [e.value for e in node.value.elts]
    return names


def inventory_rows():
    """Bind the inventory to the package's declared public names."""
    names = public_names()
    if set(names) != set(INVENTORY):
        raise ValueError("Public API inventory has drifted from the package")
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
    trace_rows = "".join(
        f"<tr><td>{t:.3f}</td><td>{t - w['arrival_s']:+.3f}</td><td>{p:.6f}</td></tr>"
        for t, p in zip(w["times_s"], w["pressure"]))
    sweep_rows = "".join(
        f"<tr><td>{r['dt_s']:.3f}</td><td>{r['samples']}</td><td>{r['peak_time_s']:.3f}</td>"
        f"<td>{r['error_s'] * 1e3:+.1f}</td><td>{r['dt_s'] / 2 * 1e3:.1f}</td></tr>"
        for r in data["sampling_sweep"])
    loader_rows = "".join(
        f"<tr><td>{esc(v)}</td><td><code>{esc(k['well_dataset_name'])}</code></td>"
        f"<td><code>{esc(k['well_base_path'])}</code></td><td>{esc(k['well_split_name'])}</td></tr>"
        for v, k in data["loader_kwargs"].items())

    # Figure: |error| against dt with the dt/2 bound, log-log.
    def xy(dt, err):
        x = 70 + 520 * (math.log10(dt) - math.log10(0.01)) / (math.log10(0.5) - math.log10(0.01))
        y = 170 - 140 * (math.log10(err) - math.log10(1e-3)) / (math.log10(0.5) - math.log10(1e-3))
        return x, y
    pts = [(r["dt_s"], max(abs(r["error_s"]), 1e-3)) for r in data["sampling_sweep"]]
    bound = " ".join(f"{xy(dt, dt / 2)[0]:.1f},{xy(dt, dt / 2)[1]:.1f}" for dt in i["sweep_dt_s"])
    dots = "".join(f'<circle cx="{xy(dt, e)[0]:.1f}" cy="{xy(dt, e)[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for dt, e in pts)
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Peak time error against sampling interval">'
              f'<polyline points="{bound}" fill="none" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="600" y="{xy(0.5, 0.25)[1] + 4:.1f}">dt/2</text>{dots}'
              f'<line x1="70" y1="170" x2="590" y2="170" stroke="currentColor"/>'
              f'<text x="50" y="195">dt = 0.01 s</text><text x="540" y="195">dt = 0.5 s</text>'
              f'<text x="260" y="205">log scales; an error of 0 is drawn at 1 ms</text></svg>')
    zero_rows = sum(1 for r in data["sampling_sweep"] if abs(r["error_s"]) < 1e-12)
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>NDE module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>NDE module report</h1>
<p>Sampled pulse peak timing and the optional acoustic-scattering dataset loader; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>For a synthetic pulse emitted at {i['emission_s']:.3f} s that travels {i['distance_m']:.3f} m at {i['speed_m_s']:.3f} m/s, the constant-speed relation gives an arrival of {w['arrival_s']:.3f} s [O]. On five irregular samples with a negative-polarity pulse, <code>pulse_peak_time</code> returns {w['peak_time_s']:.3f} s, equal to the hand value [H, S]. In the Gaussian sampling sweep, the returned time is the sample nearest the true peak: its error stays within half the sampling interval, from {abs(data['sampling_sweep'][0]['error_s']) * 1e3:.1f} ms at 0.500 s spacing to {abs(data['sampling_sweep'][-1]['error_s']) * 1e3:.1f} ms at 0.010 s spacing [H, S].</p>
<p>The code review found two input defects in <code>pulse_peak_time</code>, now fixed. An integer beyond the float range raised OverflowError instead of the documented ValueError, and booleans were accepted as samples (<code>[False, True]</code> as pressure returned 1.0 s). The dataset loader was not run against The Well: the optional <code>the_well</code> package is not installed here or in CI, so real streaming is NOT_EVALUATED. No ultrasonic inspection, flaw sizing or acceptance criterion is computed by this package.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>{PACKAGE}</code> holds a sampled peak-timing function for an isolated receiver pulse and a loader that streams windows of The Well acoustic-scattering datasets (CC BY 4.0, Polymathic AI) [S]. This report covers the public names in Table 3, one worked travel-time example, a sampling-interval sweep and the loader's dataset keywords. The <a href="../../../../src/digitalmodel/nde/docs/agent-pack.md">NDE knowledge pack</a> records the interface locators and the source pages [P].</p>
<h2 id="s3">3. Input basis</h2>
<p>All inputs are synthetic and chosen for clean hand arithmetic [H]. They are not a material wave speed, a probe, a component or a flaw. The pulse shape exp(−((t − t<sub>a</sub>)/w)²) is a fixture choice with a single, symmetric maximum at t<sub>a</sub>.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Path length d (worked example)</td><td>{i['distance_m']:.3f}</td><td>m</td><td>[H]</td></tr>
<tr><td>Wave speed c</td><td>{i['speed_m_s']:.3f}</td><td>m/s</td><td>[H]; not a material constant</td></tr>
<tr><td>Emission time (worked example)</td><td>{i['emission_s']:.3f}</td><td>s</td><td>[H]</td></tr>
<tr><td>Sample times (worked example)</td><td>{", ".join(f"{t:.3f}" for t in i['worked_times_s'])}</td><td>s</td><td>[H]; irregular on purpose</td></tr>
<tr><td>Pulse width w (worked example; sweep)</td><td>{i['pulse_width_s']:.3f}; {i['sweep_width_s']:.3f}</td><td>s</td><td>[H]</td></tr>
<tr><td>Path length and emission time (sweep)</td><td>{i['sweep_distance_m']:.3f}; {i['sweep_emission_s']:.3f}</td><td>m; s</td><td>[H]</td></tr>
<tr><td>Sampling intervals (sweep), from 0 s to {i['sweep_end_s']:.3f} s</td><td>{", ".join(f"{t:.3f}" for t in i['sweep_dt_s'])}</td><td>s</td><td>[H]</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>For a nondispersive pulse that leaves the source at t<sub>e</sub> and travels a path d at constant speed c, the arrival is t<sub>a</sub> = t<sub>e</sub> + d / c (OpenStax, College Physics 2e, 2022, section 2.3, equation 2.5) [O]. <code>pulse_peak_time</code> returns the timestamp of the unique largest |p| among the samples; it does not interpolate between samples. For the Gaussian fixture, |p| decreases strictly with distance from the peak. The bracketing samples therefore give a timing error of at most half their spacing [H]. Symmetry alone gives no such bound for pulses with side lobes.</p>
<p><code>AcousticScatteringLoader.dataset_kwargs</code> maps a variant to a dataset name and returns the keywords of the_well 1.2.0 <code>WellDataset</code>; <code>stream_sample</code> collects backend items until the requested count or the end of the split [S, P]. The default windows each contain one input and one output timestep. No window is converted to a receiver trace.</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names: the top-level functions of <code>pulse_timing</code> and <code>well_acoustic.__all__</code>.</p>
<h2 id="s5">5. Worked example</h2>
<p>Arrival: t<sub>a</sub> = {i['emission_s']:.3f} + {i['distance_m']:.3f} / {i['speed_m_s']:.3f} = {w['arrival_s']:.3f} s. The samples sit at {", ".join(f"{t - w['arrival_s']:+.3f}" for t in w['times_s'])} s from t<sub>a</sub>; the sample at t = {w['arrival_s']:.3f} s has |p| = exp(0) = 1, and every other sample has |p| = exp(−(Δt / 0.5)²) &lt; 1. The function therefore returns {w['peak_time_s']:.3f} s; the negative polarity does not change it because the absolute value is taken [H, S].</p>
<table><thead><tr><th>t [s]</th><th>t − t<sub>a</sub> [s]</th><th>p [-]</th></tr></thead><tbody>{trace_rows}</tbody></table>
<p class="caption">Table 4. Worked-example trace; pressure in arbitrary consistent units.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_nde_module_report.py</code> recomputes the arrival from d / c, recomputes the nearest grid sample for every sweep row by an independent search, asserts both against the committed <a href="results.json">results.json</a> and a fresh API call, and rebuilds the report byte for byte with the manifest digests [T]. <code>tests/nde/test_pulse_timing.py</code> checks travel-time cases and the input refusals of findings F1 and F2 [T]. The comparator class is a closed-form hand calculation on synthetic traces; no measured ultrasonic data or cross-solver comparison exists for this module.</p>
<h2 id="s7">7. Results</h2>
<p>Sweep arrival: t<sub>a</sub> = {i['sweep_emission_s']:.3f} + {i['sweep_distance_m']:.3f} / {i['speed_m_s']:.3f} = {data['sweep_arrival_s']:.3f} s [H].</p>
<table><thead><tr><th>dt [s]</th><th>Samples</th><th>Returned peak [s]</th><th>Error [ms]</th><th>Bound dt/2 [ms]</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 5. Sampling-interval sweep; error is returned peak minus t<sub>a</sub>. {zero_rows} of {len(data['sampling_sweep'])} rows fall on t<sub>a</sub> to within floating-point rounding.</p>
<figure>{figure}<figcaption>Figure 1. |Returned peak − t<sub>a</sub>| against sampling interval from the public API, with the bound dt/2 dashed [H, S].</figcaption></figure>
<table><thead><tr><th>Variant</th><th>Dataset name</th><th>Base path</th><th>Split</th></tr></thead><tbody>{loader_rows}</tbody></table>
<p class="caption">Table 6. Loader keywords for each variant from <code>dataset_kwargs()</code>; no dataset was opened.</p>
<p>Displayed values are rounded; <a href="results.json">results.json</a> keeps unrounded API outputs.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>pulse_peak_time</code> checked finiteness with <code>math.isfinite</code>, which raises OverflowError for an integer beyond the float range (for example 10<sup>400</sup>); the documented contract is ValueError. Samples are now converted to float first and an overflow raises ValueError [S, T].</li>
<li><b>F2, fixed.</b> Booleans passed as samples: <code>pulse_peak_time([0.0, 1.0], [False, True])</code> returned 1.0 s. Booleans and non-real values now raise TypeError; numpy real scalars and arrays still work [S, T].</li>
<li><b>F3, open.</b> The package docstring says the loaders are "used in subsea NDE validation", but <code>stream_sample</code> returns unmodified backend items and nothing turns a frame into a receiver trace for <code>pulse_peak_time</code>. Real streaming against the_well is NOT_EVALUATED: the package is not installed in CI and its tests skip [S].</li>
<li><b>F4, open.</b> <code>dataset_kwargs(split)</code> passes any split string through without a check; a misspelt split fails only inside the backend [S].</li>
<li><b>F5, limit.</b> The returned time has sample resolution only (Table 5). It is a sampled peak, not a first-arrival pick; noise, echoes, dispersion and overlapping pulses are not handled, and the caller must isolate and baseline-correct the pulse [S].</li>
<li>NOT_EVALUATED: material wave speeds, probe and coupling effects, thickness gauging, flaw detection, sizing or probability of detection, and any inspection code acceptance check.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>F3 needs a decision on the intended use of the loader: a receiver extraction from The Well frames, with units, would let the dataset feed <code>pulse_peak_time</code>; without it the loader is a data wrapper only. F4 is recommended to check the split against the backend's published split names. Sub-sample peak interpolation, if needed, should be a separate function with its own error bound so that the present sample-resolution contract stays unchanged.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[H] Synthetic inputs and the derivations in sections 4, 5 and 7.</li>
<li>[O] <a href="https://openstax.org/books/college-physics-2e/pages/2-3-time-velocity-and-speed">OpenStax, College Physics 2e (2022), section 2.3, equation 2.5</a>.</li>
<li>[P] <a href="../../../../src/digitalmodel/nde/docs/agent-pack.md">NDE knowledge pack</a>, sections 2 and 3, with The Well source pages and access dates.</li>
<li>[S] Module source; digests below. Dataset attribution: {esc(data['attribution'])}.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">unrounded results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# NDE module report

The [module report](index.html) reviews `src/digitalmodel/nde`, works one
synthetic pulse travel time by hand, sweeps the sampling interval to show the
sample-resolution error of `pulse_peak_time`, and lists the dataset keywords
of the acoustic-scattering loader. It records two fixed input defects
(integer overflow; booleans accepted) and two open findings. It computes no
inspection result or acceptance check.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_nde_module_report.py --output-dir docs/reports/modules/nde
```

The builder uses the standard library and the public package only; it does
not need the optional `the_well` package. It writes `index.html`,
`results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_nde_module_report.py` checks the hand calculation
against `results.json`, a byte-identical rebuild and the manifest.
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
