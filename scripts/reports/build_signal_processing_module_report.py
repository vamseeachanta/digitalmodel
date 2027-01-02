# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the signal-processing core module report (#7847)."""

import argparse
import ast
from copy import deepcopy
import hashlib
import html
import json
import math
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
PACKAGE = "src/digitalmodel/signal_processing/signal_analysis/core"
CHANGES = [{
    "revision": "A", "date": "2026-12-25",
    "change": (
        "Initial module report for the signal_analysis core: code review, "
        "MathWorks rainflow worked example, a three-tone FFT worked by "
        "hand and an off-bin leakage sweep. An explicit sampling rate of 0 "
        "is now refused; it had been read as 'not given' and replaced by the "
        "constructor rate, which put the spectrum on a wrong frequency axis. "
        "An unknown detrend string is now refused; it had meant no detrend."
    ),
}, {
    "revision": "B", "date": "2026-12-25",
    "change": (
        "The sampling rate of every method is now checked with "
        "digitalmodel.common.validate.positive. A zero, negative or "
        "non-finite rate still raises ValueError; a bool, NumPy bool, "
        "masked, complex, text, datetime or timedelta rate (np.timedelta64 "
        "included) now raises TypeError. True had been read as 1 Hz, main's "
        "fft path had taken '4' as 4 Hz, and an np.timedelta64 rate had "
        "raised ValueError. A rate of 10**400 had raised OverflowError and "
        "now raises ValueError; a Decimal rate had raised TypeError on "
        "welch, periodogram and window_averaged_fft and now works "
        "(#6002 follow-up)."
    ),
}, {
    "revision": "C", "date": "2026-12-26",
    "change": "Round both linearly detrended amplitudes to 14 decimal places for reproducible builds (#6324).",
}, {
    "revision": "D", "date": "2026-12-26",
    "change": "Describe grouped cycles, phase availability and the frequency limits of the FFT examples.",
}, {
    "revision": "E", "date": "2026-12-30",
    "change": (
        "Credit the MathWorks rainflow example and correct the method-name guidance. "
        "Check reversal pairs, range totals, FFT frequencies and off-bin peaks in the report."
    ),
}]
SOURCES = [
    f"{PACKAGE}/{name}" for name in (
        "__init__.py", "rainflow.py", "spectral.py", "timeseries.py",
    )
] + [
    "src/digitalmodel/common/validate.py",
    "src/digitalmodel/signal_processing/signal_analysis/cli.py",
    "src/digitalmodel/structural/rainflow_cycles.py",
    "src/digitalmodel/fatigue/counting_contract.py",
    "scripts/reports/build_signal_processing_module_report.py",
    "tests/reporting/test_signal_processing_module_report.py",
    "tests/signal_processing/signal_analysis/test_spectral_input_refusals_7847.py",
    "tests/signal_processing/signal_analysis/core/test_fft_nyquist_bin.py",
    "docs/api/_assets/brand.css",
    "docs/api/cfd/turbulent-flat-plate-verification.html",
]
INVENTORY = {
    "RainflowCounter": (
        "Signal [any unit]; nonblank method name; bin count.",
        "Cycle table grouped by equal range and mean (signal units) by default. "
        "Counts sum and can exceed one. Indices identify the first reversal pair. "
        "The half_cycle method reports separate half cycles. Histogram, statistics "
        "and a self-check against the worked cycle counts.",
    ),
    "SpectralAnalyzer": (
        "Signal [unit]; sampling rate [Hz]; method fft, welch or periodogram; detrend.",
        "One-sided spectrum: frequency [Hz]; fft amplitude [unit] or Welch and "
        "periodogram √PSD [unit/√Hz]; PSD [unit²/Hz]; FFT phase [rad]. "
        "Welch and periodogram report zero placeholders because phase is unavailable. "
        "Peaks, band filter, inverse.",
    ),
    "TimeSeriesProcessor": (
        "Signal [unit]; window and method options.",
        "Detrend, smoothing, resampling, outlier removal, statistics (mean, RMS, "
        "zero up-crossings and others), zero crossings, envelope and segments.",
    ),
}
# [M] MathWorks rainflow reversals, also held in counting_contract.CONTRACT_EXACT.
ASTM_SIGNAL = [-2.0, 1.0, -3.0, 5.0, -1.0, 3.0, -4.0, 4.0, -2.0]
# [H] synthetic inputs, chosen so that every tone sits on an FFT bin.
INPUTS = {
    "fs_hz": 64.0, "n_samples": 64,
    "dc": 1.5, "sine_amplitude": 2.0, "sine_hz": 5.0,
    "cosine_amplitude": 0.5, "cosine_hz": 12.0,
    "leakage_offsets_bins": [0.0, 0.125, 0.25, 0.375, 0.5],
}


def json_text(value):
    """Stable UTF-8 JSON with finite numbers and LF termination."""
    return json.dumps(value, indent=2, sort_keys=True, ensure_ascii=False, allow_nan=False) + "\n"


def embedded_json(value):
    """Prevent JSON strings from ending their HTML script element."""
    return json.dumps(value, sort_keys=True, ensure_ascii=True, allow_nan=False).replace(
        "&", "\\u0026"
    ).replace("<", "\\u003c").replace(">", "\\u003e")


def tone_signal(inputs, sine_hz=None):
    """Three-tone record; plain floats so the JSON is exact."""
    fs, n = inputs["fs_hz"], inputs["n_samples"]
    f1 = inputs["sine_hz"] if sine_hz is None else sine_hz
    return [inputs["dc"] + inputs["sine_amplitude"] * math.sin(2 * math.pi * f1 * k / fs)
            + inputs["cosine_amplitude"] * math.cos(2 * math.pi * inputs["cosine_hz"] * k / fs)
            for k in range(n)]


def calculate():
    """Call the public API on the worked inputs."""
    import logging

    logging.getLogger("digitalmodel.signal_processing").setLevel(logging.WARNING)
    from digitalmodel.signal_processing.signal_analysis.core import (
        RainflowCounter, SpectralAnalyzer, TimeSeriesProcessor)

    i = INPUTS
    counter = RainflowCounter()
    cycles = counter.count_cycles(ASTM_SIGNAL, extract_info=True)
    rows = [{"range": float(r["range"]), "mean": float(r["mean"]), "count": float(r["count"]),
             "i_start": int(r["i_start"]), "i_end": int(r["i_end"])} for _, r in cycles.iterrows()]
    by_range = {}
    for r in rows:
        by_range[f"{r['range']:g}"] = by_range.get(f"{r['range']:g}", 0.0) + r["count"]

    fs, n = i["fs_hz"], i["n_samples"]
    x = tone_signal(i)
    analyzer = SpectralAnalyzer(sampling_rate=fs)
    spec = analyzer.compute_spectrum(x, detrend="none")
    bins = [0, int(i["sine_hz"] * n / fs), int(i["cosine_hz"] * n / fs)]
    fft_rows = [{"bin": k, "frequency_hz": float(spec.frequency.iloc[k]),
                 "amplitude": float(spec.magnitude.iloc[k]), "psd": float(spec.power.iloc[k])}
                for k in bins]
    linear = analyzer.compute_spectrum(x)  # module default detrend='linear'
    stats = TimeSeriesProcessor().calculate_statistics(x)

    sweep = []
    for d in i["leakage_offsets_bins"]:
        xs = tone_signal(i, sine_hz=i["sine_hz"] + d * fs / n)
        s = analyzer.compute_spectrum(xs, detrend="none")
        k = int(s.magnitude.iloc[1:].to_numpy().argmax()) + 1
        sweep.append({
            "offset_bins": d, "tone_hz": i["sine_hz"] + d * fs / n,
            "peak_bin": k, "peak_amplitude": float(s.magnitude.iloc[k]),
            "spectrum_mean_square": float(s.power.sum() * fs / n),
            "time_mean_square": sum(v * v for v in xs) / n,
        })
    return {
        "inputs": i, "astm_signal": ASTM_SIGNAL,
        "rainflow": {"rows": rows, "count_by_range": by_range,
                     "total_count": sum(r["count"] for r in rows),
                     "self_check": bool(counter.validate_against_astm())},
        "fft": {"rows": fft_rows, "spectrum_mean_square": float(spec.power.sum() * fs / n),
                "n_bins": len(spec), "nyquist_hz": float(spec.frequency.iloc[-1]),
                # Least-squares roundoff varies with BLAS. Stabilize both
                # detrended bins in the report, leaving the API unchanged.
                "linear_detrend_sine_amplitude": round(float(linear.magnitude.iloc[bins[1]]), 14),
                "linear_detrend_dc": round(float(linear.magnitude.iloc[0]), 14)},
        "statistics": {k: float(stats[k]) for k in
                       ("mean", "std", "rms", "min", "max", "crest_factor", "zero_crossings")},
        "leakage_sweep": sweep,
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
    """Render the worked calculation with complete, finite real numeric fields.

    The sample rate and reference sine amplitude are positive. Lengths
    are positive integers and indices are nonnegative integers. The signal,
    means, DC offset and extrema can be signed. Only the self-check status
    is a boolean. Normalize NumPy numbers for the embedded JSON.
    """
    from digitalmodel.common import validate

    data = deepcopy(data)
    i, rf, ff, st = data["inputs"], data["rainflow"], data["fft"], data["statistics"]
    data["astm_signal"] = validate.finite_values("astm_signal", data["astm_signal"]).tolist()
    i["leakage_offsets_bins"] = validate.non_negative_values(
        "leakage_offsets_bins", i["leakage_offsets_bins"]
    ).tolist()
    for key in ("fs_hz", "sine_amplitude"):
        i[key] = validate.positive(key, i[key])
    i["dc"] = validate.finite("dc", i["dc"])
    for key in ("sine_hz", "cosine_amplitude", "cosine_hz"):
        i[key] = validate.non_negative(key, i[key])
    for record, key in ((i, "n_samples"), (ff, "n_bins")):
        size = validate.positive(key, record[key])
        if not size.is_integer():
            raise ValueError(f"{key} must be an integer")
        record[key] = int(size)
    for key in ("nyquist_hz", "linear_detrend_dc", "linear_detrend_sine_amplitude", "spectrum_mean_square"):
        ff[key] = validate.non_negative(key, ff[key])
    for key in ("mean", "min", "max"):
        st[key] = validate.finite(key, st[key])
    for key in ("std", "rms", "crest_factor", "zero_crossings"):
        st[key] = validate.non_negative(key, st[key])
    if not isinstance(rf["self_check"], bool):
        raise TypeError("self_check must be a boolean")
    rf["total_count"] = validate.non_negative("total_count", rf["total_count"])
    for rows, columns in (
        (rf["rows"], ("i_start", "i_end", "range", "mean", "count")),
        (ff["rows"], ("bin", "frequency_hz", "amplitude", "psd")),
        (data["leakage_sweep"], ("offset_bins", "tone_hz", "peak_bin", "peak_amplitude",
                                 "spectrum_mean_square", "time_mean_square")),
    ):
        for column in columns:
            check = validate.finite_values if column == "mean" else validate.non_negative_values
            values = check(column, [row.get(column) for row in rows])
            if values.ndim != 1 or not values.size:
                raise ValueError(f"{column} must be a nonempty column of scalars")
            for row, value in zip(rows, values.tolist(), strict=True):
                if column in ("i_start", "i_end", "bin", "peak_bin"):
                    if not value.is_integer():
                        raise ValueError(f"{column} must be an integer")
                    value = int(value)
                row[column] = value
    if set(rf["count_by_range"]) != {f"{row['range']:g}" for row in rf["rows"]}:
        raise ValueError("count_by_range must cover the reported rainflow ranges")
    for key, count in rf["count_by_range"].items():
        rf["count_by_range"][key] = validate.non_negative("count_by_range", count)

    exemplar = (ROOT / "docs/api/cfd/turbulent-flat-plate-verification.html").read_text(encoding="utf-8")
    layout = re.search(r"<style>(.*?)</style>", exemplar, re.S)[1]
    brand = re.sub(r"/\*.*?\*/", "", (ROOT / "docs/api/_assets/brand.css").read_text(encoding="utf-8"), flags=re.S)
    esc = html.escape
    history = "".join(
        f"<tr><td>{esc(r['revision'])}</td><td>{esc(r['date'])}</td><td>{esc(r['change'])}</td></tr>"
        for r in CHANGES)
    provenance = "".join(
        f"<li><code>{esc(p)}</code>; SHA-256: <code>{hashlib.sha256((ROOT / p).read_bytes()).hexdigest()}</code></li>"
        for p in SOURCES)
    rf_rows = "".join(
        f"<tr><td>{r['i_start']} to {r['i_end']}</td><td>{r['range']:g}</td><td>{r['mean']:g}</td>"
        f"<td>{r['count']:g}</td></tr>" for r in rf["rows"])
    range_rows = "".join(f"<tr><td>{k}</td><td>{v:g}</td></tr>"
                         for k, v in sorted(rf["count_by_range"].items(), key=lambda kv: float(kv[0])))
    fft_rows = "".join(
        f"<tr><td>{r['bin']}</td><td>{r['frequency_hz']:.3f}</td><td>{r['amplitude']:.6f}</td>"
        f"<td>{r['psd']:.6f}</td></tr>" for r in ff["rows"])
    sweep_rows = "".join(
        f"<tr><td>{s['offset_bins']:.3f}</td><td>{s['tone_hz']:.3f}</td><td>{s['peak_bin']}</td>"
        f"<td>{s['peak_amplitude']:.4f}</td><td>{s['peak_amplitude'] / i['sine_amplitude']:.4f}</td>"
        f"<td>{s['spectrum_mean_square']:.6f}</td><td>{s['time_mean_square']:.6f}</td></tr>"
        for s in data["leakage_sweep"])
    # Figure: peak amplitude ratio against bin offset.
    pts = [(s["offset_bins"], s["peak_amplitude"] / i["sine_amplitude"]) for s in data["leakage_sweep"]]

    def xy(d, r):
        return 70 + 1120 * d, 170 - 140 * (r - 0.5) / 0.5
    poly = " ".join(f"{xy(d, r)[0]:.1f},{xy(d, r)[1]:.1f}" for d, r in pts)
    dots = "".join(f'<circle cx="{xy(d, r)[0]:.1f}" cy="{xy(d, r)[1]:.1f}" r="4" fill="var(--brand)"/>'
                   for d, r in pts)
    y_lim = xy(0, 2 / math.pi)[1]
    figure = (f'<svg viewBox="0 0 720 210" role="img" aria-label="Peak amplitude ratio against bin offset">'
              f'<line x1="70" y1="{y_lim:.1f}" x2="630" y2="{y_lim:.1f}" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="640" y="{y_lim + 4:.1f}">2/π</text>'
              f'<line x1="70" y1="30" x2="630" y2="30" stroke="currentColor" stroke-dasharray="4 3"/>'
              f'<text x="640" y="34">1.0</text>'
              f'<polyline points="{poly}" fill="none" stroke="var(--brand)" stroke-width="2"/>{dots}'
              f'<line x1="70" y1="170" x2="630" y2="170" stroke="currentColor"/>'
              f'<text x="50" y="195">0 bin</text><text x="600" y="195">0.5 bin</text>'
              f'<text x="250" y="205">tone offset from bin 5</text></svg>')
    page = f'''<!DOCTYPE html>
<html lang="en" data-theme="light"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Signal-processing core module report</title><style>{brand}\n{layout}
pre, code {{ overflow-wrap: anywhere; white-space: pre-wrap; }}
nav a {{ margin-right: 1em; }} svg {{ max-width: 100%; }}
</style></head><body class="hs-doc"><main class="wrap">
<header><h1>Signal-processing core module report</h1>
<p>Rainflow counting, one-sided FFT spectrum and record statistics of the <code>signal_analysis</code> core; draft for technical review.</p></header>
<nav aria-label="Report sections"><a href="#s1">Summary</a><a href="#s3">Inputs</a>
<a href="#s5">Worked example</a><a href="#s7">Results</a><a href="#s8">Limits</a><a href="#s10">Evidence</a></nav>
<h2 id="s1">1. Summary</h2>
<p>On the MathWorks reversal sequence the rainflow counter gives counts by range 3: 0.5, 4: 1.5, 6: 0.5, 8: 1.0 and 9: 0.5, a total of {rf['total_count']:g} cycles, equal to the hand count of section 5 [M, S]. On a 64-sample, 64 Hz record of a 1.5 offset, a 2.0 sine at 5 Hz and a 0.5 cosine at 12 Hz, the FFT path returns amplitudes {ff['rows'][0]['amplitude']:.6f}, {ff['rows'][1]['amplitude']:.6f} and {ff['rows'][2]['amplitude']:.6f} at 0, 5 and 12 Hz, and its PSD integrates to a mean square of {ff['spectrum_mean_square']:.6f}, equal to the closed form 4.375 to a relative tolerance of 1e-12 [H, S]. The record statistics give mean {st['mean']:.6f} and RMS {st['rms']:.6f} against the closed forms 1.5 and √4.375 = 2.091650 [H].</p>
<p>The code review found two defects, now fixed. An explicit sampling rate of 0 was read as "not given" and replaced by the constructor rate, so 64 Hz data came out on a 100 Hz axis; it now raises ValueError in <code>compute_spectrum</code> and <code>window_averaged_fft</code>. An unknown <code>detrend</code> string, such as a misspelt <code>'lin'</code>, silently meant no detrend; it now raises ValueError. Three further findings are recorded in section 8 without a change in method. Fatigue damage, filters, the OrcaFlex reader and plotting are outside this report.</p>
<h3>Revision history</h3><table><thead><tr><th>Revision</th><th>Date</th><th>What changed and why</th></tr></thead><tbody>{history}</tbody></table>
<p class="caption">Table 1. Revision history.</p>
<h2 id="s2">2. Context and scope</h2>
<p>The package <code>src/digitalmodel/signal_processing</code> holds the <code>signal_analysis</code> toolkit (core algorithms, fatigue, filters, an OrcaFlex reader, a CLI and adapters) and a separate <code>time_series</code> package. It is too large for one report, so this report covers the core sub-package <code>{PACKAGE}</code>: the three public classes in its <code>__all__</code> [S]. Rainflow counting itself is delegated to <code>structural/rainflow_cycles.count_cycles</code>; the class groups and formats its cycles [S]. Follow-up reports for the <code>fatigue</code>, <code>filters</code> and <code>orcaflex</code> sub-packages and for <code>time_series</code> are listed on the issue.</p>
<h2 id="s3">3. Input basis</h2>
<p>The rainflow input consists of the reversals from the MathWorks worked example [M]. The spectral input is synthetic and chosen so that every tone sits on an FFT bin, which makes the amplitudes exact [H]. It is not a measured record.</p>
<table><thead><tr><th>Number</th><th>Value</th><th>Unit</th><th>Source</th></tr></thead><tbody>
<tr><td>Rainflow signal</td><td>{', '.join(f'{v:g}' for v in data['astm_signal'])}</td><td>any</td><td>[M] MathWorks reversals, held as <code>CONTRACT_EXACT</code></td></tr>
<tr><td>Sampling rate f<sub>s</sub></td><td>{i['fs_hz']:g}</td><td>Hz</td><td>[H]</td></tr>
<tr><td>Record length N</td><td>{i['n_samples']}</td><td>samples</td><td>[H]; 1.000 s, bin width 1 Hz</td></tr>
<tr><td>Offset</td><td>{i['dc']:g}</td><td>unit</td><td>[H]</td></tr>
<tr><td>Sine amplitude and frequency</td><td>{i['sine_amplitude']:g}; {i['sine_hz']:g}</td><td>unit; Hz</td><td>[H]</td></tr>
<tr><td>Cosine amplitude and frequency</td><td>{i['cosine_amplitude']:g}; {i['cosine_hz']:g}</td><td>unit; Hz</td><td>[H]</td></tr>
<tr><td>Leakage sweep offsets</td><td>{', '.join(f'{d:g}' for d in i['leakage_offsets_bins'])}</td><td>bins</td><td>[H]; added to the 5 Hz sine</td></tr>
</tbody></table>
<p class="caption">Table 2. Numbers used, with sources.</p>
<h2 id="s4">4. Method and public API inventory</h2>
<p>The three-point rainflow method retains the residual [M, S]. Each closed range Y counts as a half cycle when it contains the starting point and as a full cycle otherwise. Each residual range counts as a half cycle. Range is peak minus valley and mean is their average.</p>
<p>FFT: for a record x<sub>k</sub>, k = 0 … N − 1, X<sub>m</sub> = Σ x<sub>k</sub> e<sup>−2πimk/N</sup>. The one-sided amplitude is 2|X<sub>m</sub>|/N for paired bins and |X<sub>m</sub>|/N at DC and at the even-length Nyquist bin, so an undetrended rectangular record of A sin(2πf t + φ) returns A on a paired bin. At DC and Nyquist the sampled amplitude is A|sin(φ)|, zero for φ = 0. The one-sided PSD is 2|X<sub>m</sub>|²/(N f<sub>s</sub>), not doubled at DC and Nyquist, so Σ PSD × f<sub>s</sub>/N equals the mean square of the record (Parseval) [S, H]. Welch and periodogram call <code>scipy.signal</code> [S].</p>
<p>A tone between bins leaks into its neighbours. For a rectangular window the large-N half-bin peak ratio approaches 2/π ≈ 0.6366 for an isolated tone far from DC and Nyquist in bin units. At a fixed 5.5 cycles the negative-frequency component still contributes as N grows. The PSD still integrates to the mean square [H].</p>
<table><thead><tr><th>Public name</th><th>Inputs and units</th><th>Output</th></tr></thead><tbody>{inventory_rows()}</tbody></table>
<p class="caption">Table 3. Public names of the core sub-package (<code>__all__</code>).</p>
<h2 id="s5">5. Worked example</h2>
<p>Rainflow by hand on −2, 1, −3, 5, −1, 3, −4, 4, −2 (every sample is a reversal). Read −2, 1, −3: X = 4 ≥ Y = 3 and Y holds the start, so 3 is a half cycle and −2 is dropped. Read 5: X = 8 ≥ Y = 4, Y holds the start, so 4 is a half cycle and 1 is dropped. Read −1: X = 6 &lt; Y = 8. Read 3: X = 4 &lt; Y = 6. Read −4: X = 7 ≥ Y = 4 (−1 to 3), Y is interior, so 4 is a full cycle and −1, 3 are dropped. Now −3, 5, −4: X = 9 ≥ Y = 8, Y holds the start, so 8 is a half cycle and −3 is dropped. Read 4, −2: X = 8 &lt; 9, then X = 6 &lt; 8. The residual 5, −4, 4, −2 gives half cycles of 9, 8 and 6. Counts by range: 3: 0.5, 4: 1.5, 6: 0.5, 8: 1.0, 9: 0.5 [M, H].</p>
<p>FFT by hand. With N = 64 and f<sub>s</sub> = 64 Hz the bin width is 1 Hz. The offset gives X<sub>0</sub> = 64 × 1.5 = 96, amplitude 96/64 = 1.5. The sine on bin 5 gives |X<sub>5</sub>| = 2.0 × 64/2 = 64, amplitude 2 × 64/64 = 2.0. The cosine on bin 12 gives |X<sub>12</sub>| = 0.5 × 32 = 16, amplitude 0.5. Mean square 1.5² + 2.0²/2 + 0.5²/2 = 2.25 + 2.0 + 0.125 = 4.375; RMS √4.375 = 2.091650; standard deviation √(4.375 − 2.25) = √2.125 = 1.457738 [H].</p>
<table><thead><tr><th>Reversal indices</th><th>Range</th><th>Mean</th><th>Count</th></tr></thead><tbody>{rf_rows}</tbody></table>
<p class="caption">Table 4. Rainflow rows for the MathWorks example [M]. The reversals are one second apart, so the published start and end times in seconds equal the zero-based indices here.</p>
<table><thead><tr><th>Range</th><th>Count</th></tr></thead><tbody>{range_rows}</tbody></table>
<p class="caption">Table 5. Rainflow counts by range from the public API; the hand count above gives the same values.</p>
<h2 id="s6">6. Checks</h2>
<p><code>tests/reporting/test_signal_processing_module_report.py</code> checks the rainflow rows against the hand count written out as literals and against an independent three-point counter in the test file, which does not call the module. It checks the reversal pairs and totals by range, then checks each FFT bin and its frequency against the bin width. A direct DFT in Python verifies the amplitudes, PSD and peak bin and amplitude at each sweep offset. The tests also check Parseval on each record, rebuild the report byte for byte and check the manifest digests [T]. <code>tests/signal_processing/signal_analysis/test_spectral_input_refusals_7847.py</code> checks the two fixed refusals, and <code>tests/signal_processing/signal_analysis/core/test_fft_nyquist_bin.py</code> checks that a non-real rate raises TypeError [T]. The comparator classes are hand calculation, a published worked example and an independent implementation; no measured record or cross-solver comparison is made.</p>
<h2 id="s7">7. Results</h2>
<table><thead><tr><th>Bin</th><th>Frequency [Hz]</th><th>Amplitude [unit]</th><th>PSD [unit²/Hz]</th></tr></thead><tbody>{fft_rows}</tbody></table>
<p class="caption">Table 6. FFT path, <code>detrend='none'</code>: the three tones of the worked record. The spectrum has {ff['n_bins']} one-sided bins to the Nyquist frequency {ff['nyquist_hz']:g} Hz.</p>
<table><thead><tr><th>Statistic</th><th>API value</th><th>Closed form</th></tr></thead><tbody>
<tr><td>Mean</td><td>{st['mean']:.6f}</td><td>1.5</td></tr>
<tr><td>RMS</td><td>{st['rms']:.6f}</td><td>√4.375 = 2.091650</td></tr>
<tr><td>Standard deviation (population)</td><td>{st['std']:.6f}</td><td>√2.125 = 1.457738</td></tr>
<tr><td>Zero up-crossings</td><td>{st['zero_crossings']:g}</td><td>counted sample by sample in the test</td></tr>
</tbody></table>
<p class="caption">Table 7. Record statistics of the worked record from <code>TimeSeriesProcessor.calculate_statistics</code>.</p>
<table><thead><tr><th>Offset [bins]</th><th>Tone [Hz]</th><th>Peak bin</th><th>Peak amplitude</th><th>Ratio to 2.0</th><th>Σ PSD f<sub>s</sub>/N</th><th>Mean square in time</th></tr></thead><tbody>{sweep_rows}</tbody></table>
<p class="caption">Table 8. Off-bin leakage sweep of the 5 Hz sine, rectangular window, <code>detrend='none'</code>; other tones as the worked record.</p>
<figure>{figure}<figcaption>Figure 1. Peak FFT amplitude over the tone amplitude against the tone's offset from bin 5, from the public API; dashed lines at 1.0 and at the isolated-tone approximation 2/π for a half-bin offset [H, S].</figcaption></figure>
<p>The tables use rounded values. In <a href="results.json">results.json</a>, only the two linearly detrended FFT amplitudes are rounded to 14 decimal places to account for differences between least-squares implementations. The fitted intercept removes the mean, so the DC residual is zero in exact arithmetic.</p>
<h2 id="s8">8. Code review findings and limits</h2>
<ul>
<li><b>F1, fixed.</b> <code>compute_spectrum</code> and <code>window_averaged_fft</code> took the rate as <code>sampling_rate or self.sampling_rate</code>, so an explicit 0 was replaced by the constructor rate without a message; 64 Hz data analysed with a constructor rate of 100 Hz came out with a 50 Hz Nyquist frequency. Only a missing rate (None) now falls back, and on every method a zero, negative or non-finite rate raises ValueError and a non-real rate (bool, text, complex, datetime or timedelta, <code>np.timedelta64</code> included) raises TypeError [S, T].</li>
<li><b>F2, fixed.</b> The FFT path accepted any <code>detrend</code> string and treated every value other than <code>'mean'</code> and <code>'linear'</code> as no detrend. Values other than <code>'none'</code>, <code>'mean'</code> and <code>'linear'</code> now raise ValueError [S, T].</li>
<li><b>F3, open.</b> <code>RainflowCounter</code> requires a nonblank string for <code>method</code> and raises <code>ValueError</code> otherwise. Only <code>'half_cycle'</code> splits closed cycles. All other nonblank strings, including unknown names and the CLI choice <code>'rainflow'</code>, count as <code>'astm'</code>. A misspelling can therefore select the default counting method [S, T].</li>
<li><b>F4, open.</b> The FFT default is <code>detrend='linear'</code>. On the worked record, a whole number of periods, the linear fit removes part of the sine: the 5 Hz amplitude becomes {ff['linear_detrend_sine_amplitude']:.6f} instead of 2.0 and the DC value {ff['linear_detrend_dc']:.6f} instead of 1.5 [S, H]. Callers that need tone amplitudes should pass <code>detrend='none'</code> or <code>'mean'</code>.</li>
<li><b>F5, open.</b> The <code>magnitude</code> column is a tone amplitude [unit] on the FFT path but √PSD [unit/√Hz] on the Welch and periodogram paths [S]. The column name does not show the unit; readers of <code>magnitude</code> should check the method.</li>
<li>NOT_EVALUATED: window_averaged_fft scaling, peak finding, spectral filtering and the inverse transform; TimeSeriesProcessor methods other than <code>calculate_statistics</code>; the fatigue, filters, OrcaFlex and visualisation sub-packages; any measured record.</li>
</ul>
<h2 id="s9">9. Way forward</h2>
<p>For F3, decide how to handle the CLI choice <code>'rainflow'</code> before rejecting unknown method names. F5 is recommended to be resolved by a unit-bearing column name in a later, coordinated change, since adapters read <code>magnitude</code>. Module reports for the <code>fatigue</code>, <code>filters</code> and <code>orcaflex</code> sub-packages and for <code>time_series</code> should follow this one.</p>
<details id="changes-panel"><summary>Engineering changes</summary><p>{esc(CHANGES[-1]['change'])}</p></details>
<h2 id="s10">10. References and evidence</h2>
<ul>
<li>[M] MathWorks, <a href="https://www.mathworks.com/help/signal/ref/rainflow.html">rainflow, Cycle Counts with Known Sample Rate</a>, gives the reversal sequence and seven cycle rows. The <a href="https://store.astm.org/standards/e1049">ASTM E1049-85 public entry</a> describes the scope of cycle counting. The exact clause attribution of this example is not established because the licensed text was not checked.</li>
<li>[H] Synthetic inputs and the derivations in sections 4 and 5.</li>
<li>[S] Module source; digests below.</li>
<li>[T] The test files named in section 6.</li>
</ul>
<p>Delivery files: <a href="results.json">calculation results</a>, <a href="changes.json">change history</a>, <a href="manifest.json">byte manifest</a> and <a href="README.md">rebuild instructions</a>. The manifest excludes its own digest.</p>
<details><summary>Source file digests</summary><ul>{provenance}</ul></details>
<h3>Continual improvement</h3>
<p>When licensed evidence becomes available, compare the reversal sequence and all cycle rows with the cited edition before assigning an ASTM clause.</p>
</main><script id="calculation" type="application/json">{embedded_json(data)}</script>
<script id="changes" type="application/json">{embedded_json(CHANGES)}</script></body></html>'''
    return "\n".join(line.rstrip() for line in page.splitlines()) + "\n"


README = """# Signal-processing core module report

The [module report](index.html) reviews
`src/digitalmodel/signal_processing/signal_analysis/core`: rainflow counting on
the MathWorks reversal sequence, a three-tone FFT worked by hand, record
statistics and an off-bin leakage sweep. It records two fixed defects (an
explicit zero sampling rate replaced by the constructor rate; an unknown
detrend string accepted as none) and three open findings.

Rebuild from the repository root:

```sh
uv run python scripts/reports/build_signal_processing_module_report.py --output-dir docs/reports/modules/signal_processing
```

The builder uses the standard library and the public package only. It writes
`index.html`, `results.json`, `changes.json`, `README.md` and `manifest.json`.
`tests/reporting/test_signal_processing_module_report.py` checks the hand
calculation and an independent rainflow count against `results.json`, a
byte-identical rebuild and the manifest.

## Continual improvement

Keep the method names in the report aligned with the CLI and the public API
as their handling of unknown names evolves.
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
