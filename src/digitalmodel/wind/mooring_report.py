"""Print a site comparison; --write regenerates the public reference artifacts."""
from __future__ import annotations

import argparse
import csv
import hashlib
import json
import statistics
from html import escape
from pathlib import Path

from digitalmodel import __version__
from digitalmodel.reporting.provenance import Provenance, provenance_block
from digitalmodel.wind.benchmark_report import _markdown, render
from digitalmodel.wind.mooring import (
    PERIODS, comparison, gust_ratios, mean_to_peak, period_mixup, spectrum_study, turbulence,
)
from digitalmodel.wind.mooring_codes import EVIDENCE, MISSING, PATH as METHODS_PATH, cell, load_methods
from digitalmodel.wind.mooring_html import render_html
from digitalmodel.wind.sources import REGISTER_PATH

DOCS = Path("docs/domains/wind")


def force_table(rows):
    return _markdown(["Basis", "Speed (m/s)", "Hour base (N)", "Averaging step (N)",
                      "Code factor step (N)", "Force (N)"],
                     [[r["code"], f'{r["U_m_s"]:.3f}', *[f'{r[k]:.1f}' for k in
                       ("F0_N", "averaging_N", "code_factor_N", "F_N")]] for r in rows])


def chart(rows, waterfall=False):
    """Dependency-free SVG: common baseline plus floating force increments."""
    title = "Force steps from one-hour mean" if waterfall else "Design basis force by code"
    out = [f'<svg xmlns="http://www.w3.org/2000/svg" width="1160" height="{110+len(rows)*48}" role="img">',
           f'<title>{title}</title><rect width="100%" height="100%" fill="white"/>',
           '<style>text {font:14px sans-serif;fill:black} rect,line {stroke:black}</style>',
           f'<text x="15" y="25">{title} (N); common density 1.225 kg/m3, A = 1 m2, Cf = 1</text>']
    scale = 600/max(r["F_N"] for r in rows)
    for i, r in enumerate(rows):
        y = 65+i*48
        out.append(f'<text x="12" y="{y+16}">{escape(r["code"])}</text>')
        pieces = [(0, r["F_N"], "#555")]
        if waterfall:
            base, avg = r["F0_N"], r["F0_N"]+r["averaging_N"]
            pieces = [(0, base, "#ddd"), (base, avg, "white"), (avg, r["F_N"], "#555")]
        for a, b, color in pieces:
            out.append(f'<rect x="{390+min(a,b)*scale:.2f}" y="{y}" width="{abs(b-a)*scale:.2f}" height="23" fill="{color}"/>')
        end = max(max(a, b) for a, b, _ in pieces)
        out.append(f'<text x="{400+end*scale:.2f}" y="{y+17}">F = {r["F_N"]:.1f}</text>')
        if i and rows[i-1]["group"] != r["group"]:
            out.append(f'<line x1="12" x2="1120" y1="{y-12}" y2="{y-12}"/>')
    out.append(f'<text x="15" y="{95+len(rows)*48}">' +
               ('Light grey: hour base; white: averaging increment; dark: code factor (BS reduction).' if waterfall else
                'Groups separated by lines: reference, mooring, global and component actions, and the onshore speed step.') + '</text></svg>')
    return "\n".join(out)


def mixup_table(rows):
    return _markdown(["60 kn quoted as", *[f"needed as {p}" for p in PERIODS]],
                     [[r["given"], *[f"{v:.2f}" for v in r["ratio"].values()]] for r in rows])


def ratio_table(rows):
    keys = ("r60", "r30", "r3")
    return _markdown(["Basis", "1 min speed", "30 s speed", "3 s speed", "1 min force", "30 s force", "3 s force"],
                     [[r["basis"], *[f"{r[k]:.3f}" for k in keys], *[f"{r[k]**2:.2f}" for k in keys]] for r in rows])


def peak_table(rows):
    base = rows[0]["formula_N"]
    return _markdown(["Force on 1 m2", "Formula (N)", "Records, mean (N)", "Records, range (N)", "Records / hourly mean"],
                     [[r["basis"], "none" if r["formula_N"] is None else f'{r["formula_N"]:.1f}',
                       f'{r["record_mean_N"]:.1f}', f'{r["record_min_N"]:.1f} to {r["record_max_N"]:.1f}',
                       f'{r["record_mean_N"]/base:.2f}'] for r in rows])


def turbulence_table(values):
    names = {"formula": "Gust formula, ISO Eq. A.4", "stated_range": "NPD spectrum, periods 2 s to 600 s",
             "record": "Simulated record, periods just over 1 s to one hour"}
    return _markdown(["Turbulence intensity at 10 m", "Value"], [[names[k], f"{v:.4f}"] for k, v in values.items()])


def method_table(data, keys):
    """Text columns, so no numeric alignment."""
    head = ["Code", *[data["fields"][k] for k in keys]]
    return "\n".join("| " + " | ".join(row) + " |" for row in
                     [head, ["---"]*len(head), *[[r["code"], *[cell(r, k) for k in keys]] for r in data["codes"]]])


def evidence_table(data):
    head = ["Code", "Edition used", "How it is known", "Not established"]
    rows = [[r["code"], r["edition"], EVIDENCE[r["evidence"]],
             ", ".join(data["fields"][k].lower() for k in data["fields"] if MISSING in r[k]["text"]) or "nothing open"]
            for r in data["codes"]]
    return "\n".join("| " + " | ".join(row) + " |" for row in [head, ["---"]*len(head), *rows])


_SVG = ('<svg xmlns="http://www.w3.org/2000/svg" width="{w}" height="{h}" role="img"><title>{t}</title>'
        '<rect width="100%" height="100%" fill="white"/><style>text {{font:14px sans-serif;fill:black}}</style>'
        '<text x="15" y="25">{t}</text>')


def ratio_chart(rows):
    """Speed ratio against hourly mean speed; line pattern identifies the period."""
    x = lambda kn: 80 + (kn-20)*7
    y = lambda ratio: 400 - (ratio-1.0)*480
    out = [_SVG.format(w=960, h=460, t="Short-mean speed over hourly mean, against hourly mean speed")]
    for tick in (1.0, 1.1, 1.2, 1.3, 1.4, 1.5, 1.6):
        out.append(f'<line x1="80" x2="640" y1="{y(tick):.1f}" y2="{y(tick):.1f}" stroke="#ccc"/><text x="40" y="{y(tick)+5:.1f}">{tick:.1f}</text>')
    varying = [r for r in rows if r["speed_kn"]]
    ufc = next(r for r in rows if r["basis"].startswith("UFC (2016), non"))
    for key, label, dash in (("r3", "3 s", "none"), ("r30", "30 s", "9 5"), ("r60", "1 min", "2 4")):
        points = " ".join(f'{x(r["speed_kn"])},{y(r[key]):.1f}' for r in varying)
        out.append(f'<polyline points="{points}" fill="none" stroke="black" stroke-width="2.5" stroke-dasharray="{dash}"/>')
        out.append(f'<text x="650" y="{y(varying[-1][key])+5:.1f}">{label}, offshore formula</text>')
        out.append(f'<line x1="80" x2="640" y1="{y(ufc[key]):.1f}" y2="{y(ufc[key]):.1f}" stroke="#888" stroke-width="1.5" stroke-dasharray="{dash}"/>')
        out.append(f'<text x="805" y="{y(ufc[key])+5:.1f}">{label}, UFC</text>')
    for r in varying:
        out.append(f'<text x="{x(r["speed_kn"])-10}" y="422">{r["speed_kn"]:g}</text>')
    out.append('<text x="260" y="448">Hourly mean speed at 10 m (kn). Black: ISO, API, DNV. Grey: UFC (2016), non hurricane.</text></svg>')
    return "\n".join(out)


def peak_chart(rows):
    """Formula value against the range of the simulated records."""
    x = lambda force: 240 + force*0.6
    out = [_SVG.format(w=960, h=120+len(rows)*50, t="From hourly mean to peak: force on 1 m2 (N)")]
    for i, r in enumerate(rows):
        y = 70+i*50
        out.append(f'<text x="15" y="{y+5}">{r["basis"]}</text>'
                   f'<line x1="{x(r["record_min_N"])-1:.1f}" x2="{x(r["record_max_N"])+1:.1f}" y1="{y}" y2="{y}" stroke="#999" stroke-width="12"/>'
                   f'<circle cx="{x(r["record_mean_N"]):.1f}" cy="{y}" r="6" fill="black"/>')
        if r["formula_N"] is not None:
            out.append(f'<path d="M{x(r["formula_N"]):.1f} {y-13} v26" stroke="black" stroke-width="3"/>')
        label = f'{r["record_mean_N"]:.0f}' + ("" if r["formula_N"] is None else f' (formula {r["formula_N"]:.0f})')
        out.append(f'<text x="{x(r["record_max_N"])+14:.1f}" y="{y+5}">{label}</text>')
    out.append(f'<text x="15" y="{95+len(rows)*50}">Grey bar: range of ten records. Dot: their mean. Upright line: conversion formula.</text></svg>')
    return "\n".join(out)


def generated_parts(rows, seeds, methods):
    """Every generated block of the Markdown page."""
    stats = []
    for key in list(seeds[0])[1:]:
        values = [r[key] for r in seeds]
        stats.append([key, *[f"{v:.3f}" for v in
                      (statistics.mean(values), statistics.stdev(values), min(values), max(values))]])
    return {
        "mooring": force_table(rows),
        "spectrum": _markdown(["Metric", "Mean across seeds", "Sample SD", "Minimum", "Maximum"], stats),
        "sources": _markdown(["Basis", "Edition and locator"], [[r["code"], r["source"]] for r in rows]),
        "methods-mooring": method_table(methods, ("mooring", "speed", "steady")),
        "methods-dynamic": method_table(methods, ("conversion", "spectrum", "dynamic", "squalls")),
        "methods-evidence": evidence_table(methods),
        "mixup": mixup_table(period_mixup()),
        "ratios": ratio_table(gust_ratios()),
        "peaks": peak_table(mean_to_peak(seeds)),
        "turbulence": turbulence_table(turbulence()),
    }


def html_page(text, methods):
    """HTML edition of the finished Markdown, with its sources declared."""
    provenance = Provenance(code_edition="listed by code in Table 5", units_system="SI", validated_path="screening")
    for path, description in ((REGISTER_PATH, "code values"), (METHODS_PATH, "what each code asks for")):
        # Digest of the text with LF endings, so every platform writes the same page.
        digest = hashlib.sha256(path.read_text(encoding="utf-8").encode("utf-8")).hexdigest()
        provenance.add("file", f"src/digitalmodel/wind/data/{path.name}", digest=digest, description=description)
    block = provenance_block(provenance.require())
    return render_html(text, methods, DOCS, f'<div class="wide">{block}</div>')


def write():
    from digitalmodel.wind.sources import load_register
    from digitalmodel.wind.spread_report import _write_csv, expanded_lookup_rows

    rows, seeds = comparison(), spectrum_study()
    _write_csv(DOCS/"wind-force-1m2-lookup.csv", expanded_lookup_rows(load_register()))
    for filename, data in (("mooring-wind-basis.csv", rows), ("mooring-spectrum-seeds.csv", seeds)):
        with (DOCS/filename).open("w", newline="", encoding="utf-8") as stream:
            writer = csv.DictWriter(stream, fieldnames=list(data[0]), lineterminator="\n")
            writer.writeheader()
            writer.writerows(data)
    for waterfall, name in ((True, "mooring-waterfall"), (False, "mooring-forces")):
        (DOCS/"figures"/f"{name}.svg").write_text(chart(rows, waterfall), encoding="utf-8", newline="\n")
    figures = {"mooring-gust-ratios": ratio_chart(gust_ratios()), "mooring-mean-to-peak": peak_chart(mean_to_peak(seeds))}
    for name, svg in figures.items():
        (DOCS/"figures"/f"{name}.svg").write_text(svg, encoding="utf-8", newline="\n")
    page, methods = DOCS/"mooring-wind-basis.md", load_methods()
    text = render(page.read_text(encoding="utf-8"), generated_parts(rows, seeds, methods))
    page.write_text(text, encoding="utf-8", newline="\n")
    page.with_suffix(".html").write_text(html_page(text, methods), encoding="utf-8", newline="\n")
    lookup = DOCS/"verification-lookup.md"
    lookup.write_text(render(lookup.read_text(encoding="utf-8"), {"mooring": force_table(rows)}), encoding="utf-8", newline="\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, help="JSON site inputs, SI units at 10 m")
    parser.add_argument("--write", action="store_true")
    args = parser.parse_args()
    if args.write:
        write()
    inputs = json.loads(args.input.read_text(encoding="utf-8")) if args.input else {}
    print(f"digitalmodel {__version__}; wind.mooring; all inputs at 10 m")
    print(force_table(comparison(**inputs)))


if __name__ == "__main__":
    main()
