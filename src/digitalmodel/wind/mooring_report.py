"""Print a site comparison; --write regenerates the public reference artifacts."""
from __future__ import annotations

import argparse
import csv
import json
import statistics
from html import escape
from pathlib import Path

from digitalmodel import __version__
from digitalmodel.wind.benchmark_report import _markdown, render
from digitalmodel.wind.mooring import comparison, spectrum_study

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
        (DOCS/"figures"/f"{name}.svg").write_text(chart(rows, waterfall), encoding="utf-8")
    stats = []
    for key in list(seeds[0])[1:]:
        values = [r[key] for r in seeds]
        stats.append([key, *[f"{v:.3f}" for v in
                      (statistics.mean(values), statistics.stdev(values), min(values), max(values))]])
    page = DOCS/"mooring-wind-basis.md"
    page.write_text(render(page.read_text(encoding="utf-8"), {
        "mooring": force_table(rows),
        "spectrum": _markdown(["Metric", "Mean across seeds", "Sample SD", "Minimum", "Maximum"], stats),
        "sources": _markdown(["Basis", "Edition and locator"], [[r["code"], r["source"]] for r in rows]),
    }), encoding="utf-8")
    lookup = DOCS/"verification-lookup.md"
    lookup.write_text(render(lookup.read_text(encoding="utf-8"), {"mooring": force_table(rows)}), encoding="utf-8")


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
