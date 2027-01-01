"""Print a site comparison; --write regenerates the public reference artifacts."""
from __future__ import annotations

import argparse
import csv
import hashlib
import json
import re
import statistics
from pathlib import Path

from digitalmodel import __version__
from digitalmodel.reporting.provenance import Provenance, provenance_block
from digitalmodel.wind.benchmark_report import _markdown, render
from digitalmodel.wind.mooring import (
    PERIODS, _froya, averaging_trace, comparison, gust_ratios, mean_to_peak, mixup_trace, older_api_gust,
    period_mixup, spectrum_study, turbulence,
)
from digitalmodel.wind.mooring_figures import (  # noqa: F401  (chart names are part of the report API)
    chart, choose_chart, choose_widget, mixup_figure, peak_chart, period_chart, ratio_bars, ratio_chart,
    spread_cause, spread_chart, time_trace,
)
from digitalmodel.wind import mooring_formulas
from digitalmodel.wind.mooring_animation import widget as animation_widget
from digitalmodel.wind.mooring_codes import EVIDENCE, MISSING, PATH as METHODS_PATH, cell, load_methods
from digitalmodel.wind.mooring_html import render_html
from digitalmodel.wind.sources import REGISTER_PATH, load_register

DOCS = Path("docs/domains/wind")


def force_table(rows):
    return _markdown(["Basis", "Speed (m/s)", "Hour base (N)", "Averaging step (N)",
                      "Code factor step (N)", "Force (N)"],
                     [[r["code"], f'{r["U_m_s"]:.3f}', *[f'{r[k]:.1f}' for k in
                       ("F0_N", "averaging_N", "code_factor_N", "F_N")]] for r in rows])


USED_BY = {"1 h": "API RP 2SK Method 2, DNV-OS-E301, ISO 19901-1: the base for the spectrum",
           "10 min": "DNV-RP-C205 climate statistics; EN 1991-1-4 mean wind",
           "1 min": "API RP 2SK Method 1, BS 6349-1, PIANC WG 153B upper end",
           "30 s": "OCIMF MEG4, UFC 4-159-03, PIANC WG 153B lower end",
           "3 s": "One member (API RP 2A, ISO 19901-1); ASCE 7 gust"}

CAUSES = {"BS 6349-1 (2000)": "0.85 factor on the 3 s gust (convention)",
          "API RP 2SK (2005) Method 1": "One-minute mean instead of 30 s (convention)",
          "PIANC WG 153B (2022), 60 s": "One-minute mean instead of 30 s (convention)",
          "PIANC WG 153B (2022), 30 s": "Same period",
          "OCIMF MEG4 (2018)": "Governing code in this example",
          "UFC (2016), non hurricane": "UFC gust ratio to the 30 s speed (convention)",
          "UFC (2016), hurricane": "Hurricane gust ratio; only where the design storm is a hurricane"}

GOVERNING = "OCIMF MEG4 (2018)"


def _aligned(head, rows, numeric):
    """Markdown table; columns in ``numeric`` align right, text columns left."""
    align = ["---:" if i in numeric else "---" for i in range(len(head))]
    return "\n".join("| " + " | ".join(r) + " |" for r in [head, align, *rows])


def trace_table(rows):
    return _aligned(["Averaging period", "Formula speed (m/s)", "Formula force (N)", "This record, largest mean (m/s)",
                      "Window in the record (s)", "Codes that use it"],
                     [[r["period"], f'{r["formula_m_s"]:.3f}', f'{r["formula_N"]:.1f}', f'{r["record_m_s"]:.3f}',
                       f'{r["start_s"]:g} to {r["end_s"]:g}', USED_BY[r["period"]]] for r in rows], {1, 2, 3, 4})


def spread_table(rows, governing=GOVERNING):
    base = next(r["F_N"] for r in rows if r["code"] == governing)
    return _aligned(["Basis", "Force (N)", f"Against {governing.split(' (')[0]}", "Cause of the difference"],
                     [[r["code"], f'{r["F_N"]:.1f}', f'{(r["F_N"]/base-1)*100:+.1f} %' if abs(r["F_N"]-base) > 0.05 else "0 %",
                       CAUSES[r["code"]] if governing == GOVERNING else spread_cause(r, governing)] for r in rows if r["group"] == "mooring"], {1, 2})


def sources_table(rows):
    """Basis, locator, document and edition: three text columns that wrap, so a row reads as one line of evidence."""
    reg = load_register()
    by_cite = {}
    for key in reg.keys():
        by_cite.setdefault(reg[key].source.cite(), reg[key].source)
    out = []
    for r in rows:
        src = by_cite[r["source"]]
        out.append([r["code"], src.locator, f"{src.document} ({src.edition})"])
    return _aligned(["Basis", "Locator", "Document and edition"], out, set())


def figures(rows, seeds):
    """Every figure of the page, by file name."""
    speed, trace = averaging_trace()
    reg = load_register()
    curve = [tuple(p) for p in reg["durst.asce7.curve"].require()]
    u = reg["mooring.ufc.ratios"].require()
    ufc = {c: [(3.0, u[f"three_over_30_{c}"]/u[f"hour_over_30_{c}"]), (30.0, 1/u[f"hour_over_30_{c}"]),
               (60.0, u[f"sixty_over_30_{c}"]/u[f"hour_over_30_{c}"]), (3600.0, 1.0)] for c in ("non_hurricane", "hurricane")}
    ufc["hurricane"].insert(-1, (400.0, u["four_hundred_over_30_hurricane"]/u["hour_over_30_hurricane"]))
    older = [(t, older_api_gust(t)) for t in (3.0, 5.0, 10.0, 20.0, 30.0, 60.0)]
    return {
        "mooring-averaging-trace": time_trace(speed, trace),
        "mooring-waterfall": chart(rows, True),
        "mooring-forces": chart(rows),
        "mooring-mixup-trace": mixup_figure(mixup_trace()),
        "mooring-gust-ratios": ratio_chart(gust_ratios()),
        "mooring-gust-periods": period_chart(_froya(), curve, ufc, older),
        "mooring-gust-bars": ratio_bars(gust_ratios()),
        "mooring-mean-to-peak": peak_chart(mean_to_peak(seeds)),
        "mooring-choose-code": choose_chart(),
        "mooring-spread": spread_chart(rows, GOVERNING),
    }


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


def generated_parts(rows, seeds, methods):
    """Every generated block of the Markdown page."""
    stats = []
    for key in list(seeds[0])[1:]:
        values = [r[key] for r in seeds]
        stats.append([key, *[f"{v:.3f}" for v in
                      (statistics.mean(values), statistics.stdev(values), min(values), max(values))]])
    return {
        "trace": trace_table(averaging_trace()[1]),
        "spread": spread_table(rows),
        "mooring": force_table(rows),
        "spectrum": _markdown(["Metric", "Mean across seeds", "Sample SD", "Minimum", "Maximum"], stats),
        "sources": sources_table(rows),
        "methods-mooring": method_table(methods, ("mooring", "speed", "steady")),
        "methods-dynamic": method_table(methods, ("conversion", "spectrum", "dynamic", "squalls")),
        "methods-evidence": evidence_table(methods),
        "mixup": mixup_table(period_mixup()),
        "ratios": ratio_table(gust_ratios()),
        "peaks": peak_table(mean_to_peak(seeds)),
        "turbulence": turbulence_table(turbulence()),
        **mooring_formulas.parts(),
    }


def html_page(text, methods):
    """HTML edition of the finished Markdown, with its sources declared."""
    provenance = Provenance(code_edition="listed by code in Table 5", units_system="SI", validated_path="screening")
    for path, description in ((REGISTER_PATH, "code values"), (METHODS_PATH, "what each code asks for")):
        # Digest of the text with LF endings, so every platform writes the same page.
        digest = hashlib.sha256(path.read_text(encoding="utf-8").encode("utf-8")).hexdigest()
        provenance.add("file", f"src/digitalmodel/wind/data/{path.name}", digest=digest, description=description)
    block = provenance_block(provenance.require())
    number = re.search(r"Figure (\d+)\. How to choose", text)
    widgets = {"choose-code": choose_widget(int(number[1]) if number else 0), "wind-animation": animation_widget()}
    return render_html(text, methods, DOCS, f'<div class="wide">{block}</div>', widgets, mooring_formulas.mathml(), stack=True)


def write():
    from digitalmodel.wind.spread_report import _write_csv, expanded_lookup_rows

    rows, seeds = comparison(), spectrum_study()
    _write_csv(DOCS/"wind-force-1m2-lookup.csv", expanded_lookup_rows(load_register()))
    for filename, data in (("mooring-wind-basis.csv", rows), ("mooring-spectrum-seeds.csv", seeds)):
        with (DOCS/filename).open("w", newline="", encoding="utf-8") as stream:
            writer = csv.DictWriter(stream, fieldnames=list(data[0]), lineterminator="\n")
            writer.writeheader()
            writer.writerows(data)
    for name, svg in figures(rows, seeds).items():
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
