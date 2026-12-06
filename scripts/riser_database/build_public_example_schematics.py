#!/usr/bin/env python
"""Elevation schematics for the fourteen public example catalogue rows (#3955).

Each figure is a hand-written inline SVG (``currentColor``, no background fill)
showing normalized qualitative topology for the row's ``riser_type``. Shapes are
not solved equilibrium geometry and are not to scale. Labels come from the
committed catalogue and from the example YAML via the table generator's own
include/name resolution. ``--check`` fails when the committed page drifts.
"""
from __future__ import annotations

import argparse
import csv
import html
import sys
from pathlib import Path

import yaml

sys.path.insert(0, str(Path(__file__).resolve().parent))
import build_tables  # noqa: E402

OUT_PATH = build_tables.REPO_ROOT / "docs/domains/risers/public-example-elevations.html"
CATALOG = build_tables.OUT_DIR / "config_catalog.csv"

_LAZY = "M70 46 C74 120 110 160 150 150 C185 140 190 110 220 115"
_ARCH = "M70 46 C80 130 150 118 185 118 L215 118"
_TETHERED = " C245 118 255 170 265 180 C285 200 320 210 360 210"
_BUOY = '<path d="M150 150 C185 140 190 110 220 115" stroke-width="7" stroke-opacity="0.4"/>'
_MIDWATER = '<rect x="180" y="118" width="40" height="10"/><path d="M185 128 L185 210 M215 128 L215 210"/>'
_TETHER = '<path d="M265 180 L265 210" stroke-dasharray="3 3"/><rect x="259" y="206" width="12" height="4"/>'
_BASE = '<rect x="290" y="202" width="20" height="8"/>'
#: riser_type -> (host x, riser path, extra marks). Qualitative topology only.
TOPOLOGY = {
    "catenary": (70, "M70 46 C80 150 170 210 360 210", ""),
    "lazy_wave": (70, _LAZY + " C255 120 260 210 360 210", _BUOY),
    "steep_wave": (70, _LAZY + " C270 120 300 150 300 202", _BUOY + _BASE),
    "pliant_wave": (70, _LAZY + _TETHERED, _BUOY + _TETHER),
    "lazy_s": (70, _ARCH + " C260 118 280 210 360 210", _MIDWATER),
    "steep_s": (70, _ARCH + " C250 118 290 140 300 202", _MIDWATER + _BASE),
    "pliant_s": (70, _ARCH + _TETHERED, _MIDWATER + _TETHER),
    "tower_jumper": (70, "M70 46 C90 140 290 140 330 64", '<rect x="330" y="60" width="16" height="150"/>'),
    "drilling": (210, "M210 46 L210 186", '<rect x="200" y="186" width="20" height="24"/>'),
    "running_bop": (210, "M210 46 L210 120", '<rect x="200" y="120" width="20" height="24"/>'),
}


def _svg(row: dict) -> str:
    host, path, marks = TOPOLOGY[row["riser_type"]]
    cid, depth = row["config_id"], row["water_depth_m"]
    return "".join([
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 420 240" width="420" height="240" '
        f'role="img" aria-labelledby="t-{cid}" data-topology="{row["riser_type"]}">',
        f'<title id="t-{cid}">{cid} elevation schematic, not to scale</title>\n',
        '<g fill="none" stroke="currentColor" stroke-width="2">',
        '<path d="M10 40 L410 40" stroke-dasharray="8 4"/><path d="M10 210 L410 210"/>',
        f'<path d="M{host - 30} 34 L{host + 30} 34 L{host + 22} 50 L{host - 22} 50 Z"/>',
        f'<path class="riser" d="{path}"/>{marks}',
        '<path d="M395 40 L395 210 M389 40 L401 40 M389 210 L401 210" stroke-width="1"/>',
        "</g>\n",
        '<g fill="currentColor" stroke="none" font-family="sans-serif" font-size="12">',
        '<text x="12" y="20">not to scale; qualitative topology</text>',
        '<text x="290" y="34">sea surface</text><text x="12" y="226">seabed</text>',
        f'<text class="depth" x="385" y="125" text-anchor="middle" transform="rotate(-90 385 125)">{depth} m</text>',
        "</g>",
        "</svg>",
    ])


def _figure(number: int, selection: dict, row: dict) -> str:
    doc = build_tables._example_document(selection["example"])
    line = build_tables._named(doc["Lines"], selection["line"])
    bare = build_tables._named(doc["LineTypes"], selection["bare_type"])
    if row["riser_type"] != selection["riser_type"]:
        raise ValueError("catalogue riser_type differs from sources.yml")
    connections = next(values for columns, values in line.items() if columns.startswith("Connection,"))
    line_extent = ""
    if connections[1][0] == "Arch":
        line_extent = "The selected upper line ends at the arch. A separate lower line continues to the seabed. "
    wall = f'{float(row["wt_mm"]):.3f} mm' if row["wt_mm"] else "not established"
    esc = html.escape
    caption = (
        f'Figure {number}. <code>{row["config_id"]}</code> ({row["riser_type"]}): line '
        f'{esc(line["Name"])}, bare section {esc(bare["Name"])}. {line_extent}Catalogue water depth '
        f'{row["water_depth_m"]} m, OD {row["od_mm"]} mm, wall {wall}. '
        f'Source: <code>{esc(row["source_path"])}</code>.')
    return (f'<figure id="{row["config_id"]}">\n{_svg(row)}\n'
            f"<figcaption>{caption}</figcaption>\n</figure>")


def render() -> bytes:
    spec = yaml.safe_load(build_tables.SPEC_PATH.read_text())
    with CATALOG.open(newline="", encoding="utf-8") as fh:
        rows = {r["config_id"]: r for r in csv.DictReader(fh)}
    figures = [_figure(n, sel, rows[sel["config_id"]])
               for n, sel in enumerate(spec["public_example_configs"], start=1)]
    page = [
        "<!doctype html>", '<html lang="en">', "<head>", '<meta charset="utf-8">',
        "<title>Public example riser elevation schematics</title>",
        "<style>figure {margin: 2em 0;} svg {max-width: 100%; height: auto;}</style>",
        "</head>", "<body>", "<h1>Public example riser elevation schematics</h1>",
        "<p>One schematic per <code>orcaflex_public_example</code> row of "
        "<code>data/riser_database/config_catalog.csv</code> (issue 3955). Shapes show "
        "normalized qualitative topology for the row's riser type; they are not solved "
        "equilibrium geometry and are not to scale. Depth, OD and wall labels are the "
        "catalogue values. Wall thickness is not established for <code>General</code> "
        "line types. These rows are catalogue references, not qualified engineering "
        "inputs.</p>",
        *figures,
        "<p>Regenerate the page with <code>PYTHONPATH=src python "
        "scripts/riser_database/build_public_example_elevations.py</code>. "
        "Add <code>--check</code> to check for drift.</p>",
        "</body>", "</html>", "",
    ]
    return "\n".join(page).encode("utf-8")


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="compare output without writing")
    args = parser.parse_args(argv)
    raw = render()
    if args.check:
        stale = not OUT_PATH.is_file() or OUT_PATH.read_bytes() != raw
        if stale:
            print(f"stale output: {OUT_PATH.name}", file=sys.stderr)
        return int(stale)
    OUT_PATH.write_bytes(raw)
    print(f"{OUT_PATH.name}: {raw.count(b'<figure ')} figures")
    return 0


if __name__ == "__main__":
    sys.exit(main())
