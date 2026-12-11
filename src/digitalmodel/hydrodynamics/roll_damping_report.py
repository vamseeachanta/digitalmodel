"""Charts and self-contained HTML for roll damping reports and project notes.

Dependency-free SVG chart helpers (horizontal bars, signed deviation bars with
verdict bands, line charts) and a Markdown-to-HTML page builder shared by the
generic roll damping report and the project notes built on
:mod:`digitalmodel.hydrodynamics.roll_damping_screening`.

In the Markdown, ``{{FIG:name}}`` places a figure and ``[[G]]``, ``[[A]]``,
``[[R]]`` place a three-colour verdict tag (green, amber, red) with its word,
so colour never carries the meaning alone.

A project note is built from its screening input (the ``report`` section
defines the figures from result paths), the screening results and the note
text::

    python -m digitalmodel.hydrodynamics.roll_damping_report input.yml results.json note.md --out note.html

Page building needs the ``markdown`` package (``pip install markdown``); the
chart helpers do not.
"""

from __future__ import annotations

import argparse
import html
import json
import math
import re
from pathlib import Path
from typing import Any, Callable, Mapping, Optional, Sequence

STYLE = """
<style>
.sv-bg{fill:var(--surface,#fcfcfb)}
.sv-ink{fill:var(--ink,#0b0b0b);font:12px system-ui,-apple-system,Segoe UI,sans-serif}
.sv-muted{fill:var(--ink2,#52514e);font:11px system-ui,-apple-system,Segoe UI,sans-serif}
.sv-grid{stroke:var(--grid,#e4e3df);stroke-width:1}
.sv-axis{stroke:var(--ink2,#52514e);stroke-width:1}
.sv-s1{fill:var(--s1,#2a78d6)} .sv-s2{fill:var(--s2,#eb6834)} .sv-s3{fill:var(--s3,#1baf7a)} .sv-s4{fill:var(--s4,#6250d6)}
.sv-l1{stroke:var(--s1,#2a78d6);fill:none;stroke-width:2} .sv-l2{stroke:var(--s2,#eb6834);fill:none;stroke-width:2}
.sv-l3{stroke:var(--s3,#1baf7a);fill:none;stroke-width:2} .sv-l4{stroke:var(--s4,#6250d6);fill:none;stroke-width:2}
.sv-dash{stroke-dasharray:5 4}
.sv-good{fill:#0ca30c} .sv-warn{fill:#fab219} .sv-crit{fill:#d03b3b}
.sv-band{fill:var(--s3,#1baf7a);opacity:.14}
.sv-gband{fill:#0ca30c;opacity:.10} .sv-aband{fill:#fab219;opacity:.12}
</style>"""

VCLS = {"green": "sv-good", "amber": "sv-warn", "red": "sv-crit"}

CSS = """
:root{--surface:#fcfcfb;--bg:#ffffff;--ink:#0b0b0b;--ink2:#52514e;--grid:#e4e3df;--rule:#d9d8d3;--s1:#2a78d6;--s2:#eb6834;--s3:#1baf7a;--s4:#6250d6;--hull:#cde2fb;--link:#1c5cab;--code:#f2f1ee}
@media (prefers-color-scheme: dark){:root:not([data-theme="light"]){--surface:#1a1a19;--bg:#121211;--ink:#f0efec;--ink2:#c3c2b7;--grid:#383835;--rule:#444440;--s1:#3987e5;--s2:#d95926;--s3:#199e70;--s4:#9085e9;--hull:#184f95;--link:#86b6ef;--code:#262624}}
:root[data-theme="dark"]{--surface:#1a1a19;--bg:#121211;--ink:#f0efec;--ink2:#c3c2b7;--grid:#383835;--rule:#444440;--s1:#3987e5;--s2:#d95926;--s3:#199e70;--s4:#9085e9;--hull:#184f95;--link:#86b6ef;--code:#262624}
body{background:var(--bg);color:var(--ink);font:15px/1.55 system-ui,-apple-system,Segoe UI,sans-serif;margin:0}
main{max-width:1000px;margin:0 auto;padding:24px 16px 64px}
h1{font-size:1.6rem;line-height:1.25} h2{font-size:1.25rem;margin-top:2.2rem;border-bottom:1px solid var(--rule);padding-bottom:4px} h3{font-size:1.05rem;margin-top:1.4rem} h4{font-size:.98rem}
a{color:var(--link)} code{background:var(--code);padding:1px 4px;border-radius:3px;font-size:.9em}
table{border-collapse:collapse;width:100%;font-size:13px;margin:8px 0;display:block;overflow-x:auto} th,td{border:1px solid var(--rule);padding:5px 7px;vertical-align:top;text-align:left}
th{background:var(--code)}
blockquote{margin:8px 0;padding:6px 12px;border-left:3px solid var(--rule);color:var(--ink2)}
p em:only-child{color:var(--ink2);font-size:13px}
figure{margin:12px 0} .pair{display:flex;flex-wrap:wrap;gap:12px} .pair svg{flex:1 1 380px}
.v{display:inline-block;padding:0 6px;border-radius:4px;font-weight:600;font-size:12px;white-space:nowrap}
.v-g{background:#0ca30c;color:#fff} .v-a{background:#fab219;color:#0b0b0b} .v-r{background:#d03b3b;color:#fff}
.note{font-size:13px;color:var(--ink2)}
"""


def esc(t: Any) -> str:
    return html.escape(str(t))


def svg_open(w: float, h: float, label: str) -> list[str]:
    return [
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {w} {h}" width="100%" '
        f'role="img" aria-label="{esc(label)}" style="max-width:{w}px">',
        STYLE,
        f'<rect class="sv-bg" x="0" y="0" width="{w}" height="{h}"/>',
    ]


def nice_ticks(lo: float, hi: float, n: int = 5) -> list[float]:
    raw = (hi - lo) / n
    mag = 10 ** math.floor(math.log10(raw))
    step = min((s * mag for s in (1, 2, 2.5, 5, 10) if s * mag >= raw), default=mag * 10)
    v = math.floor(lo / step) * step
    out = []
    while v <= hi + 1e-9:
        out.append(round(v, 10))
        v += step
    return out


def hbar(rows: Sequence[tuple], title: str, xlab: str, xr: tuple[float, float], w: float = 860,
         left: float = 330, band: Optional[tuple] = None, ref_line: Optional[tuple] = None) -> str:
    """rows: (label, value, css class, tooltip). Horizontal bars from zero."""
    row_h, bar_h, top = 30, 16, 40
    h = top + len(rows) * row_h + 44
    out = svg_open(w, h, title)
    X = lambda v: left + (v - xr[0]) / (xr[1] - xr[0]) * (w - left - 40)  # noqa: E731
    out.append(f'<text class="sv-ink" x="12" y="20" font-weight="600">{esc(title)}</text>')
    bottom = top + len(rows) * row_h
    if band:
        lo, hi, name = band
        out.append(f'<rect class="sv-band" x="{X(lo):.1f}" y="{top}" width="{X(hi) - X(lo):.1f}" height="{bottom - top}"><title>{esc(name)}</title></rect>')
        out.append(f'<text class="sv-muted" x="{X(lo) + 4:.1f}" y="{top - 4}">{esc(name)}</text>')
    for t in nice_ticks(*xr, 6):
        if xr[0] <= t <= xr[1]:
            out.append(f'<line class="sv-grid" x1="{X(t):.1f}" y1="{top}" x2="{X(t):.1f}" y2="{bottom}"/>')
            out.append(f'<text class="sv-muted" x="{X(t):.1f}" y="{bottom + 14}" text-anchor="middle">{t:g}</text>')
    out.append(f'<line class="sv-axis" x1="{X(0):.1f}" y1="{top}" x2="{X(0):.1f}" y2="{bottom}"/>')
    if ref_line:
        v, name = ref_line
        out.append(f'<line class="sv-axis sv-dash" x1="{X(v):.1f}" y1="{top}" x2="{X(v):.1f}" y2="{bottom}"/>')
        out.append(f'<text class="sv-muted" x="{X(v) + 4:.1f}" y="{bottom - 4}">{esc(name)}</text>')
    for i, (label, v, cls, tip) in enumerate(rows):
        yc = top + i * row_h + row_h / 2
        out.append(f'<text class="sv-ink" x="{left - 8}" y="{yc + 4:.1f}" text-anchor="end">{esc(label)}</text>')
        x1, x2 = sorted((X(0), X(max(xr[0], min(xr[1], v)))))
        out.append(f'<rect class="{cls}" x="{x1:.1f}" y="{yc - bar_h / 2:.1f}" width="{max(x2 - x1, 1):.1f}" height="{bar_h}" rx="3"><title>{esc(tip)}</title></rect>')
        tx = X(max(xr[0], min(xr[1], v))) + (6 if v >= 0 else -6)
        out.append(f'<text class="sv-muted" x="{tx:.1f}" y="{yc + 4:.1f}" text-anchor="{"start" if v >= 0 else "end"}">{v:+.1f}</text>'
                   if xr[0] < 0 else f'<text class="sv-muted" x="{tx:.1f}" y="{yc + 4:.1f}">{v:.1f}</text>')
    out.append(f'<text class="sv-muted" x="{(X(xr[0]) + X(xr[1])) / 2:.1f}" y="{bottom + 32}" text-anchor="middle">{esc(xlab)}</text>')
    out.append("</svg>")
    return "\n".join(out)


def deviation_chart(rows: Sequence[tuple], title: str, green: float, amber: float,
                    xr: tuple[float, float] = (-100, 100), one_sided: bool = False) -> str:
    """Signed deviation bars coloured by verdict, with the green and amber bands shaded.

    rows: (label, deviation %, colour) with colour one of green, amber, red.
    """
    row_h, bar_h, top, left, w = 30, 16, 44, 400, 860
    h = top + len(rows) * row_h + 46
    out = svg_open(w, h, title)
    X = lambda v: left + (v - xr[0]) / (xr[1] - xr[0]) * (w - left - 40)  # noqa: E731
    bottom = top + len(rows) * row_h
    out.append(f'<text class="sv-ink" x="12" y="20" font-weight="600">{esc(title)}</text>')
    lo_a, lo_g = (xr[0], xr[0]) if one_sided else (-amber, -green)
    out.append(f'<rect class="sv-aband" x="{X(lo_a):.1f}" y="{top}" width="{X(amber) - X(lo_a):.1f}" height="{bottom - top}"/>')
    out.append(f'<rect class="sv-gband" x="{X(lo_g):.1f}" y="{top}" width="{X(green) - X(lo_g):.1f}" height="{bottom - top}"/>')
    legend = (f"one-sided: green at or below the measured total or up to {green:g} % above, amber up to {amber:g} % above"
              if one_sided else f"green within ±{green:g} %, amber within ±{amber:g} %")
    out.append(f'<text class="sv-muted" x="{X(0):.1f}" y="{top - 6}" text-anchor="middle">{legend}</text>')
    for t in nice_ticks(*xr, 8):
        if xr[0] <= t <= xr[1]:
            out.append(f'<line class="sv-grid" x1="{X(t):.1f}" y1="{top}" x2="{X(t):.1f}" y2="{bottom}"/>')
            out.append(f'<text class="sv-muted" x="{X(t):.1f}" y="{bottom + 14}" text-anchor="middle">{t:g}</text>')
    out.append(f'<line class="sv-axis" x1="{X(0):.1f}" y1="{top}" x2="{X(0):.1f}" y2="{bottom}"/>')
    for i, (label, dev, colour) in enumerate(rows):
        yc = top + i * row_h + row_h / 2
        shown = max(xr[0], min(xr[1], dev))
        out.append(f'<text class="sv-ink" x="{left - 8}" y="{yc + 4:.1f}" text-anchor="end">{esc(label)}</text>')
        x1, x2 = sorted((X(0), X(shown)))
        out.append(f'<rect class="{VCLS[colour]}" x="{x1:.1f}" y="{yc - bar_h / 2:.1f}" width="{max(x2 - x1, 1.5):.1f}" height="{bar_h}" rx="3"><title>{esc(label)}: {dev:+.1f} % ({colour})</title></rect>')
        clipped = " (off scale)" if shown != dev else ""
        word = {"green": "Green", "amber": "Amber", "red": "Red"}[colour]
        tx = X(shown) + (6 if dev >= 0 else -6)
        if abs(shown) > 0.45 * max(abs(xr[0]), abs(xr[1])):
            tx = X(shown) - (6 if dev >= 0 else -6)
            anchor = "end" if dev >= 0 else "start"
            out.append(f'<text class="sv-ink" x="{tx:.1f}" y="{yc + 4:.1f}" text-anchor="{anchor}" style="fill:#fff">{dev:+.0f} %{clipped}</text>')
            out.append(f'<text class="sv-muted" x="{w - 4}" y="{yc + 4:.1f}" text-anchor="end">{word}</text>')
        else:
            anchor = "start"
            if dev < 0:
                tx = X(0) + 6  # label right of the zero line, clear of the row labels
            out.append(f'<text class="sv-muted" x="{tx:.1f}" y="{yc + 4:.1f}" text-anchor="{anchor}">{dev:+.1f} % {word}</text>')
    out.append(f'<text class="sv-muted" x="{(X(xr[0]) + X(xr[1])) / 2:.1f}" y="{bottom + 34}" text-anchor="middle">Deviation of the calculated value from the reference (%)</text>')
    out.append("</svg>")
    return "\n".join(out)


def line_chart(series: Sequence[tuple], xlab: str, ylab: str, title: str, xr: tuple[float, float],
               yr: tuple[float, float], w: float = 420, h: float = 300, band: Optional[tuple] = None) -> str:
    """series: (name, [(x, y), ...], colour index 1-4, dashed, label y offset)."""
    left, right, top, bottom = 56, 16, 34, 48
    out = svg_open(w, h, title)
    X = lambda v: left + (v - xr[0]) / (xr[1] - xr[0]) * (w - left - right)  # noqa: E731
    Y = lambda v: h - bottom - (v - yr[0]) / (yr[1] - yr[0]) * (h - top - bottom)  # noqa: E731
    out.append(f'<text class="sv-ink" x="{left}" y="18" font-weight="600">{esc(title)}</text>')
    if band:
        lo, hi, name = band
        out.append(f'<rect class="sv-band" x="{left}" y="{Y(hi):.1f}" width="{w - left - right}" height="{Y(lo) - Y(hi):.1f}"><title>{esc(name)}</title></rect>')
        out.append(f'<text class="sv-muted" x="{left + 6}" y="{Y(lo) - 6:.1f}">{esc(name)}</text>')
    for t in nice_ticks(*yr, 5):
        if yr[0] <= t <= yr[1]:
            out.append(f'<line class="sv-grid" x1="{left}" y1="{Y(t):.1f}" x2="{w - right}" y2="{Y(t):.1f}"/>')
            out.append(f'<text class="sv-muted" x="{left - 6}" y="{Y(t) + 4:.1f}" text-anchor="end">{t:g}</text>')
    for t in nice_ticks(*xr, 5):
        if xr[0] <= t <= xr[1]:
            out.append(f'<text class="sv-muted" x="{X(t):.1f}" y="{h - bottom + 16}" text-anchor="middle">{t:g}</text>')
    out.append(f'<line class="sv-axis" x1="{left}" y1="{h - bottom}" x2="{w - right}" y2="{h - bottom}"/>')
    out.append(f'<text class="sv-muted" x="{(left + w - right) / 2:.1f}" y="{h - 10}" text-anchor="middle">{esc(xlab)}</text>')
    out.append(f'<text class="sv-muted" transform="translate(14 {(top + h - bottom) / 2:.1f}) rotate(-90)" text-anchor="middle">{esc(ylab)}</text>')
    for name, pts, cls, dash, lab_dy in series:
        d = " ".join(f"{'M' if i == 0 else 'L'}{X(a):.1f},{Y(b):.1f}" for i, (a, b) in enumerate(pts))
        out.append(f'<path class="sv-l{cls}{" sv-dash" if dash else ""}" d="{d}"/>')
        for a, b in pts:
            out.append(f'<circle class="sv-s{cls}" cx="{X(a):.1f}" cy="{Y(b):.1f}" r="4"><title>{esc(name)}: {a:g} -> {b:.2f}</title></circle>')
        a, b = pts[-1]
        out.append(f'<text class="sv-ink" x="{X(a) - 4:.1f}" y="{Y(b) + lab_dy:.1f}" text-anchor="end">{esc(name)}</text>')
    out.append("</svg>")
    return "\n".join(out)


# --------------------------------------------------------------------------
# Page
# --------------------------------------------------------------------------
def render_html(text: str, figures: Mapping[str, Callable[[], str]], title: str) -> str:
    """Markdown with ``{{FIG:name}}`` and verdict tags to a self-contained HTML page."""
    try:
        import markdown
    except ImportError as exc:  # pragma: no cover - depends on the environment
        raise ImportError("building the HTML page needs the 'markdown' package (pip install markdown)") from exc
    figs = {}

    def place(m):
        key = m.group(1)
        if key not in figures:
            raise KeyError(f"figure {key!r} is placed in the text but not defined; defined: {sorted(figures)}")
        figs[key] = figures[key]()
        return f"\n\nFIGPLACE{key}END\n\n"

    text = re.sub(r"\{\{FIG:(\w+)\}\}", place, text)
    body = markdown.markdown(text, extensions=["tables", "sane_lists", "attr_list"])
    for key, svg in figs.items():
        body = body.replace(f"<p>FIGPLACE{key}END</p>", f"<figure>{svg}</figure>")
    body = (body.replace("[[G]]", '<span class="v v-g">Green</span>')
                .replace("[[A]]", '<span class="v v-a">Amber</span>')
                .replace("[[R]]", '<span class="v v-r">Red</span>'))
    return (f'<!doctype html>\n<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">\n'
            f"<title>{esc(title)}</title>\n<style>{CSS}</style></head><body class=\"hs-doc\"><main>\n{body}\n</main></body></html>\n")


def build(md_path: Path, out_path: Path, figures: Mapping[str, Callable[[], str]], title: str) -> str:
    """Write the HTML page of ``md_path`` to ``out_path`` and return it."""
    page = render_html(Path(md_path).read_text(encoding="utf-8"), figures, title)
    Path(out_path).write_text(page, encoding="utf-8", newline="\n")
    print(f"wrote {out_path} ({len(page)} bytes, {page.count('<figure>')} figures)")
    return page


# --------------------------------------------------------------------------
# Figures from a screening input's report section
# --------------------------------------------------------------------------
def lookup(results: Mapping, path: Any) -> Any:
    """Value at a dotted ``path`` of ``results`` (a number passes through).

    Keys may themselves hold dots (``rounded_bilge_sectional_pct.0.6 m``): at
    each level the longest matching key wins.
    """
    if isinstance(path, (int, float)) and not isinstance(path, bool):
        return path
    node: Any = results
    parts = str(path).split(".")
    i = 0
    while i < len(parts):
        if not isinstance(node, Mapping):
            raise KeyError(f"results path {path!r}: {'.'.join(parts[:i])!r} is not a mapping")
        for j in range(len(parts), i, -1):
            key = ".".join(parts[i:j])
            if key in node:
                node, i = node[key], j
                break
        else:
            raise KeyError(f"results path {path!r}: no {parts[i]!r}")
    return node


def _points(results: Mapping, spec: Mapping) -> list[tuple[float, float]]:
    if "points" in spec:
        return [(float(x), float(lookup(results, y))) for x, y in spec["points"]]
    mapping = lookup(results, spec["mapping"])
    return sorted((float(k), v) for k, v in mapping.items())


def figure_from_spec(spec: Mapping, results: Mapping) -> str:
    """One chart from a figure definition of the input's ``report.figures``.

    ``type: line`` takes ``series`` (each with ``name`` and either ``mapping``, a
    results path to a {x: y} mapping such as ``amplitude_sweep``, or ``points``,
    a list of [x, results path or number]); ``style`` 1-4, ``dashed``,
    ``label_dy``), ``xlabel``, ``ylabel``, ``title``, ``xrange``, ``yrange`` and
    optional ``width``, ``height``, ``band`` [lo, hi, name].
    ``type: hbar`` takes ``rows`` (each ``label``, ``value`` as a results path or
    number, ``style`` css class, ``tooltip``), ``title``, ``xlabel``, ``xrange``
    and optional ``width``, ``left``, ``band``, ``ref_line`` [value, name].
    """
    kind = spec.get("type")
    band = tuple(spec["band"]) if spec.get("band") else None
    if kind == "line":
        series = [(s["name"], _points(results, s), s.get("style", 1), bool(s.get("dashed", False)),
                   s.get("label_dy", -10)) for s in spec["series"]]
        return line_chart(series, spec["xlabel"], spec["ylabel"], spec["title"], tuple(spec["xrange"]),
                          tuple(spec["yrange"]), w=spec.get("width", 420), h=spec.get("height", 300), band=band)
    if kind == "hbar":
        rows = [(r["label"], float(lookup(results, r["value"])), r.get("style", "sv-s1"), r.get("tooltip", r["label"]))
                for r in spec["rows"]]
        ref = tuple(spec["ref_line"]) if spec.get("ref_line") else None
        return hbar(rows, spec["title"], spec["xlabel"], tuple(spec["xrange"]), w=spec.get("width", 860),
                    left=spec.get("left", 330), band=band, ref_line=ref)
    raise ValueError(f"figure type must be 'line' or 'hbar', got {kind!r}")


def figures_from_input(data: Mapping, results: Mapping) -> dict[str, Callable[[], str]]:
    figs = (data.get("report") or {}).get("figures") or {}
    return {name: (lambda s=spec: figure_from_spec(s, results)) for name, spec in figs.items()}


def build_note(data: Mapping, results: Mapping, md_path: Path, out_path: Path, title: Optional[str] = None) -> str:
    """Build a project note's HTML from its screening input, results and text."""
    title = title or (data.get("report") or {}).get("title") or data.get("title") or "Roll damping"
    return build(md_path, out_path, figures_from_input(data, results), title)


def main(argv: Optional[list[str]] = None) -> int:
    ap = argparse.ArgumentParser(description="Build a roll damping note from its input, results and text.")
    ap.add_argument("input", type=Path, help="screening input YAML (its report section)")
    ap.add_argument("results", type=Path, help="screening results JSON")
    ap.add_argument("note", type=Path, help="note Markdown with {{FIG:name}} markers")
    ap.add_argument("--out", type=Path, required=True, help="HTML to write")
    ap.add_argument("--title", default=None)
    args = ap.parse_args(argv)
    from digitalmodel.hydrodynamics.roll_damping_screening import load_input

    data = load_input(args.input)
    results = json.loads(args.results.read_text(encoding="utf-8"))
    build_note(data, results, args.note, args.out, args.title)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
