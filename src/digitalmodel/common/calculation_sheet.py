"""Display saved calculation results without evaluating a design criterion.

Standard library only so the standalone YAML and cached demo writers can share
the same front page as a typed calculation report.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from html import escape
from typing import Mapping, Sequence

UNKNOWN = "not established"


def source_text(source: str | None) -> str:
    text = str(source or "").strip()
    return UNKNOWN if text.casefold() in {"", "-", "—", "n/a", "unknown", "tbd"} else text


def display_unit(unit: str) -> str:
    """Normalise typography only. Unit prefixes are case sensitive."""
    text = str(unit or "").strip().replace("^2", "²").replace("^3", "³")
    return {"": "—", "-": "—", "kg/m3": "kg/m³", "m/s2": "m/s²", "m2": "m²",
            "m3": "m³", "year": "yr", "years": "yr"}.get(text, text)


def numeric(value: object) -> bool:
    return isinstance(value, (float, int)) and not isinstance(value, bool) and math.isfinite(value)


def display_value(value, unit="", name="", limit=None) -> str:
    """Keep counts exact, at least three decimals for wall gauges, and guard limits."""
    if value is None or isinstance(value, float) and not math.isfinite(value):
        return UNKNOWN
    if not numeric(value):
        return str(value)
    quantity = name.casefold()
    if unit in {"cycles", "count", "items"} and int(value) == value:
        return str(int(value))
    if unit in {"mm", "in"} and ("thickness" in quantity or quantity == "wt"):
        shown = f"{value:.3f}"
        if math.isclose(float(shown), value, rel_tol=0.01) and (
            not numeric(limit) or value == limit or shown != f"{limit:.3f}"
        ):
            return shown
        if not numeric(limit):
            return f"{value:.4g}"
    if ("utilisation" in quantity or "utilization" in quantity
            or quantity in {"unity check", "factored damage"}):
        digits = 5
        if limit is None:
            limit = 1
    else:
        digits = 3 if "coefficient" in quantity else 4
    # A rounded value and limit must not coincide on opposite sides of a check.
    while digits < 17 and numeric(limit) and value != limit:
        if format(value, f".{digits}g") != format(limit, f".{digits}g"):
            break
        digits += 1
    return format(value, f"#.{digits}g").rstrip(".")


@dataclass(frozen=True)
class Decision:
    """The caller supplies the verdict and only comparable, same-case ratios."""

    verdict: str = UNKNOWN
    utilisation: float | None = None
    governing_check: str = UNKNOWN
    code_utilisations: Mapping[str, float | None] = field(default_factory=dict)

    def fields(self) -> dict[str, str]:
        return {
            "Verdict": self.verdict or UNKNOWN,
            "Utilisation": display_value(self.utilisation, name="Utilisation"),
            "Governing check": self.governing_check or UNKNOWN,
        }

    def spread(self) -> str:
        if len(self.code_utilisations) < 2:
            return ""
        codes = " · ".join(
            f"{code} {display_value(value, name='Utilisation')}"
            for code, value in sorted(
                self.code_utilisations.items(),
                key=lambda pair: pair[1] if numeric(pair[1]) else math.inf,
            )
        )
        return f"Code spread (utilisation) · {codes}"


def input_cells(row: Mapping) -> tuple[str, str, str, str, str]:
    unit = row.get("unit", "")
    name = row["name"]
    return (name, row.get("symbol", ""), display_value(row["value"], unit, name),
            display_unit(unit), source_text(row.get("source")))


def inputs_table(rows: Sequence[Mapping], heading="Inputs") -> str:
    symbols = any(row.get("symbol") for row in rows)
    headers = "<th>Name</th>" + ("<th>Symbol</th>" if symbols else "")
    body = []
    for row in rows:
        name, symbol, value, unit, source = map(escape, input_cells(row))
        sym = f'<td class="katex-inline">${symbol}$</td>' if symbols else ""
        body.append(f'<tr><td>{name}</td>{sym}<td class="measure">{value}</td>'
                    f'<td>{unit}</td><td>{source}</td></tr>')
    return (f'<div class="sheet-inputs"><h2>{escape(heading)}</h2><table><thead><tr>'
            f'{headers}<th>Value</th><th>Unit</th><th>Source</th></tr></thead>'
            f'<tbody>{"".join(body)}</tbody></table></div>')


def front_page(decision: Decision, inputs: Sequence[Mapping], context: str = "") -> str:
    """Keep lengthy input tables in the appendix, without clipping any row."""
    verdict = "".join(
        f'<div><span>{label}</span><strong>{escape(value)}</strong></div>'
        for label, value in decision.fields().items()
    )
    status = {"PASS": "pass", "FAIL": "fail", "NO_GO": "fail", "GO": "pass"}.get(decision.verdict, "unknown")
    lines = [f'<div class="sheet-verdict {status}">{verdict}</div>']
    if spread := decision.spread():
        lines.append(f'<p class="sheet-spread">{escape(spread)}</p>')
    if context:
        lines.append(f'<p>{escape(context)}</p>')
    # Budget roughly two wrapped lines per input on Letter or A4.
    count = 0
    for row in inputs[:10]:
        if max(map(len, input_cells(row))) > 80:
            break
        count += 1
    if count:
        lines.append(inputs_table(inputs[:count]))
    if count < len(inputs):
        lines.append('<p>Further inputs and sources appear in the appendix.</p>')
    lines.append('</div><h2 class="sheet-appendix">Appendix · Calculation details</h2>')
    if count < len(inputs):
        lines.append(inputs_table(inputs[count:], "Inputs continued" if count else "Inputs"))
    return '<div class="calculation-sheet">' + "".join(lines)


SHEET_CSS = """
.calculation-sheet,.sheet-inputs,.sheet-appendix {
  max-width:1100px; margin:1rem auto; overflow-wrap:anywhere; font-variant-numeric:tabular-nums;
}
.sheet-verdict {padding:.8em 1em; border-left:5px solid #94641f; background:#f6f3e9;
  display:flex; flex-wrap:wrap; color:#172126; line-height:1.35}
.sheet-verdict div {flex:1 1 8em; padding:.2em .5em}
.sheet-verdict div:last-child {flex:3 1 16em}
.sheet-verdict span {display:block; font-size:.8em; text-transform:uppercase;
  letter-spacing:.06em; margin-bottom:.25em}
.sheet-verdict strong {font-size:1.15em}
.calculation-sheet p {margin:.8em 0}
.sheet-verdict.pass {border-color:#14745c; background:#edf8f5}
.sheet-verdict.fail {border-color:#ae392b; background:#fff0eb}
.sheet-spread {font-weight:600; padding-bottom:.75em; border-bottom:1px solid #bdcaca}
.sheet-inputs table {width:100%; min-width:0; border-collapse:collapse}
.sheet-inputs th,.sheet-inputs td {white-space:normal; text-align:left; padding:.45em .6em;
  border-bottom:1px solid #bdcaca; vertical-align:top}
.sheet-inputs .measure {text-align:right; font-weight:600}
.sheet-appendix {border-top:2px solid #40716e; padding-top:.7em}
@media print {
  @page { margin:14mm 12mm }
  .report-header,.report-body {padding:4mm 0}
  .report-header {background:white; color:#172126}
  .report-header h1 {font-size:16pt}
  .report-header .meta,.report-header .case-badge {margin-top:2mm; opacity:1; color:#172126}
  .doc .hero .wrap {padding-top:4mm; padding-bottom:4mm}
  .doc .hero h1 {font-size:18pt}
  .calculation-sheet,.sheet-inputs,.sheet-inputs table {font-size:10pt; line-height:1.25; margin:3mm auto}
  .sheet-inputs h2 {font-size:12pt; margin:3mm 0}
  .sheet-inputs td,.sheet-inputs th {padding:1.25mm}
  .sheet-appendix {break-before:page; page-break-before:always; margin-top:0}
  h2,h3 {break-after:avoid}
  thead {display:table-header-group}
  tr,.sheet-verdict,.sheet-spread {break-inside:avoid}
}
"""
