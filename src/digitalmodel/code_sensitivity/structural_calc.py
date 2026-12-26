"""One-page structural calculation on the calculation-report template (#6791, builds on #5698).

Page 1: answer, governing case, utilisation table (code and FE side by side, with standard, edition
and clause) and a blank sign-off. Appendix: inputs, model, mesh convergence, equilibrium and other
checks, twin comparison, excluded peaks and run receipts. Missing evidence reads "missing".
The page computes no utilisation; it reports the values and statuses it is given.
"""
from __future__ import annotations

import math
import numbers
from dataclasses import dataclass
from pathlib import Path
from typing import Sequence

from digitalmodel.reporting import ReportRenderer
from .report import _CSS, _esc, _table, fmt_number

STATUSES = ("PASS", "FAIL", "NOT_EVALUATED")
MISSING = "missing"
PAGE1_ROWS = 12  # rows on page 1 so that it prints on one A4 page; the rest go to the appendix


def _util(name, value):
    if value is None:
        return None
    if isinstance(value, bool) or not isinstance(value, numbers.Real) or not math.isfinite(value) or value < 0:
        raise ValueError(f"{name} utilisation must be a finite number >= 0 or None, got {value!r}")
    return float(value)


def _text(value):
    return value if isinstance(value, str) and value.strip() else None


def _shown(value):
    """Text for a free field: None, NaN, pandas NA/NaT and blank text read "missing"; 0 reads "0"."""
    if value is None or type(value).__name__ in ("NAType", "NaTType"):
        return MISSING
    if isinstance(value, numbers.Real) and not isinstance(value, bool) and math.isnan(value):
        return MISSING
    text = str(value)
    return text if text.strip() else MISSING


@dataclass(frozen=True)
class Check:
    """One check of one load case. ``status`` comes from the acceptance stage (#6789)."""
    load_case: str
    check: str
    standard: str | None
    edition: str | None
    clause: str | None
    code: float | None = None
    fe: float | None = None
    status: str = "NOT_EVALUATED"

    def __post_init__(self):
        object.__setattr__(self, "code", _util("code", self.code))
        object.__setattr__(self, "fe", _util("FE", self.fe))
        if self.status not in STATUSES:
            raise ValueError(f"status must be one of {STATUSES}, got {self.status!r}")
        if not (_text(self.load_case) and _text(self.check)):
            raise ValueError("a check needs a load case and a name")
        if self.status == "PASS":
            if self.governing is None or self.governing > 1.0:
                raise ValueError("PASS needs a utilisation of at most 1")
            if not all(_text(v) for v in (self.standard, self.edition, self.clause)):
                raise ValueError("PASS needs the standard, edition and clause")

    @property
    def governing(self):
        values = [v for v in (self.code, self.fe) if v is not None]
        return max(values) if values else None


@dataclass(frozen=True)
class Exclusion:
    """A singular peak left out of the check, with its written reason."""
    location: str
    value_mpa: float
    reason: str

    def __post_init__(self):
        if not (_text(self.location) and _text(self.reason)):
            raise ValueError("an excluded peak needs a location and a written reason")
        _util("excluded peak", self.value_mpa)


@dataclass(frozen=True)
class Receipt:
    """Run receipt (#6786); a None field is reported as missing."""
    load_case: str
    deck_sha256: str | None
    solver_version: str | None
    wall_time_s: float | None

    def __post_init__(self):
        if not _text(self.load_case):
            raise ValueError("a receipt needs a load case")
        object.__setattr__(self, "wall_time_s", _util("wall time", self.wall_time_s))


def overall_status(checks: Sequence[Check]) -> str:
    """FAIL if any check fails, else NOT_EVALUATED if any is not evaluated, else PASS.

    No checks at all (for example an empty load-case group) is NOT_EVALUATED, never PASS.
    """
    statuses = {c.status for c in checks}
    return next((s for s in ("FAIL", "NOT_EVALUATED", "PASS") if s in statuses), "NOT_EVALUATED")


def _u(value):
    return MISSING if value is None else fmt_number(value)


def _ref(c):
    return ", ".join("not established" if _shown(v) == MISSING else str(v)
                     for v in (c.standard, c.edition, c.clause))


def _rows(checks):
    return [(c.load_case, c.check, _u(c.code), _u(c.fe), _ref(c), c.status) for c in checks]


def _section(title, table, caption):
    table = tuple(table) if table is not None else ()
    if len(table) < 2:  # no table, or headers with no rows: the evidence is missing
        return [f"<h2>{_esc(title)}</h2>", f"<p>{_esc(title)}: missing.</p>"]
    return [f"<h2>{_esc(title)}</h2>", _table(table[0], table[1:]), f'<p class="caption">{_esc(caption)}</p>']


def render_structural_calc(title: str, checks: Sequence[Check], *, drawing_revision=None, load_source=None,
                           inputs=None, model=None, convergence=None, equilibrium=None, twin=None,
                           exclusions=(), receipts=()) -> str:
    """Render the one-page calculation and its appendix as HTML.

    Tables (``inputs``, ``convergence``, ``equilibrium``, ``twin``) are ``(headers, *rows)`` tuples
    of text. Sign-off fields are always empty; there is intentionally no author/date API.
    """
    if not isinstance(checks, (list, tuple)) or not checks:
        raise ValueError("at least one check is required")
    if any(not isinstance(c, Check) for c in checks):
        raise TypeError("checks must be Check instances")
    exclusions = tuple(exclusions) if exclusions is not None else ()  # a generator is read once only
    receipts = tuple(receipts) if receipts is not None else ()
    if any(not isinstance(e, Exclusion) for e in exclusions) or any(not isinstance(r, Receipt) for r in receipts):
        raise TypeError("exclusions and receipts must be Exclusion and Receipt instances")
    status = overall_status(checks)
    valued = [c for c in checks if c.governing is not None]
    gov = max(valued, key=lambda c: c.governing) if valued else None
    answer = f"Answer: {status}. "
    answer += (f"Governing: {gov.load_case}, {gov.check}, utilisation {fmt_number(gov.governing)} "
               f"({_ref(gov)}). " if gov else "No utilisation is established. ")
    for s in ("FAIL", "NOT_EVALUATED"):
        named = [f"{c.load_case}, {c.check}" for c in checks if c.status == s]
        if named:
            more = f"; and {len(named) - 5} more in the table" if len(named) > 5 else ""
            answer += f"{s} ({len(named)} of {len(checks)}): " + "; ".join(named[:5]) + more + ". "
    rank = {"FAIL": 0, "NOT_EVALUATED": 1, "PASS": 2}
    ordered = sorted(checks, key=lambda c: (rank[c.status], -(c.governing or 0.0)))
    head = ("Load case", "Check", "Code util.", "FE util.", "Standard, edition, clause", "Status")
    front = ['<section class="summary">', f"<h1>{_esc(title)}</h1>",
             '<p class="meta">Structural calculation · code and FE utilisations side by side, not forced to agree</p>',
             f'<p class="answer"><b>{_esc(answer.strip())}</b></p>', "<h2>Utilisation</h2>",
             _table(head, _rows(ordered[:PAGE1_ROWS])),
             f'<p class="caption">{len(checks)} checks, failed and not evaluated first, then by utilisation'
             + (f"; {len(checks) - PAGE1_ROWS} more in the appendix" if len(checks) > PAGE1_ROWS else "")
             + ".</p>",
             '<div class="signoff"><h2>Sign-off</h2>',
             _table(("Prepared", "Checked", "Approved", "Date"), [("", "", "", "")]), "</div></section>"]
    app = ['<section class="appendix"><h1>Appendix</h1>', "<h2>Inputs</h2>",
           f"<p>Drawing revision: {_esc(_shown(drawing_revision))}. Load source: {_esc(_shown(load_source))}.</p>"]
    app += _section("Input values", inputs, "Inputs as supplied.")[1:]
    app += ["<h2>Model</h2>", f"<p>Model: {_esc(_shown(model))}.</p>"]
    app += _section("Mesh and convergence", convergence, "Mesh ladder as supplied.")
    app += _section("Equilibrium and other checks", equilibrium, "Gate results as supplied.")
    app += _section("Twin comparison", twin, "Tolerances fixed before the run.")
    if len(checks) > PAGE1_ROWS:
        app += ["<h2>All checks</h2>", _table(head, _rows(ordered))]
    app += ["<h2>Excluded peaks</h2>",
            _table(("Location", "Value (MPa)", "Reason"), [(e.location, fmt_number(e.value_mpa), e.reason)
                                                           for e in exclusions]) if exclusions
            else "<p>No peak is excluded.</p>", "<h2>Run receipts</h2>"]
    app.append(_table(("Load case", "Deck SHA-256", "Solver version", "Wall time (s)"),
                      [(r.load_case, _shown(r.deck_sha256), _shown(r.solver_version), _u(r.wall_time_s))
                       for r in receipts]) if receipts else "<p>Run receipts: missing.</p>")
    app.append("</section>")
    return ReportRenderer().render_html(front + app, title=_esc(title), css=_CSS)


def write_structural_calc(path, *args, pdf="auto", **kwargs):
    """Write the HTML and, when a renderer is available, the PDF beside it; return the PDF status."""
    from digitalmodel.reporting.pdf import render_pdf
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(render_structural_calc(*args, **kwargs), encoding="utf-8", newline="\n")
    return render_pdf(path, path.with_suffix(".pdf"), mode=pdf)
