import html

def _escape(s: str) -> str:
    """Universal HTML escaping for all user-supplied string fields."""
    if s is None:
        return "N/A"
    return html.escape(str(s))

def wrap_section(anchor: str, title: str, body_html: str, empty: bool = False) -> str:
    """Wraps content in a standard section card."""
    if empty:
        return f"""
<section id="{anchor}">
  <div class="section-card section-empty">
    <h2 class="section-title">{title}</h2>
    <p class="no-data">No data available for this analysis.</p>
  </div>
</section>
"""
    return f"""
<section id="{anchor}">
  <div class="section-card">
    <h2 class="section-title">{title}</h2>
    <div class="section-body">
      {body_html}
    </div>
  </div>
</section>
"""

def build_table(headers: list[str], rows: list[list[str]]) -> str:
    """Helper to build a simple HTML table."""
    header_html = "".join([f"<th>{h}</th>" for h in headers])
    rows_html = ""
    for row in rows:
        row_cells = "".join([f"<td>{cell}</td>" for cell in row])
        rows_html += f"<tr>{row_cells}</tr>"
    
    return f"""
<table>
  <thead><tr>{header_html}</tr></thead>
  <tbody>{rows_html}</tbody>
</table>
"""


NOT_EVALUATED = "not evaluated"
# Grey for a utilisation that was not evaluated: neither the pass nor the fail colour.
NOT_EVALUATED_COLOUR = "#95a5a6"


def is_finite_number(value) -> bool:
    """True for a real, finite number (bool excluded)."""
    import math

    return (isinstance(value, (int, float)) and not isinstance(value, bool)
            and math.isfinite(value))


def number_text(value, places: int, limit=None) -> str:
    """``value`` to ``places`` decimals; more where that would read as ``limit`` (#5438).

    A missing or non-finite value reads "not evaluated".
    """
    from digitalmodel.common.limits import display_round

    if not is_finite_number(value):
        return NOT_EVALUATED
    if is_finite_number(limit):
        shown = display_round(value, places, limit)
        while places < 12 and round(value, places) != shown:
            places += 1
    return f"{value:.{places}f}"


def uc_colour(uc, within_limit=None) -> str:
    """Bar colour of a utilisation: green below 0.8, amber to 1.0, red above, grey if missing.

    ``within_limit`` is the caller's comparison (each section imports it, so the
    exact-limit probes can follow it); the shared one is used when none is given.
    """
    if within_limit is None:
        from digitalmodel.common.limits import within_limit

    if not is_finite_number(uc):
        return NOT_EVALUATED_COLOUR
    if not within_limit(0.8, uc):
        return "#27ae60"
    return "#f39c12" if within_limit(uc, 1.0) else "#e74c3c"
