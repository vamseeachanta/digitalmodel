# ABOUTME: HTML report builders for the unified parametric study coordinator (WRK-256)
# ABOUTME: Generates self-contained HTML pages for wall-thickness, fatigue, and combined studies

"""
Parametric Study HTML Report Builders
======================================

Private module — imported by :mod:`digitalmodel.structural.parametric_coordinator`.
Provides self-contained HTML generation for wall-thickness, fatigue, OrcaFlex
campaign, and combined study results.
"""

from __future__ import annotations

from typing import TYPE_CHECKING

import numpy as np
import pandas as pd

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import non_negative, positive
from digitalmodel.reporting.display import NOT_EVALUATED, format_result_table

if TYPE_CHECKING:
    from digitalmodel.structural.parametric_coordinator import StudyResult

# ---------------------------------------------------------------------------
# Shared constants
# ---------------------------------------------------------------------------

_SHARED_CSS = (
    "body{font-family:Arial,sans-serif;margin:20px}"
    "h1{color:#2c3e50}"
    "h2{color:#34495e;margin-top:30px}"
    ".result-table{border-collapse:collapse;width:100%}"
    ".result-table th,.result-table td{border:1px solid #ddd;padding:6px;text-align:right}"
    ".result-table th{background:#4472C4;color:#fff}"
)

_WT_DISPLAY_COLUMNS = [
    "wall_thickness_mm", "outer_diameter_mm", "grade",
    "internal_pressure_MPa", "external_pressure_MPa",
    "max_utilisation", "governing_check", "is_safe",
]


# ---------------------------------------------------------------------------
# Public builders
# ---------------------------------------------------------------------------

def _utilisation(value):
    try:
        return non_negative("max_utilisation", value)
    except (TypeError, ValueError):
        return None


def _wall_verdict(ratio, flag):
    """A PASS needs both a valid utilisation and an explicit affirmative verdict."""
    if isinstance(flag, (bool, np.bool_)) and not flag:
        return False
    if ratio is None:
        return None
    if not within_limit(ratio, 1.0):
        return False
    return True if isinstance(flag, (bool, np.bool_)) else None


def _wall_row(row):
    """Reconcile the displayed summary with the supplied sweep inputs and checks."""
    ratio = _utilisation(row.get("max_utilisation"))
    check = row.get("governing_check")
    complete = ratio is not None
    for name, value in row.items():
        if isinstance(name, str) and name.startswith("util_"):
            number = _utilisation(value)
            if number is None:
                complete = False
            elif ratio is None or number > ratio:
                ratio, check = number, name.removeprefix("util_")
    verdict = _wall_verdict(ratio, row.get("is_safe"))
    if verdict is True:
        try:
            wall = positive("wall", row["wall_thickness_mm"]) if "wall_thickness_mm" in row else None
            if "outer_diameter_mm" in row:
                diameter = positive("diameter", row["outer_diameter_mm"])
                if wall is not None and wall >= diameter / 2:
                    complete = False
            for pressure in ("internal_pressure_MPa", "external_pressure_MPa"):
                if pressure in row:
                    non_negative(pressure, row[pressure])
        except (TypeError, ValueError):
            complete = False
        if not complete:
            verdict = None
    return ratio, check, verdict


def build_wt_html(df: pd.DataFrame, title: str) -> str:
    """Render a wall sweep DataFrame with a nonblank title.

    Display and util_* columns must be unique. PASS requires a boolean True
    and finite nonnegative summary and check ratios within the limit. Supplied
    pressures must be finite and nonnegative, dimensions finite and positive,
    and the bore positive when both dimensions are present.
    """
    if not isinstance(df, pd.DataFrame):
        raise TypeError("df must be a pandas DataFrame")
    if not isinstance(title, str) or not title.strip():
        raise ValueError("title must be nonblank text")

    # A record can hold only one value per name. Ignore unrelated metadata.
    df = df.loc[:, [
        isinstance(name, str) and (name in _WT_DISPLAY_COLUMNS or name.startswith("util_"))
        for name in df.columns
    ]]
    if not df.columns.is_unique:
        duplicate = df.columns[df.columns.duplicated()][0]
        raise ValueError(f"Duplicate wall column {duplicate!r}")

    table_html = ""
    if not df.empty:
        cols = [c for c in _WT_DISPLAY_COLUMNS if c in df.columns]
        shown = df[cols].copy()
        ratios, checks, verdicts = zip(*map(_wall_row, df.to_dict("records")))
        if "max_utilisation" in shown:
            shown["max_utilisation"] = ratios
        if "governing_check" in shown:
            shown["governing_check"] = checks
        if "is_safe" in shown:
            shown["is_safe"] = verdicts
        # Utilisation keeps the digits that separate it from the limit beside a
        # FAIL; the verdict reads PASS/FAIL; missing reads "not evaluated" (#5438).
        table_html = format_result_table(shown, digits=4).to_html(
            index=False, float_format="{:.4f}".format, classes="result-table",
            na_rep=NOT_EVALUATED,
        )

    return (
        f"<!DOCTYPE html><html><head><title>{title}</title>"
        f"<style>{_SHARED_CSS}</style></head>"
        f"<body><h1>{title}</h1>"
        f"<p>Combinations: {len(df)}</p>"
        f"{table_html}</body></html>"
    )


def build_combined_html(
    wt_result: "StudyResult",
    fat_result: "StudyResult",
) -> str:
    """Merge wall-thickness and fatigue HTML into one self-contained document.

    CSS is embedded in the combined document's own ``<head>`` so that
    styling is not lost when sub-report body content is extracted.
    """
    title = "Combined Wall Thickness + Fatigue Parametric Study"

    wt_section = (
        "<h2>Wall Thickness Analysis</h2>"
        + _body_content(wt_result.html_report)
    )
    fat_section = (
        "<h2>Fatigue Analysis</h2>"
        + _body_content(fat_result.html_report)
    )

    return (
        f"<!DOCTYPE html><html><head><title>{title}</title>"
        f"<style>{_SHARED_CSS}</style></head>"
        f"<body><h1>{title}</h1>"
        f"{wt_section}"
        f"{fat_section}"
        f"</body></html>"
    )


def build_simple_html(df: pd.DataFrame, title: str) -> str:
    """Return a minimal self-contained HTML page for an arbitrary DataFrame."""
    table_html = (
        df.to_html(index=False, classes="result-table", na_rep=NOT_EVALUATED)
        if not df.empty else ""
    )
    return (
        f"<!DOCTYPE html><html><head><title>{title}</title>"
        f"<style>{_SHARED_CSS}</style></head>"
        f"<body><h1>{title}</h1><p>Combinations: {len(df)}</p>"
        f"{table_html}</body></html>"
    )


# ---------------------------------------------------------------------------
# Private helpers
# ---------------------------------------------------------------------------

def _body_content(html: str) -> str:
    """Extract text between ``<body>`` and ``</body>``; return full html on miss."""
    if "<body>" in html:
        return html.split("<body>", 1)[1].rsplit("</body>", 1)[0]
    return html
