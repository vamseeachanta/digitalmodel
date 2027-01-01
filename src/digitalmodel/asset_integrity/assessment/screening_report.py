"""Mechanism-specific offline sections for FFSReport (no inferred metal-loss data)."""
from __future__ import annotations

import html
import math
from collections.abc import Sequence
from datetime import datetime, timezone
from pathlib import Path

from digitalmodel.common import validate


def numeric_grid(grid):
    """Read nonnegative wall measurements from a frame, array or sequence of rows.

    NaN, None and pd.NA mark unmeasured cells. Empty grids retain their shape.
    A wholly unobserved field retains its nonfinite markers for the caller.
    """
    import numpy as np
    import pandas as pd

    # Even an object cast can discard a row's mask or turn time into ticks.
    if not isinstance(grid, (np.ndarray, pd.DataFrame, Sequence)):
        raise ValueError("grid must be a frame, array or sequence of rows")
    sequence = isinstance(grid, Sequence)
    rows = grid if sequence else (grid,)
    for row in rows:
        if np.ma.is_masked(row):
            raise ValueError("grid must not contain masked readings")
        if isinstance(row, np.ndarray) and row.dtype.kind not in "iufO":
            raise ValueError("grid readings must be real numbers")
    raw = np.asarray(grid, dtype=object if sequence else None)
    if raw.ndim != 2 and raw.shape != (0,):
        raise ValueError("grid must be a rectangular array of readings")
    if raw.dtype == object:
        # Only normalise explicit nulls. pd.isna would also hide NaT and complex NaN.
        raw = raw.copy()
        for i, cell in enumerate(raw.flat):
            if cell is None or cell is pd.NA:
                raw.flat[i] = np.nan
    values = validate.real_values("grid readings", raw)
    # Characterization reports zero observations for a wholly nonfinite field.
    # A partially measured field may contain gaps, but never infinite readings.
    if np.isfinite(values).any():
        validate.non_negative_values("grid readings", values[~np.isnan(values)])
    return values


def finite_number(block: dict, key: str, *, default=None, positive=True) -> float:
    """Read an explicit, finite engineering scalar; reject booleans and unknowns."""
    value = block.get(key, default)
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{key} must be a finite number")
    value = float(value)
    if not math.isfinite(value) or (value <= 0 if positive else value < 0):
        raise ValueError(f"{key} must be {'positive' if positive else 'nonnegative'} and finite")
    return value


def generate_screening_html(component_id, title, decision, sections, limitations):
    """Render calculated metrics without borrowing unrelated Part 4/5 criteria."""
    from .ffs_report import FFSReport

    def escape(value):
        missing = value is None or (isinstance(value, float) and math.isnan(value))
        return html.escape("not evaluated" if missing else str(value))
    parts = [FFSReport._html_head(str(component_id), datetime.now(timezone.utc).date().isoformat()),
             f"<h2>{escape(title)}</h2>",
             f"<p>Screening verdict: <strong>{escape(decision.get('verdict'))}</strong></p>",
             f"<p>{escape(decision.get('governing_criterion'))}</p>",
             "<p>Published-case validation: not evaluated. Formula checks only.</p>"]
    for heading, metrics in sections.items():
        rows = ''.join(f"<tr><td>{escape(k)}</td><td>{escape(v)}</td></tr>"
                       for k, v in metrics.items())
        parts.append(f"<h3>{escape(heading)}</h3><table>"
                     f"<tr><th>Quantity (units in name)</th><th>Value</th></tr>{rows}</table>")
    items = ''.join(f"<li>{escape(item)}</li>" for item in limitations)
    parts.append(f"<h3>Method and applicability limits</h3><ul>{items}</ul>"
                 "<p>Engineering screening; competent review and applicable "
                 "code qualification remain required.</p></body></html>")
    return '\n'.join(parts)


def store_report(result, block, filename, root_folder=None):
    """Persist only when an output directory is supplied; expose path for readback."""
    if block.get("output_dir"):
        output = Path(block["output_dir"])
        if root_folder is not None and not output.is_absolute():
            output = Path(root_folder) / output
        output.mkdir(parents=True, exist_ok=True)
        path = output / filename
        path.write_text(result["report_html"], encoding="utf-8")
        result["report_path"] = str(path)
    return result
