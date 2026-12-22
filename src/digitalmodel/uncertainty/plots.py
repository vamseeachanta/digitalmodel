"""Tornado and fan figures for uncertainty results (#1427).

Figures are built on :class:`matplotlib.figure.Figure` directly, so no pyplot
backend or display is needed.
"""

from __future__ import annotations

import pandas as pd
from matplotlib.figure import Figure


def plot_tornado(tornado_df: pd.DataFrame, output: str) -> Figure:
    """Horizontal bars of standardised regression coefficients, largest on top."""
    rows = tornado_df.sort_values("abs_rank", ascending=False)
    fig = Figure(figsize=(6.0, 0.5 * len(rows) + 1.5))
    ax = fig.add_subplot()
    colours = ["#d1242f" if c < 0 else "#1f6feb" for c in rows["coefficient"]]
    ax.barh(rows["input"], rows["coefficient"], color=colours)
    ax.axvline(0.0, color="#1a2332", linewidth=0.8)
    ax.set_xlabel(f"Standardised regression coefficient on {output}")
    ax.set_title(f"Tornado: {output}")
    fig.tight_layout()
    return fig


def plot_fan(fan_df: pd.DataFrame, ylabel: str) -> Figure:
    """P10-P90 band and P50 line over the ordered ``step`` rows of :func:`fan`."""
    low, mid, high = (c for c in fan_df.columns if c != "step")
    x = range(len(fan_df))
    fig = Figure(figsize=(6.0, 4.0))
    ax = fig.add_subplot()
    ax.fill_between(x, fan_df[low], fan_df[high], color="#1f6feb", alpha=0.25,
                    label=f"{low.upper()}-{high.upper()}")
    ax.plot(x, fan_df[mid], color="#1f6feb", label=mid.upper())
    ax.set_xticks(list(x), list(fan_df["step"]), rotation=45, ha="right")
    ax.set_ylabel(ylabel)
    ax.legend()
    fig.tight_layout()
    return fig
