# ABOUTME: Formation-top well correlation - isochores, datum flattening, plotting.
# ABOUTME: Tops are {well: {formation: depth}}; missing tops are skipped, never invented.
"""Well-to-well formation correlation from picked tops."""

from __future__ import annotations

import numpy as np
import pandas as pd

Tops = dict[str, dict[str, float]]


def tops_table(tops: Tops, order: list[str] | None = None) -> pd.DataFrame:
    """Wells x formations depth table; columns follow `order` (shallow to deep)."""
    if not tops:
        raise ValueError("tops is empty")
    df = pd.DataFrame(tops).T.astype(float)
    cols = order if order is not None else list(df.columns)
    missing = [c for c in cols if c not in df.columns]
    if missing:
        raise ValueError(f"formations not in tops: {missing}")
    return df[cols]


def check_order(table: pd.DataFrame) -> list[tuple[str, str, str]]:
    """Return (well, upper, lower) where a deeper formation is picked shallower."""
    bad = []
    cols = list(table.columns)
    for well, row in table.iterrows():
        for up, lo in zip(cols[:-1], cols[1:]):
            if pd.notna(row[up]) and pd.notna(row[lo]) and row[lo] < row[up]:
                bad.append((well, up, lo))
    return bad


def isochores(table: pd.DataFrame) -> pd.DataFrame:
    """Thickness of each zone (top of formation i to top of i+1); NaN if a pick is missing."""
    cols = list(table.columns)
    out = pd.DataFrame(index=table.index)
    for up, lo in zip(cols[:-1], cols[1:]):
        out[f"{up}-{lo}"] = table[lo] - table[up]
    return out


def flatten_on_datum(table: pd.DataFrame, datum: str) -> pd.DataFrame:
    """Depths relative to the datum formation top in each well (datum = 0)."""
    if datum not in table.columns:
        raise ValueError(f"datum {datum!r} not in table")
    return table.sub(table[datum], axis=0)


def thickness_trend(table: pd.DataFrame, x, upper: str, lower: str) -> dict:
    """Linear fit of zone thickness vs. well coordinate x (slope, intercept, n)."""
    x = pd.Series(x, dtype=float).reindex(table.index)
    t = table[lower] - table[upper]
    ok = np.isfinite(x) & np.isfinite(t)
    if x[ok].nunique() < 2:
        raise ValueError("need at least 2 distinct finite coordinates with both picks")
    slope, intercept = np.polyfit(x[ok], t[ok], 1)
    return {"slope": float(slope), "intercept": float(intercept), "n": int(ok.sum())}


def plot_correlation(table: pd.DataFrame, datum: str | None = None, ax=None):
    """Plot formation tops connected across wells; optionally flattened on datum."""
    import matplotlib.pyplot as plt

    data = flatten_on_datum(table, datum) if datum else table
    if ax is None:
        _, ax = plt.subplots(figsize=(8, 6))
    xs = np.arange(len(data))
    for fm in data.columns:
        ax.plot(xs, data[fm].to_numpy(), marker="o", label=fm)
    ax.set_xticks(xs)
    ax.set_xticklabels(data.index)
    ax.invert_yaxis()
    ax.set_ylabel("Depth" if datum is None else f"Depth relative to {datum}")
    ax.legend()
    return ax
