# ABOUTME: Facies statistics per well/zone - proportions, thickness, transitions.
# ABOUTME: Operates on facies-coded logs aligned with depth; NaN/None facies are excluded and reported.
"""Statistical analysis of facies distributions."""

from __future__ import annotations

import numpy as np
import pandas as pd

from .cutoffs import sample_thickness


def _frame(depth, facies, well=None, zone=None) -> pd.DataFrame:
    dz = sample_thickness(depth)
    f = pd.Series(list(facies), dtype=object)
    if len(f) != len(dz):
        raise ValueError("facies and depth must have the same length")
    df = pd.DataFrame({"facies": f, "dz": dz})
    df["well"] = well if well is not None else "all"
    df["zone"] = zone if zone is not None else "all"
    return df


def facies_proportions(depth, facies, by_thickness: bool = True) -> pd.Series:
    """Facies fraction (thickness- or count-weighted) over valid samples; sums to 1."""
    df = _frame(depth, facies).dropna(subset=["facies"])
    if df.empty:
        raise ValueError("no valid facies samples")
    w = df["dz"] if by_thickness else pd.Series(1.0, index=df.index)
    s = w.groupby(df["facies"]).sum()
    return s / s.sum()


def proportions_by_group(frames: dict[str, tuple], zones=None) -> pd.DataFrame:
    """Facies thickness fractions per well (rows) from {well: (depth, facies)}."""
    rows = {w: facies_proportions(d, f) for w, (d, f) in frames.items()}
    return pd.DataFrame(rows).T.fillna(0.0)


def proportions_by_zone(depth, facies, zone_tops: dict[str, float]) -> pd.DataFrame:
    """Facies fractions per zone; zone_tops maps zone name -> top depth (base = next top)."""
    d = np.asarray(depth, dtype=float)
    names = sorted(zone_tops, key=zone_tops.get)
    tops = [zone_tops[n] for n in names]
    df = _frame(d, facies)
    idx = np.searchsorted(tops, d, side="right") - 1
    df["zone"] = [names[i] if i >= 0 else None for i in idx]
    df = df.dropna(subset=["zone", "facies"])
    if df.empty:
        raise ValueError("no valid facies samples inside the zones")
    t = df.pivot_table(index="zone", columns="facies", values="dz", aggfunc="sum", fill_value=0.0)
    t = t.div(t.sum(axis=1), axis=0)
    return t.reindex([n for n in names if n in t.index])


def facies_thickness_stats(depth, facies) -> pd.DataFrame:
    """Per-facies bed count, total, mean and max bed thickness (consecutive runs)."""
    df = _frame(depth, facies)
    df = df.dropna(subset=["facies"])
    run = (df["facies"] != df["facies"].shift()).cumsum()
    beds = df.groupby(run).agg(facies=("facies", "first"), thickness=("dz", "sum")).reset_index(drop=True)
    g = beds.groupby("facies")["thickness"]
    return pd.DataFrame({"beds": g.count(), "total": g.sum(),
                         "mean": g.mean(), "max": g.max()})


def transition_matrix(facies, normalize: bool = True) -> pd.DataFrame:
    """Vertical facies transition counts (or row probabilities) between distinct beds."""
    s = pd.Series(list(facies), dtype=object).dropna()
    s = s[s != s.shift()].reset_index(drop=True)
    if len(s) < 2:
        raise ValueError("need at least two distinct consecutive facies")
    m = pd.crosstab(s.iloc[:-1].reset_index(drop=True), s.iloc[1:].reset_index(drop=True))
    m = m.reindex(index=sorted(set(s)), columns=sorted(set(s)), fill_value=0)
    m.index.name, m.columns.name = "from", "to"
    if normalize:
        rs = m.sum(axis=1).replace(0, np.nan)
        m = m.div(rs, axis=0).fillna(0.0)
    return m
