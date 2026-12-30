# ABOUTME: Facies statistics per well/zone - proportions, thickness, transitions.
# ABOUTME: Operates on facies-coded logs aligned with depth; NaN/None facies are excluded and reported.
"""Statistical analysis of facies distributions."""

from __future__ import annotations

import numpy as np
import pandas as pd

from digitalmodel.common.validate import finite

from .cutoffs import _sample_edges, sample_thickness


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
    """Split a strictly increasing finite depth log at finite, named zone tops.

    Facies codes are aligned nonblank text or finite numeric labels. Missing codes contribute
    no thickness. Each zone ends at the next top or the last logged depth.
    """
    if not isinstance(zone_tops, dict) or not zone_tops or any(
        not isinstance(name, str) or not name.strip() for name in zone_tops
    ):
        raise ValueError("zone_tops must map nonblank names to finite depths")
    picks = {name: finite(f"zone_tops[{name!r}]", top) for name, top in zone_tops.items()}
    names = sorted(picks, key=picks.get)
    tops = [picks[n] for n in names]
    edges = _sample_edges(depth)
    codes = pd.Series(list(facies), dtype=object)
    if len(codes) != len(edges) - 1:
        raise ValueError("facies and depth must have the same length")
    for code in codes.dropna():
        if isinstance(code, str):
            if not code.strip():
                raise ValueError("facies labels must not be blank")
        else:
            finite("facies", code)
    rows = {}
    for name, top, base in zip(names, tops, tops[1:] + [edges[-1]]):
        # Clipping both edges splits a sample at every intervening zone top.
        weights = pd.Series(np.diff(np.clip(edges, top, base)))
        totals = weights.groupby(codes).sum()
        if totals.sum() > 0:
            rows[name] = totals / totals.sum()
    if not rows:
        raise ValueError("no valid facies samples inside the zones")
    return pd.DataFrame(rows).T.rename_axis("zone").rename_axis("facies", axis=1)


def facies_thickness_stats(depth, facies) -> pd.DataFrame:
    """Per-facies bed count, total, mean and max bed thickness (consecutive runs)."""
    df = _frame(depth, facies)
    run = (df["facies"] != df["facies"].shift()).cumsum()
    df = df.dropna(subset=["facies"])
    beds = df.groupby(run).agg(facies=("facies", "first"), thickness=("dz", "sum")).reset_index(drop=True)
    g = beds.groupby("facies")["thickness"]
    return pd.DataFrame({"beds": g.count(), "total": g.sum(),
                         "mean": g.mean(), "max": g.max()})


def transition_matrix(facies, normalize: bool = True) -> pd.DataFrame:
    """Vertical facies transition counts (or row probabilities) between distinct beds."""
    s = pd.Series(list(facies), dtype=object)
    previous = s.shift()
    change = s.notna() & previous.notna() & (s != previous)
    if not change.any():
        raise ValueError("need at least two distinct consecutive facies")
    m = pd.crosstab(previous[change], s[change])
    codes = sorted(set(s.dropna()))
    m = m.reindex(index=codes, columns=codes, fill_value=0)
    m.index.name, m.columns.name = "from", "to"
    if normalize:
        rs = m.sum(axis=1).replace(0, np.nan)
        m = m.div(rs, axis=0).fillna(0.0)
    return m
