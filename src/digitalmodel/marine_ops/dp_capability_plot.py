"""Polar plot of DP capability polars (fourth slice of #3929).

``polar_curves`` turns each named list of ``CapabilityPoint`` (from
``capability_polar``, or the points of ``worst_case_failure_polar``) into the
arrays that ``plot_capability_polar`` draws:

- ``theta_rad``: the heading in radians, in the order given;
- ``radius``: the square root of the level. It is the capability wind speed
  (m/s) when the scaled load is given per (m/s)^2, as in ``dp_capability``.
  An infeasible point (fixed load not held) has radius 0. An unlimited level
  (``inf``) is NaN, so the curve has a gap there;
- ``infeasible_rad``: the headings of the infeasible points, marked with a
  cross at the centre.

The plot puts heading 0 (bow) at the top and turns counter-clockwise, as the
body frame of ``dp_capability`` does (x forward, y to port). Pass a last
heading of 360 to close the curve. No power limit, interaction loss or
DNV-ST-0111 level is applied here.
"""

from __future__ import annotations

import math
import os
from collections.abc import Iterable, Mapping
from pathlib import Path

import numpy as np

from digitalmodel.common.figure_path import figure_path
from digitalmodel.common.validate import finite, real
from digitalmodel.marine_ops.dp_capability import CapabilityPoint

__all__ = ["plot_capability_polar", "polar_curves"]


def polar_curves(polars: Mapping[str, Iterable[CapabilityPoint]]) -> dict[str, dict]:
    """Arrays to draw for each named polar; see the module docstring.

    Accepted input: a nonempty mapping from a nonempty string name to a
    nonempty iterable of ``CapabilityPoint``, each with a finite real heading,
    a real level that is finite and nonnegative or ``inf``, and a boolean
    ``feasible`` (an infeasible point has level 0).
    """
    if not isinstance(polars, Mapping) or not polars:
        raise ValueError("polars must be a nonempty mapping of name to points")
    curves = {}
    for name, points in polars.items():
        if not isinstance(name, str) or not name:
            raise TypeError(f"a polar name must be a nonempty string, got {name!r}")
        theta, radius, infeasible = [], [], []
        for p in points:
            if not isinstance(p, CapabilityPoint):
                raise TypeError(f"expected a CapabilityPoint, got {type(p).__name__}")
            heading = math.radians(finite("heading_deg", p.heading_deg))
            level = real("level", p.level)
            if not (level >= 0.0):  # also refuses NaN
                raise ValueError(f"level must be nonnegative or inf, got {p.level!r}")
            if not isinstance(p.feasible, (bool, np.bool_)):
                raise TypeError(f"feasible must be boolean, got {p.feasible!r}")
            if not p.feasible and level != 0.0:
                raise ValueError("an infeasible point has level 0")
            theta.append(heading)
            radius.append(math.sqrt(level) if math.isfinite(level) else math.nan)
            if not p.feasible:
                infeasible.append(heading)
        if not theta:
            raise ValueError(f"polar {name!r} has no points")
        curves[name] = {"theta_rad": np.array(theta), "radius": np.array(radius),
                        "infeasible_rad": np.array(infeasible)}
    return curves


def plot_capability_polar(polars: Mapping[str, Iterable[CapabilityPoint]],
                          out_path: str | os.PathLike, *, title: str = "DP capability",
                          radial_label: str = "sqrt(level)") -> Path:
    """Draw ``polar_curves(polars)`` on one polar plot, save it and return the path.

    Inputs as in ``polar_curves``; ``title`` and ``radial_label`` are strings.
    ``out_path`` must end in a format extension matplotlib writes (``.png``,
    ``.pdf``, ``.svg`` ...); a path without one raises ``ValueError`` before
    drawing, so the returned path is the file written. The figure is closed
    even when saving fails.
    """
    curves = polar_curves(polars)
    for label, text in (("title", title), ("radial_label", radial_label)):
        if not isinstance(text, str):
            raise TypeError(f"{label} must be a string, got {text!r}")
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    out_path = figure_path(out_path)
    fig, ax = plt.subplots(figsize=(6.0, 6.0), subplot_kw={"projection": "polar"})
    try:
        ax.set_theta_zero_location("N")
        ax.set_theta_direction(1)
        for name, curve in curves.items():
            (line,) = ax.plot(curve["theta_rad"], curve["radius"], marker="o",
                              markersize=3, label=name)
            if curve["infeasible_rad"].size:
                ax.plot(curve["infeasible_rad"], np.zeros(curve["infeasible_rad"].size),
                        linestyle="none", marker="x", color=line.get_color())
        ax.set_title(title)
        ax.set_xlabel(radial_label)
        ax.legend(fontsize="small", loc="lower right")
        fig.savefig(out_path, dpi=110, bbox_inches="tight")
    finally:
        plt.close(fig)
    return out_path
