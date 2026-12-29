"""Lookup tables: tank sloshing natural periods, linear potential theory (P14 module 12).

Each cell calls the module code and repeats no formula for the tabulated periods:

* :func:`digitalmodel.hydrodynamics.sloshing.rectangular_tank_periods` for a
  rectangular tank (antisymmetric modes n = 1, 3, 5, 7), and, for the first
  mode only, :func:`digitalmodel.naval_architecture.tank_sloshing.tank_natural_frequency_hz`,
  the second path to the same relation;
* :func:`digitalmodel.hydrodynamics.sloshing.cylindrical_tank_periods` for an
  upright circular cylinder (m = 1 family, the four roots the module holds),
  with :func:`digitalmodel.hydrodynamics.sloshing.api650_convective_period`
  (the function behind the Deckhand tool ``tank_sloshing_period``) in the same
  cell;
* :func:`digitalmodel.hydrodynamics.sloshing.horizontal_cylinder_periods` for a
  horizontal circular cylinder (equivalent-rectangle method).

Three tables share one design (see ``docs/lookup/sloshing/README.md``):

``rectangular``
    Axes tank length ``L`` (m) and fill depth ``h`` (m).
``upright_cylinder``
    Axes diameter ``D`` (m) and fill depth ``h`` (m).
``horizontal_cylinder``
    Axes diameter ``D`` (m) and fill fraction ``fill`` (depth / diameter).

The mode number is not an axis: the sweep tool refines every axis by midpoints,
and a mode number has no midpoint. Each cell holds the periods of modes 1 to 4
as columns ``T1_s`` .. ``T4_s``, so the mode invariant is a per-cell rule.

The module states no input limits for these functions. The length, diameter
and depth ranges are the input limits of the Deckhand tool (1-200 m and
0.1-100 m), used for every table so the tables can be compared; the fill range
of the horizontal cylinder is the module's own ``OVAL_FILL_LIMITS``.

The bound columns (deep-water and shallow-water limits) are written out here,
because they are the invariants, not the result:
``T_deep = 2 pi / sqrt(g k)`` and ``T_shallow = 2 pi / (k sqrt(g h))`` with
``k = n pi / L`` (rectangle) or ``k = eps / R`` (cylinder). Because
``tanh(x) <= 1`` and ``tanh(x) <= x``, the linear period is never below
either limit.

Invariants on every cell:

1. no NaN or infinite output;
2. every mode period does not rise as the fill depth (or fill fraction) rises;
3. every mode period does not fall as the tank length (or diameter) rises, at
   the same fill;
4. a higher mode has a shorter period: T1 > T2 > T3 > T4;
5. (rectangle, upright cylinder) every mode period is not below its deep-water
   or its shallow-water limit, so it falls toward the deep-water limit;
6. (rectangle) the naval-architecture first-mode period equals ``T1_s``;
7. (upright cylinder) the API 650 convective period is within 1 % below the
   linear first-mode period (its rounded constants 1.8 and 0.578).
"""

from __future__ import annotations

import math
from typing import Mapping, Optional, Sequence

from digitalmodel.common.validate import real
from digitalmodel.hydrodynamics.sloshing import (
    G_STD,
    OVAL_FILL_LIMITS,
    _BESSEL_J1_PRIME_ROOTS,
    api650_convective_period,
    cylindrical_tank_periods,
    horizontal_cylinder_periods,
    rectangular_tank_periods,
)
from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.naval_architecture.tank_sloshing import (
    SloshingInput,
    tank_natural_frequency_hz,
)

__all__ = [
    "G",
    "MODES",
    "TABLES",
    "AXES",
    "MAX_CELLS",
    "API_RATIO_BAND",
    "rectangular_cell",
    "upright_cylinder_cell",
    "horizontal_cylinder_cell",
    "build_table",
    "build_all",
    "invariants",
    "lookup_period",
]

G = G_STD  # 9.80665 m/s2, the module default
MODES = 4  # the upright cylinder holds four roots of J1'; the same count everywhere
TABLES = ("rectangular", "upright_cylinder", "horizontal_cylinder")
MAX_CELLS = {name: 20_000 for name in TABLES}
PERIODS = tuple(f"T{i}_s" for i in range(1, MODES + 1))
# The API 650 period over the linear first-mode period: the constants 1.8 and
# 0.578 give a ratio of about 0.995 at every depth.
API_RATIO_BAND = (0.99, 1.0)
EQUAL_REL_TOL = 1e-12

_SIZES = [1.0, 1.5, 2.0, 3.0, 5.0, 7.5, 10.0, 15.0, 20.0, 30.0, 50.0, 75.0, 100.0,
          150.0, 200.0]
_DEPTHS = [0.1, 0.15, 0.2, 0.3, 0.5, 0.75, 1.0, 1.5, 2.0, 3.0, 5.0, 7.5, 10.0, 15.0,
           20.0, 30.0, 50.0, 75.0, 100.0]
# The horizontal-cylinder shape factor does not depend on D, so refinement adds
# no D nodes there; 24 nodes per decade keep linear interpolation in D (T ~ sqrt D)
# well inside 0.1 %. The round sizes of the other tables are kept as nodes.
_H_SIZES = sorted(set(_SIZES) | {round(10.0 ** (i / 24.0), 6) for i in range(56)})
AXES = {
    "L": list(_SIZES),
    "D": list(_SIZES),
    "D_horizontal": _H_SIZES,
    "h": list(_DEPTHS),
    "fill": [OVAL_FILL_LIMITS[0], 0.05, 0.1, 0.15, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8,
             0.85, 0.9, 0.95, OVAL_FILL_LIMITS[1]],
}
_TABLE_AXES = {
    "rectangular": ("L", "h"),
    "upright_cylinder": ("D", "h"),
    "horizontal_cylinder": ("D", "fill"),
}


def _f(name: str, x) -> float:
    """Plain float of a real scalar, NumPy scalars included.

    A bool, ``numpy.bool_``, string or None raises ``TypeError`` before any
    conversion: ``float(True)`` is 1.0 and would otherwise pass as a 1 m tank.
    """
    return real(name, x)


def _periods(values: Sequence[float]) -> dict:
    return {name: float(v) for name, v in zip(PERIODS, values)}


def _bounds(ks: Sequence[float], h: float, g: float) -> dict:
    out = {}
    for i, k in enumerate(ks, start=1):
        out[f"T{i}_deep_s"] = 2.0 * math.pi / math.sqrt(g * k)
        out[f"T{i}_shallow_s"] = 2.0 * math.pi / (k * math.sqrt(g * h))
    return out


def rectangular_cell(L: float, h: float, *, g: float = G) -> dict:
    """One cell of the rectangular table: tank length ``L`` and fill depth ``h`` (m)."""
    L, h, g = _f("L", L), _f("h", h), _f("g", g)
    periods = rectangular_tank_periods(L, h, MODES, g)
    row = _periods(periods)
    ks = [(2 * i - 1) * math.pi / L for i in range(1, MODES + 1)]
    row.update(_bounds(ks, h, g))
    row["h_over_L"] = h / L
    # Refinement column: sqrt(tanh(k1 h)) runs from 0 (shallow) to 1 (deep).
    row["depth_factor"] = row["T1_deep_s"] / row["T1_s"]
    row["T1_naval_s"] = 1.0 / tank_natural_frequency_hz(SloshingInput(L, h, g))
    return row


def upright_cylinder_cell(D: float, h: float, *, g: float = G) -> dict:
    """One cell of the upright-cylinder table: diameter ``D`` and fill depth ``h`` (m).

    ``Tc_api650_s`` is the API 650 Annex E convective period at the same D and
    H = h; it uses standard gravity inside its constants whatever ``g`` is.
    """
    D, h, g = _f("D", D), _f("h", h), _f("g", g)
    periods = cylindrical_tank_periods(D, h, MODES, g)
    row = _periods(periods)
    ks = [eps / (D / 2.0) for eps in _BESSEL_J1_PRIME_ROOTS[:MODES]]
    row.update(_bounds(ks, h, g))
    row["h_over_D"] = h / D
    row["depth_factor"] = row["T1_deep_s"] / row["T1_s"]
    tc = api650_convective_period(D, h)
    row["Tc_api650_s"] = tc
    row["api650_over_T1"] = tc / row["T1_s"]
    return row


def horizontal_cylinder_cell(D: float, fill: float, *, g: float = G) -> dict:
    """One cell of the horizontal-cylinder table: diameter ``D`` (m), fill = depth / D."""
    D, fill, g = _f("D", D), _f("fill", fill), _f("g", g)
    periods = horizontal_cylinder_periods(D, fill, MODES, g)
    row = _periods(periods)
    row["h_m"] = fill * D
    # Frequency parameter omega1^2 R / g, the usual non-dimensional form.
    row["lambda1"] = (2.0 * math.pi / row["T1_s"]) ** 2 * (D / 2.0) / g
    return row


_CELLS = {
    "rectangular": rectangular_cell,
    "upright_cylinder": upright_cylinder_cell,
    "horizontal_cylinder": horizontal_cylinder_cell,
}
_FUNCTIONS = {
    "rectangular": "digitalmodel.hydrodynamics.sloshing.rectangular_tank_periods",
    "upright_cylinder": "digitalmodel.hydrodynamics.sloshing.cylindrical_tank_periods",
    "horizontal_cylinder": "digitalmodel.hydrodynamics.sloshing.horizontal_cylinder_periods",
}


def _grid(name: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    over = dict(overrides or {})

    def default(a):
        return AXES["D_horizontal"] if (name, a) == ("horizontal_cylinder", "D") else AXES[a]

    stray = sorted(set(over) - set(_TABLE_AXES[name]))
    if stray:
        raise ValueError(f"grid key(s) {stray} not an axis of {name!r}; "
                         f"its axes are {list(_TABLE_AXES[name])}")
    out = {}
    for a in _TABLE_AXES[name]:
        nodes = [_f(f"{a} node", x) for x in over.get(a, default(a))]
        if not nodes:
            raise ValueError(f"axis {a!r} has no nodes")
        out[a] = nodes
    return out


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
    depth_tol: float = 0.01,
    lambda_tol: float = 0.02,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name; a key
    that is not an axis of table ``name`` raises ``ValueError``.

    Refinement inserts midpoints where the result bends: where neighbouring
    ``depth_factor`` (sqrt(tanh(k1 h)), rectangle and upright cylinder) differ
    by more than ``depth_tol``, or neighbouring ``lambda1`` (horizontal
    cylinder) by more than ``lambda_tol``, up to ``max_cells``. Sizes and
    depths refine geometrically, the fill fraction linearly.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    g = _grid(name, grid)
    tol = {"lambda1": lambda_tol} if name == "horizontal_cylinder" else {
        "depth_factor": depth_tol}
    scale = {a: "log" for a in ("L", "D", "h") if a in g}
    table = sweep(_CELLS[name], g, {}, refine_tol=tol, refine=refine, axis_scale=scale,
                  max_cells=max_cells)
    table.meta.update(
        {
            "table": name,
            "function": _FUNCTIONS[name],
            "g_m_s2": G,
            "modes": MODES,
            "units": {"L": "m", "D": "m", "h": "m", "fill": "-", "T*_s": "s"},
        }
    )
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    """All three tables, keyed by name."""
    caps = dict(MAX_CELLS)
    caps.update(max_cells or {})
    out = {}
    for name in TABLES:
        g = {a: v for a, v in (grid or {}).items() if a in _TABLE_AXES[name]}
        out[name] = build_table(name, g, refine=refine, max_cells=caps[name])
    return out


def _modes_fall(row) -> bool:
    return all(row[a] > row[b] for a, b in zip(PERIODS, PERIODS[1:]))


def _not_below(row, kind: str) -> bool:
    return all(row[p] >= row[f"T{i}_{kind}_s"] * (1 - EQUAL_REL_TOL)
               for i, p in enumerate(PERIODS, start=1))


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    size, depth = _TABLE_AXES[name]
    out = [NoNaN()]
    for p in PERIODS:
        out.append(Monotone(p, depth, "non_increasing", name=f"{p} non-increasing in {depth}"))
    for p in PERIODS:
        out.append(Monotone(p, size, "non_decreasing", name=f"{p} non-decreasing in {size}"))
    out.append(RowRule("T1 > T2 > T3 > T4", _modes_fall,
                       lambda r: repr([r[p] for p in PERIODS])))
    if name in ("rectangular", "upright_cylinder"):
        out.append(RowRule("T_n >= deep-water limit", lambda r: _not_below(r, "deep"),
                           lambda r: f"T1 {r['T1_s']!r} deep {r['T1_deep_s']!r}"))
        out.append(RowRule("T_n >= shallow-water limit", lambda r: _not_below(r, "shallow"),
                           lambda r: f"T1 {r['T1_s']!r} shallow {r['T1_shallow_s']!r}"))
    if name == "rectangular":
        out.append(RowRule(
            "naval-architecture T1 = T1",
            lambda r: abs(r["T1_naval_s"] - r["T1_s"]) <= EQUAL_REL_TOL * r["T1_s"],
            lambda r: f"{r['T1_naval_s']!r} vs {r['T1_s']!r}"))
    if name == "upright_cylinder":
        lo, hi = API_RATIO_BAND
        out.append(RowRule(
            f"API 650 Tc / T1 in [{lo}, {hi}]",
            lambda r: lo <= r["api650_over_T1"] <= hi,
            lambda r: f"ratio {r['api650_over_T1']!r}"))
    return out


def lookup_period(table: Table, outputs: Optional[Sequence[str]] = None,
                  **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that names a missing or non-finite input.

    NumPy scalars are accepted; the swept inputs are converted to plain floats.
    A bool, string or None raises ``TypeError``. Any other key (``g``, or an
    axis of another table) is passed through, so ``lookup`` refuses it with
    ``ValueError``: the tables hold standard gravity and no other input.
    """
    clean = dict(point)
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        v = _f(a, point[a])
        if not math.isfinite(v):
            raise ValueError(f"{a} must be finite, got {point[a]!r}")
        clean[a] = v
    result = lookup(table, clean, outputs)
    if not result.outside_grid and any(clean[a] not in table.axes[a] for a in table.inputs):
        result.apply_cell(_CELLS[table.meta["table"]](**clean))
    return result
