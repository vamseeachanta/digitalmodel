"""Lookup tables: driven pile axial capacity in clay, API RP 2GEO alpha method (P14 module 6).

Each cell calls the module code and repeats no formula:

* :func:`digitalmodel.geotechnical.pile_capacity.alpha_method_capacity` for one
  uniform clay layer (the function behind the Deckhand tool
  ``pile_axial_capacity_clay``), and
* :func:`digitalmodel.geotechnical.pile_capacity.alpha_method_capacity_multilayer`
  for a strength profile that rises linearly with depth,
* :func:`digitalmodel.geotechnical.piles.skin_friction_clay`, called once more
  per profile layer only to read alpha and f of every layer for the checks.

Four tables share one design (see ``docs/lookup/pile_clay/README.md``):

``uniform_plugged``
    One layer, tip stated "plugged" (a closed tip gives the same numbers).
``uniform_open_lower_bound``
    One layer, open-ended pile, wall not given: the lesser of the plugged tip
    and the outer shaft friction.
``uniform_wall``
    One layer, open-ended pile with the wall thickness given as ``t/D``: the
    module takes the lesser of the plugged and unplugged tip.
``profile_plugged``
    Su(z) = su0 + k z and sigma_v'(z) = gamma' z, cut into layers of at most
    :data:`PROFILE_LAYER_M`, each at its mid-depth values; plugged tip.

The D, L, Su and sigma_v' ranges of the uniform tables are the typical ranges in
``piles.validate_pile_inputs`` and the input limits of the Deckhand tool (project
screening values, not limits of API RP 2GEO). ``validate_pile_inputs`` has no wall
parameter; the tool takes a wall of 0.001 to 0.25 m, and the t/D axis gives
0.0015 to 0.24 m.

Invariants on every cell (the owner's three, plus two bookkeeping checks):

1. alpha is in (0, 1.0] (for the profile: in every layer);
2. total capacity does not fall as penetration ``L``, diameter ``D`` or strength
   (``Su``, or ``su0`` and ``k``) rises;
3. unit shaft friction is not above Su (for the profile: in every layer);
4. no NaN or infinite output;
5. total = shaft + tip, and total, shaft and tip are not negative.
"""

from __future__ import annotations

import math
import numbers
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.geotechnical.pile_capacity import (
    alpha_method_capacity,
    alpha_method_capacity_multilayer,
)
from digitalmodel.geotechnical.piles import DEFAULT_NC, skin_friction_clay
from digitalmodel.lookup.invariants import Monotone, NoNaN, NotAbove, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep

__all__ = [
    "NC",
    "PROFILE_LAYER_M",
    "TABLES",
    "MAX_CELLS",
    "AXES",
    "uniform_cell",
    "profile_cell",
    "profile_layers",
    "build_table",
    "build_all",
    "invariants",
    "cross_table_checks",
    "lookup_capacity",
    "numeric_outputs",
]

NC = DEFAULT_NC  # 9.0, the module default; the Deckhand tool default too
PROFILE_LAYER_M = 1.0
SUM_REL_TOL = 1e-12

# Axis values. The uniform ranges are the Deckhand tool limits:
# D 0.3-3 m, L 10-100 m, Su 10-200 kPa, sigma_v' 10-500 kPa.
AXES = {
    "D": [0.3, 0.5, 0.75, 1.0, 1.5, 2.0, 2.5, 3.0],
    "L": [10.0, 20.0, 30.0, 40.0, 60.0, 80.0, 100.0],
    "Su": [10.0, 15.0, 25.0, 40.0, 60.0, 100.0, 150.0, 200.0],
    "sigma_v": [10.0, 20.0, 40.0, 75.0, 100.0, 150.0, 250.0, 350.0, 500.0],
    # Wall t/D. With D <= 3 m, t <= 0.24 m, inside the tool's 0.001-0.25 m.
    "t_D": [0.005, 0.01, 0.02, 0.04, 0.08],
    # Profile: su0 at the mudline (kPa), gradient k (kPa/m), gamma' (kN/m3).
    "su0": [0.0, 5.0, 10.0, 20.0],
    "k": [0.5, 1.0, 1.5, 2.0],
    "gamma": [4.0, 6.0, 8.0, 10.0],
}
PROFILE_D = [0.5, 1.0, 2.0, 3.0]

TABLES = ("uniform_plugged", "uniform_open_lower_bound", "uniform_wall", "profile_plugged")
# Refinement caps. The wall table's base grid alone has 20,160 cells.
MAX_CELLS = {"uniform_plugged": 20_000, "uniform_open_lower_bound": 20_000,
             "uniform_wall": 60_000, "profile_plugged": 20_000}

UNIFORM_FLAGS = ("alpha_capped", "psi_above_1")
WALL_FLAGS = UNIFORM_FLAGS + ("unplugged",)
LOWER_BOUND_FLAGS = UNIFORM_FLAGS + ("tip_is_shaft",)
PROFILE_FLAGS = ("any_layer_capped", "tip_psi_above_1")


def _f(x) -> float:
    """Plain float of an axis or fixed value (NumPy scalars included)."""
    return float(x)


def _result_row(res) -> dict:
    return {
        "Q_total_kn": res.total_capacity_kn,
        "Q_shaft_kn": res.skin_friction_kn,
        "Q_tip_kn": res.end_bearing_kn,
        "alpha": res.alpha,
        "f_kpa": res.unit_skin_friction_kpa,
        "tip_basis": res.tip_condition,
    }


def uniform_cell(
    D: float,
    L: float,
    Su: float,
    sigma_v: float,
    *,
    tip: str = "plugged",
    t_D: Optional[float] = None,
    Nc: float = NC,
) -> dict:
    """One cell of a uniform-layer table.

    ``tip`` is "plugged", "closed" or "open_lower_bound"; or "wall" with ``t_D``
    (wall thickness over outer diameter), when the module compares the plugged
    and unplugged tip.
    """
    D, L, Su, sigma_v = _f(D), _f(L), _f(Su), _f(sigma_v)
    if tip == "wall":
        if t_D is None:
            raise ValueError("tip='wall' needs t_D")
        res = alpha_method_capacity(D, L, Su, sigma_v, Nc, wall_thickness_m=_f(t_D) * D)
    else:
        if t_D is not None:
            raise ValueError("t_D is only used with tip='wall'")
        res = alpha_method_capacity(D, L, Su, sigma_v, Nc, tip_condition=tip)
    # The plugged tip as the module computes it (``piles.tip_resistance``), so that
    # a flag compares like with like: a tip recomputed here with other rounding
    # can differ in the last bit and flip the flag (second reader, round 2).
    if tip in ("plugged", "closed"):
        q_plugged = res.end_bearing_kn
    else:
        q_plugged = alpha_method_capacity(D, L, Su, sigma_v, Nc,
                                          tip_condition="plugged").end_bearing_kn
    psi = Su / sigma_v
    row = _result_row(res)
    row.update(
        {
            "psi": psi,
            "q_tip_plugged_kn": q_plugged,
            "alpha_capped": res.alpha >= 1.0,
            "psi_above_1": psi > 1.0,
        }
    )
    if tip == "wall":
        row["unplugged"] = res.tip_condition == "unplugged"
    if tip == "open_lower_bound":
        # The branch the module took: min(plugged, shaft) is below plugged only
        # when the shaft friction governs.
        row["tip_is_shaft"] = res.end_bearing_kn < q_plugged
    return row


def profile_layers(L: float, su0: float, k: float, gamma: float, dz: float = PROFILE_LAYER_M):
    """(thickness, Su, sigma_v') per layer, top down, at the layer mid-depths.

    Layers are ``dz`` thick except the last, which ends at ``L``.
    """
    L, su0, k, gamma, dz = _f(L), _f(su0), _f(k), _f(gamma), _f(dz)
    if not (math.isfinite(L) and L > 0 and math.isfinite(dz) and dz > 0):
        raise ValueError(f"L and dz must be finite and > 0, got L={L!r}, dz={dz!r}")
    n = max(1, math.ceil(L / dz - 1e-9))
    out = []
    for i in range(n):
        top = i * dz
        bot = L if i == n - 1 else (i + 1) * dz
        z = 0.5 * (top + bot)
        out.append((bot - top, su0 + k * z, gamma * z))
    return out


def profile_cell(
    D: float,
    L: float,
    su0: float,
    k: float,
    gamma: float,
    *,
    Nc: float = NC,
    dz: float = PROFILE_LAYER_M,
) -> dict:
    """One cell of the profile table: linear Su(z), sigma_v'(z) = gamma' z, plugged tip."""
    layers = profile_layers(L, su0, k, gamma, dz)
    res = alpha_method_capacity_multilayer(_f(D), layers, Nc, tip_condition="plugged")
    row = _result_row(res)
    row.update(_layer_outputs(layers))
    return row


def _layer_outputs(layers) -> dict:
    """Outputs of the profile fixed by its layers alone: count, tip layer, maxima.

    ``alpha`` and ``f_kpa`` are those of the tip (last) layer, as in
    ``alpha_method_capacity_multilayer``; all come from ``skin_friction_clay``.
    """
    per_layer = [skin_friction_clay(su, sv) for _t, su, sv in layers]
    alphas = [sf.alpha for sf in per_layer]
    f_over_su = [sf.unit_friction_kpa / su for sf, (_t, su, _sv) in zip(per_layer, layers)]
    tip_su, tip_sv = layers[-1][1], layers[-1][2]
    return {
        "alpha": per_layer[-1].alpha,
        "f_kpa": per_layer[-1].unit_friction_kpa,
        "layers": len(layers),
        "Su_tip_layer": tip_su,
        "psi_tip_layer": tip_su / tip_sv,
        "alpha_max_layer": max(alphas),
        "alpha_min_layer": min(alphas),
        "f_over_su_max_layer": max(f_over_su),
        "any_layer_capped": max(alphas) >= 1.0,
        "tip_psi_above_1": tip_su / tip_sv > 1.0,
    }


def _grid(name: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    over = dict(overrides or {})
    if name == "profile_plugged":
        keys = {"D": PROFILE_D, "L": AXES["L"], "su0": AXES["su0"], "k": AXES["k"],
                "gamma": AXES["gamma"]}
    else:
        keys = {a: AXES[a] for a in ("D", "L", "Su", "sigma_v")}
        if name == "uniform_wall":
            keys["t_D"] = AXES["t_D"]
    return {a: list(over.get(a, v)) for a, v in keys.items()}


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
    alpha_tol: float = 0.05,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    Refinement inserts midpoints where neighbouring alpha differ by more than
    ``alpha_tol`` or a regime flag flips (alpha cap at psi = 0.25, the change of
    exponent at psi = 1, plugged to unplugged), up to ``max_cells`` (default
    :data:`MAX_CELLS` of the table).
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    g = _grid(name, grid)
    log_axes = {"Su": "log", "sigma_v": "log", "D": "log", "t_D": "log"}
    if name == "profile_plugged":
        func, fixed, flags = profile_cell, {}, PROFILE_FLAGS
        tol = {"alpha": alpha_tol}
    elif name == "uniform_wall":
        func, fixed, flags = uniform_cell, {"tip": "wall"}, WALL_FLAGS
        tol = {"alpha": alpha_tol}
    else:
        tip = "plugged" if name == "uniform_plugged" else "open_lower_bound"
        func, fixed = uniform_cell, {"tip": tip}
        flags = UNIFORM_FLAGS if tip == "plugged" else LOWER_BOUND_FLAGS
        tol = {"alpha": alpha_tol}
    table = sweep(func, g, fixed, flags=flags, refine_tol=tol, refine=refine,
                  axis_scale={a: s for a, s in log_axes.items() if a in g},
                  max_cells=max_cells)
    table.meta.update(
        {
            "table": name,
            "function": (
                "digitalmodel.geotechnical.pile_capacity.alpha_method_capacity_multilayer"
                if name == "profile_plugged"
                else "digitalmodel.geotechnical.pile_capacity.alpha_method_capacity"
            ),
            "Nc": NC,
            "units": {"D": "m", "L": "m", "Su": "kPa", "sigma_v": "kPa", "t_D": "-",
                      "su0": "kPa", "k": "kPa/m", "gamma": "kN/m3", "Q_*": "kN",
                      "f_kpa": "kPa"},
        }
    )
    if name == "profile_plugged":
        table.meta["layer_m"] = PROFILE_LAYER_M
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    """All four tables, keyed by name."""
    caps = dict(MAX_CELLS)
    caps.update(max_cells or {})
    out = {}
    for name in TABLES:
        g = {a: v for a, v in (grid or {}).items() if a in _grid(name)}
        out[name] = build_table(name, g, refine=refine, max_cells=caps[name])
    return out


def _sum_ok(row) -> bool:
    total, parts = row["Q_total_kn"], row["Q_shaft_kn"] + row["Q_tip_kn"]
    return abs(total - parts) <= SUM_REL_TOL * max(abs(total), 1.0)


_Q_COLS = ("Q_total_kn", "Q_shaft_kn", "Q_tip_kn")


def _non_negative(row) -> bool:
    return all(row[c] >= 0.0 for c in _Q_COLS)


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    out = [NoNaN(["Q_total_kn", "Q_shaft_kn", "Q_tip_kn", "alpha", "f_kpa"])]
    if name == "profile_plugged":
        out += [
            RowRule("alpha <= 1.0 (every layer)", lambda r: r["alpha_max_layer"] <= 1.0,
                    lambda r: f"max layer alpha {r['alpha_max_layer']!r}"),
            RowRule("alpha > 0 (every layer)", lambda r: r["alpha_min_layer"] > 0.0,
                    lambda r: f"min layer alpha {r['alpha_min_layer']!r}"),
            RowRule("f <= Su (every layer)", lambda r: r["f_over_su_max_layer"] <= 1.0 + 1e-12,
                    lambda r: f"max layer f/Su {r['f_over_su_max_layer']!r}"),
            NotAbove("f_kpa", "Su_tip_layer", name="f <= Su (tip layer)"),
            Monotone("Q_total_kn", "L", "non_decreasing", name="Q non-decreasing in L"),
            Monotone("Q_total_kn", "su0", "non_decreasing", name="Q non-decreasing in su0"),
            Monotone("Q_total_kn", "k", "non_decreasing", name="Q non-decreasing in k"),
        ]
    else:
        out += [
            RowRule("alpha <= 1.0", lambda r: r["alpha"] <= 1.0,
                    lambda r: f"alpha {r['alpha']!r}"),
            RowRule("alpha > 0", lambda r: r["alpha"] > 0.0,
                    lambda r: f"alpha {r['alpha']!r}"),
            NotAbove("f_kpa", "Su", name="f <= Su"),
            Monotone("Q_total_kn", "L", "non_decreasing", name="Q non-decreasing in L"),
            Monotone("Q_total_kn", "Su", "non_decreasing", name="Q non-decreasing in Su"),
        ]
    out += [
        Monotone("Q_total_kn", "D", "non_decreasing", name="Q non-decreasing in D"),
        RowRule("capacity >= 0", _non_negative, lambda r: f"{[r[c] for c in _Q_COLS]!r}"),
        RowRule("total = shaft + tip", _sum_ok,
                lambda r: f"{r['Q_total_kn']!r} vs {r['Q_shaft_kn'] + r['Q_tip_kn']!r}"),
    ]
    return out


def cross_table_checks(tables: Mapping[str, Table], rel_tol: float = 1e-12) -> dict:
    """Tip bounds between the uniform tables, at every shared (D, L, Su, sigma_v) node.

    For each wall cell: lower bound <= wall-case capacity <= plugged capacity.
    The lower bound is the module's claim that no wall gives less
    (``piles.tip_resistance``); the plugged bound holds because the tip is the
    lesser of plugged and unplugged.
    """
    keys = ("D", "L", "Su", "sigma_v")
    plug = {tuple(r[a] for a in keys): r["Q_total_kn"] for r in tables["uniform_plugged"]}
    low = {tuple(r[a] for a in keys): r["Q_total_kn"]
           for r in tables["uniform_open_lower_bound"]}
    n, below_lb, above_plug = 0, [], []
    for r in tables["uniform_wall"]:
        key = tuple(r[a] for a in keys)
        if key not in plug or key not in low:
            continue
        n += 1
        q = r["Q_total_kn"]
        if q < low[key] * (1 - rel_tol):
            below_lb.append({**dict(zip(keys, key)), "t_D": r["t_D"], "Q": q, "lower": low[key]})
        if q > plug[key] * (1 + rel_tol):
            above_plug.append({**dict(zip(keys, key)), "t_D": r["t_D"], "Q": q,
                               "plugged": plug[key]})
    return {"pairs": n, "below_lower_bound": below_lb, "above_plugged": above_plug}


CATEGORICAL_OUTPUTS = ("tip_basis",)
# Profile outputs fixed by the layers alone. Interpolated between nodes they break
# the physics they report: at L 10.5 m a layer count of 10.6 (second reader, round
# 2), and at L 12 m, su0 0, k 2, gamma' 8 a tip friction of 23.4 kPa over a tip
# strength of 23.0 kPa while the maximum f/Su read 1 (round 3). So
# :func:`lookup_capacity` computes all of them directly; only the capacities are
# interpolated.
PROFILE_DIRECT_OUTPUTS = ("alpha", "f_kpa", "layers", "Su_tip_layer", "psi_tip_layer",
                          "alpha_max_layer", "alpha_min_layer", "f_over_su_max_layer")


def _profile_direct(table: Table, point: Mapping[str, float]) -> dict:
    """Layer outputs at ``point`` clamped to the grid, the point ``lookup`` interpolates at.

    Outside the grid every output then belongs to the same clamped point, and
    ``outside_grid`` says so (at L 101 m: 100 m capacity and 100 m layers).
    """
    at = {a: min(max(point[a], table.axes[a][0]), table.axes[a][-1])
          for a in ("L", "su0", "k", "gamma")}
    return _layer_outputs(profile_layers(at["L"], at["su0"], at["k"], at["gamma"],
                                         table.meta["layer_m"]))


def numeric_outputs(table: Table) -> list:
    """Outputs that can be interpolated: every output except text such as ``tip_basis``."""
    return [c for c in table.outputs if c not in CATEGORICAL_OUTPUTS]


def _point_value(name: str, v) -> float:
    if isinstance(v, (bool, np.bool_)) or not isinstance(v, numbers.Real):
        raise TypeError(f"{name} must be a real number, got {v!r}")
    x = float(v)
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {v!r}")
    return x


def lookup_capacity(table: Table, outputs: Optional[Sequence[str]] = None,
                    **point) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` with the inputs and outputs checked.

    * A NaN or infinite input is refused: the generic ``lookup`` gives NaN
      outputs for it without listing the axis as outside the grid (#6170).
    * An argument that is not a swept input is refused, and a fixed setting of
      the table (``tip``) must match the table's value. Otherwise a wall given to
      a plugged table would be dropped and the plugged result returned as trusted.
    * Only numeric outputs are interpolated. ``tip_basis`` is text; the default
      is every numeric output, and a text or unknown name is refused.
    * A name asked for twice is returned once: the generic ``lookup`` adds one
      interpolation per occurrence, which doubled the value.
    * On the profile table the layer outputs (:data:`PROFILE_DIRECT_OUTPUTS`:
      tip alpha and f, layer count, tip-layer Su and psi, layer maxima) are
      computed directly at the point clamped to the grid, and only when asked
      for; the capacities are interpolated.
    """
    unexpected = sorted(k for k in point if k not in table.inputs and k not in table.fixed)
    if unexpected:
        raise TypeError(f"{unexpected} not an input of this table; it takes {table.inputs}"
                        f" with the fixed settings {table.fixed}")
    for k, v in table.fixed.items():
        if k in point and point[k] != v:
            raise ValueError(f"{k}={point[k]!r} conflicts with the table's fixed {k}={v!r}")
    clean = {}
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        clean[a] = _point_value(a, point[a])
    numeric = numeric_outputs(table)
    if outputs is None:
        outputs = numeric
    elif isinstance(outputs, str):
        outputs = [outputs]
    if not outputs:
        raise ValueError("outputs is empty; pass None for every numeric output")
    bad = [c for c in outputs if c not in numeric]
    if bad:
        raise ValueError(f"cannot interpolate {bad}; numeric outputs are {numeric}")
    outputs = list(dict.fromkeys(outputs))  # order kept, each name once
    direct = [c for c in outputs if "layer_m" in table.meta and c in PROFILE_DIRECT_OUTPUTS]
    # The generic lookup reads an empty list as "all outputs", text included, so a
    # request for layer outputs alone still interpolates one capacity, then drops it.
    res = lookup(table, clean, [c for c in outputs if c not in direct] or ["Q_total_kn"])
    layer = _profile_direct(table, clean) if direct else {}
    res.values = {c: layer[c] if c in direct else res.values[c] for c in outputs}
    off = [c for c, v in res.values.items() if not math.isfinite(v)]
    if off:
        raise ValueError(f"non-finite interpolated output {off} at {clean}")
    return res
