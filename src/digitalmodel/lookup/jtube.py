"""Lookup tables: J-tube and I-tube pull-in tension (P14 module 13).

Each cell calls :func:`digitalmodel.marine_ops.installation.jtube_pull_in.jtube_pull_in`
(the function behind the Deckhand tool ``jtube_pull_in``) and repeats no formula.

Geometry of a cell
------------------
``jtube`` and ``jtube_buoyant``
    The bellmouth is at the lower end of one circular bend of centreline radius
    ``bend_radius_m`` that turns through ``bend_angle_deg`` and ends vertical:
    the inclination of travel runs from ``90 - bend_angle_deg`` to 90 degrees
    above horizontal. A vertical straight of ``tube_length_m`` follows to the
    top. One line section of submerged weight ``w_kn_m`` fills the path.
    A larger bend angle therefore adds bend at the bellmouth end and leaves the
    rest of the path unchanged.
``itube``
    One straight of ``tube_length_m`` at ``inclination_deg`` above horizontal.

The friction coefficient ``mu`` and the back tension ``back_tension_kn`` at the
bellmouth are swept. Radial clearance is 0 and no product is given, so the cells
hold tension and contact only; clearance changes the bending stress and not the
tension.

Flags (a flip between neighbours makes :func:`digitalmodel.lookup.sweep` refine):

* ``extrados_contact``: somewhere in the bend the line bears on the outer wall
  (a heavy, slack line);
* ``contact_switch``: the line moves from one wall to the other inside the bend;
* ``refused``: the module refused the cell because the line would need
  compression (buoyant line, low back tension). Its outputs are NaN.

Invariants, the owner's (more friction, a larger bend angle or more back
tension never lowers the pull-in tension; tension is at least the back
tension) plus bookkeeping; see :func:`invariants`. They are declared only where
the physics requires them: the ``jtube`` and ``itube`` tables hold
non-negative weight and inclinations from 0 to 90 degrees, where
``dT/ds = w sin(phi) + mu q`` cannot be negative. In ``jtube_buoyant`` the
weight lifts the line, so only friction and back tension keep their order.

:func:`ode_top_tension` integrates the same balance by Runge-Kutta, independent
of the module's closed form, for the cross-check in the build script and tests.
"""

from __future__ import annotations

import math
import numbers
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.marine_ops.installation.jtube_pull_in import (
    Arc,
    Declared,
    LineSection,
    Straight,
    jtube_pull_in,
)

__all__ = [
    "TABLES",
    "AXES",
    "MAX_CELLS",
    "OUTPUTS",
    "jtube_cell",
    "itube_cell",
    "build_table",
    "build_all",
    "invariants",
    "ode_top_tension",
    "lookup_tension",
]

TABLES = ("jtube", "jtube_buoyant", "itube")
BASIS = "lookup sweep input (P14), not a design value"

# Ranges: inside the Deckhand tool limits (friction 0-2, back tension 0-100000 kN,
# weight -100 to 100 kN/m, radius and straight length to 5000 m) and its "ordinary"
# ranges where it states one (radius 1-300 m, weight to 20 kN/m, back tension to
# 10000 kN). Straights shorter than the tool's ordinary 0.5 m are not swept.
#
# While the line bears on the inner wall over the whole bend (no extrados contact
# at any corner of a cell), the tension is affine in back tension, weight, radius
# and length for a fixed angle and friction, so multilinear interpolation is exact
# along those axes. Where the line switches walls, the switch inclination moves
# with these inputs and interpolation is not exact, even when the flags agree at
# every corner. The tension grows as exp(mu * angle), so the friction and angle
# axes are dense.
AXES = {
    "jtube": {
        "bend_angle_deg": [1.0, 5.0, 10.0, 15.0, 20.0, 30.0, 40.0, 50.0, 60.0, 70.0, 80.0, 90.0],
        "bend_radius_m": [1.0, 3.0, 10.0, 30.0, 300.0],
        "mu": [0.0, 0.025, 0.05, 0.1, 0.15, 0.2, 0.25, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 1.0,
               1.25, 1.5, 1.75, 2.0],
        "w_kn_m": [0.0, 0.01, 0.1, 1.0, 5.0, 20.0],
        "tube_length_m": [1.0, 50.0, 1000.0],
        "back_tension_kn": [0.0, 1.0, 10.0, 100.0, 1000.0, 10000.0],
    },
    "jtube_buoyant": {
        "bend_angle_deg": [5.0, 30.0, 60.0, 90.0],
        "bend_radius_m": [3.0, 10.0, 30.0],
        "mu": [0.0, 0.1, 0.25, 0.5, 1.0, 1.5, 2.0],
        "w_kn_m": [-5.0, -1.0, -0.1, -0.01],
        "tube_length_m": [1.0, 10.0, 50.0, 200.0],
        "back_tension_kn": [0.0, 1.0, 10.0, 100.0, 1000.0],
    },
    "itube": {
        "inclination_deg": [0.0, 10.0, 20.0, 30.0, 40.0, 50.0, 60.0, 70.0, 80.0, 85.0, 88.0, 90.0],
        "mu": [0.0, 0.05, 0.1, 0.25, 0.5, 1.0, 2.0],
        "w_kn_m": [0.0, 0.01, 0.1, 1.0, 5.0, 20.0],
        "tube_length_m": [1.0, 10.0, 50.0, 200.0, 1000.0],
        "back_tension_kn": [0.0, 1.0, 10.0, 100.0, 1000.0, 10000.0],
    },
}
LOG_AXES = ("bend_radius_m", "tube_length_m")
MAX_CELLS = {"jtube": 200_000, "jtube_buoyant": 30_000, "itube": 20_000}
FLAGS = {
    "jtube": ("extrados_contact", "contact_switch"),
    "jtube_buoyant": ("refused",),
    "itube": (),
}
OUTPUTS = (
    "top_tension_kn",
    "bend_end_tension_kn",
    "weight_kn",
    "straight_friction_kn",
    "bend_friction_kn",
    "max_contact_kn_m",
)
COMPRESSION = "requires compression"


def _f(name: str, x) -> float:
    """Plain finite float of a real input (NumPy real scalars included).

    The rule of the wrapped module (``isinstance(value, bool) or not
    isinstance(value, numbers.Real)``) plus timedelta: bool, NumPy bool, 0-d
    arrays, text, complex, Decimal, None, timedelta, NaN and inf are refused.
    """
    if isinstance(x, (bool, np.timedelta64)) or not isinstance(x, numbers.Real):
        raise ValueError(f"{name} must be a real number, got {x!r}")
    v = float(x)
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite, got {x!r}")
    return v


def _declared(value: float) -> Declared:
    return Declared(value, BASIS)


def _call(path, line_length, w, mu, back) -> dict:
    return jtube_pull_in(
        path,
        [LineSection("line", line_length, w)],
        friction=_declared(mu),
        back_tension_kn=_declared(back),
        radial_clearance_m=_declared(0.0),
    )


def _row(res: dict, back: float) -> dict:
    comp = res["components_kn"]
    arcs = [s for s in res["segments"] if s["kind"] == "arc"]
    row = {
        "top_tension_kn": res["top_tension_kn"],
        "bend_end_tension_kn": arcs[-1]["end_tension_kn"] if arcs else back,
        "weight_kn": comp["submerged_weight"],
        "straight_friction_kn": comp["straight_friction"],
        "bend_friction_kn": comp["bend_friction"],
        "max_contact_kn_m": max(s["max_contact_kn_m"] for s in res["segments"]),
        "rise_m": res["rise_m"],
        "path_length_m": res["path_length_m"],
    }
    if arcs:
        switches = [p for s in arcs for p in s["contact_switch_inclinations_rad"]]
        row.update(
            {
                "max_bend_contact_kn_m": res["max_bend_contact_kn_m"],
                "switch_inclination_deg": math.degrees(switches[0]) if switches else math.nan,
                "extrados_contact": any(s["extrados_contact"] for s in arcs),
                "contact_switch": bool(switches),
            }
        )
    return row


def _refused_row(arcs: bool) -> dict:
    row = {c: math.nan for c in OUTPUTS + ("rise_m", "path_length_m")}
    if arcs:
        row.update(max_bend_contact_kn_m=math.nan, switch_inclination_deg=math.nan,
                   extrados_contact=False, contact_switch=False)
    return row


def jtube_cell(
    bend_angle_deg: float,
    bend_radius_m: float,
    mu: float,
    w_kn_m: float,
    tube_length_m: float,
    back_tension_kn: float,
    *,
    allow_refusal: bool = False,
) -> dict:
    """One J-tube cell: bend from ``90 - bend_angle_deg`` to 90 degrees, then a vertical straight.

    With ``allow_refusal`` a compression refusal of the module gives a row of
    NaN with ``refused`` True (the buoyant table); otherwise it raises.
    """
    theta = _f("bend_angle_deg", bend_angle_deg)
    radius = _f("bend_radius_m", bend_radius_m)
    mu = _f("mu", mu)
    w = _f("w_kn_m", w_kn_m)
    length = _f("tube_length_m", tube_length_m)
    back = _f("back_tension_kn", back_tension_kn)
    if not 0.0 < theta <= 90.0:
        raise ValueError(f"bend_angle_deg must be in (0, 90], got {bend_angle_deg!r}")
    t = math.radians(theta)
    path = [Arc(radius, math.pi / 2 - t, math.pi / 2), Straight(length, math.pi / 2)]
    try:
        res = _call(path, radius * t + length, w, mu, back)
    except ValueError as exc:
        if allow_refusal and COMPRESSION in str(exc):
            return {**_refused_row(True), "refused": True, "refused_i": 1.0}
        raise
    row = _row(res, back)
    if allow_refusal:
        row.update(refused=False, refused_i=0.0)
    return row


def itube_cell(
    inclination_deg: float,
    mu: float,
    w_kn_m: float,
    tube_length_m: float,
    back_tension_kn: float,
) -> dict:
    """One I-tube cell: a single straight at ``inclination_deg`` above horizontal."""
    incl = _f("inclination_deg", inclination_deg)
    if not -180.0 <= incl <= 180.0:
        raise ValueError(f"inclination_deg must be in [-180, 180], got {inclination_deg!r}")
    length = _f("tube_length_m", tube_length_m)
    back = _f("back_tension_kn", back_tension_kn)
    path = [Straight(length, math.radians(incl))]
    res = _call(path, length, _f("w_kn_m", w_kn_m), _f("mu", mu), back)
    return _row(res, back)


def _func(name: str):
    if name == "itube":
        return itube_cell, {}
    if name == "jtube_buoyant":
        return jtube_cell, {"allow_refusal": True}
    return jtube_cell, {}


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    Refinement inserts midpoints where a flag flips between neighbours: the
    line moving onto the outer wall or switching walls in the bend (``jtube``),
    or the module refusing the cell for compression (``jtube_buoyant``).
    ``itube`` is linear in every input but the inclination and is not refined.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    axes = AXES[name]
    over = dict(grid or {})
    unknown = set(over) - set(axes)
    if unknown:
        raise ValueError(f"{sorted(unknown)} are not axes of {name}: {list(axes)}")
    g = {a: list(over.get(a, v)) for a, v in axes.items()}
    func, fixed = _func(name)
    flags = FLAGS[name]
    table = sweep(
        func,
        g,
        fixed,
        flags=flags,
        refine=refine and bool(flags),
        axis_scale={a: "log" for a in LOG_AXES if a in g},
        max_cells=MAX_CELLS[name] if max_cells is None else max_cells,
    )
    table.meta.update(
        {
            "table": name,
            "function": "digitalmodel.marine_ops.installation.jtube_pull_in.jtube_pull_in",
            "radial_clearance_m": 0.0,
            "units": {
                "bend_angle_deg": "deg", "inclination_deg": "deg", "bend_radius_m": "m",
                "mu": "-", "w_kn_m": "kN/m", "tube_length_m": "m", "back_tension_kn": "kN",
                "*_kn": "kN", "*_kn_m": "kN/m",
            },
        }
    )
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None) -> dict:
    """All tables, keyed by name."""
    caps = dict(MAX_CELLS)
    caps.update(max_cells or {})
    return {n: build_table(n, refine=refine, max_cells=caps[n]) for n in TABLES}


def _sum_ok(row) -> bool:
    if row.get("refused"):
        return True
    parts = (row["back_tension_kn"] + row["weight_kn"] + row["straight_friction_kn"]
             + row["bend_friction_kn"])
    return abs(row["top_tension_kn"] - parts) <= 1e-9 * max(abs(row["top_tension_kn"]), 1.0)


def _friction_ok(row) -> bool:
    if row.get("refused"):
        return True
    scale = 1e-9 * max(abs(row["top_tension_kn"]), 1.0)
    return row["bend_friction_kn"] >= -scale and row["straight_friction_kn"] >= -scale


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    T = "top_tension_kn"
    out = []
    if name == "jtube_buoyant":
        out.append(RowRule("no NaN unless refused",
                           lambda r: r["refused"] or all(math.isfinite(r[c]) for c in OUTPUTS),
                           lambda r: f"top {r[T]!r}"))
    else:
        out.append(NoNaN(list(OUTPUTS)))
    out += [
        Monotone(T, "mu", "non_decreasing", name="T non-decreasing in mu"),
        Monotone(T, "back_tension_kn", "non_decreasing", name="T non-decreasing in back tension"),
    ]
    if name == "jtube_buoyant":
        # Refusal is a lower bound on tension: refused at some mu or back tension, it is
        # refused at every lower one.
        out += [
            Monotone("refused_i", "mu", "non_increasing", abs_tol=0.5,
                     name="refusal does not appear as mu rises"),
            Monotone("refused_i", "back_tension_kn", "non_increasing", abs_tol=0.5,
                     name="refusal does not appear as back tension rises"),
        ]
    else:
        out += [
            RowRule("T >= back tension",
                    lambda r: r[T] >= r["back_tension_kn"] * (1 - 1e-12) - 1e-12,
                    lambda r: f"top {r[T]!r} < back {r['back_tension_kn']!r}"),
            Monotone(T, "tube_length_m", "non_decreasing", name="T non-decreasing in tube length"),
        ]
        if name == "jtube":
            out.append(Monotone(T, "bend_angle_deg", "non_decreasing",
                                name="T non-decreasing in bend angle"))
    out += [
        RowRule("top = back + weight + friction", _sum_ok,
                lambda r: f"top {r[T]!r}"),
        RowRule("friction >= 0", _friction_ok,
                lambda r: f"bend {r['bend_friction_kn']!r}, straight {r['straight_friction_kn']!r}"),
    ]
    return out


def ode_top_tension(
    bend_angle_deg: float,
    bend_radius_m: float,
    mu: float,
    w_kn_m: float,
    tube_length_m: float,
    back_tension_kn: float,
    *,
    steps: int = 20_000,
) -> dict:
    """Top tension of a J-tube cell by fourth-order Runge-Kutta, without the closed form.

    Integrates ``dT/dphi = R (w sin(phi) + mu |T / R - w cos(phi)|)`` from
    ``90 - bend_angle_deg`` to 90 degrees, then adds the vertical straight
    ``w L``. Returns the top tension and the minimum tension on the bend.
    """
    if isinstance(steps, bool) or not isinstance(steps, numbers.Integral) or steps <= 0:
        raise ValueError("steps must be a positive integer")
    angle = _f("bend_angle_deg", bend_angle_deg)
    R = _f("bend_radius_m", bend_radius_m)
    mu = _f("mu", mu)
    w = _f("w_kn_m", w_kn_m)
    T = _f("back_tension_kn", back_tension_kn)
    length = _f("tube_length_m", tube_length_m)
    if not 0 < angle <= 90 or R <= 0 or length <= 0:
        raise ValueError("need bend_angle_deg in (0, 90], positive bend_radius_m and tube_length_m")
    if mu < 0 or T < 0:
        raise ValueError("mu and back_tension_kn must be non-negative")
    theta = math.radians(angle)

    def f(phi, t):
        return R * (w * math.sin(phi) + mu * abs(t / R - w * math.cos(phi)))

    phi, h = math.pi / 2 - theta, theta / steps
    low = T
    for _ in range(steps):
        k1 = f(phi, T)
        k2 = f(phi + h / 2, T + h / 2 * k1)
        k3 = f(phi + h / 2, T + h / 2 * k2)
        k4 = f(phi + h, T + h * k3)
        T += h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
        phi += h
        low = min(low, T)
    return {"bend_end_tension_kn": T, "top_tension_kn": T + w * length,
            "min_bend_tension_kn": low}


def lookup_tension(table: Table, outputs: Optional[Sequence[str]] = None,
                   **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that names every axis and refuses bad inputs.

    Inputs must be real finite numbers (``numbers.Real``; NumPy integer and
    float scalars accepted). ``ValueError`` for bool, NumPy bool, 0-d arrays,
    text, complex, Decimal, None, timedelta, NaN and infinity. Arguments that are not axes of the table raise
    ``TypeError``. Outputs default to the numeric tension and contact columns;
    one name may be given as a string, and a repeated name raises ``ValueError``.

    In ``jtube_buoyant`` the module can refuse a point inside a cell whose
    corners are all accepted (the line needs compression between the nodes), so
    corner flags do not establish feasibility. Where the corners agree, the
    point itself is checked by a direct call of the module. If the module
    disagrees with the corners, the values are NaN, ``flags["refused"]`` holds
    the module's answer and ``"refused"`` is listed in ``flag_boundary`` (not
    trusted). A buoyant lookup therefore costs about one direct call.
    """
    extra = set(point) - set(table.inputs)
    if extra:
        raise TypeError(f"{sorted(extra)} are not axes of this table: {table.inputs}")
    clean = {}
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        clean[a] = _f(a, point[a])
    if isinstance(outputs, str):
        outputs = [outputs]
    outputs = list(outputs or OUTPUTS)
    repeated = sorted({c for c in outputs if outputs.count(c) > 1})
    if repeated:
        raise ValueError(f"{repeated} are repeated in outputs; name each output once")
    bad = [c for c in outputs if c not in table.outputs]
    if bad:
        raise ValueError(f"{bad} are not numeric outputs of this table")
    res = lookup(table, clean, outputs)
    corner = res.flags.get("refused") if "refused" in table.flags else None
    if corner is not None:
        direct = jtube_cell(**clean, allow_refusal=True)
        if direct["refused"] != corner:
            res.values = {c: math.nan for c in res.values}
            res.flags["refused"] = direct["refused"]
            res.flag_boundary.append("refused")
        elif not corner and not res.outside_grid:
            res.apply_cell(direct)
    elif (table.meta["table"] == "jtube" and not res.outside_grid
          and clean["bend_radius_m"] not in table.axes["bend_radius_m"]):
        res.apply_cell(jtube_cell(**clean))
    return res
