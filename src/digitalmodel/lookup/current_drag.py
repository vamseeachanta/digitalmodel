"""Lookup tables: steady current drag on a circular cylinder (P14 module 18).

Each cell calls the module code and repeats no formula for the tabulated values:

* :func:`digitalmodel.current_loads.codes.dnv_cd_steady` for the steady-flow
  drag coefficient C_DS against the roughness ratio k/D (DNV-RP-C205
  Sec. 6.7.1.5, post-critical flow);
* :func:`digitalmodel.current_loads.loads.drag_per_metre` for the drag per
  metre ``0.5 rho Cd D V^2``;
* :func:`digitalmodel.current_loads.loads.reynolds_number` and
  :func:`digitalmodel.current_loads.codes.dnv_cd_reynolds_check` for the
  Reynolds number and the post-critical flag (Re > 1e6).

These are the three functions the Deckhand tool ``current_drag`` ports.

Two tables (see ``docs/lookup/current_drag/README.md``):

``drag``
    Axes roughness ratio ``k_over_D`` (-), current speed ``V`` (m/s), diameter
    ``D`` (m) and water density ``rho`` (kg/m3). Kinematic viscosity fixed at
    the module value ``NU_SEAWATER`` (the module's Reynolds check takes no
    viscosity).
``regime``
    Axes ``V``, ``D`` and kinematic viscosity ``nu`` (m2/s): the Reynolds number
    and where it crosses the post-critical limit, refined on that flag.

The module holds no drag coefficient that depends on the Reynolds number: C_DS
depends on k/D only, and the Reynolds number decides only whether the relation
is in its stated range. The flag ``post_critical`` records that, so a lookup
across the boundary says so.

In the ``drag`` table the drag is exactly linear in D and rho at a fixed k/D,
so those axes need few nodes; it is quadratic in V, so V has a dense base axis
(30 nodes per decade plus round values). Refinement runs on C_DS, which bends
at k/D = 1e-4 and 1e-2 and is logarithmic between. The post-critical boundary is
the curve V D = 1e6 nu, which midpoint refinement could resolve only by filling
the whole V-D plane, so in that table the flag is attached after the sweep
(it marks the boundary for :func:`lookup` but does not drive refinement). The
``regime`` table is refined on the flag instead.

Invariants on every cell of ``drag``:

1. no NaN or infinite value of C_DS, drag or Reynolds number;
2. drag does not fall as V rises;
3. drag / V^2 is the same along every V line (fixed C_DS): drag rises with V^2;
4. drag / D is the same along every D line (k/D, and so C_DS, fixed);
5. drag / rho is the same along every rho line;
6. the ratio columns equal this row's drag / V^2, / D and / rho;
7. V = 0 gives no drag (the ratio columns are NaN there);
8. C_DS does not fall as k/D rises (a rougher surface never lowers C_DS);
9. C_DS lies between the smooth and rough values 0.65 and 1.05;
10. the Reynolds number does not fall as V or D rises;
11. the module's Reynolds check agrees with ``reynolds_number`` and its flag
    equals Re > 1e6.

Invariants on every cell of ``regime``: no NaN; Re rises with V and D and falls
with nu; Re nu / (V D) = 1; at the module viscosity the module flag equals the
table flag.
"""

from __future__ import annotations

import math
from typing import Mapping, Optional, Sequence

from digitalmodel.current_loads.codes import dnv_cd_reynolds_check, dnv_cd_steady
from digitalmodel.current_loads.loads import NU_SEAWATER, RHO_SEAWATER, drag_per_metre, reynolds_number
from digitalmodel.current_loads.sources import load_register
from digitalmodel.lookup.invariants import MaxJump, Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep

__all__ = [
    "TABLES",
    "AXES",
    "MAX_CELLS",
    "CD_SMOOTH",
    "CD_ROUGH",
    "RE_MIN",
    "drag_cell",
    "regime_cell",
    "build_table",
    "build_all",
    "invariants",
    "lookup_drag",
]

TABLES = ("drag", "regime")
MAX_CELLS = {"drag": 400_000, "regime": 60_000}
_REG = load_register()
CD_SMOOTH = float(_REG["dnv.cd.steady_smooth"].require())  # 0.65
CD_ROUGH = float(_REG["dnv.cd.steady_rough"].require())  # 1.05
RE_MIN = float(_REG["dnv.cd.steady_reynolds_min"].require())  # 1e6
SCALE_REL_TOL = 1e-12

# Ranges: the module states none beyond > 0 (>= 0 for V and k/D). The axes use
# the input limits of the Deckhand tool: V 0-10 m/s, D 0.001-50 m, k/D 0-0.1,
# rho 900-1100 kg/m3, nu 5e-7 to 5e-6 m2/s.
_ROUND_V = [0.0, 0.25, 0.5, 0.75, 1.0, 1.19, 1.25, 1.5, 2.0, 2.5, 3.0, 4.0, 5.0, 7.5, 10.0]
_V = sorted(set(_ROUND_V) | {round(10.0 ** (i / 30.0), 9) for i in range(-60, 31)})
AXES = {
    "k_over_D": [0.0, 1e-6, 1e-5, 5e-5, 1e-4, 2e-4, 5e-4, 1e-3, 2e-3, 5e-3, 1e-2, 2e-2, 5e-2,
                 0.1],
    "V": _V,
    "D": [0.001, 0.002, 0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.3, 0.5, 0.75, 1.0, 1.2, 1.5, 2.0,
          3.0, 5.0, 10.0, 20.0, 30.0, 50.0],
    "rho": [900.0, RHO_SEAWATER, 1100.0],
    # regime table
    "V_regime": [0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 1.0, 2.0, 5.0, 10.0],
    "D_regime": [0.001, 0.01, 0.05, 0.1, 0.2, 0.5, 1.0, 2.0, 5.0, 10.0, 50.0],
    "nu": [5e-7, 1.0e-6, NU_SEAWATER, 1.8e-6, 5e-6],
}
_TABLE_AXES = {"drag": ("k_over_D", "V", "D", "rho"), "regime": ("V", "D", "nu")}
_FUNCTIONS = {
    "drag": "digitalmodel.current_loads.codes.dnv_cd_steady + loads.drag_per_metre",
    "regime": "digitalmodel.current_loads.loads.reynolds_number",
}


def drag_cell(k_over_D: float, V: float, D: float, rho: float = RHO_SEAWATER) -> dict:
    """One cell of the ``drag`` table: roughness ratio, speed (m/s), diameter (m), density."""
    k_over_D, V, D, rho = float(k_over_D), float(V), float(D), float(rho)
    cd = dnv_cd_steady(k_over_D)
    f = drag_per_metre(V, D, cd, rho)
    re = reynolds_number(V, D, NU_SEAWATER)
    chk = dnv_cd_reynolds_check(D, V)
    # The ratio columns carry the scaling invariants. At V = 0 the drag is 0 and
    # every ratio is left NaN (a 0 / 0 scale); invariant "V = 0 gives no drag"
    # covers those cells.
    moving = V > 0
    return {
        "Cd": cd,
        "f_N_per_m": f,
        "Re": re,
        "Re_check": chk["reynolds"],
        "post_critical": not chk["below_range"],
        "f_over_V2": f / (V * V) if moving else math.nan,
        "f_over_D": f / D if moving else math.nan,
        "f_over_rho": f / rho if moving else math.nan,
    }


def regime_cell(V: float, D: float, nu: float) -> dict:
    """One cell of the ``regime`` table: speed (m/s), diameter (m), kinematic viscosity (m2/s)."""
    V, D, nu = float(V), float(D), float(nu)
    re = reynolds_number(V, D, nu)
    row = {"Re": re, "log10_Re": math.log10(re), "post_critical": re > RE_MIN}
    # The module's own check, which always uses NU_SEAWATER; compared only there.
    row["module_post_critical"] = not dnv_cd_reynolds_check(D, V)["below_range"]
    return row


def _grid(name: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    over = dict(overrides or {})

    def default(a):
        if name == "regime" and a in ("V", "D"):
            return AXES[f"{a}_regime"]
        return AXES[a]

    return {a: list(over.get(a, default(a))) for a in _TABLE_AXES[name]}


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
    cd_tol: float = 0.01,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    ``drag``: midpoints where neighbouring C_DS differ by more than ``cd_tol``
    (geometric on k/D). ``regime``: midpoints where the post-critical flag
    flips (geometric on V, D and nu), up to ``max_cells``.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    g = _grid(name, grid)
    scale = {a: "log" for a in g}
    if name == "drag":
        table = sweep(drag_cell, g, {}, refine_tol={"Cd": cd_tol}, refine=refine,
                      axis_scale=scale, max_cells=max_cells)
        # Attach the regime flag after the sweep (see the module docstring).
        table.outputs = [c for c in table.outputs if c != "post_critical"]
        table.flags = ["post_critical"]
        units = {"k_over_D": "-", "V": "m/s", "D": "m", "rho": "kg/m3", "Cd": "-",
                 "f_N_per_m": "N/m", "Re": "-"}
        extra = {"nu_m2_s": NU_SEAWATER}
    else:
        table = sweep(regime_cell, g, {}, flags=("post_critical",), refine=refine,
                      axis_scale=scale, max_cells=max_cells)
        # The module's own flag is a flag, not a number to interpolate. It is
        # registered after the sweep so that it does not drive refinement.
        table.outputs = [c for c in table.outputs if c != "module_post_critical"]
        table.flags = ["post_critical", "module_post_critical"]
        units = {"V": "m/s", "D": "m", "nu": "m2/s", "Re": "-"}
        extra = {}
    table.meta.update({"table": name, "function": _FUNCTIONS[name], "re_min": RE_MIN,
                       "units": units, **extra})
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Mapping[str, Sequence[float]]]] = None) -> dict:
    """Both tables, keyed by name. ``grid`` maps a table name to its axis overrides."""
    caps = dict(MAX_CELLS)
    caps.update(max_cells or {})
    return {name: build_table(name, (grid or {}).get(name), refine=refine, max_cells=caps[name])
            for name in TABLES}


def _same(a: float, b: float, rel: float = SCALE_REL_TOL) -> bool:
    return abs(a - b) <= rel * max(abs(a), abs(b))


def _ratios_match_drag(r: Mapping) -> bool:
    """The cached ratio columns are the drag of this row divided by V^2, D and rho.

    The three "constant along an axis" checks compare these columns, so without
    this rule a changed drag with stale ratios would pass them.
    """
    V, f = r["V"], r["f_N_per_m"]
    if V == 0.0:
        return all(math.isnan(r[c]) for c in ("f_over_V2", "f_over_D", "f_over_rho"))
    return (_same(r["f_over_V2"], f / (V * V)) and _same(r["f_over_D"], f / r["D"])
            and _same(r["f_over_rho"], f / r["rho"]))


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    if name == "drag":
        return [
            NoNaN(["Cd", "f_N_per_m", "Re"]),
            Monotone("f_N_per_m", "V", "non_decreasing", name="drag non-decreasing in V"),
            MaxJump("f_over_V2", "V", SCALE_REL_TOL, scale="f_over_V2",
                    name="drag / V^2 constant in V"),
            MaxJump("f_over_D", "D", SCALE_REL_TOL, scale="f_over_D",
                    name="drag / D constant in D"),
            MaxJump("f_over_rho", "rho", SCALE_REL_TOL, scale="f_over_rho",
                    name="drag / rho constant in rho"),
            RowRule("ratio columns = drag / V^2, D, rho", _ratios_match_drag,
                    lambda r: f"{r['f_N_per_m']!r} {r['f_over_V2']!r} {r['f_over_D']!r} "
                              f"{r['f_over_rho']!r}"),
            RowRule("V = 0 gives no drag", lambda r: r["V"] != 0.0 or r["f_N_per_m"] == 0.0,
                    lambda r: repr(r["f_N_per_m"])),
            Monotone("Cd", "k_over_D", "non_decreasing", name="Cd non-decreasing in k/D"),
            RowRule(f"{CD_SMOOTH} <= Cd <= {CD_ROUGH}",
                    lambda r: CD_SMOOTH <= r["Cd"] <= CD_ROUGH, lambda r: repr(r["Cd"])),
            Monotone("Re", "V", "non_decreasing", name="Re non-decreasing in V"),
            Monotone("Re", "D", "non_decreasing", name="Re non-decreasing in D"),
            RowRule("Reynolds check = reynolds_number, flag = Re > 1e6",
                    lambda r: _same(r["Re_check"], r["Re"])
                    and bool(r["post_critical"]) == (r["Re_check"] > RE_MIN),
                    lambda r: f"{r['Re_check']!r} {r['Re']!r} {r['post_critical']!r}"),
        ]
    if name == "regime":
        return [
            NoNaN(["Re", "log10_Re"]),
            Monotone("Re", "V", "non_decreasing", name="Re non-decreasing in V"),
            Monotone("Re", "D", "non_decreasing", name="Re non-decreasing in D"),
            Monotone("Re", "nu", "non_increasing", name="Re non-increasing in nu"),
            RowRule("Re nu / (V D) = 1",
                    lambda r: _same(r["Re"] * r["nu"], r["V"] * r["D"], 1e-12),
                    lambda r: repr(r["Re"])),
            RowRule("module flag = flag at the module viscosity",
                    lambda r: r["nu"] != NU_SEAWATER
                    or bool(r["module_post_critical"]) == bool(r["post_critical"]),
                    lambda r: f"{r['module_post_critical']!r} {r['post_critical']!r}"),
        ]
    raise ValueError(f"name must be one of {TABLES}, got {name!r}")


def lookup_drag(table: Table, outputs: Optional[Sequence[str]] = None,
                **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that names a missing or non-finite input.

    NumPy scalars are accepted; the point is converted to plain floats.
    """
    extra = set(point) - set(table.inputs)
    if extra:
        raise ValueError(f"unsupported inputs {sorted(extra)}")
    clean = {}
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        v = float(point[a])
        if not math.isfinite(v):
            raise ValueError(f"{a} must be finite, got {point[a]!r}")
        clean[a] = v
    result = lookup(table, clean, outputs)
    v_axis = table.axes.get("V", [])
    if len(v_axis) > 1 and v_axis[0] == 0.0 and 0.0 < clean.get("V", 0.0) < v_axis[1]:
        _first_speed_interval(table, clean, result)
    return result


# Power of V in each column; Cd and drag / V^2 do not depend on V.
_V_SCALED = {"f_N_per_m": 2, "f_over_D": 2, "f_over_rho": 2}


def _first_speed_interval(table: Table, point: dict, result: LookupResult) -> None:
    """Replace the linear-from-zero values in the first speed interval.

    Between V = 0 and the first non-zero node V1 a straight line from zero
    gives V1 / V times the drag. Drag is quadratic in V at a fixed cell, so
    the drag here is the lookup at V1 times (V / V1) ** 2. The columns
    drag / D and drag / rho scale the same way; Cd and drag / V^2 are taken at
    V1 (at V = 0 they are 0 or NaN). Re is linear in V, so its straight line is
    already exact and is kept.
    """
    v1 = table.axes["V"][1]
    at_v1 = lookup(table, {**point, "V": v1}, list(result.values))
    s = point["V"] / v1
    for c in result.values:
        if c in _V_SCALED:
            result.values[c] = at_v1.values[c] * s ** _V_SCALED[c]
        elif c in ("Cd", "f_over_V2"):
            result.values[c] = at_v1.values[c]
        else:
            continue
        # The replaced value comes from V1 alone, so the V = 0 corner (0 or
        # NaN) no longer enters it. Both diagnostics follow the V1 lookup.
        for current, replacement in ((result.nan_outputs, at_v1.nan_outputs),
                                     (result.nonfinite_mix, at_v1.nonfinite_mix)):
            if c in current and c not in replacement:
                current.remove(c)
            elif c in replacement and c not in current:
                current.append(c)
    for f in at_v1.flag_boundary:
        if f not in result.flag_boundary:
            result.flag_boundary.append(f)
            result.flags.pop(f, None)
