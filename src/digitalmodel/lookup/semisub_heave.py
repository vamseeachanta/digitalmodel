"""Lookup tables: semisubmersible heave natural period and heave RAO (P14 module 24).

Each cell calls :func:`digitalmodel.naval_architecture.semisub_heave.heave_screen`
(the function behind the Deckhand tool ``semisub_heave``) and tabulates what it
returns: waterplane area, stiffness, heave added mass, natural period,
cancellation period and the heave RAO. The cell repeats none of those formulas
for the tabulated result. The hand columns (``*_hand*``) are written out here on
purpose, because they are the invariants, not the result.

The hull family
---------------
A twin-pontoon semisubmersible in deep water, heading 0 deg, seawater
1.025 t/m3 and g = 9.80665 m/s2 (the module defaults):

* two rectangular pontoons, ``b_p`` wide and ``h_p`` high, centred at
  y = +/-30 m, each ``L_p = 120 m`` long whatever the column count, keel at
  z = -T;
* ``n`` circular columns of diameter ``D_c``, ``n / 2`` on each pontoon at a
  pitch of ``L_p / (n / 2)`` (60, 40 and 30 m), from the pontoon top
  (z = h_p - T) to 20 m above still water;
* mass = displacement: the hull floats freely at draught ``T``, so
  ``mass_t = rho (n pi D_c^2 / 4 (T - h_p) + 2 L_p b_p h_p)``;
* heave added mass from the module's pontoon coefficient path,
  ``a33 = C_a rho (pi / 4) b_p^2 L_p`` per pontoon (``Ca`` axis);
* damping as a fraction ``zeta`` of critical, ``B = 2 zeta sqrt(C (M + A))``,
  with C and M + A as the module returns them.

The column count is not an axis: the sweep tool refines every axis by
midpoints, and a count has no midpoint. One table per count
(:data:`COUNTS`: 4, 6 and 8 columns) shares one design.

Axes (each table): ``D_c`` column diameter (m), ``b_p`` pontoon width (m),
``h_p`` pontoon height (m), ``T`` draught (m), ``Ca`` pontoon added-mass
coefficient (-), ``zeta`` damping ratio (-). Members may touch without overlapping.
The ranges are synthetic screening inputs (see
``docs/lookup/semisub_heave/README.md``).

Invariants on every cell (:func:`invariants`):

1. no NaN or infinite value in the always-defined outputs;
2. the module's waterplane area equals ``n pi D_c^2 / 4`` and its added mass
   equals ``2 C_a rho (pi / 4) b_p^2 L_p`` (relative 1e-12);
3. ``T_n = 2 pi sqrt((m + a) / (rho g A_wp))`` with the hand values (relative
   1e-12): the module uses that form in every cell;
4. more waterplane area never lengthens the period: the same hull with
   fixed mass and added mass is probed with a 0.1 % diameter increase
   (decrease if widening would overlap columns). Along the diameter axis
   with mass equal to displacement the period does not rise;
5. more mass never shortens the period: mass 0.1 % larger (paired probe), and
   along ``T`` (more displacement, same waterplane) the period does not fall;
6. more added mass never shortens the period: ``C_a`` 0.1 % larger (paired
   probe), and along ``Ca`` and ``b_p`` the period does not fall;
7. damping does not change the natural period (along ``zeta``, and the damped
   call returns the same ``T_n``);
8. more damping never raises the RAO at any tabulated period (along ``zeta``).
"""

from __future__ import annotations

import math
from functools import lru_cache
from numbers import Integral
from typing import Mapping, Optional, Sequence

from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.naval_architecture.semisub_heave import (
    G,
    RHO_SEAWATER_T_M3,
    HeaveInput,
    Member,
    _num,
    heave_screen,
)

__all__ = [
    "AXES",
    "COUNTS",
    "TABLES",
    "MAX_CELLS",
    "RAO_PERIODS_S",
    "PONTOON_LENGTH_M",
    "column_pitch",
    "pontoon_length",
    "PONTOON_Y_M",
    "COLUMN_TOP_M",
    "COEFFICIENT_SOURCE",
    "members",
    "heave_input",
    "heave_cell",
    "build_table",
    "build_all",
    "invariants",
    "lookup_heave",
    "RAO_HULL",
    "RAO_AXES",
    "RAO_MAX_CELLS",
    "rao_curve_cell",
    "build_rao_table",
    "rao_invariants",
]

RHO = RHO_SEAWATER_T_M3
COUNTS = (4, 6, 8)
TABLES = tuple(f"columns_{n}" for n in COUNTS)
MAX_CELLS = {name: 50_000 for name in TABLES}
PONTOON_LENGTH_M = 120.0  # the same for every column count, so the count changes T_n
PONTOON_Y_M = 30.0  # pontoon centre lines at y = +/- 30 m
COLUMN_TOP_M = 20.0  # column tops above still water (no effect on linear heave)
RAO_PERIODS_S = (8.0, 12.0, 16.0, 20.0, 25.0)
PROBE_STEP = 1e-3  # relative step of the paired probes
EQUAL_REL_TOL = 1e-12
COEFFICIENT_SOURCE = (
    "swept coefficient (lookup table axis); 2D rectangle values 1.14 to 2.23 in "
    "DNV-RP-C205 (2010) Table D-1 (assumed range, see docs/lookup/semisub_heave/README.md)"
)

AXES = {
    "D_c": [6.0, 9.0, 12.0, 15.0, 18.0, 21.0, 24.0],
    "T": [13.0, 16.0, 20.0, 25.0, 30.0, 35.0, 40.0],
    "b_p": [6.0, 12.0, 18.0, 24.0, 30.0],
    "h_p": [4.0, 6.0, 8.0, 10.0, 12.0],
    "Ca": [0.5, 1.0, 1.5, 2.0, 2.5],
    "zeta": [0.005, 0.02, 0.05, 0.1, 0.2, 0.5],
}
_RAO_COLS = tuple(f"rao_T{t:02.0f}_m_m" for t in RAO_PERIODS_S)


def _f(x, name) -> float:
    """Check before conversion, including NumPy wrappers, as in the solver."""
    if isinstance(x, bool):
        raise TypeError(f"{name} must be a number, not a boolean")
    value = _num(name, x)
    if name == "D_c" and not 0 < value * value < math.inf:
        raise ValueError("D_c gives an unrepresentable waterplane area")
    return value


def _count(n) -> int:
    n = _num("n_columns", n)
    if n not in COUNTS:
        raise ValueError(f"n_columns must be one of {COUNTS}, got {n!r}")
    return int(n)


def pontoon_length(n_columns: int) -> float:
    _count(n_columns)
    return PONTOON_LENGTH_M


def column_pitch(n_columns: int) -> float:
    """Column pitch along a pontoon: 60, 40 and 30 m for 4, 6 and 8 columns."""
    return PONTOON_LENGTH_M / (_count(n_columns) // 2)


def _dimensions(D_c, b_p, h_p, T):
    D_c, b_p, h_p, T = _f(D_c, "D_c"), _f(b_p, "b_p"), _f(h_p, "h_p"), _f(T, "T")
    if not h_p < T:
        raise ValueError("h_p must be below the draught T: the columns must pierce the surface")
    return D_c, b_p, h_p, T


def members(n_columns: int, D_c: float, b_p: float, h_p: float, T: float) -> tuple:
    """Members of the twin-pontoon hull, still water at z = 0."""
    n = _count(n_columns)
    D_c, b_p, h_p, T = _dimensions(D_c, b_p, h_p, T)
    L = pontoon_length(n)
    out = [Member(name=f"pontoon {s:+d}", x_m=0.0, y_m=s * PONTOON_Y_M, z_bottom_m=-T,
                  z_top_m=h_p - T, length_m=L, width_m=b_p) for s in (-1, 1)]
    pitch = column_pitch(n)
    xs = [-0.5 * L + 0.5 * pitch + pitch * i for i in range(n // 2)]
    out += [Member(name=f"column {s:+d} {i}", x_m=x, y_m=s * PONTOON_Y_M, z_bottom_m=h_p - T,
                   z_top_m=COLUMN_TOP_M, diameter_m=D_c)
            for s in (-1, 1) for i, x in enumerate(xs)]
    return tuple(out)


def _volume(n: int, D_c: float, b_p: float, h_p: float, T: float) -> float:
    """Displaced volume, m3 (an input: mass = displacement)."""
    n = _count(n)
    D_c, b_p, h_p, T = _dimensions(D_c, b_p, h_p, T)
    return n * math.pi * D_c ** 2 / 4.0 * (T - h_p) + 2.0 * pontoon_length(n) * b_p * h_p


def heave_input(n_columns: int, D_c: float, b_p: float, h_p: float, T: float, Ca: float, *,
                mass_t: Optional[float] = None,
                damping_kn_s_m: Optional[float] = None) -> HeaveInput:
    """The module input of one hull; ``mass_t`` defaults to the displacement."""
    n = _count(n_columns)
    if mass_t is None:
        mass_t = RHO * _volume(n, D_c, b_p, h_p, T)
    return HeaveInput(members=members(n, D_c, b_p, h_p, T), mass_t=mass_t,
                      damping_kn_s_m=damping_kn_s_m, pontoon_added_mass_coefficient=_f(Ca, "Ca"),
                      coefficient_source=COEFFICIENT_SOURCE)


@lru_cache(maxsize=200_000, typed=True)
def _undamped(n: int, D_c: float, b_p: float, h_p: float, T: float, Ca: float) -> dict:
    """Module results that do not depend on damping, with the three paired probes."""
    inp = heave_input(n, D_c, b_p, h_p, T, Ca)
    r = heave_screen(inp, ())
    out = {
        "displacement_t": inp.mass_t,
        "Aw_m2": r.waterplane_area_m2,
        "stiffness_kn_m": r.stiffness_kn_m,
        "added_mass_t": r.added_mass_t,
        "Tn_s": r.natural_period_s,
        "Tc_s": math.nan if r.cancellation_period_s is None else r.cancellation_period_s,
        "has_cancellation": r.cancellation_period_s is not None,
    }
    # Paired probes: one input changed by PROBE_STEP, everything else held.
    # At the touching limit, compare with a smaller waterplane to avoid overlap.
    probe_d = D_c * (1 + PROBE_STEP)
    if probe_d > column_pitch(n):
        probe_d = D_c * (1 - PROBE_STEP)
    probe = heave_screen(heave_input(n, probe_d, b_p, h_p, T, Ca, mass_t=inp.mass_t), ())
    out["Tn_aw_probe_s"] = probe.natural_period_s
    out["Aw_probe_m2"] = probe.waterplane_area_m2
    heavier = heave_input(n, D_c, b_p, h_p, T, Ca, mass_t=inp.mass_t * (1 + PROBE_STEP))
    out["Tn_mass_probe_s"] = heave_screen(heavier, ()).natural_period_s
    more_added = heave_input(n, D_c, b_p, h_p, T, Ca * (1 + PROBE_STEP))
    out["Tn_added_probe_s"] = heave_screen(more_added, ()).natural_period_s
    return out


def _log_rao(value):
    return math.log10(_num("RAO", value))


def heave_cell(D_c: float, T: float, b_p: float, h_p: float, Ca: float, zeta: float, *,
               n_columns: int) -> dict:
    """One cell: module results for the hull and its RAO at damping ratio ``zeta``."""
    n = _count(n_columns)
    D_c, b_p, h_p, T = _dimensions(D_c, b_p, h_p, T)
    Ca, zeta = _f(Ca, "Ca"), _f(zeta, "zeta")
    row = dict(_undamped(n, D_c, b_p, h_p, T, Ca))
    tn = row["Tn_s"]
    b = 2.0 * zeta * math.sqrt(row["stiffness_kn_m"] * (row["displacement_t"] + row["added_mass_t"]))
    damped = heave_screen(heave_input(n, D_c, b_p, h_p, T, Ca, damping_kn_s_m=b),
                          RAO_PERIODS_S + (tn,))
    row["B_kn_s_m"] = b
    row["Tn_damped_s"] = damped.natural_period_s
    for col, v in zip(_RAO_COLS, damped.rao_m_m):
        row[col] = v
        # Store log10 as an alternative for the interpolation comparison.
        row[col.replace("_m_m", "_log10")] = _log_rao(v)
    row["rao_res_m_m"] = damped.rao_m_m[-1]
    row["rao_res_log10"] = _log_rao(damped.rao_m_m[-1])
    # Hand values (the invariants).
    L = pontoon_length(n)
    aw = n * math.pi * D_c ** 2 / 4.0
    a = 2.0 * Ca * RHO * math.pi / 4.0 * min(b_p, L) ** 2 * max(b_p, L)
    row["Aw_hand_m2"] = aw
    row["added_hand_t"] = a
    row["Tn_hand_s"] = 2.0 * math.pi * math.sqrt((row["displacement_t"] + a) / (RHO * G * aw))
    row["L_p_m"] = L
    row["column_overhangs"] = D_c > b_p
    return row


def _grid(overrides: Optional[Mapping[str, Sequence[float]]] = None, axes=AXES) -> dict:
    if overrides is None:
        overrides = {}
    if not isinstance(overrides, Mapping):
        raise ValueError("grid must map axis names to sequences")
    unknown = set(overrides) - set(axes)
    if unknown:
        raise KeyError(f"unknown axes {sorted(unknown)}; the table axes are {list(axes)}")
    for axis, nodes in overrides.items():
        if isinstance(nodes, (str, bytes, bytearray, memoryview, Mapping)):
            raise ValueError(f"{axis} must be a sequence of numeric nodes")
    # sweep casts to float, which would erase the type of a flag or numeric text.
    return {a: [_f(v, a) for v in overrides.get(a, values)] for a, values in axes.items()}


def _check_options(refine, max_cells):
    if not isinstance(refine, bool):
        raise ValueError("refine must be a boolean")
    if isinstance(max_cells, bool) or not isinstance(max_cells, Integral) or max_cells < 1:
        raise ValueError("max_cells must be a positive integer")


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
    tn_tol: float = 0.25,
    rao_log_tol: float = 0.1,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    Refinement inserts midpoints where neighbouring natural periods differ by
    more than ``tn_tol`` seconds, or neighbouring log10 resonant RAOs by more
    than ``rao_log_tol``, up to ``max_cells``. ``zeta`` refines geometrically,
    the other axes linearly.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    n = COUNTS[TABLES.index(name)]
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    _check_options(refine, max_cells)
    tn_tol = _num("tn_tol", tn_tol, allow_zero=True)
    rao_log_tol = _num("rao_log_tol", rao_log_tol, allow_zero=True)
    table = sweep(heave_cell, _grid(grid), {"n_columns": n},
                  refine_tol={"Tn_s": tn_tol, "rao_res_log10": rao_log_tol}, refine=refine,
                  axis_scale={"zeta": "log"}, max_cells=max_cells)
    table.meta.update({
        "table": name,
        "function": "digitalmodel.naval_architecture.semisub_heave.heave_screen",
        "n_columns": n,
        "pontoon_length_m": pontoon_length(n),
        "column_pitch_m": column_pitch(n),
        "pontoon_y_m": PONTOON_Y_M,
        "column_top_m": COLUMN_TOP_M,
        "water_depth": "deep (module default)",
        "heading_deg": 0.0,
        "rho_t_m3": RHO,
        "g_m_s2": G,
        "rao_periods_s": list(RAO_PERIODS_S),
        "units": {"D_c": "m", "T": "m", "b_p": "m", "h_p": "m", "Ca": "-", "zeta": "-",
                  "*_s": "s", "*_t": "t", "*_m2": "m2", "rao_*_m_m": "m/m"},
    })
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    """All three tables, keyed by name."""
    caps = dict(MAX_CELLS)
    if max_cells is not None:
        if not isinstance(max_cells, Mapping):
            raise ValueError("max_cells must map table names to cell limits")
        for name, limit in max_cells.items():
            if name not in TABLES:
                raise KeyError(f"unknown table {name!r}")
            _check_options(refine, limit)
            caps[name] = limit
    return {name: build_table(name, grid, refine=refine, max_cells=caps[name]) for name in TABLES}


# ---------------------------------------------------------------------------
# RAO curve of one reference hull: wave period x damping ratio
# ---------------------------------------------------------------------------
# The 6-axis tables cannot follow the RAO through the cancellation dip and the
# resonance peak within their cell cap. This 2-axis table holds the hull fixed
# (4 columns, the H1 hull of the README) so refinement can.
RAO_HULL = {"n_columns": 4, "D_c": 12.0, "T": 20.0, "b_p": 12.0, "h_p": 8.0, "Ca": 1.5}
RAO_AXES = {
    "period_s": [float(t) for t in range(5, 31)],
    "zeta": list(AXES["zeta"]),
}
RAO_MAX_CELLS = 20_000


def rao_curve_cell(period_s: float, zeta: float, *, n_columns: int, D_c: float, T: float,
                   b_p: float, h_p: float, Ca: float) -> dict:
    """Heave RAO of one hull at wave period ``period_s`` (s) and damping ratio ``zeta``."""
    n = _count(n_columns)
    period_s, zeta = _f(period_s, "period_s"), _f(zeta, "zeta")
    D_c, b_p, h_p, T = _dimensions(D_c, b_p, h_p, T)
    Ca = _f(Ca, "Ca")
    hull = _undamped(n, D_c, b_p, h_p, T, Ca)
    b = 2.0 * zeta * math.sqrt(hull["stiffness_kn_m"] * (hull["displacement_t"] + hull["added_mass_t"]))
    r = heave_screen(heave_input(n, D_c, b_p, h_p, T, Ca, damping_kn_s_m=b), (period_s,))
    rao = r.rao_m_m[0]
    return {"rao_m_m": rao, "rao_log10": _log_rao(rao),
            "B_kn_s_m": b, "Tn_s": r.natural_period_s,
            "Tc_s": math.nan if r.cancellation_period_s is None else r.cancellation_period_s}


def build_rao_table(grid: Optional[Mapping[str, Sequence[float]]] = None, *,
                    hull: Optional[Mapping[str, float]] = None, refine: bool = True,
                    max_cells: int = RAO_MAX_CELLS, log_tol: float = 0.02) -> Table:
    """Sweep :func:`rao_curve_cell` over wave period and damping ratio.

    Refinement inserts midpoints where neighbouring log10 RAOs differ by more
    than ``log_tol`` (about 5 %), which crowds nodes into the cancellation dip
    and the resonance peak.
    """
    _check_options(refine, max_cells)
    log_tol = _num("log_tol", log_tol, allow_zero=True)
    g = _grid(grid, RAO_AXES)
    fixed = RAO_HULL if hull is None else hull
    if not isinstance(fixed, Mapping) or set(fixed) != set(RAO_HULL):
        raise ValueError(f"hull must specify {list(RAO_HULL)}")
    fixed = {k: _count(v) if k == "n_columns" else _f(v, k) for k, v in fixed.items()}
    table = sweep(rao_curve_cell, g, fixed, refine_tol={"rao_log10": log_tol}, refine=refine,
                  axis_scale={"zeta": "log"}, max_cells=max_cells)
    table.meta.update({
        "table": "rao_curve",
        "function": "digitalmodel.naval_architecture.semisub_heave.heave_screen",
        "hull": fixed,
        "water_depth": "deep (module default)",
        "heading_deg": 0.0,
        "units": {"period_s": "s", "zeta": "-", "rao_m_m": "m/m", "B_kn_s_m": "kN s/m"},
    })
    return table


def rao_invariants() -> list:
    """Invariants of the RAO curve table."""
    return [NoNaN(("rao_m_m", "rao_log10", "B_kn_s_m", "Tn_s"), name="no NaN or infinite output"),
            Monotone("rao_m_m", "zeta", "non_increasing", rel_tol=EQUAL_REL_TOL,
                     name="rao_m_m non-increasing in zeta")]


def _rel_equal(a: float, b: float, tol: float = EQUAL_REL_TOL) -> bool:
    try:
        actual, reference = _num("actual", a), _num("reference", b)
    except ValueError:
        return False
    return abs(actual - reference) <= tol * reference


ALWAYS_DEFINED = ("displacement_t", "Aw_m2", "stiffness_kn_m", "added_mass_t", "Tn_s",
                  "B_kn_s_m", *_RAO_COLS, "rao_res_m_m", "Tn_hand_s", "Tn_aw_probe_s",
                  "Tn_mass_probe_s", "Tn_added_probe_s", "Aw_probe_m2", "Aw_hand_m2", "added_hand_t",
                  "Tn_damped_s", "L_p_m", "rao_res_log10",
                  *(col.replace("_m_m", "_log10") for col in _RAO_COLS))


def invariants(name: Optional[str] = None) -> list:
    """The declared invariants (the same for every table)."""
    if name is not None and name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    out = [RowRule("no NaN or infinite output",
                   lambda r: all(math.isfinite(r[k]) for k in ALWAYS_DEFINED)
                   and (math.isfinite(r["Tc_s"]) if r["has_cancellation"] else math.isnan(r["Tc_s"])))]
    out.append(RowRule("A_wp = n pi D_c^2 / 4", lambda r: _rel_equal(r["Aw_m2"], r["Aw_hand_m2"]),
                       lambda r: f"{r['Aw_m2']!r} vs {r['Aw_hand_m2']!r}"))
    out.append(RowRule("a33 = 2 Ca rho pi/4 b_p^2 L_p",
                       lambda r: _rel_equal(r["added_mass_t"], r["added_hand_t"]),
                       lambda r: f"{r['added_mass_t']!r} vs {r['added_hand_t']!r}"))
    out.append(RowRule("T_n = 2 pi sqrt((m + a) / (rho g A_wp))",
                       lambda r: _rel_equal(r["Tn_s"], r["Tn_hand_s"]),
                       lambda r: f"{r['Tn_s']!r} vs {r['Tn_hand_s']!r}"))
    out.append(RowRule("more waterplane (same mass) does not lengthen T_n",
                       lambda r: (r["Aw_probe_m2"] > r["Aw_m2"] and r["Tn_aw_probe_s"] <= r["Tn_s"])
                       or (r["Aw_probe_m2"] < r["Aw_m2"] and r["Tn_aw_probe_s"] >= r["Tn_s"]),
                       lambda r: f"{r['Tn_s']!r} -> {r['Tn_aw_probe_s']!r}"))
    out.append(RowRule("more mass does not shorten T_n",
                       lambda r: r["Tn_mass_probe_s"] >= r["Tn_s"],
                       lambda r: f"{r['Tn_s']!r} -> {r['Tn_mass_probe_s']!r}"))
    out.append(RowRule("more added mass does not shorten T_n",
                       lambda r: r["Tn_added_probe_s"] >= r["Tn_s"],
                       lambda r: f"{r['Tn_s']!r} -> {r['Tn_added_probe_s']!r}"))
    out.append(RowRule("damping does not change T_n",
                       lambda r: r["Tn_damped_s"] == r["Tn_s"],
                       lambda r: f"{r['Tn_s']!r} vs {r['Tn_damped_s']!r}"))
    out.append(Monotone("Tn_s", "D_c", "non_increasing", rel_tol=EQUAL_REL_TOL,
                        name="Tn_s non-increasing in D_c (mass = displacement)"))
    for axis in ("T", "Ca", "b_p"):
        out.append(Monotone("Tn_s", axis, "non_decreasing", rel_tol=EQUAL_REL_TOL,
                            name=f"Tn_s non-decreasing in {axis}"))
    for direction in ("non_increasing", "non_decreasing"):
        out.append(Monotone("Tn_s", "zeta", direction, rel_tol=EQUAL_REL_TOL,
                            name=f"Tn_s {direction} in zeta"))
    for col in (*_RAO_COLS, "rao_res_m_m"):
        out.append(Monotone(col, "zeta", "non_increasing", rel_tol=EQUAL_REL_TOL,
                            name=f"{col} non-increasing in zeta"))
    return out


def lookup_heave(table: Table, outputs: Optional[Sequence[str]] = None,
                 **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that names a missing or non-finite input.

    Positive coordinates beyond the grid are clamped and marked untrusted.
    Fixed hull inputs must match. Request numeric outputs here and read the
    categorical results from the returned flags.
    """
    if outputs is not None and (isinstance(outputs, str) or not outputs
                                or any(k not in table.outputs for k in outputs)):
        raise ValueError("outputs must be a nonempty sequence of numeric output names")
    clean = {a: _f(v, a) for a, v in point.items()}
    return lookup(table, clean, outputs)
