"""Lookup table: collapse of an out-of-round pipe under external pressure (pilot P14).

One table, built with :func:`digitalmodel.lookup.sweep` and checked with
:func:`digitalmodel.lookup.check`. Every cell calls the repository code; no
formula is repeated here.

Axes:

* ``D_t``: outer diameter over wall thickness, 5 to 100. A positive bore
  requires D/t above 2;
* ``ovality``: initial ovality f0 = (Dmax - Dmin)/D, 0 to 0.05 (the Deckhand
  tool's upper limit; DNV asks for a separate assessment above 0.03);
* ``smys_mpa``: SMYS of the API 5L grades B, X42, X46, X52, X56, X60, X65,
  X70 and X80 (245 to 555 MPa);
* ``alpha_fab``: fabrication factor, 0.85 (UOE), 0.93 (UO, TRB, ERW), 1.00
  (seamless).

Each cell calls:

* :func:`~digitalmodel.subsea.pipeline.pipeline_pressure_dnv.dnv_collapse_pressure`,
  the characteristic collapse pressure, with f0 as given (no floor) and the
  cell's alpha_fab. The Deckhand ``ovality_collapse`` tool ports this function.
  It is called three times: at f0, at f0 = 0 (round pipe) and at
  max(f0, 0.005) (the design basis);
* :func:`~digitalmodel.subsea.pipeline.pipeline_pressure_dnv.dnv_external_collapse_check`
  once per safety class (low, normal, high) at :data:`DESIGN_DEPTH_M`, with
  the cell's alpha_fab (keyword added to the check in #6541). It floors f0 at
  0.005;
* :func:`~digitalmodel.subsea.pipeline.pipeline_pressure.api_external_collapse_check`,
  the other ovality form in the package (API RP 1111 shell formula times
  g(delta) = 1/(1 + 20 delta)), for the seamless/ERW (0.7) and DSAW (0.6)
  collapse factors, with delta = (Dmax - Dmin)/(Dmax + Dmin) = f0/2;
* :func:`digitalmodel.lookup.f101_collapse.collapse_cell`, the cell of the
  round-pipe collapse table of #6009, at the same four inputs, so that the
  zero-ovality cells can be compared with that table.

Safety class and API route are categories, so they are columns of the same
cell, not axes. Fixed inputs: D = 0.3239 m (results depend on D/t only),
E = 207 GPa, nu = 0.3, no temperature de-rating, seawater 1025 kg/m3 and
:data:`DESIGN_DEPTH_M` for the pass flags. The allowable pressures do not
depend on the depth.
"""

from __future__ import annotations

import math
from numbers import Integral
from typing import Mapping, Optional, Sequence

from digitalmodel.code_checks.dnv_os_f101 import MINIMUM_OVALITY
from digitalmodel.common import validate as _v
from digitalmodel.lookup import f101_collapse as round_table
from digitalmodel.lookup.invariants import Monotone, NoNaN, NotAbove, RowRule
from digitalmodel.lookup.table import Table, sweep
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    PipeMaterial,
    api_external_collapse_check,
    api_ovality_reduction_factor,
)
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import (
    dnv_collapse_pressure,
    dnv_external_collapse_check,
)

__all__ = [
    "D_M",
    "E_MPA",
    "NU",
    "DESIGN_DEPTH_M",
    "SAFETY_CLASSES",
    "API_ROUTES",
    "GRADES",
    "FLAGS",
    "KNOWN_CAUSES",
    "cell",
    "axes",
    "build_table",
    "invariants",
    "zero_ovality_rows",
    "known_cause",
]

D_M = round_table.D_M  # 0.3239 m, the same as the #6009 table
E_MPA = round_table.E_MPA
NU = round_table.NU
SMTS_OVER_SMYS = 1.18  # SMTS is not used by collapse; PipeMaterial needs SMTS >= SMYS
DESIGN_DEPTH_M = 1000.0
SAFETY_CLASSES = ("low", "normal", "high")
API_ROUTES = ("seamless", "dsaw")  # API RP 1111 collapse factor 0.7 and 0.6
AGREE_REL = 1e-9

#: API 5L grade name to SMYS (MPa); the L-designation is the SMYS in MPa.
GRADES = {
    "B": 245.0, "X42": 290.0, "X46": 320.0, "X52": 360.0, "X56": 390.0,
    "X60": 415.0, "X65": 450.0, "X70": 485.0, "X80": 555.0,
}

FLAGS = tuple(f"pass_{sc}" for sc in SAFETY_CLASSES) + tuple(f"api_pass_{r}" for r in API_ROUTES)


def _node(name, raw):
    value = _v.finite(name, raw)
    # The inclusive bounds can conceal a violation when converted to float.
    if name == "ovality" and value == 0 and raw < 0:
        raise ValueError("ovality must be non-negative")
    if name == "alpha_fab" and value == 1 and raw > 1:
        raise ValueError("alpha_fab cannot exceed 1")
    return value


def cell(D_t: float, ovality: float, smys_mpa: float, alpha_fab: float) -> dict:
    """One cell (pressures in MPa).

    Accepted inputs: real scalars as ``digitalmodel.common.validate`` defines
    them (Python int, float, Fraction or Decimal; NumPy integer or float,
    including a 0-d array of one). Bool, None, text, complex, dates and
    durations (``np.timedelta64``) raise TypeError. Require D/t > 2, SMYS > 0,
    0 <= ovality < 2 - 4/(D/t) and 0 < alpha_fab <= 1. Reject unresolved comparisons.
    """
    D_t = _v.positive("D_t", D_t)
    if D_t <= 2:
        raise ValueError("D_t must exceed 2")
    smys_mpa = _v.positive("smys_mpa", smys_mpa)
    # The bore must be open at the minor diameter: D (1 - f0/2) > 2t.
    ovality = _v.in_range("ovality", _node("ovality", ovality), 0, 2 - 4 / D_t, high_inclusive=False)
    alpha_fab = _v.in_range("alpha_fab", _node("alpha_fab", alpha_fab), 0, 1, low_inclusive=False)
    try:
        return _pressures(D_t, ovality, smys_mpa, alpha_fab)
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("D_t, smys_mpa or alpha_fab exceeds numerical range") from exc


def _pressures(D_t, ovality, smys_mpa, alpha_fab):
    t = D_M / D_t
    mat = PipeMaterial(name="grade", SMYS=smys_mpa, SMTS=SMTS_OVER_SMYS * smys_mpa)
    kw = {"E": E_MPA, "nu": NU, "alpha_fab": alpha_fab}
    p_c = dnv_collapse_pressure(D_M, t, mat, f_0=ovality, **kw)
    p_c_round = dnv_collapse_pressure(D_M, t, mat, f_0=0.0, **kw)
    f_floor = max(ovality, MINIMUM_OVALITY)
    p_c_floor = dnv_collapse_pressure(D_M, t, mat, f_0=f_floor, **kw)
    ref = round_table.collapse_cell(D_t, ovality, smys_mpa, alpha_fab)
    # Outside the grid, cancellation or absolute solver tolerances can
    # produce a different root even when both pressures are finite.
    if p_c_floor <= 0 or not all(
        math.isclose(p_c_floor, ref[key], rel_tol=0.01) for key in ("p_c_mpa", "p_c_st_mpa")
    ):
        raise ValueError("Collapse solvers disagree by more than 1% or lost positive pressure")
    out = {
        "p_c_mpa": p_c,
        "p_c_round_mpa": p_c_round,
        "p_c_floor_mpa": p_c_floor,
        "knockdown": p_c / p_c_round,
        "pc_over_pp": p_c / ref["p_p_mpa"],
        "p_el_mpa": ref["p_el_mpa"],
        "p_p_mpa": ref["p_p_mpa"],
        "p_c_6009_mpa": ref["p_c_mpa"],
        "p_c_6009_st_mpa": ref["p_c_st_mpa"],
    }
    for sc in SAFETY_CLASSES:
        r = dnv_external_collapse_check(DESIGN_DEPTH_M, D_M, t, mat, sc, f_0=ovality,
                                        E=E_MPA, nu=NU, alpha_fab=alpha_fab)
        out["p_c_check_mpa"] = r["p_c"]
        out["f_0_used"] = r["f_0"]
        out["p_water_mpa"] = r["p_water"]
        out[f"p_allow_{sc}_mpa"] = r["p_allowable"]
        out[f"util_{sc}"] = r["utilization"]
        out[f"pass_{sc}"] = bool(r["pass"])
    delta = ovality / 2.0
    out["api_delta"] = delta
    out["api_g"] = api_ovality_reduction_factor(delta)
    for route in API_ROUTES:
        a = api_external_collapse_check(DESIGN_DEPTH_M, D_M, t, smys_mpa, ovality=delta,
                                        manufacturing=route)
        out["api_p_c_mpa"] = a["p_c"]
        out[f"api_p_allow_{route}_mpa"] = a["p_allowable"]
        out[f"api_util_{route}"] = a["utilization"]
        out[f"api_pass_{route}"] = bool(a["pass"])
    return out


def axes() -> dict:
    """Base grid (16 x 13 x 9 x 3 = 5,616 cells).

    Ordered so that the axis that bends most comes first: refinement ties are
    taken in axis order. ``0.005 - 5e-7`` and ``0.005`` sit either side of the
    0.005 ovality floor of the design check.
    """
    return {
        "D_t": [5.0, 8.0, 10.0, 12.0, 15.0, 18.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0,
                50.0, 60.0, 80.0, 100.0],
        "ovality": [0.0, 0.001, 0.0025, 0.005 - 5e-7, 0.005, 0.0075, 0.01, 0.015, 0.02,
                    0.025, 0.03, 0.04, 0.05],
        "smys_mpa": list(GRADES.values()),
        "alpha_fab": [0.85, 0.93, 1.0],
    }


def build_table(
    D_t: Optional[Sequence[float]] = None,
    ovality: Optional[Sequence[float]] = None,
    smys_mpa: Optional[Sequence[float]] = None,
    alpha_fab: Optional[Sequence[float]] = None,
    *,
    refine: bool = True,
    max_cells: int = 200_000,
    ratio_tol: float = 0.01,
) -> Table:
    """Sweep the table (defaults: the full grid, refined to ``max_cells``).

    Refinement adds midpoints where p_c/p_p or the ovality knock-down
    p_c/p_c(f0 = 0) changes by more than ``ratio_tol`` between neighbours, or a
    pass flag at :data:`DESIGN_DEPTH_M` flips.
    """
    given = {"D_t": D_t, "ovality": ovality, "smys_mpa": smys_mpa, "alpha_fab": alpha_fab}
    if not isinstance(refine, bool):
        raise TypeError("refine must be boolean")
    if not isinstance(max_cells, Integral):
        raise TypeError("max_cells must be an integer")
    _v.positive("max_cells", max_cells)
    ratio_tol = _v.non_negative("ratio_tol", ratio_tol)
    # sweep converts nodes to float before calling cell, losing input types.
    grid = axes()
    for name, nodes in given.items():
        if nodes is not None:
            if isinstance(nodes, (str, bytes, bytearray, memoryview, Mapping)):
                raise ValueError(f"{name} must be a sequence of numeric nodes")
            try:
                values = iter(nodes)
            except TypeError as exc:
                raise ValueError(f"{name} must be a sequence of numeric nodes") from exc
            grid[name] = [_node(name, node) for node in values]
    table = sweep(
        cell,
        grid,
        flags=FLAGS,
        refine_tol={"pc_over_pp": ratio_tol, "knockdown": ratio_tol},
        refine=refine,
        axis_scale={"D_t": "log"},
        max_cells=max_cells,
    )
    table.meta.update({
        "functions": [
            "digitalmodel.subsea.pipeline.pipeline_pressure_dnv.dnv_collapse_pressure",
            "digitalmodel.subsea.pipeline.pipeline_pressure_dnv.dnv_external_collapse_check",
            "digitalmodel.subsea.pipeline.pipeline_pressure.api_external_collapse_check",
            "digitalmodel.lookup.f101_collapse.collapse_cell",
        ],
        "D_m": D_M, "E_mpa": E_MPA, "nu": NU, "design_depth_m": DESIGN_DEPTH_M,
        "rho_sw": 1025.0, "temp_derating_mpa": 0.0, "api_delta": "ovality / 2",
    })
    return table


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
def _same(a: float, b: float) -> bool:
    return abs(a - b) <= AGREE_REL * max(abs(a), abs(b))


ZERO_CHAR = "zero ovality: characteristic equals round-pipe min(p_el, p_p) of #6009"
ZERO_CHECK = "zero ovality: design check p_c equals #6009 p_c"
FLOOR_AGREES = "characteristic at max(f0, 0.005) equals #6009 p_c"
CHECK_USES_ALPHA_FAB = "design check p_c equals characteristic at max(f0, 0.005), same alpha_fab"
CLASS_ORDER = ("p_allow_high_mpa", "p_allow_normal_mpa", "p_allow_low_mpa")

#: Columns that must not rise with ovality or D/t and not fall with SMYS.
CAPACITY_COLUMNS = (
    "p_c_mpa", "p_c_floor_mpa", "p_c_check_mpa", "p_allow_low_mpa", "p_allow_normal_mpa",
    "p_allow_high_mpa", "api_p_allow_seamless_mpa", "api_p_allow_dsaw_mpa",
)

#: Invariant name to the issue that explains its breaks. Empty: every invariant holds on
#: main. #6383 (the check took alpha_fab = 1.0) was fixed by #6541; ZERO_CHECK and
#: CHECK_USES_ALPHA_FAB are not listed, so a return of that fault fails the tests.
KNOWN_CAUSES: dict = {}


def _zero_char(r) -> bool:
    return r["ovality"] != 0.0 or _same(r["p_c_mpa"], min(r["p_el_mpa"], r["p_p_mpa"]))


def _zero_check(r) -> bool:
    return r["ovality"] != 0.0 or _same(r["p_c_check_mpa"], r["p_c_6009_mpa"])


def invariants(with_axes: bool = True) -> list:
    """Declared invariants of the table."""
    if not isinstance(with_axes, bool):
        raise TypeError("with_axes must be boolean")
    out = [
        NoNaN(),
        NotAbove("p_c_mpa", "p_c_round_mpa", name="ovality never raises p_c above the round pipe"),
        NotAbove("p_c_mpa", "p_el_mpa", name="collapse not above elastic"),
        NotAbove("p_c_mpa", "p_p_mpa", name="collapse not above plastic"),
        NotAbove("api_p_allow_seamless_mpa", "api_p_c_mpa",
                 factor=0.7, name="API allowable not above 0.7 p_c of the round pipe"),
        NotAbove("api_p_allow_dsaw_mpa", "api_p_allow_seamless_mpa",
                 name="API DSAW allowable not above seamless"),
        NotAbove(CLASS_ORDER[0], CLASS_ORDER[1], name="high class allowable not above normal"),
        NotAbove(CLASS_ORDER[1], CLASS_ORDER[2], name="normal class allowable not above low"),
        RowRule(ZERO_CHAR, _zero_char,
                lambda r: f"p_c {r['p_c_mpa']:.12g} vs min(p_el, p_p) "
                          f"{min(r['p_el_mpa'], r['p_p_mpa']):.12g} MPa"),
        RowRule(ZERO_CHECK, _zero_check,
                lambda r: f"check p_c {r['p_c_check_mpa']:.9g} vs #6009 {r['p_c_6009_mpa']:.9g} MPa"
                          f" at alpha_fab {r['alpha_fab']:g}"),
        RowRule(FLOOR_AGREES, lambda r: _same(r["p_c_floor_mpa"], r["p_c_6009_mpa"]),
                lambda r: f"{r['p_c_floor_mpa']:.12g} vs {r['p_c_6009_mpa']:.12g} MPa"),
        RowRule(CHECK_USES_ALPHA_FAB, lambda r: _same(r["p_c_check_mpa"], r["p_c_floor_mpa"]),
                lambda r: f"check p_c {r['p_c_check_mpa']:.9g} vs characteristic "
                          f"{r['p_c_floor_mpa']:.9g} MPa at alpha_fab {r['alpha_fab']:g}"),
    ]
    if with_axes:
        for col in CAPACITY_COLUMNS + ("p_c_round_mpa",):
            if col != "p_c_round_mpa":
                out.append(Monotone(col, "ovality", name=f"{col} non-increasing in ovality"))
            out += [
                Monotone(col, "D_t", name=f"{col} non-increasing in D/t"),
                Monotone(col, "smys_mpa", "non_decreasing", name=f"{col} non-decreasing in SMYS"),
                Monotone(col, "alpha_fab", "non_decreasing",
                         name=f"{col} non-decreasing in alpha_fab"),
            ]
    return out


def zero_ovality_rows(table: Table) -> list:
    """Rows at f0 = 0 with the #6009 values beside this table's values."""
    keys = ("D_t", "smys_mpa", "alpha_fab", "p_c_mpa", "p_el_mpa", "p_p_mpa",
            "p_c_check_mpa", "p_c_6009_mpa", "p_c_6009_st_mpa")
    return [{k: r[k] for k in keys} for r in table if r["ovality"] == 0.0]


def known_cause(name: str) -> Optional[int]:
    """Issue number that explains breaks of invariant ``name`` (None if unknown)."""
    return KNOWN_CAUSES.get(name)
