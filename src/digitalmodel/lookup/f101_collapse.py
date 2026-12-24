"""Lookup tables: DNV-ST-F101 external pressure (system collapse, propagation, combined loading).

Two tables, both built with :func:`digitalmodel.lookup.sweep` and checked with
:func:`digitalmodel.lookup.check`. Every cell calls the repository code; no
formula is repeated here.

**Collapse and propagation table** (:func:`build_collapse_table`). Axes:

* ``D_t``: outer diameter over the wall used in the formula, 10 to 60;
* ``ovality``: initial ovality f0 = (Dmax - Dmin)/D, 0 to 0.03;
* ``smys_mpa``: SMYS, 245 to 555 MPa (API 5L B to X80);
* ``alpha_fab``: fabrication factor, 0.85 to 1.00.

Each cell calls two implementations of the same equations:

* :mod:`digitalmodel.code_checks.dnv_os_f101` (``collapse_pressure``,
  ``elastic_collapse_pressure``, ``plastic_collapse_pressure``,
  ``propagation_pressure``), which takes ovality and fabrication factor as
  inputs;
* the DNV-ST-F101 strategy of the wall-thickness analyser
  (:class:`~digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101.DnvStF101Strategy`,
  ``run_checks``), which gives the design checks.

The strategy has no ovality input (its f0 is fixed at 0.005, #4277 item 20)
and takes the fabrication factor from a fabrication-type enum. To sweep both
on the same grid, the cell gives the strategy a copy of its factor set with
f0 = max(ovality, 0.005) (the floor the other module applies) and a material
record whose ``alpha_fab`` is the axis value. The strategy code is unchanged.
The wall has no fabrication tolerance and no corrosion allowance, so
t1 = t2 = t and D/t reads as D/t1 for collapse and D/t2 for propagation.

**Combined loading table** (:func:`build_combined_table`). Axes ``D_t``
(15 to 45), external pressure ``p_e_mpa`` (0 to 30) and bending moment as a
fraction of the strategy's plastic moment ``m_ratio`` (0 to 1), with no
tension and no internal pressure. Each cell calls the strategy's combined
check and, as the reference, ``code_checks.dnv_os_f101.local_buckling_lcc``
(the external-overpressure form after #5793) with the same capacities, so
only the interaction form differs.

Fixed inputs: D = 0.3239 m (results depend on D/t only), E = 207 GPa,
nu = 0.3, medium safety class, the 2013 factor set of the strategy
(alpha_U = 0.96, gamma_m = 1.15, gamma_SC 1.14 for collapse and propagation).
A design external pressure of 10 MPa (about 1,000 m of sea water) sets the
pass/fail flags of the first table; the capacities do not depend on it.
"""

from __future__ import annotations

import math
import numbers
from types import SimpleNamespace
from typing import Optional, Sequence

from digitalmodel.code_checks import dnv_os_f101 as cc
from digitalmodel.lookup.invariants import Monotone, NoNaN, NotAbove, RowRule
from digitalmodel.lookup.table import Table, sweep
from digitalmodel.structural.analysis.wall_thickness import (
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    SafetyClass,
)
from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import (
    DnvStF101Strategy,
)

__all__ = [
    "D_M",
    "E_MPA",
    "NU",
    "P_E_DESIGN_MPA",
    "collapse_cell",
    "combined_cell",
    "collapse_axes",
    "combined_axes",
    "build_collapse_table",
    "build_combined_table",
    "collapse_invariants",
    "combined_invariants",
    "split_disagreements",
    "solver_agreement",
]

D_M = 0.3239  # outer diameter held fixed, m; t = D / (D/t)
E_MPA = 207_000.0
NU = 0.3
SMTS_OVER_SMYS = 1.18  # SMTS only enters pressure containment, not reported here
P_E_DESIGN_MPA = 10.0
SAFETY_CLASS = SafetyClass.MEDIUM
COMBINED_SMYS_MPA = 450.0  # X65
COMBINED_ALPHA_FAB = 1.0
AGREE_ABS_MPA = 2e-6  # the strategy bisects to 1 Pa
AGREE_REL = 1e-6

COLLAPSE_FLAGS = ("collapse_pass", "propagation_pass")
COMBINED_FLAGS = ("module_pass", "reference_pass")


def _strategy(ovality: float) -> DnvStF101Strategy:
    s = DnvStF101Strategy()
    s._factors = {**s._factors, "f_0": max(ovality, cc.MINIMUM_OVALITY)}
    return s


def _material(smys_mpa: float, alpha_fab: float) -> SimpleNamespace:
    return SimpleNamespace(
        smys=smys_mpa * 1e6,
        smts=SMTS_OVER_SMYS * smys_mpa * 1e6,
        youngs_modulus=E_MPA * 1e6,
        poissons_ratio=NU,
        alpha_fab=alpha_fab,
    )


def collapse_cell(
    D_t: float,
    ovality: float,
    smys_mpa: float,
    alpha_fab: float,
    *,
    p_e_mpa: float = P_E_DESIGN_MPA,
) -> dict:
    """One cell of the collapse and propagation table (pressures in MPa)."""
    t = D_M / D_t
    strat = _strategy(ovality)
    f_y = strat._factors["f_y"] * smys_mpa  # alpha_U SMYS, the strategy's f_y
    p_el = cc.elastic_collapse_pressure(D_M, t, E_MPA, NU)
    p_p = cc.plastic_collapse_pressure(D_M, t, f_y, alpha_fab)
    p_c = cc.collapse_pressure(D_M, t, f_y, E_MPA, ovality, NU, alpha_fab)
    p_pr = cc.propagation_pressure(D_M, t, f_y, alpha_fab)

    geometry = PipeGeometry(D_M, t, 0.0, 0.0)
    loads = DesignLoads(external_pressure=p_e_mpa * 1e6)
    res = strat.run_checks(geometry, _material(smys_mpa, alpha_fab), loads,
                           DesignFactors(SAFETY_CLASS))
    col, prop, comb = res["collapse"], res["propagation_buckling"], res["combined_loading"]
    return {
        "p_c_mpa": p_c,
        "p_el_mpa": p_el,
        "p_p_mpa": p_p,
        "p_pr_mpa": p_pr,
        "pc_over_pp": p_c / p_p,
        "ppr_over_pc": p_pr / p_c,
        "f_0_used": max(ovality, cc.MINIMUM_OVALITY),
        "p_c_st_mpa": col[1]["p_c"] / 1e6,
        "p_pr_st_mpa": prop[1]["p_pr"] / 1e6,
        "p_c_design_mpa": col[1]["p_c_design"] / 1e6,
        "p_pr_design_mpa": prop[1]["p_pr_design"] / 1e6,
        "collapse_util": col[0],
        "propagation_util": prop[0],
        "combined_util_no_moment": comb[0],
        "collapse_pass": col[0] <= 1.0,
        "propagation_pass": prop[0] <= 1.0,
    }


def combined_cell(
    D_t: float,
    p_e_mpa: float,
    m_ratio: float,
    *,
    smys_mpa: float = COMBINED_SMYS_MPA,
    alpha_fab: float = COMBINED_ALPHA_FAB,
    ovality: float = cc.MINIMUM_OVALITY,
) -> dict:
    """One cell of the combined-loading table: the strategy and ``local_buckling_lcc``.

    The invariant key calls the comparator "the Eq. 5.28 form", the label in
    ``code_checks.dnv_os_f101``; the equation number is not checked against
    the licensed text.
    """
    t = D_M / D_t
    strat = _strategy(ovality)
    geometry = PipeGeometry(D_M, t, 0.0, 0.0)
    material = _material(smys_mpa, alpha_fab)
    factors = DesignFactors(SAFETY_CLASS)
    M_p = strat.compute_plastic_moment(geometry, material)
    S_p = strat.compute_plastic_tension(geometry, material)
    M = m_ratio * M_p
    loads = DesignLoads(external_pressure=p_e_mpa * 1e6, bending_moment=M)
    util, det = strat._check_combined_loading(geometry, material, loads, factors)
    p_c = det["p_c"]
    ref = cc.local_buckling_lcc(
        M, 0.0, 0.0, p_e_mpa * 1e6, M_p, S_p, p_c,
        gamma_m=factors.gamma_m, gamma_sc=factors.gamma_sc_other,
    )
    collapse_util, _ = strat._check_collapse(geometry, material, loads, factors)
    return {
        "module_util": util,
        "reference_util": math.sqrt(ref.utilisation),
        "reference_uf": ref.utilisation,
        "p_c_mpa": p_c / 1e6,
        "pe_over_pc": p_e_mpa * 1e6 / p_c,
        "collapse_util": collapse_util,
        "module_pass": util <= 1.0,
        "reference_pass": ref.passes,
    }


def collapse_axes() -> dict:
    """Base grid of the collapse and propagation table (1,008 cells).

    SMYS and alpha_fab enter mostly through the product alpha_fab f_y, so they
    start coarse and the refinement adds values where the result bends.
    """
    return {
        "D_t": [10.0, 12.0, 15.0, 18.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0, 50.0, 60.0],
        "ovality": [0.0, 0.0025, 0.005, 0.01, 0.015, 0.02, 0.03],
        "smys_mpa": [245.0, 360.0, 450.0, 555.0],
        "alpha_fab": [0.85, 0.93, 1.0],
    }


def combined_axes() -> dict:
    """Base grid of the combined-loading table (294 cells)."""
    return {
        "D_t": [15.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0],
        "p_e_mpa": [0.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0],
        "m_ratio": [0.0, 0.2, 0.4, 0.6, 0.8, 1.0],
    }


def _merge(axes: dict, given: dict) -> dict:
    return {k: list(given[k]) if given.get(k) is not None else v for k, v in axes.items()}


def build_collapse_table(
    D_t: Optional[Sequence[float]] = None,
    ovality: Optional[Sequence[float]] = None,
    smys_mpa: Optional[Sequence[float]] = None,
    alpha_fab: Optional[Sequence[float]] = None,
    *,
    refine: bool = True,
    max_cells: int = 20_000,
    ratio_tol: float = 0.02,
) -> Table:
    """Sweep collapse and propagation (defaults: the full grid, refined to ``max_cells``).

    Refinement adds midpoints where neighbouring p_c/p_p or p_pr/p_c differ by
    more than ``ratio_tol`` or a pass flag at :data:`P_E_DESIGN_MPA` flips.
    """
    grid = _merge(collapse_axes(), {"D_t": D_t, "ovality": ovality,
                                    "smys_mpa": smys_mpa, "alpha_fab": alpha_fab})
    table = sweep(
        collapse_cell,
        grid,
        flags=COLLAPSE_FLAGS,
        refine_tol={"pc_over_pp": ratio_tol, "ppr_over_pc": ratio_tol},
        refine=refine,
        axis_scale={"D_t": "log"},
        max_cells=max_cells,
    )
    table.meta.update(_meta("collapse"))
    return table


def build_combined_table(
    D_t: Optional[Sequence[float]] = None,
    p_e_mpa: Optional[Sequence[float]] = None,
    m_ratio: Optional[Sequence[float]] = None,
    *,
    refine: bool = True,
    max_cells: int = 6_000,
    util_tol: float = 0.05,
) -> Table:
    """Sweep the combined-loading check (no tension, no internal pressure)."""
    grid = _merge(combined_axes(), {"D_t": D_t, "p_e_mpa": p_e_mpa, "m_ratio": m_ratio})
    table = sweep(
        combined_cell,
        grid,
        flags=COMBINED_FLAGS,
        refine_tol={"module_util": util_tol, "reference_util": util_tol},
        refine=refine,
        max_cells=max_cells,
    )
    table.meta.update(_meta("combined"))
    return table


def _meta(kind: str) -> dict:
    out = {
        "functions": [
            "digitalmodel.code_checks.dnv_os_f101",
            "digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101."
            "DnvStF101Strategy",
        ],
        "D_m": D_M,
        "E_mpa": E_MPA,
        "nu": NU,
        "safety_class": SAFETY_CLASS.value,
        "strategy_edition": DnvStF101Strategy().edition_year,
        "fabrication_tolerance": 0.0,
        "corrosion_allowance": 0.0,
    }
    if kind == "collapse":
        out["p_e_design_mpa"] = P_E_DESIGN_MPA
    else:
        out.update({"smys_mpa": COMBINED_SMYS_MPA, "alpha_fab": COMBINED_ALPHA_FAB,
                    "ovality": cc.MINIMUM_OVALITY, "effective_tension": 0.0,
                    "internal_pressure": 0.0})
    return out


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
def _agree(a: float, b: float) -> bool:
    return abs(a - b) <= max(AGREE_ABS_MPA, AGREE_REL * max(abs(a), abs(b)))


def _same_pc(r) -> bool:
    return _agree(r["p_c_mpa"], r["p_c_st_mpa"])


def _same_ppr(r) -> bool:
    return _agree(r["p_pr_mpa"], r["p_pr_st_mpa"])


def _combined_not_below_collapse(r) -> bool:
    return r["combined_util_no_moment"] >= r["collapse_util"] * (1.0 - 1e-9)


COMBINED_VS_COLLAPSE = "combined check with no moment not below collapse check"


def collapse_invariants(with_axes: bool = True) -> list:
    """Declared invariants of the collapse and propagation table."""
    out = [
        NoNaN(["p_c_mpa", "p_pr_mpa", "p_c_st_mpa", "p_pr_st_mpa"]),
        NotAbove("p_pr_mpa", "p_c_mpa", name="propagation below collapse"),
        NotAbove("p_pr_st_mpa", "p_c_st_mpa", name="propagation below collapse (strategy)"),
        NotAbove("p_c_mpa", "p_el_mpa", name="collapse not above elastic"),
        NotAbove("p_c_mpa", "p_p_mpa", name="collapse not above plastic"),
        RowRule("collapse agrees between modules", _same_pc,
                lambda r: f"code_checks {r['p_c_mpa']:.9g} vs strategy {r['p_c_st_mpa']:.9g} MPa"),
        RowRule("propagation agrees between modules", _same_ppr,
                lambda r: f"code_checks {r['p_pr_mpa']:.9g} vs strategy {r['p_pr_st_mpa']:.9g} MPa"),
        RowRule(COMBINED_VS_COLLAPSE, _combined_not_below_collapse,
                lambda r: f"combined {r['combined_util_no_moment']:.6g} < collapse "
                          f"{r['collapse_util']:.6g} at p_e {P_E_DESIGN_MPA:g} MPa"),
    ]
    if with_axes:
        for col in ("p_c_mpa", "p_c_st_mpa"):
            out += [
                Monotone(col, "D_t", name=f"{col} non-increasing in D/t"),
                Monotone(col, "ovality", name=f"{col} non-increasing in ovality"),
                Monotone(col, "smys_mpa", "non_decreasing", name=f"{col} non-decreasing in SMYS"),
                Monotone(col, "alpha_fab", "non_decreasing",
                         name=f"{col} non-decreasing in alpha_fab"),
            ]
        for col in ("p_pr_mpa", "p_pr_st_mpa"):
            out += [
                Monotone(col, "D_t", name=f"{col} non-increasing in D/t"),
                Monotone(col, "smys_mpa", "non_decreasing", name=f"{col} non-decreasing in SMYS"),
                Monotone(col, "alpha_fab", "non_decreasing",
                         name=f"{col} non-decreasing in alpha_fab"),
            ]
    return out


def _module_pass_only_if_reference(r) -> bool:
    return r["reference_pass"] or not r["module_pass"]


def _combined_cell_not_below_collapse(r) -> bool:
    return r["m_ratio"] != 0.0 or r["module_util"] >= r["collapse_util"] * (1.0 - 1e-9)


def combined_invariants(with_axes: bool = True) -> list:
    """Declared invariants of the combined-loading table."""
    out = [
        NoNaN(["module_util", "reference_util"]),
        RowRule("module passes only where the Eq. 5.28 form passes",
                _module_pass_only_if_reference,
                lambda r: f"module {r['module_util']:.4f} pass, reference "
                          f"{r['reference_util']:.4f} fail"),
        RowRule(COMBINED_VS_COLLAPSE, _combined_cell_not_below_collapse,
                lambda r: f"combined {r['module_util']:.6g} < collapse {r['collapse_util']:.6g}"),
    ]
    if with_axes:
        for col in ("module_util", "reference_util"):
            out += [
                Monotone(col, "D_t", "non_decreasing", name=f"{col} non-decreasing in D/t"),
                Monotone(col, "p_e_mpa", "non_decreasing", name=f"{col} non-decreasing in p_e"),
                Monotone(col, "m_ratio", "non_decreasing", name=f"{col} non-decreasing in moment"),
            ]
    return out


# ---------------------------------------------------------------------------
# Explaining the combined-table disagreements and the solver differences
# ---------------------------------------------------------------------------
def _finite(*xs) -> bool:
    try:
        return all(math.isfinite(float(x)) for x in xs)
    except (TypeError, ValueError):
        return False


def _flag(x) -> bool:
    """True when ``x`` is a usable pass flag: a bool, NumPy bool or 0/1 integer."""
    if isinstance(x, bool) or type(x).__name__ in ("bool_", "bool"):
        return True
    return isinstance(x, numbers.Integral) and int(x) in (0, 1)


def _require(rows: list, cols: Sequence[str]) -> None:
    missing = [c for c in cols if rows and all(c not in r for r in rows)]
    if missing:
        raise KeyError(f"column(s) missing from every row: {', '.join(missing)}")


def split_disagreements(rows) -> dict:
    """Split the cells where the strategy passes and ``local_buckling_lcc`` fails.

    The two checks differ in two multipliers at zero tension:

    * pressure term: the strategy uses 1 (#5984), the comparator gamma_m gamma_SC
      = 1.15 x 1.14 = 1.311;
    * moment term: the strategy uses gamma_m ``DesignFactors.gamma_sc``
      (1.15 x 1.138 = 1.3087; ``gamma_sc`` is documented as the
      pressure-containment factor), the comparator gamma_m ``gamma_sc_other``
      (1.15 x 1.14 = 1.311).

    Each disagreement is recomputed with the comparator's pressure multiplier
    but the strategy's own moment multiplier. Where that still passes
    (<= 1), the pressure term alone does not explain the cell and the moment
    multiplier matters too. Each row needs both pass flags: a row where
    ``module_pass`` or ``reference_pass`` is absent, None, NaN or not a boolean
    is not a disagreement and is counted under ``not_evaluated``, as is a
    disagreement with a non-finite ``m_ratio`` or ``pe_over_pc``.
    """
    rows = list(rows)
    _require(rows, ("module_pass", "reference_pass", "m_ratio", "pe_over_pc"))
    f = DesignFactors(SAFETY_CLASS)
    k_moment = f.gamma_m * f.gamma_sc
    k_pressure = f.gamma_m * f.gamma_sc_other
    complete = [r for r in rows if _flag(r.get("module_pass")) and _flag(r.get("reference_pass"))]
    not_evaluated = len(rows) - len(complete)
    flips = [r for r in complete if bool(r["module_pass"]) and not bool(r["reference_pass"])]
    pressure_only, moment_too = 0, []
    for r in flips:
        m, q = r.get("m_ratio"), r.get("pe_over_pc")
        if not _finite(m, q):
            not_evaluated += 1
            continue
        u = math.hypot(k_moment * float(m), k_pressure * float(q))
        if u > 1.0:
            pressure_only += 1
        else:
            moment_too.append({
                **{a: float(r[a]) for a in ("D_t", "p_e_mpa", "m_ratio") if a in r},
                "p_c_mpa": float(r["p_c_mpa"]) if "p_c_mpa" in r else None,
                "util_pressure_corrected": u,
                "reference_util": float(r["reference_util"]) if "reference_util" in r else None,
            })
    return {
        "cells": len(flips),
        "pressure_factor_explains": pressure_only,
        "moment_factor_also_needed": len(moment_too),
        "not_evaluated": not_evaluated,
        "moment_multiplier_strategy": k_moment,
        "multiplier_comparator": k_pressure,
        "moment_cells": moment_too,
    }


def solver_agreement(rows, p_e_mpa: float = P_E_DESIGN_MPA) -> dict:
    """Largest difference between the cubic root and the strategy's bisection.

    ``p_c_mpa`` is the smallest positive root of the cubic
    (``code_checks.dnv_os_f101``); ``p_c_st_mpa`` is the strategy's bisection,
    stopped at a 1 Pa bracket. ``decision_changes`` counts cells where the
    collapse check at ``p_e_mpa`` (p_e gamma_m gamma_SC <= p_c) passes with one
    value and fails with the other. Rows with a non-finite value are counted
    under ``not_evaluated``.
    """
    rows = list(rows)
    _require(rows, ("p_c_mpa", "p_c_st_mpa"))
    f = DesignFactors(SAFETY_CLASS)
    demand = float(p_e_mpa) * f.gamma_m * f.gamma_sc_other
    max_abs = max_rel = 0.0
    changes = not_evaluated = n = 0
    for r in rows:
        a, b = r.get("p_c_mpa"), r.get("p_c_st_mpa")
        if not _finite(a, b) or float(a) == 0.0:
            not_evaluated += 1
            continue
        a, b = float(a), float(b)
        n += 1
        max_abs = max(max_abs, abs(b - a))
        max_rel = max(max_rel, abs(b / a - 1.0))
        changes += (demand <= a) != (demand <= b)
    return {"cells": n, "max_abs_mpa": max_abs, "max_rel": max_rel,
            "decision_changes": changes, "not_evaluated": not_evaluated}
