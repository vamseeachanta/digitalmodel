"""Lookup table: propagating buckle pressure and buckle arrestor need.

One table, built with :func:`digitalmodel.lookup.sweep` and checked with
:func:`digitalmodel.lookup.check`. Every cell calls the repository code; no
formula is repeated here. Axes:

* ``D_t``: outer diameter over wall thickness, 5 to 80 (the DNV formula is
  stated for 15 < D/t2 < 45; the modules accept any D/t above 2);
* ``smys_mpa``: SMYS, 245 to 555 MPa (API 5L B to X80);
* ``alpha_fab``: fabrication factor, 0.85 to 1.00;
* ``depth_m``: water depth, 0 to 4,000 m (the range of the Deckhand tool).

Each cell calls four implementations:

* :mod:`digitalmodel.code_checks.dnv_os_f101` ``propagation_pressure`` and
  ``propagation_check`` (DNV propagation criterion, fabrication factor as an
  input), at the three safety classes;
* the DNV-ST-F101 strategy of the wall-thickness analyser
  (``DnvStF101Strategy._check_propagation_buckling``), with a material record
  whose ``alpha_fab`` is the axis value;
* :mod:`digitalmodel.subsea.pipeline.pipeline_pressure_dnv`
  ``dnv_propagating_buckle_check``, which takes water depth and fixes
  alpha_fab at 1.0 (seamless);
* :mod:`digitalmodel.subsea.pipeline.pipeline_pressure` API RP 1111 functions
  ``api_propagating_buckle_check``, ``api_arrestor_limit`` and
  ``api_collapse_pressure``. The Deckhand ``propagating_buckle`` tool ports
  these. They take no fabrication factor.

Fixed inputs: D = 0.3239 m (results depend on D/t only), no fabrication
tolerance and no corrosion allowance (t1 = t2 = t), empty pipe (p_min = 0),
seawater 1,025 kg/m3, g = 9.81 m/s2, E = 207 GPa, nu = 0.3, initial ovality
0.005 for the DNV collapse pressure, f_y = 0.96 SMYS, gamma_m = 1.15 and
gamma_SC (other limit states) 1.04 / 1.14 / 1.26 for low / medium / high.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from numbers import Integral, Real
from types import SimpleNamespace
from typing import Optional, Sequence

import numpy as np

from digitalmodel.code_checks import dnv_os_f101 as cc
from digitalmodel.common.limits import within_limit
from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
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
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.pipeline import pipeline_pressure_dnv as ppd

__all__ = [
    "D_M",
    "E_MPA",
    "NU",
    "RHO_SW",
    "G",
    "DT_RANGE",
    "FLAGS",
    "LOOKUP_FLAGS",
    "cell",
    "axes",
    "build_table",
    "invariants",
    "dt_below_crossing",
]

D_M = 0.3239  # outer diameter held fixed, m; t = D / (D/t)
E_MPA = 207_000.0
NU = 0.3
OVALITY = cc.MINIMUM_OVALITY
RHO_SW = 1025.0
G = 9.81
SMTS_OVER_SMYS = 1.18  # SMTS only enters PipeMaterial validation, not reported
ALPHA_U = 0.96
GAMMA_M = 1.15
GAMMA_SC_OTHER = {"low": 1.04, "medium": 1.14, "high": 1.26}
#: D/t range stated with the DNV propagation formula (DNV-OS-F101, 2010 and 2013).
DT_RANGE = (15.0, 45.0)
AGREE_REL = 1e-12

FLAGS = ("dnv_arrestor_needed", "api_arrestor_needed")
#: Other boolean columns. They are flags for :func:`~digitalmodel.lookup.table.lookup`
#: (a corner disagreement is a ``flag_boundary``, never an averaged fraction) but
#: do not drive refinement, so the refined grid is the one built from ``FLAGS``.
LOOKUP_FLAGS = ("sub_arrestors_required", "in_dnv_dt_range")


def _is_bool(x) -> bool:
    return isinstance(x, (bool, np.bool_))


def _finite_number(x) -> Optional[float]:
    if isinstance(x, (bool, np.timedelta64)) or not isinstance(x, Real):
        return None
    try:
        value = float(x)
    except OverflowError:
        return None
    return value if math.isfinite(value) else None


def _number(name, x) -> float:
    value = _finite_number(x)
    if value is None or (value == 0 and x != 0):
        raise ValueError(f"{name} must be a finite real number")
    if name == "alpha_fab" and value == 1 and x > 1:
        raise ValueError("alpha_fab must be in (0, 1]")
    # Preserve the open interval when a wider scalar rounds onto an endpoint.
    if name == "D_t" and value in DT_RANGE and DT_RANGE[0] < x < DT_RANGE[1]:
        return math.nextafter(value, sum(DT_RANGE) / 2)
    return value


def _positive_integer(name, x):
    if isinstance(x, (bool, np.timedelta64)) or not isinstance(x, Integral) or x < 1:
        raise ValueError(f"{name} must be a positive integer")
    return int(x)


def _material(smys_mpa: float, alpha_fab: float) -> SimpleNamespace:
    return SimpleNamespace(
        smys=smys_mpa * 1e6,
        smts=SMTS_OVER_SMYS * smys_mpa * 1e6,
        youngs_modulus=E_MPA * 1e6,
        poissons_ratio=NU,
        alpha_fab=alpha_fab,
    )


def cell(D_t: float, smys_mpa: float, alpha_fab: float, depth_m: float) -> dict:
    """One cell (pressures in MPa, depths in m).

    D_t > 2, smys_mpa > 0, 0 < alpha_fab <= 1 and depth_m >= 0.
    Direct calls may extend beyond the grid. Check in_dnv_dt_range before use.
    """
    D_t = _number("D_t", D_t)
    smys_mpa = _number("smys_mpa", smys_mpa)
    alpha_fab = _number("alpha_fab", alpha_fab)
    depth_m = _number("depth_m", depth_m)
    if D_t <= 2 or (1 / D_t) ** 3 == 0:
        raise ValueError("D_t must exceed 2 and give a representable collapse pressure")
    if smys_mpa <= 0 or not math.isfinite(SMTS_OVER_SMYS * smys_mpa * 1e6):
        raise ValueError("smys_mpa must be positive and give finite strengths in Pa")
    if not 0 < alpha_fab <= 1:
        raise ValueError("alpha_fab must be in (0, 1]")
    if depth_m < 0 or not math.isfinite(depth_m * RHO_SW * G):
        raise ValueError("depth_m must be non-negative and give finite pressure in Pa")
    try:
        row = _cell(D_t, smys_mpa, alpha_fab, depth_m)
    except ArithmeticError as exc:
        raise ValueError("D_t, smys_mpa, alpha_fab or depth_m exceeds numerical limits") from exc
    if not all(math.isfinite(x) for x in row.values()):
        raise ValueError("D_t, smys_mpa, alpha_fab or depth_m gave a non-finite result")
    return row


def _cell(D_t, smys_mpa, alpha_fab, depth_m):
    t = D_M / D_t
    f_y = ALPHA_U * smys_mpa
    p_e = pp.api_water_pressure(depth_m, rho_sw=RHO_SW, g=G)

    # code_checks.dnv_os_f101: propagation pressure and criterion, three classes
    p_pr = cc.propagation_pressure(D_M, t, f_y, alpha_fab)
    chk = {
        sc: cc.propagation_check(p_e, D_M, t, f_y, alpha_fab, gamma_m=GAMMA_M, gamma_sc=g)
        for sc, g in GAMMA_SC_OTHER.items()
    }
    med = chk["medium"]
    p_c = cc.collapse_pressure(D_M, t, f_y, E_MPA, OVALITY, NU, alpha_fab)

    # Wall-thickness strategy (DNV-ST-F101 class), medium safety class
    strat = DnvStF101Strategy()
    util_st, det = strat._check_propagation_buckling(
        PipeGeometry(D_M, t, 0.0, 0.0),
        _material(smys_mpa, alpha_fab),
        DesignLoads(external_pressure=p_e * 1e6),
        DesignFactors(SafetyClass.MEDIUM),
    )

    # subsea.pipeline.pipeline_pressure_dnv: takes depth, alpha_fab fixed at 1.0
    mat = pp.PipeMaterial(name="sweep", SMYS=smys_mpa, SMTS=SMTS_OVER_SMYS * smys_mpa)
    sub = ppd.dnv_propagating_buckle_check(depth_m, D_M, t, mat, "normal", RHO_SW)

    # API RP 1111 functions (no fabrication factor)
    api = pp.api_propagating_buckle_check(depth_m, D_M, t, smys_mpa, RHO_SW)
    api_lim = pp.api_arrestor_limit(D_M, t, smys_mpa, rho_sw=RHO_SW, g=G)
    api_pc = pp.api_collapse_pressure(D_M, t, smys_mpa, E_MPA, NU)

    return {
        "t_m": t,
        "p_e_mpa": p_e,
        # code_checks
        "p_pr_mpa": p_pr,
        "p_pr_design_mpa": med.propagation_resistance,
        "util": med.utilisation,
        "util_low": chk["low"].utilisation,
        "util_high": chk["high"].utilisation,
        "dnv_arrestor_depth_m": med.propagation_resistance * 1e6 / (RHO_SW * G),
        "p_c_mpa": p_c,
        "ppr_over_pc": p_pr / p_c,
        "in_dnv_dt_range": DT_RANGE[0] < D_t < DT_RANGE[1],
        # strategy
        "p_pr_st_mpa": det["p_pr"] / 1e6,
        "util_st": util_st,
        # pipeline_pressure_dnv (seamless only)
        "p_pr_sub_mpa": sub["p_pr"],
        "util_sub": sub["utilization"],
        "sub_arrestors_required": bool(sub["arrestors_required"]),
        # API RP 1111
        "api_p_p_mpa": api["p_p"],
        "api_util": api["utilization"],
        "api_arrestor_depth_m": api_lim["water_depth"],
        "api_transition_depth_m": pp.api_transition_water_depth(D_M, t, smys_mpa, RHO_SW, G),
        "api_p_c_mpa": api_pc,
        "api_pp_over_pc": api["p_p"] / api_pc,
        # flags
        "dnv_arrestor_needed": bool(med.propagates),
        "api_arrestor_needed": bool(api["arrestors_required"]),
    }


def axes() -> dict:
    """Base grid (1,536 cells). D/t 15 and 45 are the ends of the DNV range."""
    return {
        "D_t": [5.0, 6.0, 7.0, 8.0, 10.0, 12.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0,
                50.0, 60.0, 80.0],
        "smys_mpa": [245.0, 360.0, 450.0, 555.0],
        "alpha_fab": [0.85, 0.93, 1.0],
        "depth_m": [0.0, 250.0, 500.0, 1000.0, 1500.0, 2000.0, 3000.0, 4000.0],
    }


def build_table(
    D_t: Optional[Sequence[float]] = None,
    smys_mpa: Optional[Sequence[float]] = None,
    alpha_fab: Optional[Sequence[float]] = None,
    depth_m: Optional[Sequence[float]] = None,
    *,
    refine: bool = True,
    max_cells: int = 150_000,
    ratio_tol: float = 0.02,
) -> Table:
    """Sweep the table (defaults: the full grid, refined up to ``max_cells``).

    Refinement adds midpoints where neighbouring p_pr/p_c (DNV) or p_p/p_c
    (API) differ by more than ``ratio_tol``, or an arrestor flag in ``FLAGS``
    flips. The ``LOOKUP_FLAGS`` columns are registered as flags afterwards.
    A custom D_t axis spanning both DNV limits needs a node between them.
    """
    given = {"D_t": D_t, "smys_mpa": smys_mpa, "alpha_fab": alpha_fab, "depth_m": depth_m}
    if not _is_bool(refine):
        raise ValueError("refine must be boolean")
    max_cells = _positive_integer("max_cells", max_cells)
    ratio_tol = _number("ratio_tol", ratio_tol)
    if ratio_tol < 0:
        raise ValueError("ratio_tol must be non-negative")
    grid = axes()
    for key, values in given.items():
        if values is not None:
            if isinstance(values, (str, bytes, bytearray, memoryview)):
                raise ValueError(f"{key} must be a sequence of numbers")
            try:
                grid[key] = [_number(key, x) for x in values]
            except TypeError as exc:
                raise ValueError(f"{key} must be a sequence of numbers") from exc
            if not grid[key]:
                raise ValueError(f"{key} cannot be empty")
    # Otherwise both outside corners would give a trusted False throughout the interval.
    dt = grid["D_t"]
    low, high = DT_RANGE
    if min(dt) <= low and max(dt) >= high and not any(low < x < high for x in dt):
        raise ValueError("D_t spanning both DNV limits needs an interior node")
    table = sweep(
        cell,
        grid,
        flags=FLAGS,
        refine_tol={"ppr_over_pc": ratio_tol, "api_pp_over_pc": ratio_tol},
        refine=refine,
        axis_scale={"D_t": "log"},
        max_cells=max_cells,
    )
    table.flags = list(FLAGS) + list(LOOKUP_FLAGS)
    table.outputs = [c for c in table.outputs if c not in LOOKUP_FLAGS]
    table.meta.update({
        "functions": [
            "digitalmodel.code_checks.dnv_os_f101.propagation_check",
            "digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101."
            "DnvStF101Strategy._check_propagation_buckling",
            "digitalmodel.subsea.pipeline.pipeline_pressure_dnv.dnv_propagating_buckle_check",
            "digitalmodel.subsea.pipeline.pipeline_pressure.api_propagating_buckle_check",
        ],
        "D_m": D_M, "E_mpa": E_MPA, "nu": NU, "ovality": OVALITY, "rho_sw": RHO_SW, "g": G,
        "alpha_U": ALPHA_U, "gamma_m": GAMMA_M, "gamma_sc_other": GAMMA_SC_OTHER,
        "safety_class_of_flags": "medium", "p_min_mpa": 0.0,
        "fabrication_tolerance": 0.0, "corrosion_allowance": 0.0,
        "dnv_dt_range": list(DT_RANGE),
    })
    return table


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
def _agree(a: float, b: float, rel: float = AGREE_REL) -> bool:
    a, b = _finite_number(a), _finite_number(b)
    return a is not None and b is not None and math.isclose(a, b, rel_tol=rel)


def _rule_agree(name: str, a: str, b: str, only_seamless: bool = False) -> RowRule:
    def ok(r) -> bool:
        if only_seamless and r["alpha_fab"] != 1.0:
            return True
        return _agree(r[a], r[b])

    return RowRule(name, ok, lambda r: f"{a} {r[a]:.12g} vs {b} {r[b]:.12g}")


def _flags_agree(r) -> bool:
    if not _is_bool(r["sub_arrestors_required"]):
        return False
    if r["alpha_fab"] != 1.0:
        return True
    return r["dnv_arrestor_needed"] == r["sub_arrestors_required"]


def _class_order(r) -> bool:
    return r["util_low"] <= r["util"] * (1 + 1e-12) and r["util"] <= r["util_high"] * (1 + 1e-12)


def _dnv_flag_matches_depth(r) -> bool:
    d, lim = r["depth_m"], r["dnv_arrestor_depth_m"]
    flag = r["dnv_arrestor_needed"]
    return _is_bool(flag) and flag == (not within_limit(d, lim))


def _api_flag_matches_depth(r) -> bool:
    d, lim = r["depth_m"], r["api_arrestor_depth_m"]
    flag = r["api_arrestor_needed"]
    return _is_bool(flag) and flag == within_limit(lim, d)


def _below_collapse(name, pressure, collapse):
    return RowRule(name, lambda r: r[pressure] < r[collapse],
                   lambda r: f"{pressure} {r[pressure]} >= {collapse} {r[collapse]}")


PPR_BELOW_PC = "DNV propagation below collapse"
API_PP_BELOW_PC = "API propagation below API collapse"


def invariants(with_axes: bool = True) -> list:
    """Declared invariants of the table."""
    if not _is_bool(with_axes):
        raise ValueError("with_axes must be boolean")
    out = [
        NoNaN(),
        RowRule("DNV range flag matches D/t", lambda r: _is_bool(r["in_dnv_dt_range"])
                and r["in_dnv_dt_range"] == (DT_RANGE[0] < r["D_t"] < DT_RANGE[1])),
        _below_collapse(PPR_BELOW_PC, "p_pr_mpa", "p_c_mpa"),
        _below_collapse(API_PP_BELOW_PC, "api_p_p_mpa", "api_p_c_mpa"),
        _rule_agree("p_pr agrees: code_checks and strategy", "p_pr_mpa", "p_pr_st_mpa"),
        _rule_agree("utilisation agrees: code_checks and strategy", "util", "util_st"),
        _rule_agree("p_pr agrees: code_checks and pipeline_pressure_dnv (seamless)",
                    "p_pr_mpa", "p_pr_sub_mpa", only_seamless=True),
        _rule_agree("utilisation agrees: code_checks and pipeline_pressure_dnv (seamless)",
                    "util", "util_sub", only_seamless=True),
        RowRule("arrestor flag agrees: code_checks and pipeline_pressure_dnv (seamless)",
                _flags_agree,
                lambda r: f"code_checks {r['dnv_arrestor_needed']} vs "
                          f"pipeline_pressure_dnv {r['sub_arrestors_required']}"),
        RowRule("utilisation low <= medium <= high safety class", _class_order,
                lambda r: f"{r['util_low']:.6g}, {r['util']:.6g}, {r['util_high']:.6g}"),
        RowRule("DNV arrestor flag set beyond the arrestor depth only", _dnv_flag_matches_depth,
                lambda r: f"flag {r['dnv_arrestor_needed']} at {r['depth_m']:g} m, "
                          f"limit {r['dnv_arrestor_depth_m']:.6g} m"),
        RowRule("API arrestor flag set at or beyond the arrestor depth", _api_flag_matches_depth,
                lambda r: f"flag {r['api_arrestor_needed']} at {r['depth_m']:g} m, "
                          f"limit {r['api_arrestor_depth_m']:.6g} m"),
    ]
    if with_axes:
        for col in ("p_pr_mpa", "p_pr_st_mpa", "p_pr_sub_mpa", "api_p_p_mpa"):
            out += [
                Monotone(col, "D_t", name=f"{col} non-increasing in D/t (thicker wall)"),
                Monotone(col, "smys_mpa", "non_decreasing",
                         name=f"{col} non-decreasing in SMYS"),
                Monotone(col, "alpha_fab", "non_decreasing",
                         name=f"{col} non-decreasing in alpha_fab"),
            ]
        for col in ("util", "util_low", "util_high", "util_st", "util_sub", "api_util"):
            out += [
                Monotone(col, "depth_m", "non_decreasing",
                         name=f"{col} non-decreasing in depth"),
                Monotone(col, "D_t", "non_decreasing", name=f"{col} non-decreasing in D/t"),
                Monotone(col, "smys_mpa", name=f"{col} non-increasing in SMYS"),
                Monotone(col, "alpha_fab", name=f"{col} non-increasing in alpha_fab"),
            ]
    return out


#: Deckhand ``propagating_buckle`` result fields and the table columns they port.
TOOL_FIELDS = {
    "propagating_buckle_pressure_mpa": "api_p_p_mpa",
    "arrestor_water_depth_limit_m": "api_arrestor_depth_m",
    "transition_water_depth_m": "api_transition_depth_m",
    "external_pressure_mpa": "p_e_mpa",
    "external_to_arrestor_limit_ratio": "api_util",
}
TOOL_FLAG = ("depth_exceeds_arrestor_limit", "api_arrestor_needed")


def tool_check(cases, rel: float = 1e-12) -> dict:
    """Compare captured Deckhand ``propagating_buckle`` results with direct cells.

    Each case gives ``D_t``, ``smys_mpa``, ``depth_m`` (None when the tool was
    called without a depth) and the tool's ``result``. The API columns do not
    depend on alpha_fab, so the cell is evaluated at alpha_fab = 1.0.

    Evidence that is missing or invalid is a mismatch, never a pass: a missing
    field, a value that is not a finite number on either side, and, when a
    depth is given, an arrestor flag that is missing or not a boolean. Only
    valid pairs count in ``values_compared`` and ``max_rel_difference``;
    ``numbers_compared``/``numbers_agree`` and ``flags_compared``/``flags_agree``
    split them. Returns those counts, the mismatches and the largest relative
    difference of the numbers.
    """
    rel = _number("rel", rel)
    if not 0 <= rel < 1:
        raise ValueError("rel must be in [0, 1)")
    if not isinstance(cases, Sequence) or not cases or isinstance(cases, (str, bytes)):
        raise ValueError("cases must be a non-empty sequence of captures")
    mismatches, worst = [], 0.0
    n_num = n_num_ok = n_flag = n_flag_ok = 0
    for c in cases:
        res = c.get("result") if isinstance(c, Mapping) else None
        if not isinstance(res, Mapping) or not res or c.get("is_error") or c.get("error"):
            mismatches.append({"case": c, "field": None, "detail": "no tool result"})
            continue
        try:
            depth = c["depth_m"]
            if depth is None and any(k in res for k in (
                "external_pressure_mpa", "external_to_arrestor_limit_ratio", TOOL_FLAG[0]
            )):
                raise ValueError("depth_m missing for depth-dependent results")
            r = cell(c["D_t"], c["smys_mpa"], 1.0, 0.0 if depth is None else depth)
        except (KeyError, TypeError, ValueError) as exc:
            mismatches.append({"case": c, "field": None, "detail": f"invalid inputs: {exc}"})
            continue
        for field, col in TOOL_FIELDS.items():
            if field not in res:
                if depth is None and col in ("p_e_mpa", "api_util"):
                    continue
                mismatches.append({"case": c, "field": field, "detail": "missing"})
                continue
            a, b = _finite_number(res[field]), _finite_number(r.get(col))
            if a is None or b is None:
                mismatches.append({"case": c, "field": field, "tool": res[field],
                                   "module": r.get(col), "detail": "not a finite number"})
                continue
            d = abs(a - b) / max(abs(a), abs(b)) if (a or b) else 0.0
            worst = max(worst, d)
            n_num += 1
            if d > rel:
                mismatches.append({"case": c, "field": field, "tool": a, "module": b})
            else:
                n_num_ok += 1
        field, col = TOOL_FLAG
        if depth is not None:
            if not _is_bool(res.get(field)) or not _is_bool(r.get(col)):
                mismatches.append({"case": c, "field": field, "tool": res.get(field),
                                   "detail": "missing" if field not in res else "not a boolean"})
                continue
            n_flag += 1
            if bool(res[field]) != bool(r[col]):
                mismatches.append({"case": c, "field": field, "tool": res[field],
                                   "module": r[col]})
            else:
                n_flag_ok += 1
    return {"cases": len(cases), "values_compared": n_num + n_flag,
            "numbers_compared": n_num, "numbers_agree": n_num_ok,
            "flags_compared": n_flag, "flags_agree": n_flag_ok,
            "mismatches": mismatches, "max_rel_difference": worst}


def dt_below_crossing(func, lo: float = 2.05, hi: float = 15.0, iters: int = 200) -> float:
    """D/t at which ``func(D_t) - 1`` changes sign (bisection), for a ratio such as p_pr/p_c.

    Require 2 < lo < hi and finite values above 1 at lo and below 1 at hi.
    Raise ValueError if the bracket does not converge in the allowed iterations.
    """
    lo, hi = _number("lo", lo), _number("hi", hi)
    iters = _positive_integer("iters", iters)
    if not 2 < lo < hi:
        raise ValueError("D_t bracket must satisfy 2 < lo < hi")
    if not callable(func) or not (_number("func(lo)", func(lo)) > 1 > _number("func(hi)", func(hi))):
        raise ValueError("func(lo) must exceed 1 and func(hi) be below 1")
    for _ in range(iters):
        mid = lo + (hi - lo) / 2
        if _number("func(mid)", func(mid)) > 1.0:
            lo = mid
        else:
            hi = mid
        if hi - lo <= 1e-12 * hi:
            return lo + (hi - lo) / 2
    raise ValueError("crossing did not converge within iters")
