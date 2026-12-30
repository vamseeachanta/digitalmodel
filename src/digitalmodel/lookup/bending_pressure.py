"""Lookup tables: bending with external pressure of a pipe (P14 module 20).

Two tables, both built with :func:`digitalmodel.lookup.sweep` and checked with
:func:`digitalmodel.lookup.check`. Every cell calls the repository code; no
formula is repeated here.

**F101 table** (:func:`build_f101_table`). Each cell calls
:func:`digitalmodel.subsea.pipeline.pipeline_pressure_dnv.dnv_combined_loading_check`,
the combined-loading check of the pipeline module, once per safety class
(low, normal, high: a categorical input, so the classes are columns of one
cell, not an axis). Since #6415 the function evaluates the DNV-OS-F101
(October 2013) Sec. 5 D607 external-overpressure form and refuses D/t below
15 (#6369). Axes:

* ``D_t``: outer diameter over wall, 15 to 100 (the function refuses a
  thicker wall);
* ``p_e_mpa``: external overpressure, 0 to 40 MPa (internal pressure 0);
* ``m_knm``: bending moment, 0 to 2,500 kN m;
* ``s_kn``: effective axial force, -6,000 (compression) to 6,000 kN;
* ``smys_mpa``: SMYS of the four grades of ``MATERIAL_LIBRARY`` (X52 to X70).

The diameter is held at 0.3239 m. The function depends on D only through
t/D, M/D^3 and S/D^2, so a cell holds for another diameter D' at the same
D/t, pressure and grade with M scaled by (D'/D)^3 and S by (D'/D)^2.

As a reference each cell also calls
:func:`digitalmodel.code_checks.dnv_os_f101.local_buckling_lcc`, the
external-overpressure form (Sec. 5 D607, Eq. 5.28), with f_y = alpha_U SMYS
capacities, alpha_c = 1, the same p_c and the safety-class factor for the
other limit states. Both columns hold UF in the DNV form (no square root).
Since #6415 the function delegates to the same form, so the reference is a
parity check; :func:`split_disagreements` recomputes the legacy screen (before
#6368) from each cell's inputs to keep the #6368 record.

**API table** (:func:`build_api_table`). Each cell calls
:func:`digitalmodel.subsea.pipeline.pipeline_pressure.api_combined_loading_external_check`
(API RP 1111, bending strain with external pressure), the function that the
Deckhand tool ``pipe_bending_external_pressure`` is ported from, for the four
factor pairs (seamless or DSAW, installation or in place). ERW takes the
seamless factor. The 2009 factors and D/t limit are assumed
(see docs/lookup/bending_pressure/README.md).
Axes: ``D_t`` 5 to 50, ``smys_mpa``, ``p_e_mpa`` 0 to 40,
``strain`` 0 to 0.01 and ``ovality`` 0 to 0.03.
"""

from __future__ import annotations

import math
from numbers import Integral
from typing import Any, Mapping, Optional, Sequence

from digitalmodel.code_checks import dnv_os_f101 as cc
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, in_range, non_negative, positive
from digitalmodel.lookup.invariants import Invariant, Monotone, NoNaN, RowRule, Violation
from digitalmodel.lookup.table import LookupResult, Table, _num, lookup, sweep
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.pipeline import pipeline_pressure_dnv as pd

__all__ = [
    "D_M",
    "SAFETY_CLASSES",
    "API_COLUMNS",
    "F101_AXES",
    "API_AXES",
    "f101_cell",
    "api_cell",
    "build_f101_table",
    "build_api_table",
    "AbsMonotone",
    "f101_invariants",
    "api_invariants",
    "THIN_WALL_D_T",
    "KNOWN_CAUSES",
    "known_cause",
    "DIFFERENCES",
    "split_disagreements",
    "PROBES",
    "PROBE_CAUSES",
    "range_probes",
    "lookup_checked",
    "F101_FLAGS",
    "in_criterion_range",
]

#: Outer diameter held fixed (12.75 in), m.
D_M = 0.3239

#: Internal pressure of every cell, MPa: the tables cover external overpressure.
P_I_MPA = 0.0

SAFETY_CLASSES = ("low", "normal", "high")

#: API RP 1111 factor pairs: (column suffix, manufacturing, condition).
API_COLUMNS = (
    ("seamless_installation", "seamless", "installation"),
    ("seamless_in_place", "seamless", "in-place"),
    ("dsaw_installation", "dsaw", "installation"),
    ("dsaw_in_place", "dsaw", "in-place"),
)

#: Axis order sets refinement ties (every pass/fail flip scores infinity and
#: ties are taken in axis order): wall first, where the result bends most.
F101_AXES = {
    "D_t": [15.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0, 60.0, 80.0, 100.0],
    "p_e_mpa": [0.0, 2.5, 5.0, 10.0, 15.0, 20.0, 30.0, 40.0],
    "m_knm": [0.0, 50.0, 100.0, 200.0, 400.0, 700.0, 1000.0, 1500.0, 2500.0],
    "s_kn": [-6000.0, -3000.0, -1000.0, 0.0, 1000.0, 3000.0, 6000.0],
    "smys_mpa": sorted(m.SMYS for m in pp.MATERIAL_LIBRARY.values()),
}

#: The API utilisation is linear in strain and in pressure, so those axes need
#: few nodes; refinement adds nodes where a pass flag flips.
API_AXES = {
    "D_t": [5.0, 8.0, 10.0, 12.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0, 50.0],
    "p_e_mpa": [0.0, 2.5, 5.0, 10.0, 15.0, 20.0, 30.0, 40.0],
    "strain": [0.0, 0.0005, 0.001, 0.002, 0.003, 0.005, 0.01],
    "ovality": [0.0, 0.005, 0.01, 0.02, 0.03],
    "smys_mpa": sorted(m.SMYS for m in pp.MATERIAL_LIBRARY.values()),
}

F101_MAX_CELLS = 400_000
API_MAX_CELLS = 150_000

#: Refinement: a midpoint goes in where neighbouring utilisations (capped at
#: ``UTIL_CAP``, so refinement is not spent far past failure) differ by more
#: than ``UTIL_TOL`` or a pass flag flips.
UTIL_CAP = 2.0
UTIL_TOL = 0.05

#: D/t below which M_p = f_y (D - t)^2 t falls as the wall thickens:
#: d/dt [(D - t)^2 t] = (D - t)(D - 3t) < 0 for t > D/3. Since #6415 the
#: combined check refuses D/t below 15 and ``plastic_moment_capacity`` below 3.
THIN_WALL_D_T = 3.0

#: Upper D/t of the load-controlled criterion: D/t <= 45 in DNV-OS-F101
#: (January 2000, amended October 2005) and 15 <= D/t2 <= 45 in the October
#: 2013 edition, Sec. 5 D605 and D607 (both public PDFs on rules.dnv.com).
#: The 2013 external-overpressure limits are on page 77.
LCC_MAX_D_T = 45.0

#: Lower D/t and strict |S|/S_p limit from the October 2013 edition.
LCC_MIN_D_T = 15.0
LCC_MAX_AXIAL_RATIO = 0.4

#: Boolean columns of an F101 cell. Each is categorical: the lookup never
#: averages one, and lists it in ``flag_boundary`` where it changes across the
#: cell. Only the module pass flags drive refinement, so the grid is the same.
F101_FLAGS = (
    tuple(f"pass_{sc}" for sc in SAFETY_CLASSES)
    + tuple(f"ref_pass_{sc}" for sc in SAFETY_CLASSES)
    + ("in_lcc_d_t_range",)
)


def _number(name: str, raw: Any) -> float:
    """Validate before sweep or float conversion can turn a flag into a load."""
    try:
        if name in ("D_t", "smys_mpa", "s_p_kn", "m_p_knm", "p_c_mpa"):
            return positive(name, raw)
        if name == "s_kn":
            return finite(name, raw)
        if name == "ovality":
            # API delta = (Dmax - Dmin) / (Dmax + Dmin), with Dmin > 0.
            return in_range(name, raw, 0, 1, high_inclusive=False)
        return non_negative(name, raw)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _material(smys_mpa: float) -> pp.PipeMaterial:
    """The library grade with this SMYS, else a material with that SMYS.

    SMTS does not enter the combined check; a non-library SMYS (a refinement
    midpoint) gets SMTS = SMYS.
    """
    s = _number("smys_mpa", smys_mpa)
    for m in pp.MATERIAL_LIBRARY.values():
        if m.SMYS == s:
            return m
    return pp.PipeMaterial(name=f"SMYS {s:g}", SMYS=s, SMTS=s)


def f101_cell(D_t: float, p_e_mpa: float, m_knm: float, s_kn: float, smys_mpa: float) -> dict:
    """One cell of the F101 table: the module per safety class and the reference."""
    D = D_M
    D_t = _number("D_t", D_t)
    t = D / D_t
    mat = _material(smys_mpa)
    M = _number("m_knm", m_knm) * 1e3
    S = _number("s_kn", s_kn) * 1e3
    p_e = _number("p_e_mpa", p_e_mpa)
    out: dict[str, Any] = {}
    f_y = pp.ALPHA_U * mat.SMYS * 1e6
    m_p_fy = cc.plastic_moment_capacity(D, t, f_y)
    s_p_fy = cc.plastic_axial_capacity(D, t, f_y)
    for sc in SAFETY_CLASSES:
        r = pd.dnv_combined_loading_check(D, t, mat, M, S, P_I_MPA, p_e, sc)
        u = r["utilization"]
        out[f"util_{sc}"] = u
        out[f"pass_{sc}"] = bool(r["pass"])
        ref = cc.local_buckling_lcc(
            M, S, P_I_MPA * 1e6, p_e * 1e6, m_p_fy, s_p_fy, r["p_c"] * 1e6,
            gamma_m=pp.GAMMA_M, gamma_sc=pp.GAMMA_SC_BUCKLING[sc],
        )
        out[f"ref_util_{sc}"] = ref.utilisation
        out[f"ref_pass_{sc}"] = bool(ref.passes)
        if sc == "normal":
            out["m_p_knm"] = r["M_p"] / 1e3
            out["s_p_kn"] = r["S_p"] / 1e3
            out["p_c_mpa"] = r["p_c"]
            out["pressure_ratio"] = r["pressure_ratio"]
    out["util_normal_capped"] = min(out["util_normal"], UTIL_CAP)
    out["in_lcc_d_t_range"] = D_t <= LCC_MAX_D_T
    return out


def api_cell(D_t: float, p_e_mpa: float, strain: float, ovality: float, smys_mpa: float) -> dict:
    """One cell of the API table: the module for the four factor pairs."""
    D = D_M
    D_t = _number("D_t", D_t)
    t = D / D_t
    strain = _number("strain", strain)
    p_e_mpa = _number("p_e_mpa", p_e_mpa)
    smys_mpa = _number("smys_mpa", smys_mpa)
    ovality = _number("ovality", ovality)
    out: dict[str, Any] = {}
    for col, manufacturing, condition in API_COLUMNS:
        r = pp.api_combined_loading_external_check(
            strain, p_e_mpa, P_I_MPA, D, t, smys_mpa,
            ovality=ovality, condition=condition, manufacturing=manufacturing,
        )
        # A zero or NaN capacity drops the pressure term in the underlying check.
        positive("p_c_mpa", r["p_c"])
        out[f"util_{col}"] = finite(f"util_{col}", r["utilization"])
        out[f"pass_{col}"] = bool(r["pass"])
        out["p_c_mpa"] = r["p_c"]
        out["epsilon_b"] = r["epsilon_b"]
    out["util_capped"] = min(out["util_seamless_installation"], UTIL_CAP)
    return out


def _as_flags(table: Table, flags: Sequence[str]) -> Table:
    """Register ``flags`` as categorical columns of ``table`` (none is averaged)."""
    table.outputs = [c for c in table.outputs if c not in flags]
    table.flags = list(dict.fromkeys(list(table.flags) + list(flags)))
    return table


def in_criterion_range(row: Mapping[str, Any]) -> bool:
    """Check 15 <= D/t <= 45 and |S|/S_p < 0.4 for an F101 row.

    D_t and s_p_kn must be positive finite reals, s_kn a signed finite real.
    A table row requires positive finite smys_mpa to verify the capacity.
    For a standalone check with just D_t, s_kn and s_p_kn, the caller supplies
    S_p on f_y = alpha_U SMYS. Never project a saved table onto those fields.
    """
    d_t = _number("D_t", row["D_t"])
    s_p = _number("s_p_kn", row["s_p_kn"])
    force = _number("s_kn", row["s_kn"])
    # Any additional lookup axis identifies a table row, even if the entire
    # strength column is missing. Pre-#6415 tables used unreduced SMYS.
    if "smys_mpa" in row or "p_e_mpa" in row or "m_knm" in row:
        smys = _number("smys_mpa", row["smys_mpa"])
        expected = cc.plastic_axial_capacity(D_M, D_M / d_t, pp.ALPHA_U * smys * 1e6) / 1e3
        if not math.isclose(s_p, expected):
            raise ValueError("incompatible F101 s_p_kn, rebuild the table on alpha_U SMYS")
        s_p = expected
    return (LCC_MIN_D_T <= d_t <= LCC_MAX_D_T
            and not within_limit(LCC_MAX_AXIAL_RATIO * s_p, abs(force)))


def _grid(base: Mapping[str, Sequence[float]], given: Optional[Mapping],
          refine: bool, max_cells: int) -> dict:
    if not isinstance(refine, bool):
        raise ValueError("refine must be boolean")
    if isinstance(max_cells, bool) or not isinstance(max_cells, Integral) or max_cells < 1:
        raise ValueError("max_cells must be a positive integer")
    if given is not None and not isinstance(given, Mapping):
        raise ValueError("grid must be a mapping")
    given = given or {}
    unknown = set(given) - set(base)
    if unknown:
        raise KeyError(f"unknown axes {sorted(unknown)}; the axes are {list(base)}")
    grid = dict(base)
    for axis, values in given.items():
        if isinstance(values, (str, bytes, Mapping)):
            raise ValueError(f"{axis} needs a sequence of numbers")
        try:
            grid[axis] = [_number(axis, v) for v in values]
        except TypeError as exc:
            raise ValueError(f"{axis} needs a sequence of numbers") from exc
    return grid


def build_f101_table(
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: int = F101_MAX_CELLS,
) -> Table:
    """Sweep :func:`f101_cell`; ``grid`` overrides axis values by name."""
    table = sweep(
        f101_cell, _grid(F101_AXES, grid, refine, max_cells),
        flags=tuple(f"pass_{sc}" for sc in SAFETY_CLASSES),
        refine_tol={"util_normal_capped": UTIL_TOL},
        refine=refine,
        axis_scale={"D_t": "log"},
        max_cells=max_cells,
    )
    _as_flags(table, F101_FLAGS)
    table.meta.update({
        "functions": [
            "digitalmodel.subsea.pipeline.pipeline_pressure_dnv.dnv_combined_loading_check",
            "digitalmodel.code_checks.dnv_os_f101.local_buckling_lcc (reference)",
        ],
        "D_m": D_M,
        "p_i_mpa": P_I_MPA,
        "f_0": 0.005,
        "E_mpa": pp._E_STEEL,
        "nu": pp._NU_STEEL,
        "util_cap": UTIL_CAP,
        "util_tol": UTIL_TOL,
    })
    return table


def build_api_table(
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: int = API_MAX_CELLS,
) -> Table:
    """Sweep :func:`api_cell`; ``grid`` overrides axis values by name."""
    table = sweep(
        api_cell, _grid(API_AXES, grid, refine, max_cells),
        flags=tuple(f"pass_{c}" for c, _, _ in API_COLUMNS),
        refine_tol={"util_capped": UTIL_TOL},
        refine=refine,
        axis_scale={"D_t": "log"},
        max_cells=max_cells,
    )
    table.meta.update({
        "functions": [
            "digitalmodel.subsea.pipeline.pipeline_pressure.api_combined_loading_external_check",
        ],
        "D_m": D_M,
        "p_i_mpa": P_I_MPA,
        "util_cap": UTIL_CAP,
        "util_tol": UTIL_TOL,
    })
    return table


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
class AbsMonotone(Invariant):
    """``output`` does not fall as ``|along|`` grows (a signed axis such as axial force).

    Pairs on the positive side must be non-decreasing, pairs on the negative
    side non-increasing; a pair that straddles zero is not compared.
    """

    def __init__(self, output: str, along: str, *, rel_tol: float = 1e-9,
                 name: Optional[str] = None) -> None:
        self.output, self.along = output, along
        self.rel_tol = _number("rel_tol", rel_tol)
        self.name = name or f"{output} non-decreasing in |{along}|"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                ri, rj = table[i], table[j]
                x, y = float(ri[self.along]), float(rj[self.along])
                a, b = _num(ri[self.output]), _num(rj[self.output])
                if not (math.isfinite(a) and math.isfinite(b)):
                    continue
                if x >= 0.0:
                    lo, hi = a, b
                elif y <= 0.0:
                    lo, hi = b, a
                else:
                    continue
                n += 1
                if lo > hi + self.rel_tol * abs(hi):
                    out.append(Violation(
                        self.name, [table.inputs_of(ri), table.inputs_of(rj)],
                        f"{self.output} {a:.6g} -> {b:.6g} as {self.along} goes {x:g} -> {y:g}",
                        [a, b]))
        return out, n


def _ordered(cols: Sequence[str]):
    def ok(r) -> bool:
        vals = [_num(r[c]) for c in cols]
        # Apply the limit to the excess to retain the tighter ordering tolerance.
        return all(within_limit(u - v, 1e-12 * v) for u, v in zip(vals, vals[1:]))
    return ok


def _module_pass_only_if_ref(sc: str):
    return lambda r: r[f"ref_pass_{sc}"] or not r[f"pass_{sc}"]


def f101_invariants(with_reference: bool = True) -> list:
    """Declared invariants of the F101 table.

    The owner's three (more moment or more external pressure never lowers the
    utilisation; a thicker wall never raises it), the same for a higher grade
    and a larger axial force of either sign, the safety-class order, and, with
    ``with_reference``, the same checks on the reference and the rule that the
    module passes only where the reference passes.
    """
    if not isinstance(with_reference, bool):
        raise ValueError("with_reference must be boolean")
    util = [f"util_{sc}" for sc in SAFETY_CLASSES]
    ref = [f"ref_util_{sc}" for sc in SAFETY_CLASSES]
    cols = util + (ref if with_reference else [])
    out: list = [NoNaN(cols)]
    for c in cols:
        out += [
            Monotone(c, "m_knm", "non_decreasing", name=f"{c} non-decreasing in moment"),
            Monotone(c, "p_e_mpa", "non_decreasing", name=f"{c} non-decreasing in p_e"),
            Monotone(c, "D_t", "non_decreasing", name=f"{c} non-decreasing in D/t (thinner wall)"),
            Monotone(c, "smys_mpa", "non_increasing", name=f"{c} non-increasing in SMYS"),
            AbsMonotone(c, "s_kn", name=f"{c} non-decreasing in |axial force|"),
        ]
    out.append(RowRule("module: low <= normal <= high", _ordered(util),
                       lambda r: " <= ".join(f"{r[c]:.6g}" for c in util)))
    out.append(RowRule("module: pass flag = utilisation <= 1",
                       lambda r: all(r[f"pass_{sc}"] == (r[f"util_{sc}"] <= 1.0 + 1e-9)
                                     for sc in SAFETY_CLASSES)))
    if with_reference:
        out.append(RowRule("reference: low <= normal <= high", _ordered(ref),
                           lambda r: " <= ".join(f"{r[c]:.6g}" for c in ref)))
        for sc in SAFETY_CLASSES:
            out.append(RowRule(
                f"module passes only where the reference passes ({sc})",
                _module_pass_only_if_ref(sc),
                lambda r, sc=sc: f"module {r[f'util_{sc}']:.4f} pass, reference "
                                 f"{r[f'ref_util_{sc}']:.4f} fail"))
    return out


def api_invariants() -> list:
    """Declared invariants of the API table."""
    util = [f"util_{c}" for c, _, _ in API_COLUMNS]
    out: list = [NoNaN(util + ["p_c_mpa"])]
    for c in util:
        out += [
            Monotone(c, "strain", "non_decreasing", name=f"{c} non-decreasing in strain"),
            Monotone(c, "p_e_mpa", "non_decreasing", name=f"{c} non-decreasing in p_e"),
            Monotone(c, "D_t", "non_decreasing", name=f"{c} non-decreasing in D/t (thinner wall)"),
            Monotone(c, "ovality", "non_decreasing", name=f"{c} non-decreasing in ovality"),
            Monotone(c, "smys_mpa", "non_increasing", name=f"{c} non-increasing in SMYS"),
        ]
    out += [
        RowRule("in place <= installation (bending factor 2.0 < 3.33)",
                lambda r: all(r[f"util_{m}_in_place"] <= r[f"util_{m}_installation"] * (1 + 1e-12)
                              for m in ("seamless", "dsaw"))),
        RowRule("seamless <= DSAW (collapse factor 0.7 > 0.6)",
                lambda r: all(r[f"util_seamless_{c}"] <= r[f"util_dsaw_{c}"] * (1 + 1e-12)
                              for c in ("installation", "in_place"))),
        RowRule("pass flag = utilisation <= 1",
                lambda r: all(r[f"pass_{c}"] == (r[f"util_{c}"] <= 1.0 + 1e-9)
                              for c, _, _ in API_COLUMNS)),
    ]
    return out


# ---------------------------------------------------------------------------
# Known causes of invariant breaks and probe results
# ---------------------------------------------------------------------------
#: Issue number of each distinct error.
KNOWN_CAUSES: dict[str, Optional[int]] = {
    # Historical, fixed by #6415: the function now refuses or flags these.
    "thin_wall_plastic_moment": 6369,
    "f101_interaction_form": 6368,
    "f101_input_refusal": 6370,
    "f101_net_internal_pressure": 6371,
    "api_d_t_above_50": 6195,  # Historical, fixed by #6450.
}


def known_cause(violation: Violation) -> Optional[str]:
    """Name the known cause of an F101 or API invariant break, or None.

    A D/t break is the thin-wall plastic moment only when a cell of the pair
    lies below :data:`THIN_WALL_D_T`, where M_p falls as the wall thickens.
    """
    name = violation.invariant
    if "non-decreasing in D/t" in name:
        if min(float(c["D_t"]) for c in violation.cells) < THIN_WALL_D_T:
            return "thin_wall_plastic_moment"
        return None
    if name.startswith("module passes only where the reference passes"):
        return "f101_interaction_form"
    return None


#: The four ways the legacy combined screen (before #6368, fixed by #6415)
#: differs from the reference, each applied alone to the legacy terms: P, the
#: pressure term times gamma_m gamma_SC; C, capacities on f_y = alpha_U SMYS
#: instead of SMYS; G, the safety-class factor for the other limit states
#: instead of the pressure-containment one; F, the reference form
#: (a + b^2)^2 + q^2 instead of a^2 + b^2 + q^2, with a and b the factored
#: moment and force ratios.
DIFFERENCES = ("P", "C", "G", "F")


def split_disagreements(rows) -> dict:
    """Count legacy passes that fail D607, by class and cause.

    Accept an iterable of current F101 rows with finite real fields. D/t must
    be at least 15, SMYS and capacities positive, moment, pressure and UFs
    non-negative, axial force signed and reference pass flags boolean.
    Earlier CSVs store SMYS capacities and square-root utilisations. Rebuild
    them before comparing the two stored UF columns with the D607 equation.

    Each difference counts independently. "none alone" requires a combination.
    "check" is the largest absolute UF error divided by max(1, stored UF).
    """
    counts = {sc: dict.fromkeys((*DIFFERENCES, "none alone", "cells"), 0)
              for sc in SAFETY_CLASSES}
    worst = 0.0
    for r in rows:
        d_t = _number("D_t", r["D_t"])
        if not within_limit(LCC_MIN_D_T, d_t):
            raise ValueError("D_t below the F101 grid minimum, rebuild the table")
        t = D_M / d_t
        smys = _number("smys_mpa", r["smys_mpa"]) * 1e6
        # Reconstruct the legacy capacities directly on SMYS, once per row.
        old_mp = cc.plastic_moment_capacity(D_M, t, smys) / 1e3
        old_sp = cc.plastic_axial_capacity(D_M, t, smys) / 1e3
        mp = _number("m_p_knm", r["m_p_knm"])
        sp = _number("s_p_kn", r["s_p_kn"])
        if not (math.isclose(mp, pp.ALPHA_U * old_mp) and math.isclose(sp, pp.ALPHA_U * old_sp)):
            raise ValueError("incompatible F101 m_p_knm or s_p_kn, rebuild the table on alpha_U SMYS")

        moment = _number("m_knm", r["m_knm"])
        force = abs(_number("s_kn", r["s_kn"]))
        q = _number("p_e_mpa", r["p_e_mpa"]) / _number("p_c_mpa", r["p_c_mpa"])
        for sc, c in counts.items():
            flag = f"ref_pass_{sc}"
            if not isinstance(r[flag], bool):
                raise ValueError(f"{flag} must be boolean")
            g = pp.GAMMA_M * pp.GAMMA_SC_BUCKLING[sc]
            full = (g * moment / mp + (g * force / sp) ** 2) ** 2 + (q * g) ** 2
            for col in (f"util_{sc}", f"ref_util_{sc}"):
                stored = _number(col, r[col])
                worst = max(worst, abs(full - stored) / max(1.0, stored))
            if r[flag]:
                continue

            old_g = pp.GAMMA_M * pp.GAMMA_SC[sc]
            a, b = old_g * moment / old_mp, old_g * force / old_sp
            if not within_limit(math.sqrt(a * a + b * b + q * q), 1.0):
                continue
            c["cells"] += 1
            # Apply only one of the four differences to the legacy screen.
            single = {
                "P": a * a + b * b + (g * q) ** 2,
                "C": (old_g * moment / mp) ** 2 + (old_g * force / sp) ** 2 + q * q,
                "G": (g * moment / old_mp) ** 2 + (g * force / old_sp) ** 2 + q * q,
                "F": (a + b * b) ** 2 + q * q,
            }
            alone = [d for d, value in single.items() if value > 1.0]
            for d in alone:
                c[d] += 1
            if not alone:
                c["none alone"] += 1
    return {"by_class": counts, "check": worst}


_BASE = dict(D=D_M, t=D_M / 20.0, mat=pp.MATERIAL_LIBRARY["X65"], M_Sd=2.0e5, S_Sd=1.0e5,
             p_li=0.0, p_e=10.0, safety_class="normal")

#: (input, value) probes of ``dnv_combined_loading_check``: non-finite and
#: non-physical loads, a boolean, and a net internal pressure.
PROBES = (
    ("M_Sd", math.nan),
    ("S_Sd", math.nan),
    ("p_e", math.nan),
    ("p_li", math.nan),
    ("M_Sd", math.inf),
    ("p_e", -5.0),
    ("p_li", -5.0),
    ("M_Sd", True),
    ("p_li", 20.0),
)


#: Cause of each probe the function accepts, keyed by (input, repr(value)).
PROBE_CAUSES = {
    ("M_Sd", "nan"): "f101_input_refusal",
    ("S_Sd", "nan"): "f101_input_refusal",
    ("p_e", "nan"): "f101_input_refusal",
    ("p_li", "nan"): "f101_input_refusal",
    ("M_Sd", "inf"): "f101_input_refusal",
    ("p_e", "-5.0"): "f101_input_refusal",
    ("p_li", "-5.0"): "f101_input_refusal",
    ("M_Sd", "True"): "f101_input_refusal",
    ("p_li", "20.0"): "f101_net_internal_pressure",
}


def range_probes() -> list:
    """Call ``dnv_combined_loading_check`` with each of :data:`PROBES`.

    Each record gives the input, its value, whether the function refused it
    (``ValueError``), the utilisation returned and whether it is finite.
    ``p_li = 20`` with ``p_e = 10`` is a net internal overpressure of 10 MPa;
    its record also gives the utilisation at ``p_li = 0`` (net external 10 MPa).
    """
    out = []
    for name, value in PROBES:
        rec = {"input": name, "value": repr(value), "refused": False, "error": None,
               "utilization": None, "finite": None, "pass": None, "cause": None}
        try:
            r = pd.dnv_combined_loading_check(**dict(_BASE, **{name: value}))
        except ValueError:
            rec["refused"] = True
        except ArithmeticError as exc:
            rec["error"] = type(exc).__name__
        else:
            rec["utilization"] = r["utilization"]
            rec["finite"] = math.isfinite(r["utilization"])
            rec["pass"] = bool(r["pass"])
            rec["cause"] = PROBE_CAUSES.get((name, repr(value)))
            if name == "p_li" and value == 20.0:
                rec["utilization_at_p_li_0"] = pd.dnv_combined_loading_check(**_BASE)["utilization"]
        out.append(rec)
    return out


def lookup_checked(table: Table, outputs: Optional[Sequence[str]] = None,
                   **point: float) -> LookupResult:
    """Look up a point with finite real coordinates and no unknown inputs.

    ``D_t`` and ``smys_mpa`` must be positive; ``p_e_mpa``, ``m_knm``,
    ``strain`` and ``ovality`` non-negative. Ovality must be below 1.
    ``s_kn`` may take either sign.
    NumPy scalars are accepted. ``outputs`` must name numeric columns of the
    table: a flag (a pass, reference or range verdict) is read from
    ``result.flags`` where it is uniform over the cell and is listed in
    ``result.flag_boundary`` where it changes; it is never interpolated.
    Use the result only where ``result.trusted`` is true, and for screening
    only: a design decision needs an applicable, verified design check.
    """
    if outputs is not None:
        outputs = list(outputs)
        flagged = [c for c in outputs if c in table.flags]
        if flagged:
            raise ValueError(f"{flagged} are flags, not numeric outputs: read result.flags and "
                             "result.flag_boundary instead")
        unknown = [c for c in outputs if c not in table.outputs]
        if unknown:
            raise KeyError(f"{unknown} are not columns of the table; the outputs are {table.outputs}")
    # Preserve extra keys for lookup's fixed-input and unknown-key checks.
    for axis in table.inputs:
        if axis in point:
            point[axis] = _number(axis, point[axis])
    return lookup(table, point, outputs)
