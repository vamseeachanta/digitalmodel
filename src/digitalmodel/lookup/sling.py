"""Lookup tables: sling and lifting loads (P14 module 14).

Each cell calls the module code and repeats no formula:

* :func:`digitalmodel.specialized.rigging.statics.calculate_two_leg_sling_forces`,
  two identical legs under a centred static load, the function the Deckhand
  tool ``sling_tension`` is ported from;
* :meth:`digitalmodel.orcaflex.installation_analysis.SlingConfig.calculate_sling_tension`,
  the most-loaded sling of a 1 to 6 sling lift with a skew load factor (SKL),
  the leg-count SKL minimum and a tilt factor;
* :func:`digitalmodel.structural.sling_load_components.resultant_sling_load`,
  the DNV 2.7-1 (2013) resultant sling load per pad eye;
* :func:`digitalmodel.lifting_lug.code_checks.dnv_273_load_factors`, the
  DNV 2.7-3 (2011) factors from unit weight to the padeye load;
* :func:`digitalmodel.lifting_lug.code_checks.n001_dynamic_factor` and
  :func:`~digitalmodel.lifting_lug.code_checks.n001_load_factors`, the
  DNVGL-ST-N001 (2016) Table 16-1 dynamic factor and the lift-point factors.

Five tables (see ``docs/lookup/sling/README.md``):

``two_leg``
    Load and angle of each leg from vertical.
``sling``
    Static weight, dynamic amplification factor (DAF), sling angle from
    horizontal and the input SKL, with 1 to 6 slings as columns. The hook
    load given to the module is weight x DAF.
``rsl_271``
    Weight and sling angle from vertical (0 to 45 deg), 2 to 6 legs as columns.
``dnv273``
    Gross mass, sling angle from vertical (0 to 60 deg) and SKL, with the three
    operational classes and 1 to 4 legs (equal share) as columns.
``n001``
    Static hook load and SKL, with onshore, inshore and offshore as columns.

Invariants (the owner's three, plus bookkeeping checks): a smaller sling angle
to the horizontal never lowers sling tension; more slings never raise tension
per sling at equal share; tension scales linearly with weight; no NaN.
"""

from __future__ import annotations

import bisect
import dataclasses
import decimal
import math
import numbers
from dataclasses import dataclass, field
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.lifting_lug import code_checks as cc
from digitalmodel.lookup.invariants import Invariant, Monotone, NoNaN, RowRule, Violation
from digitalmodel.lookup.table import LookupResult, Table, _num, lookup, sweep
from digitalmodel.orcaflex.installation_analysis import _SKL_BY_LEG_COUNT, SlingConfig
from digitalmodel.specialized.rigging.statics import calculate_two_leg_sling_forces
from digitalmodel.structural.sling_load_components import resultant_sling_load

__all__ = [
    "TABLES",
    "AXES",
    "MAX_CELLS",
    "SLING_COUNTS",
    "RSL_LEGS",
    "DNV273_LEGS",
    "CLASSES",
    "LOCATIONS",
    "SLING_MBL_KN",
    "Linear",
    "ConstantFrom",
    "STEPS",
    "SlingLookupResult",
    "two_leg_cell",
    "sling_cell",
    "rsl_cell",
    "dnv273_cell",
    "n001_cell",
    "build_table",
    "build_all",
    "invariants",
    "PROBES",
    "KNOWN_CAUSES",
    "KNOWN_BREAKS",
    "range_probes",
    "lookup_sling",
]

TABLES = ("two_leg", "sling", "rsl_271", "dnv273", "n001")

#: Sling counts of the ``sling`` table (columns, not an axis: the sweep tool
#: refines every axis by midpoints, and a count has no midpoint).
SLING_COUNTS = (1, 2, 3, 4, 5, 6)
#: Leg counts of the ``rsl_271`` table; the module counts 5 and 6 as 4.
RSL_LEGS = (2, 3, 4, 5, 6)
#: Leg counts of the ``dnv273`` table (the module takes 1 to 4).
DNV273_LEGS = (1, 2, 3, 4)
CLASSES = ("R60", "R45", "R30")
LOCATIONS = ("onshore", "inshore", "offshore")

#: Sling MBL of the ``sling`` table's pass flag (kN), fixed so that the tool
#: can refine where a pass turns to a fail. The tensions do not depend on it.
#: The required factor is the module default (4, API RP 2A-WSD 2.4.2.f).
SLING_MBL_KN = 2000.0

#: The ``sling`` table supplies its SKL explicitly; outside the clause scope
#: (angle above 60 deg from horizontal, more than 4 slings) the module then
#: asks for a reason. This text is that reason. It changes no number.
_JUSTIFICATION = "lookup table sweep: SKL given explicitly at every cell"


def _below(x: float) -> list:
    """An edge value and the value one part in 1e9 below it."""
    return [x * (1.0 - 1e-9), x]


def _around(x: float) -> list:
    """An edge value and the values one part in 1e9 either side."""
    return [x * (1.0 - 1e-9), x, x * (1.0 + 1e-9)]


AXES = {
    # two_leg: the output is exactly linear in the load, so few load nodes
    "load_kn": [1.0, 10.0, 100.0, 1_000.0, 10_000.0, 100_000.0],
    "angle_from_vertical_deg": [0.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0, 50.0,
                                55.0, 60.0, 65.0, 70.0, 75.0, 80.0, 85.0, 89.0, 89.9],
    # sling
    "weight_kn": [10.0, 100.0, 1_000.0, 10_000.0],
    "daf": [1.0, 1.1, 1.3, 1.6, 2.0, 2.5],
    "sling_angle_deg": [5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0, 50.0, 55.0, 60.0,
                        65.0, 70.0, 75.0, 80.0, 85.0, 89.0],
    "skew_load_factor": [1.0, 1.05, *_below(1.1), 1.2, *_below(1.33), 1.4, 1.5],
    # rsl_271
    "rsl_weight_kn": [1.0, 10.0, 100.0, 1_000.0, 10_000.0],
    "rsl_angle_deg": [0.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 35.0, 40.0, 45.0],
    # dnv273
    "gross_mass_t": [0.5, 1.0, 2.0, 5.0, 10.0, 20.0, *_below(50.0), 100.0, 1_000.0, 5_000.0],
    "dnv273_angle_deg": [0.0, 10.0, 20.0, 30.0, 40.0, 45.0, 50.0, 55.0, 60.0],
    "dnv273_skl": [1.0, *_below(1.1), 1.2, *_below(1.25), 1.33, 1.5],
    # n001: Table 16-1 row edges, each with the value 1e-9 either side
    "static_hook_load_t": [0.5, 1.0, 2.0, *_around(3.0), 5.0, 10.0, 20.0, 50.0, *_around(100.0),
                           200.0, *_around(300.0), 500.0, *_around(1_000.0), 2_000.0,
                           *_around(2_500.0), 5_000.0, 10_000.0],
    "n001_skl": [1.0, 1.1, 1.25, 1.5],
}

#: Steps of the module functions along a swept axis. Each function takes a
#: value at a step limit from the lower row (``load <= limit``) and jumps just
#: above it, so a cell from the limit (or below) to above it mixes two rows and
#: :func:`lookup_sling` marks it untrusted. Table 16-1: the formula ends at
#: 100 t (onshore 1.10 to 1.05; inshore and offshore are continuous there) and
#: the rows end at 300, 1,000 and 2,500 t (read from the module).
STEPS = {
    "n001": {"static_hook_load_t": (100.0,) + tuple(
        limit for limit, _ in cc._N001_DAF if math.isfinite(limit))},
}

MAX_CELLS = {"two_leg": 20_000, "sling": 60_000, "rsl_271": 20_000, "dnv273": 20_000,
             "n001": 5_000}


# ---------------------------------------------------------------------------
# Cells
# ---------------------------------------------------------------------------
def two_leg_cell(load_kn: float, angle_from_vertical_deg: float) -> dict:
    """One cell of the ``two_leg`` table: ``calculate_two_leg_sling_forces``.

    ``tension_over_load`` (T / W, scale-free) is what to interpolate; multiply
    by the load afterwards.
    """
    w, a = _real("load_kn", load_kn), _real("angle_from_vertical_deg", angle_from_vertical_deg)
    r = calculate_two_leg_sling_forces(w, a)
    ratio = r.tension_per_leg / w
    return {
        "tension_kn": r.tension_per_leg,
        "vertical_kn": r.vertical_force_per_leg,
        "left_horizontal_kn": r.left_horizontal_force,
        "right_horizontal_kn": r.right_horizontal_force,
        "tension_over_load": ratio,
        "log10_tension_over_load": math.log10(ratio),
    }


def _sling_config(n: int, sling_angle_deg: float, skew_load_factor: float) -> SlingConfig:
    return SlingConfig(
        num_slings=n, sling_angle_deg=sling_angle_deg, sling_mbl_kN=SLING_MBL_KN,
        skew_load_factor=skew_load_factor, allow_equal_load_share=True,
        skew_load_factor_justification=_JUSTIFICATION,
    )


def sling_cell(weight_kn: float, daf: float, sling_angle_deg: float,
               skew_load_factor: float) -> dict:
    """One cell of the ``sling`` table: ``SlingConfig.calculate_sling_tension``.

    The hook load is ``weight_kn x daf``; the angle is from horizontal. Each
    sling count n gets the equal share 1/n (no CoG input), the module's
    leg-count SKL minimum, its default tilt factor 1.05 and the default
    required factor 4 on ``SLING_MBL_KN``. ``tension_n{n}_kn`` and
    ``static_n{n}_kn`` are the module's values (unrounded since #6545).
    ``passes_n{n}`` is the module's verdict.
    """
    w, d = _real("weight_kn", weight_kn), _real("daf", daf)
    angle, skl = _real("sling_angle_deg", sling_angle_deg), _real("skew_load_factor", skew_load_factor)
    if w <= 0:
        raise ValueError("weight_kn must be positive")
    if d < 1:
        raise ValueError("daf must be at least 1")
    hook = w * d
    out = {"hook_load_kn": hook}
    for n in SLING_COUNTS:
        r = _sling_config(n, angle, skl).calculate_sling_tension(hook)
        out[f"tension_n{n}_kn"] = r["sling_tension_per_leg_kN"]
        out[f"static_n{n}_kn"] = r["static_sling_load_kN"]
        out[f"skl_n{n}"] = r["skew_load_factor"]
        out[f"share_n{n}"] = r["most_loaded_share"]
        out[f"passes_n{n}"] = bool(r["pass"])
    return out


def rsl_cell(rsl_weight_kn: float, rsl_angle_deg: float) -> dict:
    """One cell of the ``rsl_271`` table: ``resultant_sling_load`` for 2 to 6 legs."""
    w, a = _real("rsl_weight_kn", rsl_weight_kn), math.radians(_real("rsl_angle_deg", rsl_angle_deg))
    out = {}
    for n in RSL_LEGS:
        rsl = resultant_sling_load(w, n, a)
        out[f"rsl_n{n}_kn"] = rsl
        out[f"rsl_over_weight_n{n}"] = rsl / w
    return out


def _dnv273_product(mass: float, cls: str, legs: int, skl: float, angle: float) -> float:
    """Product of the module's factors; NaN where the SKL is below the leg-count minimum.

    Only that refusal becomes NaN (it is what ``skl_accepted_n{legs}``
    records); any other refusal, such as an angle above 60 deg or NaN, raises.
    """
    if legs == 1:
        factors = cc.dnv_273_load_factors(mass, cls, 1)
    elif skl < cc._DNV_273_SKEW[legs]:
        return math.nan
    else:
        factors = cc.dnv_273_load_factors(mass, cls, legs, skl, 1.0 / legs, angle)
    return math.prod(f.value for f in factors)


def dnv273_cell(gross_mass_t: float, dnv273_angle_deg: float, dnv273_skl: float) -> dict:
    """One cell of the ``dnv273`` table: ``dnv_273_load_factors``.

    ``rsf_over_weight_{class}_n{legs}`` is the product of the returned factors
    (design factor, 1.2 or 1.4, SKL, share and 1/cos), the padeye load per unit
    weight, at the equal share 1/legs. A single lift point takes no SKL, share
    or angle. NaN where the module refuses the SKL (below its leg-count
    minimum); ``skl_accepted_n{legs}`` records that.
    """
    m, a, s = _real("gross_mass_t", gross_mass_t), _real("dnv273_angle_deg", dnv273_angle_deg), _real("dnv273_skl", dnv273_skl)
    out = {}
    for cls in CLASSES:
        out[f"design_factor_{cls}"] = cc.dnv_273_load_factors(m, cls, 1)[0].value
        for legs in DNV273_LEGS:
            out[f"rsf_over_weight_{cls}_n{legs}"] = _dnv273_product(m, cls, legs, s, a)
    for legs in DNV273_LEGS[1:]:
        out[f"skl_accepted_n{legs}"] = math.isfinite(out[f"rsf_over_weight_R60_n{legs}"])
    return out


def n001_cell(static_hook_load_t: float, n001_skl: float) -> dict:
    """One cell of the ``n001`` table.

    ``daf_{location}`` is ``n001_dynamic_factor``; ``factor_{location}`` the
    product of ``n001_load_factors`` (dynamic x SKL x 1.30 consequence x 1.30
    load); ``daf_via_lift_{location}`` the factor that ``lift_dynamic_factor``
    returns for the same location.
    """
    load, skl = _real("static_hook_load_t", static_hook_load_t), _real("n001_skl", n001_skl)
    out = {}
    for loc in LOCATIONS:
        out[f"daf_{loc}"] = cc.n001_dynamic_factor(load, loc)
        out[f"factor_{loc}"] = math.prod(f.value for f in cc.n001_load_factors(load, loc, skl))
        out[f"daf_via_lift_{loc}"] = cc.lift_dynamic_factor(load, lift_location=loc)[0]
    return out


# ---------------------------------------------------------------------------
# Building
# ---------------------------------------------------------------------------
_GRID_KEYS = {
    "two_leg": ("load_kn", "angle_from_vertical_deg"),
    "sling": ("weight_kn", "daf", "sling_angle_deg", "skew_load_factor"),
    "rsl_271": ("rsl_weight_kn", "rsl_angle_deg"),
    "dnv273": ("gross_mass_t", "dnv273_angle_deg", "dnv273_skl"),
    "n001": ("static_hook_load_t", "n001_skl"),
}

_FUNCTIONS = {
    "two_leg": "specialized.rigging.statics.calculate_two_leg_sling_forces",
    "sling": "orcaflex.installation_analysis.SlingConfig.calculate_sling_tension",
    "rsl_271": "structural.sling_load_components.resultant_sling_load",
    "dnv273": "lifting_lug.code_checks.dnv_273_load_factors",
    "n001": "lifting_lug.code_checks.n001_dynamic_factor; n001_load_factors; lift_dynamic_factor",
}


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    Refinement inserts midpoints where log10(T/W) changes by more than 0.002
    (``two_leg``; about 0.5 %), where any pass flag flips (``sling``), where
    two-leg RSL/W changes by more than 0.0138 (``rsl_271``), where the R60
    design factor changes by more than 0.01 or an SKL refusal flag flips
    (``dnv273``), and where any DAF changes by more than 0.005 (``n001``).
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    over = dict(grid or {})
    unknown = sorted(set(over) - set(_GRID_KEYS[name]))
    if unknown:
        raise ValueError(f"grid keys {unknown} are not axes of {name!r}; "
                         f"the axes are {_GRID_KEYS[name]}")
    g = {k: list(over.get(k, AXES[k])) for k in _GRID_KEYS[name]}
    if name == "two_leg":
        func, flags, tol = two_leg_cell, (), {"log10_tension_over_load": 0.002}
        scale = {"load_kn": "log"}
    elif name == "sling":
        func, flags, tol = sling_cell, tuple(f"passes_n{n}" for n in SLING_COUNTS), {}
        scale = {"weight_kn": "log"}
    elif name == "rsl_271":
        # RSL/W for two legs is 3 / cos v, 3 to 4.24: 0.0138 is about 0.4 %
        func, flags, tol = rsl_cell, (), {"rsl_over_weight_n2": 0.0138}
        scale = {"rsl_weight_kn": "log"}
    elif name == "dnv273":
        func = dnv273_cell
        flags = tuple(f"skl_accepted_n{n}" for n in DNV273_LEGS[1:])
        tol = {"design_factor_R60": 0.01}
        scale = {"gross_mass_t": "log"}
    else:
        func, flags, tol = n001_cell, (), {f"daf_{loc}": 0.005 for loc in LOCATIONS}
        scale = {"static_hook_load_t": "log"}
    table = sweep(func, g, {}, flags=flags, refine_tol=tol, refine=refine,
                  axis_scale=scale, max_cells=max_cells)
    table.meta.update({"table": name, "function": "digitalmodel." + _FUNCTIONS[name]})
    if name == "sling":
        table.meta.update({"sling_mbl_kn": SLING_MBL_KN, "required_factor": 4.0,
                           "tilt_factor": 1.05, "share": "equal, 1/n",
                           "hook_load": "weight_kn x daf"})
    if name == "dnv273":
        table.meta["share"] = "equal, 1/legs"
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    """All five tables, keyed by name."""
    caps = dict(MAX_CELLS)
    caps.update(max_cells or {})
    out = {}
    for name in TABLES:
        g = {a: v for a, v in (grid or {}).items() if a in _GRID_KEYS[name]}
        out[name] = build_table(name, g, refine=refine, max_cells=caps[name])
    return out


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
class Linear(Invariant):
    """``output`` is proportional to ``along`` between neighbours on every grid line.

    For each neighbouring pair (i, j) the check is
    |out_j - out_i (x_j / x_i)| <= abs_tol (1 + x_j / x_i) + rel_tol |out_j|.
    ``abs_tol`` is the rounding of the output (half its last digit), applied to
    both cells; ``abs_tol = 0`` asks for proportionality to ``rel_tol``.
    """

    def __init__(self, output: str, along: str, *, abs_tol: float = 0.0, rel_tol: float = 1e-12,
                 name: Optional[str] = None) -> None:
        self.output, self.along = output, along
        self.abs_tol, self.rel_tol = abs_tol, rel_tol
        self.name = name or f"{output} proportional to {along}"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                a, b = _num(table[i][self.output]), _num(table[j][self.output])
                xa, xb = _num(table[i][self.along]), _num(table[j][self.along])
                if not all(math.isfinite(t) for t in (a, b, xa, xb)) or xa == 0:
                    continue
                n += 1
                ratio = xb / xa
                want = a * ratio
                if abs(b - want) > self.abs_tol * (1.0 + ratio) + self.rel_tol * abs(b):
                    out.append(Violation(
                        self.name,
                        [table.inputs_of(table[i]), table.inputs_of(table[j])],
                        f"{self.output} {a!r} -> {b!r}, proportional value {want!r}",
                        [a, b],
                    ))
        return out, n


class ConstantFrom(Invariant):
    """``output`` is the same between neighbours on every ``along`` line from ``start`` on.

    For a per-unit-weight output this is weight proportionality of the load.
    Both cells of a pair must be at or above ``start``. Two NaN cells (a refused
    input) are skipped; a finite cell next to a NaN cell is a break.
    """

    def __init__(self, output: str, along: str, start: float, *, rel_tol: float = 1e-12,
                 name: Optional[str] = None) -> None:
        self.output, self.along, self.start, self.rel_tol = output, along, start, rel_tol
        self.name = name or f"{output} constant along {along} from {start:g}"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                xa, xb = _num(table[i][self.along]), _num(table[j][self.along])
                if not (xa >= self.start and xb >= self.start):
                    continue
                a, b = _num(table[i][self.output]), _num(table[j][self.output])
                fa, fb = math.isfinite(a), math.isfinite(b)
                if not fa and not fb:
                    continue
                n += 1
                if fa != fb or not _rel_equal(a, b, self.rel_tol):
                    out.append(Violation(
                        self.name,
                        [table.inputs_of(table[i]), table.inputs_of(table[j])],
                        f"{self.output} {a!r} -> {b!r}, constant value expected",
                        [a, b],
                    ))
        return out, n


def _not_above(hi: str, lo: str, name: str, rel: float = 1e-12) -> RowRule:
    """Row rule ``row[hi] <= row[lo]`` (NaN on either side is skipped)."""
    def ok(r) -> bool:
        a, b = _num(r[hi]), _num(r[lo])
        if not (math.isfinite(a) and math.isfinite(b)):
            return True
        return a <= b * (1.0 + rel)
    return RowRule(name, ok, lambda r: f"{hi} {r[hi]!r} > {lo} {r[lo]!r}")


def _rel_equal(a: float, b: float, rel: float = 1e-12) -> bool:
    return abs(a - b) <= rel * max(abs(a), abs(b), 1e-300)


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    if name == "two_leg":
        return [
            NoNaN(),
            Monotone("tension_kn", "angle_from_vertical_deg", "non_decreasing",
                     name="T non-decreasing in angle from vertical (smaller angle to horizontal)"),
            Linear("tension_kn", "load_kn", name="T proportional to W"),
            RowRule("vertical component = W/2",
                    lambda r: r["vertical_kn"] == r["load_kn"] / 2.0,
                    lambda r: f"{r['vertical_kn']!r} vs {r['load_kn']!r}"),
            RowRule("horizontal components cancel",
                    lambda r: r["left_horizontal_kn"] == -r["right_horizontal_kn"],
                    lambda r: f"{r['left_horizontal_kn']!r}, {r['right_horizontal_kn']!r}"),
            RowRule("T >= W/2", lambda r: r["tension_kn"] >= r["load_kn"] / 2.0,
                    lambda r: f"{r['tension_kn']!r}"),
            RowRule("T^2 = V^2 + H^2",
                    lambda r: _rel_equal(r["tension_kn"] ** 2,
                                         r["vertical_kn"] ** 2 + r["right_horizontal_kn"] ** 2, 1e-12),
                    lambda r: f"{r['tension_kn']!r}"),
        ]
    if name == "sling":
        out = [NoNaN([c for n in SLING_COUNTS for c in (f"tension_n{n}_kn", f"static_n{n}_kn")])]
        for n in SLING_COUNTS:
            t = f"tension_n{n}_kn"
            out += [
                Monotone(t, "sling_angle_deg", "non_increasing",
                         name=f"{t} non-increasing in angle from horizontal"),
                Monotone(t, "skew_load_factor", "non_decreasing", name=f"{t} non-decreasing in SKL"),
                Monotone(t, "daf", "non_decreasing", name=f"{t} non-decreasing in DAF"),
                Linear(t, "weight_kn", name=f"{t} proportional to weight"),
                Linear(t, "daf", name=f"{t} proportional to DAF"),
                RowRule(f"share_n{n} = 1/{n}", lambda r, n=n: r[f"share_n{n}"] == 1.0 / n,
                        lambda r, n=n: f"{r[f'share_n{n}']!r}"),
                RowRule(f"skl_n{n} = max(SKL, minimum for {n})",
                        lambda r, n=n: r[f"skl_n{n}"] == max(r["skew_load_factor"],
                                                             _SKL_BY_LEG_COUNT.get(n, 1.0)),
                        lambda r, n=n: f"{r[f'skl_n{n}']!r}"),
                RowRule(f"passes_n{n} only with SKL at or above the minimum",
                        lambda r, n=n: not r[f"passes_n{n}"]
                        or r["skew_load_factor"] >= _SKL_BY_LEG_COUNT.get(n, 1.0),
                        lambda r, n=n: f"SKL {r['skew_load_factor']!r}"),
            ]
        for n0, n1 in zip(SLING_COUNTS, SLING_COUNTS[1:]):
            out.append(_not_above(f"tension_n{n1}_kn", f"tension_n{n0}_kn",
                                  f"T({n1} slings) <= T({n0} slings) at equal share"))
        return out
    if name == "rsl_271":
        out = [NoNaN()]
        for n in RSL_LEGS:
            c = f"rsl_n{n}_kn"
            out += [
                Monotone(c, "rsl_angle_deg", "non_decreasing",
                         name=f"{c} non-decreasing in angle from vertical"),
                Linear(c, "rsl_weight_kn", name=f"{c} proportional to weight"),
            ]
        for n0, n1 in zip(RSL_LEGS, RSL_LEGS[1:]):
            out.append(_not_above(f"rsl_n{n1}_kn", f"rsl_n{n0}_kn",
                                  f"RSL({n1} legs) <= RSL({n0} legs)"))
        out.append(RowRule("RSL(5 and 6 legs) = RSL(4 legs)",
                           lambda r: r["rsl_n5_kn"] == r["rsl_n4_kn"] == r["rsl_n6_kn"],
                           lambda r: f"{r['rsl_n4_kn']!r}, {r['rsl_n5_kn']!r}, {r['rsl_n6_kn']!r}"))
        return out
    if name == "dnv273":
        out = [NoNaN([f"design_factor_{c}" for c in CLASSES]
                     + [f"rsf_over_weight_{c}_n1" for c in CLASSES])]
        for cls in CLASSES:
            out.append(Monotone(f"design_factor_{cls}", "gross_mass_t", "non_increasing",
                                name=f"design factor {cls} non-increasing in mass"))
            for legs in DNV273_LEGS:
                c = f"rsf_over_weight_{cls}_n{legs}"
                out.append(Monotone(c, "gross_mass_t", "non_increasing",
                                    name=f"{c} non-increasing in mass"))
                if legs > 1:
                    out += [
                        Monotone(c, "dnv273_angle_deg", "non_decreasing",
                                 name=f"{c} non-decreasing in angle from vertical"),
                        Monotone(c, "dnv273_skl", "non_decreasing", name=f"{c} non-decreasing in SKL"),
                    ]
            for n0, n1 in ((2, 3), (3, 4)):
                out.append(_not_above(f"rsf_over_weight_{cls}_n{n1}", f"rsf_over_weight_{cls}_n{n0}",
                                      f"{cls}: RSF({n1} legs) <= RSF({n0} legs) at equal share"))
        for legs in DNV273_LEGS:
            out.append(_not_above(f"rsf_over_weight_R45_n{legs}", f"rsf_over_weight_R60_n{legs}",
                                  f"R45 <= R60, {legs} legs"))
            out.append(_not_above(f"rsf_over_weight_R30_n{legs}", f"rsf_over_weight_R45_n{legs}",
                                  f"R30 <= R45, {legs} legs"))
        # From 50 t the design factor is constant, so the padeye load is
        # proportional to weight: RSF/W is the same at every mass from 50 t on.
        for cls in CLASSES:
            for legs in DNV273_LEGS:
                c = f"rsf_over_weight_{cls}_n{legs}"
                out.append(ConstantFrom(c, "gross_mass_t", 50.0,
                                        name=f"{c} constant from 50 t (load proportional to weight)"))
        # Each class carries a finite load exactly where the SKL is accepted.
        for cls in CLASSES:
            for legs in DNV273_LEGS[1:]:
                out.append(RowRule(
                    f"{cls}, {legs} legs: finite exactly where the SKL is accepted",
                    lambda r, cls=cls, legs=legs: math.isfinite(_num(r[f"rsf_over_weight_{cls}_n{legs}"]))
                    == bool(r[f"skl_accepted_n{legs}"]),
                    lambda r, cls=cls, legs=legs: f"{r[f'rsf_over_weight_{cls}_n{legs}']!r}, "
                    f"accepted {r[f'skl_accepted_n{legs}']!r}"))
        for legs, minimum in ((2, 1.1), (3, 1.1), (4, 1.25)):
            out.append(RowRule(f"SKL refused only below {minimum} ({legs} legs)",
                               lambda r, legs=legs, minimum=minimum:
                               r[f"skl_accepted_n{legs}"] == (r["dnv273_skl"] >= minimum),
                               lambda r, legs=legs: f"SKL {r['dnv273_skl']!r}"))
        return out
    if name == "n001":
        out = [NoNaN()]
        for loc in LOCATIONS:
            out += [
                Monotone(f"daf_{loc}", "static_hook_load_t", "non_increasing",
                         name=f"DAF {loc} non-increasing in hook load"),
                RowRule(f"DAF {loc} >= 1", lambda r, loc=loc: r[f"daf_{loc}"] >= 1.0,
                        lambda r, loc=loc: f"{r[f'daf_{loc}']!r}"),
                Linear(f"factor_{loc}", "n001_skl", name=f"factor {loc} proportional to SKL"),
                RowRule(f"factor {loc} = DAF x SKL x 1.69",
                        lambda r, loc=loc: _rel_equal(r[f"factor_{loc}"],
                                                      r[f"daf_{loc}"] * r["n001_skl"] * 1.3 * 1.3),
                        lambda r, loc=loc: f"{r[f'factor_{loc}']!r}"),
                RowRule(f"lift_dynamic_factor {loc} = n001_dynamic_factor",
                        lambda r, loc=loc: r[f"daf_via_lift_{loc}"] == r[f"daf_{loc}"],
                        lambda r, loc=loc: f"{r[f'daf_via_lift_{loc}']!r}"),
            ]
        out.append(_not_above("daf_onshore", "daf_inshore", "DAF onshore <= inshore"))
        out.append(_not_above("daf_inshore", "daf_offshore", "DAF inshore <= offshore"))
        out.append(RowRule("DAF below 3 t = DAF at 3 t",
                           lambda r: r["static_hook_load_t"] > 3.0
                           or all(r[f"daf_{loc}"] == cc.n001_dynamic_factor(3.0, loc) for loc in LOCATIONS),
                           lambda r: f"{r['daf_offshore']!r}"))
        return out
    raise ValueError(f"name must be one of {TABLES}, got {name!r}")


# ---------------------------------------------------------------------------
# Unusual inputs
# ---------------------------------------------------------------------------
def _two(**kw):
    return calculate_two_leg_sling_forces(**kw).tension_per_leg


def _rsl(**kw):
    return resultant_sling_load(**kw)


def _sling(hook_load_kN=1000.0, **kw):
    base = dict(num_slings=4, sling_angle_deg=60.0, skew_load_factor=1.33,
                allow_equal_load_share=True)
    base.update(kw)
    return SlingConfig(**base).calculate_sling_tension(hook_load_kN)["sling_tension_per_leg_kN"]


def _n001(**kw):
    return cc.n001_dynamic_factor(**kw)


def _lift(**kw):
    return cc.lift_dynamic_factor(**kw)[0]


def _d273(**kw):
    base = dict(gross_mass_t=20.0, operational_class="R60", legs=4, skew_factor=1.25,
                most_loaded_share=0.25, sling_angle_deg=30.0)
    base.update(kw)
    return math.prod(f.value for f in cc.dnv_273_load_factors(**base))


_CALLS = {"two_leg": _two, "rsl_271": _rsl, "sling": _sling, "n001": _n001, "lift": _lift,
          "dnv273": _d273}
_BASE = {
    "two_leg": {"applied_vertical_load": 100.0, "angle_from_vertical_deg": 30.0},
    "rsl_271": {"weight": 100.0, "n_legs": 3, "angle": math.radians(30.0)},
    "sling": {},
    "n001": {"static_hook_load_t": 50.0, "location": "offshore"},
    "lift": {"static_hook_load_t": 50.0, "dynamic_factor": 1.2},
    "dnv273": {},
}


def _np(kind: str, value):
    """A NumPy scalar of ``kind`` (``int64`` or ``float64``)."""
    return {"int64": np.int64, "float64": np.float64}[kind](value)


#: (function, input, label, value factory, expected). ``value factory``
#: returns the probe value (NumPy values are built when probed); ``expected``
#: is "refuse" or "accept". NaN, zero, booleans and NumPy integers on every
#: function's main inputs, and non-integer leg counts. A zero hook load is
#: accepted by ``SlingConfig`` on purpose (its check is "non-negative").
PROBES = (
    ("two_leg", "applied_vertical_load", "NaN", lambda: math.nan, "refuse"),
    ("two_leg", "applied_vertical_load", "0", lambda: 0.0, "refuse"),
    ("two_leg", "applied_vertical_load", "True", lambda: True, "refuse"),
    ("two_leg", "applied_vertical_load", "numpy int64 100", lambda: _np("int64", 100), "accept"),
    ("two_leg", "angle_from_vertical_deg", "True", lambda: True, "refuse"),
    ("two_leg", "angle_from_vertical_deg", "90", lambda: 90.0, "refuse"),
    ("rsl_271", "weight", "NaN", lambda: math.nan, "refuse"),
    ("rsl_271", "weight", "0", lambda: 0.0, "refuse"),
    ("rsl_271", "weight", "-100", lambda: -100.0, "refuse"),
    ("rsl_271", "weight", "True", lambda: True, "refuse"),
    ("rsl_271", "n_legs", "2.5", lambda: 2.5, "refuse"),
    ("rsl_271", "n_legs", "NaN", lambda: math.nan, "refuse"),
    ("rsl_271", "n_legs", "numpy int64 3", lambda: _np("int64", 3), "accept"),
    ("rsl_271", "angle", "NaN", lambda: math.nan, "refuse"),
    ("sling", "hook_load_kN", "NaN", lambda: math.nan, "refuse"),
    ("sling", "hook_load_kN", "0", lambda: 0.0, "accept"),
    ("sling", "hook_load_kN", "True", lambda: True, "refuse"),
    ("sling", "hook_load_kN", "numpy int64 1000", lambda: _np("int64", 1000), "accept"),
    ("sling", "num_slings", "True", lambda: True, "refuse"),
    ("sling", "num_slings", "2.5", lambda: 2.5, "refuse"),
    ("sling", "num_slings", "numpy int64 3", lambda: _np("int64", 3), "accept"),
    ("sling", "sling_angle_deg", "NaN", lambda: math.nan, "refuse"),
    ("n001", "static_hook_load_t", "NaN", lambda: math.nan, "refuse"),
    ("n001", "static_hook_load_t", "0", lambda: 0.0, "refuse"),
    ("n001", "static_hook_load_t", "True", lambda: True, "refuse"),
    ("n001", "static_hook_load_t", "numpy int64 50", lambda: _np("int64", 50), "accept"),
    ("n001", "static_hook_load_t", "numpy float64 50", lambda: _np("float64", 50), "accept"),
    ("lift", "dynamic_factor", "True", lambda: True, "refuse"),
    ("lift", "dynamic_factor", "NaN", lambda: math.nan, "refuse"),
    ("lift", "static_hook_load_t", "numpy int64 50", lambda: _np("int64", 50), "accept"),
    ("dnv273", "legs", "numpy int64 4", lambda: _np("int64", 4), "accept"),
    ("dnv273", "gross_mass_t", "numpy int64 20", lambda: _np("int64", 20), "accept"),
    ("dnv273", "sling_angle_deg", "True", lambda: True, "refuse"),
    ("dnv273", "most_loaded_share", "True", lambda: True, "refuse"),
    ("dnv273", "skew_factor", "NaN", lambda: math.nan, "refuse"),
)

#: Issue that records why a probe does not do what ``expected`` says, keyed by
#: (function, input, label). Empty: main fixed every cause the first build
#: found (#6349 RSL input checks, #6350 booleans read as 1, #6285 NumPy
#: integers refused in ``lifting_lug.code_checks``). The tests fail if a probe
#: misbehaves without an entry here, or if an entry no longer misbehaves.
KNOWN_CAUSES: dict = {}

#: Issue that records each invariant break, by invariant name. Empty: #6348
#: (``SlingConfig`` rounded tension to 0.1 kN) is fixed on main by #6545. The
#: tests fail if an invariant breaks without an entry, or if an entry holds.
KNOWN_BREAKS: dict = {}


def range_probes() -> list:
    """Call each function with each of :data:`PROBES`; record what it does.

    Returns one dict per probe: function, input, label, ``expected``,
    ``refused``, ``as_expected``, the value returned when accepted (``repr``,
    so NaN survives JSON) and the known-cause issue, if any.
    """
    out = []
    for func, name, label, make, expected in PROBES:
        kw = dict(_BASE[func])
        kw[name] = make()
        try:
            value = _CALLS[func](**kw)
        except (ValueError, TypeError) as exc:
            refused, result, message = True, None, str(exc).splitlines()[0][:160]
        else:
            refused, result, message = False, repr(float(value)), None
        out.append({"function": func, "input": name, "value": label, "expected": expected,
                    "refused": refused, "as_expected": refused == (expected == "refuse"),
                    "result": result, "message": message,
                    "known_cause_issue": KNOWN_CAUSES.get((func, name, label))})
    return out


@dataclass
class SlingLookupResult(LookupResult):
    """:class:`LookupResult` with two more reasons not to trust the value.

    ``steps_crossed`` lists (axis, limit) of each :data:`STEPS` limit inside
    the enclosing cell; ``non_finite`` lists requested outputs that came out
    NaN or infinite (a refused input, such as an SKL below the leg-count
    minimum). Either makes ``trusted`` False, as do the reasons of
    :class:`LookupResult` (outside the grid, a flag edge, ``nan_outputs``).
    """

    steps_crossed: list = field(default_factory=list)
    non_finite: list = field(default_factory=list)

    @property
    def trusted(self) -> bool:
        return super().trusted and not self.steps_crossed and not self.non_finite


def _real(name: str, raw) -> float:
    """``raw`` as a finite float, or ``ValueError`` naming ``name``.

    Accepted: Python ``int``, ``float`` and other ``numbers.Real`` (not
    ``bool``), ``decimal.Decimal``, NumPy integer and floating scalars, and
    0-d arrays holding one of these. Refused: booleans of any kind, complex
    numbers, ``timedelta64`` and ``datetime64``, strings, ``None``, ``pandas.NA``,
    dates and times, masked values, arrays with one or more dimensions, and NaN
    or infinite values (including an ``int`` too large for a float).
    """
    x = raw
    if isinstance(x, np.ma.MaskedArray) and np.ma.is_masked(x):
        raise ValueError(f"{name} must be a number, got a masked value")
    if isinstance(x, np.ndarray):
        if x.dtype.kind == "b":
            raise ValueError(f"{name} must be a number, not a boolean")
        if x.ndim != 0:
            raise ValueError(f"{name} must be a scalar number, got an array of shape {x.shape}")
        x = x.item()  # a 0-d array: its element (an object array gives the object)
    if isinstance(x, (bool, np.bool_)):
        raise ValueError(f"{name} must be a number, not a boolean")
    if isinstance(x, np.generic):
        if x.dtype.kind not in "iuf":
            raise ValueError(f"{name} must be a real number, got {type(x).__name__} {raw!r}")
    elif not isinstance(x, (numbers.Real, decimal.Decimal)):
        raise ValueError(f"{name} must be a real number, got {type(x).__name__} {raw!r}")
    try:
        v = float(x)
    except OverflowError:
        v = math.inf
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite, got {raw!r}")
    return v


def lookup_sling(table: Table, outputs: Optional[Sequence[str]] = None,
                 **point: float) -> SlingLookupResult:
    """:func:`digitalmodel.lookup.lookup` that refuses a non-finite, negative or non-real input.

    Each swept input must be a finite real number (see :func:`_real`: booleans,
    complex numbers, ``timedelta64``, strings and arrays are refused with
    ``ValueError``). Angles may be zero; every other swept input must be
    positive. Any other key is passed to :func:`lookup`, which refuses a key
    the table neither sweeps nor fixes (the sling tables fix none). An unknown
    output raises ``KeyError``. The result is untrusted outside the grid,
    across a flag edge, across a :data:`STEPS` limit (a Table 16-1 row edge)
    and where a requested output is NaN at a weighted corner or not finite.
    """
    may_be_zero = {"angle_from_vertical_deg", "rsl_angle_deg", "dnv273_angle_deg"}
    clean = {}
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        raw = point[a]
        v = _real(a, raw)
        if v < 0 or (v == 0 and a not in may_be_zero):
            raise ValueError(f"{a} must be {'non-negative' if a in may_be_zero else 'positive'}, got {raw!r}")
        clean[a] = v
    if clean.get("daf", 1) < 1:
        raise ValueError("daf must be at least 1")
    extra = {k: v for k, v in point.items() if k not in clean}
    outputs = list(outputs or table.outputs)
    unknown = [c for c in outputs if c not in table.outputs and c not in table.flags]
    if unknown:
        raise KeyError(f"unknown outputs {unknown}; the table has {table.outputs}")
    res = lookup(table, {**extra, **clean}, outputs)
    if (table.meta.get("table") == "sling" and not res.outside_grid
            and clean["sling_angle_deg"] not in table.axes["sling_angle_deg"]):
        res.apply_cell(sling_cell(**clean))
    crossed = []
    for a, limits in STEPS.get(table.meta.get("table"), {}).items():
        vals, x = table.axes.get(a, []), clean.get(a)
        if x is None or len(vals) < 2 or not vals[0] < x < vals[-1]:
            continue  # outside the grid is already untrusted
        i = bisect.bisect_right(vals, x) - 1
        lo, hi = vals[i], vals[i + 1]
        if lo < x < hi:  # on a node the value is the module's own
            crossed += [(a, s) for s in limits if lo <= s < hi]
    non_finite = [c for c in outputs if not math.isfinite(_num(res.values.get(c)))]
    fields = {f.name: getattr(res, f.name) for f in dataclasses.fields(res)}
    return SlingLookupResult(**fields, steps_crossed=crossed, non_finite=non_finite)
