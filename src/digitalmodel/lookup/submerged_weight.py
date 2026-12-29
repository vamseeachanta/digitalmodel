"""Lookup table: submerged weight and specific gravity of a coated pipe (P14 module 17).

Each cell calls the module code and repeats no weight formula:

* :func:`digitalmodel.subsea.on_bottom_stability.e305_simplified.weight_build_up`,
  the layered build-up (steel, corrosion coating, concrete, contents), and
* :func:`digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.submerged_weight_per_meter`,
  the single-coating function the Deckhand tool ``submerged_pipe_weight`` is
  ported from. It is called with one coating of the same outer diameter and the
  same coating mass (the volume-weighted density of the corrosion coating and
  the concrete), so it must give the same weight as the build-up.

The specific gravity is the pipe's mass per metre over the mass of water it
displaces, ``weight_n_m / buoyancy_n_m`` of the build-up. ``sinks`` (the
pass/fail flag) is a positive submerged weight.

Invariants (the owner's two, plus bookkeeping checks): a thicker concrete layer
or denser contents never lower the submerged weight; the specific gravity rises
with every added mass at fixed volume (denser steel coating, concrete or
contents); see ``docs/lookup/submerged_weight/README.md``.
"""

from __future__ import annotations

import math
import sys
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.common import validate
from digitalmodel.lookup.invariants import Invariant, Monotone, NoNaN, RowRule, Violation
from digitalmodel.lookup.table import LookupResult, Table, _num, lookup, sweep
from digitalmodel.subsea.on_bottom_stability import dnv_rp_f109 as f109
from digitalmodel.subsea.on_bottom_stability import e305_simplified as e305

__all__ = [
    "AXES",
    "FIXED",
    "MAX_CELLS",
    "G",
    "MIN_STEEL_OD_M",
    "LayerThickness",
    "RisesWithMass",
    "cell",
    "equivalent_coating_density",
    "build_table",
    "invariants",
    "PROBES",
    "range_probes",
    "lookup_weight",
]

#: Gravity (m/s2). The single-coating F109 function has 9.81 built in and cites
#: DNV-RP-F109 clause 1.5 for it; the build-up takes g from its caller, and this
#: table passes the same 9.81.
G = 9.81

#: Smallest steel OD (m) that ``cell`` accepts: 2**-511 = 1.4916681462400413e-154,
#: the smallest float whose square, 2**-1022, is a normal float. Below it every
#: area in the build-up is subnormal and loses resolution (at OD 2e-162 the
#: weight even changes sign).
MIN_STEEL_OD_M = 2.0**-511

#: Inputs held constant. Steel density 7850 kg/m3 (assumed: the common C-Mn
#: value, not confirmed here from two primary sources). The build-up's other
#: terms (inside corrosion allowance, water absorption of the concrete, marine
#: growth, field joints, added mass) are zero: this table covers the four
#: layers only.
FIXED = {
    "steel_density_kg_m3": 7850.0,
    "corrosion_allowance_m": 0.0,
    "absorption_mass_fraction": 0.0,
    "marine_growth_m": 0.0,
    "marine_growth_density_kg_m3": 0.0,
    "field_joint_fraction": 0.0,
    "field_joint_m": 0.0,
    "field_joint_density_kg_m3": 0.0,
    "added_mass_kg_m": 0.0,
}

#: Axis values. Geometry axes come first, so that when refinement candidates
#: tie (every pass/fail flip scores infinity) the cell cap is spent on geometry,
#: where the weight bends, and not on the density axes, where it is linear.
#: Ties are taken in axis order, so concrete (the largest change of outer
#: diameter) leads and the thin corrosion coating comes last.
#: Ranges are the worker's choice (assumed; see the README):
#: steel OD 4.5 in to 60 in; wall 5 to 40 mm; corrosion coating 0 to 10 mm at
#: 900 to 1450 kg/m3; concrete 0 to 150 mm at 2250 to 3400 kg/m3; contents 0
#: (empty) to 1250 kg/m3; water 1000 to 1050 kg/m3.
AXES = {
    "concrete_m": [0.0, 0.025, 0.05, 0.1, 0.15],
    "steel_od_m": [0.1143, 0.2191, 0.3239, 0.508, 0.762, 1.067, 1.524],
    "wall_m": [0.005, 0.0127, 0.02, 0.03, 0.04],
    "corrosion_coating_m": [0.0, 0.005, 0.010],
    "corrosion_coating_density_kg_m3": [900.0, 1175.0, 1450.0],
    "concrete_density_kg_m3": [2250.0, 2825.0, 3400.0],
    "contents_density_kg_m3": [0.0, 625.0, 1250.0],
    "water_density_kg_m3": [1000.0, 1025.0, 1050.0],
}

MAX_CELLS = 300_000

#: Refinement tolerance: a midpoint goes in where neighbouring specific
#: gravities differ by more than this, or where ``sinks`` flips.
SG_TOL = 0.25


def _unwrap(x):
    """A plain 0-d NumPy array of a real number becomes its scalar.

    Only an exact ``np.ndarray`` (not a subclass) of integer, unsigned,
    floating or object dtype is unwrapped; an object item then goes through
    the build-up's own check. Every other array is refused with
    ``ValueError``: one with a dimension (not a point), a masked array or
    ``np.ma.masked`` (``.item()`` ignores the mask), and a 0-d array of
    booleans, complex numbers or time types (``.item()`` turns a
    nanosecond ``timedelta64`` or ``datetime64`` into an int).
    """
    if isinstance(x, np.ndarray):
        if type(x) is not np.ndarray:
            raise ValueError(f"expected a number, not a {type(x).__name__}")
        if x.ndim > 0:
            raise ValueError(f"expected a number, not an array of shape {x.shape}")
        if x.dtype.kind not in "iufO":
            raise ValueError(f"expected a number, not a 0-d array of dtype {x.dtype}")
        return x.item()
    return x


def _number(name: str, x, *, positive: bool = False) -> float:
    """``x`` as a finite float, checked by the build-up's own input rule.

    The allow-list is that of ``e305_simplified`` (int, float, NumPy integer
    and floating scalars; not bool, ``numpy.bool_``, ``timedelta64``, complex,
    Decimal, strings, lists or arrays), applied after a 0-d array is
    unwrapped. ``positive`` refuses zero; a negative value is always refused.
    """
    return e305._finite(name, _unwrap(x), positive=positive)


def equivalent_coating_density(
    steel_od_m: float,
    corrosion_coating_m: float,
    corrosion_coating_density_kg_m3: float,
    concrete_m: float,
    concrete_density_kg_m3: float,
) -> float:
    """Volume-weighted density of the corrosion coating and concrete annuli (kg/m3).

    The coating ring runs from the steel OD ``D`` outward by ``tc`` and has
    area ``pi*tc*(D + tc)``; the concrete ring starts at ``D + 2*tc`` and has
    area ``pi*tk*(D + 2*tc + tk)``. A bare pipe (both thicknesses zero) gives
    0.0, the placeholder the single-coating function accepts with a zero
    coating thickness. With one layer only, the result is that layer's
    density exactly, however thin the layer.

    Accepted inputs: finite real numbers (NumPy scalars and 0-d arrays
    included), a positive ``steel_od_m`` and non-negative thicknesses and
    densities. Anything else raises ``ValueError``.

    :func:`lookup_weight` uses this at the requested point instead of
    interpolating the column: between a bare node (0.0) and a coated node the
    interpolated placeholder is not a physical density.
    """
    d = _number("steel_od_m", steel_od_m, positive=True)
    tc = _number("corrosion_coating_m", corrosion_coating_m)
    tk = _number("concrete_m", concrete_m)
    rho_c = _number("corrosion_coating_density_kg_m3", corrosion_coating_density_kg_m3)
    rho_k = _number("concrete_density_kg_m3", concrete_density_kg_m3)
    s = max(tc, tk)
    if s == 0.0:
        return 0.0
    # Both areas are divided by pi*s, so neither underflows to zero for a
    # tiny layer: the larger ratio is 1 and the sum is at least ``d``.
    a_c = (tc / s) * (d + tc)
    a_k = (tk / s) * (d + 2.0 * tc + tk)
    rho = (a_c * rho_c + a_k * rho_k) / (a_c + a_k)
    if not math.isfinite(rho):
        raise ValueError("the layer areas overflow for the supplied pipe")
    return rho


def cell(
    concrete_m: float,
    steel_od_m: float,
    wall_m: float,
    corrosion_coating_m: float,
    corrosion_coating_density_kg_m3: float,
    concrete_density_kg_m3: float,
    contents_density_kg_m3: float,
    water_density_kg_m3: float,
    **fixed: float,
) -> dict:
    """One cell: the build-up and the single-coating function at one point.

    Positional arguments follow :data:`AXES` (concrete thickness first).

    Accepted inputs: finite real numbers (NumPy scalars and plain 0-d arrays
    included); a steel OD of at least :data:`MIN_STEEL_OD_M`; a positive wall
    below OD/2; positive coating, concrete and water densities; non-negative
    thicknesses and contents density; a buoyancy of at least
    ``sys.float_info.min``; a finite specific gravity (at OD 0.508 m, wall
    0.02 m, bare and empty,
    water density of about 6.6e-306 kg/m3 or more). Keyword arguments may
    name only a key of :data:`FIXED`, and only at its held value (steel
    density 7850, every other term zero), because the F109 column covers the
    four layers only. Anything else raises ``ValueError``.
    """
    # The table covers the four layers only, and the F109 column sees only
    # those layers, so a held input may be given only at its held value.
    unknown = sorted(set(fixed) - set(FIXED))
    if unknown:
        raise ValueError(f"cell does not take {unknown}; held inputs are {sorted(FIXED)}")
    kw = dict(FIXED)
    kw.update(fixed)
    # The raw values go to ``e305.Pipe``, whose own check refuses booleans,
    # wrapped booleans, time types, complex numbers and strings; only a 0-d
    # array is unwrapped first.
    pipe = e305.Pipe(
        steel_od_m=_unwrap(steel_od_m),
        wall_m=_unwrap(wall_m),
        corrosion_coating_m=_unwrap(corrosion_coating_m),
        corrosion_coating_density_kg_m3=_unwrap(corrosion_coating_density_kg_m3),
        concrete_m=_unwrap(concrete_m),
        concrete_density_kg_m3=_unwrap(concrete_density_kg_m3),
        contents_density_kg_m3=_unwrap(contents_density_kg_m3),
        water_density_kg_m3=_unwrap(water_density_kg_m3),
        **{k: _unwrap(v) for k, v in kw.items()},
    )
    # Checked after ``Pipe`` so that its own type checks run first.
    for k, held in FIXED.items():
        if getattr(pipe, k) != held:
            raise ValueError(f"{k} is held at {held} in this table; got {getattr(pipe, k)!r}")
    validate.in_range("steel_od_m", pipe.steel_od_m, MIN_STEEL_OD_M, sys.float_info.max)
    res = e305.weight_build_up(pipe, g=G)
    if res.buoyancy_n_m < sys.float_info.min:
        # A tiny water density: a subnormal buoyancy would make SG inexact.
        raise ValueError("buoyancy_n_m is below the smallest normal float")
    sg = res.weight_n_m / res.buoyancy_n_m
    if not math.isfinite(sg):
        # A normal but tiny buoyancy can still make W/B exceed the float max.
        raise ValueError("specific_gravity overflows for the supplied pipe")
    masses = dict(res.component_mass_kg_m)
    # One coating with the same outer diameter and the same coating mass.
    coat_t = pipe.corrosion_coating_m + pipe.concrete_m
    d = pipe.steel_od_m
    rho_eq = equivalent_coating_density(
        d, pipe.corrosion_coating_m, pipe.corrosion_coating_density_kg_m3,
        pipe.concrete_m, pipe.concrete_density_kg_m3)
    w_f109 = f109.submerged_weight_per_meter(
        d, pipe.wall_m, pipe.steel_density_kg_m3, rho_eq, coat_t,
        pipe.contents_density_kg_m3, pipe.water_density_kg_m3)
    return {
        "submerged_weight_n_m": res.submerged_weight_n_m,
        "specific_gravity": sg,
        "mass_kg_m": res.mass_kg_m,
        "buoyancy_n_m": res.buoyancy_n_m,
        "outer_diameter_m": res.hydrodynamic_diameter_m,
        "steel_mass_kg_m": masses["steel"],
        "corrosion_coating_mass_kg_m": masses["corrosion_coating"],
        "concrete_mass_kg_m": masses["concrete"],
        "contents_mass_kg_m": masses["contents"],
        "equivalent_coating_density_kg_m3": rho_eq,
        "f109_submerged_weight_n_m": w_f109,
        "sinks": res.submerged_weight_n_m > 0.0,
    }


def build_table(
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: int = MAX_CELLS,
    sg_tol: float = SG_TOL,
) -> Table:
    """Sweep :func:`cell`. ``grid`` overrides axis values by name.

    Refinement inserts midpoints where ``sinks`` flips (the pipe turns from
    floating to sinking) or the specific gravity of neighbours differs by more
    than ``sg_tol``.
    """
    over = dict(grid or {})
    unknown = set(over) - set(AXES)
    if unknown:
        raise ValueError(f"unsupported grid axes {sorted(unknown)}")
    g = {a: list(over.get(a, vals)) for a, vals in AXES.items()}
    # FIXED goes in as the sweep's fixed inputs, so that ``lookup`` accepts a
    # held input only at its held value.
    table = sweep(cell, g, dict(FIXED), flags=("sinks",), refine_tol={"specific_gravity": sg_tol},
                  refine=refine, max_cells=max_cells)
    table.meta.update({
        "function": "digitalmodel.subsea.on_bottom_stability.e305_simplified.weight_build_up; "
                    "digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.submerged_weight_per_meter",
        "g_m_s2": G,
        "held_constant": dict(FIXED),
        "sg_tol": sg_tol,
    })
    return table


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
class LayerThickness(Invariant):
    """Along a layer-thickness axis, the weight moves with the sign of (layer - displaced) density.

    Thickening an outer layer adds mass at the layer density and displaces
    water at the water density, so the weight must not fall where the layer is
    denser than the water and must not rise where it is lighter (a polyethylene
    coating at 900 kg/m3 in 1025 kg/m3 water). For the steel wall the
    displaced medium is the contents: the wall grows inward. ``density`` and
    ``displaced`` name columns, or a number for ``density``.

    The rule holds only for the outermost layer: a thicker corrosion coating
    under concrete also pushes the concrete ring outward and enlarges it, so
    ``only_where_zero="concrete_m"`` limits that check to cells without
    concrete.
    """

    def __init__(self, output: str, along: str, density, displaced: str, *,
                 only_where_zero: Optional[str] = None,
                 rel_tol: float = 1e-12, name: Optional[str] = None) -> None:
        self.output, self.along, self.density, self.displaced = output, along, density, displaced
        self.only_where_zero = only_where_zero
        self.rel_tol = rel_tol
        self.name = name or f"{output} follows sign of density - {displaced} in {along}"

    def _rho(self, row) -> float:
        return float(self.density) if not isinstance(self.density, str) else _num(row[self.density])

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                ri, rj = table[i], table[j]
                a, b = _num(ri[self.output]), _num(rj[self.output])
                if not (math.isfinite(a) and math.isfinite(b)):
                    continue
                if self.only_where_zero and _num(ri[self.only_where_zero]) != 0:
                    continue
                n += 1
                excess = self._rho(ri) - _num(ri[self.displaced])
                tol = self.rel_tol * max(abs(a), abs(b), _num(ri["buoyancy_n_m"]))
                bad = (b < a - tol) if excess >= 0 else (b > a + tol)
                if bad:
                    out.append(Violation(
                        self.name, [table.inputs_of(ri), table.inputs_of(rj)],
                        f"{self.output} {a:.9g} -> {b:.9g} as {self.along} increases "
                        f"(density excess {excess:g} kg/m3)", [a, b]))
        return out, n


class RisesWithMass(Invariant):
    """``output`` rises strictly along a density axis wherever that layer has volume.

    ``active`` names the thickness column that must be positive (``None``: the
    layer always has volume, as the bore does). Where the layer has no volume
    the output must not change.
    """

    def __init__(self, output: str, along: str, active: Optional[str] = None,
                 name: Optional[str] = None) -> None:
        self.output, self.along, self.active = output, along, active
        self.name = name or f"{output} rises with {along}"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                ri, rj = table[i], table[j]
                a, b = _num(ri[self.output]), _num(rj[self.output])
                if not (math.isfinite(a) and math.isfinite(b)):
                    continue
                n += 1
                has_volume = self.active is None or _num(ri[self.active]) > 0
                bad = not (b > a) if has_volume else b != a
                if bad:
                    out.append(Violation(
                        self.name, [table.inputs_of(ri), table.inputs_of(rj)],
                        f"{self.output} {a!r} -> {b!r} as {self.along} increases"
                        f"{'' if has_volume else ' (layer has no volume)'}", [a, b]))
        return out, n


def _close(a: float, b: float, scale: float, rel: float = 1e-12) -> bool:
    """``|a - b| <= rel * |scale|``: the error is compared with the stated scale only."""
    return abs(a - b) <= rel * abs(scale)


def invariants() -> list:
    """The declared invariants of the table."""
    w, sg = "submerged_weight_n_m", "specific_gravity"
    rho_s = FIXED["steel_density_kg_m3"]
    return [
        NoNaN(),  # every numeric output column (a missing value counts as a break)
        # Owner: thicker concrete never lowers the weight (every concrete
        # density on the grid exceeds every water density).
        Monotone(w, "concrete_m", "non_decreasing", rel_tol=1e-12,
                 name="W non-decreasing in concrete thickness"),
        # Owner: denser contents never lower the weight.
        Monotone(w, "contents_density_kg_m3", "non_decreasing", rel_tol=1e-12,
                 name="W non-decreasing in contents density"),
        # Owner: SG rises with every added mass at fixed volume.
        RisesWithMass(sg, "contents_density_kg_m3", name="SG rises with contents density"),
        RisesWithMass(sg, "concrete_density_kg_m3", "concrete_m",
                      name="SG rises with concrete density (concrete present)"),
        RisesWithMass(sg, "corrosion_coating_density_kg_m3", "corrosion_coating_m",
                      name="SG rises with coating density (coating present)"),
        RisesWithMass(w, "concrete_density_kg_m3", "concrete_m",
                      name="W rises with concrete density (concrete present)"),
        RisesWithMass(w, "corrosion_coating_density_kg_m3", "corrosion_coating_m",
                      name="W rises with coating density (coating present)"),
        Monotone(sg, "water_density_kg_m3", "non_increasing", rel_tol=1e-12,
                 name="SG non-increasing in water density"),
        Monotone(w, "water_density_kg_m3", "non_increasing", rel_tol=1e-12,
                 name="W non-increasing in water density"),
        # Physics of thickness: the sign follows (layer - displaced) density.
        LayerThickness(w, "concrete_m", "concrete_density_kg_m3", "water_density_kg_m3",
                       name="W in concrete thickness follows concrete - water density"),
        LayerThickness(w, "corrosion_coating_m", "corrosion_coating_density_kg_m3",
                       "water_density_kg_m3", only_where_zero="concrete_m",
                       name="W in coating thickness follows coating - water density (no concrete)"),
        LayerThickness(w, "wall_m", rho_s, "contents_density_kg_m3",
                       name="W in wall thickness follows steel - contents density"),
        # Bookkeeping
        # Bookkeeping rows read values through ``_num``: a missing or
        # non-numeric value becomes NaN, fails the rule and is reported (the
        # NoNaN check above names it), instead of raising inside the check.
        RowRule("single-coating F109 function = layered build-up",
                lambda r: _close(_num(r.get("f109_submerged_weight_n_m")), _num(r.get(w)),
                                 _num(r.get("buoyancy_n_m"))),
                lambda r: f"{r.get('f109_submerged_weight_n_m')!r} vs {r.get(w)!r}"),
        RowRule("outer diameter = OD + 2 coating + 2 concrete",
                lambda r: _close(_num(r.get("outer_diameter_m")),
                                 r["steel_od_m"] + 2 * r["corrosion_coating_m"] + 2 * r["concrete_m"],
                                 _num(r.get("outer_diameter_m"))),
                lambda r: f"{r.get('outer_diameter_m')!r}"),
        RowRule("sinks = W > 0", lambda r: r.get("sinks") == (_num(r.get(w)) > 0),
                lambda r: f"sinks {r.get('sinks')!r}, W {r.get(w)!r}"),
    ]


# ---------------------------------------------------------------------------
# Out-of-range probes
# ---------------------------------------------------------------------------
_BASE_F109 = {"D_outer_m": 0.508, "t_wall_m": 0.02, "rho_steel_kg_m3": 7850.0,
              "rho_coat_kg_m3": 2825.0, "t_coat_m": 0.05, "rho_contents_kg_m3": 625.0,
              "rho_w_kg_m3": 1025.0}
_BASE_E305 = dict(FIXED, steel_od_m=0.508, wall_m=0.02, corrosion_coating_m=0.003,
                  corrosion_coating_density_kg_m3=1175.0, concrete_m=0.05,
                  concrete_density_kg_m3=2825.0, contents_density_kg_m3=625.0,
                  water_density_kg_m3=1025.0)

#: (function, input, value): booleans, a zero density under a positive
#: thickness, and finite inputs so large that the squares overflow. When this
#: table was first built, seven of the nine were accepted or raised
#: ``OverflowError`` (#6334, #6335, #6336). #6427 fixed all three on main, and
#: every probe is now refused with ``ValueError``; the probes stay as a
#: regression check.
PROBES = (
    ("f109", "D_outer_m", True),
    ("f109", "rho_w_kg_m3", True),
    ("f109", "rho_contents_kg_m3", True),
    ("f109", "D_outer_m", 1e155),
    ("f109", "rho_coat_kg_m3", 0.0),
    ("e305", "steel_od_m", True),
    ("e305", "concrete_density_kg_m3", 0.0),
    ("e305", "corrosion_coating_density_kg_m3", 0.0),
    ("e305", "steel_od_m", 1e155),
)

def range_probes() -> list:
    """Call both functions with each of :data:`PROBES`.

    Returns one dict per probe: function, input, value, ``refused`` (a
    ``ValueError``, the modules' refusal), ``error`` (the name of any other
    exception raised), the weight returned when accepted and whether it is
    finite.
    """
    out = []
    for func, name, value in PROBES:
        rec = {"function": func, "input": name, "value": value, "refused": False,
               "error": None, "weight_n_m": None, "finite": None}
        try:
            if func == "f109":
                kw = dict(_BASE_F109, **{name: value})
                wt = f109.submerged_weight_per_meter(**kw)
            else:
                kw = dict(_BASE_E305, **{name: value})
                wt = e305.weight_build_up(e305.Pipe(**kw), g=G).submerged_weight_n_m
        except ValueError:
            rec["refused"] = True
        except ArithmeticError as exc:  # OverflowError and kin: not a refusal
            rec["error"] = type(exc).__name__
        else:
            rec["weight_n_m"] = wt
            rec["finite"] = math.isfinite(wt)
        out.append(rec)
    return out


def lookup_weight(table: Table, outputs: Optional[Sequence[str]] = None,
                  **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that refuses a non-finite, negative or non-numeric input.

    Accepted input domain: every swept axis must be given, as a finite real
    number (int, float, a NumPy integer or floating scalar, or a plain 0-d
    array of one). Diameter, wall and densities other than the contents must
    be positive; the two layer thicknesses and the contents density may be
    zero. Booleans (bare or wrapped), ``timedelta64`` and ``datetime64`` (bare
    or 0-d arrays), masked values, complex numbers, Decimal, strings and
    arrays with a dimension raise ``ValueError``. An input held
    constant in the table (:data:`FIXED`) may be given only at its held value;
    any other key raises ``ValueError`` from ``lookup``.

    ``equivalent_coating_density_kg_m3`` is not interpolated: it is computed
    from the requested annuli by :func:`equivalent_coating_density`.
    """
    may_be_zero = {"corrosion_coating_m", "concrete_m", "contents_density_kg_m3"}
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
    clean = {}
    for a, raw in point.items():
        if a in table.inputs:
            clean[a] = _number(a, raw, positive=a not in may_be_zero)
        else:
            # Not swept: passed on, so that ``lookup`` refuses a key the table
            # does not hold, or a held input at another value.
            clean[a] = _number(a, raw)
    res = lookup(table, clean, outputs)
    key = "equivalent_coating_density_kg_m3"
    geometry = ("steel_od_m", "wall_m", "concrete_m", "corrosion_coating_m")
    if not res.outside_grid and any(clean[a] not in table.axes[a] for a in geometry):
        res.apply_cell(cell(**clean))
    elif key in res.values:
        res.values[key] = equivalent_coating_density(
            clean["steel_od_m"], clean["corrosion_coating_m"],
            clean["corrosion_coating_density_kg_m3"], clean["concrete_m"],
            clean["concrete_density_kg_m3"])
    return res
