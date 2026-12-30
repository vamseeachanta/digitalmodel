"""Lookup tables: berthing energy, PIANC WG33 (2002) deterministic method (P14 module 11).

Each cell calls the module code and repeats no formula:

* :func:`digitalmodel.hydrodynamics.berthing_energy.berthing_energy`, the
  energy E = 0.5 M v^2 Ce Cm Cs Cc, and
  :func:`digitalmodel.tug.fendering.berthing_energy`, the function the Deckhand
  tool ``berthing_energy`` is ported from (it has no Cc input);
* :func:`digitalmodel.hydrodynamics.fender_design.energy_by_method` with
  ``method="pianc2002"``, which derives Ce, Cm, Cs and Cc from the ship and
  berth;
* :func:`digitalmodel.hydrodynamics.fender_design.brolsma_velocity`,
  :func:`~digitalmodel.hydrodynamics.fender_design.berth_configuration_factor`
  and :func:`~digitalmodel.hydrodynamics.fender_design.softness_factor` for
  the factor tables.

Five tables (see ``docs/lookup/berthing/README.md``):

``energy``
    The energy equation over displacement, velocity and the four factors,
    with the Deckhand function's energy beside it.
``pianc2002``
    The PIANC 2002 method from the ship and berth: displacement, velocity,
    block coefficient, first-contact position, berthing angle and keel
    clearance over draught. Ship proportions are fixed (:data:`LBP_OVER_BEAM`,
    :data:`BEAM_OVER_DRAFT`), so every factor is dimensionless in the axes.
``velocity``
    The Brolsma design velocity, conditions a to e, over ship size.
``cc``
    The berth configuration factor over keel clearance and berthing angle, for
    each structure, basis and added-mass method.
``cs``
    The softness factor over fender deflection, for each basis.

Invariants (the owner's two, plus bookkeeping checks): energy rises with the
square of velocity and in proportion to displacement at fixed factors; every
factor stays within its published range; no NaN.
"""

from __future__ import annotations

import itertools
import math
import numbers
from typing import Mapping, Optional, Sequence

import numpy as np

from digitalmodel.common.limits import within_limit
from digitalmodel.hydrodynamics import fender_design as fd
from digitalmodel.hydrodynamics.berthing_energy import SEAWATER_DENSITY_T_M3
from digitalmodel.hydrodynamics.berthing_energy import berthing_energy as _energy
from digitalmodel.lookup.invariants import Invariant, Monotone, NoNaN, RowRule, Violation
from digitalmodel.lookup.table import LookupResult, Table, _bracket, _num, lookup, sweep
from digitalmodel.tug.fendering import berthing_energy as _tug_energy

__all__ = [
    "TABLES",
    "AXES",
    "MAX_CELLS",
    "RATED_ENERGY_KNM",
    "LBP_OVER_BEAM",
    "BEAM_OVER_DRAFT",
    "RANGES",
    "ASSUMED_COLUMNS",
    "CB_ROUNDOFF",
    "STEP_INPUTS",
    "Scaling",
    "CeTowardsPeak",
    "ship_dimensions",
    "energy_cell",
    "pianc_cell",
    "velocity_cell",
    "cc_cell",
    "cs_cell",
    "build_table",
    "build_all",
    "invariants",
    "PROBES",
    "KNOWN_CAUSES",
    "FIXED_BY",
    "range_probes",
    "lookup_energy",
]

TABLES = ("energy", "pianc2002", "velocity", "cc", "cs")

#: Fender rated energy of the ``energy`` table's pass flag (kNm = kJ). Fixed so
#: that the tool can refine where a pass turns to a fail; the energy columns do
#: not depend on it.
RATED_ENERGY_KNM = 1000.0

#: Ship proportions of the ``pianc2002`` table (assumed, typical of the full
#: hull forms in the vendor manuals' ship tables). L/B and B/T set R and K in
#: metres, but Ce depends on them only through B/L, which is fixed.
LBP_OVER_BEAM = 6.5
BEAM_OVER_DRAFT = 2.5

#: Ship type of the ``pianc2002`` table: it sets only the abnormal factor of the
#: design energy (bulk, smallest ships: 1.75).
SHIP_TYPE = "bulk"


def _probe(x: float) -> list:
    """An edge value and the value one part in 1e9 below it."""
    return [x * (1.0 - 1e-9), x]


AXES = {
    # energy table
    "displacement_t": [1_000.0, 2_000.0, 5_000.0, 10_000.0, 20_000.0, 50_000.0, 100_000.0,
                       200_000.0, 500_000.0, 1_000_000.0],
    "velocity_m_s": [0.02, 0.05, 0.08, 0.10, 0.15, 0.20, 0.30, 0.45, 0.60, 0.90],
    "ce": [0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 1.0],
    "cm": [1.1, 1.5, 1.65, 1.8, 2.0],
    "cs": [0.9, 1.0],
    "cc": [0.8, 0.9, 1.0],
    # pianc2002 table (displacement and velocity: two values each, the
    # proportionality checks need no more)
    "p_displacement_t": [10_000.0, 100_000.0],
    "p_velocity_m_s": [0.10, 0.30],
    "cb": [0.40, *_probe(0.45), 0.55, 0.65, 0.72, 0.80, 0.85, 0.90, 0.90 * (1 + 1e-9), 0.95],
    "x_over_lbp": [0.0, 0.05, 0.10, 0.20, 0.25, 1.0 / 3.0, 0.40, 0.50],
    "berthing_angle_deg": [0.0, 2.0, 5.0, 5.0 * (1 + 1e-9), 10.0, 15.0, 20.0],
    "kc_over_d": [0.02, *_probe(0.10), 0.20, 0.30, *_probe(0.50), 0.75, 1.0, 1.5],
    # velocity table: the rows printed in either manual (size is DWT or displacement)
    "size_t": [1_000.0, 2_000.0, 3_000.0, 4_000.0, 5_000.0, 10_000.0, 15_000.0, 20_000.0,
               30_000.0, 40_000.0, 50_000.0, 75_000.0, 100_000.0, 150_000.0, 200_000.0,
               250_000.0, 300_000.0, 400_000.0, 500_000.0],
    # cc table
    "cc_kc_over_d": [0.0, 0.05, *_probe(0.10), *_probe(0.15), 0.30, *_probe(0.50),
                     0.5 * (1 + 1e-9), 0.75, 1.0, 2.0],
    "cc_angle_deg": [0.0, 2.5, 5.0, 5.0 * (1 + 1e-9), 10.0, 20.0, 45.0, 89.0],
    # cs table
    "fender_deflection_m": [0.01, 0.05, 0.10, *_probe(0.15), 0.15 * (1 + 1e-9), 0.30, 0.60,
                            1.0, 2.0, 3.0],
}

MAX_CELLS = {"energy": 60_000, "pianc2002": 60_000, "velocity": 2_000, "cc": 5_000,
             "cs": 500}

CONDITIONS = tuple(fd.BROLSMA_TABLE)  # a to e
STRUCTURES = fd.STRUCTURES  # open, semi_closed, closed
CC_BASES = fd.CC_BASES  # pianc2002, sft-2026
CC_CM_METHODS = ("pianc2002", "ueda")
CS_BASES = fd.CS_BASES  # pianc2002, tfadm-2024

#: Ranges checked on every cell, read in the Trelleborg Fender Application
#: Design Manual MN-FEN-V4.0-EN (2024) pp. 23-27 and the ShibataFenderTeam
#: Design Manual (2026) pp. 18-21 (see the README for which manual supports
#: which value). The Cs step at exactly 0.15 m is Trelleborg's (p. 27); SFT
#: p. 20 prints bounds that both include 0.15 m. The velocity extremes are
#: the module's table: 0.017 m/s (condition a, 500,000 t) is printed by
#: Trelleborg only; SFT prints an asterisk there.
RANGES = {
    "ce": (0.0, 1.0),  # Ce <= 1 by definition (both manuals); 0 excluded
    "ce_practice": (0.3, 1.0),  # typical values (Trelleborg p. 25)
    "cm_pianc": (1.5, 1.8),  # keel-clearance rule (both manuals)
    "cs": (0.9, 1.0),
    "cc_pianc": (0.9, 1.0),
    "cc_sft": (0.8, 1.0),
    "velocity": (0.017, 0.865),  # the module's Brolsma table extremes (0.017: Trelleborg p. 23 only)
}


#: Relative gap between the requested and rebuilt Cb taken as roundoff. The
#: rebuilt Cb differs by about 1e-15 (0.9000000000000008 at 100,000 t); the
#: range-edge probes sit 1e-9 away, so they are not absorbed.
CB_ROUNDOFF = 1e-12

#: Columns whose value is an assumption, not a published value, with the
#: module's own note. Under the PIANC basis with the Ueda Cm, a partly closed
#: berth at 5 deg or less takes 1.0. The module's note says PIANC 2002 4.2.7
#: gives no partly closed value; PIANC 2002 was not read for this table, so
#: that statement is the module's, not checked here. The SFT basis prints
#: 0.9 there (KC/D <= 0.5, SFT p. 20).
ASSUMED_COLUMNS = {"cc_semi_closed_pianc2002_ueda": fd.CC_PARTLY_CLOSED_ASSUMED}

#: Inputs of the step tables (``cc``, ``cs``). Across a step the multilinear
#: value mixes two steps, so :func:`lookup_energy` marks such a cell untrusted.
STEP_INPUTS = frozenset({"cc_kc_over_d", "cc_angle_deg", "fender_deflection_m"})


def _is_bool(x) -> bool:
    return isinstance(x, (bool, np.bool_))


def _f(x, name: str = "input") -> float:
    """Finite float of an axis or fixed value.

    Accepted: a real number (``int``, ``float``, ``fractions.Fraction``) or a
    NumPy integer or float scalar, also wrapped in a 0-d integer, float or
    object array. Refused: a boolean, wrapped or not (``ValueError``); a
    masked array, masked or not, an array of one or more elements, a complex
    number, a NumPy timedelta or datetime (scalar or 0-d array), a string,
    ``None`` and any other type (``TypeError``); NaN, infinity and an integer
    too large for a float (``ValueError``).
    """
    if isinstance(x, np.ma.MaskedArray):
        # .item() drops the mask: np.ma.masked gives 0.0, a masked v gives v.
        raise TypeError(f"{name} must be a number, not a masked array ({x!r})")
    if isinstance(x, np.ndarray):
        if x.ndim != 0:
            raise TypeError(f"{name} must be a single number, not an array of shape {x.shape}")
        if x.dtype.kind == "b":
            raise ValueError(f"{name} must be a number, not a boolean ({x!r})")
        if x.dtype.kind not in "iufO":
            # .item() of a ns or generic timedelta64/datetime64 is a plain int tick count
            raise TypeError(f"{name} must be a real number, got a 0-d {x.dtype} array")
        x = x.item()  # 0-d array (object dtype included) -> its Python value, rechecked below
    if _is_bool(x):
        raise ValueError(f"{name} must be a number, not a boolean ({x!r})")
    if isinstance(x, np.generic):
        if x.dtype.kind not in "iuf":
            raise TypeError(f"{name} must be a real number, got {type(x).__name__} {x!r}")
    elif not isinstance(x, numbers.Real):
        raise TypeError(f"{name} must be a real number, got {type(x).__name__} {x!r}")
    try:
        v = float(x)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got an integer too large for a float") from None
    if not math.isfinite(v):
        raise ValueError(f"{name} must be finite, got {x!r}")
    return v


# ---------------------------------------------------------------------------
# Cells
# ---------------------------------------------------------------------------
def _check_positive_results(**values: float) -> None:
    """Reject overflow and underflow before reporting a value or a verdict."""
    for name, value in values.items():
        if not 0 < value < math.inf:
            raise ValueError(f"{name} must be finite and positive, got {value!r}")


def energy_cell(
    displacement_t: float,
    velocity_m_s: float,
    ce: float,
    cm: float,
    cs: float,
    cc: float,
    *,
    rated_energy_knm: float = RATED_ENERGY_KNM,
) -> dict:
    """One cell of the ``energy`` table.

    ``energy_knm`` is the digitalmodel energy with all four factors;
    ``energy_tug_kj`` is the Deckhand function's energy, which has no Cc (it
    equals ``energy_knm`` at Cc = 1). ``passes`` is ``energy_knm`` within a
    fender of ``rated_energy_knm`` (``common.limits.within_limit``, the
    helper both functions use); ``passes_tool`` is the Deckhand function's
    own verdict, on its energy without Cc.
    """
    m, v = _f(displacement_t, "displacement_t"), _f(velocity_m_s, "velocity_m_s")
    ce, cm, cs, cc = _f(ce, "ce"), _f(cm, "cm"), _f(cs, "cs"), _f(cc, "cc")
    if v <= 0:
        raise ValueError("velocity_m_s must be positive")
    try:
        e = _energy(m, v, ce=ce, cm=cm, cs=cs, cc=cc)
    except OverflowError as exc:
        raise ValueError("velocity_m_s squared exceeds the float range") from exc
    rated = _f(rated_energy_knm, "rated_energy_knm")
    tug = _tug_energy(m, v, rated, mass_coefficient=cm,
                      eccentricity_coefficient=ce, softness_coefficient=cs)
    _check_positive_results(energy_knm=e, energy_tug_kj=tug.berthing_energy_kj,
                            utilisation=e / rated, tug_utilisation=tug.utilisation)
    return {
        "energy_knm": e,
        "log10_energy": math.log10(e),
        "energy_tug_kj": tug.berthing_energy_kj,
        "utilisation": e / rated,
        "passes": bool(within_limit(e, rated)),
        "passes_tool": bool(tug.adequate),
    }


def ship_dimensions(displacement_t: float, cb: float,
                    lbp_over_beam: float = LBP_OVER_BEAM,
                    beam_over_draft: float = BEAM_OVER_DRAFT) -> dict:
    """LBP, beam and draught (m) of a ship of ``displacement_t`` and ``cb``.

    M = rho Cb L B T with B = L / (L/B) and T = B / (B/T). Every input must be
    a finite positive number, and Cb cannot exceed 1.
    """
    m, cb = _f(displacement_t, "displacement_t"), _f(cb, "cb")
    lb, bt = _f(lbp_over_beam, "lbp_over_beam"), _f(beam_over_draft, "beam_over_draft")
    for nm, val in (("displacement_t", m), ("cb", cb), ("lbp_over_beam", lb),
                    ("beam_over_draft", bt)):
        if val <= 0.0:
            raise ValueError(f"{nm} must be positive, got {val!r}")
    if cb > 1:
        raise ValueError("cb cannot exceed 1")
    lbp = (m * lb * lb * bt / (SEAWATER_DENSITY_T_M3 * cb)) ** (1.0 / 3.0)
    beam = lbp / lb
    dims = {"lbp_m": lbp, "beam_m": beam, "draft_m": beam / bt}
    _check_positive_results(**dims)
    return dims


def pianc_cell(
    displacement_t: float,
    velocity_m_s: float,
    cb: float,
    x_over_lbp: float,
    berthing_angle_deg: float,
    kc_over_d: float,
    *,
    structure: str = "open",
    fender_deflection_m: float = 1.0,
) -> dict:
    """One cell of the ``pianc2002`` table: ``energy_by_method(..., "pianc2002")``.

    The contact is ``x_over_lbp`` aft of the forward perpendicular (0 to 0.5:
    the forward half, the end nearer the berth for a positive angle). The
    velocity is the caller's (the Brolsma velocity is the ``velocity`` table).
    The same ship is also run against a solid quay (``energy_closed_knm``).

    ``cb_flagged`` is the Cb advisory judged on the requested ``cb``: the
    ship's Cb, rebuilt as M / (rho L B T), differs from it by roundoff (Cb
    0.90 comes back as 0.9000000000000006 at 10,000 t), and the module's own
    flag (``cb_flag_module``, stored as 1.0 or 0.0 so that a lookup does not
    treat it as a flag) then fires at the inclusive 0.90 edge. A Cb one part
    in 1e9 outside the range is still flagged.
    """
    m, v = _f(displacement_t, "displacement_t"), _f(velocity_m_s, "velocity_m_s")
    cb_req, x, a = _f(cb, "cb"), _f(x_over_lbp, "x_over_lbp"), _f(berthing_angle_deg, "berthing_angle_deg")
    kcd, d = _f(kc_over_d, "kc_over_d"), _f(fender_deflection_m, "fender_deflection_m")
    if not 0 <= x <= 0.5:
        raise ValueError("x_over_lbp must be in [0, 0.5]")
    if a < 0:
        raise ValueError("berthing_angle_deg must be non-negative")
    dims = ship_dimensions(m, cb_req)
    ship = fd.Ship(displacement_t=m, ship_type=SHIP_TYPE, **dims)
    berth_kw = dict(
        water_depth_m=dims["draft_m"] * (1.0 + kcd),
        contact_x_from_bow_m=x * dims["lbp_m"],
        berthing_angle_deg=a,
        fender_deflection_m=d,
    )
    try:
        res = fd.energy_by_method(ship, fd.Berth(structure=structure, **berth_kw), "pianc2002",
                                  velocity_m_s=v, citations="off")
    except OverflowError as exc:
        raise ValueError("PIANC energy calculation exceeds the float range") from exc
    closed = fd.energy_by_method(ship, fd.Berth(structure="closed", **berth_kw), "pianc2002",
                                 velocity_m_s=v, citations="off")
    _check_positive_results(energy_knm=res.normal_energy_knm, design_energy_knm=res.design_energy_knm,
                            energy_closed_knm=closed.normal_energy_knm)
    g = res.geometry
    flags = [x for x in res.flags if not x.startswith("citations not checked")]
    cb_module = any(x.startswith("block coefficient") for x in flags)
    lo, hi = fd.CB_PLAUSIBLE
    # the requested Cb decides when the rebuilt one is the same number to roundoff
    cb_flagged = (not lo <= cb_req <= hi) if _rel_equal(g["cb"], cb_req, CB_ROUNDOFF) else cb_module
    return {
        "energy_knm": res.normal_energy_knm,
        "design_energy_knm": res.design_energy_knm,
        "energy_closed_knm": closed.normal_energy_knm,
        # E / (0.5 M v^2): what to interpolate, then scale by 0.5 M v^2
        "factor_product": res.ce.value * res.cm.value * res.cs.value * res.cc.value,
        "ce": res.ce.value,
        "cm": res.cm.value,
        "cs": res.cs.value,
        "cc": res.cc.value,
        "cc_closed": closed.cc.value,
        "abnormal_factor": res.factor.value,
        "cb_ship": g["cb"],
        "k_m": g["k_m"],
        "r_m": g["r_m"],
        "phi_deg": g["phi_deg"],
        "lbp_m": dims["lbp_m"],
        "beam_m": dims["beam_m"],
        "draft_m": dims["draft_m"],
        # a number, not a bool: on main any bool output is a lookup flag, and
        # this roundoff record must not make Cb 0.85-0.90 lookups untrusted
        "cb_flag_module": 1.0 if cb_module else 0.0,
        "cb_flagged": cb_flagged,
        "velocity_flagged": any(x.startswith("below 0.") for x in flags),
    }


def velocity_cell(size_t: float) -> dict:
    """Brolsma design velocity (m/s) for conditions a to e at ``size_t``."""
    s = _f(size_t, "size_t")
    return {f"v_{c}": fd.brolsma_velocity(s, c) for c in CONDITIONS}


def cc_cell(cc_kc_over_d: float, cc_angle_deg: float) -> dict:
    """Cc for every structure, basis and added-mass method."""
    r, a = _f(cc_kc_over_d, "cc_kc_over_d"), _f(cc_angle_deg, "cc_angle_deg")
    if not 0 <= a < 90:
        raise ValueError("cc_angle_deg must be in [0, 90)")
    out = {}
    for s in STRUCTURES:
        for b in CC_BASES:
            for m in CC_CM_METHODS:
                out[f"cc_{s}_{b}_{m}"] = fd.berth_configuration_factor(s, r, a, m, b)
    return out


def cs_cell(fender_deflection_m: float) -> dict:
    """Cs for each basis."""
    d = _f(fender_deflection_m, "fender_deflection_m")
    return {f"cs_{b}": fd.softness_factor(d, b) for b in CS_BASES}


# ---------------------------------------------------------------------------
# Building
# ---------------------------------------------------------------------------
_GRID_KEYS = {
    "energy": ("displacement_t", "velocity_m_s", "ce", "cm", "cs", "cc"),
    "pianc2002": ("p_displacement_t", "p_velocity_m_s", "cb", "x_over_lbp",
                  "berthing_angle_deg", "kc_over_d"),
    "velocity": ("size_t",),
    "cc": ("cc_kc_over_d", "cc_angle_deg"),
    "cs": ("fender_deflection_m",),
}
# The pianc2002 table names its displacement and velocity axes like the energy table.
_RENAME = {"p_displacement_t": "displacement_t", "p_velocity_m_s": "velocity_m_s"}


def _grid(name: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    if overrides is not None and not isinstance(overrides, Mapping):
        raise TypeError("grid must be a mapping of axes to values")
    over = overrides or {}
    known = {_RENAME.get(k, k) for k in _GRID_KEYS[name]}
    unknown = sorted(set(over) - known)
    if unknown:
        raise ValueError(f"unknown grid axis {unknown} for table {name!r}; axes are {sorted(known)}")
    out = {}
    for key in _GRID_KEYS[name]:
        axis = _RENAME.get(key, key)
        # sweep() casts to float before calling the cell, losing booleans and time units.
        values = over.get(axis, AXES[key])
        if isinstance(values, (bytes, bytearray)) or (isinstance(values, memoryview) and values.itemsize == 1):
            raise TypeError(f"{axis} must be a numeric sequence, not encoded bytes")
        out[axis] = [_f(v, axis) for v in values]
    return out


def build_table(
    name: str,
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: Optional[int] = None,
) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name;
    a name the table does not sweep raises ``ValueError``.

    Refinement inserts midpoints where a flag flips (pass to fail, a module
    advisory flag) or an output bends more than its tolerance: log10 energy
    by 0.25 (``energy``), Ce by 0.02 and Cm by 0.05 (``pianc2002``), velocity
    by 0.005 m/s (``velocity``). The ``cc`` and ``cs`` tables are step
    functions: their axes carry exact edge probes and are not refined.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    if (isinstance(max_cells, (bool, np.timedelta64)) or not isinstance(max_cells, numbers.Integral)
            or max_cells <= 0):
        raise ValueError("max_cells must be a positive integer")
    if not _is_bool(refine):
        raise TypeError("refine must be a boolean")
    g = _grid(name, grid)
    if name == "energy":
        func, flags, tol = energy_cell, ("passes", "passes_tool"), {"log10_energy": 0.25}
        scale = {"displacement_t": "log", "velocity_m_s": "log"}
        fn = "hydrodynamics.berthing_energy.berthing_energy; tug.fendering.berthing_energy"
    elif name == "pianc2002":
        func, flags, tol = pianc_cell, ("cb_flagged", "velocity_flagged"), {"ce": 0.02, "cm": 0.05}
        scale = {"displacement_t": "log", "velocity_m_s": "log"}
        fn = "hydrodynamics.fender_design.energy_by_method('pianc2002')"
    elif name == "velocity":
        func, flags, tol = velocity_cell, (), {f"v_{c}": 0.005 for c in CONDITIONS}
        scale = {"size_t": "log"}
        fn = "hydrodynamics.fender_design.brolsma_velocity"
    elif name == "cc":
        func, flags, tol, scale = cc_cell, (), {}, {}
        fn = "hydrodynamics.fender_design.berth_configuration_factor"
    else:
        func, flags, tol, scale = cs_cell, (), {}, {}
        fn = "hydrodynamics.fender_design.softness_factor"
    use_refine = refine and name not in ("cc", "cs")
    table = sweep(func, g, {}, flags=flags, refine_tol=tol, refine=use_refine,
                  axis_scale=scale, max_cells=max_cells)
    table.meta.update({"table": name, "function": "digitalmodel." + fn})
    if name == "energy":
        table.meta["rated_energy_knm"] = RATED_ENERGY_KNM
    if name == "velocity":
        table.meta["size_basis"] = ("DWT under PIANC 2002 (Trelleborg p. 23) or displacement under "
                                    "BS 6349-4 (ShibataFenderTeam p. 21); the caller chooses")
    if name == "cc":
        table.meta["assumed"] = dict(ASSUMED_COLUMNS)
    if name == "pianc2002":
        table.meta.update({"lbp_over_beam": LBP_OVER_BEAM, "beam_over_draft": BEAM_OVER_DRAFT,
                           "ship_type": SHIP_TYPE, "structure": "open",
                           "fender_deflection_m": 1.0})
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    """All five tables, keyed by name."""
    if grid is not None and not isinstance(grid, Mapping):
        raise TypeError("grid must be a mapping of axes to values")
    if max_cells is not None and not isinstance(max_cells, Mapping):
        raise TypeError("max_cells must be a mapping of tables to limits")
    known = {_RENAME.get(k, k) for keys in _GRID_KEYS.values() for k in keys}
    if unknown := set(grid or {}) - known:
        raise ValueError(f"unknown grid axes: {unknown}")
    if unknown := set(max_cells or {}) - set(TABLES):
        raise ValueError(f"unknown tables in max_cells: {unknown}")
    caps = dict(MAX_CELLS)
    caps.update(max_cells or {})
    out = {}
    for name in TABLES:
        keys = {_RENAME.get(k, k) for k in _GRID_KEYS[name]}
        g = {a: v for a, v in (grid or {}).items() if a in keys}
        out[name] = build_table(name, g, refine=refine, max_cells=caps[name])
    return out


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
class Scaling(Invariant):
    """``output`` scales as ``along ** power`` between neighbours on every grid line.

    For each neighbouring pair (i, j) on a line along ``along``, the check is
    out_j / out_i == (x_j / x_i) ** power within ``rel_tol``.
    """

    def __init__(self, output: str, along: str, power: float, *, rel_tol: float = 1e-12,
                 name: Optional[str] = None) -> None:
        self.output, self.along = output, along
        self.power, self.rel_tol = _f(power, "power"), _f(rel_tol, "rel_tol")
        if self.rel_tol < 0:
            raise ValueError("rel_tol must be non-negative")
        self.name = name or f"{output} proportional to {along}^{self.power:g}"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                a, b = _num(table[i][self.output]), _num(table[j][self.output])
                xa, xb = _num(table[i][self.along]), _num(table[j][self.along])
                n += 1
                if not all(math.isfinite(t) for t in (a, b, xa, xb)) or a == 0 or xa == 0:
                    out.append(Violation(self.name, [table.inputs_of(table[i]), table.inputs_of(table[j])],
                                         "undefined scaling ratio", [a, b]))
                    continue
                want = (xb / xa) ** self.power
                got = b / a
                if abs(got / want - 1.0) > self.rel_tol:
                    out.append(Violation(
                        self.name,
                        [table.inputs_of(table[i]), table.inputs_of(table[j])],
                        f"{self.output} ratio {got:.15g}, expected {want:.15g}",
                        [a, b],
                    ))
        return out, n


class CeTowardsPeak(Invariant):
    """Ce rises as the contact moves toward the point where Ce = 1, and falls past it.

    Ce = 1 where the velocity (normal to the berth) passes through the contact
    and the centre of mass: xg = (B/2) tan(alpha), so at x/LBP = 0.5 -
    (B / 2 LBP) tan(alpha). On each line along ``x_over_lbp`` Ce must not
    fall while both cells are forward of that point, nor rise while both are
    aft of it. (At 0 deg the point is midships; at 20 deg with L/B 6.5 it is
    x/LBP 0.472, so Ce falls between 0.472 and 0.5.)
    """

    name = "Ce rises toward its peak and falls past it (x/LBP)"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines("x_over_lbp"):
            for i, j in zip(line, line[1:]):
                ri, rj = table[i], table[j]
                peak = 0.5 - ri["beam_m"] / (2.0 * ri["lbp_m"]) * math.tan(
                    math.radians(ri["berthing_angle_deg"]))
                xi, xj = ri["x_over_lbp"], rj["x_over_lbp"]
                a, b = _num(ri["ce"]), _num(rj["ce"])
                if xj <= peak:
                    bad = b < a * (1 - 1e-12)
                elif xi >= peak:
                    bad = b > a * (1 + 1e-12)
                else:
                    continue  # the pair straddles the peak
                n += 1
                if bad:
                    out.append(Violation(self.name, [table.inputs_of(ri), table.inputs_of(rj)],
                                         f"ce {a:.6g} -> {b:.6g} (peak at x/LBP {peak:.4f})", [a, b]))
        return out, n


def _within(col: str, lo: float, hi: float, *, lo_open: bool = False):
    """Range rule; edges judged by ``within_limit`` (1e-9 relative), ``lo_open`` excludes ``lo``."""
    def ok(r) -> bool:
        x = _num(r[col])
        if not math.isfinite(x):
            return False
        above = not within_limit(x, lo) if lo_open else within_limit(lo, x)
        return above and within_limit(x, hi)
    lo_txt = f"({lo:g}" if lo_open else f"[{lo:g}"
    return RowRule(f"{col} in {lo_txt}, {hi:g}]", ok, lambda r: f"{col} {r[col]!r}")


def _rel_equal(a: float, b: float, rel: float = 1e-12) -> bool:
    if not (math.isfinite(a) and math.isfinite(b)):
        return False
    return abs(a - b) <= rel * max(abs(a), abs(b), 1e-300)


def _ce_reference(r) -> float:
    """Ce from the manuals' geometry (contact forward of mid-length).

    gamma = 90 - alpha - asin(B / 2R) (ShibataFenderTeam 2026 p. 19), so
    R cos(gamma) = xg sin(alpha) + (B/2) cos(alpha), with xg = LBP/2 - x.
    """
    lbp, beam = r["lbp_m"], r["beam_m"]
    xg = lbp / 2.0 - r["x_over_lbp"] * lbp
    k = (0.19 * r["cb_ship"] + 0.11) * lbp
    rr2 = xg * xg + beam * beam / 4.0
    a = math.radians(r["berthing_angle_deg"])
    rn = xg * math.sin(a) + beam / 2.0 * math.cos(a)
    return (k * k + rn * rn) / (k * k + rr2)


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    if name == "energy":
        return [
            NoNaN(),
            Scaling("energy_knm", "velocity_m_s", 2.0, name="E proportional to v^2"),
            Scaling("energy_knm", "displacement_t", 1.0, name="E proportional to M"),
            Scaling("energy_tug_kj", "velocity_m_s", 2.0, name="E (Deckhand function) proportional to v^2"),
            Scaling("energy_tug_kj", "displacement_t", 1.0, name="E (Deckhand function) proportional to M"),
            *[Scaling("energy_knm", c, 1.0, name=f"E proportional to {c}") for c in ("ce", "cm", "cs", "cc")],
            RowRule("Deckhand function E x Cc = E",
                    lambda r: _rel_equal(r["energy_tug_kj"] * r["cc"], r["energy_knm"]),
                    lambda r: f"{r['energy_tug_kj']!r} x {r['cc']!r} vs {r['energy_knm']!r}"),
            RowRule("Deckhand verdict = verdict at Cc = 1",
                    lambda r: r["cc"] != 1.0 or r["passes_tool"] == r["passes"],
                    lambda r: f"tool {r['passes_tool']!r}, table {r['passes']!r}"),
        ]
    if name == "pianc2002":
        lo, hi = RANGES["cm_pianc"]
        cb_lo, cb_hi = fd.CB_PLAUSIBLE
        return [
            NoNaN(),  # every output, factor_product included
            Scaling("energy_knm", "velocity_m_s", 2.0, name="E proportional to v^2"),
            Scaling("energy_knm", "displacement_t", 1.0, name="E proportional to M"),
            _within("ce", 0.0, 1.0, lo_open=True),
            _within("cm", lo, hi),
            _within("cs", *RANGES["cs"]),
            _within("cc", *RANGES["cc_pianc"]),
            _within("cc_closed", *RANGES["cc_pianc"]),
            Monotone("cm", "kc_over_d", "non_increasing", name="Cm non-increasing in KC/D"),
            CeTowardsPeak(),
            RowRule("Cc = 1.0 with the keel-clearance Cm (open and closed)",
                    lambda r: r["cc"] == 1.0 and r["cc_closed"] == 1.0,
                    lambda r: f"cc {r['cc']!r}, closed {r['cc_closed']!r}"),
            RowRule("E closed quay = E open berth",
                    lambda r: _rel_equal(r["energy_closed_knm"], r["energy_knm"]),
                    lambda r: f"{r['energy_closed_knm']!r} vs {r['energy_knm']!r}"),
            RowRule("0.5 M v^2 x factor_product = normal E",
                    lambda r: _rel_equal(0.5 * r["displacement_t"] * r["velocity_m_s"] ** 2
                                         * _num(r.get("factor_product")), _num(r.get("energy_knm"))),
                    lambda r: f"factor_product {r.get('factor_product')!r}, E {r.get('energy_knm')!r}"),
            RowRule("design E = normal E x abnormal factor",
                    lambda r: _rel_equal(r["design_energy_knm"], r["energy_knm"] * r["abnormal_factor"]),
                    lambda r: f"{r['design_energy_knm']!r} vs {r['energy_knm']!r} x {r['abnormal_factor']!r}"),
            RowRule("ship Cb = axis Cb", lambda r: _rel_equal(r["cb_ship"], r["cb"], 1e-12),
                    lambda r: f"{r['cb_ship']!r} vs {r['cb']!r}"),
            RowRule("Ce matches the manuals' geometry", lambda r: _rel_equal(r["ce"], _ce_reference(r), 1e-9),
                    lambda r: f"{r['ce']!r} vs {_ce_reference(r)!r}"),
            RowRule("Cb flag outside 0.45-0.90 only (requested Cb)",
                    lambda r: r["cb_flagged"] == (not cb_lo <= r["cb"] <= cb_hi),
                    lambda r: f"cb {r['cb']!r}, flagged {r['cb_flagged']!r}"),
            RowRule("module Cb flag differs only by roundoff at a range edge",
                    lambda r: r["cb_flag_module"] == r["cb_flagged"]
                    or (r["cb_flag_module"] == (not cb_lo <= r["cb_ship"] <= cb_hi)
                        and _rel_equal(r["cb_ship"], r["cb"], CB_ROUNDOFF)
                        and any(_rel_equal(r["cb"], e, CB_ROUNDOFF) for e in (cb_lo, cb_hi))),
                    lambda r: f"cb {r['cb']!r}, rebuilt {r['cb_ship']!r}, module {r['cb_flag_module']!r}"),
        ]
    if name == "velocity":
        lo, hi = RANGES["velocity"]
        out = [NoNaN()]
        for c in CONDITIONS:
            out.append(Monotone(f"v_{c}", "size_t", "non_increasing", name=f"v_{c} non-increasing in size"))
            out.append(_within(f"v_{c}", lo, hi))
        for c0, c1 in zip(CONDITIONS, CONDITIONS[1:]):
            out.append(RowRule(f"v_{c0} < v_{c1}", lambda r, c0=c0, c1=c1: r[f"v_{c0}"] < r[f"v_{c1}"],
                               lambda r, c0=c0, c1=c1: f"{r[f'v_{c0}']!r} vs {r[f'v_{c1}']!r}"))
        return out
    if name == "cc":
        out = [NoNaN()]
        for s in STRUCTURES:
            for b in CC_BASES:
                for m in CC_CM_METHODS:
                    col = f"cc_{s}_{b}_{m}"
                    out.append(_within(col, *(RANGES["cc_pianc"] if b == "pianc2002" else RANGES["cc_sft"])))
                    out.append(Monotone(col, "cc_kc_over_d", "non_decreasing",
                                        name=f"{col} non-decreasing in KC/D"))
                    out.append(Monotone(col, "cc_angle_deg", "non_decreasing",
                                        name=f"{col} non-decreasing in angle"))
                    if s == "open" or m == "pianc2002":
                        out.append(RowRule(f"{col} = 1.0", lambda r, col=col: r[col] == 1.0,
                                           lambda r, col=col: f"{r[col]!r}"))
                    else:
                        out.append(RowRule(f"{col} = 1.0 above 5 deg",
                                           lambda r, col=col: r["cc_angle_deg"] <= 5.0 or r[col] == 1.0,
                                           lambda r, col=col: f"{r[col]!r}"))
        return out
    if name == "cs":
        out = [NoNaN()]
        for b in CS_BASES:
            out.append(_within(f"cs_{b}", *RANGES["cs"]))
            out.append(Monotone(f"cs_{b}", "fender_deflection_m", "non_decreasing",
                                name=f"cs_{b} non-decreasing in deflection"))
        out.append(RowRule("cs_pianc2002 = 1.0", lambda r: r["cs_pianc2002"] == 1.0,
                           lambda r: f"{r['cs_pianc2002']!r}"))
        return out
    raise ValueError(f"name must be one of {TABLES}, got {name!r}")


#: Inputs outside the published factor ranges (Ce, Cs and Cc at most 1; Cm at
#: least 1, the ship's own mass) and a boolean, given to both energy functions.
#: Both functions now refuse all ten; a probe that a function accepts again
#: must have its cause listed in :data:`KNOWN_CAUSES`.
PROBES = (
    ("hydrodynamics", "ce", 1.2),
    ("hydrodynamics", "cs", 1.2),
    ("hydrodynamics", "cc", 1.2),
    ("hydrodynamics", "cm", 0.8),
    ("hydrodynamics", "displacement_t", True),
    ("tug", "eccentricity_coefficient", 1.2),
    ("tug", "softness_coefficient", 1.2),
    ("tug", "mass_coefficient", 0.8),
    ("tug", "displacement_t", True),
    ("tug", "approach_speed_m_s", True),
)

#: Issue that recorded why a probe was accepted when this table was first
#: built: #6288 factor ranges, #6289 booleans. Both were found by these probes
#: and have since been fixed on main (#6288 by #6501, #6289 by #6510), so no
#: probe is accepted today; the map is kept as the record of what each gap
#: was. :data:`FIXED_BY` gives the fixing pull request of each issue.
KNOWN_CAUSES = {
    ("hydrodynamics", "ce"): 6288,
    ("hydrodynamics", "cs"): 6288,
    ("hydrodynamics", "cc"): 6288,
    ("hydrodynamics", "cm"): 6288,
    ("tug", "eccentricity_coefficient"): 6288,
    ("tug", "softness_coefficient"): 6288,
    ("tug", "mass_coefficient"): 6288,
    ("tug", "displacement_t"): 6289,
    ("tug", "approach_speed_m_s"): 6289,
}

#: Pull request that fixed each issue of :data:`KNOWN_CAUSES`.
FIXED_BY = {6288: 6501, 6289: 6510}

_PROBE_BASE = {
    "hydrodynamics": {"displacement_t": 10_000.0, "velocity_m_s": 0.2, "ce": 0.5, "cm": 1.5,
                      "cs": 1.0, "cc": 1.0},
    "tug": {"displacement_t": 10_000.0, "approach_speed_m_s": 0.2, "fender_rated_energy_kj": 1000.0,
            "mass_coefficient": 1.5, "eccentricity_coefficient": 0.5, "softness_coefficient": 1.0},
}


def range_probes() -> list:
    """Call both energy functions with each of :data:`PROBES`; record refusals.

    Returns one dict per probe: function, input, value, ``refused`` and the
    energy returned when accepted.
    """
    out = []
    for func, name, value in PROBES:
        kw = dict(_PROBE_BASE[func])
        kw[name] = value
        try:
            if func == "hydrodynamics":
                e = _energy(**kw)
            else:
                e = _tug_energy(**kw).berthing_energy_kj
        except ValueError:
            out.append({"function": func, "input": name, "value": value, "refused": True,
                        "energy_knm": None})
            continue
        out.append({"function": func, "input": name, "value": value, "refused": False,
                    "energy_knm": e})
    return out


def _corner_values(table: Table, point: Mapping[str, float], output: str) -> set:
    """Values of ``output`` at the corners that carry weight at ``point``."""
    choices = []
    for a in table.inputs:
        vals = table.axes[a]
        if len(vals) == 1:
            choices.append([0])
            continue
        i, w, _clamped = _bracket(vals, point[a])
        choices.append([j for j, wj in ((i, 1.0 - w), (i + 1, w)) if wj > 0.0])
    return {_num(table.row_at(list(c)).get(output)) for c in itertools.product(*choices)}


def lookup_energy(table: Table, outputs: Optional[Sequence[str]] = None,
                  **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that refuses a non-finite or non-positive input.

    Every swept input of these tables is a positive quantity except the
    berthing angle and contact position (``pianc2002``) and the keel
    clearance and angle of the ``cc`` table, which may be zero. The
    ``pianc2002`` keel clearance ``kc_over_d`` must be positive (its axis
    starts at 0.02). Each value must be a real number as :func:`_f` accepts
    it: NumPy integer and float scalars, also as 0-d arrays, are accepted;
    booleans (wrapped or not), complex numbers, timedeltas, strings and
    arrays of one or more elements are refused.

    A point key that is not a swept input of the table raises ``ValueError``
    (these tables fix nothing in the point; their fixed inputs are in
    ``table.meta``), so an input the table does not cover, such as
    ``rated_energy_knm`` or ``structure``, is never dropped in silence.

    Between nodes, trusted nonlinear results use the cell function to retain
    the velocity law, hull geometry and log-log velocity curve. Grid limits
    and flag boundaries still apply.

    In the step tables (``cc``, ``cs``) a cell whose weighted corners differ
    in an output straddles a step: the output is listed in ``flag_boundary``
    as ``"step in <output>"`` and the result is not trusted (call
    :func:`cc_cell` or :func:`cs_cell`). Where the corners agree, their
    common value is returned exactly. A non-finite interpolated value (a
    non-finite cell) raises ``ValueError``.
    """
    may_be_zero = {"berthing_angle_deg", "x_over_lbp", "cc_kc_over_d", "cc_angle_deg"}
    extra = [k for k in point if k not in table.inputs and k not in table.fixed]
    if extra:
        raise ValueError(f"inputs {extra} are neither swept nor fixed in this table "
                         f"(swept: {table.inputs}); call the cell function for them")
    clean = {k: point[k] for k in point if k in table.fixed}  # lookup() checks their values
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        raw = point[a]
        v = _f(raw, a)
        if not math.isfinite(v):
            raise ValueError(f"{a} must be finite, got {raw!r}")
        if v < 0 or (v == 0 and a not in may_be_zero):
            raise ValueError(f"{a} must be {'non-negative' if a in may_be_zero else 'positive'}, got {raw!r}")
        clean[a] = v
    if outputs is not None and (isinstance(outputs, (str, bytes)) or not isinstance(outputs, Sequence)):
        raise TypeError("outputs must be a sequence of column names")
    unknown = [c for c in (outputs or ()) if c not in table.outputs]
    if unknown:
        raise KeyError(f"outputs {unknown} are not columns of this table: {table.outputs}")
    res = lookup(table, clean, outputs)
    # On a coarse custom grid both Cb endpoints can be outside the advisory
    # range on opposite sides. Their common flag then misses an interior crossing.
    if "cb_flagged" in res.flags and "cb" in clean:
        lo, hi = fd.CB_PLAUSIBLE
        if res.flags["cb_flagged"] != (not lo <= clean["cb"] <= hi):
            del res.flags["cb_flagged"]
            res.flag_boundary.append("cb_flagged")
    if STEP_INPUTS & set(table.inputs):
        for c in list(res.values):
            vals = _corner_values(table, clean, c)
            if len(vals) > 1:
                res.flag_boundary.append(f"step in {c}")
            else:
                res.values[c] = next(iter(vals))
    bad = [c for c, x in res.values.items() if not math.isfinite(_num(x))]
    if bad:
        raise ValueError(f"lookup of {bad} is not finite: the table has a non-finite cell there; "
                         "run check(table, invariants(name)) or call the cell function directly")
    # Linear interpolation cannot preserve v², the PIANC contact geometry
    # or the Brolsma log-log curve. Keep node values and all trust checks.
    if res.trusted and any(clean[a] not in table.axes[a] for a in table.inputs):
        cell = {"pianc2002": pianc_cell, "velocity": velocity_cell}.get(table.meta.get("table"))
        if table.meta.get("table") == "energy":
            if clean["velocity_m_s"] not in table.axes["velocity_m_s"] or "log10_energy" in res.values:
                cell = energy_cell
        if cell is not None:
            direct = cell(**clean)
            res.values = {c: direct[c] for c in res.values}
    return res
