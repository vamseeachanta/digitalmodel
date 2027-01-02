"""Galvanic anode design (DNV-RP-B401) as lookup tables (P14 module 9).

Each cell calls the module, it does not re-implement it:

* climate and depth band: :func:`b401_tables.climate_from_temperature` and
  :func:`b401_tables.depth_band`;
* bare-steel design current densities (initial, mean, final):
  :func:`b401_tables.design_current_density`;
* coating breakdown factors ``f_ci, f_cm, f_cf``:
  :func:`coating.coating_breakdown_factors` for bare steel and paint
  categories I to III; category IV (2021 edition only) has no
  ``CoatingCategory`` member, so its constants come from
  :func:`b401_tables.coating_breakdown_constants` and the factors from the
  same kernels (``coating_breakdown_linear`` / ``_mean`` / ``_final``);
* current demand, net anode mass and the anode counts by mass, initial and
  final current output: :func:`anode_sizing.design_cp_system`, with the
  utilisation factor taken from Table 10-8 for the anode shape.

Swept axes: surface area (log), design life, water depth and surface water
temperature. Depth and temperature act through bands, so their axes carry
exact boundary probes (the band edge and a value just past it). The coating
categories are columns of every cell (bare, I, II, III, IV), so the ordering
"more coating breakdown never needs less anode" is checked cell by cell.
The anode type is categorical: one table per type, each with one fixed anode.

Editions: bare and categories I to III use the 2010 edition (October 2010,
amended April 2011), whose tables were checked against the published print;
category IV uses assumed 2021 breakdown constants. The public edition
summary does not confirm them (see docs/lookup/b401/README.md).
"""

from __future__ import annotations

import itertools
import math
import warnings
from numbers import Integral
from typing import Mapping, Optional, Sequence

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeSizingInput,
    AnodeType,
    design_cp_system,
)
from digitalmodel.cathodic_protection.b401_tables import (
    DesignPhase,
    PaintCategory,
    climate_from_temperature,
    coating_breakdown_constants,
    depth_band,
    design_current_density,
)
from digitalmodel.cathodic_protection.coating import (
    CoatingCategory,
    coating_breakdown_factors,
)
from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import Table, _bracket, lookup, sweep

__all__ = [
    "ANODES",
    "CATEGORIES",
    "EDITION",
    "EDITION_IV",
    "TABLES",
    "AXES",
    "b401_cell",
    "build_table",
    "build_all",
    "edition_check",
    "invariants",
    "LABELS",
    "lookup_anodes",
]

EDITION = "2010"
EDITION_IV = "2021"
RESISTIVITY_OHM_M = 0.30  # seawater, held fixed (Table 10-7 input)
DENSITY_KG_M3 = kernel.ANODE_DENSITY_ALZNI  # 2750, not tabulated in B401
#: Al-based anode in seawater, Table 10-6 (2005 and 2010 prints); used only by
#: the independent Eq. 2 check column ``mass_eq2_<category>``.
CAPACITY_AH_KG = 2000.0

#: Coating columns of every cell: bare steel, then paint categories I to IV.
CATEGORIES = ("bare", "I", "II", "III", "IV")
_COATING = {
    "bare": CoatingCategory.NONE,
    "I": CoatingCategory.PAINT_I,
    "II": CoatingCategory.PAINT_II,
    "III": CoatingCategory.PAINT_III,
}

#: One fixed anode per table. The stand-off radius is the cylinder of the net
#: mass (``equivalent_radius_from_mass``); the flush plate radius is its half
#: width; the bracelet radius is its outer radius.
ANODES: dict[str, dict] = {
    "stand_off": {
        "anode_type": AnodeType.STAND_OFF,
        "anode_length_m": 2.0,
        "anode_net_mass_kg": 200.0,
        "anode_radius_m": math.sqrt(200.0 / (math.pi * 2.0 * DENSITY_KG_M3)),
    },
    "flush_mount": {
        "anode_type": AnodeType.FLUSH_MOUNT,
        "anode_length_m": 1.0,
        "anode_width_m": 0.2,
        "anode_thickness_m": 0.05,
        "anode_radius_m": 0.1,
        "anode_net_mass_kg": 25.0,
    },
    "bracelet": {
        "anode_type": AnodeType.BRACELET,
        "anode_length_m": 0.5,
        "anode_radius_m": 0.20,
        "bracelet_inner_radius_m": 0.17,
        "anode_net_mass_kg": 45.0,
    },
}
TABLES = tuple(ANODES)

CAP_ROUNDOFF = 1e-12  # a breakdown factor within this of 1 counts as capped
_PROBE = 1e-9  # relative step of a boundary probe


def _probe(x: float) -> list:
    return [x, x * (1.0 - _PROBE)]


def _cap_lives() -> list:
    """Design lives at which ``f_cf`` or ``f_cm`` of a paint category reaches 1."""
    out = set()
    for cat, ed in (("I", EDITION), ("II", EDITION), ("III", EDITION), ("IV", EDITION_IV)):
        for depth in (0.0, 50.0):
            a, b = coating_breakdown_constants(PaintCategory(cat), depth_band(depth), ed)
            t_final = (1.0 - a.value) / b.value
            for t in (t_final, 2.0 * t_final):
                if t <= 100.0:
                    out.add(t)
    return sorted(out)


def _life_axis() -> list:
    base = [1.0, 2.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 40.0, 50.0, 60.0, 75.0, 100.0]
    probes = [p for t in _cap_lives() for p in _probe(t)]
    return sorted(set(base + probes))


# Probe steps stay below the sweep's min_step (1e-9 of the axis span), so the
# sweep never inserts a midpoint between a band edge and its probe.
_DEPTH_EDGE = 5e-7  # m past a band edge (Table 10-1 rows "0-30", ">30-100", ...)
_TEMP_EDGE = 1e-8  # deg C past a climate edge (> 20, 12-20, 7-11/12, < 7)

AXES: dict[str, list] = {
    "area_m2": [10.0, 100.0, 1_000.0, 10_000.0, 100_000.0],
    "design_life_years": _life_axis(),
    "depth_m": [0.0, 30.0, 30.0 + _DEPTH_EDGE, 100.0, 100.0 + _DEPTH_EDGE,
                300.0, 300.0 + _DEPTH_EDGE, 1000.0],
    "temperature_c": [-2.0, 7.0 - _TEMP_EDGE, 7.0, 12.0 - _TEMP_EDGE, 12.0,
                      20.0, 20.0 + _TEMP_EDGE, 30.0],
}


def _coordinate(name: str, value: float) -> float:
    """Check physical inputs before the sweep or interpolation casts them."""
    try:
        if name == "temperature_c":
            temperature = finite(name, value)
            if temperature <= -273.15:
                raise ValueError("temperature_c must be above absolute zero")
            return temperature
        if name == "depth_m":
            return non_negative(name, value)
        return positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _factors(cat: str, life: float, depth: float, edition: str) -> tuple:
    """``(f_ci, f_cm, f_cf)`` for one coating column."""
    if cat == "IV":
        a, b = coating_breakdown_constants(PaintCategory.IV, depth_band(depth), EDITION_IV)
        return (
            kernel.coating_breakdown_linear(a.value, b.value, 0.0),
            kernel.coating_breakdown_mean(a.value, b.value, life),
            kernel.coating_breakdown_final(a.value, b.value, life),
        )
    r = coating_breakdown_factors(_COATING[cat], life, depth, edition=edition)
    return r.initial_factor, r.mean_factor, r.final_factor


def b401_cell(
    area_m2: float,
    design_life_years: float,
    depth_m: float,
    temperature_c: float,
    *,
    anode: str = "stand_off",
    resistivity_ohm_m: float = RESISTIVITY_OHM_M,
    edition: str = EDITION,
) -> dict:
    """One table cell: densities, breakdown factors and ``design_cp_system`` per coating.

    ``edition`` applies to bare steel and categories I to III; category IV
    always uses :data:`EDITION_IV`.
    """
    if not isinstance(anode, str) or anode not in ANODES:
        raise ValueError(f"anode must be one of {TABLES}, got {anode!r}")
    if not isinstance(edition, str):
        raise ValueError("edition must be a B401 edition string")
    area = _coordinate("area_m2", area_m2)
    life = _coordinate("design_life_years", design_life_years)
    depth = _coordinate("depth_m", depth_m)
    temp = _coordinate("temperature_c", temperature_c)
    resistivity_ohm_m = _coordinate("resistivity_ohm_m", resistivity_ohm_m)
    climate = climate_from_temperature(temp)
    band = depth_band(depth)
    dens = {ph: design_current_density(climate, band, ph, edition).value
            for ph in (DesignPhase.INITIAL, DesignPhase.MEAN, DesignPhase.FINAL)}
    i_ci, i_cm, i_cf = dens[DesignPhase.INITIAL], dens[DesignPhase.MEAN], dens[DesignPhase.FINAL]
    row = {
        "climate": climate.value,
        "depth_band": band.value,
        "i_ci_A_m2": i_ci,
        "i_cm_A_m2": i_cm,
        "i_cf_A_m2": i_cf,
    }
    spec = ANODES[anode]
    for cat in CATEGORIES:
        f_ci, f_cm, f_cf = _factors(cat, life, depth, edition)
        params = AnodeSizingInput(
            surface_area_m2=area,
            coating_breakdown_factor=f_cm,
            current_density_mA_m2=i_cm * 1000.0,
            initial_breakdown_factor=f_ci,
            final_breakdown_factor=f_cf,
            initial_current_density_mA_m2=i_ci * 1000.0,
            final_current_density_mA_m2=i_cf * 1000.0,
            design_life_years=life,
            resistivity_ohm_m=resistivity_ohm_m,
            **spec,
        )
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", UserWarning)
            try:
                res = design_cp_system(params, edition=EDITION_IV if cat == "IV" else edition)
            except OverflowError as exc:
                raise ValueError("area_m2, design_life_years or resistivity_ohm_m "
                                 "exceeds the sizing range") from exc
        # All three demands are positive for every coating in these tables.
        if min(res.number_of_anodes_mass, res.number_of_anodes_initial,
               res.number_of_anodes_final) == 0:
            raise ValueError("area_m2 or design_life_years underflows the sizing calculation")
        u = res.utilization_factor
        # The sizing report rounds to 0.0001 A and 0.001 kg. At 50 increments
        # or less, half an increment can cost 1% or more. Keep kernel precision.
        initial = res.initial_current_demand_A
        mean = res.current_demand_A
        final = res.final_current_demand_A
        mass = res.total_anode_mass_kg
        if initial <= 0.005:
            initial = kernel.current_demand(area, i_ci, f_ci)
        if mean <= 0.005:
            mean = kernel.current_demand(area, i_cm, f_cm)
        if final <= 0.005:
            final = kernel.current_demand(area, i_cf, f_cf)
        if mass <= 0.05:
            mass = kernel.anode_mass(kernel.current_demand(area, i_cm, f_cm), life,
                                     params.anode_capacity_Ah_kg, u)
        row.update({
            f"f_ci_{cat}": f_ci,
            f"f_cm_{cat}": f_cm,
            f"f_cf_{cat}": f_cf,
            f"I_ci_{cat}": initial,
            f"I_cm_{cat}": mean,
            f"I_cf_{cat}": final,
            f"mass_{cat}": mass,
            # Eq. 2 from the unrounded demand A i_cm f_cm, for the RowRule check.
            f"mass_eq2_{cat}": area * i_cm * f_cm * life * kernel.HOURS_PER_YEAR
            / (CAPACITY_AH_KG * u),
            f"u_{cat}": u,
            f"n_{cat}": res.number_of_anodes,
            f"n_mass_{cat}": res.number_of_anodes_mass,
            f"n_initial_{cat}": res.number_of_anodes_initial,
            f"n_final_{cat}": res.number_of_anodes_final,
            f"governing_{cat}": res.governing_case,
            f"mass_check_ok_{cat}": res.mass_check_ok,
            f"cf_capped_{cat}": f_cf >= 1.0 - CAP_ROUNDOFF,
            f"cm_capped_{cat}": f_cm >= 1.0 - CAP_ROUNDOFF,
            f"gov_initial_{cat}": res.governing_case == "initial",
            f"gov_final_{cat}": res.governing_case == "final",
        })
    # One anode, the same for every coating column.
    row["R_initial_ohm"] = res.anode_resistance_ohm
    row["R_final_ohm"] = res.final_anode_resistance_ohm
    row["I_anode_initial_A"] = res.anode_current_output_A
    row["I_anode_final_A"] = res.final_anode_current_output_A
    if min(row["R_initial_ohm"], row["R_final_ohm"],
           row["I_anode_initial_A"], row["I_anode_final_A"]) == 0:
        raise ValueError("resistivity_ohm_m gives zero resistance or output at report precision")
    return row


def _flags() -> list:
    out = []
    for cat in CATEGORIES:
        if cat != "bare":
            out += [f"cf_capped_{cat}", f"cm_capped_{cat}"]
        out += [f"gov_initial_{cat}", f"gov_final_{cat}"]
    return out


FLAGS = tuple(_flags())


def build_table(
    anode: str = "stand_off",
    grid: Optional[Mapping[str, Sequence[float]]] = None,
    *,
    refine: bool = True,
    max_cells: int = 100_000,
) -> Table:
    """Sweep one anode type (defaults: the full grid of :data:`AXES`).

    Refinement inserts midpoints where a breakdown cap or the governing case
    flips between neighbours, up to ``max_cells``.
    """
    if not isinstance(anode, str) or anode not in ANODES:
        raise ValueError(f"anode must be one of {TABLES}, got {anode!r}")
    if not isinstance(refine, bool):
        raise ValueError("refine must be boolean")
    if isinstance(max_cells, bool) or not isinstance(max_cells, Integral) or max_cells < 1:
        raise ValueError("max_cells must be a positive integer")
    if grid is None:
        grid = {}
    if not isinstance(grid, Mapping) or set(grid) - AXES.keys():
        raise ValueError(f"grid must map known axes {tuple(AXES)} to values")
    g = {}
    for a, default in AXES.items():
        values = grid.get(a, default)
        if isinstance(values, (str, bytes, Mapping)):
            raise ValueError(f"{a} must contain numeric coordinates")
        try:
            g[a] = [_coordinate(a, v) for v in values]
        except TypeError as exc:
            raise ValueError(f"{a} must contain numeric coordinates") from exc
    table = sweep(
        b401_cell,
        g,
        fixed={"anode": anode},
        flags=FLAGS,
        refine=refine,
        axis_scale={"area_m2": "log"},
        max_cells=max_cells,
    )
    spec = {k: (v.value if hasattr(v, "value") else v) for k, v in ANODES[anode].items()}
    table.meta.update({
        "function": "digitalmodel.cathodic_protection.anode_sizing.design_cp_system",
        "edition": EDITION,
        "edition_category_IV": EDITION_IV,
        "resistivity_ohm_m": RESISTIVITY_OHM_M,
        "anode": spec,
    })
    return table


def build_all(**kw) -> dict:
    """All anode tables, keyed by anode type."""
    return {name: build_table(name, **kw) for name in TABLES}


_EDITION_COLUMNS = ("mass", "n", "n_mass", "n_initial", "n_final", "I_ci", "I_cm", "I_cf")


def edition_check(table: Table, editions: Sequence[str] = ("2005", "2017", "2021")) -> dict:
    """Re-run every cell of ``table`` under other editions; list cells that differ.

    The module states that the bare-steel densities, the categories I to III
    constants, the Al-based capacity, the driving voltage and the utilisation
    factors are the same in every supported edition, so bare and I to III
    must give the same outputs. Category IV is 2021 only and is not compared.
    """
    if not isinstance(editions, Sequence) or isinstance(editions, str) or not editions:
        raise ValueError("editions must be a nonempty sequence of edition strings")
    anode = table.fixed["anode"]
    cols = [f"{k}_{c}" for c in CATEGORIES if c != "IV" for k in _EDITION_COLUMNS]
    diffs: list = []
    for ed in editions:
        for row in table:
            other = b401_cell(**table.inputs_of(row), anode=anode, edition=ed)
            bad = [c for c in cols if other[c] != row[c]]
            if bad:
                diffs.append({"edition": ed, "cell": table.inputs_of(row), "columns": bad})
    return {"editions": list(editions), "cells": len(table), "differences": diffs}


#: Label columns: returned as the label shared by every contributing corner,
#: never interpolated. ``climate`` and ``depth_band`` also mark a cell that
#: spans a band edge as untrusted (the densities change there).
BAND_LABELS = ("climate", "depth_band")
LABELS = BAND_LABELS + tuple(f"governing_{c}" for c in CATEGORIES)


def _contributing(table: Table, point: Mapping[str, float]) -> list:
    """Rows at the corners of the enclosing cell with a nonzero weight."""
    choices = []
    for a in table.inputs:
        vals = table.axes[a]
        if len(vals) == 1:
            choices.append([0])
            continue
        i, w, _ = _bracket(vals, float(point[a]))
        choices.append([j for j, wj in ((i, 1.0 - w), (i + 1, w)) if wj != 0.0])
    return [table.row_at(list(c)) for c in itertools.product(*choices)]


def lookup_anodes(table: Table, outputs: Optional[Sequence[str]] = None, **point):
    """:func:`lookup` with keyword inputs, band checks and label columns.

    * NaN or infinite inputs are refused; an unknown output column raises
      ``KeyError``.
    * Numeric columns are interpolated. Boolean flags and labels (:data:`LABELS`) are
      returned as the label of the contributing corners when they agree and
      ``None`` when they differ.
    * The result is untrusted (``flag_boundary`` lists ``climate`` or
      ``depth_band``) when the contributing corners, or the point itself,
      fall in different climates or depth bands: a value interpolated across
      a band edge mixes two density sets and can be far below the direct
      count. A point on a grid node takes only that node and is trusted.
    * An interpolated count is not a design count, even when trusted and
      rounded up; for the count call :func:`b401_cell`.
    """
    for k in table.inputs:
        if k in point:
            point[k] = _coordinate(k, point[k])
    if outputs is not None and (not isinstance(outputs, Sequence)
                                or isinstance(outputs, str) or not outputs):
        raise ValueError("outputs must be a nonempty sequence of column names")
    known = set(table.outputs) | set(table.flags) | set(LABELS)
    # Text columns are flags of the table (lookup.table, #6527); the labels
    # stay default columns of the result.
    wanted = (list(outputs) if outputs is not None else
              list(table.outputs) + [c for c in LABELS if c in table.flags])
    unknown = [c for c in wanted if c not in known]
    if unknown:
        raise KeyError(f"unknown output columns {unknown}")
    numeric = [c for c in wanted if c in table.outputs and c not in LABELS]
    res = lookup(table, point, numeric)
    for col in wanted:
        if col in table.flags:
            res.values[col] = res.flags.get(col)
    rows = _contributing(table, point)
    own = {
        "climate": climate_from_temperature(float(point["temperature_c"])).value,
        "depth_band": depth_band(float(point["depth_m"])).value,
    }
    for col in LABELS:
        seen = {row[col] for row in rows}
        if col in BAND_LABELS:
            seen.add(own[col])
            if len(seen) > 1 and col not in res.flag_boundary:
                res.flag_boundary.append(col)
        if col in wanted:
            res.values[col] = next(iter(seen)) if len(seen) == 1 else None
    res.values = {c: res.values[c] for c in wanted}
    return res


# ---------------------------------------------------------------------------
# Invariants
# ---------------------------------------------------------------------------
_MASS_ABS = 5e-4  # the module rounds the mass to 3 decimals


def _ordered(row, col: str) -> bool:
    vals = [float(row[f"{col}_{c}"]) for c in CATEGORIES]
    return all(a >= b for a, b in zip(vals, vals[1:]))


def _describe_order(col: str):
    def describe(row) -> str:
        return " >= ".join(f"{c} {row[f'{col}_{c}']:.6g}" for c in CATEGORIES) + " broken"
    return describe


def invariants(with_axes: bool = True) -> list:
    """Declared invariants of every anode table.

    Per cell: no NaN; breakdown factors ordered ``f_ci <= f_cm <= f_cf <= 1``;
    final current demand at least the mean (B401 Tables 10-1/10-2 give
    ``i_cf > i_cm`` in every cell and ``f_cf >= f_cm``); the count meets
    every case and its installed mass covers the requirement; the mass
    equals Eq. 2; more coating breakdown (bare >= I >= II >= III >= IV)
    never needs less mass or fewer anodes. Along the axes: mass and count
    never fall with more area or a longer life, nor with warmer water
    (every B401 density column falls or holds from Arctic to Tropical).
    """
    if not isinstance(with_axes, bool):
        raise ValueError("with_axes must be boolean")
    out: list = [NoNaN([f"{k}_{c}" for c in CATEGORIES for k in ("mass", "n", "I_cm", "I_cf")])]
    for c in CATEGORIES:
        out += [
            RowRule(f"f_ci <= f_cm <= f_cf <= 1 ({c})",
                    lambda r, c=c: r[f"f_ci_{c}"] <= r[f"f_cm_{c}"] <= r[f"f_cf_{c}"] <= 1.0,
                    lambda r, c=c: f"{r[f'f_ci_{c}']}, {r[f'f_cm_{c}']}, {r[f'f_cf_{c}']}"),
            RowRule(f"I_cf >= I_cm ({c})",
                    lambda r, c=c: r[f"I_cf_{c}"] >= r[f"I_cm_{c}"],
                    lambda r, c=c: f"I_cf {r[f'I_cf_{c}']} < I_cm {r[f'I_cm_{c}']}"),
            RowRule(f"count meets every case ({c})",
                    lambda r, c=c: r[f"n_{c}"] >= max(1, r[f"n_mass_{c}"], r[f"n_initial_{c}"],
                                                       r[f"n_final_{c}"])
                    and bool(r[f"mass_check_ok_{c}"]),
                    lambda r, c=c: f"n {r[f'n_{c}']} vs mass/initial/final "
                    f"{r[f'n_mass_{c}']}/{r[f'n_initial_{c}']}/{r[f'n_final_{c}']}"),
            RowRule(f"mass equals Eq. 2 ({c})",
                    lambda r, c=c: abs(r[f"mass_{c}"] - r[f"mass_eq2_{c}"])
                    <= _MASS_ABS + 1e-9 * abs(r[f"mass_eq2_{c}"]),
                    lambda r, c=c: f"mass {r[f'mass_{c}']} vs Eq. 2 {r[f'mass_eq2_{c}']}"),
        ]
    for col in ("f_cm", "f_cf", "mass", "n", "n_initial", "n_final"):
        out.append(RowRule(f"more breakdown never less: {col}", lambda r, col=col: _ordered(r, col),
                           _describe_order(col)))
    if with_axes:
        for c in CATEGORIES:
            for col in (f"mass_{c}", f"n_{c}"):
                out += [
                    Monotone(col, "area_m2", "non_decreasing", name=f"{col} non-decreasing in area"),
                    Monotone(col, "design_life_years", "non_decreasing",
                             name=f"{col} non-decreasing in life"),
                    Monotone(col, "temperature_c", "non_increasing",
                             name=f"{col} non-increasing in temperature"),
                ]
    return out
