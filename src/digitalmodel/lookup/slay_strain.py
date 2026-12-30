"""Lookup table: S-lay overbend and sagbend strain and its criteria (P14 module 25).

Each cell calls the module code and repeats no formula for the tabulated values.
It runs the chain of :func:`digitalmodel.installation.pipelay.lay_report.checks`
at one lay tension instead of one touchdown distance:

* :class:`digitalmodel.orcaflex.pipelay_analysis.PipelayPipeProperties` for the
  submerged weight of bare steel pipe (the weight the lay report uses);
* :func:`digitalmodel.installation.pipelay.screening.lay_geometry` for the
  natural catenary: sagbend radius ``a = H / w``, top tension ``H + w h``,
  departure angle, and the strains ``D / (2 a)`` and ``D / (2 R)``;
* :func:`digitalmodel.installation.pipelay.ils.criteria.overbend_check`
  (static), :func:`~digitalmodel.installation.pipelay.ils.criteria.sagbend_check`
  and :func:`~digitalmodel.installation.pipelay.ils.criteria.sagbend_strain_limit`
  for the strain criterion per steel grade: overbend strain (bending plus
  tension / EA) against the grade limit, and sagbend equivalent stress against
  87 % of SMYS;
* :func:`digitalmodel.subsea.pipeline.api_rp_1111_installation.slay_bending_check`
  for the API RP 1111 (2009) 4.3.2.2 check: the function the Deckhand tool
  ``slay_strain`` ports;
* :class:`digitalmodel.orcaflex.pipelay_analysis.SLayConfig`, a third S-lay
  strain path, fed the same top tension and departure angle.

Axes: stinger radius ``R`` (m), water depth ``depth`` (m), outside diameter
``OD`` (m) and horizontal lay tension ``H_kN`` at touchdown (kN). Steel grade is
categorical, so each grade is a set of columns of the same cell (suffix
``_X52`` .. ``_X70``). Held fixed (``FIXED``): D/t = 20, bare steel (no
coating), the stinger tip at the surface (suspended height = water depth), and
the API check inputs that have no default (ovality 0.5 %, seamless, strain
amplification 1, bending safety factor 2, overbend above water).

Invariants (see :func:`invariants`), on every cell:

1. no NaN or infinite value in any numeric output;
2. overbend strain = D / (2 R) exactly, in each of the three paths that state
   that form (``lay_geometry``, ``slay_bending_check``, ``SLayConfig``);
3. a smaller stinger radius never lowers the overbend strain (each path) or the
   overbend utilisation (each grade);
4. sagbend strain = D / (2 a) with a = H / w, and it does not depend on depth or R;
   sagbend strain does not rise with lay tension;
5. ``SLayConfig`` gives the same sagbend strain as ``lay_geometry``;
6. top tension = H + w * depth;
7. the overbend utilisation does not fall as tension or depth rises (top
   tension rises), and does not rise with the grade (the limit rises with it);
8. the API utilisation does not rise with the grade, with the tension or with a
   larger stinger radius, and does not fall with depth;
9. each pass flag equals "utilisation at most 1"; the sagbend flag agrees with
   the module's own sagbend strain limit.
"""

from __future__ import annotations

import math
from numbers import Integral
from typing import Mapping, Optional, Sequence

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.installation.pipelay.ils.criteria import (
    GRADE_SMYS_PA,
    OVERBEND_STRAIN_LIMITS,
    SAGBEND_STRESS_FRACTION,
    overbend_check,
    sagbend_check,
    sagbend_strain_limit,
)
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.installation.pipelay.screening import lay_geometry
from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.orcaflex.pipelay_analysis import PipelayPipeProperties, SLayConfig
from digitalmodel.subsea.pipeline.api_rp_1111_installation import slay_bending_check

__all__ = [
    "AXES",
    "FIXED",
    "GRADES",
    "MAX_CELLS",
    "EXACT_REL",
    "FLAGS",
    "slay_cell",
    "sagbend_limits",
    "build_table",
    "invariants",
    "lookup_slay",
]

GRADES = tuple(OVERBEND_STRAIN_LIMITS)  # X52, X60, X65, X70
MAX_CELLS = 300_000
#: Tolerance of the "equals D / (2 R)" checks: a few ulp.
EXACT_REL = 1e-12

FIXED = {
    "D_over_t": 20.0,
    "steel_density_kg_m3": 7850.0,
    "youngs_modulus_pa": 207e9,
    "seawater_density_kg_m3": 1025.0,
    "coating_thickness_m": 0.0,
    "stinger_tip_depth_m": 0.0,
    "ovality": 0.005,
    "manufacturing": "seamless",
    "strain_amplification": 1.0,
    "bending_safety_factor": 2.0,
    "overbend_depth_m": 0.0,
    "analysis": "static",
}

# The modules state no range for these inputs beyond > 0. The axes cover the
# Deckhand tool limits that matter for S-lay pipe (OD 60.3 mm to 1,524 mm, stinger
# radius up to 1,000 m, depth to 3,000 m) and tensions of 5 kN to 10 MN.
# Every pass flag that flips scores the same, and the sweep accepts tied
# midpoints in axis order until the cap, so the axis that matters most for the
# overbend (R) comes first.
AXES = {
    "R": [20.0, 30.0, 40.0, 50.0, 60.0, 75.0, 90.0, 100.0, 120.0, 150.0, 175.0, 200.0, 250.0,
          300.0, 400.0, 500.0, 700.0, 1000.0],
    "depth": [10.0, 20.0, 50.0, 100.0, 200.0, 300.0, 500.0, 750.0, 1000.0, 1500.0, 2000.0,
              3000.0],
    "OD": [0.0603, 0.1143, 0.1683, 0.2191, 0.2731, 0.3239, 0.4064, 0.508, 0.6096, 0.762,
           0.9144, 1.0668, 1.2192, 1.524],
    "H_kN": [5.0, 10.0, 20.0, 30.0, 50.0, 75.0, 100.0, 150.0, 200.0, 300.0, 500.0, 750.0,
             1000.0, 1500.0, 2000.0, 3000.0, 5000.0, 7500.0, 10000.0],
}
_LOG = {a: "log" for a in AXES}
_UNITS = {"H_kN": "kN", "OD": "m", "depth": "m", "R": "m", "w_N_per_m": "N/m",
          "sagbend_radius_m": "m", "top_tension_kN": "kN", "departure_angle_deg": "deg",
          "strains": "-", "utilisations": "-"}


def _dimensions(H_kN: float, OD: float, depth: float) -> tuple[float, float, float]:
    H_kN = validate.positive("H_kN", H_kN)
    OD = validate.positive("OD", OD)
    depth = validate.positive("depth", depth)
    # Section calculations square the diameter and convert tension to newtons.
    validate.positive("OD squared", OD * OD)
    validate.positive("H_kN in newtons", H_kN * 1e3)
    return H_kN, OD, depth


def _pipe(od: float) -> PipelayPipeProperties:
    return PipelayPipeProperties(
        outer_diameter=od, wall_thickness=od / FIXED["D_over_t"],
        steel_density=FIXED["steel_density_kg_m3"], youngs_modulus=FIXED["youngs_modulus_pa"],
        coating_thickness=FIXED["coating_thickness_m"],
        seawater_density=FIXED["seawater_density_kg_m3"])


def slay_cell(R: float, depth: float, OD: float, H_kN: float) -> dict:
    """One cell: stinger radius (m), depth (m), outside diameter (m), horizontal lay tension (kN)."""
    R = validate.positive("R", R)
    H_kN, OD, depth = _dimensions(H_kN, OD, depth)
    t = OD / FIXED["D_over_t"]
    pipe = _pipe(OD)
    w = pipe.submerged_weight_per_m
    h = depth - FIXED["stinger_tip_depth_m"]
    geo = lay_geometry(method="S-Lay", outer_diameter_m=OD, suspended_height_m=h,
                       submerged_weight_n_per_m=w, horizontal_tension_n=H_kN * 1e3,
                       stinger_radius_m=R)
    row = {
        "w_N_per_m": w,
        "sagbend_radius_m": geo.sagbend_radius_m,
        "top_tension_kN": geo.top_tension_n / 1e3,
        "departure_angle_deg": geo.departure_angle_from_horizontal_deg,
        "suspended_length_m": geo.suspended_length_m,
        "sagbend_strain": geo.sagbend_strain,
        "overbend_strain": geo.overbend_strain,
    }
    # Third path: the OrcaFlex pre-processor, at the same top tension and angle.
    cfg = SLayConfig(water_depth=depth, pipe=pipe, stinger_radius=R,
                     departure_angle=geo.departure_angle_from_horizontal_deg,
                     lay_tension=geo.top_tension_n / 1e3)
    row["cfg_overbend_strain"] = cfg.calculate_overbend_stress()["overbend_bending_strain"]
    sag = cfg.calculate_sagbend_stress()
    row["cfg_sagbend_strain"] = sag["sagbend_bending_strain"]
    row["cfg_sagbend_radius_m"] = sag["sagbend_radius_m"]

    for g in GRADES:
        smys = GRADE_SMYS_PA[g]
        sec = PipeSection(OD, t, smys, FIXED["youngs_modulus_pa"])
        ob = overbend_check("Overbend strain", bending_strain=geo.overbend_strain,
                            tension_n=geo.top_tension_n, section=sec, grade=g,
                            analysis=FIXED["analysis"])
        sb = sagbend_check("Sagbend equivalent stress", bending_strain=geo.sagbend_strain,
                           effective_tension_n=H_kN * 1e3, depth_m=depth, section=sec)
        api = slay_bending_check(
            OD, geo.sagbend_radius_m, R, t=t, SMYS=smys / 1e6, sagbend_depth=depth,
            overbend_depth=FIXED["overbend_depth_m"], ovality=FIXED["ovality"],
            manufacturing=FIXED["manufacturing"],
            strain_amplification=FIXED["strain_amplification"],
            bending_safety_factor=FIXED["bending_safety_factor"])
        row[f"ob_strain_{g}"] = ob.demand
        row[f"ob_util_{g}"] = ob.utilisation
        row[f"ob_pass_{g}"] = ob.passes
        row[f"sb_stress_MPa_{g}"] = sb.demand
        row[f"sb_util_{g}"] = sb.utilisation
        row[f"sb_pass_{g}"] = sb.passes
        row[f"api_util_{g}"] = api["utilization"]
        row[f"api_sag_util_{g}"] = api["sagbend_utilization"]
        row[f"api_over_util_{g}"] = api["overbend_utilization"]
        row[f"api_pass_{g}"] = api["pass"]
        if g == GRADES[0]:
            row["api_sagbend_strain"] = api["sagbend_strain"]
            row["api_overbend_strain"] = api["overbend_strain"]
    # Positive finite inputs can still overflow a stress or underflow a strain.
    for name, value in row.items():
        if not math.isfinite(value) or (name.endswith("_strain") and value <= 0):
            raise ValueError(f"unrepresentable S-lay output {name}")
    return row


def sagbend_limits(H_kN: float, OD: float, depth: float) -> dict:
    """Sagbend bending strain at 87 % SMYS per grade (``sagbend_strain_limit``).

    It does not depend on the stinger radius, so :func:`build_table` computes it
    once per (H, OD, depth) and copies it to every R of that line.
    """
    H_kN, OD, depth = _dimensions(H_kN, OD, depth)
    t = OD / FIXED["D_over_t"]
    out = {}
    for g in GRADES:
        sec = PipeSection(OD, t, GRADE_SMYS_PA[g], FIXED["youngs_modulus_pa"])
        out[f"sb_strain_limit_{g}"] = sagbend_strain_limit(
            effective_tension_n=H_kN * 1e3, depth_m=depth, section=sec)
    return out


FLAGS = tuple(f"{k}_pass_{g}" for k in ("ob", "sb", "api") for g in GRADES)


def build_table(grid: Optional[Mapping[str, Sequence[float]]] = None, *, refine: bool = True,
                max_cells: int = MAX_CELLS, max_passes: int = 6) -> Table:
    """Sweep :func:`slay_cell`, then add :func:`sagbend_limits` to every row.

    ``grid`` overrides axis values by name. Midpoints (geometric on every axis)
    go where a pass flag flips between neighbours, up to ``max_cells``.
    """
    if not isinstance(refine, bool):
        raise TypeError("refine must be boolean")
    for name, count, minimum in (("max_cells", max_cells, 1), ("max_passes", max_passes, 0)):
        if isinstance(count, bool) or not isinstance(count, Integral) or count < minimum:
            raise ValueError(f"{name} must be an integer >= {minimum}")
    over = {} if grid is None else grid
    if not isinstance(over, Mapping):
        raise TypeError("grid must map axis names to coordinates")
    for name, nodes in over.items():
        if name not in AXES:
            raise ValueError(f"unknown grid axis {name!r}")
        if isinstance(nodes, (str, bytes, bytearray, memoryview, Mapping)):
            raise ValueError(f"{name} must be a sequence of numeric nodes")
    # sweep converts grid values to floats, so reject booleans before it runs.
    g = {a: [validate.positive(a, x) for x in over.get(a, values)] for a, values in AXES.items()}
    table = sweep(slay_cell, g, {}, flags=FLAGS, refine=refine, axis_scale=_LOG,
                  max_cells=max_cells, max_passes=max_passes)
    limits: dict[tuple, dict] = {}
    for row in table:
        k = (row["H_kN"], row["OD"], row["depth"])
        if k not in limits:
            limits[k] = sagbend_limits(*k)
        row.update(limits[k])
    table.outputs += [f"sb_strain_limit_{gr}" for gr in GRADES]
    table.meta.update({
        "fixed_inputs": dict(FIXED),
        "function": "digitalmodel.lookup.slay_strain.slay_cell (lay_geometry, "
                    "ils.criteria, slay_bending_check, SLayConfig)",
        "units": _UNITS,
        "grades": {gr: {"smys_pa": GRADE_SMYS_PA[gr],
                        "overbend_static_limit": OVERBEND_STRAIN_LIMITS[gr][0]}
                   for gr in GRADES},
        "sagbend_stress_fraction": SAGBEND_STRESS_FRACTION,
    })
    return table


def _same(a: float, b: float, rel: float = EXACT_REL) -> bool:
    return math.isfinite(a) and math.isfinite(b) and math.isclose(a, b, rel_tol=rel)


def _d2r(r: Mapping) -> float:
    return 0.5 * r["OD"] / r["R"]


def invariants() -> list:
    """The declared invariants of the table."""
    inv = [
        NoNaN(),
        RowRule("lay_geometry overbend strain = D / (2 R)",
                lambda r: _same(r["overbend_strain"], _d2r(r)),
                lambda r: f"{r['overbend_strain']!r} vs {_d2r(r)!r}"),
        RowRule("slay_bending_check overbend strain = D / (2 R)",
                lambda r: _same(r["api_overbend_strain"], _d2r(r)),
                lambda r: f"{r['api_overbend_strain']!r} vs {_d2r(r)!r}"),
        RowRule("SLayConfig overbend strain = D / (2 R)",
                lambda r: _same(r["cfg_overbend_strain"], _d2r(r)),
                lambda r: f"{r['cfg_overbend_strain']!r} vs {_d2r(r)!r}"),
        RowRule("sagbend radius = H / w and sagbend strain = D / (2 a)",
                lambda r: _same(r["sagbend_radius_m"], r["H_kN"] * 1e3 / r["w_N_per_m"])
                and _same(r["sagbend_strain"], r["OD"] / (2.0 * r["sagbend_radius_m"]))
                and _same(r["api_sagbend_strain"], r["sagbend_strain"]),
                lambda r: f"{r['sagbend_radius_m']!r} {r['sagbend_strain']!r}"),
        RowRule("SLayConfig sagbend strain = lay_geometry sagbend strain",
                lambda r: _same(r["cfg_sagbend_strain"], r["sagbend_strain"], 1e-9),
                lambda r: f"{r['cfg_sagbend_strain']!r} vs {r['sagbend_strain']!r}"),
        RowRule("top tension = H + w depth",
                lambda r: _same(r["top_tension_kN"] * 1e3,
                                r["H_kN"] * 1e3 + r["w_N_per_m"] * r["depth"], 1e-12),
                lambda r: repr(r["top_tension_kN"])),
    ]
    for col in ("overbend_strain", "api_overbend_strain", "cfg_overbend_strain"):
        inv.append(Monotone(col, "R", "non_increasing", name=f"{col} non-increasing in R"))
    for col in ("sagbend_strain",):
        inv += [Monotone(col, "H_kN", "non_increasing", name=f"{col} non-increasing in H"),
                Monotone(col, "depth", "non_increasing", rel_tol=EXACT_REL,
                         name=f"{col} not rising with depth"),
                Monotone(col, "depth", "non_decreasing", rel_tol=EXACT_REL,
                         name=f"{col} not falling with depth"),
                Monotone(col, "R", "non_increasing", rel_tol=EXACT_REL,
                         name=f"{col} not rising with R"),
                Monotone(col, "R", "non_decreasing", rel_tol=EXACT_REL,
                         name=f"{col} not falling with R")]
    for g in GRADES:
        inv += [
            Monotone(f"ob_util_{g}", "R", "non_increasing", name=f"ob_util_{g} non-increasing in R"),
            Monotone(f"ob_util_{g}", "H_kN", "non_decreasing",
                     name=f"ob_util_{g} non-decreasing in H"),
            Monotone(f"ob_util_{g}", "depth", "non_decreasing",
                     name=f"ob_util_{g} non-decreasing in depth"),
            Monotone(f"api_util_{g}", "R", "non_increasing", name=f"api_util_{g} non-increasing in R"),
            Monotone(f"api_util_{g}", "H_kN", "non_increasing",
                     name=f"api_util_{g} non-increasing in H"),
            Monotone(f"api_util_{g}", "depth", "non_decreasing",
                     name=f"api_util_{g} non-decreasing in depth"),
        ]
    pairs = list(zip(GRADES, GRADES[1:]))
    inv.append(RowRule(
        "overbend utilisation does not rise with grade",
        lambda r: all(r[f"ob_util_{b}"] <= r[f"ob_util_{a}"] for a, b in pairs),
        lambda r: repr([r[f"ob_util_{g}"] for g in GRADES])))
    inv.append(RowRule(
        "API utilisation does not rise with grade",
        lambda r: all(r[f"api_util_{b}"] <= r[f"api_util_{a}"] * (1 + 1e-12) for a, b in pairs),
        lambda r: repr([r[f"api_util_{g}"] for g in GRADES])))

    def flags_ok(r):
        for g in GRADES:
            for k in ("ob", "sb", "api"):
                if r[f"{k}_pass_{g}"] is not within_limit(r[f"{k}_util_{g}"], 1.0):
                    return False
        return True

    inv.append(RowRule("pass flag = utilisation at most 1", flags_ok))

    def limit_ok(r):
        # The flag and the strain limit come from one stress function; they may
        # disagree only within the root-finder tolerance at the limit.
        for g in GRADES:
            lim, eps = r[f"sb_strain_limit_{g}"], r["sagbend_strain"]
            if abs(eps - lim) <= 1e-9 * max(lim, 1e-12) + 1e-12:
                continue
            if bool(r[f"sb_pass_{g}"]) != (eps < lim):
                return False
        return True

    inv.append(RowRule("sagbend flag agrees with sagbend_strain_limit", limit_ok,
                       lambda r: repr([(r[f"sb_pass_{g}"], r[f"sb_strain_limit_{g}"])
                                       for g in GRADES])))
    return inv


def lookup_slay(table: Table, outputs: Optional[Sequence[str]] = None,
                **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that names a missing or non-finite input.

    Each coordinate must be a positive finite real scalar. NumPy numbers are accepted.
    """
    clean = dict(point)
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        clean[a] = validate.positive(a, point[a])
    return lookup(table, clean, outputs)
