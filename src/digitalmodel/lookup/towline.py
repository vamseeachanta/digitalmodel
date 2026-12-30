"""Lookup tables: towline load and required bollard pull (P14 module 23).

Each cell calls the module code and repeats no formula for the tabulated values:

* :func:`digitalmodel.tug.bollard_pull.required_bollard_pull`, called through
  ``digitalmodel.tug.jackup_wet_tow._pull``, the module's transit case: the tow
  speed is added to the head wind and to the head current speed. The wave drift
  is the zero-speed value of DNV-RP-H103 (2011) 7.2.6.4.
* :func:`digitalmodel.marine_operations.towing.bollard_pull.check_bollard_pull`
  (DNV-ST-N001 11.12.2.8) for the same required pull, as a second route.
* :func:`digitalmodel.marine_operations.towing.design_checks.check_towing_gear`
  (DNV-ST-N001 Table 11-18 and 11.13.3.5) and
  :func:`digitalmodel.tug.towline.towline_load` (class towline factors) for the
  towline strength that a tug of a given bollard pull needs.
* :func:`digitalmodel.marine_operations.towing.drift_force.drift_force` for the
  vector wind and current drag on frontal (head flow) or lateral (beam flow)
  areas while under way.

The Deckhand tools ``bollard_pull_required`` and ``towline_load`` port
``required_bollard_pull`` and ``check_towing_gear``.

Tables (see ``docs/lookup/towline/README.md``):

``pull``
    Axes tow speed, wind speed, current speed, Hs, tug efficiency, reflection
    coefficient R, wind frontal area, shape coefficient Cs, submerged frontal
    (bow) area, current drag coefficient Cd and beam. One wind part; its height
    coefficient Ch is fixed (it enters only as the product A Cs Ch).
``speed_unit`` and ``drift_unit``
    Dense tables of the per-unit loads that ``pull`` is linear in: wind load per
    m2 of A Cs Ch and current load per m2 of A Cd against tow, wind and current
    speed; wave drift per metre of beam against Hs and R. ``pull`` reaches its
    cell cap after one refinement pass, so these give the accurate lookup.
``gear``
    Axes tug continuous bollard pull and the module's dynamic factor: the
    DNV-ST-N001 towline and bridle-leg minima (benign and other areas) and the
    three class towline rules.
``gear_check``
    Axes bollard pull and a selected certified capacity (towline MBL and the
    bridle-leg ULC), refined on the pass/fail flags.
``drift_head`` and ``drift_beam``
    Axes tow speed, current speed, wind speed, and the area and drag
    coefficient of each fluid; flows from ahead on frontal areas or from the
    beam on lateral areas.

The towline load is the static tow force (wind + current + wave drift) that
the towline carries; the required bollard pull is that load divided by the tug
efficiency (DNV-RP-H103 2011, 7.2.6.3).
"""

from __future__ import annotations

import math
import types
from numbers import Integral
from typing import Mapping, Optional, Sequence

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import non_negative, positive
from digitalmodel.lookup.invariants import Monotone, NoNaN, RowRule
from digitalmodel.lookup.table import LookupResult, Table, lookup, sweep
from digitalmodel.marine_operations.towing.bollard_pull import check_bollard_pull
from digitalmodel.marine_operations.towing.design_checks import (
    TowEquipment,
    check_towing_gear,
)
from digitalmodel.marine_operations.towing.drift_force import Flow, drift_force
from digitalmodel.tug._inputs import _checked, _finite
from digitalmodel.tug.bollard_pull import WindPart, required_bollard_pull
from digitalmodel.tug.constants import (
    AIR_DENSITY_T_M3,
    GRAVITY_M_S2,
    SEAWATER_DENSITY_T_M3,
)
from digitalmodel.tug.jackup_wet_tow import _pull
from digitalmodel.tug.towline import towline_load

__all__ = [
    "TABLES",
    "AXES",
    "MAX_CELLS",
    "N_PER_TF",
    "pull_cell",
    "speed_unit_cell",
    "drift_unit_cell",
    "gear_cell",
    "gear_check_cell",
    "drift_cell",
    "build_table",
    "build_all",
    "invariants",
    "lookup_towline",
]

TABLES = ("pull", "speed_unit", "drift_unit", "gear", "gear_check", "drift_head", "drift_beam")
MAX_CELLS = {"pull": 480_000, "speed_unit": 120_000, "drift_unit": 20_000, "gear": 20_000,
             "gear_check": 60_000, "drift_head": 40_000, "drift_beam": 40_000}
N_PER_TF = 1000.0 * GRAVITY_M_S2  # N per tonne-force (standard gravity)
REL = 1e-12  # tolerance of the exact (same-formula) invariants
HEIGHT_COEFFICIENT = 1.0  # Ch of the single wind part in ``pull``

# Ranges: the module states none beyond >= 0 (efficiency in (0, 1], R in [0, 1],
# beam > 0). The axes run to the input limits of the Deckhand tool
# ``bollard_pull_required`` (wind 100 m/s, current 10 m/s, Hs 30 m, areas 50,000
# and 20,000 m2, coefficients 5, beam 0.1-500 m). Tow speed has no stated
# limit; 5 m/s (9.7 kn) is assumed. Quantities the result is linear in (areas,
# Cs, Cd, beam) have only their end nodes: multilinear interpolation is exact
# along them.
_BP = sorted({round(10.0 ** (i / 40.0), 9) for i in range(-40, 121)}
             | {20.394324259558, 40.0, 60.0, 70.0, 90.0, 100.0, 101.971621297793})
AXES = {
    # pull
    "tow_speed_m_s": [0.0, 1.0, 2.0, 3.0, 5.0],
    "wind_speed_m_s": [0.0, 10.0, 20.0, 36.0, 51.5, 100.0],
    "current_speed_m_s": [0.0, 0.5, 1.0, 2.0, 4.0, 10.0],
    "hs_m": [0.0, 2.0, 5.0, 10.0, 30.0],
    "tug_efficiency": [0.05, 0.4, 0.8, 1.0],
    "reflection_coefficient": [0.0, 0.67, 1.0],
    "wind_area_m2": [0.0, 50_000.0],
    "shape_coefficient": [0.0, 5.0],
    "bow_area_m2": [0.0, 20_000.0],
    "drag_coefficient": [0.0, 5.0],
    "beam_m": [0.1, 500.0],
    # speed_unit and drift_unit (dense, for accurate lookup)
    "tow_speed_unit": [0.0, 0.25, 0.5, 0.75, 1.0, 1.5, 2.0, 2.5, 3.0, 4.0, 5.0],
    "wind_speed_unit": [0.0, 1.0, 2.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0, 36.0, 40.0, 51.5,
                        60.0, 80.0, 100.0],
    "current_speed_unit": [0.0, 0.1, 0.25, 0.5, 0.75, 1.0, 1.5, 2.0, 2.5, 3.0, 4.0, 5.0, 7.5,
                           10.0],
    "hs_unit": [0.0, 0.5, 1.0, 1.5, 2.0, 2.5, 3.0, 4.0, 5.0, 6.0, 8.0, 10.0, 12.0, 15.0, 20.0,
                25.0, 30.0],
    "reflection_unit": [0.0, 0.1, 0.2, 0.3, 0.45, 0.55, 0.67, 0.8, 0.88, 0.97, 1.0],
    # gear and gear_check (tonnes-force)
    "bp_t": _BP,
    "dynamic_factor": [1.0, 1.25, 1.5, 2.0, 3.0, 5.0],
    "bp_t_check": [0.1, 1.0, 10.0, 40.0, 70.0, 100.0, 300.0, 1000.0],
    "selected_mbl_t": [0.1, 1.0, 10.0, 100.0, 1000.0, 10_000.0],
    # drift tables (SI)
    "tow_speed_drift": [0.0, 0.5, 1.0, 2.0, 3.0, 5.0],
    "current_speed_drift": [0.0, 0.5, 1.0, 2.0, 4.0, 10.0],
    "wind_speed_drift": [0.0, 5.0, 10.0, 25.0, 51.5, 100.0],
    "water_area_m2": [0.0, 20_000.0],
    "water_cd": [0.0, 5.0],
    "air_area_m2": [0.0, 50_000.0],
    "air_cd": [0.0, 5.0],
}
_PULL_AXES = ("tow_speed_m_s", "wind_speed_m_s", "current_speed_m_s", "hs_m", "tug_efficiency",
              "reflection_coefficient", "wind_area_m2", "shape_coefficient", "bow_area_m2",
              "drag_coefficient", "beam_m")
_DRIFT_AXES = ("tow_speed_m_s", "current_speed_m_s", "wind_speed_m_s", "water_area_m2",
               "water_cd", "air_area_m2", "air_cd")
_TABLE_AXES = {
    "pull": _PULL_AXES,
    "speed_unit": ("tow_speed_m_s", "wind_speed_m_s", "current_speed_m_s"),
    "drift_unit": ("hs_m", "reflection_coefficient"),
    "gear": ("bp_t", "dynamic_factor"),
    "gear_check": ("bp_t", "selected_mbl_t"),
    "drift_head": _DRIFT_AXES,
    "drift_beam": _DRIFT_AXES,
}
_AXIS_DEFAULT = {
    ("speed_unit", "tow_speed_m_s"): "tow_speed_unit",
    ("speed_unit", "wind_speed_m_s"): "wind_speed_unit",
    ("speed_unit", "current_speed_m_s"): "current_speed_unit",
    ("drift_unit", "hs_m"): "hs_unit",
    ("drift_unit", "reflection_coefficient"): "reflection_unit",
    ("gear_check", "bp_t"): "bp_t_check",
    ("drift_head", "tow_speed_m_s"): "tow_speed_drift",
    ("drift_head", "current_speed_m_s"): "current_speed_drift",
    ("drift_head", "wind_speed_m_s"): "wind_speed_drift",
    ("drift_beam", "tow_speed_m_s"): "tow_speed_drift",
    ("drift_beam", "current_speed_m_s"): "current_speed_drift",
    ("drift_beam", "wind_speed_m_s"): "wind_speed_drift",
}
_FUNCTIONS = {
    "pull": "digitalmodel.tug.jackup_wet_tow._pull -> tug.bollard_pull.required_bollard_pull; "
            "marine_operations.towing.check_bollard_pull",
    "speed_unit": "digitalmodel.tug.jackup_wet_tow._pull (unit areas and coefficients)",
    "drift_unit": "digitalmodel.tug.bollard_pull.required_bollard_pull (unit beam)",
    "gear": "digitalmodel.marine_operations.towing.check_towing_gear; tug.towline.towline_load",
    "gear_check": "digitalmodel.marine_operations.towing.check_towing_gear",
    "drift_head": "digitalmodel.marine_operations.towing.drift_force (flows from ahead); "
                  "tug.bollard_pull.required_bollard_pull",
    "drift_beam": "digitalmodel.marine_operations.towing.drift_force (flows from the beam)",
}
_PULL_OUT = ("wind_t", "current_t", "wave_drift_t", "towline_load_t", "required_bp_t")


def _tow(wind_area, cs, ch, bow_area, cd, beam, hs, r, wind, current):
    """The duck-typed tow that ``_pull`` reads (head wind and current along x)."""
    flow = types.SimpleNamespace(wind_east_m_s=wind, wind_north_m_s=0.0,
                                 current_east_m_s=current, current_north_m_s=0.0)
    return types.SimpleNamespace(wind_parts=(WindPart(wind_area, cs, ch),),
                                 bow_area_m2=bow_area, drag_coefficient=cd, beam_m=beam,
                                 hs_m=hs, reflection_coefficient=r, flow=flow)


def _input(name, value) -> float:
    """Validate the physical domain before taking magnitudes or converting grid nodes."""
    check = positive if name in ("beam_m", "tug_efficiency", "bp_t", "selected_mbl_t") else non_negative
    x = _checked(check, name, value)
    if name in ("tug_efficiency", "reflection_coefficient") and x > 1:
        raise ValueError(f"{name} must be <= 1")
    if name == "dynamic_factor" and x < 1:
        raise ValueError("dynamic_factor must be >= 1")
    return x


def _floats(**named) -> list:
    return [_input(name, v) for name, v in named.items()]


def _finite_row(row):
    for key, value in row.items():
        if not math.isfinite(value):
            raise ValueError(f"{key} overflows a float")
    return row


def pull_cell(tow_speed_m_s: float, wind_speed_m_s: float, current_speed_m_s: float,
              hs_m: float, tug_efficiency: float, reflection_coefficient: float,
              wind_area_m2: float, shape_coefficient: float, bow_area_m2: float,
              drag_coefficient: float, beam_m: float,
              height_coefficient: float = HEIGHT_COEFFICIENT) -> dict:
    """One cell of ``pull``: speeds in m/s, Hs and beam in m, areas in m2; forces in tf."""
    (vt, vw, vc, hs, eta, r, aw, cs, ab, cd, b, ch) = _floats(
        tow_speed_m_s=tow_speed_m_s, wind_speed_m_s=wind_speed_m_s,
        current_speed_m_s=current_speed_m_s, hs_m=hs_m, tug_efficiency=tug_efficiency,
        reflection_coefficient=reflection_coefficient, wind_area_m2=wind_area_m2,
        shape_coefficient=shape_coefficient, bow_area_m2=bow_area_m2,
        drag_coefficient=drag_coefficient, beam_m=beam_m,
        height_coefficient=height_coefficient)
    res = _pull(_tow(aw, cs, ch, ab, cd, b, hs, r, vw, vc), vt, eta)
    # Per-unit columns from the same module call with unit linear inputs: they
    # depend only on the non-linear axes and drive the refinement.
    unit = _pull(_tow(1.0, 1.0, 1.0, 1.0, 1.0, 1.0, hs, r, vw, vc), vt, 1.0)
    eff = required_bollard_pull(wind_parts=(), wind_speed_m_s=0.0, current_speed_m_s=0.0,
                                bow_area_m2=0.0, drag_coefficient=0.0, beam_m=1.0, hs_m=1.0,
                                reflection_coefficient=1.0, tug_efficiency=eta)
    n001 = check_bollard_pull(continuous_bp_n=1.0, efficiency=eta,
                              required_pull_n=res.tow_force_t * N_PER_TF)
    return {
        "wind_t": res.wind_t,
        "current_t": res.current_t,
        "wave_drift_t": res.wave_drift_t,
        "towline_load_t": res.tow_force_t,
        "required_bp_t": res.required_bp_t,
        "required_bp_n001_t": _finite("required_bp_n001_t", n001.required_bp_n / N_PER_TF),
        "wind_unit_t_m2": unit.wind_t,
        "current_unit_t_m2": unit.current_t,
        "drift_unit_t_m": unit.wave_drift_t,
        "efficiency_factor": _finite("efficiency_factor", eff.required_bp_t / eff.tow_force_t),
    }


def speed_unit_cell(tow_speed_m_s: float, wind_speed_m_s: float,
                    current_speed_m_s: float) -> dict:
    """One cell of ``speed_unit``: wind and current load per unit A Cs Ch and A Cd (tf/m2)."""
    vt, vw, vc = _floats(tow_speed_m_s=tow_speed_m_s, wind_speed_m_s=wind_speed_m_s,
                         current_speed_m_s=current_speed_m_s)
    u = _pull(_tow(1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 0.0, 0.0, vw, vc), vt, 1.0)
    return {"wind_unit_t_m2": u.wind_t, "current_unit_t_m2": u.current_t}


def drift_unit_cell(hs_m: float, reflection_coefficient: float) -> dict:
    """One cell of ``drift_unit``: zero-speed wave drift per metre of beam (tf/m)."""
    hs, r = _floats(hs_m=hs_m, reflection_coefficient=reflection_coefficient)
    u = required_bollard_pull(wind_parts=(), wind_speed_m_s=0.0, current_speed_m_s=0.0,
                              bow_area_m2=0.0, drag_coefficient=0.0, beam_m=1.0, hs_m=hs,
                              reflection_coefficient=r, tug_efficiency=1.0)
    return {"drift_unit_t_m": u.wave_drift_t, "r_hs_m": r * hs}


# Module drift per metre of beam at R Hs = 1 m (tf/m): rho g / 8 / g0 = 0.128125.
_DRIFT_CONSTANT = drift_unit_cell(1.0, 1.0)["drift_unit_t_m"]


def gear_cell(bp_t: float, dynamic_factor: float) -> dict:
    """One cell of ``gear``: continuous bollard pull (tf) and dynamic factor (-)."""
    bp, df = _floats(bp_t=bp_t, dynamic_factor=dynamic_factor)
    big = 1e12  # certified capacities do not enter the required values
    eq = TowEquipment(bp * N_PER_TF, 1.0, big, big)
    other = check_towing_gear(eq)
    benign = check_towing_gear(eq, benign_area=True)
    row = {
        "n001_mbl_other_t": other.required_mbl_n / N_PER_TF,
        "n001_mbl_benign_t": benign.required_mbl_n / N_PER_TF,
        "n001_leg_other_t": other.required_leg_ulc_n / N_PER_TF,
        "n001_leg_benign_t": benign.required_leg_ulc_n / N_PER_TF,
    }
    row["n001_factor_other"] = row["n001_mbl_other_t"] / bp
    for key, col in (("DNV", "dnv2020"), ("DNV-2010", "dnv2010"), ("ABS", "abs2014")):
        res = towline_load(bp, key, dynamic_factor=df)
        row[f"{col}_factor"] = res.safety_factor
        row[f"{col}_mbl_t"] = res.required_mbl_t
        row[f"{col}_design_load_t"] = res.design_load_t
    return _finite_row(row)


def gear_check_cell(bp_t: float, selected_mbl_t: float) -> dict:
    """One cell of ``gear_check``: bollard pull and one certified capacity (both tf).

    The capacity is used for the towline MBL and for the weaker bridle leg ULC.
    """
    bp, mbl = _floats(bp_t=bp_t, selected_mbl_t=selected_mbl_t)
    g = check_towing_gear(TowEquipment(bp * N_PER_TF, 1.0, mbl * N_PER_TF, mbl * N_PER_TF))
    return _finite_row({
        "required_mbl_t": g.required_mbl_n / N_PER_TF,
        "required_leg_ulc_t": g.required_leg_ulc_n / N_PER_TF,
        "utilisation": g.required_mbl_n / (mbl * N_PER_TF),
        "towline_ok": bool(g.towline_ok),
        "bridle_ok": bool(g.bridle_ok),
    })


def drift_cell(tow_speed_m_s: float, current_speed_m_s: float, wind_speed_m_s: float,
               water_area_m2: float, water_cd: float, air_area_m2: float, air_cd: float,
               heading: str = "head") -> dict:
    """One cell of ``drift_head`` / ``drift_beam``: the tow moves along +x at the tow speed.

    ``head``: current and wind flow towards -x (from ahead) on frontal areas.
    ``beam``: current and wind flow towards +y (from the beam) on lateral areas.
    Forces in N; the towline load is the force against the direction of tow.
    """
    vt, vc, vw, aw, cdw, aa, cda = _floats(
        tow_speed_m_s=tow_speed_m_s, current_speed_m_s=current_speed_m_s,
        wind_speed_m_s=wind_speed_m_s, water_area_m2=water_area_m2, water_cd=water_cd,
        air_area_m2=air_area_m2, air_cd=air_cd)
    if isinstance(heading, str) and heading == "head":
        cv, wv = (-vc, 0.0), (-vw, 0.0)
    elif isinstance(heading, str) and heading == "beam":
        cv, wv = (0.0, vc), (0.0, vw)
    else:
        raise ValueError(f"heading must be 'head' or 'beam', got {heading!r}")
    d = drift_force(current=Flow(cv, aw, cdw), wind=Flow(wv, aa, cda),
                    tow_velocity_m_s=(vt, 0.0))
    fx, fy = d.total_n
    row = {
        "towline_load_n": -fx,
        "side_force_n": fy,
        "resultant_n": d.resultant_n,
        "current_x_n": d.current_n[0],
        "wind_x_n": d.wind_n[0],
    }
    # Refinement drivers: the same call with unit areas and coefficients.
    u = drift_force(current=Flow(cv, 1.0, 1.0), wind=Flow(wv, 1.0, 1.0),
                    tow_velocity_m_s=(vt, 0.0))
    row["current_unit_n_m2"] = math.hypot(*u.current_n)
    row["wind_unit_n_m2"] = math.hypot(*u.wind_n)
    if heading == "head":
        # Second route: the tug module with Cs Ch = Cd(air), same relative speeds.
        r = required_bollard_pull(wind_parts=(WindPart(aa, cda, 1.0),),
                                  wind_speed_m_s=vw + vt, current_speed_m_s=vc + vt,
                                  bow_area_m2=aw, drag_coefficient=cdw, beam_m=1.0, hs_m=0.0,
                                  reflection_coefficient=0.0, tug_efficiency=1.0)
        row["tug_module_n"] = r.tow_force_t * N_PER_TF
    return row


def _overrides(values, names, label):
    if values is None:
        return {}
    if not isinstance(values, Mapping):
        raise ValueError(f"{label} must be a mapping")
    for key in values:
        if key not in names:
            raise ValueError(f"unknown {label} key {key!r}")
    return values


def _grid(name: str, overrides: Optional[Mapping[str, Sequence[float]]] = None) -> dict:
    axes = _TABLE_AXES[name]
    over = _overrides(overrides, axes, "grid")
    grid = {}
    for a in axes:
        nodes = over.get(a, AXES[_AXIS_DEFAULT.get((name, a), a)])
        if isinstance(nodes, (str, bytes, bytearray)):
            raise ValueError(f"{a} needs a sequence of numeric nodes")
        try:
            grid[a] = [_input(a, v) for v in nodes]
        except TypeError as exc:
            raise ValueError(f"{a} needs a sequence of numeric nodes") from exc
    return grid


def build_table(name: str, grid: Optional[Mapping[str, Sequence[float]]] = None, *,
                refine: bool = True, max_cells: Optional[int] = None) -> Table:
    """Sweep one of :data:`TABLES`. ``grid`` overrides axis values by name.

    ``pull``: midpoints where a per-unit column (wind or current pressure per m2
    of unit coefficient, drift per m of beam, 1 / efficiency) changes by more
    than its tolerance. ``gear``: where a factor changes by more than 0.005
    (geometric on bollard pull). ``gear_check``: where a pass/fail flag flips
    (geometric). Drift tables: where a per-unit drag changes by more than 2 %
    of its largest value.
    """
    if name not in TABLES:
        raise ValueError(f"name must be one of {TABLES}, got {name!r}")
    if max_cells is None:
        max_cells = MAX_CELLS[name]
    if not isinstance(refine, bool):
        raise ValueError("refine must be a boolean")
    if isinstance(max_cells, bool) or not isinstance(max_cells, Integral) or max_cells < 1:
        raise ValueError("max_cells must be a positive integer")
    max_cells = int(max_cells)
    g = _grid(name, grid)
    units = {}
    extra = {}
    if name == "pull":
        tol = {"wind_unit_t_m2": 0.005, "current_unit_t_m2": 0.05, "drift_unit_t_m": 0.5,
               "efficiency_factor": 0.1}
        table = sweep(pull_cell, g, {}, refine_tol=tol, refine=refine, max_cells=max_cells)
        units = {"speeds": "m/s", "hs_m": "m", "beam_m": "m", "areas": "m2", "forces": "tf"}
        extra = {"height_coefficient": HEIGHT_COEFFICIENT, "refine_tol": tol}
    elif name == "speed_unit":
        tol = {"wind_unit_t_m2": 0.0005, "current_unit_t_m2": 0.005}
        table = sweep(speed_unit_cell, g, {}, refine_tol=tol, refine=refine, max_cells=max_cells)
        units = {"speeds": "m/s", "wind_unit_t_m2": "tf per m2 of A Cs Ch",
                 "current_unit_t_m2": "tf per m2 of A Cd"}
        extra = {"refine_tol": tol}
    elif name == "drift_unit":
        tol = {"drift_unit_t_m": 0.05}
        table = sweep(drift_unit_cell, g, {}, refine_tol=tol, refine=refine, max_cells=max_cells)
        units = {"hs_m": "m", "drift_unit_t_m": "tf per m of beam"}
        extra = {"refine_tol": tol}
    elif name == "gear":
        tol = {"n001_factor_other": 0.005, "dnv2020_factor": 0.005, "dnv2010_factor": 0.005}
        table = sweep(gear_cell, g, {}, refine_tol=tol, refine=refine,
                      axis_scale={"bp_t": "log"}, max_cells=max_cells)
        units = {"bp_t": "tf", "forces": "tf"}
        extra = {"refine_tol": tol}
    elif name == "gear_check":
        table = sweep(gear_check_cell, g, {}, flags=("towline_ok", "bridle_ok"), refine=refine,
                      axis_scale={a: "log" for a in g}, max_cells=max_cells)
        units = {"bp_t": "tf", "selected_mbl_t": "tf"}
    else:
        heading = name.split("_")[1]
        tol = {"current_unit_n_m2": 0.02 * 500 * SEAWATER_DENSITY_T_M3 * 15.0 ** 2,
               "wind_unit_n_m2": 0.02 * 500 * AIR_DENSITY_T_M3 * 105.0 ** 2}
        table = sweep(lambda **kw: drift_cell(**kw, heading=heading), g, {}, refine_tol=tol,
                      refine=refine, max_cells=max_cells)
        units = {"speeds": "m/s", "areas": "m2", "forces": "N"}
        extra = {"heading": heading, "refine_tol": tol,
                 "water_density_kg_m3": 1000 * SEAWATER_DENSITY_T_M3,
                 "air_density_kg_m3": 1000 * AIR_DENSITY_T_M3}
    table.meta.update({"table": name, "function": _FUNCTIONS[name], "units": units, **extra})
    return table


def build_all(refine: bool = True, max_cells: Optional[Mapping[str, int]] = None,
              grid: Optional[Mapping[str, Mapping[str, Sequence[float]]]] = None) -> dict:
    """Every table, keyed by name. ``grid`` maps a table name to its axis overrides."""
    caps = {**MAX_CELLS, **_overrides(max_cells, TABLES, "max_cells")}
    grid = _overrides(grid, TABLES, "grid")
    return {name: build_table(name, grid.get(name), refine=refine, max_cells=caps[name])
            for name in TABLES}


def _close(a: float, b: float, rel: float = REL) -> bool:
    return math.isfinite(a) and math.isfinite(b) and math.isclose(a, b, rel_tol=rel)


def _scaled(r, col, unit, factors) -> bool:
    """``r[col] == r[unit] * prod(factors)`` within REL (the scaling invariants)."""
    return _close(r[col], r[unit] * math.prod(r[f] for f in factors), 1e-11)


def invariants(name: str) -> list:
    """The declared invariants of table ``name``."""
    if name == "pull":
        inv = [NoNaN(list(_PULL_OUT) + ["required_bp_n001_t"])]
        for a in _PULL_AXES:
            if a == "tug_efficiency":
                continue
            inv.append(Monotone("towline_load_t", a, "non_decreasing",
                                name=f"towline load non-decreasing in {a}"))
            inv.append(Monotone("required_bp_t", a, "non_decreasing",
                                name=f"required BP non-decreasing in {a}"))
        inv += [
            Monotone("towline_load_t", "tug_efficiency", "non_increasing", rel_tol=REL,
                     name="towline load independent of efficiency (no rise)"),
            Monotone("towline_load_t", "tug_efficiency", "non_decreasing", rel_tol=REL,
                     name="towline load independent of efficiency (no fall)"),
            Monotone("required_bp_t", "tug_efficiency", "non_increasing",
                     name="required BP non-increasing in tug efficiency"),
            RowRule("required BP >= towline load / efficiency",
                    lambda r: r["required_bp_t"] >= r["towline_load_t"] / r["tug_efficiency"]
                    * (1 - REL),
                    lambda r: f"{r['required_bp_t']!r} < {r['towline_load_t']!r} / "
                              f"{r['tug_efficiency']!r}"),
            RowRule("required BP >= towline load",
                    lambda r: r["required_bp_t"] >= r["towline_load_t"] * (1 - REL),
                    lambda r: f"{r['required_bp_t']!r} {r['towline_load_t']!r}"),
            RowRule("DNV-ST-N001 route gives the same required BP",
                    lambda r: _close(r["required_bp_n001_t"], r["required_bp_t"]),
                    lambda r: f"{r['required_bp_n001_t']!r} {r['required_bp_t']!r}"),
            RowRule("towline load = wind + current + wave drift",
                    lambda r: _close(r["towline_load_t"],
                                     r["wind_t"] + r["current_t"] + r["wave_drift_t"]),
                    lambda r: repr(r["towline_load_t"])),
            RowRule("components non-negative",
                    lambda r: min(r["wind_t"], r["current_t"], r["wave_drift_t"]) >= 0),
            RowRule("wind = unit wind x A Cs Ch",
                    lambda r: _close(r["wind_t"], r["wind_unit_t_m2"] * r["wind_area_m2"]
                                     * r["shape_coefficient"] * HEIGHT_COEFFICIENT, 1e-11),
                    lambda r: f"{r['wind_t']!r} {r['wind_unit_t_m2']!r}"),
            RowRule("current = unit current x A Cd",
                    lambda r: _scaled(r, "current_t", "current_unit_t_m2",
                                      ("bow_area_m2", "drag_coefficient")),
                    lambda r: f"{r['current_t']!r} {r['current_unit_t_m2']!r}"),
            RowRule("wave drift = unit drift x B",
                    lambda r: _scaled(r, "wave_drift_t", "drift_unit_t_m", ("beam_m",)),
                    lambda r: f"{r['wave_drift_t']!r} {r['drift_unit_t_m']!r}"),
            RowRule("efficiency factor = 1 / efficiency",
                    lambda r: _close(r["efficiency_factor"] * r["tug_efficiency"], 1.0),
                    lambda r: repr(r["efficiency_factor"])),
            RowRule("no wind, no current, no waves gives no load",
                    lambda r: r["towline_load_t"] == 0.0 or not (
                        r["tow_speed_m_s"] == 0 and r["wind_speed_m_s"] == 0
                        and r["current_speed_m_s"] == 0
                        and (r["hs_m"] == 0 or r["reflection_coefficient"] == 0)),
                    lambda r: repr(r["towline_load_t"])),
        ]
        return inv
    if name == "speed_unit":
        inv = [NoNaN(["wind_unit_t_m2", "current_unit_t_m2"])]
        for a in _TABLE_AXES[name]:
            for c in ("wind_unit_t_m2", "current_unit_t_m2"):
                inv.append(Monotone(c, a, "non_decreasing", name=f"{c} non-decreasing in {a}"))
        inv += [
            Monotone("wind_unit_t_m2", "current_speed_m_s", "non_increasing", rel_tol=REL,
                     name="wind independent of current"),
            Monotone("current_unit_t_m2", "wind_speed_m_s", "non_increasing", rel_tol=REL,
                     name="current independent of wind"),
            RowRule("still air and water at rest give no load",
                    lambda r: r["tow_speed_m_s"] != 0
                    or ((r["wind_unit_t_m2"] == 0) == (r["wind_speed_m_s"] == 0)
                        and (r["current_unit_t_m2"] == 0) == (r["current_speed_m_s"] == 0)),
                    lambda r: f"{r['wind_unit_t_m2']!r} {r['current_unit_t_m2']!r}"),
        ]
        return inv
    if name == "drift_unit":
        return [
            NoNaN(["drift_unit_t_m"]),
            Monotone("drift_unit_t_m", "hs_m", "non_decreasing", name="drift non-decreasing in Hs"),
            Monotone("drift_unit_t_m", "reflection_coefficient", "non_decreasing",
                     name="drift non-decreasing in R"),
            RowRule("drift depends on R Hs only (drift / (R Hs)^2 is one constant)",
                    lambda r: _close(r["drift_unit_t_m"], _DRIFT_CONSTANT * r["r_hs_m"] ** 2),
                    lambda r: repr(r["drift_unit_t_m"])),
        ]
    if name == "gear":
        cols = ["n001_mbl_other_t", "n001_mbl_benign_t", "n001_leg_other_t",
                "n001_leg_benign_t", "dnv2020_mbl_t", "dnv2010_mbl_t", "abs2014_mbl_t"]
        inv = [NoNaN(cols)]
        for c in cols:
            inv.append(Monotone(c, "bp_t", "non_decreasing", name=f"{c} non-decreasing in BP"))
        for c in ("dnv2020_mbl_t", "dnv2010_mbl_t", "abs2014_mbl_t"):
            inv.append(Monotone(c, "dynamic_factor", "non_decreasing",
                                name=f"{c} non-decreasing in dynamic factor"))
        for c in ("n001_factor_other", "dnv2020_factor", "dnv2010_factor"):
            inv.append(Monotone(c, "bp_t", "non_increasing", name=f"{c} non-increasing in BP"))
        inv += [
            RowRule("N001 factor in [2, 3] (other areas)",
                    lambda r: 2.0 - REL <= r["n001_factor_other"] <= 3.0 + REL,
                    lambda r: repr(r["n001_factor_other"])),
            RowRule("benign MBL = 2 BP <= other MBL",
                    lambda r: _close(r["n001_mbl_benign_t"], 2.0 * r["bp_t"])
                    and r["n001_mbl_benign_t"] <= r["n001_mbl_other_t"] * (1 + REL),
                    lambda r: f"{r['n001_mbl_benign_t']!r} {r['n001_mbl_other_t']!r}"),
            RowRule("leg ULC = MBL + min(25 % MBL, 40 t)",
                    lambda r: all(_close(r[f"n001_leg_{k}_t"], r[f"n001_mbl_{k}_t"]
                                         + min(0.25 * r[f"n001_mbl_{k}_t"], 40.0))
                                  for k in ("other", "benign")),
                    lambda r: f"{r['n001_leg_other_t']!r} {r['n001_mbl_other_t']!r}"),
            RowRule("class MBL >= 2 x design load",
                    lambda r: all(r[f"{c}_mbl_t"] >= 2.0 * r[f"{c}_design_load_t"] * (1 - REL)
                                  for c in ("dnv2020", "dnv2010", "abs2014")),
                    lambda r: f"{r['dnv2020_mbl_t']!r} {r['dnv2010_mbl_t']!r}"),
            RowRule("class design load = BP x dynamic factor",
                    lambda r: all(_close(r[f"{c}_design_load_t"], r["bp_t"] * r["dynamic_factor"])
                                  for c in ("dnv2020", "dnv2010", "abs2014")),
                    lambda r: repr(r["dnv2020_design_load_t"])),
        ]
        return inv
    if name == "gear_check":
        return [
            NoNaN(["required_mbl_t", "required_leg_ulc_t", "utilisation"]),
            Monotone("towline_ok", "selected_mbl_t", "non_decreasing",
                     name="a stronger line never turns a pass into a fail"),
            Monotone("bridle_ok", "selected_mbl_t", "non_decreasing",
                     name="a stronger leg never turns a pass into a fail"),
            Monotone("towline_ok", "bp_t", "non_increasing",
                     name="a stronger tug never turns a fail into a pass"),
            Monotone("required_mbl_t", "bp_t", "non_decreasing",
                     name="required MBL non-decreasing in BP"),
            RowRule("towline_ok = utilisation <= 1",
                    lambda r: r["towline_ok"] == within_limit(r["utilisation"], 1.0),
                    lambda r: f"{r['towline_ok']!r} {r['utilisation']!r}"),
            RowRule("bridle_ok implies towline_ok",
                    lambda r: not r["bridle_ok"] or r["towline_ok"],
                    lambda r: f"{r['bridle_ok']!r} {r['towline_ok']!r}"),
        ]
    if name in ("drift_head", "drift_beam"):
        inv = [NoNaN(["towline_load_n", "side_force_n", "resultant_n"])]
        for a in _DRIFT_AXES:
            inv.append(Monotone("towline_load_n", a, "non_decreasing",
                                name=f"towline load non-decreasing in {a}"))
            inv.append(Monotone("resultant_n", a, "non_decreasing",
                                name=f"resultant non-decreasing in {a}"))
        inv.append(RowRule("towline load >= 0", lambda r: r["towline_load_n"] >= 0,
                           lambda r: repr(r["towline_load_n"])))
        if name == "drift_head":
            inv += [
                RowRule("head flow gives no side force", lambda r: r["side_force_n"] == 0.0,
                        lambda r: repr(r["side_force_n"])),
                RowRule("drift_force = required_bollard_pull (head flow, no waves)",
                        lambda r: _close(r["towline_load_n"], r["tug_module_n"], 1e-12)
                        or (r["towline_load_n"] == 0.0 and r["tug_module_n"] == 0.0),
                        lambda r: f"{r['towline_load_n']!r} {r['tug_module_n']!r}"),
            ]
        else:
            inv.append(RowRule("beam flow without tow speed loads no towline",
                               lambda r: r["tow_speed_m_s"] != 0 or r["towline_load_n"] == 0.0,
                               lambda r: repr(r["towline_load_n"])))
        return inv
    raise ValueError(f"name must be one of {TABLES}, got {name!r}")


# ---------------------------------------------------------------------------
# Unusual-input probes of the module functions (not table cells)
# ---------------------------------------------------------------------------
# Issues the probes found on this work's base; main fixed both (#6555, #6556), so on
# current main no probe maps to them.
KNOWN_CAUSES = {
    "boolean read as a number": 6399,
    "overflow: OverflowError or infinite pull": 6400,
}
_EXAMPLE = dict(wind_speed_m_s=18.0, current_speed_m_s=1.3, bow_area_m2=60.0,
                drag_coefficient=0.8, beam_m=24.0, hs_m=2.4, reflection_coefficient=0.67,
                tug_efficiency=0.8)


def _rbp(parts=((72.0, 1.0, 1.0), (36.0, 1.5, 1.1)), **over):
    args = dict(_EXAMPLE)
    args.update(over)
    return required_bollard_pull(wind_parts=[WindPart(*p) for p in parts], **args)


def _probes():
    """(label, call, expected, known cause) with expected 'refuse' or 'accept'."""
    import numpy as np

    b, o = "boolean read as a number", "overflow: OverflowError or infinite pull"
    out = []
    for name in ("wind_speed_m_s", "current_speed_m_s", "bow_area_m2", "drag_coefficient",
                 "beam_m", "hs_m", "reflection_coefficient", "tug_efficiency"):
        for bad in (math.nan, math.inf, -1.0):
            out.append((f"required_bollard_pull {name}={bad!r}",
                        lambda n=name, v=bad: _rbp(**{n: v}), "refuse", None))
        out.append((f"required_bollard_pull {name}=numpy.int64(1)",
                    lambda n=name: _rbp(**{n: np.int64(1)}), "accept", None))
    for name in ("tug_efficiency", "reflection_coefficient", "hs_m"):
        out.append((f"required_bollard_pull {name}=True",
                    lambda n=name: _rbp(**{n: True}), "refuse", b))
    out += [
        ("required_bollard_pull tug_efficiency=numpy.bool_(True)",
         lambda: _rbp(tug_efficiency=np.bool_(True)), "refuse", b),
        ("required_bollard_pull WindPart(True, True, True)",
         lambda: _rbp(parts=((True, True, True),)), "refuse", b),
        ("required_bollard_pull tug_efficiency=0", lambda: _rbp(tug_efficiency=0.0), "refuse",
         None),
        ("required_bollard_pull tug_efficiency=1 + 1e-12",
         lambda: _rbp(tug_efficiency=1.0 + 1e-12), "refuse", None),
        ("required_bollard_pull reflection_coefficient=1 + 1e-12",
         lambda: _rbp(reflection_coefficient=1.0 + 1e-12), "refuse", None),
        ("required_bollard_pull beam_m=0", lambda: _rbp(beam_m=0.0), "refuse", None),
        ("required_bollard_pull WindPart NaN Cs", lambda: _rbp(parts=((10.0, math.nan, 1.0),)),
         "refuse", None),
        ("required_bollard_pull no wind parts", lambda: _rbp(parts=()), "accept", None),
        ("required_bollard_pull gravity_m_s2=nan", lambda: _rbp(gravity_m_s2=math.nan),
         "refuse", None),
        ("required_bollard_pull wind_speed_m_s=1e200", lambda: _rbp(wind_speed_m_s=1e200),
         "refuse", o),
        ("required_bollard_pull hs_m=1e200", lambda: _rbp(hs_m=1e200), "refuse", o),
        ("required_bollard_pull wind_speed_m_s=numpy.float64(1e200)",
         lambda: _rbp(wind_speed_m_s=np.float64(1e200)), "refuse", o),
        ("required_bollard_pull beam_m=1e308, hs_m=30", lambda: _rbp(beam_m=1e308, hs_m=30.0),
         "refuse", o),
        ("required_bollard_pull WindPart(1e308, 5, 5)", lambda: _rbp(parts=((1e308, 5.0, 5.0),)),
         "refuse", o),
        ("towline_load bollard_pull_t=True", lambda: towline_load(True), "refuse", b),
        ("towline_load bollard_pull_t=nan", lambda: towline_load(math.nan), "refuse", None),
        ("towline_load bollard_pull_t=numpy.int64(60)", lambda: towline_load(np.int64(60)),
         "accept", None),
        ("towline_load society='LR'", lambda: towline_load(60.0, "LR"), "refuse", None),
        ("towline_load dynamic_factor=0.99", lambda: towline_load(60.0, dynamic_factor=0.99),
         "refuse", None),
        ("check_bollard_pull efficiency=True",
         lambda: check_bollard_pull(continuous_bp_n=1e6, efficiency=True, required_pull_n=1e5),
         "refuse", b),
        ("check_bollard_pull efficiency=nan",
         lambda: check_bollard_pull(continuous_bp_n=1e6, efficiency=math.nan,
                                    required_pull_n=1e5), "refuse", None),
        ("check_towing_gear continuous_bp_n=True",
         lambda: check_towing_gear(TowEquipment(True, 1.0, 1e9, 1e9)), "refuse", b),
        ("check_towing_gear continuous_bp_n=nan",
         lambda: check_towing_gear(TowEquipment(math.nan, 1.0, 1e9, 1e9)), "refuse", None),
        ("check_towing_gear short_line_rtbl_n=inf",
         lambda: check_towing_gear(TowEquipment(1e6, 1.0, 1e9, 1e9), short_line_rtbl_n=math.inf),
         "refuse", None),
        ("check_towing_gear benign_area=1",
         lambda: check_towing_gear(TowEquipment(1e6, 1.0, 1e9, 1e9), benign_area=1), "refuse",
         None),
        ("drift_force Flow area_m2=True", lambda: Flow((-1.0, 0.0), True, 1.0), "refuse", b),
        ("drift_force Flow area_m2=nan", lambda: Flow((-1.0, 0.0), math.nan, 1.0), "refuse",
         None),
        ("drift_force tow velocity nan",
         lambda: drift_force(current=Flow((-1.0, 0.0), 1.0, 1.0), wind=Flow((0.0, 0.0), 0, 0),
                             tow_velocity_m_s=(math.nan, 0.0)), "refuse", None),
    ]
    return out


def _finite_result(res) -> bool:
    vals = [v for v in vars(res).values() if isinstance(v, (int, float))
            and not isinstance(v, bool)]
    return all(math.isfinite(float(v)) for v in vals)


def run_probes() -> list:
    """Run every probe; ``as_expected`` False must have a ``known_cause`` (an issue)."""
    rows = []
    for label, call, expected, cause in _probes():
        try:
            res = call()
            outcome = "accepted" if _finite_result(res) else "accepted, non-finite result"
        except ValueError as exc:
            outcome = f"refused: ValueError: {exc}"
        except Exception as exc:  # noqa: BLE001 - the probe records any other exception
            outcome = f"raised {type(exc).__name__}: {exc}"
        ok = outcome.startswith("refused") if expected == "refuse" else outcome == "accepted"
        rows.append({"probe": label, "expected": expected, "outcome": outcome,
                     "as_expected": ok,
                     "known_cause": None if ok else cause,
                     "issue": None if ok or cause is None else KNOWN_CAUSES[cause]})
    return rows


def lookup_towline(table: Table, outputs: Optional[Sequence[str]] = None,
                   **point: float) -> LookupResult:
    """:func:`digitalmodel.lookup.lookup` that names a missing or non-finite input.

    NumPy integers, floats and 0-d arrays are accepted; the point is converted
    to plain floats. Python and NumPy booleans, None, text and NaN or infinity
    and values outside the physical domain raise a ``ValueError`` naming the
    input. Valid off-grid points are flagged.
    Between nodes, evaluate gear requirements at the actual pull and capacity
    and take the beam resultant from the interpolated force components.
    Read verdicts from the result flags. They cannot be interpolated.
    """
    if outputs is not None and (
        isinstance(outputs, str) or not isinstance(outputs, Sequence)
        or any(not isinstance(c, str) or c not in table.outputs for c in outputs)
    ):
        raise ValueError(f"outputs must name numeric columns {table.outputs}. Read flags separately.")
    clean = dict(point)
    for a in table.inputs:
        if a not in point:
            raise KeyError(f"point lacks swept input {a!r}; the table needs {table.inputs}")
        clean[a] = _input(a, point[a])
    name = table.meta.get("table")
    requested = outputs or table.outputs
    beam_resultant = name == "drift_beam" and "resultant_n" in requested
    columns = [*requested, "towline_load_n", "side_force_n"] if beam_resultant else outputs
    result = lookup(table, clean, columns)
    if beam_resultant:
        values = result.values
        values["resultant_n"] = math.hypot(values["towline_load_n"], values["side_force_n"])
        result.values = {key: values[key] for key in requested}
    elif name in ("gear", "gear_check") and not result.outside_grid:
        # The factor times pull is piecewise quadratic. Interpolating the
        # product can undersize the line, and utilisation varies as 1/capacity.
        if any(clean[a] not in table.axes[a] for a in table.inputs):
            cell = gear_cell if name == "gear" else gear_check_cell
            exact = cell(**clean)
            result.values = {key: exact[key] for key in result.values}
    return result
