# ABOUTME: Solver-neutral on-bottom stability case specs from parameter ranges (#7297).
# ABOUTME: Expands pipe x coating x soil x peak loads (x regional sea states); checks by DNV-RP-F109 (2010) Sec. 3.6.
"""On-bottom stability case generator, DNV-RP-F109 (October 2010).

``safety_factor_from_catalogue`` reads the cited safety class factors
gamma_SC of ``data/on_bottom_stability`` (Sec. 3.6.3, Tables 3-5 to 3-8,
safety classes low, normal and high, with each table's design condition). ``seabed_roughness_from_catalogue`` reads the seabed
roughness z0 of ``data/seabed_roughness`` (Sec. 3.4.2, Table 3-1).
``friction_coefficient_from_catalogue`` reads the soil friction coefficient
of ``data/f109_soil_friction`` (Sec. 3.4.6, concrete-coated pipe on sand, clay
and rock).
``peak_load_coefficients_from_catalogue`` reads C_Y* and C_Z* of
``data/f109_peak_load_coefficients`` (Sec. 3.6, Tables 3-9 and 3-10) for one
K* and M*. ``catalogue_pipe_sections`` gives pipe sections from the ASME
B36.10M NPS and schedule catalogue of ``materials.line_pipe``, each with its
source, which the case geometry carries as ``pipe_source``.
``expand_cases`` turns pipe sections and parameter
ranges into solver-neutral case specs (geometry, material, environment,
soil, load case, criteria). ``to_modular_spec`` writes one case as a modular-generator spec (a pipe
resting on a flat seabed, with the case soil friction). ``evaluate_case`` checks one spec with the
existing engine: submerged weight by
:func:`~digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.submerged_weight_per_meter`
and the absolute-stability weight margin, Sec. 3.6.2 Eqs. (3.38)-(3.39) (locator assumed), by
:func:`~digitalmodel.subsea.on_bottom_stability.dnv_rp_f109.absolute_stability_margin`.

Pipe sections, bulk densities and extreme-cycle peak loads are caller inputs.
The coating can be a caller layer or an explicit selection of assumed
concrete and corrosion layers from ``data/pipeline_weight_coats``.
The soil friction coefficient is either a caller input
(``friction_coefficients``, kept as ``not established``) or, with
``pipe_coating="concrete"``, the cited Sec. 3.4.6 catalogue value with its
source; the soil ``sand_rock`` takes the sand and rock rows, which must agree.

``hydrodynamic_input_sets`` gives the sea-state and current inputs by
metocean region, return period and water depth from the cited rows of
``data/regional_metocean`` (via
:func:`~digitalmodel.data_systems.regional_metocean.expand_metocean_cases`),
keeping each region's water-depth gate: a value outside its listed depth
range is ``not established`` with the reason. ``expand_cases`` takes these
sets as an optional further axis. Where a set has Hs and Tp as numbers, its
seabed wave velocity is the linear-theory significant velocity ``Us`` and
mean zero up-crossing period ``Tu`` at the seabed, from
:func:`~digitalmodel.subsea.pipeline.free_span.wave_velocity.compute_wave_velocity`
(JONSWAP, transfer ``G = omega / sinh(k h)``, ``Us = 2 sqrt(M0)``); the value
is not checked against F109 Sec. 3.4.3 and does not enter the peak loads.
From ``Us`` and ``Tu``, :func:`extreme_cycle_velocity` gives the
extreme-cycle velocity amplitude ``U* = k_U Us`` of F109 (October 2010)
Eq. (3.15), ``k_U = 0.5 (sqrt(2 ln tau) + 0.5772 / sqrt(2 ln tau))`` with
``tau = T / Tu`` and ``T`` the 3 h sea-state duration (the form already
used and checked in review for :mod:`digitalmodel.lookup.f109`, see
``docs/lookup/f109/README.md``); it does not enter the peak loads either.
The near-bed current at the F109 reference height ``z_r`` is computed
only when the caller gives ``reference_height_m`` and a ``current_profile``:
:func:`near_bed_current` carries the cited surface current down to ``z_r``
above the seabed by one of the two DNV-RP-C205 (October 2010) profiles held
in ``digitalmodel.current_loads`` (register
``current_loads/data/current_basis_register.yml``, clause status
``confirmed``): the tidal power law of Sec. 4.1.4.1 (``alpha = 1/7``) or the
wind-generated linear profile of Sec. 4.1.4.2-4.1.4.3 (zero below
``d0 = 50 m``). The regional sources do not split the surface current into
tidal and wind-generated parts, so the profile is the caller's choice and
both values are returned as the spread. The value does not enter the peak
loads. Without a reference height the near-bed current stays
``not established``.

Not established in this slice (see #7297): peak loads from Tables 3-9 and
3-10 inside each case spec, since V*, T* and the per-case peak selection are
not derived (so peak loads are caller inputs and every case is ``incomplete``); the
friction coefficient of a pipe that is not concrete-coated; passive
resistance; qualified coating properties; a solver run of the written spec
(no licence) and writers for other solvers; the near-bed current of each
hydrodynamic set when no reference height and profile are given, and the
split of the surface current into tidal and wind-generated parts; the
extreme-cycle period T* from ``Tu`` (F109 Eq. (3.16):
its k_T depends on k_t values by spectral peakedness that are not held here);
U* in the peak loads, since V*, T* and the peak load selection per case are
not derived.
"""

from __future__ import annotations

import itertools
import math
from collections import Counter
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common import validate as _v
from digitalmodel.current_loads.codes import PROFILE_RULES
from digitalmodel.current_loads.sources import load_register
from digitalmodel.data_systems.engineering_databases import (
    load_f109_peak_load_coefficients,
    load_f109_soil_friction,
    load_on_bottom_stability,
    load_pipeline_weight_coats,
    load_seabed_roughness,
)
from digitalmodel.data_systems.regional_metocean import expand_metocean_cases
from digitalmodel.lookup.f109 import k_u_factor
from digitalmodel.lookup.submerged_weight import equivalent_coating_density
from digitalmodel.materials.line_pipe import od_for_nps, wt_for_schedule

from digitalmodel.subsea.pipeline.free_span.wave_velocity import (
    compute_wave_velocity,
    jonswap_gamma,
)

from .dnv_rp_f109 import absolute_stability_margin, submerged_weight_per_meter

DEFAULT_CATALOGUE = Path(__file__).resolve().parents[4] / "data" / "on_bottom_stability"
DEFAULT_ROUGHNESS_CATALOGUE = DEFAULT_CATALOGUE.parent / "seabed_roughness"
DEFAULT_PEAK_COEFFICIENT_CATALOGUE = DEFAULT_CATALOGUE.parent / "f109_peak_load_coefficients"
DEFAULT_FRICTION_CATALOGUE = DEFAULT_CATALOGUE.parent / "f109_soil_friction"
DEFAULT_WEIGHT_COATS = DEFAULT_CATALOGUE.parent / "pipeline_weight_coats"
_ASSUMED_MATERIAL = "steel line pipe with assumed concrete weight coat"
NOT_ESTABLISHED = "not established"
STANDARD = "DNV-RP-F109 (2010)"
SOILS = ("sand_rock", "clay")
TABLES = ("3-5", "3-6", "3-7", "3-8")

# Top-level keys of every case spec, in order.
CASE_SCHEMA = (
    "case_id", "status", "geometry", "material", "environment", "soil",
    "load_case", "criteria", "method",
)
_LOAD_GAP = (
    f"{NOT_ESTABLISHED}: the case uses caller peak loads. It does not derive them "
    "from C_Y* (Table 3-9) and C_Z* (Table 3-10)"
)
_FRICTION_GAP = (
    f"{NOT_ESTABLISHED}: the friction coefficient is a caller input, not checked "
    "against F109 Sec. 3.4.6 (see friction_coefficient_from_catalogue)"
)
_NEAR_BED_GAP = (
    f"{NOT_ESTABLISHED}: near-bed current at the F109 reference height; the regional "
    "tables give surface current only (give reference_height_m and current_profile "
    "to carry it down by a DNV-RP-C205 profile)"
)
_SEABED_WAVE_LIMIT = (
    "seabed wave velocity Us is linear theory (DNV-RP-F105 Sec. 3.4 procedure at the "
    "seabed, z = 0), not checked against F109 Sec. 3.4.3 and not used in the peak "
    "loads; U* is extreme_cycle_velocity_m_s, T* is not derived"
)
SEABED_WAVE_METHOD = (
    "JONSWAP S(omega) from Hs and Tp (gamma by DNV-RP-F105 Sec. 3.4), linear dispersion, "
    "transfer G = omega / sinh(k h) at the seabed, Us = 2 sqrt(M0), Tu = 2 pi sqrt(M0 / M2); "
    "digitalmodel.subsea.pipeline.free_span.wave_velocity.compute_wave_velocity"
)
# F109 (October 2010) Eq. (3.15): tau = T / Tu with T the sea-state duration, 3 h.
SEA_STATE_DURATION_S = 10800.0
EXTREME_CYCLE_METHOD = (
    "DNV-RP-F109 (October 2010) Eq. (3.15): U* = k_U Us, "
    "k_U = 0.5 (sqrt(2 ln tau) + 0.5772 / sqrt(2 ln tau)), tau = T / Tu, T = 3 h; "
    "digitalmodel.lookup.f109.k_u_factor"
)
_EXTREME_CYCLE_LIMIT = (
    "U* is k_U times the linear-theory seabed Us (not checked against F109 Sec. 3.4.3) "
    "and is not used in the peak loads; "
    f"{NOT_ESTABLISHED}: T* (F109 Eq. (3.16) k_T needs k_t values by spectral "
    "peakedness that are not held here)"
)
# DNV-RP-C205 (October 2010) profiles for the near-bed current: PROFILE_RULES key
# of digitalmodel.current_loads.codes -> register key of the profile rule.
NEAR_BED_PROFILES = {
    "power_1_7": "dnv.profile.tidal_exponent",
    "dnv_wind_linear_d0": "dnv.profile.wind_current_reference_depth",
}
_NEAR_BED_LIMIT = (
    "near-bed current at z_r from the surface current by the chosen DNV-RP-C205 "
    "profile; the source does not split the surface current into tidal and "
    "wind-generated parts (profile_spread holds both profiles), the value is not the "
    "F109 effective current over the pipe diameter and is not used in the peak loads"
)
# Peak period keys in order of preference: the listed Tp, then the associated mean Tp.
_TP_KEYS = ("tp_s", "tp_associated_mean_s")


def _component(block: dict[str, Any], key: str, missing: str) -> dict[str, Any]:
    if key not in block:
        return {"value": NOT_ESTABLISHED, "reason": missing}
    return dict(block[key], key=key)


def seabed_wave_velocity(hs: Any, tp: Any, water_depth_m: Any) -> dict[str, Any]:
    """Seabed wave velocity of one sea state, or ``not established`` with the reason.

    ``hs`` and ``tp`` are set components (``value`` with the cited number,
    or ``not established`` with ``reason``). With both numbers, returns
    ``value`` (``Us`` in m/s, at the seabed), ``tu_s``, ``gamma``, ``unit``,
    ``elevation``, ``method``, the inputs used and ``reason``, the
    limitation that keeps the value a gap of the case. A velocity that
    underflows to zero (deep water) gives ``Us = 0`` and ``tu_s``
    ``not established``.
    """
    numbers = {"Hs": _numeric(hs), "Tp": _numeric(tp)}
    missing = [name for name, value in numbers.items() if value is None]
    if missing:
        reasons = "; ".join(c["reason"] for c in (hs, tp)
                            if isinstance(c, dict) and isinstance(c.get("reason"), str))
        return {"value": NOT_ESTABLISHED,
                "reason": (f"{NOT_ESTABLISHED}: seabed wave velocity; "
                           f"{' and '.join(missing)} not established"
                           + (f" ({reasons})" if reasons else ""))}
    result = compute_wave_velocity(numbers["Hs"], numbers["Tp"], water_depth_m, 0.0)
    tu: float | str = result.Tu_s
    if result.Uw_ms == 0.0:
        tu = f"{NOT_ESTABLISHED}: no wave velocity at the seabed at this depth"
    return {
        "value": result.Uw_ms, "unit": "m/s", "tu_s": tu, "gamma": result.gamma,
        "elevation": "seabed (z = 0)",
        "inputs": {"hs_m": numbers["Hs"], "tp_s": numbers["Tp"],
                   "tp_key": tp.get("key") if isinstance(tp, dict) else None,
                   "water_depth_m": float(water_depth_m)},
        "method": SEABED_WAVE_METHOD, "reason": _SEABED_WAVE_LIMIT,
    }


def extreme_cycle_velocity(
    seabed: Any, *, sea_state_duration_s: float = SEA_STATE_DURATION_S,
) -> dict[str, Any]:
    """Extreme-cycle velocity amplitude ``U*`` from a seabed wave velocity.

    ``seabed`` is the dict of :func:`seabed_wave_velocity`. With numeric
    ``Us`` and ``Tu`` returns ``value`` (``U*`` in m/s), ``unit``, ``k_U``,
    ``tau`` (number of cycles in the sea state), ``inputs``, ``method`` and
    ``reason``, the limitation that keeps the value a gap of the case
    (``T*`` is not established). Without them returns ``not established``
    with the reason carried from the seabed velocity.
    """
    duration = _v.positive("sea_state_duration_s", sea_state_duration_s)
    us = _numeric(seabed) if isinstance(seabed, dict) else None
    tu = seabed.get("tu_s") if isinstance(seabed, dict) else None
    if us == 0.0:
        # No wave velocity reaches the seabed: U* = k_U x 0 whatever tau is.
        return {"value": 0.0, "unit": "m/s", "k_U": f"{NOT_ESTABLISHED}: Tu not established",
                "tau": f"{NOT_ESTABLISHED}: Tu not established",
                "inputs": {"us_m_s": 0.0, "tu_s": tu, "sea_state_duration_s": duration},
                "method": EXTREME_CYCLE_METHOD, "reason": _EXTREME_CYCLE_LIMIT}
    if us is None or isinstance(tu, (str, bool)) or not isinstance(tu, (int, float)):
        why = seabed.get("reason") if isinstance(seabed, dict) else None
        if us is None:
            what = "Us not established"
        else:
            what = "Tu not established"
            why = tu if isinstance(tu, str) else why
        return {"value": NOT_ESTABLISHED,
                "reason": (f"{NOT_ESTABLISHED}: extreme-cycle velocity U*; {what}"
                           + (f" ({why})" if isinstance(why, str) and why else ""))}
    tau = duration / float(tu)
    k_u = k_u_factor(tau)
    return {
        "value": k_u * us, "unit": "m/s", "k_U": k_u, "tau": tau,
        "inputs": {"us_m_s": us, "tu_s": float(tu), "sea_state_duration_s": duration},
        "method": EXTREME_CYCLE_METHOD, "reason": _EXTREME_CYCLE_LIMIT,
    }


def near_bed_current(
    surface_current: Any, water_depth_m: Any, *, reference_height_m: Any,
    current_profile: str,
) -> dict[str, Any]:
    """Current at ``reference_height_m`` above the seabed from a surface current.

    ``surface_current`` is a set component (``value`` in m/s with its
    citation, or ``not established`` with ``reason``). ``current_profile``
    is ``"power_1_7"`` (DNV-RP-C205 (October 2010) Sec. 4.1.4.1, tidal
    current, ``v(z) = v(0) ((d + z)/d)^(1/7)``) or ``"dnv_wind_linear_d0"``
    (Sec. 4.1.4.2-4.1.4.3, wind-generated current,
    ``v(z) = v(0) (d0 + z)/d0`` for ``-d0 <= z <= 0``, zero below,
    ``d0 = 50 m``), with ``z = z_r - d``. Returns ``value`` (m/s),
    ``unit``, ``height_above_seabed_m``, ``profile``, ``profile_basis`` (the
    register citation), ``profile_spread`` (the value under each held
    profile), ``inputs``, ``method`` and ``reason``, the limitation that
    keeps the value a gap of the case. A surface current that is not a
    number gives ``not established`` with its reason. Raises ValueError for
    an unknown profile or a reference height outside ``0 < z_r <= d``.
    """
    if current_profile not in NEAR_BED_PROFILES:
        raise ValueError(f"current_profile must be one of {sorted(NEAR_BED_PROFILES)}, "
                         f"got {current_profile!r}")
    depth = _v.positive("water_depth_m", water_depth_m)
    height = _v.positive("reference_height_m", reference_height_m)
    if height > depth:
        raise ValueError(f"reference_height_m {height} exceeds the water depth {depth} m")
    surface = _numeric(surface_current)
    if surface is None:
        why = surface_current.get("reason") if isinstance(surface_current, dict) else None
        return {"value": NOT_ESTABLISHED,
                "reason": (f"{NOT_ESTABLISHED}: near-bed current at {height:g} m above the "
                           "seabed; surface current not established"
                           + (f" ({why})" if isinstance(why, str) and why else ""))}
    register = load_register()
    spread = {name: float(PROFILE_RULES[name](surface, depth).speed(depth - height))
              for name in NEAR_BED_PROFILES}
    basis = register[NEAR_BED_PROFILES[current_profile]]
    return {
        "value": spread[current_profile], "unit": "m/s",
        "height_above_seabed_m": height, "profile": current_profile,
        "profile_basis": basis.cite(),
        "profile_spread": spread,
        "inputs": {"surface_current_m_s": surface, "water_depth_m": depth,
                   "reference_height_m": height},
        "method": ("DNV-RP-C205 (October 2010) current profile from the surface current, "
                   f"{current_profile}; digitalmodel.current_loads.codes.PROFILE_RULES"),
        "reason": _NEAR_BED_LIMIT,
    }


def hydrodynamic_input_sets(
    region_ids: Any,
    *,
    return_periods_years: Any,
    water_depths_m: Any,
    reference_height_m: Any = None,
    current_profile: str | None = None,
) -> list[dict[str, Any]]:
    """Sea-state and current inputs by region, return period and water depth.

    Returns one dict per region x return period x water depth with
    ``set_id``, ``water_depth_m``, ``hs_m``, ``tp_s`` and
    ``surface_current_m_s`` (each the cited value with unit, citation,
    locator and basis status, or ``not established`` with the reason), the
    near-bed current (a named gap, or with ``reference_height_m`` and
    ``current_profile`` the value of :func:`near_bed_current`; give both or
    neither), ``seabed_wave_velocity_m_s`` from
    :func:`seabed_wave_velocity` and ``extreme_cycle_velocity_m_s`` from
    :func:`extreme_cycle_velocity` (each ``reason`` holds its limitation), and
    ``status`` ``incomplete``. ``tp_s`` is the listed Tp where the source gives one,
    else the associated mean Tp (``key`` names which). An unlisted return
    period is refused (no interpolation).
    """
    if (reference_height_m is None) != (current_profile is None):
        raise ValueError("give reference_height_m and current_profile together, or neither")
    sets = []
    for case in expand_metocean_cases(region_ids, return_periods_years=return_periods_years,
                                      water_depths_m=water_depths_m):
        env, load = case["environment"], case["load_case"]
        wave, current = env["wave"], env["current"]
        tp_key = next((key for key in _TP_KEYS if key in wave), _TP_KEYS[0])
        region = load["region"]
        hs = _component(wave, "hs_m", f"region {region} lists no Hs")
        tp = _component(wave, tp_key, f"region {region} lists no peak period")
        seabed = seabed_wave_velocity(hs, tp, env["water_depth_m"])
        surface = _component(
            current, "surface_current_m_s", f"region {region} lists no surface current")
        near_bed: dict[str, Any] = {"value": NOT_ESTABLISHED, "reason": _NEAR_BED_GAP}
        if reference_height_m is not None:
            near_bed = near_bed_current(surface, env["water_depth_m"],
                                        reference_height_m=reference_height_m,
                                        current_profile=current_profile)
        sets.append({
            "set_id": case["case_id"],
            "region": region,
            "return_period_years": load["return_period_years"],
            "water_depth_m": env["water_depth_m"],
            "hs_m": hs,
            "tp_s": tp,
            "surface_current_m_s": surface,
            "near_bed_current_m_s": near_bed,
            "seabed_wave_velocity_m_s": seabed,
            "extreme_cycle_velocity_m_s": extreme_cycle_velocity(seabed),
            "combination": ("extreme Hs with associated mean Tp"
                            if tp_key == "tp_associated_mean_s" else load["combination"]),
            "status": "incomplete",
            "method": case["method"],
        })
    return sets


def safety_factor_from_catalogue(
    table: str, soil: str, safety_class: str = "normal",
    directory: str | Path = DEFAULT_CATALOGUE,
) -> dict[str, Any]:
    """Return gamma_SC and its source for one table, soil and safety class.

    Raises ValueError naming the gap when the catalogue holds no such row.
    """
    for row in load_on_bottom_stability(directory):
        if (row["table"], row["soil"], row["safety_class"]) == (table, soil, safety_class):
            citation = row["citation"]
            source = (f"{citation['catalogue_number']} ({citation['date'][:4]}) "
                      f"{citation['table']}, safety class {safety_class}, {soil}")
            return {"value": row["value"], "source": source, "condition": row["condition"]}
    raise ValueError(
        f"gamma_SC for Table {table}, {soil}, safety class {safety_class!r}: "
        f"{NOT_ESTABLISHED} in data/on_bottom_stability (the catalogue holds "
        "Tables 3-5 to 3-8, safety classes low, normal and high, soils sand_rock and clay)"
    )


def friction_coefficient_from_catalogue(
    soil: str, pipe_coating: str = "concrete",
    directory: str | Path = DEFAULT_FRICTION_CATALOGUE,
) -> dict[str, Any]:
    """Return the soil friction coefficient and its source, Sec. 3.4.6.

    ``soil`` is ``sand``, ``clay`` or ``rock``. Raises ValueError naming the
    gap when the catalogue holds no such row.
    """
    for row in load_f109_soil_friction(directory):
        if (row["soil"], row["pipe_coating"]) == (soil, pipe_coating):
            citation = row["citation"]
            source = (f"{citation['catalogue_number']} ({citation['date'][:4]}) Sec. 3.4.6, "
                      f"page 14, {pipe_coating}-coated pipe, {soil}")
            return {"value": row["friction_coefficient"], "source": source}
    raise ValueError(
        f"friction coefficient for {soil!r}, {pipe_coating!r} coating: {NOT_ESTABLISHED} "
        "in data/f109_soil_friction (the catalogue holds a concrete-coated pipe on "
        "sand, clay and rock)"
    )


def _case_friction(
    soils: list[str], coatings: list[float], friction_coefficients: dict[str, float] | None,
    pipe_coating: str | None, directory: str | Path,
) -> dict[str, dict[str, Any]]:
    """Friction coefficient and basis per case soil, from the caller or Sec. 3.4.6."""
    if (friction_coefficients is None) == (pipe_coating is None):
        raise ValueError("give friction_coefficients or pipe_coating, not both")
    if friction_coefficients is not None:
        missing = [soil for soil in soils if soil not in friction_coefficients]
        if missing:
            raise ValueError(f"friction_coefficients needs {', '.join(missing)}")
        _numbers("friction_coefficients", [friction_coefficients[s] for s in soils],
                 positive=True)
        return {soil: {"friction_coefficient": float(friction_coefficients[soil]),
                       "friction_basis": _FRICTION_GAP} for soil in soils}
    if any(coat == 0 for coat in coatings):
        raise ValueError(f"coating thickness 0 has no {pipe_coating} coating: the "
                         "catalogue friction needs a coated pipe")
    result = {}
    for soil in soils:
        rows = [friction_coefficient_from_catalogue(name, pipe_coating, directory)
                for name in (("sand", "rock") if soil == "sand_rock" else (soil,))]
        if len({row["value"] for row in rows}) != 1:
            raise ValueError(f"{soil}: sand and rock friction differ in the catalogue")
        basis = rows[0]["source"] + (" and rock" if soil == "sand_rock" else "")
        result[soil] = {"friction_coefficient": float(rows[0]["value"]), "friction_basis": basis}
    return result


def seabed_roughness_from_catalogue(
    seabed: str, directory: str | Path = DEFAULT_ROUGHNESS_CATALOGUE,
) -> dict[str, Any]:
    """Return the Table 3-1 roughness z0 (m) and its source for one seabed class.

    The standard gives each z0 as an approximate value. Raises ValueError
    naming the gap when the catalogue holds no such seabed class.
    """
    rows = load_seabed_roughness(directory)
    for row in rows:
        if row["seabed"] == seabed:
            citation = row["citation"]
            return {
                "value_m": row["roughness_z0_m"],
                "grain_size_d50_mm": row["grain_size_d50_mm"],
                "source": (f"{citation['catalogue_number']} ({citation['date'][:4]}) "
                           f"{citation['table']}"),
            }
    classes = ", ".join(row["seabed"] for row in rows)
    raise ValueError(
        f"seabed roughness for {seabed!r}: {NOT_ESTABLISHED} in data/seabed_roughness "
        f"(Table 3-1 classes: {classes})"
    )


def _bracket(grid: list[float], x: float) -> tuple[int, int, float]:
    """Return the grid indices around ``x`` and the weight of the upper one."""
    for i, value in enumerate(grid):
        if x == value:
            return i, i, 0.0
        if x < value:
            return i - 1, i, (x - grid[i - 1]) / (value - grid[i - 1])
    raise AssertionError("x lies above the grid")  # callers clamp or refuse first


def peak_load_coefficients_from_catalogue(
    k_star: float,
    m_star: float,
    directory: str | Path = DEFAULT_PEAK_COEFFICIENT_CATALOGUE,
    *,
    interpolation: str | None = None,
) -> dict[str, Any]:
    """Return C_Y* (Table 3-9) and C_Z* (Table 3-10) for one K* and M*.

    DNV-RP-F109 (2010) Sec. 3.6, page 18. K* above 140 takes the K* >= 140
    column. Below K* = 2.5, C_Y* = C_Y*(K* = 2.5) * 2.5 / K* (the rule under
    Table 3-10) and C_Z* takes the K* <= 2.5 column. The page states no
    interpolation rule for these tables, so a K* or M* between table heads
    raises ValueError naming the gap unless the caller passes
    ``interpolation="linear"`` (linear in K* and in M*, the caller's choice,
    named in ``method``). M* above 10 is outside both tables and raises.
    """
    if interpolation not in (None, "linear"):
        raise ValueError("interpolation must be None or 'linear'")
    k = _v.positive("k_star", k_star)
    m = _v.non_negative("m_star", m_star)
    tables = load_f109_peak_load_coefficients(directory)
    k_grid, m_grid = tables["C_Y"]["k_star"], tables["C_Y"]["m_star"]
    if m > m_grid[-1]:
        raise ValueError(
            f"peak load coefficients at M* = {m}: {NOT_ESTABLISHED}; Tables 3-9 and "
            f"3-10 end at M* = {m_grid[-1]}"
        )
    k_low = min(max(k, k_grid[0]), k_grid[-1])
    i0, i1, wm = _bracket(m_grid, m)
    j0, j1, wk = _bracket(k_grid, k_low)
    on_grid = i0 == i1 and j0 == j1
    if not on_grid and interpolation is None:
        raise ValueError(
            f"peak load coefficients at K* = {k}, M* = {m}: {NOT_ESTABLISHED}; the value "
            "lies between table heads and page 18 states no interpolation rule for "
            "Tables 3-9 and 3-10; pass interpolation='linear' to choose one"
        )
    result: dict[str, Any] = {}
    for name, table in tables.items():
        v = table["values"]
        low = v[i0][j0] * (1 - wk) + v[i0][j1] * wk
        high = v[i1][j0] * (1 - wk) + v[i1][j1] * wk
        result[name] = low * (1 - wm) + high * wm
    if k < k_grid[0]:
        result["C_Y"] *= k_grid[0] / k
    result["k_star"], result["m_star"] = k, m
    result["source"] = f"{STANDARD} Tables 3-9 and 3-10"
    result["method"] = (
        "table entry" if on_grid
        else "linear interpolation in K* and M* (caller choice; no rule stated on page 18)"
    )
    return result


def _numbers(name: str, values: Any, *, positive: bool) -> list[float]:
    """Each value checked by ``digitalmodel.common.validate`` (positive or non_negative).

    Python and NumPy reals are accepted; booleans, NumPy booleans, masked
    entries, None, text, complex, datetime and timedelta values (including
    ``np.timedelta64``) raise TypeError; NaN, infinity and values out of
    range raise ValueError.
    """
    # Iterating text gives characters; iterating a masked array drops its mask.
    masked = np.ma.isMaskedArray(values) and np.ma.getmask(values).any()
    if isinstance(values, (str, bytes)) or masked:
        raise TypeError(f"{name} must be a list of real numbers, got {values!r}")
    values = list(values)
    if not values:
        raise ValueError(f"{name} must not be empty")
    check = _v.positive if positive else _v.non_negative
    return [check(name, value) for value in values]


def _name(kind: str, value: Any) -> str:
    if not isinstance(value, str) or not value.strip():
        raise TypeError(f"{kind} name must be non-blank text, got {value!r}")
    return value


def _unique(kind: str, names: list[str]) -> None:
    repeated = sorted(name for name, n in Counter(names).items() if n > 1)
    if repeated:
        raise ValueError(f"{kind} repeated: {', '.join(repeated)}; each case_id must be unique")


def _check_named(kind: str, item: dict[str, Any], keys: tuple[str, ...], positive: bool) -> None:
    if not isinstance(item, dict):
        raise TypeError(f"{kind} must be a dict, got {item!r}")
    for key in ("name", *keys):
        if key not in item:
            raise ValueError(f"{kind} needs {key!r}")
    _name(kind, item["name"])
    _numbers(f"{kind} {', '.join(keys)}", [item[key] for key in keys], positive=positive)


_IN_TO_M = 0.0254
PIPE_CATALOGUE_SOURCE = (
    "ASME B36.10M outside diameter and schedule wall as held in "
    "digitalmodel.materials.line_pipe (NPS_OD_IN, SCHEDULE_WT_IN)")


def catalogue_pipe_sections(sizes: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Pipe sections for :func:`expand_cases` from the line-pipe catalogue.

    Each size gives ``nps`` and ``schedule`` (an ASME B36.10M label such as
    ``STD`` or ``SCH 40``). Returns ``name`` (``NPS12-STD``), steel ``od_m``
    and ``wt_m`` (inches times 0.0254) and ``source``, in input order.

    Raises:
        ValueError: no sizes, or a size repeated.
        KeyError: an NPS or NPS/schedule pair the catalogue does not tabulate.
        TypeError: an NPS that is a boolean or not a number (``True`` would
            otherwise find NPS 1).
    """
    if not sizes:
        raise ValueError("sizes must not be empty")
    pipes, seen = [], set()
    for size in sizes:
        nps, schedule = size["nps"], size["schedule"]
        od_in, wt_in = od_for_nps(nps), wt_for_schedule(nps, schedule)
        if (od_in, wt_in) in seen:
            raise ValueError(f"size NPS {nps:g} {schedule!r} is repeated")
        seen.add((od_in, wt_in))
        label = schedule.strip().upper().replace(" ", "")
        pipes.append({"name": f"NPS{float(nps):g}-{label}", "od_m": od_in * _IN_TO_M,
                      "wt_m": wt_in * _IN_TO_M, "source": PIPE_CATALOGUE_SOURCE})
    return pipes


def _weight_coats(ids: list[str]) -> list[dict[str, Any]]:
    if not isinstance(ids, list) or not ids or not all(isinstance(i, str) for i in ids):
        raise ValueError("assumed_weight_coat_ids must be a non-empty list of row IDs")
    if len(set(ids)) != len(ids):
        raise ValueError("assumed_weight_coat_ids must be unique")
    rows = load_pipeline_weight_coats(DEFAULT_WEIGHT_COATS, allow_synthetic=True)
    by_id = {row["id"]: row for row in rows}
    if any(i not in by_id for i in ids):
        raise ValueError("assumed_weight_coat_ids contains an unknown weight coat")
    return [by_id[i] for i in ids]


def _layer_density(od_m: float, row: dict[str, Any]) -> float:
    """Preserve both annular masses at the actual steel OD (P14 module 17)."""
    return equivalent_coating_density(
        od_m, row["corrosion_coating_m"], row["corrosion_coating_density_kg_m3"],
        row["concrete_m"], row["concrete_density_kg_m3"],
    )


def expand_cases(
    *,
    pipes: list[dict[str, Any]],
    coating_thicknesses_m: Any = None,
    soils: Any,
    peak_load_sets: list[dict[str, Any]],
    table: str,
    steel_density_kgm3: float,
    coating_density_kgm3: float | None = None,
    assumed_weight_coat_ids: list[str] | None = None,
    content_density_kgm3: float,
    water_density_kgm3: float,
    water_depth_m: float | None = None,
    safety_class: str = "normal",
    catalogue: str | Path = DEFAULT_CATALOGUE,
    seabed: str | None = None,
    roughness_catalogue: str | Path = DEFAULT_ROUGHNESS_CATALOGUE,
    hydrodynamic_sets: list[dict[str, Any]] | None = None,
    friction_coefficients: dict[str, float] | None = None,
    pipe_coating: str | None = None,
    friction_catalogue: str | Path = DEFAULT_FRICTION_CATALOGUE,
) -> list[dict[str, Any]]:
    """Expand pipes and ranges into solver-neutral on-bottom stability case specs.

    Returns one dict per combination, in the order pipe, coating thickness,
    soil, peak load set; keys as in ``CASE_SCHEMA``. Each pipe gives
    ``name``, steel ``od_m`` and ``wt_m``; each load set gives ``name``,
    ``peak_horizontal_n_per_m`` and ``peak_lift_n_per_m`` (extreme-cycle peaks,
    Sec. 3.6.4). Supply coating_thicknesses_m and coating_density_kgm3,
    or opt into synthetic examples with assumed_weight_coat_ids (h2, h3).
    Each example pairs concrete with its own underlayer, if present.
    The equivalent density preserves mass and the outer layer is concrete.
    For caller coatings give exactly one of
    ``friction_coefficients`` (per soil, a caller input reported as a gap) or
    ``pipe_coating`` (the coating named in ``data/f109_soil_friction``, Sec.
    3.4.6); a catalogue coating needs every coating thickness above 0.
    ``seabed`` names a Table 3-1 class; its roughness z0 enters each case's
    environment. Without it the roughness stays ``not established``.
    ``hydrodynamic_sets`` (from :func:`hydrodynamic_input_sets`) adds a last
    axis: each case takes the set's water depth and carries the set under
    ``environment.hydrodynamic_set``; it excludes ``water_depth_m``.

    Accepted input domain (numbers checked by ``digitalmodel.common.validate``):
    ``od_m``, ``wt_m``, steel and water densities, ``water_depth_m``, each
    hydrodynamic set's water depth and the friction coefficients are finite
    and positive; coating thicknesses, peak loads and the coating and content
    densities are finite and non-negative. Python and NumPy reals are
    accepted. Booleans, NumPy booleans, masked entries, None, text, complex,
    datetime and timedelta values (``np.timedelta64`` too) raise TypeError;
    NaN, infinity and out-of-range values raise ValueError. Pipe names,
    load set names and hydrodynamic ``set_id`` values are non-blank text
    (else TypeError). Pipe names, load set names and soils must not repeat,
    and the generated ``case_id`` values must all differ (else ValueError):
    coatings equal to 6 significant figures share a label, so 0.04 and
    0.04000001 are refused together.
    """
    if not pipes:
        raise ValueError("pipes must not be empty")
    for pipe in pipes:
        _check_named("pipe", pipe, ("od_m", "wt_m"), positive=True)
        if 2 * pipe["wt_m"] >= pipe["od_m"]:
            raise ValueError(f"pipe {pipe['name']!r}: wall must be less than half the OD")
    _unique("pipe name", [pipe["name"] for pipe in pipes])
    if not peak_load_sets:
        raise ValueError("peak_load_sets must not be empty")
    for load in peak_load_sets:
        _check_named("load set", load, ("peak_horizontal_n_per_m", "peak_lift_n_per_m"),
                     positive=False)
    _unique("load set name", [load["name"] for load in peak_load_sets])
    coatings: list[tuple[float, dict[str, Any] | None]]
    if assumed_weight_coat_ids is not None:
        if coating_thicknesses_m is not None or coating_density_kgm3 is not None:
            raise ValueError("assumed_weight_coat_ids excludes caller thicknesses and density")
        if pipe_coating not in (None, "concrete") or friction_coefficients is not None:
            raise ValueError("assumed_weight_coat_ids requires concrete catalogue friction")
        pipe_coating = "concrete"
        coatings = [(row["concrete_m"] + row["corrosion_coating_m"], row)
                    for row in _weight_coats(assumed_weight_coat_ids)]
    else:
        if coating_thicknesses_m is None:
            raise ValueError("give coating_thicknesses_m and coating_density_kgm3")
        thicknesses = _numbers("coating_thicknesses_m", coating_thicknesses_m, positive=False)
        _numbers("coating_density_kgm3", [coating_density_kgm3], positive=any(thicknesses))
        coatings = [(t, None) for t in thicknesses]
    soils = list(soils)
    if not soils or any(soil not in SOILS for soil in soils):
        raise ValueError(f"soils must be a non-empty list of {SOILS}")
    _unique("soil", soils)
    friction = _case_friction(soils, [t for t, _ in coatings], friction_coefficients,
                              pipe_coating, friction_catalogue)
    if table not in TABLES:
        raise ValueError(f"table must be one of {TABLES}")
    _numbers("densities", [steel_density_kgm3, water_density_kgm3], positive=True)
    _numbers("content_density_kgm3", [content_density_kgm3], positive=False)
    if water_depth_m is not None:
        _numbers("water_depth_m", [water_depth_m], positive=True)
    if hydrodynamic_sets is not None:
        if water_depth_m is not None:
            raise ValueError("give water_depth_m or hydrodynamic_sets, not both")
        if not hydrodynamic_sets:
            raise ValueError("hydrodynamic_sets must not be empty")
        for hset in hydrodynamic_sets:
            if "set_id" not in hset or "water_depth_m" not in hset:
                raise ValueError("each hydrodynamic set needs 'set_id' and 'water_depth_m'")
            _name("hydrodynamic set", hset["set_id"])
            _v.positive("hydrodynamic set water_depth_m", hset["water_depth_m"])
            for key in ("near_bed_current_m_s", "seabed_wave_velocity_m_s"):
                gap = hset.get(key)
                reason = gap.get("reason") if isinstance(gap, dict) else None
                if not isinstance(reason, str) or not reason.strip():
                    raise ValueError(f"hydrodynamic set {key} needs a non-blank reason")
    factors = {soil: safety_factor_from_catalogue(table, soil, safety_class, catalogue)
               for soil in soils}
    roughness: str | dict[str, Any] = f"{NOT_ESTABLISHED}: Table 3-1"
    if seabed is not None:
        found = seabed_roughness_from_catalogue(seabed, roughness_catalogue)
        roughness = {"seabed": seabed, "z0_m": found["value_m"], "source": found["source"]}

    cases = []
    sea_states = hydrodynamic_sets if hydrodynamic_sets is not None else [None]
    for pipe, (coat, row), soil, load, hset in itertools.product(
            pipes, coatings, soils, peak_load_sets, sea_states):
        gamma = factors[soil]
        coating_id = f"c{coat:g}" if row is None else f"assumed-{row['id']}"
        case_id = f"{pipe['name']}-{coating_id}-{soil}-{load['name']}"
        od = float(pipe["od_m"])
        coated_od = od + 2 * coat
        if not math.isfinite(coated_od) or (coat > 0 and coated_od <= od):
            raise ValueError("coating thickness must give a finite, larger coated diameter")
        material: dict[str, Any] = {"steel_density_kgm3": float(steel_density_kgm3)}
        if row is None:
            material["type"] = "steel line pipe with one coating layer"
            material["coating_density_kgm3"] = float(coating_density_kgm3)
        else:
            material["type"] = _ASSUMED_MATERIAL
            material["weight_coat"] = {**row, "citation": dict(row["citation"])}
            material["coating_density_kgm3"] = _layer_density(od, row)
        environment: dict[str, Any] = {
            "water_depth_m": water_depth_m if hset is None else float(hset["water_depth_m"]),
            "water_density_kgm3": float(water_density_kgm3),
            "seabed_roughness": roughness,
        }
        if hset is not None:
            case_id = f"{case_id}-{hset['set_id']}"
            environment["hydrodynamic_set"] = hset
        cases.append({
            "case_id": case_id,
            "status": "incomplete",
            "geometry": {
                "pipe": pipe["name"], "od_m": od, "wt_m": float(pipe["wt_m"]),
                "coating_thickness_m": coat,
                "coated_od_m": coated_od,
                **({"pipe_source": pipe["source"]} if "source" in pipe else {}),
            },
            "material": material,
            "environment": environment,
            "soil": {"type": soil, **friction[soil]},
            "load_case": {"type": "on_bottom_absolute_stability", "name": load["name"],
                          "content_density_kgm3": float(content_density_kgm3),
                          "peak_horizontal_n_per_m": float(load["peak_horizontal_n_per_m"]),
                          "peak_lift_n_per_m": float(load["peak_lift_n_per_m"]),
                          "load_basis": _LOAD_GAP},
            "criteria": {"safety_class": safety_class, "table": table,
                         "gamma_SC": {"value": gamma["value"], "source": gamma["source"]}},
            "method": (f"{STANDARD} Sec. 3.6.2 Eqs. (3.38)-(3.39) (locator assumed), "
                       f"Sec. 3.6.3 Table {table}"),
        })
    # Distinct inputs can still print alike: coatings equal to 6 significant
    # figures share a {coat:g} label, and a hyphen in a name can rebuild
    # another case's id. A writer keyed by case_id would drop one silently.
    _unique("case_id", [case["case_id"] for case in cases])
    return cases


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Check one case: submerged weight and the absolute-stability weight margin.

    Peak loads are caller inputs, so status stays ``incomplete``. With
    assumed coatings a failed check returns False and a nonnegative
    screening margin leaves is_stable undecided (None).
    """
    g, m, env, soil, load = (case["geometry"], case["material"], case["environment"],
                             case["soil"], case["load_case"])
    gaps = [load["load_basis"]]
    assumed = "weight_coat" in m or m.get("type") == _ASSUMED_MATERIAL
    if assumed:
        row = m.get("weight_coat")
        if not isinstance(row, dict) or row != _weight_coats([row.get("id")])[0]:
            raise ValueError("weight_coat must match its catalogue row")
        thickness = row["concrete_m"] + row["corrosion_coating_m"]
        if (g["coating_thickness_m"] != thickness
                or isinstance(g["coated_od_m"], bool)
                or g["coated_od_m"] != g["od_m"] + 2 * thickness
                or m["coating_density_kgm3"] != _layer_density(g["od_m"], row)):
            raise ValueError("weight_coat geometry or equivalent density is inconsistent")
        gaps.append(f"{NOT_ESTABLISHED}: assumed weight coat {row['id']}, no supplier qualification")
    weight = submerged_weight_per_meter(
        g["od_m"], g["wt_m"], m["steel_density_kgm3"], m["coating_density_kgm3"],
        g["coating_thickness_m"], load["content_density_kgm3"], env["water_density_kgm3"],
    )
    if soil["friction_basis"].startswith(NOT_ESTABLISHED):
        gaps.append(soil["friction_basis"])
    if isinstance(env["seabed_roughness"], str):
        gaps.append(env["seabed_roughness"])
    hset = env.get("hydrodynamic_set")
    if hset is not None:
        gaps += [hset["near_bed_current_m_s"]["reason"],
                 hset["seabed_wave_velocity_m_s"]["reason"]]
        extreme = hset.get("extreme_cycle_velocity_m_s")
        if isinstance(extreme, dict) and isinstance(extreme.get("reason"), str):
            gaps.append(extreme["reason"])
    margin = absolute_stability_margin(
        weight, load["peak_horizontal_n_per_m"], load["peak_lift_n_per_m"],
        soil["friction_coefficient"], case["criteria"]["gamma_SC"]["value"],
    )
    # A tolerance on utilisation must never mask a negative reported margin.
    stable = margin.is_stable and margin.weight_margin_N_m >= 0
    return {
        "case_id": case["case_id"],
        "status": "incomplete",
        "submerged_weight_n_per_m": weight,
        "required_weight_n_per_m": margin.required_weight_N_m,
        "weight_margin_n_per_m": margin.weight_margin_N_m,
        "lateral_utilisation": margin.lateral_utilisation,
        "vertical_utilisation": margin.vertical_utilisation,
        "governing_check": margin.governing_check,
        "is_stable": None if assumed and stable else stable,
        "gaps": gaps,
        "method": case["method"],
    }


# Bridge inputs of ``to_modular_spec``: none is defaulted.
BRIDGE_KEYS = ("steel_youngs_modulus_pa", "torsional_stiffness_kn_m2", "poisson_ratio",
               "drag_coefficient", "added_mass_coefficient", "line_length_m",
               "segment_length_m", "seabed_normal_stiffness_kn_m_m2",
               "seabed_shear_stiffness_kn_m_m2", "seabed_axial_friction")
# F109 Sec. 1.5 gravity, used by submerged_weight_per_meter.
_F109_GRAVITY_M_S2 = 9.81

MODULAR_BRIDGE_GAPS = (
    "static equilibrium and the dynamic run are not performed (no OrcaFlex licence); "
    "the spec is checked by the schema and written to include files only",
    "the line mass is the physical mass of steel, coating and contents (no bore); the "
    "solver applies its own gravity, so its submerged weight differs from the case "
    "value (F109 Sec. 1.5, g = 9.81 m/s2) by the gravity ratio",
    "bending and axial stiffness are the steel pipe's (concrete stiffening is "
    f"{NOT_ESTABLISHED})",
    f"{NOT_ESTABLISHED}: near-bed current; zero current is written, since the regional "
    "tables give surface current only and no profile to the seabed",
    "the seabed wave velocity in the model is the solver's wave kinematics, not compared "
    "with the case's linear-theory Us and not checked against F109 Sec. 3.4.3",
    f"{NOT_ESTABLISHED}: passive soil resistance and pipe embedment; the seabed is flat "
    "and linear with Coulomb friction",
    "the pipe ends are pinned anchors on the seabed; end effects over the line length "
    "are not removed",
    "Datum is a placeholder vessel that the riser schema requires; no line connects to it",
)


def _bridge(bridge: Any) -> dict[str, float]:
    if not isinstance(bridge, dict):
        raise ValueError("bridge must be a mapping")
    missing = [k for k in BRIDGE_KEYS if k not in bridge]
    extra = sorted(set(bridge) - set(BRIDGE_KEYS))
    if missing or extra:
        raise ValueError(f"bridge: missing {missing}, unknown {extra}; no value is defaulted")
    for key in BRIDGE_KEYS:
        value = bridge[key]
        if isinstance(value, (bool, np.bool_)) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value < 0:
            raise ValueError(f"{key} must be a finite non-negative number")
    for key in ("steel_youngs_modulus_pa", "line_length_m", "segment_length_m",
                "seabed_shear_stiffness_kn_m_m2"):
        if bridge[key] <= 0:
            raise ValueError(f"{key} must be positive")
    if bridge["poisson_ratio"] > 0.5:
        raise ValueError("poisson_ratio must not exceed 0.5")
    return {k: float(bridge[k]) for k in BRIDGE_KEYS}


def _numeric(component: Any) -> float | None:
    value = component.get("value") if isinstance(component, dict) else None
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    return float(value)


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any]) -> dict[str, Any]:
    """Write one on-bottom stability case as a modular-generator spec dict.

    The pipe is a line along global x, ``line_length_m`` long, between two
    pinned anchors with the centreline at ``D/2`` above a flat seabed (``D``
    the coated outer diameter), so the pipe rests on the seabed. The line
    type carries the coated diameter, the steel ``EI`` and ``EA`` and the
    mass of steel, coating and contents with no bore, so its submerged
    weight at ``g = 9.81 m/s2`` equals the case's
    (:func:`evaluate_case`). The seabed lateral friction is the case soil
    friction coefficient. A case with a hydrodynamic set whose Hs and Tp are
    numbers gets a JONSWAP train travelling cross-flow (towards +y, 90 deg),
    with gamma from
    :func:`~digitalmodel.subsea.pipeline.free_span.wave_velocity.jonswap_gamma`;
    a set without them, or no set, writes no waves. Current is zero (the
    near-bed current is not established). See ``MODULAR_BRIDGE_GAPS``.

    ``metadata`` also carries ``status`` ``incomplete`` and ``gaps``: the
    case gaps of :func:`evaluate_case`, a ``not established`` line naming the
    missing Hs or Tp when no waves are written, and ``MODULAR_BRIDGE_GAPS``.
    A model without waves is therefore not read as an established calm case.
    The schema ignores these two keys, so keep the returned dict (not only
    the validated ``ProjectInputSpec``) when the gaps must travel with it.

    Args:
        case: A case from :func:`expand_cases` with a water depth.
        bridge: Every key of ``BRIDGE_KEYS`` (steel Young's modulus Pa,
            torsional stiffness kN.m2, Poisson ratio, drag and added-mass
            coefficients, line and segment lengths m, seabed stiffness
            kN/m/m2, axial friction). Shear stiffness must be positive for
            friction. The effective segment length cannot exceed 50 m.
            No value is defaulted.
    """
    b = _bridge(bridge)
    g, env, soil = case["geometry"], case["environment"], case["soil"]
    depth = env["water_depth_m"]
    if depth is None:
        raise ValueError(f"{case['case_id']}: water_depth_m is required for the spec")
    checked = evaluate_case(case)
    weight = checked["submerged_weight_n_per_m"]
    od, wt, d_out = g["od_m"], g["wt_m"], g["coated_od_m"]
    d_in = od - 2 * wt
    e = b["steel_youngs_modulus_pa"]
    ea = e * math.pi / 4 * (od**2 - d_in**2)
    ei = e * math.pi / 64 * (od**4 - d_in**4)
    rho_w = env["water_density_kgm3"]
    mass = weight / _F109_GRAVITY_M_S2 + rho_w * math.pi / 4 * d_out**2
    length = b["line_length_m"]
    segment = min(b["segment_length_m"], length)
    if segment > 50:  # RiserSection.segment_length in the modular generator
        raise ValueError("effective segment_length_m must not exceed 50 m")
    line_type = f"pipe_{g['pipe']}"
    environment: dict[str, Any] = {
        "water": {"depth": depth, "density": rho_w / 1000.0},
        "seabed": {"stiffness": {"normal": b["seabed_normal_stiffness_kn_m_m2"],
                                 "shear": b["seabed_shear_stiffness_kn_m_m2"]}},
        "current": {"speed": 0, "direction": 90.0},
        "wind": {"speed": 0, "direction": 0},
    }
    hset = env.get("hydrodynamic_set")
    hs = tp = None
    if hset is not None:
        hs, tp = _numeric(hset.get("hs_m")), _numeric(hset.get("tp_s"))
    if hset is None:
        wave_gap = (f"{NOT_ESTABLISHED}: Hs and Tp; the case has no hydrodynamic set, "
                    "so no waves are written (this is not a calm sea state)")
    elif hs is None or tp is None:
        reasons = "; ".join(hset[key]["reason"] for key, value in
                            (("hs_m", hs), ("tp_s", tp))
                            if value is None and "reason" in hset.get(key, {}))
        missing = " and ".join(name for name, value in (("Hs", hs), ("Tp", tp))
                               if value is None)
        wave_gap = (f"{NOT_ESTABLISHED}: {missing} of set {hset.get('set_id')} "
                    f"({reasons or 'no number given'}), so no waves are written "
                    "(this is not a calm sea state); Hs and Tp are both needed")
    else:
        wave_gap = None
    if hs is not None and tp is not None:
        gamma = jonswap_gamma(hs, tp)
        environment["waves"] = {"type": "jonswap", "height": hs, "tp": tp, "direction": 90.0}
        # Through the raw wave-train layer, so that gamma = 1.0 is kept.
        environment["raw_properties"] = {"WaveTrains": [{
            "Name": "Wave 1", "WaveJONSWAPParameters": "Partially specified",
            "WaveTp": tp, "WaveGamma": gamma}]}

    def end(x: float, azimuth: float) -> dict[str, Any]:
        return {"type": "anchor", "position": [x, 0.0, d_out / 2], "declination": 90.0,
                "azimuth": azimuth, "bending_stiffness": 0}

    return {
        "metadata": {"name": case["case_id"],
                     "description": f"On-bottom stability, {STANDARD} screening case",
                     "structure": "riser", "operation": "in-place",
                     "project": "On-bottom stability cases (#7297)", "version": "1.0",
                     "status": "incomplete",
                     "gaps": [*checked["gaps"], *([wave_gap] if wave_gap else []),
                              *MODULAR_BRIDGE_GAPS]},
        "environment": environment,
        "riser": {
            "vessel": {"name": "Datum", "type_name": "Vessel Type1",
                       "position": [0.0, 0.0, 0.0], "orientation": [0, 0, 0]},
            "line_types": [{
                "name": line_type,
                "description": f"{g['pipe']}: steel EI and EA, coated outer diameter",
                "outer_diameter": d_out, "inner_diameter": 0,
                "mass_per_length": mass / 1000.0,
                "bending_stiffness": ei / 1000.0,
                "axial_stiffness": ea / 1000.0,
                "torsional_stiffness": b["torsional_stiffness_kn_m2"],
                "poisson_ratio": b["poisson_ratio"],
                "drag_coefficient": b["drag_coefficient"],
                "added_mass_coefficient": b["added_mass_coefficient"],
                "seabed_lateral_friction": float(soil["friction_coefficient"]),
                "seabed_axial_friction": b["seabed_axial_friction"],
            }],
            "lines": [{
                "name": "Pipe",
                "configuration": "catenary",
                "end_a": end(0.0, 0.0),
                "end_b": end(length, 180.0),
                "sections": [{"line_type": line_type, "length": length,
                              "segment_length": segment}],
                "contents": {"density": 0.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            }],
        },
    }
