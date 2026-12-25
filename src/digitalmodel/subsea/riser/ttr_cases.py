# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Solver-neutral top-tensioned riser (TTR) case specs and matrix (#7292).

``ttr_case`` writes one TTR on a spar or TLP as a case spec of
``digitalmodel.parametrics.case_spec`` (structure, line types, environment,
soil, load case, analysis). ``expand_ttr_matrix`` expands water depths,
tension factors and top offsets into cases, and ``run_ttr_case`` screens one
case with :func:`digitalmodel.subsea.riser.ttr_screening.screen_ttr`, or with
:func:`~digitalmodel.subsea.riser.ttr_screening.screen_ttr_with_tensioner`
when the case holds a hydropneumatic tensioner and a host set-down; the load
case tension factor is then the nominal one, at zero stroke. A tensioner case
may set ``load_case.elastic_stretch`` to couple the riser stretch change into
the tensioner stroke.

Every riser property, density, criterion and the basis statement are caller
inputs; this module holds no engineering default and no catalogue row. The
riser length is the water depth plus the caller's tensioner elevation above
mean water level. No OrcaFlex bridge is written: the modular generator has no
TTR builder, and the keel-joint and stress-joint models are not established
here (see #7292).
"""
from __future__ import annotations

import copy
import itertools
import math
from typing import Any

from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.subsea.riser.ttr_screening import screen_ttr, screen_ttr_with_tensioner

HOST_TYPES = ("spar", "tlp")
RISER_KEYS = ("outer_diameter_m", "wall_thickness_m", "inner_strings", "steel_density_kg_m3",
              "youngs_modulus_pa", "contents_density_kg_m3")
CRITERIA_KEYS = ("minimum_tension_factor", "stroke_capacity_m")
TENSIONER_KEYS = ("arrangement", "nominal_gas_pressure_pa", "gas_volume_m3", "polytropic_exponent")


def _number(name: str, value: Any, *, positive: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    if positive and value <= 0:
        raise ValueError(f"{name} must be positive")
    return float(value)


def _require(name: str, mapping: Any, keys: tuple[str, ...]) -> dict[str, Any]:
    if not isinstance(mapping, dict):
        raise ValueError(f"{name} must be a mapping")
    missing = [k for k in keys if k not in mapping]
    extra = sorted(set(mapping) - set(keys))
    if missing or extra:
        raise ValueError(f"{name}: missing {missing}, unknown {extra}; no value is defaulted")
    return copy.deepcopy(mapping)


def ttr_case(*, host_type: str, water_depth_m: float, top_elevation_m: float,
             seawater_density_kg_m3: float, tension_factor: float, top_offset_m: float,
             current_load_n_per_m: float, riser: dict[str, Any], criteria: dict[str, Any],
             basis: str, basis_status: str = "synthetic",
             case_id: str | None = None, tensioner: dict[str, Any] | None = None,
             host_set_down_m: float | None = None,
             elastic_stretch: bool = False) -> dict[str, Any]:
    """Write one TTR as a solver-neutral case spec.

    Args:
        host_type: ``"spar"`` or ``"tlp"``.
        top_elevation_m: Tensioner elevation above mean water level (m).
        riser: Every key of ``RISER_KEYS`` (SI units); ``inner_strings`` holds
            (OD, wall) pairs in m.
        criteria: ``minimum_tension_factor`` and ``stroke_capacity_m``.
        basis: Where the inputs come from (a source and locator, or
            ``synthetic ...`` for assumed values).
        tensioner: Optional hydropneumatic tensioner, every key of
            ``TENSIONER_KEYS``; ``tension_factor`` is then the nominal one.
        host_set_down_m: Host set-down (m) at this offset; given exactly
            when ``tensioner`` is given.
        elastic_stretch: Couple the elastic stretch change of the riser into
            the tensioner stroke; needs ``tensioner``.
    """
    if host_type not in HOST_TYPES:
        raise ValueError(f"host_type must be one of {HOST_TYPES}, got {host_type!r}")
    if not isinstance(basis, str) or not basis.strip():
        raise ValueError("basis must name the source of the inputs")
    depth = _number("water_depth_m", water_depth_m, positive=True)
    elevation = _number("top_elevation_m", top_elevation_m)
    length = depth + elevation
    if length <= 0:
        raise ValueError("riser length (water depth + top elevation) must be positive")
    tf = _number("tension_factor", tension_factor, positive=True)
    offset = _number("top_offset_m", top_offset_m)
    current = _number("current_load_n_per_m", current_load_n_per_m)
    rho_w = _number("seawater_density_kg_m3", seawater_density_kg_m3, positive=True)
    riser = _require("riser", riser, RISER_KEYS)
    criteria = _require("criteria", criteria, CRITERIA_KEYS)
    if (tensioner is None) != (host_set_down_m is None):
        raise ValueError("give host_set_down_m exactly when a tensioner is given; no value is defaulted")
    if not isinstance(elastic_stretch, bool):
        raise ValueError("elastic_stretch must be True or False")
    if elastic_stretch and tensioner is None:
        raise ValueError("elastic_stretch needs a tensioner: the plain screen holds the top tension fixed")
    if tensioner is not None:
        tensioner = _require("tensioner", tensioner, TENSIONER_KEYS)
        set_down = _number("host_set_down_m", host_set_down_m)
    spec = {
        "case_id": case_id or f"ttr-{host_type}-wd{depth:g}-tf{tf:g}-x{offset:g}",
        "basis": {"status": basis_status, "statement": basis},
        "structure": {"type": "top_tensioned_riser", "host_type": host_type,
                      "length_m": length, "top_elevation_m": elevation, "riser": riser},
        "line_types": [],
        "environment": {"water_depth_m": depth, "seawater_density_kg_m3": rho_w,
                        "current_load_n_per_m": current},
        "soil": {"type": "not established", "status": "wellhead modelled as pinned"},
        "load_case": {"name": "ttr-static", "type": "static", "tension_factor": tf,
                      "top_offset_m": offset},
        "analysis": {"solver": "digitalmodel.subsea.riser.ttr_screening",
                     "criteria": criteria},
    }
    if tensioner is not None:
        spec["structure"]["tensioner"] = tensioner
        spec["load_case"]["host_set_down_m"] = set_down
        spec["load_case"]["elastic_stretch"] = elastic_stretch
    validate_case_spec(spec)
    return spec


def expand_ttr_matrix(*, water_depths_m: list[float], tension_factors: list[float],
                      top_offsets_m: list[float], **fixed: Any) -> list[dict[str, Any]]:
    """Every combination of water depth, tension factor and top offset, in that order."""
    if not water_depths_m or not tension_factors or not top_offsets_m:
        raise ValueError("water_depths_m, tension_factors and top_offsets_m must not be empty")
    cases = [ttr_case(water_depth_m=d, tension_factor=tf, top_offset_m=x, **fixed)
             for d, tf, x in itertools.product(water_depths_m, tension_factors, top_offsets_m)]
    if len({c["case_id"] for c in cases}) != len(cases):
        raise ValueError("repeated inputs give duplicate cases")
    return cases


def run_ttr_case(case: dict[str, Any]) -> dict[str, Any]:
    """Screen one case spec; returns the static screen values and named gaps."""
    validate_case_spec(case)
    s, env, lc = case["structure"], case["environment"], case["load_case"]
    riser, crit = s["riser"], case["analysis"]["criteria"]
    common = dict(
        length_m=s["length_m"], outer_diameter_m=riser["outer_diameter_m"],
        wall_thickness_m=riser["wall_thickness_m"],
        inner_strings=[tuple(x) for x in riser["inner_strings"]],
        steel_density_kg_m3=riser["steel_density_kg_m3"],
        youngs_modulus_pa=riser["youngs_modulus_pa"],
        contents_density_kg_m3=riser["contents_density_kg_m3"],
        seawater_density_kg_m3=env["seawater_density_kg_m3"],
        top_offset_m=lc["top_offset_m"], current_load_n_per_m=env["current_load_n_per_m"],
        minimum_tension_factor=crit["minimum_tension_factor"],
        stroke_capacity_m=crit["stroke_capacity_m"])
    tensioned = None
    if "tensioner" in s:
        tensioned = screen_ttr_with_tensioner(
            **common, **s["tensioner"], nominal_tension_factor=lc["tension_factor"],
            host_set_down_m=lc["host_set_down_m"],
            elastic_stretch=lc.get("elastic_stretch", False))
        r = tensioned.screen
    else:
        r = screen_ttr(**common, tension_factor=lc["tension_factor"])
    out = {
        "case_id": case["case_id"],
        "submerged_weight_n_per_m": r.submerged_weight_n_per_m,
        "top_tension_n": r.top_tension_n,
        "base_tension_n": r.base_tension_n,
        "tension_factor": r.tension_factor,
        "minimum_tension_factor": r.minimum_tension_factor,
        "tension_factor_within_criterion": r.tension_factor_within_criterion,
        "geometric_stroke_m": r.geometric_stroke_m,
        "stroke_capacity_m": r.stroke_capacity_m,
        "geometric_stroke_ratio": r.geometric_stroke_ratio,
        "not_established": list(r.not_established),
    }
    if tensioned is not None:
        out.update({
            "nominal_tension_factor": tensioned.nominal_tension_factor,
            "nominal_top_tension_n": tensioned.nominal_top_tension_n,
            "host_set_down_m": tensioned.host_set_down_m,
            "arrangement": tensioned.arrangement,
            "rod_motion": tensioned.rod_motion,
            "tensioner_stroke_m": tensioned.tensioner_stroke_m,
            "tensioner_stroke_ratio": tensioned.tensioner_stroke_ratio,
            "tensioner_stroke_within_capacity": tensioned.tensioner_stroke_within_capacity,
            "tensioner_stiffness_n_per_m": tensioned.tensioner_stiffness_n_per_m,
            "elastic_stretch_included": tensioned.elastic_stretch_included,
            "elastic_stretch_change_m": tensioned.elastic_stretch_change_m,
            "not_established": list(tensioned.not_established),
        })
    return out
