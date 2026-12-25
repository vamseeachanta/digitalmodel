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
mean water level.

``to_modular_spec`` writes one case as a modular-generator
``ProjectInputSpec`` dictionary (m, te, kN): a steel line type, a
vertical line from a seabed anchor to a free top at the host offset, and the
top tension as linear tensioner links (#3976) whose vertical tension in the
generated geometry is ``TF`` times the written line weight. Line hydrodynamics, mesh, tensioner
layout and seabed stiffness are caller inputs. An optional tapered stress
joint at the wellhead (as in :mod:`.ttr_stress_joint`) is written as stepped
line sections with a caller-supplied end bending stiffness at the anchor; the
keel-joint model is not carried (see ``MODULAR_BRIDGE_GAPS``).
``stress_joint_step_difference`` compares the stepped joint weight and the
tensioner target with the exact taper of
:func:`~digitalmodel.subsea.riser.ttr_stress_joint.screen_ttr_tapered_stress_joint`.
"""
from __future__ import annotations

import copy
import itertools
import math
from typing import Any

from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.subsea.riser.ttr_screening import (
    screen_ttr,
    screen_ttr_with_tensioner,
    submerged_weight_n_per_m,
)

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


BRIDGE_KEYS = ("drag_coefficient", "added_mass_coefficient", "poisson_ratio", "segment_length_m",
               "tensioner_count", "tensioner_stiffness_kn_per_m", "tensioner_radius_m",
               "tensioner_height_m", "seabed_normal_stiffness_kn_m_m2",
               "seabed_shear_stiffness_kn_m_m2")

MODULAR_BRIDGE_GAPS = (
    "static equilibrium is not run (no OrcaFlex licence); the tensioner tension is the target "
    "in the generated geometry and statics changes it by the link stiffness x top movement",
    "inner strings add weight only; their bending and axial stiffness are not carried",
    "a hydropneumatic tensioner in the case is written as caller-supplied linear springs",
    "the keel joint (spar keel guide) is not carried; without a stress joint the line is one "
    "uniform section, pinned at the seabed anchor",
    "a tapered stress joint is written as stepped sections at the taper wall of each section "
    "midpoint, so its weight and stiffness differ from the linear taper of the screen by the "
    "step approximation (stress_joint_step_difference reports the weight and top-tension "
    "difference, c2 Lj^3 / (12 n^2)); the wellhead end stiffness is a caller input, not a clamp",
    "a distributed current load has no OrcaFlex equivalent here; only zero current is written",
)


STRESS_JOINT_KEYS = ("length_m", "base_wall_thickness_m", "section_count",
                     "wellhead_bending_stiffness_kn_m_per_rad")


def _line_type(name: str, od: float, bore: float, riser: dict[str, Any],
               b: dict[str, Any]) -> dict[str, Any]:
    """One steel line type of outer diameter ``od`` and its screen submerged weight (N/m)."""
    rho_s, rho_c, e = (riser["steel_density_kg_m3"], riser["contents_density_kg_m3"],
                       riser["youngs_modulus_pa"])
    casing = math.pi / 4.0 * (od**2 - bore**2)
    inner = sum(math.pi / 4.0 * (d**2 - (d - 2.0 * t) ** 2) for d, t in riser["inner_strings"])
    mass_kg_m = rho_s * (casing + inner) - rho_c * inner
    if mass_kg_m < 0:
        raise ValueError("equivalent line mass is negative: the contents mass the inner strings displace exceeds the steel mass")
    ei = e * math.pi / 64.0 * (od**4 - bore**4)
    nu = b["poisson_ratio"]
    wall = (od - bore) / 2.0
    return {
        "name": name,
        "description": f"TTR {'casing' if name == 'ttr_casing' else 'stress joint'} "
                       f"OD {od:.4f} m, wall {wall * 1000:.3f} mm",
        "outer_diameter": od, "inner_diameter": bore,
        "mass_per_length": mass_kg_m / 1000.0,
        "bending_stiffness": ei / 1000.0,
        "axial_stiffness": e * casing / 1000.0,
        "torsional_stiffness": ei / (1.0 + nu) / 1000.0,
        "poisson_ratio": nu,
        "drag_coefficient": b["drag_coefficient"],
        "added_mass_coefficient": b["added_mass_coefficient"],
    }


def _stress_joint(joint: dict[str, Any], length: float, wall: float) -> dict[str, Any]:
    j = _require("stress_joint", joint, STRESS_JOINT_KEYS)
    lj = _number("stress_joint length_m", j["length_m"], positive=True)
    tb = _number("stress_joint base_wall_thickness_m", j["base_wall_thickness_m"], positive=True)
    k = _number("stress_joint wellhead_bending_stiffness_kn_m_per_rad",
                j["wellhead_bending_stiffness_kn_m_per_rad"])
    n = j["section_count"]
    if isinstance(n, bool) or not isinstance(n, int) or n < 1:
        raise ValueError("stress_joint section_count must be a positive integer")
    if lj >= length:
        raise ValueError(f"stress_joint length_m {lj} m must be shorter than the riser {length} m")
    if tb < wall:
        raise ValueError(f"stress_joint base wall {tb} m is below the riser wall {wall} m")
    if k < 0:
        raise ValueError("stress_joint wellhead_bending_stiffness_kn_m_per_rad must not be negative")
    return {"length_m": lj, "base_wall_thickness_m": tb, "section_count": n,
            "wellhead_bending_stiffness_kn_m_per_rad": k}


def _joint_steps(joint: dict[str, Any], wall: float) -> list[tuple[int, float, float]]:
    """Stepped joint sections ``(k, wall, length)`` from the joint top (k = n) to the wellhead (k = 1)."""
    n, lj, tb = joint["section_count"], joint["length_m"], joint["base_wall_thickness_m"]
    return [(k, tb + (wall - tb) * (k - 0.5) / n, lj / n) for k in range(n, 0, -1)]


def _densities(case: dict[str, Any]) -> dict[str, Any]:
    riser = case["structure"]["riser"]
    return dict(inner_strings=[tuple(x) for x in riser["inner_strings"]],
                steel_density_kg_m3=riser["steel_density_kg_m3"],
                contents_density_kg_m3=riser["contents_density_kg_m3"],
                seawater_density_kg_m3=case["environment"]["seawater_density_kg_m3"])


def _written_weight_n(case: dict[str, Any], joint: dict[str, Any] | None) -> float:
    """Submerged weight [N] of the sections ``to_modular_spec`` writes: ``sum(w_i L_i)``."""
    riser, length = case["structure"]["riser"], case["structure"]["length_m"]
    od, wall = riser["outer_diameter_m"], riser["wall_thickness_m"]
    bore, dens = od - 2.0 * wall, _densities(case)
    uniform = length if joint is None else length - joint["length_m"]
    weight = submerged_weight_n_per_m(outer_diameter_m=od, wall_thickness_m=wall, **dens) * uniform
    for _, t, step in ([] if joint is None else _joint_steps(joint, wall)):
        weight += submerged_weight_n_per_m(
            outer_diameter_m=bore + 2.0 * t, wall_thickness_m=t, **dens) * step
    return weight


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any],
                    stress_joint: dict[str, Any] | None = None) -> dict[str, Any]:
    """Write one TTR case spec as a modular-generator ``ProjectInputSpec`` dict.

    Units out are OrcaFlex units: m, te, kN. The line type mass per length
    is ``rho_s (A_casing + A_inner) - rho_c A_inner`` so that OrcaFlex, which
    adds ``rho_c`` over the whole bore, carries the screen's submerged weight
    ``w_s``. ``EA = E A_casing``, ``EI = E pi (OD^4 - ID^4) / 64`` and
    ``GJ = EI / (1 + nu)``. The tensioner target vertical tension is
    ``TF w_s L`` (the nominal tension factor for a tensioner case).

    Args:
        case: A case from :func:`ttr_case`.
        bridge: Every key of ``BRIDGE_KEYS``: line drag and added-mass
            coefficients, Poisson ratio, segment length (m), tensioner unit
            count, stiffness per unit (kN/m), plan radius (m) and height of
            the vessel points above the riser top (m), seabed normal and
            shear stiffness (kN/m/m2). No value is defaulted.
        stress_joint: Optional tapered stress joint at the wellhead, every
            key of ``STRESS_JOINT_KEYS``: joint length (m), wall at the
            wellhead (m, at least the riser wall), number of stepped
            sections, and the end bending stiffness at the anchor
            (kN.m/rad). The bore is the riser bore; section ``k`` (1 at the
            wellhead) spans ``z`` in ``[(k-1) Lj/n, k Lj/n]`` at the taper
            wall of its midpoint. The tensioner target is then
            ``TF sum(w_i L_i)`` over the written sections.

    Raises:
        ValueError: A bridge key is missing or unknown, or the case holds a
            non-zero distributed current load, or a stress-joint input is
            missing, unknown or out of range.
    """
    validate_case_spec(case)
    b = _require("bridge", bridge, BRIDGE_KEYS)
    for key in BRIDGE_KEYS:
        if key != "tensioner_count":
            _number(key, b[key])
    count = b["tensioner_count"]
    if isinstance(count, bool) or not isinstance(count, int) or count < 1:
        raise ValueError("tensioner_count must be a positive integer")
    s, env, lc = case["structure"], case["environment"], case["load_case"]
    if env["current_load_n_per_m"] != 0:
        raise ValueError("current_load_n_per_m is not zero: a distributed current load has no "
                         "modular-generator equivalent; give a zero-current case")
    riser = s["riser"]
    od, wall = riser["outer_diameter_m"], riser["wall_thickness_m"]
    bore = od - 2.0 * wall
    length, top_z, offset = s["length_m"], s["top_elevation_m"], lc["top_offset_m"]
    casing_type = _line_type("ttr_casing", od, bore, riser, b)
    line_types = [casing_type]
    joint = None if stress_joint is None else _stress_joint(stress_joint, length, wall)
    uniform = length if joint is None else length - joint["length_m"]
    sections = [{"line_type": "ttr_casing", "length": uniform,
                 "segment_length": min(b["segment_length_m"], uniform)}]
    weight_n = _written_weight_n(case, joint)
    end_b = {"type": "anchor", "position": [0.0, 0.0, 0.0], "declination": 180}
    if joint is not None:
        for k, t, step in _joint_steps(joint, wall):
            name = f"ttr_stress_joint_{k}"
            lt = _line_type(name, bore + 2.0 * t, bore, riser, b)
            line_types.append(lt)
            sections.append({"line_type": name, "length": step,
                             "segment_length": min(b["segment_length_m"], step)})
        end_b["bending_stiffness"] = joint["wellhead_bending_stiffness_kn_m_per_rad"]
    return {
        "metadata": {"name": case["case_id"],
                     "description": f"Top-tensioned riser on a {s['host_type']} host",
                     "structure": "riser", "operation": "production",
                     "project": "TTR case specs (#7292)", "version": "1.0"},
        "environment": {
            "water": {"depth": env["water_depth_m"],
                      "density": env["seawater_density_kg_m3"] / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": b["seabed_normal_stiffness_kn_m_m2"],
                                     "shear": b["seabed_shear_stiffness_kn_m_m2"]}},
            "current": {"speed": 0, "direction": 0},
            "wind": {"speed": 0, "direction": 0},
        },
        "riser": {
            "vessel": {"name": "Host", "type_name": "Vessel Type1",
                       "position": [offset, 0.0, 0.0], "orientation": [0, 0, 0],
                       "primary_motion": "None", "superimposed_motion": "None",
                       "included_in_statics": "None"},
            "line_types": line_types,
            "lines": [{
                "name": "TTR",
                "configuration": "free_hanging",
                "end_a": {"type": "free", "position": [offset, 0.0, top_z], "declination": 180},
                "end_b": end_b,
                "sections": sections,
                "contents": {"density": riser["contents_density_kg_m3"] / 1000.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
            }],
            "tensioners": [{
                "name": "Tensioner", "line": "TTR", "count": count,
                "total_tension": lc["tension_factor"] * weight_n / 1000.0,
                "stiffness": b["tensioner_stiffness_kn_per_m"], "damping": 0,
                "radius": b["tensioner_radius_m"],
                "vessel_z": top_z + b["tensioner_height_m"],
                "start_angle": 45,
            }],
        },
    }


def stress_joint_step_difference(case: dict[str, Any], *,
                                 stress_joint: dict[str, Any]) -> dict[str, Any]:
    """Stepped stress joint of :func:`to_modular_spec` against the tapered screen.

    The bridge writes the linear taper as ``section_count`` sections at the
    taper wall of each midpoint, so its line weight is the midpoint rule
    ``sum(w_i L_i)``. :func:`~digitalmodel.subsea.riser.ttr_stress_joint.screen_ttr_tapered_stress_joint`
    integrates the joint weight exactly. Because ``w_s`` is quadratic in ``z``
    along the joint, the weight difference (screen minus written) is
    ``c2 Lj^3 / (12 n^2)``, with ``c2`` the second-order coefficient of
    ``w_s(z)``; it falls by four for each doubling of ``n``. The top-tension
    difference is the case tension factor times the weight difference.

    Args:
        case: A case from :func:`ttr_case` (zero or non-zero current; only
            weights and the tension factor are compared).
        stress_joint: The same mapping passed to :func:`to_modular_spec`.

    Returns:
        ``section_count``, ``written_weight_n``, ``screen_weight_n``,
        ``weight_difference_n``, ``relative_difference`` (of the weight),
        ``written_top_tension_n``, ``screen_top_tension_n`` and
        ``top_tension_difference_n`` (N).

    Raises:
        ValueError: A stress-joint input is missing, unknown or out of range,
            or the screen rejects the case.
    """
    from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

    validate_case_spec(case)
    s, env, lc = case["structure"], case["environment"], case["load_case"]
    riser, crit = s["riser"], case["analysis"]["criteria"]
    joint = _stress_joint(stress_joint, s["length_m"], riser["wall_thickness_m"])
    screen = screen_ttr_tapered_stress_joint(
        length_m=s["length_m"], outer_diameter_m=riser["outer_diameter_m"],
        wall_thickness_m=riser["wall_thickness_m"], youngs_modulus_pa=riser["youngs_modulus_pa"],
        top_offset_m=lc["top_offset_m"], current_load_n_per_m=env["current_load_n_per_m"],
        minimum_tension_factor=crit["minimum_tension_factor"],
        stroke_capacity_m=crit["stroke_capacity_m"],
        stress_joint_length_m=joint["length_m"],
        stress_joint_base_wall_thickness_m=joint["base_wall_thickness_m"],
        tension_factor=lc["tension_factor"], **_densities(case))
    written = _written_weight_n(case, joint)
    exact = screen.total_submerged_weight_n
    tf = lc["tension_factor"]
    return {
        "section_count": joint["section_count"],
        "written_weight_n": written,
        "screen_weight_n": exact,
        "weight_difference_n": exact - written,
        "relative_difference": (exact - written) / exact,
        "written_top_tension_n": tf * written,
        "screen_top_tension_n": screen.top_tension_n,
        "top_tension_difference_n": screen.top_tension_n - tf * written,
    }
