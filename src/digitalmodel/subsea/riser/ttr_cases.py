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
mean water level; it is worked out each time a case is run, not stored, so a
spec varied on either with the ``case_spec`` expanders screens its own riser.
Every value is checked with :mod:`digitalmodel.common.validate` when the case
is written and again when it is run.

``to_modular_spec`` writes one case as a modular-generator
``ProjectInputSpec`` dictionary (m, te, kN): a steel line type, a
vertical line from a seabed anchor to a free top at the host offset, and the
top tension as linear tensioner links (#3976) whose vertical tension in the
generated geometry is ``TF`` times the written line weight. Line hydrodynamics, mesh, tensioner
layout and seabed stiffness are caller inputs. An optional tapered stress
joint at the wellhead (as in :mod:`.ttr_stress_joint`) is written as stepped
line sections with a caller-supplied end bending stiffness at the anchor. An
optional spar keel guide (as in :mod:`.ttr_keel`) is written as four horizontal
linear spring/damper links of caller-supplied lateral stiffness from the host
to the riser node at the keel; see ``MODULAR_BRIDGE_GAPS`` for what is not
carried.
``stress_joint_step_difference`` compares the stepped joint weight and the
tensioner target with the exact taper of
:func:`~digitalmodel.subsea.riser.ttr_stress_joint.screen_ttr_tapered_stress_joint`.
"""
from __future__ import annotations

import copy
import hashlib
import itertools
import json
import math
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.subsea.riser.ttr_screening import (
    ROD_MOTION_ON_RISER_DOWN,
    STANDARD_GRAVITY,
    screen_ttr,
    screen_ttr_with_tensioner,
    submerged_weight_n_per_m,
)

HOST_TYPES = ("spar", "tlp")
RISER_KEYS = ("outer_diameter_m", "wall_thickness_m", "inner_strings", "steel_density_kg_m3",
              "youngs_modulus_pa", "contents_density_kg_m3")
CRITERIA_KEYS = ("minimum_tension_factor", "stroke_capacity_m")
TENSIONER_KEYS = ("arrangement", "nominal_gas_pressure_pa", "gas_volume_m3", "polytropic_exponent")
# A stored ``structure.length_m`` (specs written before the after-merge read of
# #7440) must equal water depth + top elevation to this relative tolerance.
LENGTH_REL_TOL = 1e-12


def _require(name: str, mapping: Any, keys: tuple[str, ...]) -> dict[str, Any]:
    if not isinstance(mapping, dict):
        raise ValueError(f"{name} must be a mapping")
    missing = [k for k in keys if k not in mapping]
    extra = sorted(set(mapping) - set(keys))
    if missing or extra:
        raise ValueError(f"{name}: missing {missing}, unknown {extra}; no value is defaulted")
    return copy.deepcopy(mapping)


def _count(name: str, value: Any) -> int:
    """A positive whole count: a Python or NumPy integer (not bool, not timedelta64)."""
    try:
        validate.positive(name, value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name} must be a positive integer, got {value!r}") from exc
    if not isinstance(value, (int, np.integer)):
        raise ValueError(f"{name} must be a positive integer, got {value!r}")
    return int(value)


def _inner_strings(value: Any) -> list[list[float]]:
    """(OD, wall) pairs in m, each finite and positive; an empty sequence means none."""
    pairs = validate.finite_values("inner_strings", value)
    if pairs.shape == (0,):
        return []
    if pairs.ndim != 2 or pairs.shape[1] != 2:
        raise ValueError(f"inner_strings must be (OD, wall) pairs in m, got shape {pairs.shape}")
    if (pairs <= 0).any():
        raise ValueError("inner_strings OD and wall must be finite and positive")
    return pairs.tolist()


def _riser(riser: Any) -> dict[str, Any]:
    r = _require("riser", riser, RISER_KEYS)
    out = {k: validate.positive(k, r[k]) for k in
           ("outer_diameter_m", "wall_thickness_m", "steel_density_kg_m3", "youngs_modulus_pa")}
    out["contents_density_kg_m3"] = validate.non_negative(
        "contents_density_kg_m3", r["contents_density_kg_m3"])
    out["inner_strings"] = _inner_strings(r["inner_strings"])
    return {k: out[k] for k in RISER_KEYS}


def _criteria(criteria: Any) -> dict[str, float]:
    c = _require("criteria", criteria, CRITERIA_KEYS)
    return {k: validate.positive(k, c[k]) for k in CRITERIA_KEYS}


def _tensioner(tensioner: Any) -> dict[str, Any]:
    t = _require("tensioner", tensioner, TENSIONER_KEYS)
    arrangement = t["arrangement"]
    if not isinstance(arrangement, str) or arrangement not in ROD_MOTION_ON_RISER_DOWN:
        raise ValueError(f"arrangement must be one of {tuple(ROD_MOTION_ON_RISER_DOWN)}, "
                         f"got {arrangement!r}")
    return {"arrangement": arrangement,
            **{k: validate.positive(k, t[k]) for k in TENSIONER_KEYS[1:]}}


def _checked(case: Any) -> dict[str, Any]:
    """Check every value of a TTR case spec and return them as SI floats.

    The riser length is worked out here, as water depth plus top elevation, so
    a spec varied by :func:`~digitalmodel.parametrics.case_spec.full_factorial`
    or ``latin_hypercube`` on ``environment.water_depth_m`` or
    ``structure.top_elevation_m`` screens its own riser. A spec that still
    stores ``structure.length_m`` is refused unless that length agrees.
    """
    validate_case_spec(case)
    try:
        s, env, lc = case["structure"], case["environment"], case["load_case"]
        host_type, elevation_in = s["host_type"], s["top_elevation_m"]
        riser_in, criteria_in = s["riser"], case["analysis"]["criteria"]
        depth_in, rho_in = env["water_depth_m"], env["seawater_density_kg_m3"]
        current_in, tf_in, offset_in = env["current_load_n_per_m"], lc["tension_factor"], lc["top_offset_m"]
    except (KeyError, TypeError) as exc:
        raise ValueError(f"not a TTR case spec: no {exc}") from None
    if not isinstance(host_type, str) or host_type not in HOST_TYPES:
        raise ValueError(f"host_type must be one of {HOST_TYPES}, got {host_type!r}")
    depth = validate.positive("water_depth_m", depth_in)
    elevation = validate.finite("top_elevation_m", elevation_in)
    length = depth + elevation
    if not length > 0:
        raise ValueError("riser length (water depth + top elevation) must be positive")
    if "length_m" in s:
        stored = validate.positive("structure.length_m", s["length_m"])
        if not math.isclose(stored, length, rel_tol=LENGTH_REL_TOL, abs_tol=0.0):
            raise ValueError(
                f"structure.length_m {stored!r} m is not water_depth_m + top_elevation_m = "
                f"{length!r} m; remove length_m: the length is worked out from the depth and elevation")
    c = {
        "case_id": case["case_id"], "host_type": host_type, "water_depth_m": depth,
        "top_elevation_m": elevation, "length_m": length,
        "seawater_density_kg_m3": validate.positive("seawater_density_kg_m3", rho_in),
        "current_load_n_per_m": validate.finite("current_load_n_per_m", current_in),
        "tension_factor": validate.positive("tension_factor", tf_in),
        # -0.0 and 0.0 are the same offset; keep one so the case ids agree.
        "top_offset_m": validate.finite("top_offset_m", offset_in) + 0.0,
        "riser": _riser(riser_in), "criteria": _criteria(criteria_in),
        "tensioner": None, "host_set_down_m": None, "elastic_stretch": False,
    }
    if ("tensioner" in s) != ("host_set_down_m" in lc):
        raise ValueError("give host_set_down_m exactly when a tensioner is given; no value is defaulted")
    elastic = lc.get("elastic_stretch", False)
    if not isinstance(elastic, bool):
        raise ValueError("elastic_stretch must be True or False")
    if elastic and "tensioner" not in s:
        raise ValueError("elastic_stretch needs a tensioner: the plain screen holds the top tension fixed")
    if "tensioner" in s:
        c["tensioner"] = _tensioner(s["tensioner"])
        c["host_set_down_m"] = validate.finite("host_set_down_m", lc["host_set_down_m"])
        c["elastic_stretch"] = elastic
    return c


def _generated_id(host_type: str, depth: float, tf: float, offset: float) -> str:
    """Readable ``:g`` values plus a hash of the exact ones, so 1.25 and 1.2500001 differ."""
    exact = hashlib.sha256(json.dumps([depth, tf, offset]).encode()).hexdigest()[:8]
    def g(v: float) -> str:
        return f"{v:g}".replace("+", "")
    return f"ttr-{host_type}-wd{g(depth)}-tf{g(tf)}-x{g(offset)}-{exact}"


def ttr_case(*, host_type: str, water_depth_m: float, top_elevation_m: float,
             seawater_density_kg_m3: float, tension_factor: float, top_offset_m: float,
             current_load_n_per_m: float, riser: dict[str, Any], criteria: dict[str, Any],
             basis: str, basis_status: str = "synthetic",
             case_id: str | None = None, tensioner: dict[str, Any] | None = None,
             host_set_down_m: float | None = None,
             elastic_stretch: bool = False) -> dict[str, Any]:
    """Write one TTR as a solver-neutral case spec.

    Accepted domain (each value a Python or NumPy real scalar, checked with
    :mod:`digitalmodel.common.validate`; booleans, NaN, infinities, None,
    complex, time values, masked entries and text are refused):
    ``water_depth_m``, ``seawater_density_kg_m3``, ``tension_factor`` and, in
    ``riser``, the OD, wall, steel density and Young's modulus, and both
    ``criteria`` are finite and positive; ``contents_density_kg_m3`` is finite
    and non-negative; ``top_elevation_m``, ``top_offset_m``,
    ``current_load_n_per_m`` and ``host_set_down_m`` are finite, with
    ``water_depth_m + top_elevation_m > 0``; ``inner_strings`` is a sequence or
    array of finite positive (OD, wall) pairs (empty for none); the tensioner
    gas pressure, volume and polytropic exponent are finite and positive.

    The riser length is not stored: :func:`run_ttr_case` works it out as
    ``water_depth_m + top_elevation_m``, so either may be varied with the
    ``case_spec`` expanders.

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
    if not isinstance(host_type, str) or host_type not in HOST_TYPES:
        raise ValueError(f"host_type must be one of {HOST_TYPES}, got {host_type!r}")
    if not isinstance(basis, str) or not basis.strip():
        raise ValueError("basis must name the source of the inputs")
    if (tensioner is None) != (host_set_down_m is None):
        raise ValueError("give host_set_down_m exactly when a tensioner is given; no value is defaulted")
    if not isinstance(elastic_stretch, bool):
        raise ValueError("elastic_stretch must be True or False")
    if elastic_stretch and tensioner is None:
        raise ValueError("elastic_stretch needs a tensioner: the plain screen holds the top tension fixed")
    spec = {
        "case_id": case_id or "ttr",
        "basis": {"status": basis_status, "statement": basis},
        "structure": {"type": "top_tensioned_riser", "host_type": host_type,
                      "top_elevation_m": top_elevation_m, "riser": riser},
        "line_types": [],
        "environment": {"water_depth_m": water_depth_m,
                        "seawater_density_kg_m3": seawater_density_kg_m3,
                        "current_load_n_per_m": current_load_n_per_m},
        "soil": {"type": "not established", "status": "wellhead modelled as pinned"},
        "load_case": {"name": "ttr-static", "type": "static", "tension_factor": tension_factor,
                      "top_offset_m": top_offset_m},
        "analysis": {"solver": "digitalmodel.subsea.riser.ttr_screening",
                     "criteria": criteria},
    }
    if tensioner is not None:
        spec["structure"]["tensioner"] = tensioner
        spec["load_case"]["host_set_down_m"] = host_set_down_m
        spec["load_case"]["elastic_stretch"] = elastic_stretch
    c = _checked(spec)
    spec["case_id"] = case_id or _generated_id(
        host_type, c["water_depth_m"], c["tension_factor"], c["top_offset_m"])
    spec["structure"].update(top_elevation_m=c["top_elevation_m"], riser=c["riser"])
    spec["environment"].update({k: c[k] for k in
                                ("water_depth_m", "seawater_density_kg_m3", "current_load_n_per_m")})
    spec["load_case"].update(tension_factor=c["tension_factor"], top_offset_m=c["top_offset_m"])
    spec["analysis"]["criteria"] = c["criteria"]
    if tensioner is not None:
        spec["structure"]["tensioner"] = c["tensioner"]
        spec["load_case"]["host_set_down_m"] = c["host_set_down_m"]
    validate_case_spec(spec)
    return spec


def _axis(name: str, values: Any) -> list[float]:
    numbers = validate.finite_values(name, values)
    if numbers.ndim != 1 or numbers.size == 0:
        raise ValueError(f"{name} must be a non-empty one-dimensional sequence of numbers")
    return numbers.tolist()


def expand_ttr_matrix(*, water_depths_m: list[float], tension_factors: list[float],
                      top_offsets_m: list[float], **fixed: Any) -> list[dict[str, Any]]:
    """Every combination of water depth, tension factor and top offset, in that order.

    Each axis is a non-empty one-dimensional list, tuple or array of finite
    numbers (checked with ``validate.finite_values``); each case is then
    checked by :func:`ttr_case`. ``case_id`` is generated per case, so it may
    not be fixed.
    """
    if "case_id" in fixed:
        raise ValueError("case_id is generated for each case; it cannot be fixed for a matrix")
    axes = [_axis("water_depths_m", water_depths_m), _axis("tension_factors", tension_factors),
            _axis("top_offsets_m", top_offsets_m)]
    cases = [ttr_case(water_depth_m=d, tension_factor=tf, top_offset_m=x, **fixed)
             for d, tf, x in itertools.product(*axes)]
    if len({c["case_id"] for c in cases}) != len(cases):
        raise ValueError("repeated inputs give duplicate cases")
    return cases


def _common(c: dict[str, Any]) -> dict[str, Any]:
    riser, crit = c["riser"], c["criteria"]
    return dict(
        length_m=c["length_m"], outer_diameter_m=riser["outer_diameter_m"],
        wall_thickness_m=riser["wall_thickness_m"],
        inner_strings=[tuple(x) for x in riser["inner_strings"]],
        steel_density_kg_m3=riser["steel_density_kg_m3"],
        youngs_modulus_pa=riser["youngs_modulus_pa"],
        contents_density_kg_m3=riser["contents_density_kg_m3"],
        seawater_density_kg_m3=c["seawater_density_kg_m3"],
        top_offset_m=c["top_offset_m"], current_load_n_per_m=c["current_load_n_per_m"],
        minimum_tension_factor=crit["minimum_tension_factor"],
        stroke_capacity_m=crit["stroke_capacity_m"])


def run_ttr_case(case: dict[str, Any]) -> dict[str, Any]:
    """Screen one case spec; returns the static screen values and named gaps.

    Every value is checked as in :func:`ttr_case`, so a spec edited or varied
    after it was written is checked again. The riser length is
    ``environment.water_depth_m + structure.top_elevation_m``. Only the wet
    length displaces water. The immersed weight per metre must be positive
    so tension increases from the wellhead through the waterline. The uniform
    beam interpolates tension linearly between the resulting end loads.
    """
    c = _checked(case)
    common = _common(c)
    wet_weight = submerged_weight_n_per_m(
        outer_diameter_m=common["outer_diameter_m"],
        wall_thickness_m=common["wall_thickness_m"], **_densities(c))
    if wet_weight <= 0:
        raise ValueError(f"submerged weight {wet_weight:.3f} N/m is not positive")
    # The uniform screen uses linear tension between the ends. Average
    # displacement over the length to preserve both end forces, including
    # for the gas spring. Report the actual immersed unit weight below.
    wet_fraction = min(1.0, c["water_depth_m"] / c["length_m"])
    common["seawater_density_kg_m3"] *= wet_fraction
    tensioned = None
    if c["tensioner"] is not None:
        tensioned = screen_ttr_with_tensioner(
            **common, **c["tensioner"], nominal_tension_factor=c["tension_factor"],
            host_set_down_m=c["host_set_down_m"], elastic_stretch=c["elastic_stretch"])
        r = tensioned.screen
    else:
        r = screen_ttr(**common, tension_factor=c["tension_factor"])
    out = {
        "case_id": c["case_id"],
        "submerged_weight_n_per_m": wet_weight,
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
    "a spar keel guide uses four spring/damper links with no preload in the centred, level "
    "reference geometry. A clearance table on each link covers lengths 0 to 2 r and matches "
    "the radial guide along each axis up to the anchor. Off axis the contact boundaries are "
    "circular arcs about the anchors. A square is a small-displacement approximation. "
    "A hinged keel joint (keel_joint_rotational_stiffness_kn_m_per_rad) is written as two lines, "
    "TTR and TTR_Lower, joined at the keel node by a line connection of that end bending "
    "stiffness, whose zero-moment direction is the upper line's End B axis (declination 0, "
    "assumed: not checked in OrcaFlex); without the key the line is continuous through the keel; "
    "friction, hull pitch and the keel-joint taper are not carried",
    "without a stress joint the casing is uniform and pinned at the seabed anchor",
    "a tapered stress joint is written as stepped sections at the taper wall of each section "
    "midpoint, so its weight and stiffness differ from the linear taper of the screen by the "
    "step approximation (stress_joint_step_difference reports the weight and top-tension "
    "difference, c2 Lj^3 / (12 n^2)); the wellhead end stiffness is a caller input, not a clamp",
    "a distributed current load has no OrcaFlex equivalent here; only zero current is written",
)


KEEL_GUIDE_KEYS = ("elevation_m", "lateral_stiffness_kn_per_m", "link_length_m")
#: Optional keel-guide key: radial gap between riser and guide (m), as
#: ``guide_clearance_m`` of :func:`~digitalmodel.subsea.riser.ttr_keel_spring.solve_ttr_keel_spring`.
#: Optional keel-guide key: rotational stiffness of a hinged keel joint (kN.m/rad),
#: ``keel_joint_rotational_stiffness_nm_per_rad / 1000`` of ``solve_ttr_keel_spring``
#: with ``keel_joint="hinge"``; zero is the free joint.
KEEL_GUIDE_OPTIONAL_KEYS = ("clearance_m", "keel_joint_rotational_stiffness_kn_m_per_rad")
#: Name of the line below a hinged keel joint.
KEEL_LOWER_LINE = "TTR_Lower"
#: Plan angles [deg] of the keel-guide links, in vessel axes; opposed pairs on x and y.
KEEL_GUIDE_ANGLES_DEG = (0.0, 90.0, 180.0, 270.0)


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
    lj = validate.positive("stress_joint length_m", j["length_m"])
    tb = validate.positive("stress_joint base_wall_thickness_m", j["base_wall_thickness_m"])
    k = validate.finite("stress_joint wellhead_bending_stiffness_kn_m_per_rad",
                        j["wellhead_bending_stiffness_kn_m_per_rad"])
    n = _count("stress_joint section_count", j["section_count"])
    if lj >= length:
        raise ValueError(f"stress_joint length_m {lj} m must be shorter than the riser {length} m")
    if tb < wall:
        raise ValueError(f"stress_joint base wall {tb} m is below the riser wall {wall} m")
    if k < 0:
        raise ValueError("stress_joint wellhead_bending_stiffness_kn_m_per_rad must not be negative")
    return {"length_m": lj, "base_wall_thickness_m": tb, "section_count": n,
            "wellhead_bending_stiffness_kn_m_per_rad": k}


def _keel_guide(guide: dict[str, Any], c: dict[str, Any],
                joint: dict[str, Any] | None) -> dict[str, Any]:
    given = guide
    if isinstance(guide, dict):
        given = {k: v for k, v in guide.items() if k not in KEEL_GUIDE_OPTIONAL_KEYS}
    g = _require("keel_guide", given, KEEL_GUIDE_KEYS)
    if c["host_type"] != "spar":
        raise ValueError(f"a keel guide is a spar hull support; host_type is {c['host_type']!r}")
    zk = validate.positive("keel_guide elevation_m", g["elevation_m"])
    k = validate.positive("keel_guide lateral_stiffness_kn_per_m", g["lateral_stiffness_kn_per_m"])
    r = validate.positive("keel_guide link_length_m", g["link_length_m"])
    if not zk < c["water_depth_m"]:
        raise ValueError(f"keel_guide elevation_m {zk} m above the wellhead must be below mean "
                         f"water level (water depth {c['water_depth_m']} m)")
    if zk > c["length_m"]:
        raise ValueError(f"keel_guide elevation_m {zk} m exceeds riser length {c['length_m']} m")
    if joint is not None and not zk > joint["length_m"]:
        raise ValueError(f"keel_guide elevation_m {zk} m must be above the stress joint top "
                         f"({joint['length_m']} m)")
    out = {"elevation_m": zk, "lateral_stiffness_kn_per_m": k, "link_length_m": r}
    if "clearance_m" in guide:
        gap = validate.non_negative("keel_guide clearance_m", guide["clearance_m"])
        if not gap < r:
            raise ValueError(f"keel_guide clearance_m {gap} m must be less than the link "
                             f"length {r} m")
        out["clearance_m"] = gap
    key = "keel_joint_rotational_stiffness_kn_m_per_rad"
    if key in guide:
        if zk == c["length_m"]:
            raise ValueError("keel_guide elevation_m must leave an upper span for a hinge")
        out[key] = validate.non_negative(f"keel_guide {key}", guide[key])
    return out


def _keel_guide_links(guide: dict[str, Any], c: dict[str, Any]) -> list[dict[str, Any]]:
    """Four spring/damper links, host (vessel axes) to the riser node at the keel."""
    r, zk = guide["link_length_m"], guide["elevation_m"]
    links = []
    for i, deg in enumerate(KEEL_GUIDE_ANGLES_DEG, start=1):
        a = math.radians(deg)
        # Snap the cosine and sine of the right angles so opposed links mirror exactly.
        x, y = round(math.cos(a), 12) * r + 0.0, round(math.sin(a), 12) * r + 0.0
        links.append({
            "name": f"KeelGuide_{i}", "link_type": "spring_damper",
            "connections": [
                {"object_name": "Host", "x": x, "y": y, "z": zk - c["water_depth_m"]},
                {"object_name": "TTR", "x": 0.0, "y": 0.0, "z": c["length_m"] - zk,
                 "z_relative_to": "End A"},
            ],
            "damping": 0,
        })
        if "clearance_m" in guide:
            # Dead band of the radial gap c: no tension from r - c to 2 r (riser
            # within c of the host point, or moving away from this link), then a
            # compression of slope K. Only the link towards the motion acts, so a
            # pair gives K max(|u| - c, 0), the solve_ttr_keel_spring guide force.
            k, gap = guide["lateral_stiffness_kn_per_m"], guide["clearance_m"]
            links[-1]["length_tension"] = [[0.0, -k * (r - gap)], [r - gap, 0.0],
                                           [2.0 * r, 0.0]]
        else:
            links[-1]["unstretched_length"] = r
            # Two opposed links act in each horizontal direction.
            links[-1]["stiffness"] = guide["lateral_stiffness_kn_per_m"] / 2.0
    return links


def _joint_steps(joint: dict[str, Any], wall: float) -> list[tuple[int, float, float]]:
    """Stepped joint sections ``(k, wall, length)`` from the joint top (k = n) to the wellhead (k = 1)."""
    n, lj, tb = joint["section_count"], joint["length_m"], joint["base_wall_thickness_m"]
    return [(k, tb + (wall - tb) * (k - 0.5) / n, lj / n) for k in range(n, 0, -1)]


def _densities(c: dict[str, Any]) -> dict[str, Any]:
    riser = c["riser"]
    return dict(inner_strings=[tuple(x) for x in riser["inner_strings"]],
                steel_density_kg_m3=riser["steel_density_kg_m3"],
                contents_density_kg_m3=riser["contents_density_kg_m3"],
                seawater_density_kg_m3=c["seawater_density_kg_m3"])


def _written_weight_n(c: dict[str, Any], joint: dict[str, Any] | None) -> float:
    """Submerged weight [N] of the sections ``to_modular_spec`` writes: ``sum(w_i L_i)``."""
    riser, length = c["riser"], c["length_m"]
    od, wall = riser["outer_diameter_m"], riser["wall_thickness_m"]
    bore, dens = od - 2.0 * wall, _densities(c)
    uniform = length if joint is None else length - joint["length_m"]

    def section_weight(diameter, thickness, section_length, top):
        wet_weight = submerged_weight_n_per_m(
            outer_diameter_m=diameter, wall_thickness_m=thickness, **dens)
        dry = min(section_length, max(0.0, top - c["water_depth_m"]))
        displacement = c["seawater_density_kg_m3"] * STANDARD_GRAVITY * math.pi * diameter**2 / 4
        return wet_weight * section_length + displacement * dry

    weight = section_weight(od, wall, uniform, length)
    if joint is not None:
        for k, t, step in _joint_steps(joint, wall):
            weight += section_weight(bore + 2 * t, t, step, k * step)
    return weight


def to_modular_spec(case: dict[str, Any], *, bridge: dict[str, Any],
                    stress_joint: dict[str, Any] | None = None,
                    keel_guide: dict[str, Any] | None = None) -> dict[str, Any]:
    """Write one TTR case spec as a modular-generator ``ProjectInputSpec`` dict.

    Units out are OrcaFlex units: m, te, kN. The line type mass per length
    is ``rho_s (A_casing + A_inner) - rho_c A_inner`` so that OrcaFlex, which
    adds ``rho_c`` over the whole bore, carries the screen's submerged weight
    ``w_s``. ``EA = E A_casing``, ``EI = E pi (OD^4 - ID^4) / 64`` and
    ``GJ = EI / (1 + nu)``. The tensioner target vertical tension is
    ``TF`` times weight with buoyancy only below mean water level (the nominal tension factor for a tensioner case).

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
        keel_guide: Optional keel guide of a spar host, every key of
            ``KEEL_GUIDE_KEYS``: guide elevation above the wellhead ``z_k``
            (m, as ``keel_elevation_m`` of
            :func:`~digitalmodel.subsea.riser.ttr_keel.screen_ttr_keel_guide`),
            lateral stiffness of the guide in each horizontal direction
            (kN/m) and the plan length of each link (m). It is written as
            links ``KeelGuide_1..4`` at the plan angles
            ``KEEL_GUIDE_ANGLES_DEG``, from the host at ``z_k - water depth``
            in vessel axes to the riser node at arc length ``L - z_k`` from
            End A. A section boundary fixes that node even between nominal
            mesh points. In the centred, level reference geometry each
            linear link is unstretched. Offset or deformation can load it.
            Each linear link has half the lateral stiffness, so an opposed
            pair gives the specified stiffness at the centre. The optional key
            ``clearance_m`` (finite, at least zero and less than the link
            length) is the radial gap ``c`` of
            :func:`~digitalmodel.subsea.riser.ttr_keel_spring.solve_ttr_keel_spring`.
            Each link is then a nonlinear spring, rows
            ``[[0, -K (r - c)], [r - c, 0], [2 r, 0]]`` (m, kN): zero tension
            from ``r - c`` to ``2 r`` and a compression of slope ``K``
            below, so an opposed pair carries ``K max(|u| - c, 0)`` for an
            in-line displacement ``|u| < r``. Off axis the positive-x link
            starts to compress at ``(r - x)^2 + y^2 = (r - c)^2`` for
            level links. The other three boundaries follow by rotation.
            The optional key
            ``keel_joint_rotational_stiffness_kn_m_per_rad`` (finite, at
            least zero) writes the hinged keel joint of ``solve_ttr_keel_spring``
            (``keel_joint="hinge"``, ``k_r`` in kN.m/rad): the line is cut
            at the keel node into ``TTR`` (top to keel, End B free at the
            host centre at guide elevation) and ``TTR_Lower`` (keel to
            wellhead, every section below the keel), whose End A is a
            ``line`` connection to the End B of ``TTR`` at declination 0
            with end bending stiffness ``k_r``. Zero is the free joint.
            The links, tensioner and written weight are those of the
            continuous line.

    Accepted domain: the case is checked as in :func:`run_ttr_case` (the
    line length is water depth plus top elevation). In ``bridge`` (checked
    with :mod:`digitalmodel.common.validate`): drag and added-mass
    coefficients, tensioner stiffness and radius and both seabed stiffnesses
    are finite and non-negative; ``poisson_ratio`` is in (-1, 0.5];
    ``segment_length_m`` is finite and positive; ``tensioner_height_m`` is
    finite; ``tensioner_count`` is a positive Python or NumPy integer. In
    ``stress_joint``: length and base wall finite and positive, the end
    stiffness finite and non-negative, ``section_count`` a positive integer.
    In ``keel_guide``: required values finite and positive, elevation below
    water level, no higher than the riser top (strictly below for a hinge)
    and, with a stress joint, above the joint top.

    Raises:
        ValueError: A bridge key is missing or unknown, or the case holds a
            non-zero distributed current load, or a stress-joint input is
            missing, unknown or out of range, or a keel guide is given for a
            TLP, outside the riser, at or above mean water level, or at or
            below the stress joint top.
        TypeError: A value is not a real scalar (from ``validate``).
    """
    c = _checked(case)
    b = _require("bridge", bridge, BRIDGE_KEYS)
    for key in ("drag_coefficient", "added_mass_coefficient", "tensioner_stiffness_kn_per_m",
                "tensioner_radius_m", "seabed_normal_stiffness_kn_m_m2",
                "seabed_shear_stiffness_kn_m_m2"):
        b[key] = validate.non_negative(key, b[key])
    b["poisson_ratio"] = validate.in_range("poisson_ratio", b["poisson_ratio"], -1.0, 0.5,
                                           low_inclusive=False)
    b["segment_length_m"] = validate.positive("segment_length_m", b["segment_length_m"])
    b["tensioner_height_m"] = validate.finite("tensioner_height_m", b["tensioner_height_m"])
    count = _count("tensioner_count", b["tensioner_count"])
    if c["current_load_n_per_m"] != 0:
        raise ValueError("current_load_n_per_m is not zero: a distributed current load has no "
                         "modular-generator equivalent; give a zero-current case")
    riser = c["riser"]
    od, wall = riser["outer_diameter_m"], riser["wall_thickness_m"]
    bore = od - 2.0 * wall
    length, top_z, offset = c["length_m"], c["top_elevation_m"], c["top_offset_m"]
    casing_type = _line_type("ttr_casing", od, bore, riser, b)
    line_types = [casing_type]
    joint = None if stress_joint is None else _stress_joint(stress_joint, length, wall)
    guide = None if keel_guide is None else _keel_guide(keel_guide, c, joint)
    uniform = length if joint is None else length - joint["length_m"]
    sections = [{"line_type": "ttr_casing", "length": uniform,
                 "segment_length": min(b["segment_length_m"], uniform)}]
    weight_n = _written_weight_n(c, joint)
    end_b = {"type": "anchor", "position": [0.0, 0.0, 0.0], "declination": 180}
    hinged = guide is not None and "keel_joint_rotational_stiffness_kn_m_per_rad" in guide
    if guide is not None and guide["elevation_m"] < length:
        # A line connection snaps to a node. Put a section end at the guide.
        above = length - guide["elevation_m"]
        below = guide["elevation_m"] - (joint["length_m"] if joint else 0.0)
        sections = [{"line_type": "ttr_casing", "length": above,
                     "segment_length": min(b["segment_length_m"], above)},
                    {"line_type": "ttr_casing", "length": below,
                     "segment_length": min(b["segment_length_m"], below)}]
    if joint is not None:
        for k, t, step in _joint_steps(joint, wall):
            name = f"ttr_stress_joint_{k}"
            lt = _line_type(name, bore + 2.0 * t, bore, riser, b)
            line_types.append(lt)
            sections.append({"line_type": name, "length": step,
                             "segment_length": min(b["segment_length_m"], step)})
        end_b["bending_stiffness"] = joint["wellhead_bending_stiffness_kn_m_per_rad"]
    contents = {"density": riser["contents_density_kg_m3"] / 1000.0}
    line = {
        "name": "TTR",
        "configuration": "free_hanging",
        "end_a": {"type": "free", "position": [offset, 0.0, top_z], "declination": 180},
        "end_b": end_b,
        "sections": sections,
        "contents": contents,
        "statics_method": "Catenary",
        "statics_step2": "Full statics",
    }
    lines = [line]
    if hinged:
        zk = guide["elevation_m"]
        lower = dict(line, name=KEEL_LOWER_LINE, sections=sections[1:],
                     contents=dict(contents))
        line["sections"] = sections[:1]
        # Orcina, Object connections: the parent needs torsion to take child moments.
        stiffness = guide["keel_joint_rotational_stiffness_kn_m_per_rad"]
        line["include_torsion"] = stiffness > 0.0
        # Centre the free hinge between the opposing links before statics.
        line["end_b"] = {"type": "free",
                         "position": [offset, 0.0, zk - c["water_depth_m"]],
                         "declination": 180}
        lower["end_a"] = {
            "type": "line", "name": "TTR", "position": [0.0, 0.0, 0.0],
            "z_relative_to": "End B", "declination": 0,
            "bending_stiffness": stiffness}
        lines.append(lower)
    return {
        "metadata": {"name": case["case_id"],
                     "description": f"Top-tensioned riser on a {c['host_type']} host",
                     "structure": "riser", "operation": "production",
                     "project": "TTR case specs (#7292)", "version": "1.0"},
        "environment": {
            "water": {"depth": c["water_depth_m"],
                      "density": c["seawater_density_kg_m3"] / 1000.0},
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
            "links": [] if guide is None else _keel_guide_links(guide, c),
            "lines": lines,
            "tensioners": [{
                "name": "Tensioner", "line": "TTR", "count": count,
                "total_tension": c["tension_factor"] * weight_n / 1000.0,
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
    integrates the joint weight exactly. For a fully immersed joint, ``w_s`` is quadratic in ``z``.
    The weight difference (screen minus written) is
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
    c = _checked(case)
    joint = _stress_joint(stress_joint, c["length_m"], c["riser"]["wall_thickness_m"])
    screen = _tapered_screen(c, joint)
    written = _written_weight_n(c, joint)
    exact = screen.total_submerged_weight_n
    tf = c["tension_factor"]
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


def _tapered_screen(c: dict[str, Any], joint: dict[str, Any]):
    """:func:`screen_ttr_tapered_stress_joint` for a checked case and joint."""
    from digitalmodel.subsea.riser.ttr_stress_joint import screen_ttr_tapered_stress_joint

    riser, crit = c["riser"], c["criteria"]
    return screen_ttr_tapered_stress_joint(
        length_m=c["length_m"], outer_diameter_m=riser["outer_diameter_m"],
        wall_thickness_m=riser["wall_thickness_m"], youngs_modulus_pa=riser["youngs_modulus_pa"],
        top_offset_m=c["top_offset_m"], current_load_n_per_m=c["current_load_n_per_m"],
        minimum_tension_factor=crit["minimum_tension_factor"],
        stroke_capacity_m=crit["stroke_capacity_m"],
        water_depth_m=c["water_depth_m"], stress_joint_length_m=joint["length_m"],
        stress_joint_base_wall_thickness_m=joint["base_wall_thickness_m"],
        tension_factor=c["tension_factor"], **_densities(c))


#: Grid intervals per stepped section at the finer of the two stepped solves.
_STEP_NODES_PER_SECTION = 16
_STEP_MAX_INTERVALS = 200_000


def _relative(value: float, reference: float) -> float:
    """``(value - reference) / reference``; 0 when both are zero (an unloaded riser), inf when only the reference is."""
    if reference == 0.0:
        return 0.0 if value == 0.0 else math.copysign(math.inf, value)
    return (value - reference) / reference


def stress_joint_step_bending(case: dict[str, Any], *,
                              stress_joint: dict[str, Any]) -> dict[str, Any]:
    """Bending of the stepped stress joint of :func:`to_modular_spec` against the tapered screen.

    The stepped joint (``section_count`` sections at the taper wall of each
    section midpoint, each with its own ``EI`` and submerged weight) is solved
    on the beam of
    :func:`~digitalmodel.subsea.riser.ttr_stress_joint.screen_ttr_tapered_stress_joint`:
    clamped at the wellhead, pinned at the host offset, top tension
    ``TF sum(w_i L_i)`` as the bridge writes it. The bridge's wellhead end
    stiffness is not used, so that only the stepping differs from the screen.
    The stepped solve runs on two uniform grids, the finer with about
    ``16`` intervals per section, and the wellhead moment and peak joint
    bending stress are extrapolated to zero spacing at first order
    (``2 f_fine - f_coarse``). Each node uses the mean bending compliance
    ``1/EI`` over its cell, including partial sections at stiffness jumps. The
    bending stress of each section is ``|M| (OD_i / 2) / I_i`` at the grid
    nodes in it and at its two ends.

    The wellhead section has the wall ``tb + (t - tb) / (2 n)``, below the
    taper's base wall ``tb``. For a fixed wellhead moment this raises the local
    bending stress at first order in ``1 / n``. The joint peak may occur away
    from the wellhead and can be lower than the tapered peak. This is
    a representation check of the stepped joint on the same solver, not an
    independent validation; the bridge's OrcaFlex statics are not run.

    Args:
        case: A case from :func:`ttr_case`.
        stress_joint: The same mapping passed to :func:`to_modular_spec`.

    Returns:
        ``section_count``; ``stepped_base_moment_nm``, ``screen_base_moment_nm``
        and ``base_moment_relative_difference``; ``stepped_peak_stress_pa``,
        ``screen_peak_stress_pa``, ``peak_stress_relative_difference`` and the
        two peak locations (m above the wellhead); ``base_section_stiffness_ratio``
        (``EI`` of the wellhead section over the taper's ``EI`` at the wellhead);
        ``grid_relative_change``, the larger relative change of the two stepped
        values between the fine grid and the extrapolation. With no top offset
        and no current both models carry no bending, and every relative
        difference is 0.

    Raises:
        ValueError: A stress-joint input is missing, unknown or out of range,
            or the screen rejects the case.
    """
    from digitalmodel.subsea.riser.ttr_stress_joint import _solve

    c = _checked(case)
    riser, length = c["riser"], c["length_m"]
    od, wall = riser["outer_diameter_m"], riser["wall_thickness_m"]
    joint = _stress_joint(stress_joint, length, wall)
    screen = _tapered_screen(c, joint)
    bore, dens, e_mod = od - 2.0 * wall, _densities(c), riser["youngs_modulus_pa"]
    n, lj = joint["section_count"], joint["length_m"]
    dz = lj / n
    walls = np.array([t for _, t, _ in sorted(_joint_steps(joint, wall))])
    ods = bore + 2.0 * walls
    inertia = math.pi / 64.0 * (ods**4 - bore**4)
    w_sec = np.array([submerged_weight_n_per_m(outer_diameter_m=o, wall_thickness_m=t, **dens)
                      for o, t in zip(ods, walls)])
    w_r = submerged_weight_n_per_m(outer_diameter_m=od, wall_thickness_m=wall, **dens)
    edges = np.concatenate([[0.0], np.cumsum(w_sec * dz)])
    buoyancy = c["seawater_density_kg_m3"] * STANDARD_GRAVITY * math.pi / 4
    dry_lengths = np.clip(np.arange(1, n + 1) * dz - c["water_depth_m"], 0, dz)
    dry_edges = np.concatenate([[0.0], np.cumsum(buoyancy * ods**2 * dry_lengths)])
    written = _written_weight_n(c, joint)
    t_base = c["tension_factor"] * written - written

    def section(z):
        return np.clip(np.floor(np.asarray(z, dtype=float) / dz).astype(int), 0, n - 1)

    # The integral of 1/EI is piecewise linear between section ends.
    ends = np.append(np.linspace(0.0, lj, n + 1), length)
    ei = e_mod * np.append(inertia, math.pi / 64.0 * (od**4 - bore**4))
    compliance = np.concatenate([[0.0], np.cumsum(np.diff(ends) / ei)])

    def ei_of(z):
        faces = np.concatenate([[0.0], (z[:-1] + z[1:]) / 2.0, [length]])
        return np.diff(faces) / np.diff(np.interp(faces, ends, compliance))

    def tension_of(z):
        z = np.asarray(z, dtype=float)
        zj = np.minimum(z, lj)
        k = section(zj)
        dry_joint = np.maximum(zj - np.maximum(k * dz, c["water_depth_m"]), 0.0)
        dry_riser = np.maximum(z - max(lj, c["water_depth_m"]), 0.0)
        return (t_base + edges[k] + w_sec[k] * (zj - k * dz) + w_r * np.maximum(z - lj, 0.0)
                + dry_edges[k] + buoyancy * (ods[k]**2 * dry_joint + od**2 * dry_riser))

    def solve(intervals):
        z, _, moment, _ = _solve(length, c["top_offset_m"], c["current_load_n_per_m"],
                                 intervals, ei_of, tension_of)
        best, where = 0.0, 0.0
        for k in range(n):
            z0, z1 = k * dz, (k + 1) * dz
            zz = np.concatenate([[z0], z[(z > z0) & (z < z1)], [z1]])
            stress = np.abs(np.interp(zz, z, moment)) * (ods[k] / 2.0) / inertia[k]
            j = int(np.argmax(stress))
            if stress[j] > best:
                best, where = float(stress[j]), float(zz[j])
        return float(moment[0]), best, where

    coarse_n = math.ceil(length / dz * _STEP_NODES_PER_SECTION / 2)
    lam = math.sqrt(e_mod * float(inertia[-1]) / (c["tension_factor"] * written))
    coarse_n = max(coarse_n, math.ceil(length / (lam / 40.0)))
    per = length / dz
    if abs(per - round(per)) < 1e-9:  # grid nodes on the section ends
        coarse_n = math.ceil(coarse_n / round(per)) * round(per)
    coarse_n = min(coarse_n, _STEP_MAX_INTERVALS // 2)
    m_c, s_c, _ = solve(coarse_n)
    m_f, s_f, at = solve(2 * coarse_n)
    m_x, s_x = 2.0 * m_f - m_c, 2.0 * s_f - s_c
    ei_taper_base = math.pi / 64.0 * ((bore + 2.0 * joint["base_wall_thickness_m"]) ** 4 - bore**4)
    return {
        "section_count": n,
        "stepped_base_moment_nm": m_x,
        "screen_base_moment_nm": screen.base_moment_nm,
        "base_moment_relative_difference": _relative(m_x, screen.base_moment_nm),
        "stepped_peak_stress_pa": s_x,
        "screen_peak_stress_pa": screen.peak_joint_bending_stress_pa,
        "peak_stress_relative_difference":
            _relative(s_x, screen.peak_joint_bending_stress_pa),
        "stepped_peak_stress_location_m": at,
        "screen_peak_stress_location_m": screen.peak_joint_bending_stress_location_m,
        "base_section_stiffness_ratio": float(inertia[0]) / ei_taper_base,
        "grid_relative_change": max(abs(_relative(m_f, m_x)), abs(_relative(s_f, s_x))),
    }
