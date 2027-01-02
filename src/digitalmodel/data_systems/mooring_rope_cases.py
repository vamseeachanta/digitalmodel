# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Wire and fibre rope properties, spread-mooring case specs and OrcaFlex bridge (#7303).

Rope properties come from the cited component seed
``src/digitalmodel/data/marine_engineering/mooring_components`` only: MoorPy
coefficients (NREL MoorPy commit 1fb29f8, ``moorpy/library/MoorProps_default.yaml``,
wire lines 85-89, polyester lines 93-99, nylon lines 105-112; BSD 3-Clause),
evaluated at the seed's sampled diameters. A size or material with no seed row
is refused; no coefficient is extrapolated.

``spread_case`` writes an n-leg symmetric spread mooring as a solver-neutral
case spec (``digitalmodel.parametrics.case_spec``) with one rope segment per
leg. The layout numbers (anchor and fairlead radii, fairlead level, first
azimuth) are caller inputs; none is defaulted here. ``expand_matrix`` expands
rope rows, water depths and sea states into cases, and ``to_orcaflex`` builds the
modular-generator ``ProjectInputSpec`` through ``case_spec_orcaflex``.

The bridge passes nominal diameter, breaking load, axial stiffness and mass
in air. Each supported segment supplies the catalogue mass in te/m and its
source in ``property_basis``. Polyester displacement uses that mass and the
router's fibre density. Each ``mass_note`` compares the catalogue mass with
the previous router default (17.4 % lower for 32 mm wire).

Nylon is not bridged: the modular generator's nylon segment has no material defaults
and needs drag and added-mass coefficients, seabed lateral friction and a
property basis. The seed holds none of these: MoorPy gives the nylon drag and
added-mass coefficients (source lines 114-115), but the seed's excerpt stops
before them. The seed does hold the nylon fibre density, 1140 kg/m^3 (source
line 112), the value behind its nylon submerged mass.

Multi-segment legs: ``chain_segment`` takes a chain row from the cited
catalogue ``data/mooring_chain`` (``mooring_chain_cases.chain_properties``) and
``composite_spread_case`` writes legs of several segments, ordered from the
anchor (End A) to the fairlead (End B), as the modular-generator router builds
them. A chain needs a cited breaking load and a grade the generator knows
(ORQ is refused). The comparison in ``mass_note`` uses the legacy default for
unspecified construction, 0.0219 d^2 kg/m with d in mm. This is 10.05 % above
the studless catalogue mass of 0.0199 d^2 kg/m. Every spread refuses a fairlead
at or below the seabed, a fairlead radius at least as large as the anchor
radius, and a leg no longer than the straight anchor-to-fairlead distance.
The generator does not check catenary shape or pretension. A deck
fairlead above the waterline (z > 0) is allowed.

Scalar inputs are checked with ``digitalmodel.common.validate``: Python and
NumPy integers and floats, Decimal and Fraction are accepted; booleans, NaN,
infinities, None, text, complex, masked, timedelta and datetime values are
refused (TypeError for a value that is not a real number, ValueError for one
outside its domain).

Turret and CALM layouts are in ``mooring_layouts``. Not covered here (see
#7303): connectors, cited diameter ranges.
"""

from __future__ import annotations

import copy
import itertools
import math
from fractions import Fraction
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.data.mooring_component_schema import find_provenance, load_tables
from digitalmodel.data_systems.mooring_chain_cases import (
    DEFAULT_CATALOGUE as CHAIN_CATALOGUE,
)
from digitalmodel.data_systems.mooring_chain_cases import chain_properties
from digitalmodel.parametrics.case_spec import _case_id, _plain_value, validate_case_spec
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import (
    CHAIN_DATABASE,
    POLYESTER_DEFAULTS,
    WIRE_ROPE_DEFAULTS,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import (
    DETERMINISTIC_WAVE_TYPES,
    SPECTRAL_WAVE_TYPES,
    WaveTrain,
    native_wave_type,
)

DEFAULT_DIRECTORY = (Path(__file__).resolve().parents[1]
                     / "data" / "marine_engineering" / "mooring_components")

# material -> (seed table, identity column, family, modular-generator segment type)
_MATERIALS = {
    "wire": ("wire", "construction", "MoorPy generic wire", "wire_rope"),
    "polyester": ("line", "material", "polyester", "polyester"),
    "nylon": ("line", "material", "nylon", None),
}
_KG_PER_TONNE = 1000.0
_MASS_STATUS = ("OrcaFlex model uses the catalogue mass. "
                "router_kg_per_m records the previous router default.")
_ROUTER_MASS_TE_PER_MM2 = {"wire_rope": WIRE_ROPE_DEFAULTS["mass_coeff"],
                           "polyester": POLYESTER_DEFAULTS["mass_coeff"]}


def rope_properties(material: str, diameter_mm: float,
                    directory: str | Path = DEFAULT_DIRECTORY) -> dict[str, Any]:
    """Return the seed properties of one rope size.

    Args:
        material: ``"wire"``, ``"polyester"`` or ``"nylon"``.
        diameter_mm: Nominal diameter (mm): a finite positive real scalar
            (``validate.positive``) equal to a seed row.

    Returns:
        ``breaking_load_kn``, ``axial_stiffness_kn``, ``mass_in_air_kg_per_m``,
        ``submerged_mass_kg_per_m`` (seawater 1025 kg/m^3, as the source helper),
        ``family`` and ``source`` (URL and line locator).
    """
    if not isinstance(material, str) or material not in _MATERIALS:
        raise ValueError(f"material must be one of {sorted(_MATERIALS)}, got {material!r}")
    d = validate.positive("diameter_mm", diameter_mm)
    kind, column, family, _ = _MATERIALS[material]
    tables, provenance = load_tables(Path(directory))
    table = tables[kind]
    rows = table[(table["diameter"].astype(float) == d) & (table[column] == family)]
    if len(rows) != 1:
        sizes = sorted(table[table[column] == family]["diameter"].astype(float))
        raise ValueError(f"no catalogue row for {material} {d:g} mm; seed sizes: {sizes}")
    row = rows.iloc[0]
    spec = {column: family, **({"grade": row["grade"]} if kind == "wire" else {})}
    record = find_provenance(provenance, kind, d, spec)
    return {
        "material": material, "family": family, "nominal_diameter_mm": d,
        "breaking_load_kn": float(row["mbl"]),
        "axial_stiffness_kn": float(row["stiffness"]),
        "mass_in_air_kg_per_m": float(row["weight_air"]),
        "submerged_mass_kg_per_m": float(row["weight_water"]),
        "source": f"{record['source']['url']} ({record['source']['locator']})",
        "readiness": record["source"]["readiness"],
    }


def rope_segment(material: str, diameter_mm: float, *, length_m: float,
                 segment_length_m: float = 10.0,
                 directory: str | Path = DEFAULT_DIRECTORY) -> dict[str, Any]:
    """One neutral mooring segment from a seed row, with the router mass comparison.

    Domain: ``material`` and ``diameter_mm`` as in ``rope_properties``;
    ``length_m`` and ``segment_length_m`` finite positive real scalars
    (``validate.positive``). A mesh length above the segment length is allowed
    (one element).
    """
    props = rope_properties(material, diameter_mm, directory)
    seg_type = _MATERIALS[material][3]
    note: dict[str, Any] = {"catalogue_kg_per_m": props["mass_in_air_kg_per_m"]}
    if seg_type is None:
        note["router_kg_per_m"] = None
        note["status"] = ("not established: the modular generator needs drag and added-mass "
                          "coefficients (in MoorPy, not in the seed), seabed lateral friction "
                          "and a property basis for nylon; the seed holds none of these. It "
                          "does hold the nylon fibre density, 1140 kg/m^3")
    else:
        router = _ROUTER_MASS_TE_PER_MM2[seg_type] * props["nominal_diameter_mm"] ** 2 * _KG_PER_TONNE
        note["router_kg_per_m"] = router
        note["router_minus_catalogue_pct"] = 100.0 * (router / props["mass_in_air_kg_per_m"] - 1.0)
        note["status"] = _MASS_STATUS
    return {
        "material": material,
        "segment_type": seg_type,
        "properties": props,
        "length_m": validate.positive("length_m", length_m),
        "segment_length_m": validate.positive("segment_length_m", segment_length_m),
        "mass_note": note,
        "mass_basis": f"mass_in_air_kg_per_m: {props['source']}",
    }


def chain_segment(grade: str, diameter_mm: float, construction: str, *, length_m: float,
                  segment_length_m: float = 5.0,
                  directory: str | Path = CHAIN_CATALOGUE) -> dict[str, Any]:
    """One neutral chain segment from ``data/mooring_chain``, with the router mass comparison.

    Refuses a grade the modular generator does not hold (``ORQ``) and a chain
    whose breaking load is not established in the catalogue, because the
    router would otherwise use its own uncited coefficient.
    """
    if grade not in CHAIN_DATABASE:
        raise ValueError(f"chain grade {grade!r} has no modular-generator grade "
                         f"(known: {sorted(CHAIN_DATABASE)}); ORQ chain is not bridged")
    props = chain_properties(grade, diameter_mm, construction, directory)
    for key in ("breaking_load_kn", "axial_stiffness_kn", "mass_in_air_kg_per_m"):
        if props[key] is None:
            raise ValueError(props["sources"][key])
    d = props["nominal_diameter_mm"]
    router = CHAIN_DATABASE[grade]["mass_coeff"] * d**2 * _KG_PER_TONNE
    catalogue = props["mass_in_air_kg_per_m"]
    sources = props.pop("sources")
    props["source"] = "; ".join(f"{k}: {v}" for k, v in sources.items())
    props["family"] = f"{grade} {construction} chain"
    return {
        "material": "chain",
        "segment_type": "chain",
        "properties": props,
        "length_m": validate.positive("length_m", length_m),
        "segment_length_m": validate.positive("segment_length_m", segment_length_m),
        "mass_note": {"catalogue_kg_per_m": catalogue, "router_kg_per_m": router,
                      "router_minus_catalogue_pct": 100.0 * (router / catalogue - 1.0),
                      "status": _MASS_STATUS},
        "mass_basis": f"mass_in_air_kg_per_m: {sources['mass_in_air_kg_per_m']}",
    }


def _neutral_segment(segment: dict[str, Any]) -> dict[str, Any]:
    props = segment["properties"]
    out: dict[str, Any] = {"diameter_m": props["nominal_diameter_mm"] / 1000.0,
                           "length_m": segment["length_m"],
                           "breaking_load_kn": props["breaking_load_kn"],
                           "axial_stiffness_kn": props["axial_stiffness_kn"],
                           "segment_length_m": segment["segment_length_m"]}
    if segment["segment_type"] is not None:
        out = {"type": segment["segment_type"], **out}
        out["mass_per_length_te_m"] = props["mass_in_air_kg_per_m"] / _KG_PER_TONNE
        out["property_basis"] = segment["mass_basis"]
    if segment["segment_type"] == "chain":
        out["grade"] = props["grade"]
        out["chain_construction"] = props["construction"]
    return out


def _segment_label(segment: dict[str, Any]) -> str:
    return f"{segment['material']}-{segment['properties']['nominal_diameter_mm']:g}mm"


def _spread(segments: list[dict[str, Any]], *, water_depth_m: float, n_legs: int,
            first_azimuth_deg: float, anchor_radius_m: float, fairlead_radius_m: float,
            fairlead_z_m: float, vessel_name: str, case_id: str, check_length: bool,
            component, azimuths_deg: list[float] | None = None,
            centre_xy_m: tuple[float, float] = (0.0, 0.0),
            layout_statement: str | None = None) -> dict[str, Any]:
    """Write radial legs about a centre in host axes.

    By default the legs are symmetric about the host origin. ``azimuths_deg``
    (one per leg) and ``centre_xy_m`` (the leg centre in host axes, for
    example a turret) are used by ``mooring_layouts``; the anchor radius, the
    fairlead radius and the length check are measured from that centre.
    """
    depth = validate.positive("water_depth_m", water_depth_m)
    # validate refuses bool, np.bool_ and np.timedelta64 before the integer test.
    validate.positive("n_legs", n_legs)
    if not isinstance(n_legs, (int, np.integer)):
        raise ValueError(f"n_legs must be a positive integer, got {n_legs!r}")
    n_legs = int(n_legs)
    r_a = validate.positive("anchor_radius_m", anchor_radius_m)
    r_f = validate.positive("fairlead_radius_m", fairlead_radius_m)
    z_f = validate.finite("fairlead_z_m", fairlead_z_m)
    az0 = validate.finite("first_azimuth_deg", first_azimuth_deg)
    if not isinstance(vessel_name, str) or not vessel_name.strip():
        raise ValueError(f"vessel_name must be non-empty text, got {vessel_name!r}")
    if z_f <= -depth:
        raise ValueError(f"fairlead_z_m {z_f:g} m is at or below the seabed "
                         f"(z = {-depth:g} m)")
    if r_f >= r_a:
        raise ValueError(f"fairlead_radius_m {r_f:g} m must be smaller than "
                         f"anchor_radius_m {r_a:g} m in a spread mooring")
    if not segments:
        raise ValueError("a leg needs at least one segment")
    if check_length:
        leg = sum(seg["length_m"] for seg in segments)
        reach = math.hypot(r_a - r_f, z_f + depth)
        if leg <= reach or math.isclose(leg, reach, rel_tol=1e-12):
            raise ValueError(f"leg length {leg:g} m is equal to or shorter than "
                             f"the anchor-to-fairlead distance {reach:.1f} m")
    neutral = [_neutral_segment(seg) for seg in segments]
    if azimuths_deg is None:
        azimuths_deg = [az0 + 360.0 * i / n_legs for i in range(n_legs)]
    if len(azimuths_deg) != n_legs:
        raise ValueError(f"{len(azimuths_deg)} azimuths for {n_legs} legs")
    x0, y0 = (validate.finite("centre_x_m", centre_xy_m[0]),
              validate.finite("centre_y_m", centre_xy_m[1]))
    lines, azimuths = [], []
    for i, az in enumerate(azimuths_deg):
        az = validate.finite("azimuth_deg", az)
        azimuths.append(az % 360.0)
        c, s = math.cos(math.radians(az)), math.sin(math.radians(az))
        lines.append({
            "name": f"Leg{i + 1}",
            "segments": copy.deepcopy(neutral),
            "anchor": {"type": "anchor",
                       "position_m": [x0 + r_a * c, y0 + r_a * s, -depth]},
            "fairlead": {"type": "fairlead",
                         "position_m": [x0 + r_f * c, y0 + r_f * s, z_f],
                         "vessel": vessel_name},
        })
    sources = "; ".join(dict.fromkeys(seg["properties"]["source"] for seg in segments))
    statement = layout_statement or f"generic {n_legs}-leg spread layout"
    spec = {
        "case_id": case_id,
        "basis": {"status": "synthetic",
                  "statement": (f"{statement}, not a design; line "
                                f"properties from {sources}")},
        "components": [{"line": line["name"], "leg_azimuth_deg": az, **component}
                       for line, az in zip(lines, azimuths)],
        "structure": {"type": "mooring",
                      "vessel": {"name": vessel_name, "type_name": f"{vessel_name} Type",
                                 "position_m": [0.0, 0.0, 0.0]},
                      "lines": lines},
        "line_types": [],
        "environment": {"water_depth_m": depth},
        "soil": {"type": "not established", "status": "seabed model not part of this slice"},
        "load_case": {"name": "spread-mooring", "type": "static"},
        "analysis": {"solver": "orcaflex"},
    }
    validate_case_spec(spec)
    return spec


def spread_case(segment: dict[str, Any], *, water_depth_m: float, n_legs: int,
                first_azimuth_deg: float, anchor_radius_m: float, fairlead_radius_m: float,
                fairlead_z_m: float, vessel_name: str = "Host",
                case_id: str | None = None) -> dict[str, Any]:
    """Write an n-leg symmetric spread mooring as a solver-neutral case spec.

    Leg i lies at azimuth ``first_azimuth_deg + 360 i / n_legs`` from the host
    origin; the anchor is at that azimuth and radius on the seabed (z = -depth)
    and the fairlead at the fairlead radius and level in host axes. The leg
    azimuth is recorded in ``components``; no OrcaFlex ``LayAzimuth`` is set,
    because its End A convention is not established from a readable source here.

    Domain (checked with ``digitalmodel.common.validate``): ``water_depth_m``,
    ``anchor_radius_m`` and ``fairlead_radius_m`` finite positive;
    ``fairlead_z_m`` and ``first_azimuth_deg`` finite; ``n_legs`` a positive
    Python or NumPy integer; ``vessel_name`` and ``case_id`` (when given)
    non-empty text. The generator requires the fairlead to be above the
    seabed and inside the anchor radius. The unstressed rope length must
    exceed the straight anchor-to-fairlead distance. This restriction
    excludes pretensioned layouts that require initial elastic extension.
    """
    if not isinstance(segment, dict):
        raise TypeError(f"segment must be a rope_segment dict, got {type(segment).__name__}")
    if case_id is not None and (not isinstance(case_id, str) or not case_id.strip()):
        raise ValueError(f"case_id must be non-empty text, got {case_id!r}")
    depth = validate.positive("water_depth_m", water_depth_m)
    return _spread([segment], water_depth_m=depth, n_legs=n_legs,
                   first_azimuth_deg=first_azimuth_deg, anchor_radius_m=anchor_radius_m,
                   fairlead_radius_m=fairlead_radius_m, fairlead_z_m=fairlead_z_m,
                   vessel_name=vessel_name,
                   case_id=case_id or f"spread{n_legs}-{_segment_label(segment)}-wd{depth:g}",
                   check_length=True,
                   component={"material": segment["material"],
                              "family": segment["properties"]["family"],
                              "mass_note": segment["mass_note"]})


def composite_spread_case(segments: list[dict[str, Any]], *, water_depth_m: float,
                          n_legs: int, first_azimuth_deg: float, anchor_radius_m: float,
                          fairlead_radius_m: float, fairlead_z_m: float,
                          vessel_name: str = "Host", leg_name: str | None = None,
                          case_id: str | None = None) -> dict[str, Any]:
    """Write an n-leg spread mooring whose legs have several segments.

    ``segments`` (from ``chain_segment`` and ``rope_segment``) are ordered from
    the anchor (End A) to the fairlead (End B); every leg gets the same build.
    Layout arguments are as in ``spread_case``. A leg not longer than the
    straight anchor-to-fairlead distance is refused.
    """
    segments = list(segments)
    for segment in segments:
        if segment["segment_type"] == "chain":
            props = segment["properties"]
            for field in ("nominal_diameter_mm", "breaking_load_kn", "axial_stiffness_kn",
                          "mass_in_air_kg_per_m"):
                validate.positive(field, props.get(field))
    depth = validate.positive("water_depth_m", water_depth_m)
    name = leg_name or "_".join(_segment_label(seg) for seg in segments)
    return _spread(segments, water_depth_m=depth, n_legs=n_legs,
                   first_azimuth_deg=first_azimuth_deg, anchor_radius_m=anchor_radius_m,
                   fairlead_radius_m=fairlead_radius_m, fairlead_z_m=fairlead_z_m,
                   vessel_name=vessel_name, case_id=case_id or f"spread{n_legs}-{name}-wd{depth:g}",
                   check_length=True,
                   component={"materials": [seg["material"] for seg in segments],
                              "families": [seg["properties"]["family"] for seg in segments],
                              "leg_length_m": sum(seg["length_m"] for seg in segments),
                              "mass_notes": [seg["mass_note"] for seg in segments]})


def _waves(sea_states: list[dict[str, Any]] | None) -> list[dict[str, Any] | None]:
    """Accept None for static cases or a nonempty list or tuple of wave dicts."""
    if sea_states is None:
        return [None]
    if (not isinstance(sea_states, (list, tuple)) or not sea_states
            or any(not isinstance(w, dict) for w in sea_states)):
        raise ValueError("sea_states must contain at least one wave mapping")
    return list(sea_states)


def _checked_wave(wave: dict[str, Any]) -> dict[str, Any]:
    """Check a neutral wave for export without changing its period convention.

    Require a finite heading and nonnegative height. Regular waves take a
    positive period, spectral waves a positive peak or zero-crossing period.
    """
    checked = _plain_value("wave", wave)
    theory = checked.get("theory")
    if not isinstance(theory, str):
        raise ValueError("wave.theory must name a wave theory")
    native = native_wave_type(theory)
    if native in DETERMINISTIC_WAVE_TYPES:
        height, period = "height_m", "period_s"
    elif native in SPECTRAL_WAVE_TYPES:
        if ("tp_s" in wave) == ("tz_s" in wave):
            raise ValueError("spectral wave needs exactly one of tp_s and tz_s")
        height, period = "hs_m", "tp_s" if "tp_s" in wave else "tz_s"
    else:
        raise ValueError(f"unknown wave.theory {theory!r}")
    checked[height] = validate.non_negative(f"wave.{height}", checked.get(height))
    checked[period] = validate.positive(f"wave.{period}", checked.get(period))
    checked["heading_deg"] = validate.finite("wave.heading_deg", checked.get("heading_deg"))
    if "gamma" in checked:
        checked["gamma"] = validate.positive("wave.gamma", checked["gamma"])
    return checked


def _with_wave(case: dict[str, Any], wave: dict[str, Any] | None) -> dict[str, Any]:
    """Attach a wave to a spread case or leave a static case unchanged for None.

    A spectral wave needs finite real Hs >= 0, Tp > 0 and heading in degrees.
    Optional gamma, Tz and period must be positive and finite. Each matrix adds its
    own ID suffix using the validated wave.
    """
    if wave is not None:
        wave = _plain_value("wave", wave)
        theory = wave.get("theory")
        if not isinstance(theory, str) or native_wave_type(theory) not in SPECTRAL_WAVE_TYPES:
            raise ValueError("sea state needs a recognised spectral wave theory")
        wave["hs_m"] = validate.non_negative("hs_m", wave.get("hs_m"))
        wave["tp_s"] = validate.positive("tp_s", wave.get("tp_s"))
        wave["heading_deg"] = validate.finite("heading_deg", wave.get("heading_deg"))
        for key in ("gamma", "tz_s", "period_s"):
            if key in wave:
                wave[key] = validate.positive(key, wave[key])
        wave = _canonical_numbers(wave)
        case["environment"]["wave"] = wave
        case["case_id"] += f"-hs{wave['hs_m']:g}-tp{wave['tp_s']:g}"
        case["load_case"]["type"] = "dynamic"
        validate_case_spec(case)
    return case


def _composite_wave(wave: dict[str, Any]) -> dict[str, Any]:
    """Normalise a spectral wave dict for both the case ID and the bridge.

    Require a known spectral theory, finite Hs >= 0, Tp > 0, finite heading
    and, if supplied, finite scalar gamma. Extra fields follow ``_plain_value``.
    Reduce the supplied decimal heading modulo 360 before rounding to float.
    """
    if not isinstance(wave, dict):
        raise ValueError("each sea state must be a wave mapping")
    fields = _plain_value("wave", wave)
    theory = fields.get("theory")
    if not isinstance(theory, str):
        raise ValueError("sea state needs a wave theory")
    fields["theory"] = native_wave_type(theory)
    if fields["theory"] not in SPECTRAL_WAVE_TYPES:
        raise ValueError("sea state needs a recognised spectral wave theory")
    # The writer emits gamma only for JONSWAP. Validate even an unused input.
    default_gamma = WaveTrain.model_fields["gamma"].default
    gamma = validate.finite("gamma", fields.pop("gamma", default_gamma))
    if fields["theory"] == "JONSWAP":
        fields["gamma"] = gamma
    fields["hs_m"] = validate.non_negative("hs_m", fields.get("hs_m"))
    fields["tp_s"] = validate.positive("tp_s", fields.get("tp_s"))
    # Use the original digits, since _plain_value already rounded Decimal inputs.
    raw_heading = wave.get("heading_deg")
    heading = validate.finite("heading_deg", raw_heading)
    if heading != 0.0:
        heading = float(Fraction(str(raw_heading)) % 360)
    # A heading just below zero can round to 360.0 after the modulo.
    fields["heading_deg"] = 0.0 if heading == 360.0 else heading
    return _canonical_numbers(fields)


def _canonical_numbers(value: Any) -> Any:
    """Write every number of plain wave data as a float without negative zero.

    ``gamma=4`` and ``gamma=4.0`` (or ``np.int32(4)``), and headings ``0.0``
    and ``-0.0``, then give the same case ID. The theory already has its native name.
    """
    if isinstance(value, dict):
        return {key: _canonical_numbers(item) for key, item in value.items()}
    if isinstance(value, list):
        return [_canonical_numbers(item) for item in value]
    if isinstance(value, str):
        return value
    return float(value) + 0.0


def expand_composite_matrix(*, legs: dict[str, list[dict[str, Any]]],
                            water_depths_m: list[float],
                            sea_states: list[dict[str, Any]] | None = None,
                            **layout: Any) -> list[dict[str, Any]]:
    """Combine depth, leg build and sea state in that order.

    Supply a nonempty dict of composite legs with nonblank text names,
    positive depths and the spread layout. Sea states are a list or tuple of
    wave dicts. Only None gives static cases. Each wave needs a
    recognised spectral theory, finite nonnegative Hs, finite positive Tp and
    finite heading. Optional gamma must be a finite scalar. JONSWAP uses the
    WaveTrain default when omitted. Other theories discard gamma.
    Other wave fields follow ``_plain_value`` (finite real numbers, text, lists
    and mappings; booleans, None, NaN, dates, times and complex are refused).
    Store the native OrcaFlex theory name, numbers as floats without negative
    zero and the heading modulo 360. The case ID hashes every wave field after
    normalisation, so spelling aliases and equal numbers count as duplicates.
    """
    if not isinstance(legs, dict) or not legs or not water_depths_m:
        raise ValueError("legs and water_depths_m must not be empty")
    if any(not isinstance(name, str) or not name.strip() for name in legs):
        raise ValueError("leg names must be nonempty text")
    waves = [_composite_wave(w) if w is not None else None for w in _waves(sea_states)]
    cases = []
    for depth, name, wave in itertools.product(water_depths_m, legs, waves):
        case = composite_spread_case(legs[name], water_depth_m=depth, leg_name=name, **layout)
        _with_wave(case, wave)
        if wave is not None:
            case["case_id"] = _case_id(case["case_id"], wave)
        cases.append(case)
    if len({c["case_id"] for c in cases}) != len(cases):
        raise ValueError("repeated inputs give duplicate cases")
    return cases


def expand_matrix(*, components: list[tuple[str, float]], line_length_m: float,
                  water_depths_m: list[float], sea_states: list[dict[str, Any]] | None = None,
                  segment_length_m: float = 10.0, directory: str | Path = DEFAULT_DIRECTORY,
                  **layout: Any) -> list[dict[str, Any]]:
    """Every combination of water depth, rope row and sea state, in that order.

    Supply catalogue rope rows, positive finite lengths and depths, and the
    layout accepted by ``spread_case``. Sea states are a list or tuple of
    spectral wave dicts accepted by ``_with_wave``. Only None gives static cases.
    The ID includes the heading and a digest of the complete wave.
    """
    if not components or not water_depths_m:
        raise ValueError("components and water_depths_m must not be empty")
    waves = _waves(sea_states)
    cases = []
    for depth, (material, diameter), wave in itertools.product(water_depths_m, components, waves):
        segment = rope_segment(material, diameter, length_m=line_length_m,
                               segment_length_m=segment_length_m, directory=directory)
        case = _with_wave(spread_case(segment, water_depth_m=depth, **layout), wave)
        if wave is not None:
            fields = case["environment"]["wave"]
            label = f"{case['case_id']}-dir{fields['heading_deg']:g}"
            case["case_id"] = _case_id(label, fields)
            validate_case_spec(case)
        cases.append(case)
    if len({c["case_id"] for c in cases}) != len(cases):
        raise ValueError("repeated inputs give duplicate cases")
    return cases


def to_orcaflex(case: dict[str, Any]):
    """Build the modular-generator ``ProjectInputSpec`` of one spread case.

    Domain: a case spec dict from ``spread_case`` or ``composite_spread_case``.
    Dynamic cases require a wave with a finite heading. Regular waves use
    height_m and period_s, spectral waves hs_m and exactly one of tp_s or tz_s.
    Refuses a segment with no modular-generator type (nylon): its drag and
    added-mass coefficients, seabed lateral friction and property basis are not
    in the seed (the seed holds its fibre density).
    """
    if not isinstance(case, dict):
        raise TypeError(f"case must be a case spec dict, got {type(case).__name__}")
    for line in case["structure"]["lines"]:
        for seg in line["segments"]:
            if "type" not in seg:
                raise ValueError(f"{line['name']}: segment type not established; nylon needs drag "
                                 "and added-mass coefficients, seabed lateral friction and a "
                                 "property basis, which the seed does not hold")
    bridged = {k: v for k, v in case.items() if k != "components"}
    if "wave" in case["environment"] or case["load_case"]["type"] == "dynamic":
        wave = case["environment"].get("wave")
        if not isinstance(wave, dict):
            raise ValueError("a dynamic case needs an environment.wave mapping")
        bridged["environment"] = dict(case["environment"], wave=_checked_wave(wave))
    return to_modular_spec(bridged)
