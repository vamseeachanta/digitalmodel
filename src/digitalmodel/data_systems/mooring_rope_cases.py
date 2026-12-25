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

The bridge passes nominal diameter, breaking load and axial stiffness. Mass
is not passed: ``MooringSegment`` refuses ``mass_per_length`` for wire and
polyester, and the router applies its own coefficients (``WIRE_ROPE_DEFAULTS``
0.00437 d^2 kg/m and ``POLYESTER_DEFAULTS`` 0.000555 d^2 kg/m, d in mm). Each
segment therefore carries ``mass_note`` with the catalogue mass, the router mass
and their difference (wire 32 mm: router 17.4 % below the catalogue). Nylon is
not bridged: the router needs drag and added-mass coefficients and a fibre
density that the seed does not hold, so they are not established.

Not covered here (see #7303): connectors, cited diameter ranges, turret and
CALM layouts, multi-segment chain-rope-chain legs.
"""

from __future__ import annotations

import copy
import itertools
import math
from pathlib import Path
from typing import Any

from digitalmodel.data.mooring_component_schema import find_provenance, load_tables
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import (
    POLYESTER_DEFAULTS,
    WIRE_ROPE_DEFAULTS,
)

DEFAULT_DIRECTORY = (Path(__file__).resolve().parents[1]
                     / "data" / "marine_engineering" / "mooring_components")

# material -> (seed table, identity column, family, modular-generator segment type)
_MATERIALS = {
    "wire": ("wire", "construction", "MoorPy generic wire", "wire_rope"),
    "polyester": ("line", "material", "polyester", "polyester"),
    "nylon": ("line", "material", "nylon", None),
}
_ROUTER_MASS_TE_PER_MM2 = {"wire_rope": WIRE_ROPE_DEFAULTS["mass_coeff"],
                           "polyester": POLYESTER_DEFAULTS["mass_coeff"]}


def _positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) \
            or not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be a finite positive number")
    return float(value)


def _finite(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number")
    return float(value)


def rope_properties(material: str, diameter_mm: float,
                    directory: str | Path = DEFAULT_DIRECTORY) -> dict[str, Any]:
    """Return the seed properties of one rope size.

    Args:
        material: ``"wire"``, ``"polyester"`` or ``"nylon"``.
        diameter_mm: Nominal diameter (mm); must be a seed row.

    Returns:
        ``breaking_load_kn``, ``axial_stiffness_kn``, ``mass_in_air_kg_per_m``,
        ``submerged_mass_kg_per_m`` (seawater 1025 kg/m^3, as the source helper),
        ``family`` and ``source`` (URL and line locator).
    """
    if material not in _MATERIALS:
        raise ValueError(f"material must be one of {sorted(_MATERIALS)}, got {material!r}")
    d = _positive("diameter_mm", diameter_mm)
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
    """One neutral mooring segment from a seed row, with the router mass comparison."""
    props = rope_properties(material, diameter_mm, directory)
    seg_type = _MATERIALS[material][3]
    note: dict[str, Any] = {"catalogue_kg_per_m": props["mass_in_air_kg_per_m"]}
    if seg_type is None:
        note["router_kg_per_m"] = None
        note["status"] = ("not established: the modular generator needs drag and added-mass "
                          "coefficients and a fibre density for nylon; the seed holds none")
    else:
        router = _ROUTER_MASS_TE_PER_MM2[seg_type] * props["nominal_diameter_mm"] ** 2 * 1000.0
        note["router_kg_per_m"] = router
        note["router_minus_catalogue_pct"] = 100.0 * (router / props["mass_in_air_kg_per_m"] - 1.0)
        note["status"] = "OrcaFlex model uses the router mass, not the catalogue mass"
    return {
        "material": material,
        "segment_type": seg_type,
        "properties": props,
        "length_m": _positive("length_m", length_m),
        "segment_length_m": _positive("segment_length_m", segment_length_m),
        "mass_note": note,
    }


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
    """
    depth = _positive("water_depth_m", water_depth_m)
    if isinstance(n_legs, bool) or not isinstance(n_legs, int) or n_legs < 1:
        raise ValueError("n_legs must be a positive integer")
    r_a = _positive("anchor_radius_m", anchor_radius_m)
    r_f = _positive("fairlead_radius_m", fairlead_radius_m)
    z_f = _finite("fairlead_z_m", fairlead_z_m)
    az0 = _finite("first_azimuth_deg", first_azimuth_deg)
    props = segment["properties"]
    neutral_segment = {"diameter_m": props["nominal_diameter_mm"] / 1000.0,
                       "length_m": segment["length_m"],
                       "breaking_load_kn": props["breaking_load_kn"],
                       "axial_stiffness_kn": props["axial_stiffness_kn"],
                       "segment_length_m": segment["segment_length_m"]}
    if segment["segment_type"] is not None:
        neutral_segment = {"type": segment["segment_type"], **neutral_segment}
    lines, azimuths = [], []
    for i in range(n_legs):
        az = az0 + 360.0 * i / n_legs
        azimuths.append(az % 360.0)
        c, s = math.cos(math.radians(az)), math.sin(math.radians(az))
        lines.append({
            "name": f"Leg{i + 1}",
            "segments": [copy.deepcopy(neutral_segment)],
            "anchor": {"type": "anchor", "position_m": [r_a * c, r_a * s, -depth]},
            "fairlead": {"type": "fairlead", "position_m": [r_f * c, r_f * s, z_f],
                         "vessel": vessel_name},
        })
    material = f"{segment['material']}-{props['nominal_diameter_mm']:g}mm"
    spec = {
        "case_id": case_id or f"spread{n_legs}-{material}-wd{depth:g}",
        "basis": {"status": "synthetic",
                  "statement": (f"generic {n_legs}-leg spread layout, not a design; rope "
                                f"properties from {props['source']}")},
        "components": [{"line": line["name"], "leg_azimuth_deg": az,
                        "material": segment["material"], "family": props["family"],
                        "mass_note": segment["mass_note"]}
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


def expand_matrix(*, components: list[tuple[str, float]], line_length_m: float,
                  water_depths_m: list[float], sea_states: list[dict[str, Any]] | None = None,
                  segment_length_m: float = 10.0, directory: str | Path = DEFAULT_DIRECTORY,
                  **layout: Any) -> list[dict[str, Any]]:
    """Every combination of water depth, rope row and sea state, in that order.

    ``sea_states`` are neutral wave mappings (``theory``, ``hs_m``, ``tp_s``,
    ``heading_deg``) set at ``environment.wave``; ``None`` gives static cases.
    """
    if not components or not water_depths_m:
        raise ValueError("components and water_depths_m must not be empty")
    waves = list(sea_states) if sea_states else [None]
    cases = []
    for depth, (material, diameter), wave in itertools.product(water_depths_m, components, waves):
        segment = rope_segment(material, diameter, length_m=line_length_m,
                               segment_length_m=segment_length_m, directory=directory)
        case = spread_case(segment, water_depth_m=depth, **layout)
        if wave is not None:
            case["environment"]["wave"] = dict(wave)
            case["case_id"] += f"-hs{wave['hs_m']:g}-tp{wave['tp_s']:g}"
            case["load_case"]["type"] = "dynamic"
            validate_case_spec(case)
        cases.append(case)
    if len({c["case_id"] for c in cases}) != len(cases):
        raise ValueError("repeated inputs give duplicate cases")
    return cases


def to_orcaflex(case: dict[str, Any]):
    """Build the modular-generator ``ProjectInputSpec`` of one spread case.

    Refuses a segment with no modular-generator type (nylon), whose hydrodynamic
    coefficients and fibre density are not established in the seed.
    """
    for line in case["structure"]["lines"]:
        for seg in line["segments"]:
            if "type" not in seg:
                raise ValueError(f"{line['name']}: segment type not established; nylon needs drag, "
                                 "added-mass and fibre-density inputs the seed does not hold")
    bridged = {k: v for k, v in case.items() if k != "components"}
    return to_modular_spec(bridged)
