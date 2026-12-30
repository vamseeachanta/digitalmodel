"""IEA Wind Task 49 intermediate array, dynamic ends only (#7296).

The pinned source revisions and field locators are in data/dynamic_cables.
These three getCableProps designs are distinct from both families in
cable_cases. Never substitute their stiffness or bend limits by area alone.
"""

from __future__ import annotations

import json
import math
from collections.abc import Sequence
from decimal import Decimal
from pathlib import Path
from typing import Any

import jsonschema
import yaml

from digitalmodel.common.validate import positive
from digitalmodel.data_systems.engineering_databases import (
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.parametrics.case_spec import full_factorial

DEFAULT_DIRECTORY = Path(__file__).resolve().parents[4] / "data" / "dynamic_cables"


def _check_properties(row: dict[str, Any], density: float) -> None:
    """Check Task 49 SI interpretation against FAD 487f901, getCableProps L113–126.

    cableProps_default.yaml L53–60 gives coefficients in mm, MN and kN.m².
    getCableProps L68 defaults g = 9.81 m/s²; the published Task 49 wet
    weights back out the same value (see the #7296 tests).
    """
    area = row["conductor_mm2"]
    if row["id"] != f"dyn_cab_{area:g}":
        raise ValueError("cable id does not match conductor_mm2")
    d = 3 * math.sqrt(area) + 108.7  # mm
    mass = 0.00473 * d**2 - 0.812 * d + 45.03
    expected = {
        "volume_diameter_m": d / 1000,
        "mass_in_air_kg_m": mass,
        "submerged_weight_n_m": (mass - math.pi / 4 * (d / 1000)**2 * density) * 9.81,
        "axial_stiffness_n": 1e6 * (0.04573 * d**2 - 7.689 * d + 524.56),
        "bending_stiffness_n_m2": 1e3 * (0.00876 * d**2 - 2.053 * d + 123.64),
        "minimum_bend_radius_m": 0.015 * d,
    }
    for key, target in expected.items():
        value = row[key]
        if not math.isclose(value, target, rel_tol=1e-12):
            raise ValueError(f"{row['id']} {key} inconsistent with getCableProps")


def load_catalogue(directory: Path | str = DEFAULT_DIRECTORY) -> dict[str, Any]:
    """Read the three fixed designs, checking units, references and completeness."""
    if not isinstance(directory, (str, Path)):
        raise ValueError("directory must be a catalogue path")
    root = Path(directory)
    try:
        schema = json.loads((root / "schema.json").read_text(encoding="utf-8"),
                            object_pairs_hook=_unique_pairs)
        data = json.loads((root / "data.json").read_text(encoding="utf-8"),
                          object_pairs_hook=_unique_pairs)
        sources = yaml.load((root / "sources.yml").read_text(encoding="utf-8"),
                            Loader=_UniqueSafeLoader)
        _finite(data)
        jsonschema.validate(data, schema)
        jsonschema.validate(sources, {"$ref": "#/$defs/sources", "$defs": schema["$defs"]})
    except jsonschema.ValidationError as exc:
        raise ValueError(f"dynamic cable catalogue: {exc.json_path}: {exc.message}") from None
    except (OSError, yaml.YAMLError, jsonschema.SchemaError) as exc:
        raise ValueError("cannot read dynamic cable catalogue or schema") from exc

    for source in sources["citations"].values():
        _citation_address(source["url"])
        if source["revision"] not in source["url"]:
            raise ValueError("source URL must pin the cited revision")
    seen = set()
    for row in data["records"]:
        if row["id"] in seen:
            raise ValueError(f"duplicate cable {row['id']}")
        seen.add(row["id"])
        _check_properties(row, data["layout"]["seawater_density_kg_m3"])
    return {**data, **sources}


def expand_cases(*, bend_radii_m: Sequence[float],
                 directory: Path | str = DEFAULT_DIRECTORY) -> list[dict[str, Any]]:
    """Generate one neutral input per reference cable and assumed bend radius.

    Radii are distinct, finite positive metres. Compare directly with the
    source MBR without rounding. The imposed radius is independent of the
    layout. No equilibrium, actual curvature or design approval is inferred.
    """
    if not isinstance(bend_radii_m, (list, tuple)) or not bend_radii_m:
        raise ValueError("bend_radii_m must be a non-empty list or tuple")
    try:
        radii = [positive("bend_radii_m", value) for value in bend_radii_m]
    except TypeError as exc:
        raise ValueError(str(exc)) from None

    data = load_catalogue(directory)
    layout = data["layout"]
    buoy = layout["buoyancy"]
    # FAD dynamic_cable.py L876–877 measures spacing between centres.
    mid = buoy["midpoint_from_a_m"]
    half = (buoy["count"] - 1) * buoy["spacing_m"] / 2
    cases = []
    for row in data["records"]:
        limit = row["minimum_bend_radius_m"]
        # The case format stores floats. Never export a sub-limit radius as equality.
        for original, radius in zip(bend_radii_m, radii):
            if radius == limit:
                threshold = Decimal(str(limit)) if isinstance(original, Decimal) else limit
                if original < threshold:
                    raise ValueError("bend_radii_m rounds a below-limit radius up to the MBR")
        base = {
            "case_id": row["id"],
            "basis": {
                "status": "synthetic",
                "statement": "Assumed bend radius on a Task 49 reference design. "
                             "EA in N and EI in N.m² assumed from getCableProps scaling.",
                "citations": data["citations"],
            },
            "structure": {
                "configuration": "dynamic array cable",
                "end_a": "platform",
                "end_b": "submarine joint",
                "voltage_kv": layout["voltage_kv"],
                "total_length_m": layout["length_m"],
                "span_m": layout["span_m"],
                "bend_stiffener_at_a": layout["bend_stiffener"],
                "buoyancy": {**buoy, "centres_from_a_m": [mid - half, mid + half]},
            },
            "line_types": [row],
            "environment": {"water_depth_m": layout["water_depth_m"],
                            "seawater_density_kg_per_m3": layout["seawater_density_kg_m3"]},
            "soil": {"model": "not established"},
            "load_case": {"type": "imposed bend", "bend_radius_m": radii[0]},
            "analysis": {
                "method": "Imposed radius minus model MBR. Actual curvature, tension and "
                          "dynamic response are not established.",
                "design_acceptance": "not evaluated",
                "notice": "Screening result. Verify with a qualified engineer before use.",
            },
        }
        for case in full_factorial(base, {"load_case.bend_radius_m": radii}):
            margin = case["load_case"]["bend_radius_m"] - limit
            case["analysis"]["radius_margin_m"] = margin
            case["analysis"]["status"] = "fail" if margin < 0 else "incomplete"
            cases.append(case)
    return cases
