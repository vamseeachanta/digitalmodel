# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Cited spudcan case catalogue, solver-neutral case specs and their screen.

The catalogue in ``data/spudcan_penetration/`` holds published sand-over-clay
field profiles (Hossain et al. 2019, Sites 2 to 5; Site 5 also on its
weighted-average clay strength) and the four-layer Site 1 profile
(``profile_type`` ``layered``), with a citation per row.
``expand_cases`` turns rows and parameter ranges into solver-neutral case
specs (geometry, materials, environment, soil, load case, method, sources).
``evaluate_case`` runs the existing Hu et al. (2015) equations 4-14 screen in
:mod:`digitalmodel.geotechnical.spudcan`.

Limits: water depth is recorded but does not enter the screen, which uses
effective stresses only (buoyancy, dynamics, cyclic loading and scour are
excluded). The post-peak and mobilisation branches are the illustrative
connections documented in the spudcan module. With the illustrative
critical-state friction and crushing-strength assumptions in ``METHOD``, this
screen does not flag Site 2, whereas the source's own Hu et al. (2015)
evaluation does estimate its punch-through (Hossain et al. 2019, section
4.1(c), manuscript p. 13, lines 292-294). Site 4 (stiff clay beyond the Hu
calibration, one leg of three punched through) and Site 5 on its
statistical-average clay strength are not flagged either, as the source
reports for its own Hu evaluation (section 4.1(c)); Site 5 on the
weighted-average strength flags the observed punch-through. At its published
preload the Site 3 screen agrees with the field record (no punch-through).
For alternating sand/clay pairs, an explicitly assumed extension connects
the local two-layer reactions on a common depth axis. The two-layer method
itself still refuses layered rows. No solver writer exists for spudcans yet; the
neutral spec is the interface for one.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any, Iterable

import yaml
from jsonschema import Draft202012Validator, FormatChecker
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.common.validate import non_negative, non_negative_values, positive
from digitalmodel.geotechnical._spudcan_pairs import PAIR_METHOD, PAIR_REFERENCE, evaluate_pairs
from digitalmodel.geotechnical.spudcan import SandOverClay, _check_equivalent_area, punch_through_screen

DATABASE = "spudcan_penetration"
METHOD = {
    "name": "hu_2015_sand_over_clay",
    "reference": "Hu et al. (2015), equations 4-14",
    "url": "https://jack-up.citystgeorges.ac.uk/wp-content/uploads/2025/09/Jackup-2015-11.pdf",
    "assumptions": {
        # Illustrative silica-sand and conical-underside values recorded in
        # examples/data/jackup_screening/inputs.json (method_assumptions).
        "critical_state_friction_deg": 31.0,
        "log_crushing_strength_kpa": 10.0,
        "base_cone_angle_deg": 13.0,
        "basis": "illustrative assumptions; mineralogy and spudcan geometry not qualified",
    },
}


def load_spudcan_cases(directory: str | Path, *,
                       allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated catalogue rows, each with its resolved ``citation``.

    Checks the schema, unit table, row citations, the synthetic opt-in, that
    an observed final penetration range is [low, high] with low <= high (equal
    within ``rel_tol=1e-9`` counts as equal), and the Hu calibration bounds of
    every row (through ``SandOverClay.validate``).

    Raises:
        CatalogueValidationError: files, schema, citations or values fail.
    """
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"),
                            object_pairs_hook=_unique_pairs)
        Draft202012Validator.check_schema(schema)
        if schema["properties"]["database"]["const"] != DATABASE:
            raise CatalogueValidationError("schema database does not match request")
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"),
                          object_pairs_hook=_unique_pairs)
        sources = yaml.load((directory / "sources.yml").read_text(encoding="utf-8"),
                            Loader=_UniqueSafeLoader)
        _finite(data)
        Draft202012Validator(schema, format_checker=FormatChecker()).validate(data)
        Draft202012Validator({"$ref": "#/$defs/sources", "$defs": schema["$defs"]},
                             format_checker=FormatChecker()).validate(sources)
    except CatalogueValidationError:
        raise
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "document"
        raise CatalogueValidationError(f"{location}: {exc.validator} validation failed") from None
    except (OSError, ValueError, TypeError, KeyError, RecursionError,
            yaml.YAMLError, SchemaError):
        raise CatalogueValidationError("cannot read catalogue files or schema") from None
    citations = sources["citations"]
    seen: set[str] = set()
    used: set[str] = set()
    result = []
    for row in data["records"]:
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        if row["citation_id"] not in citations:
            raise CatalogueValidationError("unresolved row citation")
        used.add(row["citation_id"])
        citation = citations[row["citation_id"]]
        _citation_address(citation["url"])
        synthetic = citation["source_class"] == "synthetic_fixture"
        if synthetic != (row["status"] == "synthetic"):
            raise CatalogueValidationError("synthetic row and citation status disagree")
        if synthetic and not allow_synthetic:
            raise CatalogueValidationError("synthetic rows require explicit opt-in")
        observed = row["published"]["observed_final_penetration_m"]
        if observed is not None and observed[0] > observed[1] and not math.isclose(
                observed[0], observed[1], rel_tol=1e-9):
            raise CatalogueValidationError(f"{row['id']}: observed penetration range is reversed")
        try:
            if row["profile_type"] == "layered":
                _check_equivalent_area(**row["spudcan"])
                _check_layers(row["soil"]["layers"])
            else:
                profile_from_row(row).validate()
        except ValueError as exc:
            raise CatalogueValidationError(f"{row['id']}: {exc}") from None
        result.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _check_layers(layers: list[dict[str, Any]]) -> None:
    """Require contiguous layers of positive thickness from the mudline."""
    top = 0.0
    for index, layer in enumerate(layers):
        if not math.isclose(layer["top_m"], top, rel_tol=1e-9, abs_tol=1e-9):
            raise ValueError(f"layer {index} does not start where the layer above ends")
        if layer["bottom_m"] <= layer["top_m"]:
            raise ValueError(f"layer {index} has no thickness")
        if layer["type"] == "clay":
            # The schema checks the top. A linear profile also needs a positive bottom.
            thickness = layer["bottom_m"] - layer["top_m"]
            if layer["su_top_kpa"] + layer["su_gradient_kpa_m"] * thickness <= 0:
                raise ValueError(f"layer {index} clay strength must stay positive at the bottom")
        top = layer["bottom_m"]


def profile_from_row(row: dict[str, Any]) -> SandOverClay:
    """Build the screen profile of a sand-over-clay row with the method's assumptions."""
    if row["profile_type"] != "sand_over_clay":
        raise ValueError(f"{row['id']}: the Hu et al. (2015) two-layer screen needs sand_over_clay")
    soil, spudcan = row["soil"], row["spudcan"]
    assumed = METHOD["assumptions"]
    return SandOverClay(
        diameter_m=spudcan["diameter_m"], area_m2=spudcan["area_m2"],
        sand_thickness_m=soil["sand_thickness_m"],
        interface_su_kpa=soil["interface_su_kpa"],
        clay_gradient_kpa_m=soil["clay_gradient_kpa_m"],
        sand_submerged_weight_kn_m3=soil["sand_submerged_weight_kn_m3"],
        clay_submerged_weight_kn_m3=soil["clay_submerged_weight_kn_m3"],
        relative_density=soil["relative_density"],
        critical_state_friction_deg=assumed["critical_state_friction_deg"],
        log_crushing_strength_kpa=assumed["log_crushing_strength_kpa"],
        base_cone_angle_deg=assumed["base_cone_angle_deg"],
    )


def _range(name: str, values: Iterable[float], *, strict: bool) -> list[float]:
    """Return a non-empty one-dimensional range of distinct finite floats.

    Every entry must be finite and at least zero (greater than zero when
    ``strict``), as ``digitalmodel.common.validate.non_negative_values`` and
    ``positive`` accept: Python or NumPy integers and floats. Booleans, masked
    entries, NaN, infinity, None, time values, complex values and text or
    bytes (as a whole or as an entry) are refused. -0.0 is read as 0.0.
    """
    if isinstance(values, (str, bytes, bytearray, memoryview)):
        # list(b"60") would read the bytes as the integers 54 and 48.
        raise ValueError(f"{name} must be a sequence of numbers, not text or bytes")
    if not hasattr(values, "dtype"):
        values = list(values)
    numbers = non_negative_values(name, values)
    if numbers.ndim != 1 or numbers.size == 0:
        raise ValueError(f"{name} must be a non-empty one-dimensional sequence")
    result = [float(value) + 0.0 for value in numbers]
    if strict:
        result = [positive(name, value) for value in result]
    if len(set(result)) != len(result):
        raise ValueError(f"{name} values must be unique")
    return result


def _tag(value: float) -> str:
    """Return a case-id tag that differs for every pair of distinct floats.

    ``repr`` gives the shortest decimal that reads back as the same float, so
    two different values never share a tag (``f"{value:g}"`` kept 6
    significant figures). A trailing ".0" is dropped, and "." is written "p":
    60.0 -> "60", 1.2 -> "1p2", 1.050001 -> "1p050001".
    """
    text = repr(float(value) + 0.0)
    if text.endswith(".0"):
        text = text[:-2]
    return text.replace(".", "p")


def expand_cases(rows: list[dict[str, Any]], *, water_depths_m: Iterable[float],
                 preload_factors: Iterable[float]) -> list[dict[str, Any]]:
    """Expand rows x water depths x preload factors into neutral case specs.

    The preload of a case is the factor times the row's published preload.

    Accepted domain:
        rows: rows from ``load_spudcan_cases`` (that loader checks their soil
            and geometry). Each row id is non-empty text and the ids are
            distinct; the published preload is a finite real number above
            zero (``validate.positive``). A row without a published preload
            is rejected.
        water_depths_m: a non-empty one-dimensional sequence of distinct
            finite real numbers >= 0 (``validate.non_negative_values``).
        preload_factors: the same, each > 0 (``validate.positive``).
    Booleans, NumPy booleans, masked entries, NaN, None, time values, complex
    values and text are refused for every numeric input.

    Every ``case_id`` is unique: tags keep every digit of the value, and a
    collision raises ``ValueError`` rather than overwrite a case.

    Raises:
        ValueError: an input is outside the domain above.
        TypeError: a row's published preload is not a real number.
    """
    depths = _range("water_depths_m", water_depths_m, strict=False)
    factors = _range("preload_factors", preload_factors, strict=True)
    cases = []
    row_ids: set[str] = set()
    for row in rows:
        row_id = row["id"]
        if not isinstance(row_id, str) or not row_id:
            raise ValueError(f"row id must be non-empty text, got {row_id!r}")
        if row_id in row_ids:
            raise ValueError(f"duplicate row id {row_id!r}")
        row_ids.add(row_id)
        preload = row["published"]["preload_kn"]
        if preload is None:
            raise ValueError(f"{row_id} has no published preload")
        preload = positive(f"{row_id} published preload_kn", preload)
        soil, spudcan = row["soil"], row["spudcan"]
        method = METHOD
        if row["profile_type"] == "layered":
            method = {**METHOD, "name": PAIR_METHOD, "reference": PAIR_REFERENCE}
            materials: dict[str, Any] = {"basis": "per layer, see soil.layers"}
            layers = [dict(layer) for layer in soil["layers"]]
        else:
            materials = {
                "sand": {"submerged_weight_kn_m3": soil["sand_submerged_weight_kn_m3"],
                         "relative_density": soil["relative_density"]},
                "clay": {"submerged_weight_kn_m3": soil["clay_submerged_weight_kn_m3"]},
            }
            layers = [
                {"type": "sand", "top_m": 0.0, "bottom_m": soil["sand_thickness_m"]},
                {"type": "clay", "top_m": soil["sand_thickness_m"], "bottom_m": None,
                 "su_top_kpa": soil["interface_su_kpa"],
                 "su_gradient_kpa_m": soil["clay_gradient_kpa_m"]},
            ]
        for depth in depths:
            for factor in factors:
                cases.append({
                    "case_id": f"{row['id']}_wd{_tag(depth)}_pf{_tag(factor)}",
                    "geometry": {"type": "spudcan", **spudcan,
                                 "base_cone_angle_deg": METHOD["assumptions"]["base_cone_angle_deg"]},
                    "materials": json.loads(json.dumps(materials)),
                    "environment": {"water_depth_m": depth},
                    "soil": {
                        "profile_type": row["profile_type"],
                        "su_datum": soil["su_datum"],
                        "layers": json.loads(json.dumps(layers)),
                    },
                    "load_case": {"type": "vertical_preload",
                                  "preload_kn": positive("preload_kn", factor * preload),
                                  "preload_factor": factor},
                    "method": json.loads(json.dumps(method)),
                    "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                "url": row["citation"]["url"],
                                "locator": row["citation"]["page"],
                                "published": dict(row["published"])},
                })
    if len({case["case_id"] for case in cases}) != len(cases):
        raise ValueError("two cases share a case_id")
    return cases


def _profile_from_spec(spec: dict[str, Any]) -> SandOverClay:
    """Read a two-layer SI case with an explicit clay half-space.

    Sand starts at zero and ends at the positive clay top. Geometry, sand
    density, submerged weights, interface strength and method parameters are
    positive finite reals. The clay strength gradient may also be zero.
    Geometry and method must agree on the cone angle. SandOverClay.validate
    applies the geometric and calibration limits.
    """
    sand, clay = spec["soil"]["layers"]
    if sand.get("type") != "sand" or clay.get("type") != "clay":
        raise ValueError("expected sand over clay")
    thickness = positive("sand bottom_m", sand.get("bottom_m"))
    if (non_negative("sand top_m", sand.get("top_m")) != 0
            or positive("clay top_m", clay.get("top_m")) != thickness):
        raise ValueError("sand and clay must be contiguous from the mudline")
    if "bottom_m" not in clay or clay["bottom_m"] is not None:
        raise ValueError("two-layer screen requires an explicit clay half-space (bottom_m=None)")

    geometry = spec["geometry"]
    materials = spec["materials"]
    assumptions = spec["method"]["assumptions"]
    cone = positive("base_cone_angle_deg", geometry["base_cone_angle_deg"])
    if cone != positive("base_cone_angle_deg", assumptions["base_cone_angle_deg"]):
        raise ValueError("base_cone_angle_deg differs between geometry and method")
    return SandOverClay(
        diameter_m=positive("diameter_m", geometry["diameter_m"]),
        area_m2=positive("area_m2", geometry["area_m2"]),
        sand_thickness_m=thickness,
        interface_su_kpa=positive("su_top_kpa", clay["su_top_kpa"]),
        clay_gradient_kpa_m=non_negative("su_gradient_kpa_m", clay["su_gradient_kpa_m"]),
        sand_submerged_weight_kn_m3=positive(
            "sand submerged_weight_kn_m3", materials["sand"]["submerged_weight_kn_m3"]),
        clay_submerged_weight_kn_m3=positive(
            "clay submerged_weight_kn_m3", materials["clay"]["submerged_weight_kn_m3"]),
        relative_density=positive("relative_density", materials["sand"]["relative_density"]),
        critical_state_friction_deg=positive(
            "critical_state_friction_deg", assumptions["critical_state_friction_deg"]),
        log_crushing_strength_kpa=positive(
            "log_crushing_strength_kpa", assumptions["log_crushing_strength_kpa"]),
        base_cone_angle_deg=cone,
    )


def evaluate_case(spec: dict[str, Any]) -> dict[str, Any]:
    """Screen one case: peak, interface load, punch-through flag, static depths.

    The two-layer case requires contiguous sand over clay with an explicit
    null clay bottom, finite non-negative water depth, and positive finite
    preload and preload factor. Water depth is recorded only.
    ``punch_through_flag`` is True when the resistance falls after the peak and
    the preload reaches that peak. Depths are static force-equilibrium values,
    not dynamic predictions. A False flag is not an acceptance conclusion.
    The assumed alternating-pair screen returns a curve and all loss events.
    Its flag is True for a reached loss and None when risk is not established.
    """
    if spec["method"]["name"] == PAIR_METHOD:
        if spec["soil"]["profile_type"] != "layered":
            raise ValueError("successive pairs require a layered profile")
        return evaluate_pairs(spec)
    if spec["method"]["name"] != METHOD["name"]:
        raise ValueError("unsupported method")
    if spec["soil"]["profile_type"] != "sand_over_clay":
        raise ValueError("the Hu et al. (2015) two-layer screen does not cover a "
                         f"{spec['soil']['profile_type']} profile; not evaluated")
    profile = _profile_from_spec(spec)
    profile.validate()
    non_negative("water_depth_m", spec["environment"]["water_depth_m"])
    factor = positive("preload_factor", spec["load_case"]["preload_factor"])
    preload = positive("preload_kn", spec["load_case"]["preload_kn"])
    screen = punch_through_screen(profile, preload)
    flag = screen.capacity_drop and screen.preload_reaches_peak
    result = {
        "case_id": spec["case_id"],
        "peak_load_kn": screen.peak_load_kn,
        "peak_depth_m": screen.peak_depth_m,
        "interface_load_kn": screen.interface_load_kn,
        "capacity_drop": screen.capacity_drop,
        "preload_reaches_peak": screen.preload_reaches_peak,
        "punch_through_flag": flag,
        "peak_recovery_depth_m": screen.peak_recovery_depth_m,
        "preload_equilibrium_depth_m": screen.preload_equilibrium_depth_m,
        "method": spec["method"]["reference"],
        "sources": spec["sources"]["url"],
    }
    published = spec["sources"]["published"]
    observed = published["observed_punch_through"]
    if observed is not None and factor == 1.0:
        result["published_comparison"] = {
            "observed_punch_through": observed,
            "observed_final_penetration_m": published["observed_final_penetration_m"],
            "agreement": ("screen agrees with the observed outcome" if observed == flag
                          else "screen does not reproduce the observed punch-through"
                          if observed else "screen flags a punch-through that was not observed"),
        }
    return result
