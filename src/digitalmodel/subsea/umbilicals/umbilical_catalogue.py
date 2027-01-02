# ABOUTME: Umbilical line types and configurations from data/umbilicals as solver-neutral case specs (#7296).
# ABOUTME: Cited from public Orcina A02, A03, A04 and C03 example models; matrices via parametrics.case_spec.
"""Umbilical catalogue, loader and case generator (#7296).

Rows come from ``data/umbilicals`` only: equivalent umbilical line types and
the lines that use them in the public Orcina A02, A03, A04 and C03 example models
held in ``docs/domains/orcaflex/examples/modular/``, converted from the
OrcaFlex SI unit system (m, te, kN) to m, kg and N. See the catalogue's
``sources.yml``. They are example model inputs, not manufacturer product data.

``load_umbilicals`` validates the files, joins each row to its citation and
checks that every configuration section names a held line type.
``line_type`` adds closed-form masses per metre for a sea water density:

- displaced mass ``rho_w pi/4 OD^2``;
- submerged mass = mass in air - displaced mass (negative: the section floats).

``base_case_spec`` writes one configuration as a solver-neutral case spec with
the eight sections of ``digitalmodel.parametrics.case_spec.CASE_SPEC_SCHEMA``;
``expand_matrix`` varies dotted paths of it with ``full_factorial``. A varied
water depth changes the configuration, so the cited total length no longer
applies and is set to ``None``. A varied sea water density is carried into
each case's line types and arch buoy, whose masses are worked out again from
it; axes on those derived values, the sections or the total length are refused,
as are two axes where one path lies inside the other.

Not covered (see #7296): cross-section build-up (tubes, hoses, electrical
and fibre elements), allowable tension and stress, bend stiffener geometry,
buoyancy module size and spacing (the buoyancy sections are smeared
equivalent line types), and a solver writer. The A02 steep-S umbilical is
two configurations (``steep_s_upper`` and ``steep_s_lower``) joined at the
6D lumped buoy ``Arch``. Each A02 row holds that buoy as ``arch_buoy``: mass,
displaced volume, initial position, the line end on it and that end's
position in the buoy frame. ``base_case_spec`` writes it to
``structure.arch_buoy`` with the closed-form net buoyancy
``rho_w V - m``. Each ``arch_buoy`` also holds the buoy's ``hydrodynamics``
(height, centres of mass and volume, moments of inertia, drag areas and
coefficients, added mass and hydrodynamic inertia, unit damping force and
moment and their frame (``damping_relative_to``), hydrodynamic mass and
fluid acceleration force coefficients, global and local applied loads, slam
area and slam force data, seabed friction coefficient, total contact area,
null where the example is blank, ``~``), its two seabed
``tethers``, the four ``bridles`` from the buoy to the tethers and their chain
``tether_line_type``; ``base_case_spec`` adds the chain's submerged mass per
metre. Hydrodynamic vectors use buoy axes. Global forces and moments use
global axes. Local forces and moments use buoy axes. Both origins are
relative to the buoy.
Tether and bridle breaking load and the anchors are not held. The A02
pliant-S umbilical (``pliant_s_upper`` and ``pliant_s_lower``) uses the same
line type; its lower line carries the seabed tether link ``Umb tether``
(``tether``: anchor position, arclength from End B, unstretched length and
axial stiffness), which ``base_case_spec`` writes to ``structure.tether``.

Each A02 row also holds its two ``end_connections`` as the example gives
them: connected object, ``position_frame`` (vessel or buoy axes; ``seabed``
is global x, y and height above the seabed), azimuth, declination, gamma and
the end bending stiffness in N.m/rad, held as the string ``infinite`` where
the model gives ``Infinity``. The upper rows hold the ``host`` vessel's
initial position and orientation. ``base_case_spec`` writes both to
``structure``. ``steep_s_assembly.to_modular_spec`` writes the A02 steep-S
assembly for the OrcaFlex modular generator; an ``infinite`` end stiffness
is written as ``math.inf`` and emitted as OrcaFlex ``Infinity``.

``load_case_specs`` puts the load cases of
``digitalmodel.data_systems.environmental_load_cases.generate_cases`` into one
configuration: the caller names the wave theory and, optionally, the current
profile; each case sets Hs, Tp, the wind and current speeds and the
directions. Vessel motion at the host end is not established.
"""

from __future__ import annotations

import copy
import json
import math
from collections.abc import Mapping, Sequence
from pathlib import Path
from typing import Any

import yaml
from jsonschema import Draft202012Validator, FormatChecker
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.common import validate
from digitalmodel.common.validate import in_range, positive
from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.parametrics.case_spec import CaseSpecError, full_factorial, validate_case_spec

DATABASE = "umbilicals"
DEFAULT_CATALOGUE = Path(__file__).resolve().parents[4] / "data" / DATABASE

_GEOMETRY_PATHS = ("environment.water_depth_m",)
#: Spec paths whose values ``base_case_spec`` works out from the catalogue
#: rows and the sea water density, or that feed such a value (the sections
#: give the total length). An axis on one of them, above one or below one is
#: refused: the case would carry values that do not belong together.
_DERIVED_PATHS = ("line_types", "structure.sections", "structure.total_length_m",
                  "structure.arch_buoy")


def load_umbilicals(
    directory: str | Path = DEFAULT_CATALOGUE, *, allow_synthetic: bool = False
) -> dict[str, dict[str, dict[str, Any]]]:
    """Return ``{"line_types": {id: row}, "configurations": {id: row}}``.

    Each row carries its resolved ``citation`` mapping.

    Raises:
        CatalogueValidationError: files, schema, citations or references fail.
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
    used: set[str] = set()
    result: dict[str, dict[str, dict[str, Any]]] = {}
    for group in ("line_types", "configurations"):
        rows: dict[str, dict[str, Any]] = {}
        for row in data[group]:
            if row["id"] in rows:
                raise CatalogueValidationError(f"duplicate {group} id")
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
            rows[row["id"]] = {**row, "citation": citation}
        result[group] = rows
    for config in result["configurations"].values():
        for section in config["sections"]:
            line = result["line_types"].get(section["line_type_id"])
            if line is None:
                raise CatalogueValidationError("configuration section names an unknown line type")
            if line["citation_id"] != config["citation_id"]:
                raise CatalogueValidationError(
                    "configuration section takes a line type from another source")
    for config in result["configurations"].values():
        if "tether" in config:
            length = sum(s["length_m"] for s in config["sections"])
            if config["tether"]["line_arclength_m"] > length:
                raise CatalogueValidationError(
                    f"{config['id']} tether line_arclength_m exceeds line length {length} m")
        arch = config.get("arch_buoy")
        if arch is not None:
            end = config["end_a"] if arch["line_end"] == "End A" else config["end_b"]
            if end != arch["buoy"]:
                raise CatalogueValidationError(
                    "arch buoy is not the line end it names")
            tethers = [t["line"] for t in arch["tethers"]]
            if len(set(tethers)) != len(tethers):
                raise CatalogueValidationError("arch buoy repeats a tether name")
            if any(b["tether"] not in tethers for b in arch["bridles"]):
                raise CatalogueValidationError("arch bridle names a tether the arch does not hold")
    for config in result["configurations"].values():
        _check_end_connections(config)
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _check_end_connections(config: dict[str, Any]) -> None:
    """End connections name the row's ends; the arch end and the host agree with the row."""
    ends = config.get("end_connections")
    if ends is None:
        if "host" in config:
            raise CatalogueValidationError("host given without end connections")
        return
    if [e["end"] for e in ends] != ["End A", "End B"] \
            or [e["object"] for e in ends] != [config["end_a"], config["end_b"]]:
        raise CatalogueValidationError("end connection objects are not the row's End A and End B")
    arch = config.get("arch_buoy")
    if config["citation_id"] == "orcina-a02":
        frames = {"FPSO": "vessel", "Arch": "buoy", "Anchored": "seabed"}
        if any(frames.get(e["object"]) != e["position_frame"] for e in ends):
            raise CatalogueValidationError("A02 end connection frame differs from its object")
    for end in ends:
        if arch is not None and end["object"] == arch["buoy"]:
            if end["end"] != arch["line_end"] or end["position_m"] != arch["position_on_buoy_m"] \
                    or end["position_frame"] != "buoy":
                raise CatalogueValidationError(
                    "arch end connection differs from the arch_buoy line end and position")
    vessel_ends = [e["object"] for e in ends if e["position_frame"] == "vessel"]
    host = config.get("host")
    if host is not None and host["vessel"] not in vessel_ends:
        raise CatalogueValidationError("host vessel is not a vessel end of the line")
    if host is None and vessel_ends:
        raise CatalogueValidationError("a vessel end needs the host row")


def line_type(row: dict[str, Any], seawater_density_kg_m3: float) -> dict[str, Any]:
    """Line type of a row, with displaced and submerged mass per metre.

    Accepted domain: ``row`` is a line type row from ``load_umbilicals``;
    its ``outer_diameter_m`` and ``mass_per_length_kg_m`` are real, finite
    and above zero (the schema holds this, and the function checks both
    with ``digitalmodel.common.validate.positive``).
    ``seawater_density_kg_m3`` is a real, finite scalar above zero (Python
    or NumPy integer or float, Fraction, Decimal), checked with
    ``digitalmodel.common.validate.positive``. Booleans, NumPy booleans,
    masked values, NaN, infinity, None, time spans, dates, complex values
    and text are refused for each of these inputs.

    Raises:
        TypeError: the density, diameter or mass is not a real scalar.
        ValueError: the density, diameter or mass is not finite or not
            above zero.
    """
    rho = validate.positive("seawater density", seawater_density_kg_m3)
    diameter = positive("outer_diameter_m", row["outer_diameter_m"])
    mass = positive("mass_per_length_kg_m", row["mass_per_length_kg_m"])
    displaced = rho * math.pi / 4.0 * diameter ** 2
    keys = ("role", "outer_diameter_m", "bending_stiffness_n_m2", "axial_stiffness_n",
            "torsional_stiffness_n_m2", "minimum_bend_radius_m",
            "normal_added_mass_coefficient", "normal_drag_coefficient",
            "axial_drag_coefficient")
    out = {"name": row["id"], **{key: row[key] for key in keys},
           "mass_in_air_kg_per_m": mass,
           "displaced_mass_kg_per_m": displaced,
           "submerged_mass_kg_per_m": mass - displaced}
    if row["torsional_stiffness_n_m2"] is None:
        out["torsional_note"] = (
            "Stiffness not established (GJ = 0). The line's IncludeTorsion setting controls torsion.")
    if row["minimum_bend_radius_m"] is None:
        out["minimum_bend_radius_note"] = "not established: the source model states none"
    return out


def _source(row: dict[str, Any]) -> str:
    citation = row["citation"]
    return f"{citation['publisher']}, {citation['title']}; {citation['page']}"


def _arch_buoy(arch: dict[str, Any], seawater_density_kg_m3: float) -> dict[str, Any]:
    """Arch buoy row with displaced mass ``rho_w V``, net buoyancy ``rho_w V - m``
    and the submerged mass per metre of its tether line type.

    ``arch`` is an Arch row from ``load_umbilicals``. Water density, buoy
    volume and mass, chain outer diameter and mass per metre must all be
    positive finite real scalars. The catalogue requires all three slam
    inputs, including when their values are zero.
    """
    arch = copy.deepcopy(arch)  # each case owns its tethers, bridles and arrays
    rho = positive("seawater_density_kg_m3", seawater_density_kg_m3)
    volume = positive("volume_m3", arch["volume_m3"])
    mass = positive("mass_kg", arch["mass_kg"])
    chain = arch["tether_line_type"]
    diameter = positive("outer_diameter_m", chain["outer_diameter_m"])
    chain_mass = positive("mass_per_length_kg_m", chain["mass_per_length_kg_m"])
    displaced = rho * volume
    chain_displaced = rho * math.pi / 4.0 * diameter ** 2
    return {**arch, "displaced_mass_kg": displaced,
            "net_buoyancy_kg": displaced - mass,
            "tether_line_type": {**chain, "displaced_mass_kg_per_m": chain_displaced,
                                 "submerged_mass_kg_per_m": chain_mass - chain_displaced},
            "note": ("Tether and bridle minimum breaking loads, anchor type and holding "
                     "capacity, and Arch wave-load data are not established in data/umbilicals.")}


def base_case_spec(config_id: str, directory: str | Path = DEFAULT_CATALOGUE) -> dict[str, Any]:
    """Write one catalogue configuration as a solver-neutral case spec."""
    catalogue = load_umbilicals(directory)
    configs = catalogue["configurations"]
    if config_id not in configs:
        raise ValueError(f"no umbilical configuration {config_id!r}; known: {sorted(configs)}")
    config = configs[config_id]
    rho = config["seawater_density_kg_m3"]
    names = list(dict.fromkeys(s["line_type_id"] for s in config["sections"]))
    spec = {
        "case_id": f"umbilical-{config_id}",
        "basis": {"status": "cited",
                  "statement": f"data/umbilicals configuration {config_id}: {_source(config)}"},
        "structure": {
            "configuration": config["configuration"],
            "end_a": config["end_a"],
            "end_b": config["end_b"],
            "sections": [dict(s) for s in config["sections"]],
            "total_length_m": sum(s["length_m"] for s in config["sections"]),
            **({"tether": dict(config["tether"])} if "tether" in config else {}),
            **({"host": dict(config["host"])} if "host" in config else {}),
            **({"end_connections": [dict(e) for e in config["end_connections"]]}
               if "end_connections" in config else {}),
            **({"arch_buoy": _arch_buoy(config["arch_buoy"], rho)}
               if "arch_buoy" in config else {}),
        },
        "line_types": [line_type(catalogue["line_types"][name], rho) for name in names],
        "environment": {"water_depth_m": config["water_depth_m"],
                        "seawater_density_kg_per_m3": rho,
                        # The source sea states belong to the host models, not the umbilical.
                        "wave": None, "current": None},
        "soil": {"model": "not established: the catalogue holds no seabed data"},
        "load_case": {"type": "static",
                      "note": "no wave or current unless a matrix axis sets environment.wave "
                              "or environment.current; vessel motion is not established"},
        "analysis": {"note": "solver-neutral; statics and dynamics settings are the solver writer's"},
    }
    validate_case_spec(spec)
    return spec


def expand_matrix(
    config_id: str, axes: dict[str, list[Any]], directory: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """Full-factorial matrix of one configuration's case spec over the caller's axes.

    Axis values are study inputs, not catalogue values: each case keeps them in
    ``parameters`` and its basis status is ``synthetic``.

    Accepted domain: ``config_id`` is a configuration in the catalogue;
    ``axes`` is a non-empty dict of dotted paths, each to a non-empty list
    of values that ``full_factorial`` accepts. In every case the water depth
    and the sea water density (``environment.water_depth_m`` and
    ``environment.seawater_density_kg_per_m3``, set by their own axis or by
    an ``environment`` axis) are real, finite and above zero, checked with
    ``digitalmodel.common.validate.positive``. Booleans, NumPy booleans,
    masked values, NaN, infinity, None, time spans, dates, complex values
    and malformed text are refused (by ``full_factorial`` or the check).
    The wave and current are study inputs passed through as given.

    Each case's line types and arch buoy are worked out from that case's
    density, so a density axis changes the displaced and submerged masses
    and the arch buoy's net buoyancy. An axis on a derived path (see
    ``_DERIVED_PATHS``: the line types, sections, total length and arch
    buoy), on a path above one (``structure``) or below one is refused.
    Two axes where one path lies inside the other (``environment`` and
    ``environment.seawater_density_kg_per_m3``) are refused: both would set
    the inner value. Each case owns its arch buoy data (a deep copy).

    Raises:
        CaseSpecError: axes are not a dict, are empty or malformed, overlap,
            name a derived path, or give duplicate cases.
        TypeError: a depth or density is not a real scalar.
        ValueError: unknown configuration, or a depth or density that is not
            finite or not above zero.
    """
    if not isinstance(axes, dict):
        raise CaseSpecError(f"axes must be a dict of paths to value lists, got {axes!r}")
    named = [path for path in axes if isinstance(path, str)]  # full_factorial names a bad path
    for path in named:
        for other in named:
            if other.startswith(path + "."):
                raise CaseSpecError(
                    f"axes {path!r} and {other!r} overlap: both would set {other}, and "
                    "the cases would share one value; vary it through one axis only")
        for derived in _DERIVED_PATHS:
            if path == derived or path.startswith(derived + ".") \
                    or derived.startswith(path + "."):
                raise CaseSpecError(
                    f"path {path!r} cannot be varied: {derived} is worked out from the "
                    "catalogue rows and the sea water density; vary those inputs instead")
    catalogue = load_umbilicals(directory)
    base = base_case_spec(config_id, directory)
    config = catalogue["configurations"][config_id]
    names = [lt["name"] for lt in base["line_types"]]
    if any(path in axes for path in _GEOMETRY_PATHS):
        base["structure"]["total_length_m"] = None
        base["structure"]["total_length_note"] = (
            "not established: water depth is varied, so the cited section lengths "
            "no longer give the configuration; the study must size them")
    base["basis"] = {
        "status": "synthetic",
        "statement": (f"parametric variation of cited configuration {config_id}; the values "
                      "in parameters are study axes chosen by the caller, not cited values"),
    }
    cases = full_factorial(base, axes)
    for case in cases:
        env = case["environment"]
        validate.positive("environment.water_depth_m", env.get("water_depth_m"))
        rho = validate.positive("environment.seawater_density_kg_per_m3",
                                env.get("seawater_density_kg_per_m3"))
        case["line_types"] = [line_type(catalogue["line_types"][name], rho) for name in names]
        if "arch_buoy" in config:
            case["structure"]["arch_buoy"] = _arch_buoy(config["arch_buoy"], rho)
        validate_case_spec(case)
    return cases


def load_case_specs(
    config_id: str,
    load_cases: Sequence[Mapping[str, Any]],
    *,
    wave: Mapping[str, Any],
    current_profile: Sequence[Sequence[float]] | None = None,
    directory: str | Path = DEFAULT_CATALOGUE,
) -> list[dict[str, Any]]:
    """One case spec per environmental load case for a catalogue configuration.

    The catalogue base spec holds ``wave: None`` and ``current: None`` (the
    source sea states belong to the host models), which
    ``environmental_load_cases.to_case_specs`` refuses. This fills them with
    the caller's study inputs and then calls ``to_case_specs``.

    Args:
        config_id: A configuration in ``data/umbilicals``.
        load_cases: Output of ``environmental_load_cases.generate_cases``.
        wave: Wave settings the load case does not give: a nonempty
            ``theory`` and its other parameters (for example a JONSWAP
            ``gamma`` in (1, 7]). Hs and Tp come from each load case; a wave height or
            period here is refused.
        current_profile: ``[[depth_m, factor], ...]`` with ``[0, 1]`` first;
            ``None`` leaves the generator's uniform default.
        directory: Catalogue directory.

    The wave theory, profile and metocean values are study inputs, so each
    spec's basis status is ``synthetic``; the configuration itself stays cited
    in the statement and the load case keeps its provenance.

    Raises:
        ValueError: unknown configuration or no load cases.
        CaseSpecError: a wave that is not a mapping or lacks a theory, a
            parameter the load case sets, an invalid profile or load case.
    """
    if not isinstance(wave, Mapping):
        raise CaseSpecError("wave: expected a mapping with the wave theory, "
                            f"got {type(wave).__name__}")
    base = base_case_spec(config_id, directory)
    settings = copy.deepcopy(dict(wave))
    if "gamma" in settings:
        # Match the modular generator WaveTrain field and keep the omitted default.
        try:
            settings["gamma"] = in_range("wave.gamma", settings["gamma"], 1, 7, low_inclusive=False)
        except (TypeError, ValueError) as exc:
            raise CaseSpecError(str(exc)) from exc
    base["environment"]["wave"] = settings
    base["environment"]["current"] = ({} if current_profile is None
                                      else {"profile": copy.deepcopy(current_profile)})
    base["basis"] = {
        "status": "synthetic",
        "statement": (f"{base['basis']['statement']}; with environmental load cases whose "
                      "wave theory, current profile and metocean values are study inputs "
                      "(see load_case.provenance)"),
    }
    base["load_case"] = {
        "note": ("environmental load case; vessel motion at the host end is not "
                 "established, and the analysis type is the study's"),
    }
    # Imported here: environmental_load_cases imports regional data at module level.
    from digitalmodel.data_systems.environmental_load_cases import to_case_specs

    return to_case_specs(load_cases, base)
