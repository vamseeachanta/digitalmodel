"""Marine drilling riser stack-ups: cited catalogue, weight hand check, neutral case specs (#7293).

The catalogue in ``data/drilling_riser_stackups/`` holds drilling riser
stack-ups read from public examples, one citation per row. The first row is
the public OrcaFlex example B01 "Drilling riser" (Orcina, OrcaFlex 11.5e),
whose converted copy is held in ``docs/domains/orcaflex/examples/modular/B01/``.
Every number equals the example value times its unit factor
(``SOURCE_FIELDS``); a test reads the example back so the two cannot drift.
The example uses OrcaFlex SI units: m, te, kN and kPa. The row's
``source_environment`` also holds the Dean stream wave's
``wave_stream_function_order`` (B01: 5), which ``base_case_spec`` carries as
``environment.wave.stream_function_order``.

``effective_mass_per_length`` is a closed-form hand check of the riser's
effective (apparent) mass per metre, steel plus internal mud less displaced
seawater, for the main tube and each choke or kill line. It is not a static
solution and does not include buoyancy, LMRP or BOP masses, which the example
does not give (``gaps``; the schema requires both gap keys this function and
``base_case_spec`` read, so a row without them fails at load).

The flex joint is the example's line "Flex Joint Rigid Piece": rigid at the
Flex Joint buoy and 120 (OrcaFlex SI connection bending stiffness; kN.m/deg
assumed, not confirmed in the OrcaFlex help) at its lower end. The catalogue
records it in ``flex_joint`` and ``SOURCE_FIELDS`` reads it back.

``base_case_spec`` writes a row as a solver-neutral case spec
(``digitalmodel.parametrics.case_spec``); ``expand_matrix`` varies water
depth, mud density and wave height with ``full_factorial``. A varied water
depth leaves the riser length unset (``None``) for the stack-up designer or
solver to supply. Its axes accept water depth > 0, mud density >= 0 and wave
height >= 0 (zero is still water). The stored example requires positive
mud density. A case can override it with zero for empty contents.
``bop_stack`` returns a BOP record of ``bop_stacks``: the
first is the BOP of the public example B06 "Running BOP" (mass, inertia,
centre of mass and cylinder stack), which is not the stack of the B01 riser;
``bop_apparent_mass`` is its displaced-volume hand check.
:mod:`digitalmodel.riser_database.drilling_riser_bridge` writes a case as a
modular-generator spec, with the B01 nonlinear spring links attached to their common tensioner ring.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Any

import numpy as np
import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import SchemaError, ValidationError

from digitalmodel.common import validate as _v
from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    _citation_address,
    _finite,
    _unique_pairs,
    _UniqueSafeLoader,
)
from digitalmodel.parametrics.case_spec import full_factorial, validate_case_spec

DATABASE = "drilling_riser_stackups"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE

TE = 1000.0  # kg per te
KPA = 1000.0  # Pa per kPa
KN = 1000.0  # N per kN

_LT = "05_line_types.yml"
_ENV = "03_environment.yml"
_LINKS = "11_links.yml"
_RING = ("6DBuoys", ("Name", "Tensioner Ring"))
_CONN = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
         "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")
_SECTIONS = "LineType, Length, TargetSegmentLength"


def _lt(name: str, key: str, *rest: Any) -> tuple[Any, ...]:
    return ("LineTypes", ("Name", name), key, *rest)


def _line(name: str, *rest: Any) -> tuple[Any, ...]:
    return ("Lines", ("Name", name), *rest)


# Catalogue field -> (include file, key path, unit factor). A path element
# ("Name", value) selects the list item with that name.
SOURCE_FIELDS: dict[str, tuple[str, tuple[Any, ...], float]] = {
    "water_depth_m": (_ENV, ("Environment", "WaterDepth"), 1.0),
    "seawater_density_kg_m3": (_ENV, ("Environment", "Density"), TE),
    "host_draught_m": ("06_vessels.yml", ("Vessels", ("Name", "Semisub"), "Draught"), 1.0),
    "riser_pipe.outer_diameter_m": (_LT, _lt('24" RISER', "OD"), 1.0),
    "riser_pipe.inner_diameter_m": (_LT, _lt('24" RISER', "ID"), 1.0),
    "riser_pipe.steel_density_kg_m3": (_LT, _lt('24" RISER', "MaterialDensity"), TE),
    "riser_pipe.youngs_modulus_pa": (_LT, _lt('24" RISER', "E"), KPA),
    "riser_pipe.poisson_ratio": (_LT, _lt('24" RISER', "PoissonRatio"), 1.0),
    "riser_pipe.drag_coefficient_normal": (_LT, _lt('24" RISER', "Cdn"), 1.0),
    "riser_pipe.added_mass_coefficient_normal": (_LT, _lt('24" RISER', "Can"), 1.0),
    "riser_length_m": ("07_lines.yml", _line("Riser", _SECTIONS, 0, 1), 1.0),
    "slip_joint.length_m": ("07_lines.yml", _line("Riser Slip Joint", "Sections", 0, "Length"), 1.0),
    "slip_joint.outer_diameter_m": (_LT, _lt("Slip Joint", "OD"), 1.0),
    "slip_joint.inner_diameter_m": (_LT, _lt("Slip Joint", "ID"), 1.0),
    "slip_joint.mass_per_length_kg_m": (_LT, _lt("Slip Joint", "MassPerUnitLength"), TE),
    "slip_joint.bending_stiffness_nm2": (_LT, _lt("Slip Joint", "EI", 0), KN),
    "choke_and_kill.outer_diameter_m": (_LT, _lt("Choke and Kill", "OD"), 1.0),
    "choke_and_kill.inner_diameter_m": (_LT, _lt("Choke and Kill", "ID"), 1.0),
    "choke_and_kill.offset_from_riser_axis_m": ("07_lines.yml", _line("Choke", _CONN, 0, 1), 1.0),
    "drill_pipe.outer_diameter_m": (_LT, _lt("Drill Pipe", "OD"), 1.0),
    "drill_pipe.inner_diameter_m": (_LT, _lt("Drill Pipe", "ID"), 1.0),
    "mud_density_kg_m3": ("07_lines.yml", _line("Riser", "ContentsDensity"), TE),
    "tensioner_ring.mass_kg": ("08_buoys.yml", (*_RING, "Mass"), TE),
    "tensioner_ring.volume_m3": ("08_buoys.yml", (*_RING, "Volume"), 1.0),
    "tensioner_ring.height_m": ("08_buoys.yml", (*_RING, "Height"), 1.0),
    # End B (lower end) x-bending; y is "~" (same as x). Unit kN.m/deg assumed.
    "flex_joint.lower_end_bending_stiffness_kn_m_per_deg": ("07_lines.yml", _line(
        "Flex Joint Rigid Piece", "ConnectionxBendingStiffness, ConnectionyBendingStiffness",
        1, 0), 1.0),
    "tensioners.connection_height_on_host_m": (_LINKS, (
        "Links", ("Name", "Tens_AFT"),
        "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo", 0, 3), 1.0),
    "tensioners.damping_kn_s_m": (_LINKS, ("Links", ("Name", "Tens_AFT"), "DampingConstant"), 1.0),
    "source_environment.wave_height_m": (_ENV, ("Environment", "WaveTrains", 0, "WaveHeight"), 1.0),
    "source_environment.wave_period_s": (_ENV, ("Environment", "WaveTrains", 0, "WavePeriod"), 1.0),
    "source_environment.wave_direction_deg": (
        _ENV, ("Environment", "WaveTrains", 0, "WaveDirection"), 1.0),
    "source_environment.wave_stream_function_order": (
        _ENV, ("Environment", "WaveTrains", 0, "WaveStreamFunctionOrder"), 1.0),
    "source_environment.current_reference_speed_m_s": (_ENV, ("Environment", "RefCurrentSpeed"), 1.0),
    "source_environment.current_reference_direction_deg": (
        _ENV, ("Environment", "RefCurrentDirection"), 1.0),
}
_CURRENT_PROFILE = "CurrentDepth, CurrentFactor, CurrentRotation"
TENSIONER_LINKS = ("Tens_AFT", "Tens_FWD", "Tens_STBD", "Tens_PORT")
CHOKE_AND_KILL_LINES = ("Choke", "Kill")


def _read_include(source_dir: Path, name: str) -> Any:
    return yaml.safe_load((source_dir / "includes" / name).read_text(encoding="utf-8"))


def _walk(value: Any, path: tuple[Any, ...]) -> Any:
    for part in path:
        if isinstance(part, tuple):
            key, wanted = part
            value = next(item for item in value if item.get(key) == wanted)
        else:
            value = value[part]
    return value


def _source_dir(row: dict[str, Any]) -> Path:
    return ROOT / row["source_dir"]


def source_value(row: dict[str, Any], field: str) -> float:
    """Return the example value for a ``SOURCE_FIELDS`` entry, in catalogue units."""
    include, path, factor = SOURCE_FIELDS[field]
    return float(_walk(_read_include(_source_dir(row), include), path)) * factor


def source_tensioners(row: dict[str, Any]) -> list[list[list[float]]]:
    """Link length-tension tables (m, kN) of the example's tensioner links, in link order.

    The source column is OrcaFlex SpringLength (total link length), not tensioner stroke.
    """
    links = _read_include(_source_dir(row), _LINKS)["Links"]
    tables = []
    for name in TENSIONER_LINKS:
        link = next(item for item in links if item["Name"] == name)
        tables.append([[float(x), float(t)] for x, t in link["SpringLength, SpringTension"]])
    return tables


def source_current_profile(row: dict[str, Any]) -> list[list[float]]:
    """Current profile rows (depth m, factor, rotation deg) of the example's environment."""
    env = _read_include(_source_dir(row), _ENV)["Environment"]
    return [[float(d), float(f), float(r)] for d, f, r in env[_CURRENT_PROFILE]]


def source_choke_and_kill_lengths(row: dict[str, Any]) -> list[float]:
    """Total section length (m) of each choke and kill line of the example."""
    lines = _read_include(_source_dir(row), "07_lines.yml")["Lines"]
    return [sum(float(s[1]) for s in next(item for item in lines if item["Name"] == name)[_SECTIONS])
            for name in CHOKE_AND_KILL_LINES]


def catalogue_value(row: dict[str, Any], field: str) -> float:
    """Return the catalogue number at a dotted ``SOURCE_FIELDS`` path."""
    value: Any = row
    for part in field.split("."):
        value = value[part]
    return float(value)


def _read_catalogue(directory: Path) -> tuple[dict[str, Any], dict[str, Any]]:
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
        Draft202012Validator(schema).validate(data)
        Draft202012Validator({"$ref": "#/$defs/sources", "$defs": schema["$defs"]}).validate(sources)
    except CatalogueValidationError:
        raise
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "document"
        raise CatalogueValidationError(f"{location}: {exc.validator} validation failed") from None
    except (OSError, ValueError, TypeError, KeyError, RecursionError,
            yaml.YAMLError, SchemaError):
        raise CatalogueValidationError("cannot read catalogue files or schema") from None
    return data, sources


def _cited(data: dict[str, Any], sources: dict[str, Any], key: str, *,
           allow_synthetic: bool) -> list[dict[str, Any]]:
    """Rows of ``data[key]`` with their citations; every citation must be used once or more."""
    citations = sources["citations"]
    seen: set[str] = set()
    result = []
    for row in data.get(key, []):
        if row["id"] in seen:
            raise CatalogueValidationError("duplicate row id")
        seen.add(row["id"])
        if row["citation_id"] not in citations:
            raise CatalogueValidationError("unresolved row citation")
        citation = citations[row["citation_id"]]
        _citation_address(citation["url"])
        synthetic = citation["source_class"] == "synthetic_fixture"
        if synthetic != (row["status"] == "synthetic"):
            raise CatalogueValidationError("synthetic row and citation status disagree")
        if synthetic and not allow_synthetic:
            raise CatalogueValidationError("synthetic rows require explicit opt-in")
        result.append({**row, "citation": citation})
    used = {row["citation_id"] for part in ("records", "bop_stacks") for row in data.get(part, [])}
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


# Row fields the code reads, checked against every catalogue whatever schema
# its directory supplies: an older catalogue (no flex joint or ring, gaps
# without ``buoyancy`` or ``lmrp_bop``) declares the same schema_version, so
# its own schema would pass it and ``base_case_spec`` would fail later.
_GAP_TEXT = {"type": "string", "pattern": "^not established: \\S"}
_ROW_FIELDS_READ = {
    "type": "object",
    "required": ["flex_joint", "gaps", "tensioner_ring"],
    "properties": {
        "tensioner_ring": {"type": "object", "required": ["mass_kg", "volume_m3", "height_m"]},
        "flex_joint": {
            "type": "object",
            "required": ["source_line", "upper_end",
                         "lower_end_bending_stiffness_kn_m_per_deg", "stiffness_unit_basis"],
            "properties": {
                "source_line": {"type": "string", "pattern": "\\S"},
                "upper_end": {"type": "string", "pattern": "^(rigid|not established): \\S"},
                "lower_end_bending_stiffness_kn_m_per_deg": {"anyOf": [
                    {"type": "number", "exclusiveMinimum": 0}, _GAP_TEXT]},
                "stiffness_unit_basis": {"type": "string",
                                         "pattern": "^(assumed|confirmed): \\S"},
            },
        },
        "gaps": {"type": "object", "required": ["buoyancy", "lmrp_bop"],
                 "properties": {"buoyancy": _GAP_TEXT, "lmrp_bop": _GAP_TEXT}},
    },
}


def _check_fields_read(row: dict[str, Any]) -> None:
    try:
        Draft202012Validator(_ROW_FIELDS_READ).validate(row)
    except ValidationError as exc:
        location = ".".join(str(part) for part in exc.absolute_path) or "row"
        detail = f" ({exc.message})" if exc.validator == "required" else ""
        raise CatalogueValidationError(
            f"row {row.get('id')!r} {location}: {exc.validator} validation failed{detail} "
            "(older catalogues may need migration)") from None


def load_stackups(directory: str | Path = DATABASE_DIR, *,
                  allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Besides the directory's own schema, every row must carry the fields the
    case generators read (``_ROW_FIELDS_READ``), so a catalogue written before
    the ``flex_joint`` or ``tensioner_ring`` record fails at load.

    Raises:
        CatalogueValidationError: files, schema, citations or the fields read fail.
    """
    data, sources = _read_catalogue(Path(directory))
    rows = _cited(data, sources, "records", allow_synthetic=allow_synthetic)
    for row in rows:
        _check_fields_read(row)
        for key in ("riser_pipe", "slip_joint", "choke_and_kill", "drill_pipe"):
            if row[key]["inner_diameter_m"] >= row[key]["outer_diameter_m"]:
                raise CatalogueValidationError(f"{key} inner diameter must be below outer diameter")
        env = row["source_environment"]
        if "wave_stream_function_order" in env and env["wave_theory"] != "dean_stream":
            raise CatalogueValidationError(
                "a wave stream function order applies to a dean_stream wave only")
    return rows


def load_bop_stacks(directory: str | Path = DATABASE_DIR, *,
                    allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return the validated ``bop_stacks`` records, each with its resolved ``citation``.

    Raises:
        CatalogueValidationError: files, schema or citations fail, or a
            cylinder bore is not below its outer diameter.
    """
    data, sources = _read_catalogue(Path(directory))
    stacks = _cited(data, sources, "bop_stacks", allow_synthetic=allow_synthetic)
    for stack in stacks:
        if any(c["inner_diameter_m"] >= c["outer_diameter_m"] for c in stack["cylinders"]):
            raise CatalogueValidationError("cylinder inner diameter must be below outer diameter")
    return stacks


def bop_stack(stack_id: str, directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Return one validated BOP stack record with its citation."""
    stacks = {stack["id"]: stack for stack in load_bop_stacks(directory)}
    if stack_id not in stacks:
        raise ValueError(f"no BOP stack {stack_id!r}; known: {sorted(stacks)}")
    return stacks[stack_id]


def _diameters(od: float, bore: float) -> tuple[float, float]:
    outer = _v.positive("outer diameter", od)
    inner = _v.in_range("inner diameter", bore, 0, outer, high_inclusive=False)
    return outer, inner


def bop_apparent_mass(stack: dict[str, Any]) -> dict[str, float]:
    """Hand check of a BOP stack's displaced volume and apparent mass in sea water.

    ``V = sum(pi/4 (D_o^2 - D_i^2) L)`` over the listed cylinders, the stack
    fully submerged; ``m_apparent = m - rho_w V``. Masses, not weights: no
    value of gravity is assumed. The cylinders are the example's hydrodynamic
    stack, so ``V`` is the displaced volume the example's model uses, not a
    measured BOP volume.
    """
    if not stack.get("cylinders"):
        raise ValueError("BOP stack requires cylinder geometry")
    volume = height = 0.0
    for c in stack["cylinders"]:
        od, bore = _diameters(c["outer_diameter_m"], c["inner_diameter_m"])
        length = _v.positive("cylinder length", c["length_m"])
        volume += math.pi / 4.0 * (od**2 - bore**2) * length
        height += length
    return {
        "displaced_volume_m3": volume,
        "height_m": height,
        "apparent_mass_kg": stack["mass_kg"] - stack["seawater_density_kg_m3"] * volume,
    }


def stackup_row(row_id: str, directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Return one validated catalogue row with its citation."""
    rows = {row["id"]: row for row in load_stackups(directory)}
    if row_id not in rows:
        raise ValueError(f"no drilling riser stack-up row {row_id!r}; known: {sorted(rows)}")
    return rows[row_id]


def _tube(od: float, bore: float, steel: float, mud: float, sea: float) -> dict[str, float]:
    od, bore = _diameters(od, bore)
    steel_kg = steel * math.pi / 4.0 * (od**2 - bore**2)
    mud_kg = mud * math.pi / 4.0 * bore**2
    displaced = sea * math.pi / 4.0 * od**2
    return {"steel_kg_m": steel_kg, "contents_kg_m": mud_kg, "displaced_kg_m": displaced,
            "effective_kg_m": steel_kg + mud_kg - displaced}


def _row_number(row: dict[str, Any], *path: str) -> Any:
    value: Any = row
    try:
        for part in path:
            value = value[part]
    except (KeyError, TypeError, IndexError):
        raise ValueError(f"row has no {'.'.join(path)}") from None
    return value


def effective_mass_per_length(row: dict[str, Any],
                              mud_density_kg_m3: float | None = None) -> dict[str, Any]:
    """Closed-form effective mass per metre: steel + mud - displaced seawater (kg/m).

    Main tube and each choke or kill line (both steel at the riser pipe
    density and full of mud). Multiply by g for effective weight. Buoyancy
    modules, LMRP and BOP are not included (not established in the row).

    Accepted domain: ``row`` is a catalogue row (``load_stackups``) whose
    densities and diameters are real, finite and > 0, with each inner
    diameter below its outer diameter, a choke and kill count that is a whole
    number >= 0, and text ``gaps.buoyancy`` and ``gaps.lmrp_bop``.
    ``mud_density_kg_m3`` is ``None`` (the row's value) or real, finite and
    >= 0. Python and NumPy integers and floats are accepted; booleans, None
    row values, NaN, infinities, masked entries, dates, times, time spans,
    complex values and text are refused with ``ValueError`` or ``TypeError``.
    """
    mud_raw = row["mud_density_kg_m3"] if mud_density_kg_m3 is None else mud_density_kg_m3
    mud = _v.non_negative("mud density (kg/m3)", mud_raw)
    steel = _v.positive("riser_pipe.steel_density_kg_m3",
                        _row_number(row, "riser_pipe", "steel_density_kg_m3"))
    sea = _v.positive("seawater_density_kg_m3", _row_number(row, "seawater_density_kg_m3"))
    tubes = {}
    for key in ("riser_pipe", "choke_and_kill"):
        od = _v.positive(f"{key}.outer_diameter_m", _row_number(row, key, "outer_diameter_m"))
        bore = _v.positive(f"{key}.inner_diameter_m", _row_number(row, key, "inner_diameter_m"))
        if bore >= od:
            raise ValueError(f"{key} inner diameter must be below outer diameter")
        tubes[key] = _tube(od, bore, steel, mud, sea)
    count = _v.non_negative("choke_and_kill.count", _row_number(row, "choke_and_kill", "count"))
    if not count.is_integer():
        raise ValueError(f"choke_and_kill.count must be a whole number, got {count!r}")
    excluded = []
    for key in ("buoyancy", "lmrp_bop"):
        gap = _row_number(row, "gaps", key)
        if not isinstance(gap, str):
            raise ValueError(f"row gaps.{key} must be text")
        excluded.append(gap)
    main, ck = tubes["riser_pipe"], tubes["choke_and_kill"]
    return {"main_tube": main, "choke_and_kill_each": ck,
            "total_effective_kg_m": main["effective_kg_m"] + count * ck["effective_kg_m"],
            "excluded": excluded}


def _source(row: dict[str, Any]) -> str:
    c = row["citation"]
    return f"{c['publisher']}, {c['title']}, {c['revision']}, {c['page']}, {c['table']}"


def base_case_spec(row_id: str, directory: str | Path = DATABASE_DIR) -> dict[str, Any]:
    """Write one catalogue row as a solver-neutral case spec."""
    row = stackup_row(row_id, directory)
    pipe = row["riser_pipe"]
    env = row["source_environment"]
    spec = {
        "case_id": f"drilling-riser-{row['id']}",
        "basis": {"status": "cited",
                  "statement": f"data/{DATABASE} row {row['id']}: {_source(row)}"},
        "structure": {
            "riser_type": "marine drilling riser",
            "host_type": row["host_type"],
            "host_draught_m": row["host_draught_m"],
            "riser_length_m": row["riser_length_m"],
            "contents_density_kg_per_m3": row["mud_density_kg_m3"],
            "slip_joint": dict(row["slip_joint"]),
            "choke_and_kill": dict(row["choke_and_kill"]),
            "drill_pipe": dict(row["drill_pipe"]),
            "tensioner_ring": dict(row["tensioner_ring"]),
            "tensioners": {**row["tensioners"],
                           "link_length_tension_m_kn": [list(p) for p in row["tensioners"]["link_length_tension_m_kn"]]},
            "buoyancy": row["gaps"]["buoyancy"],
            "lmrp_bop": row["gaps"]["lmrp_bop"],
            "flex_joint": dict(row["flex_joint"]),
        },
        "line_types": [{
            "name": f"{row['id']}-riser-pipe",
            "outer_diameter_m": pipe["outer_diameter_m"],
            "inner_diameter_m": pipe["inner_diameter_m"],
            "steel_density_kg_per_m3": pipe["steel_density_kg_m3"],
            "youngs_modulus_pa": pipe["youngs_modulus_pa"],
            "poisson_ratio": pipe["poisson_ratio"],
            "drag_coefficient": pipe["drag_coefficient_normal"],
            "added_mass_coefficient": pipe["added_mass_coefficient_normal"],
        }],
        "environment": {
            "water_depth_m": row["water_depth_m"],
            "seawater_density_kg_per_m3": row["seawater_density_kg_m3"],
            "wave": {"type": env["wave_theory"], "height_m": env["wave_height_m"],
                     "period_s": env["wave_period_s"], "heading_deg": env["wave_direction_deg"],
                     **({"stream_function_order": env["wave_stream_function_order"]}
                        if "wave_stream_function_order" in env else {})},
            "current": {"reference_speed_m_per_s": env["current_reference_speed_m_s"],
                        "reference_direction_deg": env["current_reference_direction_deg"],
                        "profile_depth_m_factor_rotation_deg": [
                            list(p) for p in env["current_profile_depth_m_factor_rotation_deg"]]},
        },
        "soil": {"type": "not established", "status": "the riser ends at the BOP; no soil model"},
        "load_case": {"type": "regular_wave", "name": "connected"},
        "analysis": {"note": "solver-neutral; statics and dynamics settings are the solver writer's"},
    }
    validate_case_spec(spec)
    return spec


_Axis = list[float] | tuple[float, ...] | range | np.ndarray
_AXES = (
    # (argument, case path, validate check)
    ("water_depths_m", "environment.water_depth_m", _v.positive),
    ("mud_densities_kg_m3", "structure.contents_density_kg_per_m3", _v.non_negative),
    ("wave_heights_m", "environment.wave.height_m", _v.non_negative),
)


def expand_matrix(row_id: str, *, water_depths_m: _Axis, mud_densities_kg_m3: _Axis,
                  wave_heights_m: _Axis,
                  directory: str | Path = DATABASE_DIR) -> list[dict[str, Any]]:
    """Water depth x mud density x wave height, last axis fastest.

    A water depth other than the row's own sets ``structure.riser_length_m``
    to ``None``: the cited length belongs to the cited depth.

    Each axis is a non-empty list, tuple, range or one-dimensional NumPy
    array of distinct finite reals (Python and NumPy integers and floats,
    Decimal or Fraction). Depth must be positive. Mud density and wave height
    must be non-negative. Zero means empty contents or still water, respectively.
    Iterators are refused.
    Booleans, None, NaN, infinities, masked entries, dates, times, time spans,
    complex values and text are refused with a ``ValueError`` naming the axis.
    """
    given = {"water_depths_m": water_depths_m, "mud_densities_kg_m3": mud_densities_kg_m3,
             "wave_heights_m": wave_heights_m}
    axes = {}
    for name, path, check in _AXES:
        values = given[name]
        try:
            if not isinstance(values, (list, tuple, range, np.ndarray)):
                raise ValueError("expected a list, tuple, range or NumPy array")
            numbers = _v.finite_values(name, values)
            if numbers.ndim != 1 or not numbers.size:
                raise ValueError(f"{name} must be non-empty and one-dimensional")
            for i, number in enumerate(numbers):
                check(f"{name}[{i}]", number)
        except (TypeError, ValueError, np.ma.MaskError) as exc:
            raise ValueError(f"axis {name}: {exc}") from None
        axes[path] = list(values)
    base = base_case_spec(row_id, directory)
    cases = full_factorial(base, axes)
    own = base["environment"]["water_depth_m"]
    for case in cases:
        if case["environment"]["water_depth_m"] != own:
            case["structure"]["riser_length_m"] = None
    return cases
