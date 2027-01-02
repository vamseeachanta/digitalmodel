"""Steel lazy-wave risers (SLWR): cited catalogue, neutral case specs, OrcaFlex bridge.

The catalogue in ``data/steel_lazy_wave_risers/`` holds SLWR configurations
read from public examples, one citation per row. The first row is the public
OrcaFlex example A05 "Lazy wave with FPSO" (Orcina, OrcaFlex 11.5e), whose
converted copy is held in ``docs/domains/orcaflex/examples/modular/A05/``.
Every number equals the example value times its unit factor
(``SOURCE_FIELDS``); a test reads the example files back so the two cannot
drift. The example's units are ft, lb, kip and ksf.

``expand_cases`` turns rows x water depths x regular waves x contents
conditions into solver-neutral case specs. ``to_modular_spec`` writes one as
a ``ProjectInputSpec`` dictionary for the OrcaFlex modular generator riser
builders. Nothing is run in a licensed solver.

Limits:
- A water depth other than the row's own scales every section after the flex
  joint and the anchor offset by the depth ratio. That keeps the layout
  similar; it does not establish a static configuration, which the solver
  finds.
- Normal drag follows the example's Reynolds-number tables: "Generic Drag"
  for the flex joint and bare sections, "Lazy Buoyed drag" for the buoyed
  section, each carried in the row (``drag_reynolds_tables``) and the neutral
  spec, and written by the bridge as OrcaFlex variable data that the line
  types name, with the example's kinematic viscosity (15e-6 ft2/s) and
  flow-direction Reynolds number. The straked section keeps its constant
  Cdn of 1.6. ``drag_subcritical`` holds each table's first value, the
  plateau below Re 2.4e5. Axial drag follows the example's line types
  (``drag_axial``: flex joint and bare Cdz 0.008, straked 0.25, buoyed axial
  Cd 0.100807126929134), and the buoyed section's normal and axial drag
  diameter is the example's 1.04 ft (``buoyed_section.drag_diameter_m``), not
  its 2.229 ft OD. The other sections use the OrcaFlex default, the OD.
  Added mass follows the example's line types (``added_mass_normal`` and
  ``added_mass_axial``): Can 1 and Caz 0 for the flex joint, straked and bare
  sections, Ca 0.598266961162241 normal and 0.401733038837759 axial for the
  buoyed section. The example's inertia coefficients (Cm) are left at the
  OrcaFlex default, as in the example.
- The flex-joint rotation stiffness table (restoring moment against
  deflection angle, the example's End A connection) is carried in the row and
  the neutral spec (``geometry.end_a_bending_stiffness``). The bridge writes
  it as a riser ``end_stiffness_tables`` entry (kN.m) named at End A, which
  the modular generator emits as OrcaFlex variable data, as in the example. The example's End B ``Infinity`` x-bending entry is not carried: End B is
  written pinned.
- Lining and seabed friction are held per line type, as in the example: the
  flex joint has no lining or coating, the straked and bare sections a
  0.01 ft lining; every line type has lateral friction 0.5 and axial 0.3,
  except the buoyed section, whose axial ``~`` means its lateral 0.5.
  Each case holds its friction once, in ``soil["friction"]``, as its own copy;
  the bridge reads it from there.
- Catalogue schema version 2 holds lining thickness and friction per line
  type. Version 1 held one scalar for each; a version-1 catalogue is refused.
- Touchdown soil is linear elastic stiffness only; soil type is not
  established. Waves other than the example's own are parametric inputs,
  not site data.
"""

from __future__ import annotations

import json
import math
from copy import deepcopy
from pathlib import Path
from typing import Any, Iterable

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

DATABASE = "steel_lazy_wave_risers"
ROOT = Path(__file__).resolve().parents[3]
DATABASE_DIR = ROOT / "data" / DATABASE
# Version 2: lining thickness and seabed friction per line type (#7372).
SCHEMA_VERSION = 2

# Exact unit factors: ft, lb (avoirdupois) and kip (1000 lbf).
FT = 0.3048
LB = 0.45359237
KIP = 4448.2216152605
KSF = KIP / FT**2  # Pa per kip/ft2
PCF = LB / FT**3  # kg/m3 per lb/ft3
KIP_PER_FT3 = KIP / FT**3  # N/m/m2 per kip/ft/ft2

_LT = "05_line_types.yml"
_ENV = "03_environment.yml"
_LINE = ("07_lines.yml", "Lines", ("Name", "Riser with Flexjoint"))

# Catalogue field -> (include file, key path, unit factor). A path element
# ("Name", value) selects the list item with that name.
SOURCE_FIELDS: dict[str, tuple[str, tuple[Any, ...], float]] = {
    "water_depth_m": (_ENV, ("Environment", "WaterDepth"), FT),
    "pipe.outer_diameter_m": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "OD"), FT),
    "pipe.inner_diameter_m": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "ID"), FT),
    "pipe.steel_density_kg_m3": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "MaterialDensity"), PCF),
    "pipe.youngs_modulus_pa": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "E"), KSF),
    "pipe.poisson_ratio": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "PoissonRatio"), 1.0),
    "pipe.smys_pa": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "APIRP2RDSMYS"), KSF),
    "lining.thickness_m.flex_joint": (
        _LT, ("LineTypes", ("Name", "Flex joint"), "LiningThickness"), FT),
    "lining.thickness_m.straked": (
        _LT, ("LineTypes", ("Name", "Lazy Straked"), "LiningThickness"), FT),
    "lining.thickness_m.bare": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "LiningThickness"), FT),
    "lining.density_kg_m3": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "LiningMaterialDensity"), PCF),
    "coating_bare.thickness_m": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "CoatingThickness"), FT),
    "coating_bare.density_kg_m3": (
        _LT, ("LineTypes", ("Name", "Lazy Bare"), "CoatingMaterialDensity"), PCF),
    "coating_straked.0.thickness_m": ("02_var_data.yml", (
        "VariableData", "Coatingsorlinings", ("Name", "Coating and Strakes"),
        "LayerThickness, LayerMaterialDensity", 0, 0), FT),
    "coating_straked.0.density_kg_m3": ("02_var_data.yml", (
        "VariableData", "Coatingsorlinings", ("Name", "Coating and Strakes"),
        "LayerThickness, LayerMaterialDensity", 0, 1), PCF),
    "coating_straked.1.thickness_m": ("02_var_data.yml", (
        "VariableData", "Coatingsorlinings", ("Name", "Coating and Strakes"),
        "LayerThickness, LayerMaterialDensity", 1, 0), FT),
    "coating_straked.1.density_kg_m3": ("02_var_data.yml", (
        "VariableData", "Coatingsorlinings", ("Name", "Coating and Strakes"),
        "LayerThickness, LayerMaterialDensity", 1, 1), PCF),
    "drag_subcritical.bare": ("02_var_data.yml", (
        "VariableData", "Dragcoefficient", ("Name", "Generic Drag"),
        "IndependentValue, DependentValue", 0, 1), 1.0),
    "drag_subcritical.buoyed": ("02_var_data.yml", (
        "VariableData", "Dragcoefficient", ("Name", "Lazy Buoyed drag"),
        "IndependentValue, DependentValue", 0, 1), 1.0),
    "drag_subcritical.straked": (_LT, ("LineTypes", ("Name", "Lazy Straked"), "Cdn"), 1.0),
    "drag_axial.flex_joint": (_LT, ("LineTypes", ("Name", "Flex joint"), "Cdz"), 1.0),
    "drag_axial.straked": (_LT, ("LineTypes", ("Name", "Lazy Straked"), "Cdz"), 1.0),
    "drag_axial.bare": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "Cdz"), 1.0),
    "drag_axial.buoyed": (_LT, ("LineTypes", ("Name", "Lazy Buoyed"), "Cd", 2), 1.0),
    "added_mass_normal.flex_joint": (_LT, ("LineTypes", ("Name", "Flex joint"), "Can"), 1.0),
    "added_mass_normal.straked": (_LT, ("LineTypes", ("Name", "Lazy Straked"), "Can"), 1.0),
    "added_mass_normal.bare": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "Can"), 1.0),
    "added_mass_normal.buoyed": (_LT, ("LineTypes", ("Name", "Lazy Buoyed"), "Ca", 0), 1.0),
    "added_mass_axial.flex_joint": (_LT, ("LineTypes", ("Name", "Flex joint"), "Caz"), 1.0),
    "added_mass_axial.straked": (_LT, ("LineTypes", ("Name", "Lazy Straked"), "Caz"), 1.0),
    "added_mass_axial.bare": (_LT, ("LineTypes", ("Name", "Lazy Bare"), "Caz"), 1.0),
    "added_mass_axial.buoyed": (_LT, ("LineTypes", ("Name", "Lazy Buoyed"), "Ca", 2), 1.0),
    "buoyed_section.drag_diameter_m": (
        _LT, ("LineTypes", ("Name", "Lazy Buoyed"), "NormalDragLiftDiameter"), FT),
    "buoyed_section.outer_diameter_m": (_LT, ("LineTypes", ("Name", "Lazy Buoyed"), "OD"), FT),
    "buoyed_section.inner_diameter_m": (_LT, ("LineTypes", ("Name", "Lazy Buoyed"), "ID"), FT),
    "buoyed_section.mass_per_length_kg_m": (
        _LT, ("LineTypes", ("Name", "Lazy Buoyed"), "MassPerUnitLength"), LB / FT),
    "buoyed_section.axial_stiffness_n": (_LT, ("LineTypes", ("Name", "Lazy Buoyed"), "EA"), KIP),
    "buoyed_section.bending_stiffness_nm2": (
        _LT, ("LineTypes", ("Name", "Lazy Buoyed"), "EI", 0), KIP * FT**2),
    "hang_off.declination_deg": (_LINE[0], (
        _LINE[1], _LINE[2],
        "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
        "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo",
        0, 5), 1.0),
    "hang_off.position_on_host_m.0": (_LINE[0], (_LINE[1], _LINE[2], "_connection", 0, 1), FT),
    "hang_off.position_on_host_m.2": (_LINE[0], (_LINE[1], _LINE[2], "_connection", 0, 3), FT),
    "touchdown_anchor_m.0": (_LINE[0], (_LINE[1], _LINE[2], "_connection", 1, 1), FT),
    "touchdown_anchor_m.2": (_LINE[0], (_LINE[1], _LINE[2], "_connection", 1, 3), FT),
    "hang_off.host_position_m.0": ("06_vessels.yml", (
        "Vessels", ("Name", "FPSO"), "InitialPosition", 0), FT),
    "hang_off.host_position_m.2": ("06_vessels.yml", (
        "Vessels", ("Name", "FPSO"), "InitialPosition", 2), FT),
    "contents.density_kg_m3": (_LINE[0], (_LINE[1], _LINE[2], "ContentsDensity"), PCF),
    "contents.pressure_pa": (_LINE[0], (_LINE[1], _LINE[2], "ContentsPressure"), KSF),
    "seabed.normal_stiffness_n_m_m2": (_ENV, ("Environment", "SeabedNormalStiffness"), KIP_PER_FT3),
    "seabed.shear_stiffness_n_m_m2": (_ENV, ("Environment", "SeabedShearStiffness"), KIP_PER_FT3),
    **{f"seabed.friction.{kind}.{direction}": (
        _LT, ("LineTypes", ("Name", name), f"Seabed{key}FrictionCoefficient"), 1.0)
       for name, kind in (("Flex joint", "flex_joint"), ("Lazy Straked", "straked"),
                          ("Lazy Bare", "bare"), ("Lazy Buoyed", "buoyed"))
       for direction, key in (("lateral", "Lateral"), ("axial", "Axial"))},
    "source_environment.water_density_kg_m3": (_ENV, ("Environment", "Density"), PCF),
    "source_environment.wave.height_m": (_ENV, (
        "Environment", "WaveTrains", ("Name", "Wave"), "WaveHeight"), FT),
    "source_environment.wave.period_s": (_ENV, (
        "Environment", "WaveTrains", ("Name", "Wave"), "WavePeriod"), 1.0),
    "source_environment.wave.direction_deg": (_ENV, (
        "Environment", "WaveTrains", ("Name", "Wave"), "WaveDirection"), 1.0),
    "source_environment.current_reference_speed_m_s": (
        _ENV, ("Environment", "RefCurrentSpeed"), FT),
    "drag_reynolds_tables.kinematic_viscosity_m2_s": (
        _ENV, ("Environment", "KinematicViscosity"), FT**2),
}

_CONNECTION_KEY = SOURCE_FIELDS["hang_off.declination_deg"][1][2]
_SECTION_KEY = "LineType, Length, TargetSegmentLength"
# Example line type -> catalogue section name.
SECTION_NAMES = {"Flex joint": "flex_joint", "Lazy Straked": "straked",
                 "Lazy Bare": "bare", "Lazy Buoyed": "buoyed"}


def _read_include(source_dir: Path, name: str) -> dict[str, Any]:
    text = (source_dir / "includes" / name).read_text(encoding="utf-8")
    return yaml.safe_load(text)


# OrcaFlex help, "Line types: Friction data" (Orcina): "The axial friction
# coefficient may be set to '~', meaning that the lateral friction coefficient
# is used for all directions of motion."
_TILDE_MEANS = {"SeabedAxialFrictionCoefficient": "SeabedLateralFrictionCoefficient"}


def source_value(source_dir: str | Path, field: str) -> float:
    """Return the example value for a ``SOURCE_FIELDS`` entry, in SI units.

    The value read shall be a finite real number or numeric text (YAML 1.1
    reads ``15e-6`` as text); malformed text, booleans and NaN are refused.
    An axial seabed friction of ``~`` resolves to the line type's lateral coefficient, as OrcaFlex does.
    """
    include, path, factor = SOURCE_FIELDS[field]
    value: Any = _read_include(Path(source_dir), include)
    parent: Any = None
    for part in path:
        if part == "_connection":
            part = _CONNECTION_KEY
        parent = value
        if isinstance(part, tuple):
            key, wanted = part
            value = next(item for item in value if item.get(key) == wanted)
        else:
            value = value[part]
    if value is None and path[-1] in _TILDE_MEANS:
        value = parent[_TILDE_MEANS[path[-1]]]
    if isinstance(value, str):
        # YAML 1.1 reads a float written without a dot (15e-6) as text.
        try:
            value = float(value)
        except ValueError:
            raise ValueError(f"{field} must be a number, got {value!r}") from None
    check = _v.positive if field == "water_depth_m" else _v.finite
    return check(field, value) * factor


def source_flex_joint_stiffness(source_dir: str | Path) -> tuple[list[float], list[float]]:
    """Return the example's End A bending stiffness table (deg, N.m).

    The line's ``ConnectionxBendingStiffness`` at End A names a variable-data
    table of restoring moment (kip.ft) against deflection angle (deg); the
    y-bending value ``~`` means the same as x.
    """
    source_dir = Path(source_dir)
    lines = _read_include(source_dir, _LINE[0])[_LINE[1]]
    line = next(item for item in lines if item["Name"] == _LINE[2][1])
    end_a = line["ConnectionxBendingStiffness, ConnectionyBendingStiffness"][0]
    if not isinstance(end_a[0], str) or end_a[1] is not None:
        raise ValueError("End A bending stiffness is not an isotropic variable-data table")
    tables = _read_include(source_dir, "02_var_data.yml")["VariableData"]["Bendingconnectionstiffness"]
    table = next(item for item in tables if item["Name"] == end_a[0])
    pairs = table["IndependentValue, DependentValue"]
    return ([float(angle) for angle, _ in pairs],
            [float(moment) * KIP * FT for _, moment in pairs])


def source_drag_table(source_dir: str | Path, name: str) -> tuple[list[float], list[float]]:
    """Return the example's normal drag table ``name`` (Reynolds number, Cd).

    Both columns are dimensionless, so no unit factor applies.
    """
    tables = _read_include(Path(source_dir), "02_var_data.yml")["VariableData"]["Dragcoefficient"]
    table = next(item for item in tables if item["Name"] == name)
    pairs = table["IndependentValue, DependentValue"]
    return [float(re) for re, _ in pairs], [float(cd) for _, cd in pairs]


def _check_drag_tables(row: dict[str, Any]) -> None:
    tables = row["drag_reynolds_tables"]
    for kind in ("bare", "buoyed"):
        table = tables[kind]
        reynolds, cdn = table["reynolds_number"], table["cdn"]
        if len(reynolds) != len(cdn) or any(b <= a for a, b in zip(reynolds, reynolds[1:])):
            raise CatalogueValidationError(
                f"{kind} drag table needs equal lengths and increasing Reynolds numbers")
        if not math.isclose(cdn[0], row["drag_subcritical"][kind], rel_tol=1e-6):
            raise CatalogueValidationError(
                f"{kind} drag table starts at Cd {cdn[0]}, not drag_subcritical "
                f"{row['drag_subcritical'][kind]}")
        expected = ["bare", "flex_joint"] if kind == "bare" else ["buoyed"]
        if sorted(table["line_types"]) != expected:
            raise CatalogueValidationError(f"{kind} drag table must serve {expected}")
    if tables["bare"]["source_name"] == tables["buoyed"]["source_name"]:
        raise CatalogueValidationError("drag table names shall differ")


def source_sections(source_dir: str | Path) -> list[dict[str, Any]]:
    """Merge consecutive example sections of one line type (lengths in m)."""
    lines = _read_include(Path(source_dir), "07_lines.yml")["Lines"]
    line = next(item for item in lines if item["Name"] == "Riser with Flexjoint")
    merged: list[dict[str, Any]] = []
    for line_type, length, _segment in line[_SECTION_KEY]:
        name = SECTION_NAMES[line_type]
        if merged and merged[-1]["line_type"] == name:
            merged[-1]["length_m"] += float(length) * FT
        else:
            merged.append({"line_type": name, "length_m": float(length) * FT})
    return merged


def load_slwr_rows(directory: str | Path = DATABASE_DIR, *,
                   allow_synthetic: bool = False) -> list[dict[str, Any]]:
    """Return validated rows, each with its resolved ``citation``.

    Raises:
        CatalogueValidationError: files, schema or citations fail.
    """
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"),
                            object_pairs_hook=_unique_pairs)
        Draft202012Validator.check_schema(schema)
        if schema["properties"]["database"]["const"] != DATABASE:
            raise CatalogueValidationError("schema database does not match request")
        if schema["properties"]["schema_version"].get("const") != SCHEMA_VERSION:
            raise CatalogueValidationError(
                f"catalogue schema version shall be {SCHEMA_VERSION}: version 1 held one "
                "lining thickness and one friction pair, not one per line type")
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
        if row["pipe"]["inner_diameter_m"] >= row["pipe"]["outer_diameter_m"]:
            raise CatalogueValidationError("pipe inner diameter must be below outer diameter")
        if any(2 * thickness >= row["pipe"]["inner_diameter_m"]
               for thickness in row["lining"]["thickness_m"].values()):
            raise CatalogueValidationError("lining shall leave a bore inside the pipe ID")
        table = row["flex_joint_stiffness"]
        angles, moments = table["angle_deg"], table["moment_n_m"]
        if (len(angles) != len(moments) or angles[0] != 0 or moments[0] != 0
                or any(b <= a for a, b in zip(angles, angles[1:]))):
            raise CatalogueValidationError(
                "flex-joint stiffness table needs equal lengths, zero moment at zero angle "
                "and increasing angles")
        _check_drag_tables(row)
        result.append({**row, "citation": citation})
    if used != set(citations):
        raise CatalogueValidationError("unreferenced citation")
    return result


def _ring(inner_d: float, thickness: float) -> float:
    """Area of a layer of ``thickness`` on a circle of diameter ``inner_d`` (m2)."""
    return math.pi / 4 * ((inner_d + 2 * thickness) ** 2 - inner_d**2)


_HOMOGENEOUS_KINDS = ("flex_joint", "straked", "bare")


def homogeneous_line_properties(row: dict[str, Any], kind: str) -> dict[str, float]:
    """Mass, stiffness and diameters of a steel section with its layers.

    ``kind`` is ``bare``, ``straked`` or ``flex_joint``. Each kind takes its
    own lining thickness (``row["lining"]["thickness_m"][kind]``); in the A05
    example the flex joint has no lining and no coating. Coatings sit outside
    the steel OD and the lining inside the steel ID, as for an OrcaFlex
    homogeneous pipe line type; EA and EI are those of the steel alone.

    Accepted domain: OD, ID, steel density, E, lining density and each
    coating thickness and density are finite and positive real scalars
    (Python or NumPy), lining thickness is finite and non-negative, ID is
    below OD and the bore left by the lining is positive. Booleans, NaN,
    None, timedelta, datetime, complex, masked and text values are refused.

    Raises:
        KeyError: a required field is missing.
        TypeError: a value is not a real scalar.
        ValueError: ``kind`` is unknown or a value is outside the domain.
    """
    if not isinstance(kind, str) or kind not in _HOMOGENEOUS_KINDS:
        raise ValueError(f"kind must be one of {_HOMOGENEOUS_KINDS}, got {kind!r}")
    pipe, lining = row["pipe"], row["lining"]
    od = _v.positive("pipe outer_diameter_m", pipe["outer_diameter_m"])
    id_ = _v.positive("pipe inner_diameter_m", pipe["inner_diameter_m"])
    if id_ >= od:
        raise ValueError("pipe inner diameter must be below outer diameter")
    steel_density = _v.positive("pipe steel_density_kg_m3", pipe["steel_density_kg_m3"])
    youngs = _v.positive("pipe youngs_modulus_pa", pipe["youngs_modulus_pa"])
    lining_density = _v.positive("lining density_kg_m3", lining["density_kg_m3"])
    lining_t = _v.non_negative(f"lining thickness_m {kind}", lining["thickness_m"][kind])
    bore = id_ - 2 * lining_t
    if bore <= 0:
        raise ValueError(f"{kind} lining {lining_t} m leaves no bore in ID {id_} m")
    steel_area = math.pi / 4 * (od**2 - id_**2)
    mass = steel_density * steel_area + lining_density * _ring(bore, lining_t)
    layers = {"bare": [row["coating_bare"]], "straked": row["coating_straked"],
              "flex_joint": []}[kind]
    outer = od
    for layer in layers:
        thickness = _v.positive(f"{kind} coating thickness_m", layer["thickness_m"])
        density = _v.positive(f"{kind} coating density_kg_m3", layer["density_kg_m3"])
        mass += density * _ring(outer, thickness)
        outer += 2 * thickness
    return {
        "outer_diameter_m": outer,
        "inner_diameter_m": bore,
        "mass_per_length_kg_m": mass,
        "axial_stiffness_n": youngs * steel_area,
        "bending_stiffness_nm2": youngs * math.pi / 64 * (od**4 - id_**4),
        "stress_od_m": od,
        "stress_id_m": id_,
    }


_REL_TOL = 1e-9  # values within this relative tolerance count as equal


def _positive(values: Iterable[float], name: str) -> list[float]:
    """Finite, positive real scalars (``validate.positive``), none equal within ``_REL_TOL``."""
    if isinstance(values, (str, bytes)) or not isinstance(values, Iterable):
        raise TypeError(f"{name} must be a sequence of real scalars")
    values = [_v.positive(name, value) for value in values]
    if not values:
        raise ValueError(f"{name} must not be empty")
    for index, value in enumerate(values):
        if any(math.isclose(value, other, rel_tol=_REL_TOL) for other in values[:index]):
            raise ValueError(f"{name} must be unique")
    return values


def _tag(value: float) -> str:
    return repr(value).removesuffix(".0").replace(".", "p")


def _drag_table_names(row: dict[str, Any]) -> dict[str, str | None]:
    names: dict[str, str | None] = {"straked": None}
    for kind in ("bare", "buoyed"):
        table = row["drag_reynolds_tables"][kind]
        names.update({line_type: table["source_name"] for line_type in table["line_types"]})
    return names


def _drag_tables(row: dict[str, Any]) -> list[dict[str, Any]]:
    return [{"name": row["drag_reynolds_tables"][kind]["source_name"],
             "reynolds_number": list(row["drag_reynolds_tables"][kind]["reynolds_number"]),
             "drag_coefficient": list(row["drag_reynolds_tables"][kind]["cdn"])}
            for kind in ("bare", "buoyed")]


def _line_types(row: dict[str, Any]) -> dict[str, dict[str, Any]]:
    """Line-type properties; ``drag_coefficient`` is the subcritical Cd and
    ``drag_table`` names the Reynolds-number table (``None``: constant Cd).
    ``drag_diameter_m`` ``None`` means the OrcaFlex default, the line OD."""
    drag = row["drag_subcritical"]
    tables = _drag_table_names(row)
    types = {kind: {**homogeneous_line_properties(row, kind),
                    "drag_coefficient": drag["straked" if kind == "straked" else "bare"],
                    "drag_diameter_m": None}
             for kind in ("flex_joint", "straked", "bare")}
    buoyed = row["buoyed_section"]
    types["buoyed"] = {
        "outer_diameter_m": buoyed["outer_diameter_m"],
        "inner_diameter_m": buoyed["inner_diameter_m"],
        "mass_per_length_kg_m": buoyed["mass_per_length_kg_m"],
        "axial_stiffness_n": buoyed["axial_stiffness_n"],
        "bending_stiffness_nm2": buoyed["bending_stiffness_nm2"],
        "stress_od_m": row["pipe"]["outer_diameter_m"],
        "stress_id_m": row["pipe"]["inner_diameter_m"],
        "drag_coefficient": drag["buoyed"],
        "drag_diameter_m": buoyed["drag_diameter_m"],
    }
    for kind, props in types.items():
        props["drag_table"] = tables[kind]
        props["axial_drag_coefficient"] = row["drag_axial"][kind]
        props["added_mass_coefficient"] = row["added_mass_normal"][kind]
        props["axial_added_mass_coefficient"] = row["added_mass_axial"][kind]
    return types


def expand_cases(rows: list[dict[str, Any]], *, water_depths_m: Iterable[float],
                 waves: list[dict[str, Any]],
                 contents: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Expand rows x water depths x regular waves x contents into neutral case specs.

    ``waves`` items: ``name``, ``height_m``, ``period_s`` (Dean stream, in the
    row's wave direction). ``contents`` items: ``name`` and ``density_kg_m3``:
    ``None`` keeps the row's cited contents, ``"seawater"`` uses the row's
    water density (flooded), a number is a parametric input.

    Accepted domain: depths, wave heights, wave periods and numeric contents
    densities are finite, positive Python or NumPy real scalars
    (``validate.positive``), stored as ``float``; depths are unique within
    rel_tol 1e-9. Booleans, NaN, None, complex, masked, timedelta, datetime
    and text values are refused. A depth or wave equal to the row's cited one
    within rel_tol 1e-9 (for example 2950 ft built as ``2950 * 0.3048``)
    counts as the cited one.

    Raises:
        KeyError: a wave or contents item lacks a field.
        TypeError: a value is not a real scalar.
        ValueError: a value is outside the domain or a case_id repeats.
    """
    depths = _positive(water_depths_m, "water_depths_m")
    if not waves or not contents:
        raise ValueError("waves and contents must not be empty")
    waves = [{**wave, "height_m": _v.positive("wave height_m", wave["height_m"]),
              "period_s": _v.positive("wave period_s", wave["period_s"])}
             for wave in waves]
    cases = []
    identifiers = set()
    for row in rows:
        env = row["source_environment"]
        for depth in depths:
            cited_depth = math.isclose(depth, row["water_depth_m"], rel_tol=_REL_TOL)
            scale = 1.0 if cited_depth else depth / row["water_depth_m"]
            sections = []
            for index, section in enumerate(row["sections"]):
                factor = 1.0 if index == 0 and section["line_type"] == "flex_joint" else scale
                sections.append({"line_type": section["line_type"],
                                 "length_m": section["length_m"] * factor})
            hang = row["hang_off"]
            x, y = hang["position_on_host_m"][:2]
            heading = math.radians(hang["host_heading_deg"])
            c, s = math.cos(heading), math.sin(heading)
            anchor = list(row["touchdown_anchor_m"])
            for axis, offset in enumerate((x * c - y * s, x * s + y * c)):
                origin = hang["host_position_m"][axis] + offset
                anchor[axis] += (anchor[axis] - origin) * (scale - 1)
            for wave in waves:
                for condition in contents:
                    density = condition["density_kg_m3"]
                    if density is None:
                        density = row["contents"]["density_kg_m3"]
                    elif density == "seawater":
                        density = env["water_density_kg_m3"]
                    else:
                        density = _v.positive("contents density_kg_m3", density)
                    cited_wave = all(math.isclose(wave[key], env["wave"][key], rel_tol=_REL_TOL)
                                     for key in ("height_m", "period_s"))
                    case_id = f"{row['id']}_d{_tag(depth)}_{wave['name']}_{condition['name']}"
                    if case_id in identifiers:
                        raise ValueError(f"duplicate case_id {case_id}")
                    identifiers.add(case_id)
                    cases.append({
                        "case_id": case_id,
                        "geometry": {
                            "type": "steel_lazy_wave_riser",
                            "host_type": row["host_type"],
                            "hang_off": deepcopy(hang),
                            "touchdown_anchor_m": anchor.copy(),
                            "sections": deepcopy(sections),
                            "total_length_m": sum(s["length_m"] for s in sections),
                            "end_a_bending_stiffness": {
                                "angle_deg": list(row["flex_joint_stiffness"]["angle_deg"]),
                                "moment_n_m": list(row["flex_joint_stiffness"]["moment_n_m"])},
                            "depth_scaling": ("none: cited layout" if scale == 1.0 else
                                              f"sections after the flex joint and anchor offset x {scale:.6g}; "
                                              "static configuration not established"),
                        },
                        "materials": {
                            "pipe": dict(row["pipe"]),
                            "line_types": _line_types(row),
                            "drag_tables": _drag_tables(row),
                            "contents": {"density_kg_m3": density,
                                         "pressure_pa": row["contents"]["pressure_pa"]},
                        },
                        "environment": {
                            "water_depth_m": depth,
                            "water_density_kg_m3": env["water_density_kg_m3"],
                            "kinematic_viscosity_m2_s":
                                row["drag_reynolds_tables"]["kinematic_viscosity_m2_s"],
                            "reynolds_number_calculation":
                                row["drag_reynolds_tables"]["reynolds_number_calculation"],
                            "waves": {"type": "dean_stream", "height_m": wave["height_m"],
                                      "period_s": wave["period_s"],
                                      "direction_deg": env["wave"]["direction_deg"]},
                            "wave_source": ("cited: row source environment" if cited_wave
                                            else "parametric input, not site data"),
                            "current": "not included",
                        },
                        # The case's only friction copy; deep so that edits stay in it.
                        "soil": deepcopy(row["seabed"]),
                        "load_case": {"type": "regular_wave", "wave": wave["name"],
                                      "contents": condition["name"]},
                        "sources": {"row_id": row["id"], "citation_id": row["citation_id"],
                                    "source_dir": row["source_dir"],
                                    "gaps": list(row["gaps"])},
                    })
    return cases


FLEX_JOINT_TABLE_NAME = "Flexjoint Stiffness"  # A05 02_var_data.yml table name


def to_modular_spec(case: dict[str, Any]) -> dict[str, Any]:
    """Write a neutral case as a ``ProjectInputSpec`` dictionary (m, te, kN).

    Each line type takes its own seabed friction coefficients (A05: 0.5
    lateral for all, 0.3 axial except the buoyed section, whose ``~`` means
    0.5), read from ``case["soil"]["friction"][line type]``, the case's one
    friction record. Friction coefficients shall be finite, non-negative real
    scalars (``validate.non_negative``);
    the kinematic viscosity shall be positive and the End A table entries
    non-negative. Other values pass to ``ProjectInputSpec`` validation.
    """
    geometry, materials, env = case["geometry"], case["materials"], case["environment"]
    hang_off, soil = geometry["hang_off"], case["soil"]
    end_a_table = geometry["end_a_bending_stiffness"]
    line_types = []
    for name, props in materials["line_types"].items():
        line_types.append({
            "name": name,
            "outer_diameter": props["outer_diameter_m"],
            "inner_diameter": props["inner_diameter_m"],
            "mass_per_length": props["mass_per_length_kg_m"] / 1000.0,
            "bending_stiffness": props["bending_stiffness_nm2"] / 1000.0,
            "axial_stiffness": props["axial_stiffness_n"] / 1000.0,
            "poisson_ratio": materials["pipe"]["poisson_ratio"],
            "drag_coefficient": (props["drag_coefficient"] if props["drag_table"] is None
                                 else props["drag_table"]),
            "axial_drag_coefficient": props["axial_drag_coefficient"],
            "drag_diameter": props["drag_diameter_m"],
            "added_mass_coefficient": props["added_mass_coefficient"],
            "axial_added_mass_coefficient": props["axial_added_mass_coefficient"],
            "seabed_lateral_friction": _v.non_negative(
                f"{name} seabed_lateral_friction", soil["friction"][name]["lateral"]),
            "seabed_axial_friction": _v.non_negative(
                f"{name} seabed_axial_friction", soil["friction"][name]["axial"]),
            "stress_od": props["stress_od_m"],
            "stress_id": props["stress_id_m"],
        })
    sections = [{"line_type": s["line_type"], "length": s["length_m"],
                 "segment_length": min(5.0, s["length_m"]) if s["line_type"] == "flex_joint"
                 else 10.0}
                for s in geometry["sections"]]
    return {
        "metadata": {"name": case["case_id"], "description": "Steel lazy-wave riser (SLWR)",
                     "structure": "riser", "operation": "production",
                     "project": "SLWR input database (#7290)", "version": "1.0"},
        "environment": {
            "water": {"depth": env["water_depth_m"],
                      "density": env["water_density_kg_m3"] / 1000.0},
            "seabed": {"type": "flat",
                       "stiffness": {"normal": soil["normal_stiffness_n_m_m2"] / 1000.0,
                                     "shear": soil["shear_stiffness_n_m_m2"] / 1000.0}},
            "waves": {"type": "dean_stream", "height": env["waves"]["height_m"],
                      "period": env["waves"]["period_s"],
                      "direction": env["waves"]["direction_deg"], "stream_order": 5},
            "current": {"speed": 0, "direction": 0},
            "wind": {"speed": 0, "direction": 0},
            "raw_properties": {
                "KinematicViscosity": _v.positive(
                    "kinematic_viscosity_m2_s", env["kinematic_viscosity_m2_s"]),
                "ReynoldsNumberCalculation": env["reynolds_number_calculation"],
            },
        },
        "riser": {
            "vessel": {"name": "Host", "type_name": "Vessel Type1",
                       "position": list(hang_off["host_position_m"]),
                       "orientation": [0, 0, hang_off["host_heading_deg"]]},
            "line_types": line_types,
            "drag_tables": [dict(table) for table in materials["drag_tables"]],
            "end_stiffness_tables": [{
                "name": FLEX_JOINT_TABLE_NAME,
                "angle": [_v.non_negative("end A angle_deg", a) for a in end_a_table["angle_deg"]],
                "moment": [_v.non_negative("end A moment_n_m", m) / 1000.0
                           for m in end_a_table["moment_n_m"]],
            }],
            "lines": [{
                "name": "SLWR",
                "configuration": "lazy_wave",
                "end_a": {"type": "vessel", "name": "Host",
                          "position": list(hang_off["position_on_host_m"]),
                          "declination": hang_off["declination_deg"], "azimuth": 0,
                          "bending_stiffness_table": FLEX_JOINT_TABLE_NAME},
                "end_b": {"type": "anchor", "position": list(geometry["touchdown_anchor_m"]),
                          "declination": 90, "azimuth": 0},
                "sections": sections,
                "contents": {"density": materials["contents"]["density_kg_m3"] / 1000.0,
                             "pressure": materials["contents"]["pressure_pa"] / 1000.0},
                "statics_method": "Catenary",
                "statics_step2": "Full statics",
                "lay_azimuth": 180,
            }],
        },
        "simulation": {"time_step": 0.1, "stages": [18, 144]},
    }
