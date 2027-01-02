"""Parameterised OrcaFlex model YAML: model -> spec -> model round trip.

Issue #2078, phases 2 and 3. The text format only is used; no
OrcaFlex licence or ``OrcFxAPI`` import is required (the optional ``.dat``
conversion at the end of this module is the only exception and is never
called by the licence-free path).

Representation
--------------
An OrcaFlex text model is split into two parts:

* the **spec**: a small, named set of engineering parameters for the object
  types in scope (environment and its wave trains and currents, line types,
  vessels, wing types, expansion tables, Morison element types, 6D and 3D buoys, lines).
  Objects are keyed by their OrcaFlex ``Name``;
* the **base model**: the parsed source model. It carries everything the
  spec does not represent. The keys it carries are reported as the
  **residual**, by object type and key, so schema coverage is measured
  rather than assumed.

``apply_spec(base, spec)`` writes the spec values into a copy of the base at
the positions they were read from, so key order (which OrcaFlex applies
sequentially) is kept. The round trip claims are:

* model -> spec -> model: ``apply_spec(base, extract(base).spec)`` equals the
  parsed base, and so does the dumped and re-parsed text;
* spec -> model -> spec: an edited spec applied to the base, dumped to text,
  re-parsed and re-extracted equals the edited spec, and the residual of the
  new model equals that of the base.

Equality is of parsed values, not of text: comments, number spelling
(``1.35e-6`` versus ``1.35e-06``) and flow layout may differ. Scalars that
YAML 1.1 would read as booleans (``Yes``, ``No``, ``On``) are kept as the
original text so that OrcaFlex enumerations survive unchanged.

Refusals (reported, never silently repaired)
--------------------------------------------
* duplicate mapping keys: a parsed dictionary keeps only the last setter and
  cannot represent the sequential assignment in the file;
* more than one YAML document: the merge order is not established;
* duplicate object names within a section;
* a spec that names an object, key or table column absent from the base, or
  that resizes a table which also holds residual columns.

Models with ``BaseFile`` or ``IncludeFile`` keys are deltas over another file;
they are extracted, but the result is marked ``self_contained = False`` and
the spec describes the delta only.
"""

from __future__ import annotations

import copy
import hashlib
import re
from collections import Counter
from dataclasses import dataclass, field
from numbers import Integral
from pathlib import Path
from typing import Any

import numpy as np
import yaml

from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.common.yaml_dump import NoAliasMixin

SPEC_SCHEMA = "digitalmodel.orcaflex.parameterised-model/0.1"
DEPENDENCY_KEYS = ("BaseFile", "IncludeFile")
# In the name-keyed form, these keys are sequential operations on objects
# (create, delete), not objects. They stay in the base and count as residual.
OBJECT_OPERATIONS = ("New", "Deleted")
_BOOL_TAG = "tag:yaml.org,2002:bool"


class ModelTextError(ValueError):
    """The model text cannot be represented without loss."""


class SpecApplicationError(ValueError):
    """The spec cannot be written into the base model as stated."""


# ---------------------------------------------------------------------------
# Loading and dumping
# ---------------------------------------------------------------------------


def _without_bool(resolvers: dict) -> dict:
    return {
        first: [(tag, regexp) for tag, regexp in entries if tag != _BOOL_TAG]
        for first, entries in resolvers.items()
    }


_BaseLoader = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_BaseDumper = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


class _ModelLoader(_BaseLoader):
    """SafeLoader keeping Yes/No/On/Off as text and refusing duplicate keys."""


_ModelLoader.yaml_implicit_resolvers = _without_bool(yaml.SafeLoader.yaml_implicit_resolvers)


def _construct_null(loader: yaml.SafeLoader, node: yaml.ScalarNode) -> Any:
    # A blank scalar is an empty text field in OrcaFlex; ``~`` is a default.
    return "" if loader.construct_scalar(node) == "" else None


def _construct_mapping(loader: yaml.SafeLoader, node: yaml.MappingNode) -> dict:
    loader.flatten_mapping(node)
    result: dict = {}
    for key_node, value_node in node.value:
        key = loader.construct_object(key_node, deep=True)
        if key in result:
            mark = key_node.start_mark
            raise ModelTextError(
                f"duplicate key {key!r} at line {mark.line + 1}: a parsed mapping "
                "keeps only the last setter, so sequential assignment is lost"
            )
        result[key] = loader.construct_object(value_node, deep=True)
    return result


_ModelLoader.add_constructor("tag:yaml.org,2002:null", _construct_null)
_ModelLoader.add_constructor("tag:yaml.org,2002:map", _construct_mapping)


class _ModelDumper(NoAliasMixin, _BaseDumper):
    """Dumper matching ``_ModelLoader``: plain Yes/No text, ``~`` for None, no aliases."""


_ModelDumper.yaml_implicit_resolvers = _without_bool(yaml.SafeDumper.yaml_implicit_resolvers)
# Fingerprint integer scalars like their YAML equivalents. Register concrete
# types because np.timedelta64 also inherits from np.integer.
for _code in np.typecodes["AllInteger"]:
    _ModelDumper.add_representer(np.dtype(_code).type, yaml.SafeDumper.represent_int)
_ModelDumper.add_representer(
    type(None), lambda d, _: d.represent_scalar("tag:yaml.org,2002:null", "~")
)


def _represent_list(dumper: yaml.SafeDumper, data: list) -> yaml.Node:
    # Table rows and vectors are written in flow style, as OrcaFlex does.
    flow = all(not isinstance(item, (dict, list)) for item in data)
    return dumper.represent_sequence("tag:yaml.org,2002:seq", data, flow_style=flow)


_ModelDumper.add_representer(list, _represent_list)


@dataclass
class ModelText:
    """A parsed OrcaFlex text model."""

    data: dict[str, Any]
    header: list[str]
    source: str = "<text>"
    warnings: list[str] = field(default_factory=list)

    @property
    def program_version(self) -> str | None:
        for line in self.header:
            match = re.match(r"#\s*Program:\s*OrcaFlex\s+(\S+)", line)
            if match:
                return match.group(1)
        return None


def parse_model_text(text: str, source: str = "<text>") -> ModelText:
    """Parse OrcaFlex model text; raise ``ModelTextError`` on lossy input."""
    text = text.lstrip("\ufeff")
    warnings = []
    if "\ufeff" in text:
        line = text[: text.index("\ufeff")].count("\n") + 1
        warnings.append(
            f"byte-order mark inside the text at line {line} (concatenated files?); "
            "libyaml skips it, the pure-Python parser rejects it"
        )
    header = []
    for line in text.splitlines():
        if line.startswith(("%YAML", "#")) or not line.strip():
            header.append(line)
            continue
        if line.strip() == "---":
            header.append(line)
        break
    try:
        documents = [doc for doc in yaml.load_all(text, Loader=_ModelLoader) if doc is not None]
    except yaml.YAMLError as exc:
        raise ModelTextError(f"YAML syntax error: {exc}") from exc
    if len(documents) != 1:
        raise ModelTextError(
            f"{len(documents)} YAML documents; merge order across documents is not established"
        )
    if not isinstance(documents[0], dict):
        raise ModelTextError("top level is not a mapping")
    return ModelText(documents[0], header, source, warnings)


def load_model(path: Path | str) -> ModelText:
    """Read an OrcaFlex ``.yml`` model (UTF-8, cp1252 fallback)."""
    path = Path(path)
    raw = path.read_bytes()
    try:
        text = raw.decode("utf-8-sig")
    except UnicodeDecodeError:
        text = raw.decode("cp1252")
    return parse_model_text(text, str(path))


def dump_model(data: dict[str, Any], header: list[str] | None = None) -> str:
    """Write model data as OrcaFlex YAML text."""
    body = yaml.dump(
        data,
        Dumper=_ModelDumper,
        default_flow_style=False,
        allow_unicode=True,
        sort_keys=False,
        width=10_000,
    )
    lines = [line for line in (header or []) if line.strip() != "---"]
    prefix = "\n".join(lines).rstrip("\n")
    return (prefix + "\n---\n" if prefix else "---\n") + body


# ---------------------------------------------------------------------------
# Scope registry
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class TableScope:
    """A compound OrcaFlex table (``A, B, C:`` with one list per row)."""

    spec_key: str
    identifying: frozenset[str]
    columns: dict[str, str]  # OrcaFlex column -> spec column
    finite_rows: bool = False  # require every mapped cell to be present and finite
    # Residual grid column -> read-only spec key. Each saved row carries its
    # grid point, and apply_spec refuses a row whose base point differs.
    bound: dict[str, str] = field(default_factory=dict)


@dataclass(frozen=True)
class ObjectScope:
    """Parameters in scope for one OrcaFlex object type."""

    scalars: dict[str, str]  # OrcaFlex key -> spec key
    tables: tuple[TableScope, ...] = ()
    children: dict[str, tuple[str, "ObjectScope"]] = field(default_factory=dict)
    non_negative_scalars: bool = False
    # Keys holding a finite real above zero; those also in ``unlimited`` may be ``~``.
    positive_keys: frozenset[str] = frozenset()
    unlimited: frozenset[str] = frozenset()

    def checked(self, key: str) -> bool:
        return self.non_negative_scalars or key in self.positive_keys

    def check(self, key: str, value: Any, name: str) -> Any:
        """Return ``value`` as stored in the spec, or raise ``TypeError``/``ValueError``."""
        if not self.checked(key) or (value is None and key in self.unlimited):
            return value
        if isinstance(value, str) and _EXPONENT.fullmatch(value):
            value = float(value)
        number = (non_negative if self.non_negative_scalars else positive)(name, value)
        return int(value) if isinstance(value, Integral) else number


def _table(spec_key: str, identifying: set[str], columns: dict[str, str]) -> TableScope:
    return TableScope(spec_key, frozenset(identifying), columns)


_CURRENT_SCALARS = {
    "CurrentModel": "current_model",
    "CurrentMethod": "current_method",
    "VerticalCurrentVariationMethod": "vertical_current_variation_method",
    "RefCurrentSpeed": "ref_current_speed",
    "RefCurrentDirection": "ref_current_direction",
    "HorizontalCurrentFactor": "horizontal_current_factor",
    "CurrentRamped": "current_ramped",
}
_CURRENT_PROFILE = _table(
    "current_profile",
    {"CurrentDepth", "CurrentFactor"},
    {"CurrentDepth": "depth", "CurrentFactor": "factor", "CurrentRotation": "rotation"},
)

WAVE_TRAIN_SCOPE = ObjectScope(
    scalars={
        "WaveType": "wave_type",
        "WaveDirection": "direction",
        "WaveHeight": "height",
        "WavePeriod": "period",
        "WaveHs": "hs",
        "WaveTz": "tz",
        "WaveTp": "tp",
        "WaveGamma": "gamma",
        "WaveJONSWAPParameters": "jonswap_parameters",
        "WaveOrigin": "origin",
        "WaveTimeOrigin": "time_origin",
        "WaveSeed": "seed",
        "WaveNumberOfComponents": "number_of_components",
        "WaveNumberOfSpectralDirections": "number_of_spectral_directions",
        "WaveStreamFunctionOrder": "stream_function_order",
        "WaveSpectrumMinRelFrequency": "spectrum_min_rel_frequency",
        "WaveSpectrumMaxRelFrequency": "spectrum_max_rel_frequency",
        "WaveSpectrumMaxComponentFrequencyRange": "spectrum_max_component_frequency_range",
    },
    # Orcina, Data for random waves: relative frequencies scale the peak
    # frequency; a component frequency range of ~ means "not limited".
    positive_keys=frozenset({
        "WaveSpectrumMinRelFrequency", "WaveSpectrumMaxRelFrequency",
        "WaveSpectrumMaxComponentFrequencyRange",
    }),
    unlimited=frozenset({"WaveSpectrumMaxComponentFrequencyRange"}),
)

CURRENT_SCOPE = ObjectScope(scalars=_CURRENT_SCALARS, tables=(_CURRENT_PROFILE,))

ENVIRONMENT_SCOPE = ObjectScope(
    scalars={
        "WaterSurfaceZ": "water_surface_z",
        "WaterDepth": "water_depth",
        "SeabedOriginDepth": "seabed_origin_depth",
        "NominalDepth": "nominal_depth",
        "Density": "density",
        "KinematicViscosity": "kinematic_viscosity",
        "SeaTemperature": "sea_temperature",
        "SeabedType": "seabed_type",
        "SeabedModel": "seabed_model",
        "SeabedOrigin": "seabed_origin",
        "SeabedSlope": "seabed_slope",
        "SeabedSlopeDirection": "seabed_slope_direction",
        "SeabedNormalStiffness": "seabed_normal_stiffness",
        "SeabedShearStiffness": "seabed_shear_stiffness",
        "SeabedDamping": "seabed_damping",
        "WaveKinematicsCutoffDepth": "wave_kinematics_cutoff_depth",
        "KinematicStretchingMethod": "kinematic_stretching_method",
        "MultipleCurrentDataCanBeDefined": "multiple_current_data",
        "ActiveCurrent": "active_current",
        "CurrentApplyVerticalStretching": "current_apply_vertical_stretching",
        **_CURRENT_SCALARS,
        "WindType": "wind_type",
        "WindSpeed": "wind_speed",
        "WindDirection": "wind_direction",
        "AirDensity": "air_density",
    },
    tables=(_CURRENT_PROFILE,),
    children={
        "WaveTrains": ("wave_trains", WAVE_TRAIN_SCOPE),
        "Currents": ("currents", CURRENT_SCOPE),
    },
)

LINE_TYPE_SCOPE = ObjectScope(
    scalars={
        "Category": "category",
        "OD": "outer_diameter",
        "ID": "inner_diameter",
        "CentreOfMass": "centre_of_mass",
        "CG": "centre_of_mass_legacy",
        "BulkModulus": "bulk_modulus",
        "MassPerUnitLength": "mass_per_unit_length",
        "CompressionIsLimited": "compression_is_limited",
        "AllowableTension": "allowable_tension",
        "MinRadius": "min_radius",
        "EI": "bending_stiffness",
        "EA": "axial_stiffness",
        "PoissonRatio": "poisson_ratio",
        "GJ": "torsional_stiffness",
        "OuterContactDiameter": "outer_contact_diameter",
        "InnerContactDiameter": "inner_contact_diameter",
        "ContactDiameter": "contact_diameter",
        "Ca": "added_mass_coefficients",
        "Cm": "inertia_coefficients",
        "Cs": "slam_entry_coefficient",
        "Ce": "slam_exit_coefficient",
        "Cd": "drag_coefficients",
        "Cl": "lift_coefficient",
        "NormalDragLiftDiameter": "normal_drag_lift_diameter",
        "AxialDragLiftDiameter": "axial_drag_lift_diameter",
        "StressOD": "stress_outer_diameter",
        "StressID": "stress_inner_diameter",
        "AllowableStress": "allowable_stress",
        "SeabedLateralFrictionCoefficient": "seabed_lateral_friction",
        "SeabedAxialFrictionCoefficient": "seabed_axial_friction",
        "SeabedNormalFrictionCoefficient": "seabed_normal_friction",
        # Homogeneous pipe category
        "MaterialDensity": "material_density",
        "E": "youngs_modulus",
        "CoatingThickness": "coating_thickness",
        "CoatingMaterialDensity": "coating_material_density",
        "LiningThickness": "lining_thickness",
        "Cdn": "normal_drag_coefficient",
        "Cdz": "axial_drag_coefficient",
        "Can": "normal_added_mass_coefficient",
        "Caz": "axial_added_mass_coefficient",
        "SMYS": "smys",
    }
)

VESSEL_SCOPE = ObjectScope(
    scalars={
        "VesselType": "vessel_type",
        "Draught": "draught",
        "Length": "length",
        "Connection": "connection",
        "InitialPosition": "initial_position",
        "Orientation": "orientation",
        "IncludedInStatics": "included_in_statics",
        "PrimaryMotion": "primary_motion",
        "SuperimposedMotion": "superimposed_motion",
    }
)

# 6D buoys: placement, mass and hydrodynamic properties. Wire-frame drawing
# tables, stacked-buoy cylinders, wings, supports and applied loads stay residual.
BUOY_6D_SCOPE = ObjectScope(
    scalars={
        "BuoyType": "buoy_type",
        "Connection": "connection",
        "ConnectionzRelativeTo": "z_relative_to",
        "DegreesOfFreedomInStatics": "degrees_of_freedom_in_statics",
        "InitialPosition": "initial_position",
        "InitialAttitude": "initial_attitude",
        # Legacy placement keys (pre-vector layout)
        "InitialX": "initial_x",
        "InitialY": "initial_y",
        "InitialZ": "initial_z",
        "InitialRotation1": "initial_rotation1",
        "InitialRotation2": "initial_rotation2",
        "InitialRotation3": "initial_rotation3",
        "DisturbanceVessel": "disturbance_vessel",
        "WaveCalculationMethod": "wave_calculation_method",
        "Mass": "mass",
        "MomentsOfInertia": "moments_of_inertia",
        "CentreOfMass": "centre_of_mass",
        "Volume": "volume",
        "Height": "height",
        "CentreOfVolume": "centre_of_volume",
        "BulkModulus": "bulk_modulus",
        "SeabedFrictionCoefficient": "seabed_friction_coefficient",
        "TotalContactArea": "total_contact_area",
        "LumpedBuoyAddedMassMethod": "lumped_buoy_added_mass_method",
        "StackedBuoyAddedMassAndDampingMethod": "stacked_buoy_added_mass_and_damping_method",
        "DampingRelativeTo": "damping_relative_to",
        "UnitDampingForce": "unit_damping_force",
        "UnitDampingMoment": "unit_damping_moment",
        "DragArea": "drag_area",
        "DragAreaMoment": "drag_area_moment",
        "DragForceCoefficient": "drag_force_coefficient",
        "DragMomentCoefficient": "drag_moment_coefficient",
        "HydrodynamicMass": "hydrodynamic_mass",
        "HydrodynamicInertia": "hydrodynamic_inertia",
        "AddedMassCoefficient": "added_mass_coefficient",
        "AddedInertiaCoefficient": "added_inertia_coefficient",
        "FluidAccelerationForceCoefficient": "fluid_acceleration_force_coefficient",
        "MunkMomentCoefficient": "munk_moment_coefficient",
    }
)

# 3D buoys: placement, mass, volume, contact and drag / added-mass properties.
# Templates written by hand use the older drag spelling (DragAreaX/Y/Z,
# DragCoefficient, AddedMassCoefficient); the two coefficient spellings share a
# spec name, and an object that carries both is refused. Pen, visibility and
# label keys stay residual.
BUOY_3D_SCOPE = ObjectScope(
    scalars={
        "BuoyType": "buoy_type",
        "Connection": "connection",
        "ConnectionzRelativeTo": "z_relative_to",
        "InitialPosition": "initial_position",
        "InitialX": "initial_x",
        "InitialY": "initial_y",
        "InitialZ": "initial_z",
        "IncludedInStatics": "included_in_statics",
        "DisturbanceVessel": "disturbance_vessel",
        "WaveCalculationMethod": "wave_calculation_method",
        "Mass": "mass",
        "Volume": "volume",
        "Height": "height",
        "Diameter": "diameter",
        "BulkModulus": "bulk_modulus",
        "SeabedFrictionCoefficient": "seabed_friction_coefficient",
        "ContactArea": "contact_area",
        "DragArea": "drag_area",
        "DragAreaX": "drag_area_x",
        "DragAreaY": "drag_area_y",
        "DragAreaZ": "drag_area_z",
        "Cd": "drag_coefficient",
        "DragCoefficient": "drag_coefficient",
        "Ca": "added_mass_coefficient",
        "AddedMassCoefficient": "added_mass_coefficient",
    }
)

LINE_SCOPE = ObjectScope(
    scalars={
        "IncludeTorsion": "include_torsion",
        "TopEnd": "top_end",
        "Representation": "representation",
        "LayAzimuth": "lay_azimuth",
        "AsLaidTension": "as_laid_tension",
        "ContentsMethod": "contents_method",
        "ContentsDensity": "contents_density",
        "ContentsPressureRefZ": "contents_pressure_ref_z",
        "ContentsPressure": "contents_pressure",
        "ContentsFlowRate": "contents_flow_rate",
        "ContentsTemperature": "contents_temperature",
        "IncludedInStatics": "included_in_statics",
        "StaticsStep1": "statics_step1",
        "StaticsStep2": "statics_step2",
        # Legacy end-connection keys (pre-table layout)
        "EndAConnection": "end_a_connection",
        "EndAX": "end_a_x",
        "EndAY": "end_a_y",
        "EndAZ": "end_a_z",
        "EndBConnection": "end_b_connection",
        "EndBX": "end_b_x",
        "EndBY": "end_b_y",
        "EndBZ": "end_b_z",
    },
    tables=(
        _table(
            "end_connections",
            {"Connection", "ConnectionX", "ConnectionY", "ConnectionZ"},
            {
                "Connection": "connection",
                "ConnectionX": "x",
                "ConnectionY": "y",
                "ConnectionZ": "z",
                "ConnectionAzimuth": "azimuth",
                "ConnectionAzm": "azimuth",
                "ConnectionDeclination": "declination",
                "ConnectionDec": "declination",
                "ConnectionGamma": "gamma",
                "ConnectionReleaseStage": "release_stage",
                "ReleaseStage": "release_stage",
                "ConnectionzRelativeTo": "z_relative_to",
            },
        ),
        _table(
            "sections",
            {"LineType", "Length"},
            {
                "LineType": "line_type",
                "Length": "length",
                "TargetSegmentLength": "target_segment_length",
                "NumberOfSegments": "number_of_segments",
                "Expansion": "expansion",
                "ClashCheck": "clash_check",
            },
        ),
    ),
)

_WING_COLUMNS = {"Angle": "angle", "Lift": "lift", "Drag": "drag", "Moment": "moment"}
_WING_TABLE = TableScope("coefficients", frozenset(_WING_COLUMNS), _WING_COLUMNS, finite_rows=True)
WING_TYPE_SCOPE = ObjectScope(scalars={}, tables=(_WING_TABLE,))
_EXPANSION_TABLE = TableScope(
    spec_key="factors",
    identifying=frozenset({
        "ExpansionTableTemperature", "ExpansionTablePressure", "ExpansionTableExpansionFactor",
    }),
    # Keep the grid in the residual so factor edits cannot resize or replace it.
    columns={"ExpansionTableExpansionFactor": "factor"},
    finite_rows=True,
    # Orcina defines each factor by its temperature-pressure pair.
    bound={"ExpansionTableTemperature": "temperature", "ExpansionTablePressure": "pressure"},
)
EXPANSION_TABLE_SCOPE = ObjectScope(scalars={}, tables=(_EXPANSION_TABLE,))
MORISON_ELEMENT_SCOPE = ObjectScope(
    scalars={
        "NormalDragDiameter": "normal_drag_diameter",
        "NormalHydrodynamicDiameter": "normal_hydrodynamic_diameter",
    },
    non_negative_scalars=True,
)
# PyYAML reads OrcaFlex numbers such as -100e-6 as strings.
_EXPONENT = re.compile(r"[+-]?(?:[0-9]+\.?[0-9]*|\.[0-9]+)[eE][+-]?[0-9]+")

# OrcaFlex top-level section -> (spec key, scope, singleton?)
SECTION_SCOPES: dict[str, tuple[str, ObjectScope, bool]] = {
    "Environment": ("environment", ENVIRONMENT_SCOPE, True),
    "LineTypes": ("line_types", LINE_TYPE_SCOPE, False),
    "Vessels": ("vessels", VESSEL_SCOPE, False),
    "WingTypes": ("wing_types", WING_TYPE_SCOPE, False),
    "ExpansionTables": ("expansion_tables", EXPANSION_TABLE_SCOPE, False),
    "MorisonElementTypes": ("morison_element_types", MORISON_ELEMENT_SCOPE, False),
    "6DBuoys": ("buoys_6d", BUOY_6D_SCOPE, False),
    "3DBuoys": ("buoys_3d", BUOY_3D_SCOPE, False),
    "Lines": ("lines", LINE_SCOPE, False),
}


# ---------------------------------------------------------------------------
# Extraction
# ---------------------------------------------------------------------------


@dataclass
class TypeCoverage:
    """Key-level coverage for one object type (table columns count singly)."""

    objects: int = 0
    keys: int = 0
    keys_in_spec: int = 0
    residual: Counter = field(default_factory=Counter)

    @property
    def fraction(self) -> float | None:
        return self.keys_in_spec / self.keys if self.keys else None

    def add(self, other: "TypeCoverage") -> None:
        self.objects += other.objects
        self.keys += other.keys
        self.keys_in_spec += other.keys_in_spec
        self.residual.update(other.residual)

    def as_dict(self) -> dict[str, Any]:
        return {
            "objects": self.objects,
            "keys": self.keys,
            "keys_in_spec": self.keys_in_spec,
            "fraction": None if self.fraction is None else round(self.fraction, 4),
            "residual": dict(sorted(self.residual.items(), key=lambda kv: (-kv[1], kv[0]))),
        }


@dataclass
class Extraction:
    """Result of ``extract``: the spec plus the measured residual."""

    spec: dict[str, Any]
    coverage: dict[str, TypeCoverage]
    out_of_scope_sections: dict[str, int]
    dependencies: dict[str, Any]
    findings: list[str]

    @property
    def self_contained(self) -> bool:
        return not self.dependencies


def _columns(key: str) -> list[str]:
    return [column.strip() for column in key.split(",")]


def _match_table(key: Any, scope: ObjectScope) -> TableScope | None:
    if not isinstance(key, str) or "," not in key:
        return None
    columns = set(_columns(key))
    for table in scope.tables:
        if table.identifying <= columns:
            return table
    return None


def _set_once(params: dict[str, Any], spec_key: str, value: Any, where: str) -> None:
    # Two OrcaFlex keys or columns reaching one spec name would drop one silently.
    if spec_key in params:
        raise ModelTextError(f"{where}: more than one source for parameter {spec_key!r}")
    params[spec_key] = value


def _extract_object(
    obj: dict[str, Any], scope: ObjectScope, type_name: str,
    coverage: dict[str, TypeCoverage], findings: list[str], where: str,
) -> dict[str, Any]:
    """Extract properties from a parsed model object.

    Wing coefficients and expansion factors must be finite reals, Morison
    diameters finite and nonnegative. Each fixed expansion axis must contain
    finite reals throughout or N/A throughout.
    """
    cov = coverage.setdefault(type_name, TypeCoverage())
    cov.objects += 1
    params: dict[str, Any] = {}
    for key, value in obj.items():
        if key == "Name":
            continue
        if key in scope.scalars:
            try:
                value = scope.check(key, value, key)
            except (TypeError, ValueError) as exc:
                raise ModelTextError(f"{where}: {exc}") from exc
            _set_once(params, scope.scalars[key], copy.deepcopy(value), where)
            cov.keys += 1
            cov.keys_in_spec += 1
            continue
        table = _match_table(key, scope)
        if table is not None:
            columns = _columns(key)
            if table.finite_rows:
                if not isinstance(value, list):
                    raise ModelTextError(f"{where}: {table.spec_key} must be a list")
                if len(set(columns)) != len(columns):
                    raise ModelTextError(f"{where}: duplicate column in {key!r}")
            # Each fixed grid axis is either numeric throughout or entirely N/A.
            grid = table.identifying - table.columns.keys() if table.finite_rows else set()
            inactive: dict[str, bool] = {}
            rows_out = []
            for row in value or []:
                if not isinstance(row, list):
                    raise ModelTextError(f"{where}: table {key!r} row is not a list")
                cells: dict[str, Any] = {}
                for column, cell in zip(columns, row):
                    if column in grid:
                        missing = isinstance(cell, str) and cell == "N/A"
                        if inactive.setdefault(column, missing) != missing:
                            raise ModelTextError(f"{where}: mixed N/A and numeric values in {column}")
                        if missing:
                            if column in table.bound:
                                _set_once(cells, table.bound[column], "N/A", f"{where}.{key}")
                            continue
                    if table.finite_rows and column in table.identifying:
                        if isinstance(cell, str) and _EXPONENT.fullmatch(cell):
                            cell = float(cell)
                        try:
                            finite(column, cell)
                        except (TypeError, ValueError) as exc:
                            raise ModelTextError(f"{where}[{len(rows_out)}]: {exc}") from exc
                    if column in table.columns:
                        _set_once(cells, table.columns[column], copy.deepcopy(cell), f"{where}.{key}")
                    elif column in table.bound:
                        _set_once(cells, table.bound[column], copy.deepcopy(cell), f"{where}.{key}")
                if table.finite_rows and not table.identifying.issubset(columns[:len(row)]):
                    raise ModelTextError(f"{where}: incomplete {table.spec_key} row")
                if len(row) > len(columns):
                    raise ModelTextError(f"{where}: table {key!r} row is longer than its header")
                rows_out.append(cells)
            _set_once(params, table.spec_key, rows_out, where)
            for column in columns:
                cov.keys += 1
                if column in table.columns:
                    cov.keys_in_spec += 1
                else:
                    cov.residual[f"{key} :: {column}"] += 1
            continue
        if key in scope.children:
            spec_key, child_scope = scope.children[key]
            params[spec_key] = _extract_named_list(
                [] if value is None else value, child_scope, f"{type_name}.{key}", coverage, findings, f"{where}.{key}"
            )
            continue
        cov.keys += 1
        cov.residual[key] += 1
    return params


def _named_objects(items: Any, where: str) -> list[tuple[Any, dict[str, Any]]]:
    """Objects of a section in either OrcaFlex form, as (name, properties).

    OrcaFlex writes object sections as a list of mappings carrying ``Name``,
    or as a mapping keyed by name. Both are accepted; ``apply_spec`` writes
    back into whichever form the base uses. A blank or ``~`` section
    (``None`` or ``""``) is an empty section, as ``[]`` is.
    """
    if items is None or (isinstance(items, str) and items == ""):
        return []
    if isinstance(items, dict):
        pairs = []
        for name, obj in items.items():
            if name in OBJECT_OPERATIONS:
                continue
            if obj is None or obj == "":
                obj = {}  # an object with all defaults; not written back
            if not isinstance(obj, dict):
                raise ModelTextError(f"{where}[{name}] is not a mapping")
            pairs.append((name, obj))
        return pairs
    if not isinstance(items, list):
        raise ModelTextError(f"{where} is neither a list nor a name-keyed mapping")
    pairs = []
    seen = set()
    for index, obj in enumerate(items):
        if not isinstance(obj, dict) or "Name" not in obj:
            raise ModelTextError(f"{where}[{index}] has no Name")
        if obj["Name"] in seen:
            raise ModelTextError(f"{where}: duplicate object name {obj['Name']!r}")
        seen.add(obj["Name"])
        pairs.append((obj["Name"], obj))
    return pairs


def _extract_named_list(
    items: Any, scope: ObjectScope, type_name: str,
    coverage: dict[str, TypeCoverage], findings: list[str], where: str,
) -> dict[str, Any]:
    if isinstance(items, dict):
        for operation in OBJECT_OPERATIONS:
            if operation in items:
                cov = coverage.setdefault(type_name, TypeCoverage())
                cov.keys += 1
                cov.residual[f"<operation {operation}>"] += 1
    return {
        name: _extract_object(obj, scope, type_name, coverage, findings, f"{where}[{name}]")
        for name, obj in _named_objects(items, where)
    }


def extract(model: ModelText) -> Extraction:
    """Extract a parsed YAML model, checking Morison diameters before fingerprinting."""
    data = model.data
    coverage: dict[str, TypeCoverage] = {}
    findings: list[str] = []
    spec: dict[str, Any] = {
        "schema": SPEC_SCHEMA,
        "source": {
            "program_version": model.program_version,
        },
    }
    for section, (spec_key, scope, singleton) in SECTION_SCOPES.items():
        if section not in data:
            continue
        value = data[section]
        if singleton:
            if not isinstance(value, dict):
                raise ModelTextError(f"{section} is not a mapping")
            spec[spec_key] = _extract_object(value, scope, section, coverage, findings, section)
        else:
            spec[spec_key] = _extract_named_list(value, scope, section, coverage, findings, section)
    spec["source"]["base_sha256"] = fingerprint(data)
    out_of_scope = {}
    for section, value in data.items():
        if section in SECTION_SCOPES or section in DEPENDENCY_KEYS:
            continue
        out_of_scope[section] = len(value) if isinstance(value, list) else 1
    findings.extend(model.warnings)
    dependencies = _find_dependencies(data)
    if dependencies:
        findings.append(
            "model depends on other files (" + ", ".join(sorted(dependencies))
            + "); unresolved, so the spec holds only the values set in this file"
        )
    return Extraction(spec, coverage, out_of_scope, dependencies, findings)


def _find_dependencies(value: Any, where: str = "") -> dict[str, Any]:
    """BaseFile / IncludeFile references anywhere in the model, by location."""
    found: dict[str, Any] = {}
    if isinstance(value, dict):
        for key, item in value.items():
            path = f"{where}.{key}" if where else str(key)
            if key in DEPENDENCY_KEYS:
                found[path] = item
            else:
                found.update(_find_dependencies(item, path))
    elif isinstance(value, list):
        for index, item in enumerate(value):
            found.update(_find_dependencies(item, f"{where}[{index}]"))
    return found


def fingerprint(data: dict[str, Any]) -> str:
    """SHA-256 of the canonical dump of parsed model data."""
    text = yaml.dump(data, Dumper=_ModelDumper, sort_keys=False, width=10_000)
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


# ---------------------------------------------------------------------------
# Application (spec -> model)
# ---------------------------------------------------------------------------


def _apply_object(obj: dict[str, Any], params: dict[str, Any], scope: ObjectScope, where: str) -> None:
    """Apply a parameter mapping; checked keys (``ObjectScope.check``) are validated in base and spec."""
    for key in scope.scalars.keys() & obj.keys():
        try:
            scope.check(key, obj[key], key)
        except (TypeError, ValueError) as exc:
            raise SpecApplicationError(f"{where}: {exc}") from exc
    reverse_scalars = {spec_key: key for key, spec_key in scope.scalars.items()}
    tables = {table.spec_key: table for table in scope.tables}
    children = {spec_key: (key, child) for key, (spec_key, child) in scope.children.items()}
    for spec_key, value in params.items():
        if spec_key in tables:
            _apply_table(obj, tables[spec_key], value, scope, f"{where}.{spec_key}")
        elif spec_key in children:
            key, child_scope = children[spec_key]
            if key not in obj:
                raise SpecApplicationError(f"{where}: base has no {key}")
            _apply_named_list(obj[key], value, child_scope, f"{where}.{key}")
        else:
            candidates = [k for k, s in scope.scalars.items() if s == spec_key and k in obj]
            if spec_key not in reverse_scalars:
                raise SpecApplicationError(f"{where}: {spec_key!r} is not a parameter in scope")
            if len(candidates) != 1:
                raise SpecApplicationError(
                    f"{where}: {spec_key!r} is not present in the base model; inserting keys "
                    "is outside this slice because OrcaFlex applies keys in order"
                )
            key = candidates[0]
            if scope.checked(key):
                try:
                    value = scope.check(key, value, spec_key)
                except (TypeError, ValueError) as exc:
                    raise SpecApplicationError(f"{where}: {exc}") from exc
                if isinstance(obj[key], str) and value is not None and float(obj[key]) == value:
                    continue
            obj[key] = copy.deepcopy(value)


def _apply_table(obj: dict[str, Any], table: TableScope, rows: list, scope: ObjectScope, where: str) -> None:
    """Apply a list of spec mappings to a matching table of base row lists.

    Row keys must name editable or read-only columns present in the base.
    Wing coefficients and expansion factors must be finite reals in both
    inputs. Each base expansion axis must contain finite reals throughout
    or N/A throughout. Source exponent tokens are accepted in the base.
    Each saved expansion row carries its temperature and pressure, each a
    finite real or the text N/A; a row whose base point differs is refused.
    """
    keys = [k for k in obj if _match_table(k, scope) is table]
    if len(keys) != 1:
        raise SpecApplicationError(f"{where}: base has {len(keys)} matching tables")
    key = keys[0]
    columns = _columns(key)
    if table.finite_rows:
        if not isinstance(rows, list) or not isinstance(obj[key], list):
            raise SpecApplicationError(f"{where}: expected a list of rows")
        # Validate the saved spec's current base, including rows a resize removes.
        try:
            _extract_object({key: obj[key]}, scope, where, {}, [], where)
        except ModelTextError as exc:
            raise SpecApplicationError(str(exc)) from exc
    old_rows = obj[key] or []
    residual_columns = [c for c in columns if c not in table.columns]
    if len(rows) != len(old_rows) and residual_columns:
        raise SpecApplicationError(
            f"{where}: row count {len(old_rows)} -> {len(rows)} would leave residual "
            f"columns {residual_columns} undefined"
        )
    mapped = table.columns | table.bound
    allowed = {mapped[c] for c in columns if c in mapped}
    new_rows = []
    for index, row in enumerate(rows):
        old = old_rows[index] if index < len(old_rows) else []
        expected = [*table.bound.values(), *table.columns.values()]
        if table.finite_rows and (not isinstance(row, dict) or row.keys() != set(expected)):
            raise SpecApplicationError(f"{where}[{index}]: expected {expected}")
        unknown = set(row) - allowed
        if unknown:
            raise SpecApplicationError(
                f"{where}[{index}]: columns {sorted(unknown, key=repr)} not in base table"
            )
        for column, spec_column in table.bound.items():
            # The base cell was validated above: finite, an exponent token or N/A.
            base = old[columns.index(column)]
            saved = row[spec_column]
            if not (isinstance(saved, str) and saved == "N/A"):
                try:
                    saved = finite(spec_column, saved)
                except (TypeError, ValueError) as exc:
                    raise SpecApplicationError(f"{where}[{index}]: {exc}") from exc
            if isinstance(base, str) and base != "N/A":
                base = float(base)
            if isinstance(saved, str) != isinstance(base, str) or saved != base:
                raise SpecApplicationError(
                    f"{where}[{index}]: saved {spec_column} {row[spec_column]!r} does not match "
                    f"base {old[columns.index(column)]!r}; the grid changed since the spec was saved"
                )
        cells = []
        for position, column in enumerate(columns):
            spec_column = table.columns.get(column)
            if spec_column is not None and spec_column in row:
                cell = row[spec_column]
                if table.finite_rows:
                    try:
                        number = finite(spec_column, cell)
                    except (TypeError, ValueError) as exc:
                        raise SpecApplicationError(f"{where}[{index}]: {exc}") from exc
                    # Preserve integer spelling and unchanged source exponent tokens.
                    previous = old[position] if position < len(old) else None
                    cell = int(cell) if isinstance(cell, Integral) else number
                    if isinstance(previous, str) and _EXPONENT.fullmatch(previous) and float(previous) == cell:
                        cell = previous
                cells.append(("set", copy.deepcopy(cell)))
            elif spec_column is None and position < len(old):
                cells.append(("set", old[position]))
            else:
                cells.append(("absent", None))
        while cells and cells[-1][0] == "absent":
            cells.pop()  # OrcaFlex rows may omit trailing cells
        if any(state == "absent" for state, _ in cells):
            raise SpecApplicationError(f"{where}[{index}]: a cell before the last given one is absent")
        new_rows.append([v for _, v in cells])
    obj[key] = new_rows


def _apply_named_list(items: list | dict, named: dict[str, Any], scope: ObjectScope, where: str) -> None:
    """Apply parameter mappings by name to a list or name-keyed base section.

    _apply_object validates each edited object's base and spec diameters as
    finite nonnegative reals. Blank base sections accept only an empty spec.
    """
    by_name = dict(_named_objects(items, where))
    for name, params in named.items():
        if name not in by_name:
            raise SpecApplicationError(
                f"{where}: object {name!r} is not in the base model; adding objects is outside this slice"
            )
        obj = by_name[name]
        if isinstance(items, dict) and isinstance(items[name], dict):
            # deepcopy preserves aliases. Detach this name before replacing
            # properties, even when the spec omits the other name.
            obj = items[name] = obj.copy()
        _apply_object(obj, params, scope, f"{where}[{name}]")


def apply_spec(base: ModelText | dict[str, Any], spec: dict[str, Any]) -> dict[str, Any]:
    """Return a copy of the base model data with the spec values written in."""
    data = copy.deepcopy(base.data if isinstance(base, ModelText) else base)
    if spec.get("schema") != SPEC_SCHEMA:
        raise SpecApplicationError(f"spec schema {spec.get('schema')!r} is not {SPEC_SCHEMA!r}")
    known = {"schema", "source"} | {spec_key for spec_key, _, _ in SECTION_SCOPES.values()}
    unknown = set(spec) - known
    if unknown:
        raise SpecApplicationError(f"spec sections {sorted(unknown)} are not in scope")
    for section, (spec_key, scope, singleton) in SECTION_SCOPES.items():
        if spec_key not in spec:
            continue
        if section not in data:
            raise SpecApplicationError(f"base model has no {section}")
        if singleton:
            _apply_object(data[section], spec[spec_key], scope, section)
        else:
            _apply_named_list(data[section], spec[spec_key], scope, section)
    return data


def render(base: ModelText, spec: dict[str, Any]) -> str:
    """spec + base model -> OrcaFlex model YAML text."""
    return dump_model(apply_spec(base, spec), base.header)


# ---------------------------------------------------------------------------
# Round-trip verification
# ---------------------------------------------------------------------------


def _residual_view(data: dict[str, Any]) -> dict[str, Any]:
    """Model data with every in-scope value blanked: what the spec does not hold."""
    blank = copy.deepcopy(data)
    _blank_sections(blank)
    return blank


def _blank_object(obj: dict[str, Any], scope: ObjectScope) -> None:
    for key in list(obj):
        if key in scope.scalars:
            obj[key] = "<spec>"
        elif (table := _match_table(key, scope)) is not None:
            columns = _columns(key)
            obj[key] = [
                [("<spec>" if c in table.columns else v) for c, v in zip(columns, row)]
                if isinstance(row, list) else row
                for row in (obj[key] or [])
            ]
            # Row count is a spec parameter when every column is in scope.
            if all(c in table.columns for c in columns):
                obj[key] = "<spec rows>"
        elif key in scope.children:
            for _, child in _named_objects(obj[key], key):
                _blank_object(child, scope.children[key][1])


def _blank_sections(data: dict[str, Any]) -> None:
    for section, (_, scope, singleton) in SECTION_SCOPES.items():
        value = data.get(section)
        if singleton and isinstance(value, dict):
            _blank_object(value, scope)
        elif not singleton and value is not None:
            for _, obj in _named_objects(value, section):
                _blank_object(obj, scope)


def perturb(spec: dict[str, Any]) -> dict[str, Any]:
    """Perturb editable numbers in an extracted spec while preserving grid coordinates."""

    def change(value: Any) -> Any:
        if isinstance(value, bool):
            return value
        if isinstance(value, int):
            return value + 1
        if isinstance(value, float):
            return value * 1.25 + 0.5 if value == value and abs(value) != float("inf") else value
        if isinstance(value, list):
            return [change(v) for v in value]
        if isinstance(value, dict):
            return {k: change(v) for k, v in value.items()}
        return value

    edited = {k: (v if k in {"schema", "source"} else change(v)) for k, v in spec.items()}
    # Grid points bound to saved rows are read-only; editing them is refused.
    for _, (spec_key, scope, singleton) in SECTION_SCOPES.items():
        if singleton or not isinstance(spec.get(spec_key), dict):
            continue
        for name, params in spec[spec_key].items():
            for table in scope.tables:
                if not table.bound or not isinstance(params, dict):
                    continue
                for old, new in zip(params.get(table.spec_key) or [], edited[spec_key][name].get(table.spec_key) or []):
                    for bound_key in table.bound.values():
                        if isinstance(old, dict) and bound_key in old:
                            new[bound_key] = old[bound_key]
    return edited


@dataclass
class RoundTripResult:
    """Outcome of ``verify_round_trip`` for one model."""

    model_to_model: bool
    text_model_to_model: bool
    spec_to_spec: bool
    residual_preserved: bool
    extraction: Extraction

    @property
    def ok(self) -> bool:
        return self.model_to_model and self.text_model_to_model and self.spec_to_spec and self.residual_preserved


def _strip_source(spec: dict[str, Any]) -> dict[str, Any]:
    return {k: v for k, v in spec.items() if k != "source"}


def verify_round_trip(model: ModelText) -> RoundTripResult:
    """Run both round-trip directions on one model (see module docstring)."""
    extraction = extract(model)
    rebuilt = apply_spec(model, extraction.spec)
    model_to_model = rebuilt == model.data
    text_model_to_model = parse_model_text(dump_model(rebuilt, model.header)).data == model.data

    edited = perturb(extraction.spec)
    new_model = parse_model_text(render(model, edited))
    re_extracted = extract(new_model).spec
    spec_to_spec = _strip_source(re_extracted) == _strip_source(edited)
    residual_preserved = _residual_view(new_model.data) == _residual_view(model.data)
    return RoundTripResult(model_to_model, text_model_to_model, spec_to_spec, residual_preserved, extraction)


# ---------------------------------------------------------------------------
# Optional licensed path
# ---------------------------------------------------------------------------


def convert_dat_to_yml(dat_path: Path | str, yml_path: Path | str) -> Path:  # pragma: no cover
    """OPTIONAL, needs OrcFxAPI and a licence: save a binary ``.dat`` as text.

    The licence-free round trip above never calls this. It is not exercised
    by the test suite.
    """
    try:
        import OrcFxAPI  # type: ignore[import-not-found]
    except ImportError as exc:
        raise RuntimeError("OrcFxAPI is not installed; .dat models need a licensed conversion") from exc
    model = OrcFxAPI.Model(str(dat_path))
    model.SaveData(str(yml_path))
    return Path(yml_path)


# ---------------------------------------------------------------------------
# Corpus coverage report (Issue #2078 phase 3 acceptance)
# ---------------------------------------------------------------------------

_MODEL_MARKERS = (re.compile(r"^Environment:", re.M), re.compile(r"^Lines:", re.M))


def select_models(root: Path, patterns: list[str]) -> list[Path]:
    """Text models under root holding top-level Environment and Lines sections."""
    root = root.resolve(strict=True)
    selected = set()
    for pattern in patterns:
        if Path(pattern).is_absolute() or ".." in Path(pattern).parts:
            raise ValueError("Selection patterns must stay relative to the root")
        for path in root.glob(pattern):
            if path.suffix.lower() not in {".yml", ".yaml"} or not path.is_file():
                continue
            text = path.read_bytes().decode("utf-8", errors="replace")
            if all(marker.search(text) for marker in _MODEL_MARKERS):
                selected.add(path)
    return sorted(selected)


def corpus_report(root: Path, paths: list[Path]) -> tuple[list[dict], dict]:
    """Round-trip every model; return per-file rows and an aggregate summary."""
    rows: list[dict] = []
    totals: dict[str, TypeCoverage] = {}
    out_of_scope: Counter = Counter()
    status: Counter = Counter()
    for path in paths:
        row: dict[str, Any] = {
            "path": path.resolve().relative_to(root.resolve()).as_posix(),
            "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
        }
        try:
            model = load_model(path)
            result = verify_round_trip(model)
        except (ModelTextError, SpecApplicationError) as exc:
            row.update(status="refused", reason=str(exc))
        else:
            ext = result.extraction
            row.update(
                status="ok" if result.ok else "failed",
                program_version=model.program_version,
                self_contained=ext.self_contained,
                checks={
                    "model_to_model": result.model_to_model,
                    "text_model_to_model": result.text_model_to_model,
                    "spec_to_spec": result.spec_to_spec,
                    "residual_preserved": result.residual_preserved,
                },
                findings=ext.findings,
                coverage={
                    name: {"objects": c.objects, "keys": c.keys, "keys_in_spec": c.keys_in_spec}
                    for name, c in sorted(ext.coverage.items())
                },
                out_of_scope_sections=dict(sorted(ext.out_of_scope_sections.items())),
            )
            for name, cov in ext.coverage.items():
                totals.setdefault(name, TypeCoverage()).add(cov)
            out_of_scope.update({k: v for k, v in ext.out_of_scope_sections.items()})
        status[row["status"]] += 1
        rows.append(row)
    summary = {
        "schema": SPEC_SCHEMA,
        "models": len(rows),
        "status": dict(sorted(status.items())),
        "self_contained": sum(1 for r in rows if r.get("self_contained")),
        "coverage_by_type": {name: c.as_dict() for name, c in sorted(totals.items())},
        "out_of_scope_objects": dict(sorted(out_of_scope.items(), key=lambda kv: (-kv[1], kv[0]))),
    }
    return rows, summary


def write_report(rows: list[dict], summary: dict, output: Path) -> None:
    """Write rows (JSON Lines) and a summary fingerprinting the table bytes."""
    import json

    output.mkdir(parents=True, exist_ok=True)
    table = "".join(json.dumps(row, sort_keys=True) + "\n" for row in rows).encode("utf-8")
    (output / "roundtrip.jsonl").write_bytes(table)
    summary = {
        "generator": "src/digitalmodel/solvers/orcaflex/parameterised_model.py",
        "table": "roundtrip.jsonl",
        "table_sha256": hashlib.sha256(table).hexdigest(),
        **summary,
    }
    (output / "summary.json").write_bytes((json.dumps(summary, indent=2) + "\n").encode("utf-8"))


def main(argv: list[str] | None = None) -> int:
    """Round-trip selected text models and write the coverage report."""
    import argparse

    parser = argparse.ArgumentParser(description="Parameterised OrcaFlex model round-trip report")
    parser.add_argument("root", type=Path)
    parser.add_argument("--select", action="append", help="Root-relative glob; repeatable")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args(argv)
    paths = select_models(args.root, args.select or ["**/*.yml"])
    rows, summary = corpus_report(args.root, paths)
    write_report(rows, summary, args.output)
    print(summary["status"])
    return 0 if summary["status"].get("failed", 0) == 0 else 1


if __name__ == "__main__":
    raise SystemExit(main())
