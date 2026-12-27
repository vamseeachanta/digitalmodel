# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Canonical input schema for diffraction analysis (WRK-057).

Solver-agnostic specification that can generate inputs for AQWA, OrcaWave,
and other BEM solvers. This is the 'spec.yml' format.

Uses Pydantic v2 models to capture the superset of fields needed by both
AQWA and OrcaWave backends. Each sub-model is independently validatable
and composable into the top-level DiffractionSpec.

Example usage:
    from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec

    spec = DiffractionSpec.from_yaml("analysis.yml")
    freqs = spec.frequencies.to_frequencies_rad_s()
    headings = spec.wave_headings.to_heading_list()
    bodies = spec.get_bodies()
"""

from __future__ import annotations

from enum import Enum
import math
from pathlib import Path
import warnings
from typing import Annotated, Any, Literal, Optional

import numpy as np
from pydantic import (
    BaseModel,
    BeforeValidator,
    Field,
    FiniteFloat,
    PrivateAttr,
    field_validator,
    model_serializer,
    model_validator,
)


# ---------------------------------------------------------------------------
# Enumerations
# ---------------------------------------------------------------------------


class AnalysisType(str, Enum):
    """Type of hydrodynamic analysis."""

    DIFFRACTION = "diffraction"
    RADIATION = "radiation"
    FULL_QTF = "full_qtf"
    FREQUENCY_DOMAIN = "frequency_domain"
    TIME_DOMAIN = "time_domain"


class MeshFormatType(str, Enum):
    """Supported mesh file formats."""

    GDF = "gdf"
    DAT = "dat"
    AQWA_DAT = "aqwa_dat"
    STL = "stl"
    MSH = "msh"
    OBJ = "obj"
    AUTO = "auto"  # detect from extension


class SymmetryType(str, Enum):
    """Mesh symmetry options."""

    NONE = "none"
    XZ = "xz"
    YZ = "yz"
    XZ_YZ = "xz+yz"


class FrequencyInputType(str, Enum):
    """How frequencies are specified."""

    PERIOD = "period"
    FREQUENCY = "frequency"


class FrequencyDistribution(str, Enum):
    """Frequency spacing distribution."""

    LINEAR = "linear"
    LOGARITHMIC = "logarithmic"


class LoadRAOMethod(str, Enum):
    """Load RAO calculation method."""

    HASKIND = "haskind"
    DIRECT = "direct"
    BOTH = "both"


class SolverPrecision(str, Enum):
    """Solver numerical precision."""

    SINGLE = "single"
    DOUBLE = "double"


class OutputFormat(str, Enum):
    """Output file formats."""

    CSV = "csv"
    XLSX = "xlsx"
    HDF5 = "hdf5"
    ORCAFLEX_YML = "orcaflex_yml"
    ORCAFLEX_JSON = "orcaflex_json"


class OutputComponent(str, Enum):
    """Result components to output."""

    RAOS = "raos"
    ADDED_MASS = "added_mass"
    DAMPING = "damping"
    EXCITATION = "excitation"
    MEAN_DRIFT = "mean_drift"
    QTF = "qtf"
    PRESSURE = "pressure"


# ---------------------------------------------------------------------------
# Sub-models
# ---------------------------------------------------------------------------


class VesselGeometry(BaseModel):
    """Geometry and declared body symmetry.

    Symmetry describes the stored mesh sector: none requires a full body,
    xz a y=0 half, yz an x=0 half, and xz+yz a quarter. GDF ISX/ISY
    must agree with that declaration in both forward backends. Full meshes
    must use none even when the physical body has mirror symmetry.
    """

    mesh_file: str = Field(
        ...,
        description="Path to mesh file (relative to spec.yml location)",
    )
    mesh_format: MeshFormatType = Field(
        MeshFormatType.AUTO,
        description=(
            "Mesh file format, auto-detected from extension if not specified"
        ),
    )
    symmetry: SymmetryType = Field(
        SymmetryType.NONE,
        description="Symmetry cuts of the stored mesh sector; GDF flags must agree",
    )
    buoyancy_relative_tolerance: Optional[float] = Field(
        default=None, ge=0, allow_inf_nan=False,
        description=(
            "Required relative mass/displaced-water-mass tolerance for the DF2 "
            "free-flotation screen; absent means NOT_EVALUATED. Supply a cited "
            "criterion appropriate to the body; no default is inferred."
        ),
    )
    reference_point: list[float] = Field(
        default=[0.0, 0.0, 0.0],
        description="Reference point [x, y, z] in meters",
    )
    waterline_z: float = Field(
        default=0.0,
        allow_inf_nan=False,
        description="Z-coordinate of waterline in meters",
    )
    length_units: str = Field(
        default="m",
        description="Length units of the mesh file",
    )

    @field_validator("reference_point")
    @classmethod
    def validate_reference_point(cls, v: list[float]) -> list[float]:
        """Require three reference-point coordinates."""
        if len(v) != 3:
            raise ValueError(
                "reference_point must have exactly 3 values [x, y, z]"
            )
        return _require_finite(v, "reference_point")


def _require_finite(values: list[float], name: str) -> list[float]:
    """Return ``values``, or raise when one of them is NaN or infinite."""
    if not all(math.isfinite(x) for x in values):
        raise ValueError(f"{name} must hold finite values, got {values}")
    return values


_INERTIA_PRINCIPAL_KEYS = ("Ixx", "Iyy", "Izz")
_INERTIA_TENSOR_KEYS = _INERTIA_PRINCIPAL_KEYS + ("Ixy", "Ixz", "Iyz")


class VesselInertia(BaseModel):
    """Vessel mass and inertia properties.

    Supports two modes:
    - ``explicit`` (default): Mass and inertia specified directly.
    - ``free_floating``: Mass auto-computed from displaced volume by solver.
      Only ``radii_of_gyration`` and ``cog_z`` are used; ``mass`` and
      ``centre_of_gravity`` are kept for schema compatibility but ignored
      by the OrcaWave backend.
    """

    mode: Literal["explicit", "free_floating"] = Field(
        "explicit",
        description=(
            "Inertia specification mode: 'explicit' (mass and inertia "
            "given directly) or 'free_floating' (mass auto-computed "
            "from displaced volume by the solver)"
        ),
    )
    mass: float = Field(
        ..., gt=0, allow_inf_nan=False, description="Vessel mass in kg"
    )
    centre_of_gravity: list[float] = Field(
        ...,
        description="Centre of gravity [x, y, z] in meters",
    )
    radii_of_gyration: Optional[list[float]] = Field(
        None,
        description="Radii of gyration [kxx, kyy, kzz] in meters",
    )
    inertia_tensor: Optional[dict[str, float]] = Field(
        None,
        description=(
            "Full inertia tensor components: "
            "Ixx, Iyy, Izz, Ixy, Ixz, Iyz (kg.m^2)"
        ),
    )
    cog_z: Optional[float] = Field(
        None,
        allow_inf_nan=False,
        description=(
            "Centre of gravity z-position relative to free surface (m). "
            "Only used in free_floating mode. Defaults to 0.0."
        ),
    )
    inertia_tensor_origin: str = Field(
        "body_origin",
        description=(
            "Origin for inertia tensor specification: "
            "'body_origin' or 'centre_of_mass'"
        ),
    )

    @field_validator("centre_of_gravity")
    @classmethod
    def validate_cog(cls, v: list[float]) -> list[float]:
        """Require three centre-of-gravity coordinates."""
        if len(v) != 3:
            raise ValueError(
                "centre_of_gravity must have exactly 3 values [x, y, z]"
            )
        return _require_finite(v, "centre_of_gravity")

    @field_validator("inertia_tensor")
    @classmethod
    def validate_inertia_tensor(
        cls, v: Optional[dict[str, float]]
    ) -> Optional[dict[str, float]]:
        """Require known component names, finite values and positive moments.

        D1-10: a misspelled or missing principal moment would otherwise be
        written to the solver deck as zero. Products of inertia (Ixy, Ixz,
        Iyz) are optional and default to zero.
        """
        if v is None:
            return v
        unknown = sorted(set(v) - set(_INERTIA_TENSOR_KEYS))
        if unknown:
            raise ValueError(
                f"inertia_tensor has unknown component(s) {unknown}; "
                f"allowed: {list(_INERTIA_TENSOR_KEYS)}"
            )
        missing = [k for k in _INERTIA_PRINCIPAL_KEYS if k not in v]
        if missing:
            raise ValueError(
                f"inertia_tensor is missing principal moment(s) {missing}"
            )
        for key, value in v.items():
            if not math.isfinite(value):
                raise ValueError(f"inertia_tensor[{key!r}] must be finite")
        for key in _INERTIA_PRINCIPAL_KEYS:
            if v[key] <= 0:
                raise ValueError(
                    f"inertia_tensor[{key!r}] must be > 0; got {v[key]}"
                )
        return v

    @field_validator("radii_of_gyration")
    @classmethod
    def validate_rog(
        cls, v: Optional[list[float]]
    ) -> Optional[list[float]]:
        """Require three radii of gyration when supplied."""
        if v is not None and len(v) != 3:
            raise ValueError(
                "radii_of_gyration must have exactly 3 values [kxx, kyy, kzz]"
            )
        if v is not None and not all(math.isfinite(k) and k > 0 for k in v):
            raise ValueError(
                f"radii_of_gyration must be finite and positive, got {v}"
            )
        return v

    @model_validator(mode="after")
    def check_inertia_specified(self) -> VesselInertia:
        """Require inertia data appropriate to the specified mode."""
        if self.mode == "free_floating":
            if self.radii_of_gyration is None:
                raise ValueError(
                    "radii_of_gyration is required in free_floating mode"
                )
        elif self.radii_of_gyration is None and self.inertia_tensor is None:
            raise ValueError(
                "Either radii_of_gyration or inertia_tensor must be specified"
            )
        return self


class VesselSpec(BaseModel):
    """Complete vessel specification."""

    name: str = Field(..., description="Vessel name identifier")
    type: Optional[str] = Field(
        None,
        description=(
            "Vessel type (e.g., FPSO, semi-sub, ship, spar, barge)"
        ),
    )
    geometry: VesselGeometry
    inertia: VesselInertia
    external_stiffness: Optional[list[list[float]]] = Field(
        None,
        description="Symmetric 6x6 external stiffness; SI force N, length m, angle rad",
    )
    external_damping: Optional[list[list[float]]] = Field(
        None,
        description="Symmetric 6x6 external damping; SI force N, length m, time s, angle rad",
    )
    external_stiffness_units: Optional[Literal["SI"]] = None
    external_damping_units: Optional[Literal["SI"]] = None
    external_stiffness_reference_point: Optional[
        Literal["body_origin", "centre_of_mass"]
    ] = None
    external_damping_reference_point: Optional[
        Literal["body_origin", "centre_of_mass"]
    ] = None
    fixed_dofs: Optional[list[str]] = Field(
        None,
        description=(
            "Fixed degrees of freedom: surge, sway, heave, roll, pitch, yaw"
        ),
    )
    control_surface: Optional["ControlSurfaceSpec"] = Field(
        None,
        description="Control surface mesh for mean drift loads",
    )

    @model_validator(mode="after")
    def check_external_matrix_contract(self) -> VesselSpec:
        """Require complete metadata; do not infer units or a matrix origin."""
        for kind in ("stiffness", "damping"):
            matrix = getattr(self, f"external_{kind}")
            units = getattr(self, f"external_{kind}_units")
            point = getattr(self, f"external_{kind}_reference_point")
            if matrix is not None and (units is None or point is None):
                raise ValueError(
                    f"external_{kind} requires units and reference_point"
                )
            if matrix is None and (units is not None or point is not None):
                raise ValueError(f"external_{kind} metadata requires a matrix")
            if matrix is not None:
                if len(matrix) != 6 or any(len(row) != 6 for row in matrix):
                    raise ValueError(f"external_{kind} must be 6x6")
                if not all(math.isfinite(x) for row in matrix for x in row):
                    raise ValueError(f"external_{kind} must contain finite values")
                if any(matrix[i][j] != matrix[j][i]
                       for i in range(6) for j in range(i)):
                    raise ValueError(f"external_{kind} must be symmetric")
        return self


class EnvironmentSpec(BaseModel):
    """Environmental conditions for the analysis."""

    water_depth: float | str = Field(
        ...,
        description="Water depth in meters, or 'infinite' for deep water",
    )
    water_density: float = Field(
        default=1025.0,
        gt=0,
        description="Water density in kg/m^3",
    )
    gravity: float = Field(
        default=9.80665,
        gt=0,
        description="Gravitational acceleration in m/s^2",
    )

    @field_validator("water_depth", mode="before")
    @classmethod
    def validate_water_depth(cls, v: Any) -> float | str:
        """Normalize deep water or require a positive numerical depth."""
        if isinstance(v, str):
            if v.lower() in ("infinite", "inf", "deep"):
                return "infinite"
            raise ValueError(
                f"Invalid water_depth string: {v}. "
                "Use 'infinite' for deep water."
            )
        if isinstance(v, (int, float)):
            if v == math.inf:
                return "infinite"
            if not v > 0:  # also refuses NaN
                raise ValueError(
                    "water_depth must be positive or 'infinite'"
                )
            return float(v)
        raise ValueError(
            f"water_depth must be a number or 'infinite', got {type(v)}"
        )

    @field_validator("water_density")
    @classmethod
    def validate_water_density(cls, v: float) -> float:
        """Screen 958.65 <= density <= 1214 kg/m^3, inclusive.

        This input envelope spans hot fresh water to observed dense brine; it
        is not an equation of state or a bound on every possible salt solution.
        USGS Water Science School, "Water Density", temperature table: fresh
        water at 100 C is 0.95865 g/cm^3 (958.65 kg/m^3):
        https://www.usgs.gov/water-science-school/science/water-density
        USGS, density and salinity data release, DOI 10.5066/P96MNH8J,
        description: supported upper density 1.214 g/cm^3 (1214 kg/m^3):
        https://www.usgs.gov/data/density-and-salinity-data-validate-equation-state-hypersaline-water-great-salt-lake-utah-2021
        Both accessed 2026-10-13. Conditions outside this screening envelope
        require a separately qualified fluid model, not silent acceptance.
        """
        if not (958.65 <= v <= 1214.0):
            raise ValueError(
                f"water_density={v} kg/m³ is outside the screening range "
                "[958.65, 1214] kg/m^3; supply kg/m^3, not t/m^3."
            )
        return v


class FrequencyRangeSpec(BaseModel):
    """Frequency range specification (alternative to explicit values)."""

    start: float = Field(..., gt=0)
    end: float = Field(..., gt=0)
    count: int = Field(..., gt=0)
    distribution: FrequencyDistribution = Field(
        FrequencyDistribution.LINEAR,
    )


class FrequencySpec(BaseModel):
    """Frequency/period specification for the analysis."""

    input_type: FrequencyInputType = Field(
        FrequencyInputType.FREQUENCY,
        description="Whether values are periods (s) or frequencies (rad/s)",
    )
    values: Optional[list[float]] = Field(
        None,
        description="Explicit list of frequency/period values",
    )
    range: Optional[FrequencyRangeSpec] = Field(
        None,
        description="Range specification (alternative to explicit values)",
    )

    @model_validator(mode="after")
    def check_values_or_range(self) -> FrequencySpec:
        """Require exactly one frequency definition."""
        if self.values is None and self.range is None:
            raise ValueError(
                "Either 'values' or 'range' must be specified for frequencies"
            )
        if self.values is not None and self.range is not None:
            raise ValueError(
                "Specify either 'values' or 'range', not both"
            )
        return self

    def to_frequencies_rad_s(self) -> list[float]:
        """Convert to frequencies in rad/s regardless of input type."""
        if self.values is not None:
            raw = self.values
        else:
            r = self.range
            if r.distribution == FrequencyDistribution.LINEAR:
                raw = list(np.linspace(r.start, r.end, r.count))
            else:
                raw = list(
                    np.logspace(np.log10(r.start), np.log10(r.end), r.count)
                )

        invalid = [value for value in raw if not np.isfinite(value) or value <= 0]
        if invalid:
            raise ValueError(
                "Frequency/period values must be finite and greater than zero; "
                f"received {invalid!r}"
            )

        if self.input_type == FrequencyInputType.PERIOD:
            return [2.0 * np.pi / t for t in raw]
        return list(raw)

    def to_periods_s(self) -> list[float]:
        """Convert to periods in seconds regardless of input type."""
        freqs = self.to_frequencies_rad_s()
        return [2.0 * np.pi / w for w in freqs if w > 0]


class HeadingRangeSpec(BaseModel):
    """Heading range specification."""

    start: float = Field(default=0.0, allow_inf_nan=False)
    end: float = Field(default=180.0, allow_inf_nan=False)
    increment: float = Field(default=15.0, gt=0, allow_inf_nan=False)

    @model_validator(mode="after")
    def check_order(self) -> HeadingRangeSpec:
        """Refuse a range that holds no heading."""
        if self.end < self.start:
            raise ValueError(
                f"heading range end {self.end} is below its start {self.start}"
            )
        return self


class WaveHeadingSpec(BaseModel):
    """Wave heading specification."""

    values: Optional[list[float]] = Field(
        None,
        description="Explicit list of headings in degrees",
    )
    range: Optional[HeadingRangeSpec] = Field(
        None,
        description="Range specification",
    )
    symmetry: bool = Field(
        default=False,
        description=(
            "Exploit heading symmetry (0-180 mirrored to 180-360)"
        ),
    )

    @model_validator(mode="after")
    def check_values_or_range(self) -> WaveHeadingSpec:
        """Require exactly one heading definition."""
        if self.values is None and self.range is None:
            raise ValueError(
                "Either 'values' or 'range' must be specified "
                "for wave headings"
            )
        if self.values is not None and self.range is not None:
            raise ValueError(
                "Specify either 'values' or 'range', not both"
            )
        if self.values is not None:
            if not self.values:
                raise ValueError("wave heading values must not be empty")
            _require_finite(self.values, "wave heading values")
        return self

    def to_heading_list(self) -> list[float]:
        """Get headings as a flat list in degrees."""
        if self.values is not None:
            return self.values
        r = self.range
        headings: list[float] = []
        h = r.start
        while h <= r.end + 1e-9:
            headings.append(round(h, 6))
            h += r.increment
        return headings


class IrregularFrequencyMethod(str, Enum):
    """Irregular frequency removal method (#501).

    - ``none``: no removal (legacy ``remove_irregular_frequencies: false``)
    - ``interior_panels``: interior surface panels, triangulation method
      (legacy ``remove_irregular_frequencies: true`` and the default)
    - ``control_surface``: unsupported by the OrcaWave writer. The control
      surface for quadratic loads does not provide interior panels.
    """

    NONE = "none"
    INTERIOR_PANELS = "interior_panels"
    CONTROL_SURFACE = "control_surface"


class QTFOptions(BaseModel):
    """Quadratic Transfer Function configuration (#501).

    Supersedes the flat ``qtf_calculation`` / ``qtf_min_frequency`` /
    ``qtf_max_frequency`` fields on :class:`SolverOptions` (which remain as
    deprecated aliases). Resolution goes through
    :meth:`SolverOptions.resolved_qtf` — the single source of truth.
    """

    enabled: bool = False
    # int literals match today's emitted YAML tokens (0 / 180), keeping the
    # byte-identity gate honest (plan r2, M1 fix).
    min_crossing_angle: int = 0
    max_crossing_angle: int = 180
    min_frequency: Optional[float] = Field(
        None, description="Minimum QTF frequency (rad/s)"
    )
    max_frequency: Optional[float] = Field(
        None, description="Maximum QTF frequency (rad/s)"
    )
    # Pass-through of OrcaWave's own QTFCalculationMethod vocabulary — see
    # OrcaWave User Manual, "QTF calculation method" (Direct / Indirect /
    # Both); no translation layer (plan r2, L1 fix).
    load_calculation_method: Literal["Direct", "Indirect", "Both"] = "Both"
    frequency_types: Literal["sum", "difference", "both"] = Field(
        "sum",
        description=(
            "Second-order frequencies of a full QTF run: 'sum' (springing), "
            "'difference' (slow drift) or 'both'. The default keeps the "
            "sum-frequency output of earlier versions."
        ),
    )
    include_mean_drift: bool = Field(
        False,
        description=(
            "Add the mean drift QTFs to a full QTF run whose frequency types "
            "or period range would leave them out"
        ),
    )


class SolverOptions(BaseModel):
    """Solver-specific options."""

    solve_type: Literal[
        "potential_only",
        "potential_and_source",
        "mean_drift",
        "diagonal_qtf",
        "full_qtf",
    ] = Field(
        default="potential_and_source",
        description=(
            "OrcaWave solve type. Options: "
            "'potential_only', 'potential_and_source', 'mean_drift', "
            "'diagonal_qtf', 'full_qtf'"
        ),
    )
    irregular_frequency_method: IrregularFrequencyMethod = Field(
        default=IrregularFrequencyMethod.INTERIOR_PANELS,
        description=(
            "Irregular frequency removal method: none | interior_panels | "
            "control_surface (#501)"
        ),
    )
    remove_irregular_frequencies: Optional[bool] = Field(
        default=None,
        # excluded from dumps: after validation this is a derived value;
        # serializing it alongside irregular_frequency_method would trip the
        # mutual-exclusion guard on reload.
        exclude=True,
        description=(
            "DEPRECATED legacy alias - use irregular_frequency_method. "
            "True -> interior_panels, False -> none. After validation this "
            "field is normalized to the effective boolean for legacy readers."
        ),
    )
    qtf: Optional[QTFOptions] = Field(
        default=None,
        description="QTF configuration (#501); supersedes flat qtf_* fields",
    )
    qtf_calculation: Optional[bool] = Field(
        default=None,
        # excluded from dumps for the same reason as
        # remove_irregular_frequencies above.
        exclude=True,
        description=(
            "DEPRECATED legacy alias - use qtf.enabled. After validation "
            "this field is normalized to the effective boolean for legacy "
            "readers."
        ),
    )
    load_rao_method: LoadRAOMethod = Field(
        default=LoadRAOMethod.BOTH,
        description="Load RAO calculation method",
    )
    precision: SolverPrecision = Field(
        default=SolverPrecision.DOUBLE,
        description="Numerical precision",
    )
    preferred_load_rao_method: Optional[str] = Field(
        None,
        description=(
            "Preferred Load RAO method when load_rao_method='both'. "
            "Options: 'haskind', 'diffraction'. Default: auto (Haskind)."
        ),
    )
    divide_non_planar_panels: bool = Field(
        default=True,
        description="Divide non-planar panels into triangles",
    )
    output_ah1: bool = False
    """Generate .AH1 ASCII hydrodynamic database file (OPTIONS AHD1).
    Alternative to binary .HYD — produces readable text output with
    added mass, damping, and force RAO data."""
    qtf_min_frequency: Optional[float] = Field(
        None,
        description="Minimum QTF frequency (rad/s)",
    )
    qtf_max_frequency: Optional[float] = Field(
        None,
        description="Maximum QTF frequency (rad/s)",
    )

    @model_validator(mode="after")
    def _migrate_irregular_frequency_fields(self) -> "SolverOptions":
        """Legacy bool -> enum migration with mutual exclusion (#501).

        Unset-both-fields keeps today's default (interior_panels) with no
        warning (plan r2, H1 fix). After migration the legacy field is
        normalized to the effective boolean so existing readers
        (AQWA backend, comparison tooling) keep working.
        """
        legacy_set = "remove_irregular_frequencies" in self.model_fields_set
        method_set = "irregular_frequency_method" in self.model_fields_set

        if legacy_set:
            if method_set:
                raise ValueError(
                    "Set either remove_irregular_frequencies (deprecated) or "
                    "irregular_frequency_method, not both."
                )
            warnings.warn(
                "remove_irregular_frequencies is deprecated; use "
                "irregular_frequency_method ('interior_panels' | 'none' | "
                "'control_surface').",
                DeprecationWarning,
                stacklevel=2,
            )
            self.irregular_frequency_method = (
                IrregularFrequencyMethod.INTERIOR_PANELS
                if self.remove_irregular_frequencies
                else IrregularFrequencyMethod.NONE
            )
        # Normalize the legacy field for downstream legacy readers, then
        # drop it from fields_set so revalidation of this instance (nested
        # model validation, model_copy) does not re-trip mutual exclusion.
        self.remove_irregular_frequencies = (
            self.irregular_frequency_method
            is not IrregularFrequencyMethod.NONE
        )
        self.__pydantic_fields_set__.discard("remove_irregular_frequencies")
        return self

    @model_validator(mode="after")
    def _migrate_qtf_fields(self) -> "SolverOptions":
        """Flat qtf_* -> nested QTFOptions migration with mutual exclusion."""
        flat_set = [
            name
            for name in ("qtf_calculation", "qtf_min_frequency", "qtf_max_frequency")
            if name in self.model_fields_set
        ]
        if self.qtf is not None and flat_set:
            raise ValueError(
                f"Set either the nested 'qtf' options or the deprecated flat "
                f"fields ({', '.join(flat_set)}), not both."
            )
        if flat_set:
            warnings.warn(
                f"Flat QTF fields ({', '.join(flat_set)}) are deprecated; "
                "use the nested 'qtf' options.",
                DeprecationWarning,
                stacklevel=2,
            )
        # Normalize the legacy flag for downstream legacy readers; drop it
        # from fields_set so revalidation does not re-trip mutual exclusion.
        if self.qtf_calculation is None:
            self.qtf_calculation = (
                self.qtf.enabled if self.qtf is not None else False
            )
        self.__pydantic_fields_set__.discard("qtf_calculation")
        return self

    @model_validator(mode="after")
    def _validate_qtf_solve_type(self) -> "SolverOptions":
        """Explicit nested QTF opt-in requires a QTF solve type (plan C1).

        Deliberately scoped to the NEW nested ``qtf`` model only: the legacy
        flat ``qtf_calculation: true`` with a non-QTF solve type is a
        long-standing supported combination (the L03 ship benchmark fixture
        uses it), so the strict gate binds only where users opted into the
        new schema.
        """
        if (
            self.qtf is not None
            and self.qtf.enabled
            and self.solve_type not in ("diagonal_qtf", "full_qtf")
        ):
            raise ValueError(
                f"QTFOptions.enabled=True requires solve_type 'diagonal_qtf' "
                f"or 'full_qtf'; got {self.solve_type!r}. Set a QTF solve "
                f"type or leave QTF disabled."
            )
        return self

    @model_serializer(mode="wrap")
    def _serialize_preserving_legacy_qtf(self, handler: Any) -> dict[str, Any]:
        """Keep legacy-flat QTF enablement in dumps (#623/#624).

        ``qtf_calculation`` is ``Field(exclude=True)`` (dumping it alongside a
        nested ``qtf`` would trip the mutual-exclusion guard on reload), but
        when ONLY the legacy flat path enabled QTF there is no nested ``qtf``
        to serialize — without re-adding the flag here, ``to_yaml`` would drop
        QTF enablement entirely and a reloaded spec would run with QTF off.
        The nested ``qtf`` model, when present, already round-trips on its own.
        """
        data = handler(self)
        if self.qtf is None and self.qtf_calculation:
            data["qtf_calculation"] = True
        return data

    def resolved_qtf(self) -> QTFOptions:
        """Single source of truth for QTF settings (#501).

        Returns the nested options when present, else a QTFOptions built
        from the deprecated flat fields (today's defaults when unset).
        """
        if self.qtf is not None:
            return self.qtf
        return QTFOptions(
            enabled=bool(self.qtf_calculation),
            min_frequency=self.qtf_min_frequency,
            max_frequency=self.qtf_max_frequency,
        )


def _reject_boolean_field_point_coordinate(value: Any) -> Any:
    """Reject booleans before float coercion can treat them as coordinates."""
    if isinstance(value, (bool, np.bool_)):
        raise ValueError("Field point coordinates must not be booleans")
    return value


_FieldPointCoordinate = Annotated[
    FiniteFloat, BeforeValidator(_reject_boolean_field_point_coordinate)
]


class FieldPointSpec(BaseModel):
    """Named group of field points for wave elevation/pressure output (#501).

    OrcaWave likely honors only the global
    ``OutputSpec.detect_field_points_inside_bodies`` switch; the per-group
    flag is informational and validated at schema level only.
    """

    name: str
    points: list[
        tuple[_FieldPointCoordinate, _FieldPointCoordinate, _FieldPointCoordinate]
    ] = Field(
        ...,
        min_length=1,
        description="Finite field point coordinates [(x, y, z), ...]; no booleans",
    )
    detect_inside_bodies: bool = True


class OutputSpec(BaseModel):
    """Output configuration."""

    formats: list[OutputFormat] = Field(
        default=[OutputFormat.CSV],
        description="Output file formats",
    )
    field_points: list[FieldPointSpec] = Field(
        default=[],
        description="Field point groups for wave elevation/pressure (#501)",
    )
    detect_field_points_inside_bodies: bool = Field(
        default=True,
        description=(
            "Skip field points that fall inside body meshes (emits "
            "DetectAndSkipFieldPointsInsideBodies; #501)"
        ),
    )
    components: list[OutputComponent] = Field(
        default=[
            OutputComponent.RAOS,
            OutputComponent.ADDED_MASS,
            OutputComponent.DAMPING,
        ],
        description="Result components to include",
    )
    directory: Optional[str] = Field(
        None,
        description="Output directory (defaults to ./results/)",
    )


class MetadataSpec(BaseModel):
    """Project metadata."""

    project: Optional[str] = Field(
        None,
        description="Project name or code",
    )
    author: Optional[str] = Field(
        None,
        description="Author or organization",
    )
    date: Optional[str] = Field(
        None,
        description="Analysis date (ISO 8601)",
    )
    description: Optional[str] = Field(
        None,
        description="Analysis description",
    )
    tags: list[str] = Field(
        default=[],
        description="Tags for categorization",
    )


class DampingLidSpec(BaseModel):
    """Resonance damping lid specification (for moonpool bodies)."""

    mesh_file: str = Field(
        ...,
        description="Path to damping lid mesh file (relative to spec.yml)",
    )
    mesh_format: str = Field(
        default="gdf",
        description="Mesh file format (gdf, dat, etc.)",
    )
    length_units: str = Field(
        default="m",
        description="Length units of the lid mesh file",
    )
    aqwa_gap_m: Optional[float] = Field(
        None, gt=0, allow_inf_nan=False,
        description="Characteristic gap in metres for AQWA VLID (Reference Manual 6.9)",
    )
    damping_factor: float = Field(
        ...,
        gt=0,
        description="Damping factor epsilon for the lid",
    )


class FreeSurfaceQuadratureSpec(BaseModel):
    """Free surface quadrature zone: annuli of Gauss nodes outside the panels.

    The zone runs from the panelled zone inner radius outwards, so the outer
    circle radius is ``inner_radius + number_of_annuli * radius_step``.
    Bounds are those of the OrcaWave data items.
    """

    number_of_annuli: int = Field(ge=1, le=1000, description="Concentric annuli")
    radius_step: float = Field(
        gt=0, allow_inf_nan=False, description="Width of each annulus (m)"
    )
    radial_nodes: int = Field(
        default=12, ge=1, le=100, description="Gauss nodes across each annulus"
    )
    azimuthal_nodes: int = Field(
        ge=1, le=1000,
        description=(
            "Nodes around each radius, per half plane or quadrant when the "
            "global mesh has one or two symmetry planes"
        ),
    )


class FreeSurfaceZoneSpec(BaseModel):
    """Free surface data for the potential load of a full QTF calculation.

    Three zones surround the body: panels out to ``inner_radius``, an optional
    quadrature zone out to the outer circle, and an asymptotic series beyond.
    ``qtf_free_surface.suggested_free_surface_zone`` computes starting values.
    """

    type: Literal["mesh", "auto", "none"] = Field(
        default="mesh",
        description=(
            "'mesh' for an explicit mesh file, 'auto' for panels generated by "
            "OrcaWave, 'none' to leave the surface forcing out of the run"
        ),
    )
    mesh_file: Optional[str] = Field(
        None,
        description="Path to free surface zone mesh file (.fdf)",
    )
    mesh_format: str = Field(
        default="fdf",
        description="Mesh format (typically 'fdf' for Wamit)",
    )
    length_units: str = Field(
        default="m",
        description="Length units of the zone mesh",
    )
    panel_size: Optional[float] = Field(
        None, gt=0, allow_inf_nan=False,
        description="Target panel size (m) when type='auto'; match the body mesh",
    )
    inner_radius: Optional[float] = Field(
        None,
        description="Radius of the circle that bounds the panelled zone (m)",
    )
    quadrature: Optional[FreeSurfaceQuadratureSpec] = Field(
        None,
        description="Quadrature zone outside the panels; None for no such zone",
    )
    outer_circle_segments: Optional[int] = Field(
        None, ge=1, le=1000,
        description="Line segments on the outer circle (same symmetry rule as nodes)",
    )
    expansion_order: Optional[int] = Field(
        None, ge=1, le=32,
        description="Terms of the asymptotic series beyond the outer circle",
    )

    @property
    def outer_radius(self) -> Optional[float]:
        """Radius of the outer circle (m), or None without an inner radius."""
        if self.inner_radius is None:
            return None
        if self.quadrature is None:
            return self.inner_radius
        return (
            self.inner_radius
            + self.quadrature.number_of_annuli * self.quadrature.radius_step
        )

    @model_validator(mode="after")
    def check_zone_is_complete(self) -> "FreeSurfaceZoneSpec":
        """Reject zone data that the backend could not write in full."""
        outer_data = [
            name
            for name in ("quadrature", "outer_circle_segments", "expansion_order")
            if getattr(self, name) is not None
        ]
        if self.type == "auto":
            if self.mesh_file:
                raise ValueError("free_surface_zone type='auto' takes no mesh_file")
            if self.panel_size is None or self.inner_radius is None:
                raise ValueError(
                    "free_surface_zone type='auto' requires panel_size and "
                    "inner_radius"
                )
        elif self.panel_size is not None:
            raise ValueError("panel_size applies only to type='auto'")
        if self.type == "none" and (
            self.mesh_file or self.inner_radius is not None or outer_data
        ):
            raise ValueError(
                "free_surface_zone type='none' leaves the surface forcing out; "
                "remove the mesh, radius, quadrature, outer circle and "
                "expansion data"
            )
        if self.type == "mesh" and not (self.mesh_file or "").strip():
            if not outer_data:
                raise ValueError("free_surface_zone type='mesh' requires mesh_file")
            raise ValueError(
                f"{', '.join(outer_data)} need a panelled zone: give mesh_file "
                "or use type='auto'"
            )
        if self.quadrature is not None and self.inner_radius is None:
            raise ValueError("quadrature requires inner_radius")
        return self


class ControlSurfaceSpec(BaseModel):
    """Control surface for irregular frequency removal."""

    type: Literal["auto", "mesh"] = Field(
        default="auto",
        description=(
            "'auto' for automatic generation, or 'mesh' for explicit "
            "mesh file. 'auto' with a mesh_file resolves to 'mesh'."
        ),
    )
    mesh_file: Optional[str] = Field(
        None,
        description=(
            "Path to control surface mesh file (when type='mesh')"
        ),
    )
    mesh_format: Optional[str] = Field(
        None,
        description=(
            "Control surface mesh format ('csf', 'gdf', 'aqwa_dat'). "
            "None = auto-detect from the mesh_file extension. Native "
            "OrcaWave pairs .gdf with 'Wamit gdf' and .csf with 'Wamit csf'. "
            "The writer accepts explicit 'aqwa_dat'; native acceptance of "
            "'Aqwa dat' control surfaces remains unverified."
        ),
    )
    panel_size: Optional[float] = Field(
        None,
        description="Panel size for auto-generated control surface",
    )
    separation: Optional[float] = Field(
        None,
        description="Separation distance from body surface",
    )
    include_free_surface: Optional[bool] = Field(
        None,
        description=(
            "Include the free surface in an automatically generated control "
            "surface (BodyControlSurfaceIncludeFreeSurface). type='auto' "
            "without mesh_file only. None emits Yes."
        ),
    )

    @model_validator(mode="after")
    def check_control_surface_defined(self) -> "ControlSurfaceSpec":
        """A control surface must be generatable: mesh file, or auto params.

        Without this, an auto control surface missing panel_size/separation
        (or type='mesh' without mesh_file) validated cleanly and was then
        silently dropped from the generated body section while
        QuadraticLoadControlSurface stayed enabled (#324).

        ``type='auto'`` with a ``mesh_file`` is resolved to ``'mesh'``, with a
        warning when ``'auto'`` was stated; ``include_free_surface`` on a mesh
        surface would be dropped, so it is refused (#4640).
        """
        if self.mesh_file is not None and not self.mesh_file.strip():
            raise ValueError("control_surface requires a non-blank mesh_file")
        if self.mesh_file is not None and self.type == "auto":
            if "type" in self.model_fields_set:
                warnings.warn(
                    "control_surface type='auto' with mesh_file is resolved "
                    "to type='mesh' (#4640)",
                    UserWarning,
                    stacklevel=2,
                )
            self.type = "mesh"
        if self.type == "mesh" and self.include_free_surface is not None:
            raise ValueError(
                "control_surface include_free_surface applies only to "
                "type='auto' without mesh_file"
            )
        if self.mesh_file is None:
            if self.type == "mesh":
                raise ValueError(
                    "control_surface type='mesh' requires mesh_file"
                )
            if self.panel_size is None or self.separation is None:
                raise ValueError(
                    "Auto-generated control surface requires panel_size and "
                    "separation (emitted as BodyControlSurfacePanelSize / "
                    "BodyControlSurfaceSeparationFromBody)"
                )
        return self


class MorisonElementSpec(BaseModel):
    """Morison element specification (for viscous drag on slender members)."""

    name: str
    position: list[float] = Field(description="Position [x, y, z]")
    attitude: list[float] = Field(
        default=[0, 0, 0],
        description="Attitude [rx, ry, rz] degrees",
    )
    length: float = Field(gt=0)
    diameter: float = Field(gt=0)
    cd: float = Field(default=1.0, description="Drag coefficient")
    cm: float = Field(default=2.0, description="Inertia coefficient")


class BodySpec(BaseModel):
    """Single body in the analysis (extends VesselSpec for multi-body)."""

    vessel: VesselSpec
    position: list[float] = Field(
        default=[0.0, 0.0, 0.0],
        description="Body position [x, y, z]",
    )
    attitude: list[float] = Field(
        default=[0.0, 0.0, 0.0],
        description="Body attitude [rx, ry, rz] degrees",
    )
    control_surface: Optional[ControlSurfaceSpec] = Field(
        None,
        description="Control surface spec",
    )
    morison_elements: list[MorisonElementSpec] = Field(
        default=[],
        description="Morison drag elements",
    )
    connection_parent: Optional[str] = Field(
        None,
        description=(
            "Parent body name for constraints, or None for free"
        ),
    )

    @model_validator(mode="after")
    def _warn_control_surface_override(self) -> "BodySpec":
        """Surface a body-over-vessel control surface conflict (#4640)."""
        if (
            self.control_surface is not None
            and self.vessel.control_surface is not None
            and self.control_surface != self.vessel.control_surface
        ):
            warnings.warn(
                f"Body {self.vessel.name!r}: body-level control_surface "
                "overrides the vessel-level control_surface (#609)",
                UserWarning,
                stacklevel=2,
            )
        return self

    def resolve_control_surface(self) -> Optional["ControlSurfaceSpec"]:
        """Resolve this body's control surface (#609).

        Precedence: a body-level ``BodySpec.control_surface`` overrides the
        vessel-level ``VesselSpec.control_surface``. This is the single
        resolution rule shared by backend generation, mesh packaging, and
        validation — multi-body specs with per-body control surfaces must
        never be silently ignored.
        """
        if self.control_surface is not None:
            return self.control_surface
        return self.vessel.control_surface


# ---------------------------------------------------------------------------
# Top-level spec
# ---------------------------------------------------------------------------


class DiffractionSpec(BaseModel):
    """Top-level canonical specification for diffraction analysis.

    This is the schema for spec.yml files. It captures all information
    needed to generate solver-specific inputs for AQWA, OrcaWave, or
    other BEM solvers.

    Example::

        spec = DiffractionSpec.from_yaml("analysis.yml")
        bodies = spec.get_bodies()
        freqs = spec.frequencies.to_frequencies_rad_s()
    """

    version: str = Field(
        default="1.0",
        description="Schema version",
    )
    analysis_type: AnalysisType = Field(
        default=AnalysisType.DIFFRACTION,
        description="Type of analysis",
    )

    # Single body (simple case)
    vessel: Optional[VesselSpec] = Field(
        None,
        description="Single vessel (for single-body analysis)",
    )
    # Multi-body
    bodies: Optional[list[BodySpec]] = Field(
        None,
        description="Multiple bodies (for multi-body analysis)",
    )

    environment: EnvironmentSpec
    frequencies: FrequencySpec
    wave_headings: WaveHeadingSpec
    solver_options: SolverOptions = Field(default_factory=SolverOptions)
    outputs: OutputSpec = Field(default_factory=OutputSpec)
    metadata: MetadataSpec = Field(default_factory=MetadataSpec)
    damping_lid: Optional[DampingLidSpec] = Field(
        None,
        description="Resonance damping lid for moonpool bodies",
    )
    free_surface_zone: Optional[FreeSurfaceZoneSpec] = Field(
        None,
        description="Free surface zone for QTF calculations",
    )

    @model_validator(mode="after")
    def check_vessel_or_bodies(self) -> DiffractionSpec:
        """Require a single vessel or a multi-body list, exclusively."""
        if self.vessel is None and self.bodies is None:
            raise ValueError(
                "Either 'vessel' (single body) or 'bodies' (multi-body) "
                "must be specified"
            )
        if self.vessel is not None and self.bodies is not None:
            raise ValueError(
                "Specify either 'vessel' or 'bodies', not both"
            )
        return self

    @model_validator(mode="after")
    def _validate_control_surface_method(self) -> "DiffractionSpec":
        """irregular_frequency_method=control_surface needs a CS mesh (#501)."""
        if (
            self.solver_options is not None
            and self.solver_options.irregular_frequency_method
            is IrregularFrequencyMethod.CONTROL_SURFACE
        ):
            missing = [
                body.vessel.name
                for body in self.get_bodies()
                if body.resolve_control_surface() is None
            ]
            if missing:
                raise ValueError(
                    "irregular_frequency_method='control_surface' requires a "
                    f"control surface on every body; missing on: {missing}"
                )
        return self

    def get_bodies(self) -> list[BodySpec]:
        """Get all bodies as a list, wrapping single vessel if needed."""
        if self.bodies is not None:
            return self.bodies
        return [BodySpec(vessel=self.vessel)]

    # Pydantic includes private attributes in model equality: loading the same
    # fields from YAML and model_validate need not produce equal whole models.
    _source_dir: Path | None = PrivateAttr(default=None)
    _source_path: Path | None = PrivateAttr(default=None)

    @classmethod
    def from_yaml(cls, path: str | Path) -> DiffractionSpec:
        """Load spec from a YAML file."""
        import yaml

        with open(path, encoding="utf-8") as f:
            data = yaml.safe_load(f)
        spec = cls.model_validate(data)
        spec._source_path = Path(path).resolve()
        spec._source_dir = spec._source_path.parent
        return spec

    def to_yaml(self, path: str | Path) -> Path:
        """Save spec to a YAML file."""
        import yaml

        path = Path(path)
        data = self.model_dump(mode="json", exclude_none=True)
        with open(path, "w", encoding="utf-8", newline="\n") as f:
            yaml.dump(data, f, default_flow_style=False, sort_keys=False)
        return path

    def to_json_schema(self) -> dict:
        """Export JSON Schema for external validation."""
        return self.model_json_schema()


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

__all__ = [
    # Enumerations
    "AnalysisType",
    "MeshFormatType",
    "SymmetryType",
    "FrequencyInputType",
    "FrequencyDistribution",
    "LoadRAOMethod",
    "SolverPrecision",
    "OutputFormat",
    "OutputComponent",
    # Sub-models
    "VesselGeometry",
    "VesselInertia",
    "VesselSpec",
    "EnvironmentSpec",
    "FrequencyRangeSpec",
    "FrequencySpec",
    "HeadingRangeSpec",
    "WaveHeadingSpec",
    "IrregularFrequencyMethod",
    "QTFOptions",
    "FieldPointSpec",
    "SolverOptions",
    "OutputSpec",
    "MetadataSpec",
    "ControlSurfaceSpec",
    "MorisonElementSpec",
    "BodySpec",
    # Top-level spec
    "DiffractionSpec",
]
