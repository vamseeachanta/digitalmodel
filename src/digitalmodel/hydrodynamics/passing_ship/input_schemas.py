# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Canonical input schema for passing ship analysis (WRK-131 Phase 2).

Solver-agnostic specification that fully defines a passing ship analysis:
moored vessel, passing ship dimensions and track, environment, analysis cases,
and output requests.

Follows the DiffractionSpec pattern from
``digitalmodel.hydrodynamics.diffraction.input_schemas``.

Example usage::

    from digitalmodel.hydrodynamics.passing_ship.input_schemas import PassingShipSpec

    spec = PassingShipSpec.from_yaml("spec.yml")
    moored = spec.moored_vessel
    passing = spec.passing_ship
"""

from __future__ import annotations

from pathlib import Path
from typing import Any, List, Optional, Union

from pydantic import BaseModel, ConfigDict, Field, StrictFloat, field_validator, model_validator


# ---------------------------------------------------------------------------
# Hull / vessel geometry
# ---------------------------------------------------------------------------


_SEAWATER_KG_M3 = 1025.0


class _DerivedDisplacement(BaseModel):
    """Displacement derived from the hull size unless the caller gives one.

    ``displacement_derived`` marks a computed value. Assigning
    ``displacement_tonnes`` clears the mark, so an assigned value is never
    replaced by a derived one.
    """

    def __setattr__(self, name: str, value: Any) -> None:
        super().__setattr__(name, value)
        if name == "displacement_tonnes":
            super().__setattr__("displacement_derived", False)

    def _derive_displacement(self, water_density: float, draft: float | None = None) -> None:
        """Set displacement = L·B·T·Cb·rho, in tonnes."""
        volume = self.loa * self.beam * (self.draft if draft is None else draft) * self.block_coefficient
        self.displacement_tonnes = volume * (water_density / 1000.0)
        self.displacement_derived = True

    @model_validator(mode="after")
    def derive_displacement(self):
        """Compute a missing displacement in seawater at 1025 kg/m³.

        ``PassingShipSpec`` replaces it with one at its own water density.
        """
        if self.displacement_tonnes is None:
            self._derive_displacement(_SEAWATER_KG_M3)
        return self


class HullSpec(_DerivedDisplacement):
    """Hull geometry for a vessel."""

    loa: float = Field(..., gt=0, description="Length overall (m)")
    beam: float = Field(..., gt=0, description="Breadth moulded (m)")
    draft: float = Field(..., gt=0, description="Draft (m)")
    block_coefficient: float = Field(
        ...,
        gt=0,
        le=1.0,
        description="Block coefficient Cb (-); no default (PS-12)",
    )
    displacement_tonnes: Optional[float] = Field(
        None,
        gt=0,
        description="Displacement (t); derived from hull geometry if not given",
    )
    midship_coefficient: Optional[StrictFloat] = Field(None, gt=0, le=1)
    displacement_derived: bool = Field(
        False,
        description="True when displacement_tonnes was computed, not supplied",
    )


# ---------------------------------------------------------------------------
# Mooring lines
# ---------------------------------------------------------------------------


class MooringLineSpec(BaseModel):
    """Single mooring line specification."""

    line_id: str = Field(..., description="Unique line identifier")
    line_type: str = Field(
        ...,
        description="Line type: 'chain' | 'wire' | 'synthetic'",
    )
    length: float = Field(..., gt=0, description="Unstretched line length (m)")
    pretension: float = Field(..., ge=0, description="Pretension (kN)")
    horizontal_pretension_n: Optional[StrictFloat] = Field(
        None, ge=0, allow_inf_nan=False, description="Horizontal component after catenary sizing (N)"
    )
    horizontal_stiffness_n_m: Optional[StrictFloat] = Field(
        None, gt=0, allow_inf_nan=False,
        description="Effective horizontal tangent stiffness (N/m); required for response",
    )
    fairlead_x: float = Field(
        ...,
        description="Fairlead x-position from vessel midship (m)",
    )
    fairlead_y: float = Field(
        ...,
        description=(
            "Fairlead y-position from centreline (m); positive = starboard"
        ),
    )
    anchor_x: float = Field(..., description="Anchor x-position (m)")
    anchor_y: float = Field(..., description="Anchor y-position (m)")

    @field_validator("line_type")
    @classmethod
    def validate_line_type(cls, v: str) -> str:
        allowed = {"chain", "wire", "synthetic"}
        if v.lower() not in allowed:
            raise ValueError(
                f"line_type must be one of {allowed}, got '{v}'"
            )
        return v.lower()


# ---------------------------------------------------------------------------
# Moored vessel
# ---------------------------------------------------------------------------


class FenderSpec(BaseModel):
    """Unloaded linear compression spring; normal points toward compression."""

    model_config = ConfigDict(strict=True, allow_inf_nan=False)

    fender_id: str
    x: float = Field(..., description="Contact x from midship (m)")
    y: float = Field(..., description="Contact y from centreline (m)")
    normal_x: float
    normal_y: float
    gap_m: float = Field(..., ge=0, description="Initial clearance (m)")
    stiffness_n_m: float = Field(..., gt=0)


class ResponseSettings(BaseModel):
    """User-supplied model validity bounds and numerical balance tolerances.

    No design acceptance criteria are inferred. Translation is the horizontal
    displacement norm; yaw is in radians. Bounds must suit the supplied
    tangent stiffness and the small-displacement assumption.
    """

    model_config = ConfigDict(strict=True, allow_inf_nan=False)

    max_translation_m: float = Field(..., gt=0)
    max_yaw_rad: float = Field(..., gt=0)
    force_tolerance_n: float = Field(..., gt=0)
    moment_tolerance_nm: float = Field(..., gt=0)


class WindLoadSpec(BaseModel):
    """User-supplied directional drag model, with no inferred coefficients.

    Reference areas are frontal and lateral. The simplified model projects
    the wind velocity onto body axes and applies componentwise quadratic
    drag. Coefficients must be qualified for that convention. Centre of
    pressure coordinates supply the yaw moment arm.
    """

    model_config = ConfigDict(strict=True, allow_inf_nan=False)

    air_density_kg_m3: float = Field(..., gt=0)
    frontal_area_m2: float = Field(..., gt=0)
    lateral_area_m2: float = Field(..., gt=0)
    surge_coefficient: float = Field(..., ge=0)
    sway_coefficient: float = Field(..., ge=0)
    centre_of_pressure_x_m: float
    centre_of_pressure_y_m: float


class MooredVesselSpec(BaseModel):
    """Complete specification of the moored vessel."""

    hull: HullSpec
    loading_condition: str = Field(
        "full_load",
        description="Loading condition: 'full_load' | 'ballast'",
    )
    draft: Optional[float] = Field(
        None,
        gt=0,
        description=(
            "Draft override (m); supersedes hull.draft when set"
        ),
    )
    mooring_lines: List[MooringLineSpec] = Field(
        default_factory=list,
        description="Mooring line definitions",
    )
    fenders: List[FenderSpec] = Field(default_factory=list)
    wind_load: Optional[WindLoadSpec] = None
    rao_source: Optional[str] = Field(
        None,
        description="Path to RAO file (relative to spec.yml)",
    )

    @field_validator("loading_condition")
    @classmethod
    def validate_loading_condition(cls, v: str) -> str:
        allowed = {"full_load", "ballast"}
        if v.lower() not in allowed:
            raise ValueError(
                f"loading_condition must be one of {allowed}, got '{v}'"
            )
        return v.lower()

    def effective_draft(self) -> float:
        """Return the operative draft (override or hull value)."""
        return self.draft if self.draft is not None else self.hull.draft


# ---------------------------------------------------------------------------
# Passing ship
# ---------------------------------------------------------------------------


class PassingShipDimensions(_DerivedDisplacement):
    """Dimensions of the passing vessel."""

    loa: float = Field(..., gt=0, description="Length overall (m)")
    beam: float = Field(..., gt=0, description="Breadth moulded (m)")
    draft: float = Field(..., gt=0, description="Draft (m)")
    displacement_tonnes: Optional[float] = Field(
        None,
        gt=0,
        description="Displacement (t); derived if not given",
    )
    midship_coefficient: Optional[StrictFloat] = Field(None, gt=0, le=1)
    displacement_derived: bool = Field(
        False,
        description="True when displacement_tonnes was computed, not supplied",
    )
    block_coefficient: float = Field(
        ...,
        gt=0,
        le=1.0,
        description="Block coefficient Cb (-); no default (PS-12)",
    )


class PassingTrack(BaseModel):
    """Track of the passing vessel relative to the moored vessel."""

    speed_knots: float = Field(
        ...,
        description="Passing ship speed (knots)",
    )
    separation_m: float = Field(
        ...,
        description="Lateral distance centreline-to-centreline (m)",
    )
    angle_deg: float = Field(
        0.0,
        description=(
            "Heading angle relative to moored vessel (deg); "
            "0 = parallel, 90 = perpendicular"
        ),
    )
    closest_approach_offset_m: float = Field(
        0.0,
        description=(
            "Longitudinal offset at closest point of approach (m)"
        ),
    )

    @field_validator("speed_knots")
    @classmethod
    def validate_speed(cls, v: float) -> float:
        if v <= 0:
            raise ValueError(
                f"speed_knots must be positive, got {v}"
            )
        return v

    @field_validator("separation_m")
    @classmethod
    def validate_separation(cls, v: float) -> float:
        if v <= 0:
            raise ValueError(
                f"separation_m must be positive, got {v}"
            )
        return v

    @property
    def speed_ms(self) -> float:
        """Passing speed in m/s."""
        return self.speed_knots * 0.514444


class PassingShipScenario(BaseModel):
    """Full specification of the passing vessel and its track."""

    vessel_type: str = Field(
        "tanker",
        description="Vessel type: tanker | container | bulk | lng",
    )
    dimensions: PassingShipDimensions
    track: PassingTrack

    @field_validator("vessel_type")
    @classmethod
    def validate_vessel_type(cls, v: str) -> str:
        allowed = {"tanker", "container", "bulk", "lng"}
        if v.lower() not in allowed:
            raise ValueError(
                f"vessel_type must be one of {allowed}, got '{v}'"
            )
        return v.lower()


# ---------------------------------------------------------------------------
# Environment
# ---------------------------------------------------------------------------


class EnvironmentSpec(BaseModel):
    """Environmental conditions for the passing ship analysis."""

    water_depth: Union[float, str] = Field(
        "infinite",
        description="Water depth (m) or 'infinite'",
    )
    water_density: float = Field(
        1025.0,
        gt=0,
        description="Water density (kg/m³)",
    )
    wind_speed: Optional[float] = Field(
        None,
        ge=0,
        description="Wind speed (m/s)",
    )
    wind_direction_deg: Optional[float] = Field(
        None,
        description=(
            "Wind from direction (deg, body-relative): 0 from bow, "
            "90 from starboard, 180 from stern, 270 from port; clockwise from bow"
        ),
    )
    current_speed: Optional[float] = Field(
        None,
        ge=0,
        description="Surface current speed (m/s)",
    )
    current_direction_deg: Optional[float] = Field(
        None,
        description="Current direction (deg, meteorological convention)",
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

    @field_validator("water_depth", mode="before")
    @classmethod
    def validate_water_depth(cls, v: Any) -> Union[float, str]:
        if isinstance(v, str):
            if v.lower() in ("infinite", "inf", "deep"):
                return "infinite"
            raise ValueError(
                f"Invalid water_depth string: '{v}'. "
                "Use 'infinite' for deep water."
            )
        if isinstance(v, (int, float)):
            if v <= 0:
                raise ValueError(
                    "water_depth must be positive or 'infinite'"
                )
            return float(v)
        raise ValueError(
            f"water_depth must be a number or 'infinite', got {type(v)}"
        )

    @property
    def is_infinite_depth(self) -> bool:
        """True when water depth is specified as infinite."""
        return self.water_depth == "infinite"


# ---------------------------------------------------------------------------
# Analysis cases
# ---------------------------------------------------------------------------


class AnalysisCase(BaseModel):
    """A single analysis case within the parametric matrix."""

    name: str = Field(..., description="Unique case identifier")
    include_wind: bool = Field(
        False,
        description="Include wind loads in this case",
    )
    include_passing_ship: bool = Field(
        True,
        description="Include passing ship forces in this case",
    )
    passing_speed_knots: Optional[float] = Field(
        None,
        gt=0,
        description=(
            "Override passing speed (knots); uses scenario speed if not set"
        ),
    )
    separation_m: Optional[float] = Field(
        None,
        gt=0,
        description=(
            "Override lateral separation (m); uses scenario separation if not set"
        ),
    )


# ---------------------------------------------------------------------------
# Output requests
# ---------------------------------------------------------------------------


class OutputSpec(BaseModel):
    """Requested output quantities."""

    line_tensions: bool = Field(True, description="Compute mooring line tensions")
    vessel_motions: bool = Field(True, description="Compute vessel motions")
    fender_loads: bool = Field(False, description="Compute fender loads")
    force_time_histories: bool = Field(
        True,
        description="Generate force time history series",
    )


# ---------------------------------------------------------------------------
# Top-level spec
# ---------------------------------------------------------------------------


class PassingShipSpec(BaseModel):
    """Full passing ship analysis specification.

    This is the schema for ``spec.yml`` files that define a complete passing
    ship analysis, including moored vessel properties, passing ship scenario,
    environmental conditions, analysis cases, and output requests.

    Example::

        spec = PassingShipSpec.from_yaml("spec.yml")
        depth = spec.environment.water_depth
        speed = spec.passing_ship.track.speed_knots
    """

    name: str = Field(..., description="Analysis name / identifier")
    description: str = Field("", description="Free-text analysis description")
    moored_vessel: MooredVesselSpec
    passing_ship: PassingShipScenario
    environment: EnvironmentSpec
    analysis_cases: List[AnalysisCase] = Field(
        default_factory=list,
        description="Parametric analysis cases",
    )
    outputs: OutputSpec = Field(
        default_factory=OutputSpec,
        description="Output request specification",
    )
    response_settings: Optional[ResponseSettings] = None

    @model_validator(mode="after")
    def derive_displacements_at_site_density(self) -> PassingShipSpec:
        """Compute each derived displacement with the declared water density.

        The hull is copied first, because a caller may use it in other specs.
        """
        density = self.environment.water_density
        if self.moored_vessel.hull.displacement_derived:
            hull = self.moored_vessel.hull.model_copy()
            hull._derive_displacement(density, self.moored_vessel.effective_draft())
            self.moored_vessel = self.moored_vessel.model_copy(update={"hull": hull})
        if self.passing_ship.dimensions.displacement_derived:
            size = self.passing_ship.dimensions.model_copy()
            size._derive_displacement(density)
            self.passing_ship = self.passing_ship.model_copy(update={"dimensions": size})
        return self

    @classmethod
    def from_yaml(cls, path: Union[str, Path]) -> PassingShipSpec:
        """Load spec from a YAML file.

        Args:
            path: Path to the YAML specification file.

        Returns:
            Validated PassingShipSpec instance.
        """
        import yaml

        with open(path, encoding="utf-8") as fh:
            data = yaml.safe_load(fh)
        return cls.model_validate(data)

    def to_yaml(self, path: Union[str, Path]) -> Path:
        """Save spec to a YAML file.

        Args:
            path: Destination path for the YAML file.

        Returns:
            Path object pointing to the written file.
        """
        import yaml

        path = Path(path)
        data = self.model_dump(mode="json", exclude_none=True)
        with open(path, "w", encoding="utf-8", newline="\n") as fh:
            yaml.dump(data, fh, default_flow_style=False, sort_keys=False)
        return path

    @classmethod
    def from_dict(cls, data: dict) -> PassingShipSpec:
        """Construct from a plain dictionary.

        Args:
            data: Dictionary matching the PassingShipSpec schema.

        Returns:
            Validated PassingShipSpec instance.
        """
        return cls.model_validate(data)

    def to_dict(self) -> dict:
        """Serialise to a plain dictionary.

        Returns:
            Dictionary representation (Pydantic v2 model_dump).
        """
        return self.model_dump()


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------


__all__ = [
    "HullSpec",
    "MooringLineSpec",
    "FenderSpec",
    "ResponseSettings",
    "WindLoadSpec",
    "MooredVesselSpec",
    "PassingShipDimensions",
    "PassingTrack",
    "PassingShipScenario",
    "EnvironmentSpec",
    "AnalysisCase",
    "OutputSpec",
    "PassingShipSpec",
]
