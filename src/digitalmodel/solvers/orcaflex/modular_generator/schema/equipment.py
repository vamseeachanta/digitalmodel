"""Equipment models for installation operations."""

from __future__ import annotations

import math
from typing import Literal

from pydantic import BaseModel, Field, field_validator, model_validator

from digitalmodel.common import validate

from ._enums import RollerType


class TugProperties(BaseModel):
    """
    Properties for tug buoys used in installation operations.

    Attributes:
        mass: Tug mass (te).
        volume: Tug displaced volume (m3).
        height: Optional tug height for drawing (m).
        moments_of_inertia: Optional moments of inertia [Ixx, Iyy, Izz] (te.m2).
    """

    mass: float = Field(..., ge=0, description="Tug mass (te)")
    volume: float = Field(..., ge=0, description="Displaced volume (m3)")
    height: float = Field(default=6, gt=0, description="Tug height for drawing (m)")
    moments_of_inertia: list[float] | None = Field(
        default=None, description="Moments of inertia [Ixx, Iyy, Izz] (te.m2)"
    )


class Tugs(BaseModel):
    """
    Tug configuration for floating installation operations.

    Attributes:
        count: Number of tugs.
        spacing: Distance between adjacent tugs (m).
        first_position: [x, y, z] position of first tug (m).
        properties: Tug physical properties.
    """

    count: int = Field(..., ge=1, le=20, description="Number of tugs")
    spacing: float = Field(..., gt=0, description="Spacing between tugs (m)")
    first_position: list[float] = Field(
        ..., min_length=3, max_length=3, description="First tug position [x, y, z] (m)"
    )
    properties: TugProperties = Field(..., description="Tug physical properties")

    @field_validator("first_position")
    @classmethod
    def validate_position(cls, v: list[float]) -> list[float]:
        """Validate position has exactly 3 components."""
        if len(v) != 3:
            raise ValueError(f"Position must have exactly 3 components, got {len(v)}")
        return v


class Rollers(BaseModel):
    """
    Roller system configuration for pipeline support.

    Attributes:
        position: [x, y, z] position of roller system (m).
        supports: Number of support points on the roller.
        support_type: Optional support type name.
    """

    position: list[float] = Field(
        ..., min_length=3, max_length=3, description="Roller position [x, y, z] (m)"
    )
    supports: int = Field(default=4, ge=1, le=20, description="Number of supports")
    support_type: str = Field(default="Support type2", description="Support type name")

    @field_validator("position")
    @classmethod
    def validate_position(cls, v: list[float]) -> list[float]:
        """Validate position has exactly 3 components."""
        if len(v) != 3:
            raise ValueError(f"Position must have exactly 3 components, got {len(v)}")
        return v


class RollerStation(BaseModel):
    """Single roller station along the installation route."""

    position: list[float] = Field(
        ..., min_length=3, max_length=3, description="[x, y, z] position (m)"
    )
    support_count: int = Field(
        default=4, ge=1, le=20, description="Supports per station"
    )
    support_type: str = Field(
        default="Support type2", description="Support type name"
    )
    v_angle: float | None = Field(
        default=None, ge=30, le=180,
        description="V-angle (deg), required for v_roller only"
    )
    diameter: float = Field(
        default=0.5, gt=0.05, le=5.0, description="Roller drum diameter (m)"
    )
    friction_coefficient: float = Field(
        default=0.1, ge=0, le=1, description="Roller friction coefficient"
    )
    height_offset: float = Field(
        default=0.0, description="Vertical offset from reference (m)"
    )

    @field_validator("position")
    @classmethod
    def validate_position(cls, v: list[float]) -> list[float]:
        if len(v) != 3:
            raise ValueError(f"Position must have exactly 3 components, got {len(v)}")
        return v


class RollerArrangement(BaseModel):
    """Parametric roller arrangement for pipeline support.

    Note: uniform() factory spaces stations along the X-axis only.
    This is valid for straight-line installation routes. For curved
    routes, define station positions explicitly.
    """

    type: RollerType = RollerType.V_ROLLER
    stations: list[RollerStation] = Field(
        ..., min_length=1, description="Ordered roller stations"
    )
    spacing_pattern: str | None = Field(
        default=None, description="'uniform:<spacing_m>' or None for custom"
    )

    @model_validator(mode="after")
    def validate_v_angle_for_type(self) -> "RollerArrangement":
        """Enforce v_angle is set for V_ROLLER type, default to 120 if missing."""
        if self.type == RollerType.V_ROLLER:
            for station in self.stations:
                if station.v_angle is None:
                    station.v_angle = 120.0
        return self

    @classmethod
    def uniform(
        cls,
        type: RollerType,
        count: int,
        first_position: list[float],
        spacing: float,
        **station_kwargs,
    ) -> "RollerArrangement":
        """Create evenly-spaced stations along the X-axis (straight routes only)."""
        stations = []
        for i in range(count):
            pos = [
                first_position[0] + i * spacing,
                first_position[1],
                first_position[2],
            ]
            stations.append(RollerStation(position=pos, **station_kwargs))
        return cls(
            type=type, stations=stations, spacing_pattern=f"uniform:{spacing}"
        )


class BuoyancyModuleProperties(BaseModel):
    """
    Properties for inline buoyancy modules.

    Attributes:
        mass: Module mass (te).
        volume: Module displaced volume (m3).
        height: Optional module height (m).
    """

    mass: float = Field(default=0.05, ge=0, description="Module mass (te)")
    volume: float = Field(..., gt=0, description="Displaced volume (m3)")
    height: float = Field(default=2, gt=0, description="Module height (m)")


class BuoyancyModules(BaseModel):
    """
    Buoyancy module configuration for pipeline flotation.

    Attributes:
        spacing: Distance between buoyancy modules (m).
        properties: Module physical properties.
        start_arc_length: Optional start position for BM zone (m from End A).
        end_arc_length: Optional end position for BM zone (m from End A).
    """

    spacing: float = Field(..., gt=0, description="Module spacing (m)")
    properties: BuoyancyModuleProperties = Field(..., description="Module properties")
    start_arc_length: float | None = Field(
        default=None, ge=0, description="Start of BM zone (m from End A)"
    )
    end_arc_length: float | None = Field(
        default=None, ge=0, description="End of BM zone (m from End A)"
    )

    @model_validator(mode="after")
    def validate_arc_length_range(self) -> "BuoyancyModules":
        """Validate start is before end when both are specified."""
        if (
            self.start_arc_length is not None
            and self.end_arc_length is not None
            and self.start_arc_length >= self.end_arc_length
        ):
            raise ValueError(
                f"start_arc_length ({self.start_arc_length}) must be less than "
                f"end_arc_length ({self.end_arc_length})"
            )
        return self


class Ramp(BaseModel):
    """
    Ramp or fixed shape definition for seabed features.

    Attributes:
        name: Shape name for OrcaFlex.
        type: Shape type (block, curved_plate, cylinder).
        origin: [x, y, z] origin position (m). Optional for some types.
        size: [length, width, height] dimensions (m). Optional.
        rotation: [rx, ry, rz] rotation angles (deg). Optional.
    """

    name: str = Field(..., min_length=1, description="Shape name")
    type: str = Field(..., description="Shape type (block, curved_plate, etc.)")
    origin: list[float] | None = Field(
        default=None,
        min_length=3,
        max_length=3,
        description="Origin position [x, y, z] (m)",
    )
    size: list[float] | None = Field(
        default=None,
        alias="Size",
        min_length=3,
        max_length=3,
        description="Dimensions [L, W, H] (m)",
    )
    rotation: list[float] | None = Field(
        default=None,
        alias="Rotation",
        min_length=3,
        max_length=3,
        description="Rotation [rx, ry, rz] (deg)",
    )

    class Config:
        """Pydantic config to allow field aliasing."""
        populate_by_name = True

    @field_validator("origin", "size", "rotation", mode="before")
    @classmethod
    def validate_vector3(cls, v: list[float] | None) -> list[float] | None:
        """Validate 3-component vectors."""
        if v is not None and len(v) != 3:
            raise ValueError(f"Must have exactly 3 components, got {len(v)}")
        return v


# Vessel and stinger inputs that no builder writes. They are refused when
# given rather than ignored (#4954); the message names each one.
_UNWRITTEN = "is not written to the model by any builder; remove it (#4954)"


class VesselProperties(BaseModel):
    """Physical properties of the installation vessel.

    ``cog`` is written as the draught ``CentreOfMass`` (vessel axes), and the
    gyration radii give the inertia about it. ``depth``, ``gmt`` and
    ``rao_reference`` have no data item in the generated vessel type: the
    vessel carries no hydrostatic stiffness or RAO data, so a given value is
    refused instead of being ignored (#4954).
    """

    loa: float = Field(..., gt=0, description="Length overall (m)")
    beam: float = Field(..., gt=0, description="Beam width (m)")
    depth: float | None = Field(default=None, gt=0, description="Vessel depth (m); refused when given")
    draft: float = Field(..., gt=0, description="Operational draft (m)")
    displacement: float | None = Field(default=None, ge=0, description="Displacement (te)")
    gmt: float | None = Field(
        default=None, description="Transverse metacentric height (m); refused when given"
    )
    cog: list[float] = Field(
        ..., min_length=3, max_length=3,
        description="Centre of gravity [x, y, z] in vessel axes (m), written as CentreOfMass",
    )
    gyration_radii: list[float] = Field(
        ..., min_length=3, max_length=3, description="Radii of gyration [Rxx, Ryy, Rzz] (m)"
    )
    rao_reference: str | None = Field(
        default=None, description="RAO data file reference; refused when given"
    )

    @model_validator(mode="after")
    def _refuse_unwritten(self) -> "VesselProperties":
        given = [name for name in ("depth", "gmt", "rao_reference")
                 if getattr(self, name) is not None]
        if given:
            raise ValueError(f"vessel properties {', '.join(given)}: each {_UNWRITTEN}")
        return self

    @field_validator("cog", "gyration_radii")
    @classmethod
    def validate_vector3(cls, v: list[float]) -> list[float]:
        if len(v) != 3:
            raise ValueError(f"Must have exactly 3 components, got {len(v)}")
        return v


class VesselMooring(BaseModel):
    """Vessel mooring system configuration."""

    drums: int = Field(default=8, ge=1, le=16, description="Number of mooring drums/lines")
    winch_capacity: float = Field(default=735.75, gt=0, description="Winch capacity (kN)")
    pattern: str | None = Field(default=None, description="Mooring pattern description")


class Vessel(BaseModel):
    """Installation vessel definition for S-lay operations."""

    name: str = Field(..., min_length=1, description="Vessel name")
    properties: VesselProperties = Field(..., description="Vessel physical properties")
    mooring: VesselMooring | None = Field(
        default=None, description="Mooring configuration; refused when given"
    )
    position: list[float] = Field(
        default=[0, 0, 0], min_length=3, max_length=3, description="Initial position [x, y, z] (m)"
    )
    orientation: list[float] = Field(
        default=[0, 0, 0], min_length=3, max_length=3, description="Initial orientation [rx, ry, rz] (deg); rz is the heading, rx and ry must be 0"
    )

    @field_validator("position", "orientation")
    @classmethod
    def validate_vector3(cls, v: list[float]) -> list[float]:
        if len(v) != 3:
            raise ValueError(f"Must have exactly 3 components, got {len(v)}")
        # NaN passes every comparison guard downstream; reject it here first.
        if not all(math.isfinite(component) for component in v):
            raise ValueError(f"{v}: every component must be finite")
        return v

    @field_validator("mooring")
    @classmethod
    def _refuse_mooring(cls, v: VesselMooring | None) -> VesselMooring | None:
        if v is not None:
            raise ValueError(f"vessel mooring {_UNWRITTEN}; model mooring lines under 'mooring'")
        return v

    @field_validator("orientation")
    @classmethod
    def validate_heading_only(cls, v: list[float]) -> list[float]:
        """The builder emits only the heading; refuse roll and pitch (#3986)."""
        if v[0] or v[1]:
            raise ValueError(
                f"orientation {v}: roll and pitch are not emitted by the S-lay "
                "vessel builder (only the heading, orientation[2]); set them to 0"
            )
        return v


class StingerSection(BaseModel):
    """Individual stinger section definition.

    The builders bend every section with the one ``Stinger.radius``; a
    ``bend_radius`` is accepted only when it equals that radius (#4954).
    """

    length: float = Field(..., gt=0, description="Section length (m)")
    bend_radius: float | None = Field(
        default=None, gt=0, description="Bend radius (m); must equal Stinger.radius"
    )


class StingerRoller(BaseModel):
    """Roller position on stinger for pipeline support."""

    arc_length: float = Field(..., ge=0, strict=True, allow_inf_nan=False,
                              description="Arc length from stinger origin (m)")
    support_type: str = Field(default="Support type2", description="Support type name")
    z_offset: float = Field(default=0, strict=True, allow_inf_nan=False,
                            description="Vertical offset from stinger path (m)")
    heading_deg: float = Field(default=0, strict=True, allow_inf_nan=False, ge=0, lt=360,
                               description="Support heading in vessel axes (deg)")
    pitch_deg: float = Field(default=0, strict=True, allow_inf_nan=False, ge=0, le=90,
                             description="Downward angle along the original support path (deg)")


class Stinger(BaseModel):
    """Stinger configuration for S-lay vessel."""

    radius: float = Field(..., gt=0, strict=True, allow_inf_nan=False, description="Stinger radius (m)")
    firing_line_length: float = Field(default=0, ge=0, allow_inf_nan=False, description="Level firing line ahead of stinger (m)")
    firing_line_spacing: float = Field(default=5, gt=0, allow_inf_nan=False, description="Firing-line support spacing (m)")
    sections: list[StingerSection] = Field(
        default_factory=list, description="Stinger sections"
    )
    rollers: list[StingerRoller] = Field(
        default_factory=list, description="Roller positions on stinger"
    )
    origin_position: list[float] = Field(
        default=[0, 0, 0], min_length=3, max_length=3, description="Stinger origin on vessel [x, y, z] (m)"
    )
    origin_orientation: list[float] = Field(
        default=[180, 0, 0], min_length=3, max_length=3, description="Stinger orientation [rx, ry, rz] (deg)"
    )

    @field_validator("origin_position", "origin_orientation")
    @classmethod
    def validate_vector3(cls, v: list[float]) -> list[float]:
        if len(v) != 3:
            raise ValueError(f"Must have exactly 3 components, got {len(v)}")
        return v

    @field_validator("origin_orientation")
    @classmethod
    def _refuse_unwritten_orientation(cls, v: list[float]) -> list[float]:
        """No builder reads the orientation; only the default is accepted (#4954)."""
        if list(v) != [180, 0, 0]:
            raise ValueError(
                f"stinger origin_orientation {v} {_UNWRITTEN}; the generated stinger "
                "geometry does not depend on it, so only the default [180, 0, 0] is accepted"
            )
        return v

    @model_validator(mode="after")
    def _sections_bend_with_the_stinger_radius(self) -> "Stinger":
        """Every section is bent with ``radius``; a different bend_radius is refused."""
        for index, section in enumerate(self.sections):
            if section.bend_radius is not None and section.bend_radius != self.radius:
                raise ValueError(
                    f"stinger section {index} bend_radius {section.bend_radius} m differs "
                    f"from the stinger radius {self.radius} m; the builders bend every "
                    "section with the stinger radius (#4954)"
                )
        return self


class Tensioner(BaseModel):
    """Tensioner configuration for S-lay pipeline installation.

    ``capacity_kn`` is checked against ``tension_value`` when a model is
    generated (#4954): a tension above the capacity is a failure, which blocks
    publication like any other validation error, and a missing capacity is
    reported as not evaluated. See :meth:`capacity_check`.
    """

    name: str = Field(default="Tensioner", description="Tensioner name")
    capacity_kn: float | None = Field(
        default=None, gt=0, description="Maximum capacity (kN); None: check not evaluated"
    )
    stiffness: float | None = Field(default=None, ge=0, description="Tensioner stiffness (kN/m)")
    damping: float | None = Field(default=None, ge=0, description="Tensioner damping (kN.s/m)")
    position_on_vessel: list[float] | None = Field(
        default=None, min_length=3, max_length=3, description="Position on vessel [x, y, z] (m)"
    )
    tension_value: float = Field(..., gt=0, description="Applied tension (kN)")

    def capacity_check(self) -> dict[str, float | str | None]:
        """Applied tension against tensioner capacity.

        Criterion: tension_value <= capacity_kn. Returns the status ``PASS``,
        ``FAIL`` (tension above capacity) or ``NOT_EVALUATED`` (no capacity),
        with the tension, the capacity and their ratio.
        """
        if self.capacity_kn is None:
            return {"status": "NOT_EVALUATED", "tension_kn": self.tension_value,
                    "capacity_kn": None, "utilisation": None}
        utilisation = self.tension_value / self.capacity_kn
        return {"status": "FAIL" if self.tension_value > self.capacity_kn else "PASS",
                "tension_kn": self.tension_value, "capacity_kn": self.capacity_kn,
                "utilisation": utilisation}


class JLay(BaseModel):
    """J-lay tower for steep pipelay from the vessel (#3978).

    The pipe hangs from the tower top, pinned at ``tower_top`` (vessel axes),
    and is laid aft of the vessel (towards vessel -x). The generator seeds
    End B on the seabed at the inextensible-catenary span for the hang-off
    angle; the pipe is taken empty with its coatings.

    Attributes:
        tower_top: Pipe hang-off point at the tower top [x, y, z] (vessel
            axes, m).
        tower_angle: Tower inclination from vertical (deg), leaning aft.
    """

    tower_top: list[float] = Field(..., description="Hang-off point [x, y, z] (m)")
    tower_angle: float = Field(..., gt=0, lt=45, description="Angle from vertical (deg)")

    @field_validator("tower_top")
    @classmethod
    def validate_vector3(cls, v: list[float]) -> list[float]:
        if len(v) != 3:
            raise ValueError(f"Must have exactly 3 components, got {len(v)}")
        if not all(math.isfinite(component) for component in v):
            raise ValueError("Tower top components must be finite")
        return v


_SUPPORT_GEOMETRY_FIELDS = {
    "Flat": ("flat_length",),
    "U shaped": ("horizontal_length", "vertical_length"),
    "V shaped": ("length", "angle"),
}


class SupportTypeGeometry(BaseModel):
    """Geometry of one OrcaFlex support type (#7300).

    ``Flat`` takes ``flat_length``; ``U shaped`` takes ``horizontal_length`` and
    ``vertical_length``; ``V shaped`` takes ``length`` and ``angle``. The
    builder writes these as OrcaFlex ``FlatSupportLength``,
    ``USupportHorizontalLength``/``USupportVerticalLength`` and
    ``VSupportLength``/``VSupportAngle``. ``normal_stiffness`` (positive) and
    ``shear_stiffness`` (zero or more) are optional and written unconverted as
    ``NormalStiffness`` and ``ShearStiffness`` in the model's units system;
    when unset (None) the generator writes its defaults, 10e3 and 100. Each must
    be a finite real scalar: booleans, masked values, text, complex numbers,
    NaN, infinity, dates and time spans are refused.
    """

    name: str = Field(..., min_length=1, description="Support type name")
    geometry: Literal["Flat", "U shaped", "V shaped"] = Field(
        ..., description="OrcaFlex support geometry")
    diameter: float = Field(..., gt=0, allow_inf_nan=False, description="Support diameter (m)")
    flat_length: float | None = Field(
        default=None, gt=0, allow_inf_nan=False, description="Flat support length (m)")
    horizontal_length: float | None = Field(
        default=None, gt=0, allow_inf_nan=False, description="U support horizontal length (m)")
    vertical_length: float | None = Field(
        default=None, gt=0, allow_inf_nan=False, description="U support vertical length (m)")
    length: float | None = Field(
        default=None, gt=0, allow_inf_nan=False, description="V support length (m)")
    angle: float | None = Field(
        default=None, gt=0, lt=180, allow_inf_nan=False, description="V support angle (deg)")
    normal_stiffness: float | None = Field(
        default=None, description="NormalStiffness, model units system (default 10e3)")
    shear_stiffness: float | None = Field(
        default=None, description="ShearStiffness, model units system (default 100)")

    @field_validator("normal_stiffness", "shear_stiffness", mode="before")
    @classmethod
    def _stiffness_domain(cls, value, info):
        if value is None:
            return None
        check = validate.positive if info.field_name == "normal_stiffness" else (
            validate.non_negative)
        try:
            return check(f"support type {info.field_name}", value)
        except TypeError as exc:  # pydantic reports ValueError only
            raise ValueError(str(exc)) from exc

    @model_validator(mode="after")
    def _fields_match_the_geometry(self) -> "SupportTypeGeometry":
        needed = _SUPPORT_GEOMETRY_FIELDS[self.geometry]
        missing = [f for f in needed if getattr(self, f) is None]
        if missing:
            raise ValueError(f"{self.geometry} support {self.name!r} needs "
                             f"{', '.join(missing)}")
        extra = [f for fields in _SUPPORT_GEOMETRY_FIELDS.values() for f in fields
                 if f not in needed and getattr(self, f) is not None]
        if extra:
            raise ValueError(f"{self.geometry} support {self.name!r} does not take "
                             f"{', '.join(extra)}")
        return self


class Equipment(BaseModel):
    """Complete equipment specification for installation operations."""

    tugs: Tugs | None = Field(default=None, description="Tug configuration")
    rollers: Rollers | None = Field(default=None, description="Roller configuration")
    roller_arrangement: RollerArrangement | None = Field(
        default=None, description="Parametric roller arrangement (preferred over rollers)"
    )
    buoyancy_modules: BuoyancyModules | None = Field(
        default=None, description="Buoyancy module configuration"
    )
    ramps: list[Ramp] = Field(
        default_factory=list, description="Ramp/shape definitions"
    )
    vessel: Vessel | None = Field(default=None, description="Installation vessel")
    stinger: Stinger | None = Field(default=None, description="Stinger configuration")
    slay_end_b_x: float | None = Field(
        default=None, allow_inf_nan=False, description="Declared S-lay anchor x in vessel coordinates (m)"
    )
    tensioner: Tensioner | None = Field(default=None, description="Tensioner configuration")
    jlay: JLay | None = Field(default=None, description="J-lay tower (#3978)")
    support_types: list[SupportTypeGeometry] = Field(
        default_factory=list,
        description="Support type geometry by name; referenced types not listed get "
                    "the generator's flat default (#7300)",
    )

    @field_validator("support_types")
    @classmethod
    def _support_type_names_unique(
        cls, v: list[SupportTypeGeometry]
    ) -> list[SupportTypeGeometry]:
        names = [s.name for s in v]
        if len(names) != len(set(names)):
            raise ValueError("support_types names must be unique")
        return v

    @model_validator(mode="after")
    def resolve_roller_compat(self) -> "Equipment":
        """Auto-convert legacy rollers to RollerArrangement if roller_arrangement not set."""
        if self.roller_arrangement is None and self.rollers is not None:
            self.roller_arrangement = RollerArrangement(
                type=RollerType.V_ROLLER,
                stations=[
                    RollerStation(
                        position=self.rollers.position,
                        support_count=self.rollers.supports,
                        support_type=self.rollers.support_type,
                    )
                ],
            )
        return self

    def get_effective_rollers(self) -> RollerArrangement | None:
        """Get the effective roller arrangement (from either field)."""
        return self.roller_arrangement
