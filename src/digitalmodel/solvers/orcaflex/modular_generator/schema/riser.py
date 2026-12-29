"""Riser models for production and export risers."""

from __future__ import annotations

import math
from enum import Enum
from typing import Annotated, Literal

import numpy as np
from pydantic import BaseModel, BeforeValidator, ConfigDict, Field, field_validator, model_validator

# RiserTensioner is re-exported from here for existing imports.
from digitalmodel.common import validate as _v

from ._numbers import Measurement
from .riser_tensioner import RiserTensioner, validate_tensioners  # noqa: F401


class RiserConfiguration(str, Enum):
    """Riser configuration types."""

    CATENARY = "catenary"
    LAZY_WAVE = "lazy_wave"
    STEEP_WAVE = "steep_wave"
    PLIANT_WAVE = "pliant_wave"
    FREE_HANGING = "free_hanging"


class ConnectionType(str, Enum):
    """End connection types for risers."""

    VESSEL = "vessel"
    ANCHOR = "anchor"
    FIXED = "fixed"
    FREE = "free"
    BUOY = "buoy"
    LINE = "line"


class RiserLineType(BaseModel):
    """
    Line type definition for riser segments.

    Attributes:
        name: Unique identifier for this line type.
        description: Human-readable description.
        outer_diameter: Outer diameter (m).
        inner_diameter: Inner diameter (m).
        mass_per_length: Mass per unit length (te/m).
        bending_stiffness: Bending stiffness EI (kN.m2).
        axial_stiffness: Axial stiffness EA (kN).
        torsional_stiffness: Torsional stiffness GJ (kN.m2). Default 10.
        poisson_ratio: Poisson's ratio. Default 0.5.
        compression_is_limited: Apply the OrcaFlex compression limit.
        allowable_tension: Maximum allowable tension (kN). Optional.
        min_bend_radius: Positive finite radius (m). Null clears the limit.
        drag_coefficient: Drag coefficient or table name. Default 1.2.
        added_mass_coefficient: Added mass coefficient Ca. Default 1.0.
        axial_added_mass_coefficient: Axial added mass coefficient Ca.
            Default 0, the former hard-coded output.
        contact_diameter: Contact diameter for clash detection (m). Optional.
        drag_diameter: Positive finite normal and axial drag diameter (m). Null
            writes the OrcaFlex default, the OD.
    """

    name: str = Field(..., min_length=1, description="Line type identifier")
    description: str | None = Field(default=None, description="Description")

    # Geometry
    outer_diameter: float = Field(..., gt=0, description="OD (m)")
    inner_diameter: float = Field(..., ge=0, description="ID (m)")
    contact_diameter: float | None = Field(default=None, gt=0, description="Contact OD (m)")

    # Mass
    mass_per_length: float = Field(..., ge=0, description="Mass per length (te/m)")

    # Structural
    bending_stiffness: float = Field(..., ge=0, description="EI (kN.m2)")
    axial_stiffness: float = Field(..., gt=0, description="EA (kN)")
    torsional_stiffness: float = Field(default=10, ge=0, description="GJ (kN.m2)")
    poisson_ratio: float = Field(default=0.5, ge=0, le=0.5, description="Poisson's ratio")

    # Limits
    compression_is_limited: bool = Field(default=False, description="Limit compression")
    allowable_tension: float | None = Field(default=None, gt=0, description="Max tension (kN)")
    min_bend_radius: Measurement | None = Field(default=None, gt=0, description="Min bend radius (m)")

    # Hydrodynamic
    drag_coefficient: float | str = Field(default=1.2, description="Cd or table name")
    added_mass_coefficient: float = Field(default=1.0, ge=0, description="Ca")
    axial_drag_coefficient: float = Field(default=0.008, ge=0, description="Axial Cd")
    axial_added_mass_coefficient: float = Field(default=0, ge=0, description="Axial Ca")
    drag_diameter: Measurement | None = Field(
        default=None, gt=0,
        description="Normal and axial drag diameter (m); None: OrcaFlex default, the OD",
    )

    # Seabed friction (#3989); defaults reproduce the former hard-coded output.
    # The 0.5 default is uncited and unqualified for design use; see
    # docs/domains/orcaflex/generator-standards.md, "Uncited seabed friction
    # defaults".
    seabed_lateral_friction: float = Field(
        default=0.5, ge=0,
        description="Seabed lateral friction coefficient (default 0.5: uncited, "
        "unqualified for design use)",
    )
    seabed_axial_friction: float | None = Field(
        default=None, ge=0, description="Seabed axial friction coefficient (~ = lateral)"
    )

    # Stress calculation diameters (if different from geometry)
    stress_od: float | None = Field(default=None, gt=0, description="Stress calc OD (m)")
    stress_id: float | None = Field(default=None, ge=0, description="Stress calc ID (m)")

    @model_validator(mode="after")
    def validate_diameters(self) -> "RiserLineType":
        """Validate ID < OD."""
        if self.inner_diameter >= self.outer_diameter:
            raise ValueError(
                f"inner_diameter ({self.inner_diameter}) must be less than "
                f"outer_diameter ({self.outer_diameter})"
            )
        return self


class RiserSection(BaseModel):
    """
    Section definition for riser discretization.

    Attributes:
        line_type: Name of the line type for this section.
        length: Section length (m).
        segment_length: Target FE segment length (m).
    """

    line_type: str = Field(..., description="Line type name reference")
    length: float = Field(..., gt=0, description="Section length (m)")
    segment_length: float = Field(..., gt=0, le=50, description="Target segment length (m)")


class EndConnection(BaseModel):
    """
    End connection specification for a riser.

    Attributes:
        type: Connection type (vessel, anchor, fixed, free, buoy, line).
        name: Connected object name (vessel, buoy or line name). Required for
            vessel, buoy and line.
        position: Connection position [x, y, z] (m). For ``anchor`` the z is
            the height above the seabed (OrcaFlex ``Anchored``) and must be
            >= 0; for ``fixed`` it is global (#3988).
        azimuth: Azimuth angle (deg). Default 0.
        declination: Declination angle (deg). Default 90 (vertical).
        gamma: Gamma rotation angle (deg). Default 0.
        bending_stiffness: End bending stiffness (kN.m/rad). Default 0 (pinned);
            ``math.inf`` is a fixed end, written as OrcaFlex ``Infinity`` (#7296).
        z_relative_to: For ``line`` only, and required there: the end of the
            connected (parent) line, ``End A`` or ``End B``, that z is measured
            from (OrcaFlex ``ConnectionzRelativeTo``; for example the bridle
            ends on the tethers of the public Orcina example "A02 Steep S",
            #7296). For a ``line`` end, z is the arc length along the parent
            line from that end, in [0, parent length]; OrcaFlex connects the
            end at the parent node with the nearest arc length. x and y offset
            the end from that node in the node's axes and must be 0 unless the
            parent line has ``include_torsion`` (Orcina OrcaFlex help, "Object
            connections", current web edition; the same rule in 11.6 is
            assumed, not checked). The position of a ``line`` end takes three finite
            real numbers (Python or NumPy integers or floats); booleans, None,
            text, masked, complex and time values are refused.
        bending_stiffness_table: Name of an ``EndStiffnessTable`` of the
            riser (nonlinear moment against deflection angle), emitted in
            place of the constant stiffness. Leave ``bending_stiffness`` at 0
            when it is given.
        twisting_stiffness: End twisting stiffness (kN.m/rad), used by OrcaFlex
            only when the line has ``include_torsion``. Default None (written
            blank, as before); ``math.inf`` is written as ``Infinity``, as the
            tower lines of the public Orcina example A03 "Jumper to high
            tower" give it (#8207 after-merge read).
    """

    # JSON writes an infinite stiffness as Infinity, not null, so a fixed end
    # or an infinite twisting stiffness survives model_dump_json and reload.
    model_config = ConfigDict(ser_json_inf_nan="constants")

    type: ConnectionType = Field(..., description="Connection type")
    name: str | None = Field(default=None, description="Connected object name")
    position: list[float] = Field(
        ..., min_length=3, max_length=3,
        description="Position [x, y, z] (m); for a 'line' end, z is the arc length "
                    "along the parent line from z_relative_to, and x, y offset the "
                    "end in the nearest node's axes (0 unless the parent has torsion)",
    )
    azimuth: float = Field(default=0, ge=0, lt=360, description="Azimuth (deg)")
    declination: float = Field(default=90, ge=0, le=180, description="Declination (deg)")
    gamma: float = Field(default=0, description="Gamma rotation (deg)")
    bending_stiffness: float = Field(default=0, ge=0, description="End stiffness (kN.m/rad)")
    z_relative_to: str | None = Field(
        default=None,
        description="Parent line end ('End A' or 'End B') the arc length z is measured "
                    "from (line only)")
    bending_stiffness_table: str | None = Field(
        default=None, min_length=1,
        description="Name of a riser end_stiffness_tables entry (nonlinear end stiffness)",
    )
    twisting_stiffness: float | None = Field(
        default=None, ge=0,
        description="End twisting stiffness (kN.m/rad); used only with include_torsion",
    )

    @model_validator(mode="after")
    def validate_one_stiffness(self) -> "EndConnection":
        """A table and a non-zero constant stiffness cannot both apply."""
        if self.bending_stiffness_table is not None and self.bending_stiffness != 0:
            raise ValueError(
                "give either bending_stiffness or bending_stiffness_table, not both "
                f"(bending_stiffness={self.bending_stiffness}, "
                f"bending_stiffness_table={self.bending_stiffness_table!r})"
            )
        return self

    @field_validator("bending_stiffness", mode="before")
    @classmethod
    def validate_bending_stiffness(cls, value):
        """Nonnegative real kN.m/rad, or positive infinity for a fixed end."""
        if isinstance(value, str) and value == "Infinity":
            return math.inf
        try:
            number = _v.real("bending_stiffness", value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        return number if number == math.inf else _v.non_negative("bending_stiffness", number)

    @field_validator("twisting_stiffness", mode="before")
    @classmethod
    def validate_twisting_stiffness(cls, v):
        """None, ``math.inf`` or a real, finite value >= 0 (kN.m/rad).

        Checked before pydantic's float coercion, which reads True as 1.0 and
        False as 0.0 (a YAML ``Yes`` would become a finite restraint).
        Booleans, NumPy booleans, masked entries, NaN, -inf, complex and time
        values are refused; text is left to pydantic's float parsing, which
        refuses malformed text.
        """
        if v is None or isinstance(v, str):
            return v
        number = _v.real("twisting_stiffness", v)
        if number == math.inf:
            return number
        return _v.non_negative("twisting_stiffness", number)

    @field_validator("position", mode="before")
    @classmethod
    def validate_line_position(cls, v, info):
        """A ``line`` end position is three finite real numbers (#7696 after-merge read).

        Checked before pydantic's float coercion, which would read True as
        1.0 and "1" as 1.0. Other end types keep their former checks.
        """
        if info.data.get("type") != ConnectionType.LINE:
            return v
        numbers = _v.finite_values("line end position", v)
        if numbers.shape != (3,):
            raise ValueError(f"line end position must be [x, y, z], got shape {numbers.shape}")
        return [float(c) for c in numbers]

    @field_validator("position")
    @classmethod
    def validate_position(cls, v: list[float]) -> list[float]:
        if len(v) != 3:
            raise ValueError(f"Position must have 3 components, got {len(v)}")
        return v

    @model_validator(mode="after")
    def validate_name_for_type(self) -> "EndConnection":
        """Validate name is provided for vessel, buoy and line connections."""
        if self.type in (ConnectionType.VESSEL, ConnectionType.BUOY,
                         ConnectionType.LINE) and not self.name:
            raise ValueError(f"Connection type '{self.type.value}' requires 'name' field")
        return self

    @model_validator(mode="after")
    def validate_z_relative_to(self) -> "EndConnection":
        """A line end names the connected line's end; other ends name none."""
        if self.type == ConnectionType.LINE:
            if self.z_relative_to not in ("End A", "End B"):
                raise ValueError(
                    "a 'line' connection needs z_relative_to 'End A' or 'End B', "
                    f"got {self.z_relative_to!r}")
        elif self.z_relative_to is not None:
            raise ValueError(
                f"z_relative_to is only read for a 'line' connection, not '{self.type.value}'")
        return self

    @model_validator(mode="after")
    def validate_anchor_datum(self) -> "EndConnection":
        """A riser ``anchor`` z is the height above the seabed (OrcaFlex ``Anchored``).

        A negative z is below the seabed, the sign of a global elevation such
        as the mooring convention (#3988). Use ``fixed`` for a global position.
        """
        if self.type == ConnectionType.ANCHOR and not math.isfinite(self.position[2]):
            raise ValueError("Riser anchor height must be finite")
        if self.type == ConnectionType.ANCHOR and self.position[2] < 0:
            raise ValueError(
                f"riser anchor z={self.position[2]} is below the seabed: an anchor "
                "end is Anchored, with z measured up from the seabed (usually 0). "
                "Use type 'fixed' for a global position (#3988)."
            )
        return self


class EndStiffnessTable(BaseModel):
    """
    Nonlinear end bending stiffness: restoring moment against deflection angle.

    Emitted as an OrcaFlex ``VariableData`` ``Bendingconnectionstiffness``
    source (``IndependentValue, DependentValue`` rows, as in the public Orcina
    A05 "Flexjoint Stiffness" table) and named by an end's
    ``bending_stiffness_table``.

    Attributes:
        name: Variable-data source name.
        angle: Deflection angles (deg), strictly increasing from 0.
        moment: Restoring moments (kN.m), one per angle, 0 at angle 0, none negative.

    Both lists take finite, nonnegative real numbers; booleans, text, None,
    masked, complex and time values are refused.
    """

    name: str = Field(..., min_length=1, description="Variable-data source name")
    angle: list[float] = Field(..., min_length=2, description="Deflection angle (deg)")
    moment: list[float] = Field(..., min_length=2, description="Restoring moment (kN.m)")

    @field_validator("angle", "moment", mode="before")
    @classmethod
    def validate_numbers(cls, values, info) -> list[float]:
        """Every entry is a finite, nonnegative real number."""
        if not isinstance(values, (list, tuple)):
            raise ValueError(f"end stiffness table {info.field_name} must be a list")
        try:
            return [_v.non_negative(f"end stiffness table {info.field_name}[{i}]", v)
                    for i, v in enumerate(values)]
        except TypeError as exc:  # pydantic reports ValueError only
            raise ValueError(str(exc)) from exc

    @model_validator(mode="after")
    def validate_table(self) -> "EndStiffnessTable":
        """Equal lengths, finite values, zero moment at zero angle, increasing angles."""
        if len(self.angle) != len(self.moment):
            raise ValueError(
                f"end stiffness table {self.name!r}: {len(self.angle)} angles but "
                f"{len(self.moment)} moments"
            )
        if not all(math.isfinite(v) for v in (*self.angle, *self.moment)):
            raise ValueError(f"end stiffness table {self.name!r}: values must be finite")
        if self.angle[0] != 0 or self.moment[0] != 0:
            raise ValueError(
                f"end stiffness table {self.name!r} must start at angle 0 with moment 0"
            )
        if any(b <= a for a, b in zip(self.angle, self.angle[1:])):
            raise ValueError(f"end stiffness table {self.name!r}: angles must increase")
        return self


class DragCoefficientTable(BaseModel):
    """
    Normal drag coefficient against Reynolds number.

    Emitted as an OrcaFlex ``VariableData`` ``Dragcoefficient`` source
    (``IndependentValue, DependentValue`` rows, as in the public Orcina A05
    "Generic Drag" table) and named by a line type's ``drag_coefficient``.
    Both columns are dimensionless; the Reynolds number uses the
    environment's kinematic viscosity.

    Attributes:
        name: Variable-data source name.
        reynolds_number: Reynolds numbers, positive and strictly increasing.
        drag_coefficient: Normal drag coefficients, one per Reynolds number.
    """

    name: str = Field(..., min_length=1, description="Variable-data source name")
    reynolds_number: list[float] = Field(..., min_length=2, description="Reynolds number (-)")
    drag_coefficient: list[float] = Field(..., min_length=2, description="Normal Cd (-)")

    @field_validator("reynolds_number", "drag_coefficient", mode="before")
    @classmethod
    def reject_booleans(cls, values):
        if isinstance(values, (list, tuple)) and any(isinstance(v, bool) for v in values):
            raise ValueError("drag table entries cannot be booleans")
        return values

    @model_validator(mode="after")
    def validate_table(self) -> "DragCoefficientTable":
        """Equal lengths, finite values, positive increasing Re, non-negative Cd."""
        if len(self.reynolds_number) != len(self.drag_coefficient):
            raise ValueError(
                f"drag table {self.name!r}: {len(self.reynolds_number)} Reynolds numbers but "
                f"{len(self.drag_coefficient)} drag coefficients"
            )
        if not all(math.isfinite(v) for v in (*self.reynolds_number, *self.drag_coefficient)):
            raise ValueError(f"drag table {self.name!r}: values must be finite")
        if self.reynolds_number[0] <= 0 or any(
            b <= a for a, b in zip(self.reynolds_number, self.reynolds_number[1:])
        ):
            raise ValueError(
                f"drag table {self.name!r}: Reynolds numbers must be positive and increase"
            )
        if any(c < 0 for c in self.drag_coefficient):
            raise ValueError(f"drag table {self.name!r}: a drag coefficient is negative")
        return self


class RiserContents(BaseModel):
    """
    Riser contents specification.

    Attributes:
        density: Contents density (te/m3). Default 1.0 (seawater).
        pressure: Internal gauge pressure (kPa = kN/m2). Default 0. Emitted
            as ``ContentsPressure``. OrcaFlex pressures are gauge pressures,
            and the contents pressure applies at a reference Z level, for
            which ``~`` denotes the top end of the line in the reset state
            [Orcina webhelp, Line data: Contents,
            https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linedata,Contents.htm
            (retrieved 2026-11-13)]. The generator does not emit ``ContentsPressureRefZ``;
            the value OrcaFlex applies when the key is omitted needs native
            readback (#3983).
        flow_rate: Default 0; non-zero values are refused by the riser
            builder. The schema states m/s, while OrcaFlex ``Flow rate`` is a
            mass flow rate [same source]; the conversion (contents density
            times internal area times velocity) is not specified here.
    """

    density: float = Field(default=1.0, ge=0, description="Contents density (te/m3)")
    pressure: float = Field(default=0, ge=0, description="Internal pressure (kPa)")
    flow_rate: float = Field(default=0, ge=0, description="Flow rate (m/s)")

    @field_validator("density", "pressure", mode="before")
    @classmethod
    def check_measurement(cls, value, info):
        """Finite and nonnegative, as ``validate.non_negative`` accepts it.

        Python and NumPy integers and floats pass. Booleans (NumPy ones too),
        NaN, infinities, None, text, complex, timedelta and datetime values
        are refused before pydantic would turn ``false`` into 0 and ``true``
        into 1.
        """
        try:
            return _v.non_negative(f"contents.{info.field_name}", value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc


class BuoyancyZone(BaseModel):
    """
    Distributed buoyancy zone definition.

    Attributes:
        start_arc_length: Start position from End A (m).
        end_arc_length: End position from End A (m).
        line_type: Line type with buoyancy properties.
    """

    start_arc_length: float = Field(..., ge=0, description="Zone start (m)")
    end_arc_length: float = Field(..., ge=0, description="Zone end (m)")
    line_type: str = Field(..., description="Buoyant line type name")

    @model_validator(mode="after")
    def validate_range(self) -> "BuoyancyZone":
        if self.start_arc_length >= self.end_arc_length:
            raise ValueError(
                f"start_arc_length ({self.start_arc_length}) must be < "
                f"end_arc_length ({self.end_arc_length})"
            )
        return self


class ClumpType(BaseModel):
    """
    Discrete clump/buoyancy module type definition.

    Attributes:
        name: Clump type identifier.
        mass: Clump mass (te).
        volume: Displaced volume (m3).
        height: Clump height (m). Default 1.0.
        drag_area: Drag area [normal, axial] (m2). Optional.
        drag_coefficient: Drag coefficients [Cd_normal, Cd_axial]. Default [0.6, 1.0].
        added_mass_coefficient: Added mass [Ca_normal, Ca_axial]. Default [1.0, 0.5].
    """

    name: str = Field(..., min_length=1, description="Clump type name")
    mass: float = Field(..., ge=0, description="Mass (te)")
    volume: float = Field(..., gt=0, description="Displaced volume (m3)")
    height: float = Field(default=1.0, gt=0, description="Height (m)")
    drag_area: list[float] | None = Field(
        default=None, min_length=2, max_length=2, description="Drag area [normal, axial] (m2)"
    )
    drag_coefficient: list[float] = Field(
        default=[0.6, 1.0], min_length=2, max_length=2, description="Cd [normal, axial]"
    )
    added_mass_coefficient: list[float] = Field(
        default=[1.0, 0.5], min_length=2, max_length=2, description="Ca [normal, axial]"
    )

    @field_validator("drag_area", "drag_coefficient", "added_mass_coefficient")
    @classmethod
    def check_hydrodynamics(cls, values, info):
        if values is not None:
            if not all(math.isfinite(value) for value in values):
                raise ValueError(f"{info.field_name} components must be finite")
            if info.field_name == "drag_area" and min(values) < 0:
                raise ValueError("drag_area components must be nonnegative")
        return values


class ClumpAttachments(BaseModel):
    """
    Discrete clump attachments along the riser.

    Attributes:
        clump_type: Name of ClumpType to attach.
        start_arc_length: First attachment position (m from End A).
        end_arc_length: Last attachment position (m from End A).
        spacing: Spacing between attachments (m).
    """

    clump_type: str = Field(..., description="ClumpType name reference")
    start_arc_length: float = Field(..., ge=0, description="First clump position (m)")
    end_arc_length: float = Field(..., ge=0, description="Last clump position (m)")
    spacing: float = Field(..., gt=0, description="Clump spacing (m)")

    @model_validator(mode="after")
    def validate_range(self) -> "ClumpAttachments":
        if self.start_arc_length > self.end_arc_length:
            raise ValueError(
                f"start_arc_length ({self.start_arc_length}) must be <= "
                f"end_arc_length ({self.end_arc_length})"
            )
        return self


class LinkType(str, Enum):
    """OrcaFlex Link types."""

    TETHER = "tether"
    SPRING_DAMPER = "spring_damper"


class LinkConnection(BaseModel):
    """Connection point for an OrcaFlex Link.

    Each Link has exactly 2 connections. A connection references either
    an OrcaFlex object (vessel, line, 6D buoy) or "Anchored" for a
    fixed seabed point.

    Attributes:
        object_name: Name of connected object, or "Anchored" for seabed.
        x: X coordinate at connection (m).
        y: Y coordinate at connection (m).
        z: Z coordinate at connection (m or arc length).
        z_relative_to: Reference for z (e.g. "End A"). Required for lines.
    """

    object_name: str = Field(..., min_length=1, description="Connected object or 'Anchored'")
    x: float = Field(..., description="X position (m)")
    y: float = Field(..., description="Y position (m)")
    z: float = Field(..., description="Z position (m or arc length)")
    z_relative_to: str | None = Field(default=None, description="Z reference (e.g. 'End A')")


class RiserLink(BaseModel):
    """OrcaFlex Link definition (tether or spring/damper).

    Links connect two points in the model with a specified stiffness
    and unstretched length. Tethers resist tension only; spring/dampers
    can resist both tension and compression.

    Attributes:
        name: Unique link name for OrcaFlex.
        link_type: Type of link (tether or spring_damper).
        connections: Exactly 2 connection points.
        unstretched_length: Unstretched length (m). Required unless
            ``length_tension`` is given.
        stiffness: Tether axial stiffness EA (kN), or spring/damper
            stiffness (kN/m), as in the OrcaFlex link data. Required unless
            ``length_tension`` is given.
        length_tension: Optional nonlinear spring of a spring/damper link:
            rows of [link length (m), tension (kN)], lengths increasing, as
            the OrcaFlex ``SpringLength, SpringTension`` table (#7293). It
            replaces ``unstretched_length`` and ``stiffness``.
        damping: Linear damping constant of a spring/damper (kN.s/m).
        release_stage: Optional release stage number.
    """

    name: str = Field(..., min_length=1, description="Link name")
    link_type: LinkType = Field(default=LinkType.TETHER, description="Link type")
    connections: list[LinkConnection] = Field(
        ..., min_length=2, max_length=2, description="Exactly 2 connection points"
    )
    unstretched_length: float | None = Field(
        default=None, gt=0, description="Unstretched length (m)")
    stiffness: float | None = Field(
        default=None, gt=0,
        description="Tether: axial stiffness EA (kN); spring/damper: stiffness (kN/m)",
    )
    length_tension: list[list[float]] | None = Field(
        default=None, description="Spring/damper [length (m), tension (kN)] rows")
    damping: float = Field(default=0, ge=0, description="Spring/damper damping (kN.s/m)")
    release_stage: int | None = Field(default=None, ge=1, description="Release stage")

    @model_validator(mode="after")
    def validate_spring(self) -> "RiserLink":
        """A linear link needs length and stiffness; a table link needs a spring/damper."""
        if self.length_tension is None:
            if self.unstretched_length is None or self.stiffness is None:
                raise ValueError(
                    f"Link '{self.name}': unstretched_length and stiffness are required "
                    "unless length_tension is given")
            return self
        if self.link_type != LinkType.SPRING_DAMPER:
            raise ValueError(f"Link '{self.name}': length_tension needs a spring_damper link")
        if self.unstretched_length is not None or self.stiffness is not None:
            raise ValueError(
                f"Link '{self.name}': give length_tension or unstretched_length and "
                "stiffness, not both")
        rows = self.length_tension
        if len(rows) < 2 or any(len(r) != 2 for r in rows):
            raise ValueError(
                f"Link '{self.name}': length_tension needs two or more [length, tension] rows")
        if not all(math.isfinite(v) for r in rows for v in r):
            raise ValueError(f"Link '{self.name}': length_tension values must be finite")
        lengths = [r[0] for r in rows]
        if lengths[0] < 0 or any(b <= a for a, b in zip(lengths, lengths[1:])):
            raise ValueError(
                f"Link '{self.name}': length_tension lengths must be >= 0 and increasing")
        return self


def _vector3(v: list[float]) -> list[float]:
    if len(v) != 3:
        raise ValueError(f"Must have 3 components, got {len(v)}")
    return v


def _require_finite(v: list[float]) -> None:
    if not all(math.isfinite(c) for c in v):
        raise ValueError(f"Components must be finite, got {v}")


class RiserBuoyAppliedLoad(BaseModel):
    """One applied-load row of a lumped buoy (OrcaFlex SI units).

    Written as ``{Origin, Force, Moment}`` in ``GlobalAppliedLoads`` or
    ``LocalAppliedLoads``; the axes of each row are those OrcaFlex defines
    for that table.

    Attributes:
        origin: Point of application [x, y, z] (m).
        force: Force [x, y, z] (kN).
        moment: Moment [x, y, z] (kN.m).
    """

    model_config = ConfigDict(allow_inf_nan=False, extra="forbid")

    origin: list[float] = Field(..., description="Origin [x, y, z] (m)")
    force: list[float] = Field(..., description="Force [x, y, z] (kN)")
    moment: list[float] = Field(..., description="Moment [x, y, z] (kN.m)")

    @field_validator("origin", "force", "moment")
    @classmethod
    def validate_vector3(cls, v: list[float]) -> list[float]:
        _require_finite(v)
        return _vector3(v)


def _reject_buoy_boolean(value):
    if isinstance(value, (bool, np.bool_)):
        raise ValueError("Buoy contact and damping values cannot be boolean")
    return value


_BuoyNumber = Annotated[float, BeforeValidator(_reject_buoy_boolean)]


def _buoy_scalar(check):
    """Check a buoy scalar with ``digitalmodel.common.validate`` before pydantic.

    Pydantic's strict float mode still turns a NumPy boolean into 0.0 or 1.0,
    so the real-scalar check runs first. A Python or NumPy integer or float,
    Decimal, Fraction or zero-dimensional numeric array must be finite and
    pass ``check``. The check refuses booleans (including NumPy), masked
    values, None, text, complex numbers, NaN, infinity, dates and time spans.
    """
    def _check(value, info):
        try:
            return check(f"buoy {info.field_name}", value)
        except TypeError as exc:  # pydantic reports ValueError only
            raise ValueError(str(exc)) from exc
    return BeforeValidator(_check)


_BuoyNonNegative = Annotated[float, _buoy_scalar(_v.non_negative)]
_BuoyPositive = Annotated[float, _buoy_scalar(_v.positive)]


class RiserBuoy(BaseModel):
    """Lumped 6D buoy for buoy-supported risers, hybrid towers and arches.

    Emitted as an OrcaFlex ``6DBuoys`` entry with ``BuoyType: Lumped buoy``;
    the data names follow the public example "A02 Lazy S simple". Riser line
    ends (``type: buoy``) and link endpoints may reference the buoy by name.
    Hydrodynamic and inertia inputs are required: there are no silent defaults
    for drag, added mass or inertia.

    Attributes:
        name: Buoy name.
        connection: ``Free`` (default), ``Fixed``, ``Anchored`` or the name of
            the vessel the buoy is attached to.
        position: Initial position [x, y, z] (m); relative to the connected
            object when ``connection`` names one.
        attitude: Initial attitude [rx, ry, rz] (deg). Default level.
        mass: Mass (te).
        moments_of_inertia: Moments of inertia about the buoy axes (te.m2).
        centre_of_mass: Centre of mass in buoy axes (m). Default origin.
        volume: Displaced volume (m3), positive for a buoy.
        non_displacing: Explicitly model a zero-volume connector with positive
            mass, e.g. OrcaFlex 11.5e example B01, 6DBuoys / Tensioner Ring.
        height: Height used for partial immersion (m).
        centre_of_volume: Centre of volume in buoy axes (m). Default origin.
        drag_area: Drag area per buoy axis [x, y, z] (m2).
        drag_coefficient: Drag force coefficient per axis [x, y, z].
        added_mass_coefficient: Added mass coefficient per axis [x, y, z].
        drag_area_moment: Optional drag area moment per buoy axis [x, y, z]
            (m5). Emitted as ``DragAreaMoment`` only when given.
        drag_moment_coefficient: Optional drag moment coefficient per axis.
        hydrodynamic_inertia: Optional hydrodynamic inertia per axis
            (te.m2), on which the added inertia coefficients act.
        added_inertia_coefficient: Optional added inertia coefficient per axis.
        unit_damping_force: Optional ``UnitDampingForce`` per buoy axis
            (kN per m/s, OrcaFlex SI units).
        unit_damping_moment: Optional ``UnitDampingMoment`` per buoy axis
            (kN.m per rad/s, OrcaFlex SI units).
        slam_area: Optional ``LumpedBuoySlamArea`` (m2).
        slam_force_data_entry: Optional ``LumpedBuoySlamForceDataEntry``.
        slam_force_data_exit: Optional ``LumpedBuoySlamForceDataExit``.
        seabed_friction_coefficient: Optional ``SeabedFrictionCoefficient``.
        damping_relative_to: Optional ``DampingRelativeTo``, the frame of the
            unit damping: ``"Earth"`` or ``"Fluid"``.
        hydrodynamic_mass: Optional ``HydrodynamicMass`` per buoy axis (te);
            a component given as None is written as the OrcaFlex blank (``~``).
        fluid_acceleration_force_coefficient: Optional
            ``FluidAccelerationForceCoefficient`` per axis; None components as
            for ``hydrodynamic_mass``.
        global_applied_loads: Optional ``GlobalAppliedLoads`` rows.
        local_applied_loads: Optional ``LocalAppliedLoads`` rows.
        total_contact_area: Optional ``TotalContactArea`` (m2). Written only
            when the spec gives the key; a given None is written as the
            OrcaFlex blank (``~``).

    The moment, damping, damping frame, hydrodynamic mass, fluid acceleration,
    applied-load, slam, seabed friction and contact area fields are optional so
    that existing specs emit the same rows; a buoy that does not give them gets
    the OrcaFlex defaults for those data, which this generator does not state.
    """

    # Non-finite values would be copied unchanged into the OrcaFlex model.
    model_config = ConfigDict(allow_inf_nan=False)

    name: str = Field(..., min_length=1, description="Buoy name")
    connection: str = Field(default="Free", min_length=1, description="Connection")
    position: list[float] = Field(..., description="Initial position [x, y, z] (m)")
    attitude: list[float] = Field(default=[0, 0, 0], description="Attitude [rx, ry, rz] (deg)")
    mass: _BuoyNonNegative = Field(..., strict=True, ge=0, description="Mass (te)")
    moments_of_inertia: list[float] = Field(..., description="Moments of inertia (te.m2)")
    centre_of_mass: list[float] = Field(default=[0, 0, 0], description="CoM (m)")
    volume: _BuoyNonNegative = Field(..., strict=True, ge=0, description="Displaced volume (m3)")
    non_displacing: bool = Field(default=False, strict=True)
    height: _BuoyPositive = Field(..., strict=True, gt=0, description="Height (m)")
    centre_of_volume: list[float] = Field(default=[0, 0, 0], description="CoV (m)")
    drag_area: list[float] = Field(..., description="Drag area [x, y, z] (m2)")
    drag_coefficient: list[float] = Field(..., description="Cd [x, y, z]")
    added_mass_coefficient: list[float] = Field(..., description="Ca [x, y, z]")
    drag_area_moment: list[float] | None = Field(
        default=None, description="Drag area moment [x, y, z] (m5)")
    drag_moment_coefficient: list[float] | None = Field(
        default=None, description="Drag moment coefficient [x, y, z]")
    hydrodynamic_inertia: list[float] | None = Field(
        default=None, description="Hydrodynamic inertia [x, y, z] (te.m2)")
    added_inertia_coefficient: list[float] | None = Field(
        default=None, description="Added inertia coefficient [x, y, z]")
    unit_damping_force: list[_BuoyNumber] | None = Field(
        default=None, description="Unit damping force [x, y, z] (kN per m/s)")
    unit_damping_moment: list[_BuoyNumber] | None = Field(
        default=None, description="Unit damping moment [x, y, z] (kN.m per rad/s)")
    slam_area: _BuoyNumber | None = Field(default=None, ge=0, description="Slam area (m2)")
    slam_force_data_entry: _BuoyNumber | None = Field(
        default=None, ge=0, description="Slam force data, entry")
    slam_force_data_exit: _BuoyNumber | None = Field(
        default=None, ge=0, description="Slam force data, exit")
    seabed_friction_coefficient: _BuoyNumber | None = Field(
        default=None, ge=0, description="Seabed friction coefficient")
    damping_relative_to: Literal["Earth", "Fluid"] | None = Field(
        default=None, description="Frame of the unit damping (DampingRelativeTo)")
    hydrodynamic_mass: list[float | None] | None = Field(
        default=None, description="Hydrodynamic mass [x, y, z] (te); None is ~")
    fluid_acceleration_force_coefficient: list[float | None] | None = Field(
        default=None, description="Fluid acceleration force coefficient [x, y, z]; None is ~")
    global_applied_loads: list[RiserBuoyAppliedLoad] | None = Field(
        default=None, description="Global applied loads (kN, kN.m)")
    local_applied_loads: list[RiserBuoyAppliedLoad] | None = Field(
        default=None, description="Local applied loads (kN, kN.m)")
    total_contact_area: float | None = Field(
        default=None, ge=0, description="Total contact area (m2); a given None is ~")

    @model_validator(mode="after")
    def validate_displacement(self) -> "RiserBuoy":
        if self.non_displacing:
            if self.volume != 0 or self.mass <= 0:
                raise ValueError("non_displacing connector needs zero volume and positive mass")
        elif self.volume <= 0:
            raise ValueError("buoy volume must be positive")
        return self

    @field_validator("hydrodynamic_mass", "fluid_acceleration_force_coefficient")
    @classmethod
    def validate_blank_vector3(cls, v: list[float | None] | None) -> list[float | None] | None:
        """Three components, each None (OrcaFlex blank) or finite and >= 0."""
        if v is None:
            return v
        _vector3(v)
        given = [c for c in v if c is not None]
        _require_finite(given)
        if any(c < 0 for c in given):
            raise ValueError(f"Components must be >= 0, got {v}")
        return v

    @field_validator(
        "position", "attitude", "moments_of_inertia", "centre_of_mass",
        "centre_of_volume", "drag_area", "drag_coefficient", "added_mass_coefficient",
        "drag_area_moment", "drag_moment_coefficient", "hydrodynamic_inertia",
        "added_inertia_coefficient", "unit_damping_force", "unit_damping_moment",
    )
    @classmethod
    def validate_vector3(cls, v: list[float] | None) -> list[float] | None:
        if v is None:
            return v
        _require_finite(v)
        return _vector3(v)

    @field_validator("moments_of_inertia", "drag_area", "drag_coefficient",
                     "added_mass_coefficient", "drag_area_moment", "drag_moment_coefficient",
                     "hydrodynamic_inertia", "added_inertia_coefficient",
                     "unit_damping_force", "unit_damping_moment")
    @classmethod
    def validate_non_negative(cls, v: list[float] | None) -> list[float] | None:
        if v is None:
            return v
        _require_finite(v)
        if any(c < 0 for c in v):
            raise ValueError(f"Components must be >= 0, got {v}")
        return v


class RiserVessel(BaseModel):
    """
    Vessel definition for riser top connection.

    Attributes:
        name: Vessel name for OrcaFlex.
        type_name: Vessel type reference.
        position: Initial position [x, y, z] (m).
        orientation: Initial orientation [rx, ry, rz] (deg). The builder
            emits rz as InitialHeading; rx and ry must be 0 (#3986).
        length: Optional vessel length (m).
        primary_motion: Primary motion mode. Default 'none'.
        superimposed_motion: Superimposed motion. Default 'raos_harmonics'.
    """

    name: str = Field(..., min_length=1, description="Vessel name")
    type_name: str = Field(default="Vessel Type1", description="Vessel type reference")
    position: list[float] = Field(
        default=[0, 0, 0], min_length=3, max_length=3, description="Position [x, y, z] (m)"
    )
    orientation: list[float] = Field(
        default=[0, 0, 0], min_length=3, max_length=3, description="Orientation [rx, ry, rz] (deg)"
    )
    length: float | None = Field(default=None, gt=0, description="Vessel length (m)")
    primary_motion: str = Field(default="None", description="Primary motion mode")
    superimposed_motion: str = Field(
        default="RAOs + harmonics", description="Superimposed motion mode"
    )
    included_in_statics: str = Field(default="None", description="Statics inclusion")

    @field_validator("orientation", mode="before")
    @classmethod
    def validate_vector3(cls, v) -> list[float]:
        """Require exactly three finite real angles in degrees before coercion."""
        angles = _v.finite_values("orientation", v)
        if angles.shape != (3,):
            raise ValueError("orientation must have 3 components")
        return angles.tolist()

    @field_validator("orientation")
    @classmethod
    def validate_heading_only(cls, v: list[float]) -> list[float]:
        """The builder emits only the heading; refuse roll and pitch (#3986)."""
        if v[0] or v[1]:
            raise ValueError(
                f"orientation {v}: roll and pitch are not emitted by the riser "
                "vessel builder (only the heading, orientation[2]); set them to 0"
            )
        return v


class RiserLine(BaseModel):
    """
    Complete riser line definition.

    Attributes:
        name: Riser line name for OrcaFlex.
        configuration: Riser configuration type.
        end_a: Top end connection (typically vessel).
        end_b: Bottom end connection (typically anchor/seabed).
        sections: Ordered list of line sections.
        contents: Optional contents specification.
        buoyancy_zone: Optional distributed buoyancy zone.
        clump_attachments: Optional discrete clump attachments.
        lay_azimuth: Lay azimuth for statics (deg). Default 180.
        statics_method: Statics initialization method. Default 'Catenary'.
    """

    name: str = Field(..., min_length=1, description="Line name")
    configuration: RiserConfiguration = Field(
        default=RiserConfiguration.CATENARY, description="Riser configuration"
    )
    end_a: EndConnection = Field(..., description="Top end connection")
    end_b: EndConnection = Field(..., description="Bottom end connection")
    sections: list[RiserSection] = Field(..., min_length=1, description="Line sections")
    contents: RiserContents = Field(default_factory=RiserContents, description="Contents")
    buoyancy_zone: BuoyancyZone | None = Field(default=None, description="Buoyancy zone")
    clump_attachments: ClumpAttachments | None = Field(default=None, description="Clump attachments")
    lay_azimuth: float = Field(default=180, ge=0, lt=360, description="Lay azimuth (deg)")
    statics_method: str = Field(default="Catenary", description="Statics step 1 method")
    statics_step2: str | None = Field(default=None, description="Statics step 2 method (e.g. 'Full statics')")
    include_torsion: bool = Field(default=False, description="Include torsion in analysis")

    @model_validator(mode="after")
    def validate_buoyancy_zone_within_line(self) -> "RiserLine":
        """The buoyancy zone must lie on the line (arc length from End A)."""
        zone = self.buoyancy_zone
        total = self.get_total_length()
        if zone is not None and zone.end_arc_length > total + 1e-9:
            raise ValueError(
                f"Line '{self.name}' buoyancy_zone ends at {zone.end_arc_length} m, "
                f"beyond the line length {total} m"
            )
        return self

    @model_validator(mode="after")
    def validate_clump_attachments_within_line(self) -> "RiserLine":
        """The last clump must lie on the line (arc length from End A)."""
        clumps = self.clump_attachments
        total = self.get_total_length()
        if clumps is not None and clumps.end_arc_length > total + 1e-9:
            raise ValueError(
                f"Line '{self.name}' clump_attachments end at {clumps.end_arc_length} m, "
                f"beyond the line length {total} m"
            )
        return self

    def get_total_length(self) -> float:
        """Calculate total line length from sections."""
        return sum(s.length for s in self.sections)


# Relative slack on the parent length for the end-placement bound: the
# section lengths are summed in binary floating point, so 10.1 + 20.2 gives
# 30.299999999999997 and the endpoint z = 30.3 would fall just outside.
# The roundoff of that sum is 3.6e-15 m; the slack, 1e-9 of the length
# (3.03e-8 m at 30.3 m, at least 1e-9 m), covers it with wide margin while
# still refusing a z materially beyond the end of the parent.
_ARC_LENGTH_RTOL = 1e-9


def _check_line_end_placement(child: str, end: EndConnection, parent: RiserLine) -> None:
    """Refuse a line end that OrcaFlex would snap to a node or reject.

    Orcina OrcaFlex help, "Object connections" (current web edition; that
    OrcaFlex 11.6 says the same is assumed, not checked): for a connection
    to a line, z is the arc length along the parent from the end
    ``z relative to`` names, and x, y may be non-zero only if the parent
    line includes torsion.
    Domain: ``end.position`` is three finite floats (``EndConnection``); the
    parent length (sum of its section lengths) is finite and positive; z in
    [0, L + 1e-9 max(1, L)] m, the slack absorbing roundoff in summing the
    sections; x = y = 0 unless ``parent.include_torsion``.
    """
    x, y, z = end.position
    length = _v.positive(f"Line '{parent.name}' length (m)", parent.get_total_length())
    _v.in_range(
        f"Line '{child}' end on '{parent.name}' z (arc length from "
        f"{end.z_relative_to}, m; parent length {length!r})", z, 0.0,
        length + _ARC_LENGTH_RTOL * max(1.0, length))
    if not parent.include_torsion and (x != 0.0 or y != 0.0):
        raise ValueError(
            f"Line '{child}' end on '{parent.name}' has offset x={x}, y={y}: OrcaFlex "
            f"allows a non-zero x or y only if the parent line includes torsion "
            f"(set include_torsion on '{parent.name}' or use x = y = 0)")


class Riser(BaseModel):
    """
    Complete riser system specification.

    Attributes:
        vessel: Vessel definition for top connection.
        line_types: Line type definitions for riser segments.
        clump_types: Optional clump type definitions.
        lines: Riser line definitions.
    """

    vessel: RiserVessel = Field(..., description="Vessel for top connection")
    line_types: list[RiserLineType] = Field(..., min_length=1, description="Line types")
    clump_types: list[ClumpType] = Field(default_factory=list, description="Clump types")
    links: list[RiserLink] = Field(default_factory=list, description="Link/tether definitions")
    tensioners: list[RiserTensioner] = Field(
        default_factory=list, description="Top tensioner systems"
    )
    buoys: list[RiserBuoy] = Field(default_factory=list, description="Lumped 6D buoys")
    end_stiffness_tables: list[EndStiffnessTable] = Field(
        default_factory=list, description="Nonlinear end bending stiffness tables"
    )
    drag_tables: list[DragCoefficientTable] = Field(
        default_factory=list, description="Normal drag coefficient against Reynolds number"
    )
    lines: list[RiserLine] = Field(..., min_length=1, description="Riser lines")

    @model_validator(mode="after")
    def validate_end_stiffness_tables(self) -> "Riser":
        """Table names are unique and every end reference names one of them."""
        names = [t.name for t in self.end_stiffness_tables]
        if len(names) != len(set(names)):
            raise ValueError(f"end_stiffness_tables names must be unique, got {names}")
        for line in self.lines:
            for label, end in (("end_a", line.end_a), ("end_b", line.end_b)):
                ref = end.bending_stiffness_table
                if ref is not None and ref not in names:
                    raise ValueError(
                        f"Line '{line.name}' {label} references unknown "
                        f"bending_stiffness_table '{ref}'. Available: {names}"
                    )
        return self

    @model_validator(mode="after")
    def validate_drag_tables(self) -> "Riser":
        """Table names are unique; with tables given, a named line-type Cd names one.

        Without ``drag_tables`` a text ``drag_coefficient`` passes through as
        before, for models whose table is written elsewhere.
        """
        names = [t.name for t in self.drag_tables]
        if len(names) != len(set(names)):
            raise ValueError(f"drag_tables names must be unique, got {names}")
        if names:
            for lt in self.line_types:
                ref = lt.drag_coefficient
                if isinstance(ref, str) and ref not in names:
                    raise ValueError(
                        f"Line type '{lt.name}' drag_coefficient names unknown drag table "
                        f"'{ref}'. Available: {names}"
                    )
        return self

    @model_validator(mode="after")
    def validate_line_type_references(self) -> "Riser":
        """Validate all line type references exist."""
        type_names = {lt.name for lt in self.line_types}
        for line in self.lines:
            for section in line.sections:
                if section.line_type not in type_names:
                    raise ValueError(
                        f"Line '{line.name}' references unknown line_type "
                        f"'{section.line_type}'. Available: {type_names}"
                    )
            zone = line.buoyancy_zone
            if zone is not None and zone.line_type not in type_names:
                raise ValueError(
                    f"Line '{line.name}' references unknown buoyancy_zone line_type "
                    f"'{zone.line_type}'. Available: {type_names}"
                )
        return self

    @model_validator(mode="after")
    def validate_clump_type_references(self) -> "Riser":
        """Validate all clump type references exist."""
        clump_names = {ct.name for ct in self.clump_types}
        for line in self.lines:
            if line.clump_attachments:
                if line.clump_attachments.clump_type not in clump_names:
                    raise ValueError(
                        f"Line '{line.name}' references unknown clump_type "
                        f"'{line.clump_attachments.clump_type}'. Available: {clump_names}"
                    )
        return self

    @model_validator(mode="after")
    def validate_vessel_references(self) -> "Riser":
        """Validate vessel connections reference the defined vessel."""
        vessel_name = self.vessel.name
        for line in self.lines:
            if line.end_a.type == ConnectionType.VESSEL:
                if line.end_a.name != vessel_name:
                    raise ValueError(
                        f"Line '{line.name}' end_a references vessel '{line.end_a.name}' "
                        f"but defined vessel is '{vessel_name}'"
                    )
            if line.end_b.type == ConnectionType.VESSEL:
                if line.end_b.name != vessel_name:
                    raise ValueError(
                        f"Line '{line.name}' end_b references vessel '{line.end_b.name}' "
                        f"but defined vessel is '{vessel_name}'"
                    )
        return self

    @model_validator(mode="after")
    def validate_link_references(self) -> "Riser":
        """Validate link connection object names reference existing entities."""
        valid_names = {"Anchored", self.vessel.name}
        valid_names.update(buoy.name for buoy in self.buoys)
        valid_names.update(line.name for line in self.lines)
        for link in self.links:
            for conn in link.connections:
                if conn.object_name not in valid_names:
                    raise ValueError(
                        f"Link '{link.name}' references unknown object "
                        f"'{conn.object_name}'. Available: {valid_names}"
                    )
        return self

    @model_validator(mode="after")
    def validate_tensioners(self) -> "Riser":
        """Tensioners support the free End A of a defined line; names unique."""
        validate_tensioners(self.tensioners, self.lines, self.links)
        return self

    @model_validator(mode="after")
    def validate_buoys(self) -> "Riser":
        """Buoy names are unique, distinct from lines and the vessel, and
        typed buoy connections name a defined buoy or the vessel."""
        names = [buoy.name for buoy in self.buoys]
        if len(names) != len(set(names)):
            raise ValueError(f"Duplicate buoy names: {names}")
        clash = set(names) & ({self.vessel.name} | {line.name for line in self.lines})
        if clash:
            raise ValueError(f"Buoy names clash with vessel or line names: {sorted(clash)}")
        builtins = {"Free", "Fixed", "Anchored"}
        for buoy in self.buoys:
            if buoy.connection not in builtins | {self.vessel.name}:
                raise ValueError(
                    f"Buoy '{buoy.name}' connection '{buoy.connection}' must be "
                    f"one of {sorted(builtins)} or the vessel '{self.vessel.name}'"
                )
        line_names = {line.name for line in self.lines}
        lines_by_name = {line.name: line for line in self.lines}
        for line in self.lines:
            for end in (line.end_a, line.end_b):
                if end.type != ConnectionType.LINE:
                    continue
                if end.name == line.name:
                    raise ValueError(f"Line '{line.name}' connects an end to itself")
                if end.name not in line_names:
                    raise ValueError(
                        f"Line '{line.name}' connects to '{end.name}', "
                        f"which is not a riser line {sorted(line_names)}")
                _check_line_end_placement(line.name, end, lines_by_name[end.name])
        if self.buoys:
            for line in self.lines:
                for end in (line.end_a, line.end_b):
                    if end.type == ConnectionType.BUOY and end.name not in names:
                        raise ValueError(
                            f"Line '{line.name}' connects to buoy '{end.name}', "
                            f"which is not in riser.buoys {names}"
                        )
        return self
