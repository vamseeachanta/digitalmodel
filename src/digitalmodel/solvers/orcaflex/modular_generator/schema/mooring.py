"""Mooring system models for catenary and taut mooring analysis."""

from __future__ import annotations

import math
from enum import Enum
from typing import Literal

from pydantic import BaseModel, Field, field_validator, model_validator

from digitalmodel.common import validate

from .riser import ClumpType


class MooringSegmentType(str, Enum):
    """Mooring line segment material types."""

    CHAIN = "chain"
    WIRE_ROPE = "wire_rope"
    POLYESTER = "polyester"
    HMPE = "hmpe"
    NYLON = "nylon"


# Segment types with no material defaults (#3977): every property is a caller
# input, with its basis in ``property_basis``.
EXPLICIT_FIBRE_TYPES = (MooringSegmentType.HMPE, MooringSegmentType.NYLON)
EXPLICIT_FIBRE_FIELDS = (
    "breaking_load", "axial_stiffness", "mass_per_length", "fibre_density",
    "drag_coefficient", "added_mass_coefficient", "seabed_lateral_friction",
)


class ChainGrade(str, Enum):
    """Chain grade labels with unresolved DNV-OS-E302 / API 2SK attribution.

    See docs/domains/orcaflex/generator-standards.md, chain-grade-label
    (NOT_EVALUATED); membership does not establish standard qualification.
    """

    R3 = "R3"
    R3S = "R3S"
    R4 = "R4"
    R4S = "R4S"
    R5 = "R5"


class MooringSegment(BaseModel):
    """Mooring line segment definition.

    Attributes:
        type: Segment material type (chain, wire_rope, polyester, hmpe, nylon).
        diameter: Nominal diameter (m).
        length: Segment length (m).
        grade: Chain grade (for chain segments only).
        chain_construction: Selects the chain mass coefficient. Omission keeps the legacy mass.
        breaking_load: Minimum breaking load (kN). For wire/polyester.
        axial_stiffness: Override axial stiffness EA (kN).
        segment_length: FE mesh target segment length (m). Default 5.0.
        mass_per_length, fibre_density, drag_coefficient,
        added_mass_coefficient, property_basis: explicit rope data, required
        for hmpe and nylon (no material defaults, #3977) and refused for the
        other types, whose defaults are in the router.
    """

    type: MooringSegmentType = Field(..., description="Segment material type")
    diameter: float = Field(..., gt=0, description="Nominal diameter (m)")
    length: float = Field(..., gt=0, description="Segment length (m)")
    chain_construction: Literal["studless", "studlink"] | None = None
    grade: ChainGrade | None = Field(default=None, description="Chain grade (chain only)")
    breaking_load: float | None = Field(default=None, gt=0, description="MBL (kN)")
    axial_stiffness: float | None = Field(default=None, gt=0, description="EA override (kN)")
    segment_length: float = Field(default=5.0, gt=0, le=50, description="FE segment length (m)")
    seabed_lateral_friction: float | None = Field(
        default=None, ge=0, allow_inf_nan=False,
        description="Seabed lateral friction; omission uses the material default "
        "(chain 1.0, wire 0.5, polyester 0.3: uncited, unqualified for design use; #3989)",
    )

    mass_per_length: float | None = Field(
        default=None, gt=0, description="Dry mass per length (te/m); hmpe and nylon only"
    )
    fibre_density: float | None = Field(
        default=None, gt=0,
        description="Fibre material density (te/m3) for the free-flooding displacement "
        "diameter; hmpe and nylon only",
    )
    drag_coefficient: float | None = Field(
        default=None, ge=0, description="Normal drag Cd on the nominal diameter; hmpe and nylon only"
    )
    added_mass_coefficient: float | None = Field(
        default=None, ge=0, description="Normal added mass Ca; hmpe and nylon only"
    )
    property_basis: str | None = Field(
        default=None, description="Source of the explicit rope data; hmpe and nylon only"
    )

    @field_validator("seabed_lateral_friction", mode="before")
    @classmethod
    def validate_friction(cls, value: object) -> float | None:
        """Friction is None (material default) or a finite, nonnegative real scalar.

        None keeps the serialized default reloadable; hmpe and nylon still
        require a value through ``validate_explicit_fibre_data``.
        """
        if value is None:
            return None
        try:
            return validate.non_negative("seabed_lateral_friction", value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @model_validator(mode="after")
    def validate_explicit_fibre_data(self) -> "MooringSegment":
        """hmpe and nylon need every property; other types must not carry them (#3977)."""
        explicit = ("mass_per_length", "fibre_density", "drag_coefficient",
                    "added_mass_coefficient", "property_basis")
        if self.type in EXPLICIT_FIBRE_TYPES:
            missing = [f for f in EXPLICIT_FIBRE_FIELDS if getattr(self, f) is None]
            if not (self.property_basis or "").strip():
                missing.append("property_basis")
            if missing:
                raise ValueError(
                    f"{self.type.value} segments have no material defaults; "
                    f"supply {', '.join(missing)} (#3977)"
                )
        else:
            given = [f for f in explicit if getattr(self, f) is not None]
            if given:
                raise ValueError(
                    f"{', '.join(given)} apply to hmpe and nylon segments only, "
                    f"not {self.type.value}; they would be ignored"
                )
        return self

    @model_validator(mode="after")
    def validate_chain_grade(self) -> "MooringSegment":
        """Chain segments should have a grade."""
        if self.type != MooringSegmentType.CHAIN and self.chain_construction is not None:
            raise ValueError("chain_construction applies only to chain")
        if self.type == MooringSegmentType.CHAIN and self.grade is None:
            raise ValueError("Chain segments require 'grade' field")
        return self


class MooringEndpoint(BaseModel):
    """Mooring line endpoint (anchor or fairlead).

    Attributes:
        type: Endpoint type (anchor, fairlead, fixed).
        position: Position [x, y, z] (m). For anchors/fixed endpoints this is
            the global position (OrcaFlex ``Fixed``); an anchor z must be below
            the water surface (``WaterSurfaceZ``) and at or below the local planar seabed. A riser ``anchor`` instead measures z from the
            seabed (#3988). Fairlead offsets are local to the host.
        vessel: Fairlead host name from ``generic.vessels``, ``generic.buoys_6d``
            or ``generic.buoys_3d``.
    """

    type: Literal["anchor", "fairlead", "fixed"] = Field(..., description="Endpoint type")
    position: list[float] = Field(
        ..., min_length=3, max_length=3, description="Position [x, y, z] (m)"
    )
    vessel: str | None = Field(
        default=None, description="Name of the host vessel or buoy in generic (fairlead only)"
    )

    @field_validator("position")
    @classmethod
    def validate_position(cls, v: list[float]) -> list[float]:
        if len(v) != 3:
            raise ValueError(f"Position must have 3 components, got {len(v)}")
        return v

    @model_validator(mode="after")
    def validate_fairlead_vessel(self) -> "MooringEndpoint":
        """Fairlead endpoints require a host name."""
        if self.type == "fairlead" and not self.vessel:
            raise ValueError("Fairlead endpoint requires 'vessel' field")
        return self

    @model_validator(mode="after")
    def validate_anchor_datum(self) -> "MooringEndpoint":
        """A mooring ``anchor`` z is global (OrcaFlex ``Fixed``), so it must be finite.

        Its level against the water surface and the seabed is checked by
        ``ProjectInputSpec``, which knows ``WaterSurfaceZ`` and the seabed
        (#3988). A height above the seabed is the riser convention instead.
        """
        if self.type == "anchor" and not all(math.isfinite(v) for v in self.position):
            raise ValueError("Mooring anchor coordinates must be finite")
        return self


class MooringAttachment(BaseModel):
    """Clump weight or submerged buoy attached to a mooring line (#3975).

    Attributes:
        clump_type: Name of a ``MooringSystem.clump_types`` entry. A clump
            type whose displaced mass exceeds its mass acts as a buoy.
        arc_length: Attachment position measured from the anchor (End A) (m).
    """

    clump_type: str = Field(..., min_length=1, description="Clump type name")
    arc_length: float = Field(..., ge=0, description="Arc length from anchor (m)")


class MooringLine(BaseModel):
    """Complete mooring line definition.

    Attributes:
        name: Unique line name.
        segments: Ordered list of segments (anchor to fairlead).
        anchor: Anchor endpoint.
        fairlead: Fairlead endpoint.
        pretension: Target pretension (kN). Creates a winch if set.
        lay_azimuth: Line lay azimuth (deg).
    """

    name: str = Field(..., min_length=1, description="Line name")
    segments: list[MooringSegment] = Field(..., min_length=1, description="Segments (anchor to fairlead)")
    anchor: MooringEndpoint = Field(..., description="Anchor endpoint")
    fairlead: MooringEndpoint = Field(..., description="Fairlead endpoint")
    line_end_position: list[float] | None = Field(
        default=None, min_length=3, max_length=3,
        description="Initial global XYZ (m) of free End B; required when pretension is set",
    )
    pretension: float | None = Field(default=None, gt=0, description="Target pretension (kN)")
    lay_azimuth: float | None = Field(default=None, ge=0, lt=360, description="Lay azimuth (deg)")
    attachments: list[MooringAttachment] = Field(
        default_factory=list, description="Clump weights and buoys along the line"
    )

    @model_validator(mode="after")
    def validate_pretension_position(self) -> "MooringLine":
        """Pretension winches require a global position for free End B."""
        if self.pretension is not None and self.line_end_position is None:
            raise ValueError(
                f"Line '{self.name}': pretension requires global line_end_position"
            )
        return self

    @model_validator(mode="after")
    def validate_endpoints(self) -> "MooringLine":
        """Validate anchor is anchor type and fairlead is fairlead type."""
        if self.anchor.type != "anchor" and self.anchor.type != "fixed":
            raise ValueError(f"Anchor endpoint must be 'anchor' or 'fixed', got '{self.anchor.type}'")
        if self.fairlead.type != "fairlead":
            raise ValueError(f"Fairlead endpoint must be 'fairlead', got '{self.fairlead.type}'")
        return self

    @model_validator(mode="after")
    def validate_attachments_on_line(self) -> "MooringLine":
        """Attachments must lie on the line."""
        total = self.get_total_length()
        for att in self.attachments:
            if att.arc_length > total + 1e-9:
                raise ValueError(
                    f"Line '{self.name}' attachment at {att.arc_length} m lies "
                    f"beyond the line length {total} m"
                )
        return self

    def get_total_length(self) -> float:
        """Calculate total line length from segments."""
        return sum(s.length for s in self.segments)


class MooringSystem(BaseModel):
    """Complete mooring system specification.

    Attributes:
        lines: List of mooring lines.
    """

    lines: list[MooringLine] = Field(..., min_length=1, description="Mooring lines")
    clump_types: list[ClumpType] = Field(
        default_factory=list, description="Clump weight and buoy types for attachments"
    )

    @model_validator(mode="after")
    def validate_unique_names(self) -> "MooringSystem":
        """Validate all line names are unique."""
        names = [line.name for line in self.lines]
        if len(names) != len(set(names)):
            dupes = [n for n in names if names.count(n) > 1]
            raise ValueError(f"Duplicate line names: {set(dupes)}")
        return self

    @model_validator(mode="after")
    def validate_clump_types(self) -> "MooringSystem":
        """Clump type names are unique and every attachment references one."""
        names = [ct.name for ct in self.clump_types]
        if len(names) != len(set(names)):
            raise ValueError(f"Duplicate clump type names: {names}")
        for line in self.lines:
            for att in line.attachments:
                if att.clump_type not in names:
                    raise ValueError(
                        f"Line '{line.name}' references unknown clump_type "
                        f"'{att.clump_type}'. Available: {names}"
                    )
        return self
