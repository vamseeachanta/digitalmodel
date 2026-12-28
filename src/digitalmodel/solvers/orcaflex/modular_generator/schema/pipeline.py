"""Pipeline models for pipe definition, coatings, and segmentation."""

from __future__ import annotations

import math

from pydantic import BaseModel, Field, field_validator, model_validator

from digitalmodel.common import validate

from ._numbers import Measurement


def _checked(check, name: str, value: object, *args: object) -> float:
    """Run a ``digitalmodel.common.validate`` check before Pydantic coerces.

    Pydantic's lax mode reads ``True`` as 1, ``"1.5"`` as 1.5 and accepts
    infinity; the check refuses those (#8387 after-merge read). Its
    ``TypeError`` is raised as ``ValueError`` so the caller sees a
    ``ValidationError``.
    """
    try:
        return check(name, value, *args)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


class Dimensions(BaseModel):
    """
    Pipeline cross-section dimensions.

    Attributes:
        outer_diameter: Pipe outer diameter (m).
        wall_thickness: Pipe wall thickness (m).
    """

    outer_diameter: Measurement = Field(..., gt=0, description="Outer diameter (m)")
    wall_thickness: Measurement = Field(..., gt=0, description="Wall thickness (m)")

    @model_validator(mode="after")
    def validate_wall_thickness_ratio(self) -> "Dimensions":
        """
        Validate wall thickness is less than half the outer diameter.

        This is a physical constraint: wall thickness cannot exceed the radius.
        """
        if self.wall_thickness >= self.outer_diameter / 2:
            raise ValueError(
                f"Wall thickness ({self.wall_thickness}m) must be less than half "
                f"the outer diameter ({self.outer_diameter / 2}m). "
                f"Current ratio: {self.wall_thickness / self.outer_diameter:.2%}"
            )
        return self


class Coating(BaseModel):
    """
    Single coating layer definition (corrosion coating or weight coating).

    Attributes:
        thickness: Coating thickness (m).
        density: Coating density (te/m3).
        name: Optional coating identifier for weight coatings.
    """

    thickness: Measurement = Field(..., gt=0, description="Coating thickness (m)")
    density: Measurement = Field(..., gt=0, description="Coating density (te/m3)")
    name: str | None = Field(default=None, description="Coating identifier")

    @property
    def weight_name(self) -> str:
        return self.name or f"CWC{int(self.thickness * 1000)}"

    @field_validator("thickness")
    @classmethod
    def validate_thickness(cls, v: float) -> float:
        """Validate coating thickness is reasonable."""
        if v > 0.5:
            raise ValueError(
                f"Coating thickness {v}m exceeds maximum reasonable value of 0.5m"
            )
        return v

    @field_validator("density")
    @classmethod
    def validate_density(cls, v: float) -> float:
        """Validate coating density is physically reasonable."""
        if v < 0.5 or v > 8:
            raise ValueError(
                f"Coating density {v} te/m3 outside typical range [0.5, 8] te/m3"
            )
        return v


class Coatings(BaseModel):
    """
    Pipeline coating system including corrosion protection and weight coatings.

    Attributes:
        corrosion: Anti-corrosion coating (e.g., FBE, 3LPE).
        weight: List of weight coatings (e.g., concrete weight coatings).
    """

    corrosion: Coating = Field(..., description="Corrosion coating layer")
    weight: list[Coating] = Field(
        default_factory=list, description="Weight coating layers"
    )

    @field_validator("weight")
    @classmethod
    def unique_weights(cls, layers: list[Coating]) -> list[Coating]:
        names = set()
        for layer in layers:
            if layer.weight_name in names:
                raise ValueError(f"duplicate weight coating {layer.weight_name!r}")
            names.add(layer.weight_name)
        return layers


class Segment(BaseModel):
    """
    Pipeline segment definition for sectioned pipelines.

    A segment gives its mesh by a target segment length or by a segment count,
    not both, as an OrcaFlex line section does (a tensioner slider section of
    one segment, #7300).

    Attributes:
        type: Segment type identifier (e.g., 'X65+coating+CWC120').
        length: Total length of this segment (m).
        segment_length: OrcaFlex mesh target segment length (m).
        number_of_segments: OrcaFlex segment count of this section.
        start_arc_length: Optional explicit start position (m from End A).
    """

    type: str = Field(..., min_length=1, description="Segment type identifier")
    length: float = Field(..., gt=0, description="Total segment length (m)")
    segment_length: float | None = Field(
        default=None, gt=0, description="Mesh target segment length (m)"
    )
    number_of_segments: int | None = Field(
        default=None, ge=1, description="Mesh segment count"
    )
    start_arc_length: float | None = Field(
        default=None, ge=0, description="Start position from End A (m)"
    )

    @field_validator("length", "segment_length", mode="before")
    @classmethod
    def require_finite_positive(cls, v: object, info) -> float | None:
        """Lengths are finite positive reals; a mesh target may be None (not given)."""
        if v is None and info.field_name == "segment_length":
            return v
        return _checked(validate.positive, info.field_name, v)

    @field_validator("start_arc_length", mode="before")
    @classmethod
    def require_finite_non_negative(cls, v: object) -> float | None:
        """Start position is a finite real >= 0, or None (not given)."""
        if v is None:
            return v
        return _checked(validate.non_negative, "start_arc_length", v)

    @field_validator("number_of_segments", mode="before")
    @classmethod
    def require_whole_count(cls, v: object) -> int | None:
        """Segment count is a whole real >= 1 (np.int64 included), or None (not given)."""
        if v is None:
            return v
        count = _checked(validate.positive, "number_of_segments", v)
        if not count.is_integer():
            raise ValueError(f"number_of_segments must be a whole number, got {v!r}")
        return int(count)

    @field_validator("length")
    @classmethod
    def validate_length(cls, v: float) -> float:
        """Validate segment length is positive and reasonable."""
        if v > 50000:
            raise ValueError(
                f"Segment length {v}m exceeds maximum reasonable value of 50000m"
            )
        return v

    @field_validator("segment_length")
    @classmethod
    def validate_segment_length(cls, v: float | None) -> float | None:
        """Validate mesh segment length is reasonable."""
        if v is None:
            return v
        if v < 0.1:
            raise ValueError(
                f"Segment length {v}m is too small. Minimum recommended is 0.1m"
            )
        if v > 100:
            raise ValueError(
                f"Segment length {v}m exceeds maximum reasonable value of 100m"
            )
        return v

    @model_validator(mode="after")
    def validate_segment_count(self) -> "Segment":
        """One mesh rule per segment; a target length must not exceed the length."""
        if (self.segment_length is None) == (self.number_of_segments is None):
            raise ValueError(
                "give segment_length or number_of_segments for each segment, not both"
            )
        if self.segment_length is not None and self.length / self.segment_length < 1:
            raise ValueError(
                f"Segment length ({self.segment_length}m) exceeds total length ({self.length}m)"
            )
        return self


class GeneralLineType(BaseModel):
    """
    OrcaFlex General-category line type named by a segment (#7300).

    Used for a section that is not the pipe, such as a tensioner slider.
    Values are in the OrcaFlex SI units of the generated model. The y entries
    of EI, Ca and Cd are written blank (equal to x), as in the source models.

    Attributes:
        name: Line type name; segments reference it by ``type``.
        outer_diameter, inner_diameter: Diameters (m).
        mass_per_length: Mass per unit length (te/m).
        bending_stiffness: EI about x (kN.m2).
        axial_stiffness: EA (kN).
        torsional_stiffness: GJ (kN.m2).
        poissons_ratio: Poisson's ratio.
        drag_coefficient_normal, drag_coefficient_axial: Cd x and z.
        added_mass_coefficient_normal, added_mass_coefficient_axial: Ca x and z.
        seabed_lateral_friction: Seabed lateral friction; None takes the
            spec seabed friction.
    """

    name: str = Field(..., min_length=1)
    outer_diameter: float = Field(..., gt=0)
    inner_diameter: float = Field(..., ge=0)
    mass_per_length: float = Field(..., gt=0)
    bending_stiffness: float = Field(..., ge=0)
    axial_stiffness: float = Field(..., gt=0)
    torsional_stiffness: float = Field(..., ge=0)
    poissons_ratio: float = Field(..., ge=0, le=0.5)
    drag_coefficient_normal: float = Field(..., ge=0)
    drag_coefficient_axial: float = Field(..., ge=0)
    added_mass_coefficient_normal: float = Field(..., ge=0)
    added_mass_coefficient_axial: float = Field(..., ge=0)
    seabed_lateral_friction: float | None = Field(default=None, ge=0)

    @field_validator("outer_diameter", "mass_per_length", "axial_stiffness", mode="before")
    @classmethod
    def require_finite_positive(cls, v: object, info) -> float:
        """Finite real > 0."""
        return _checked(validate.positive, info.field_name, v)

    @field_validator(
        "inner_diameter", "bending_stiffness", "torsional_stiffness",
        "drag_coefficient_normal", "drag_coefficient_axial",
        "added_mass_coefficient_normal", "added_mass_coefficient_axial",
        "seabed_lateral_friction", mode="before",
    )
    @classmethod
    def require_finite_non_negative(cls, v: object, info) -> float | None:
        """Finite real >= 0; seabed friction may be None (takes the seabed value)."""
        if v is None and info.field_name == "seabed_lateral_friction":
            return v
        return _checked(validate.non_negative, info.field_name, v)

    @field_validator("poissons_ratio", mode="before")
    @classmethod
    def require_poisson_in_range(cls, v: object) -> float:
        """Finite real in [0, 0.5]."""
        return _checked(validate.in_range, "poissons_ratio", v, 0.0, 0.5)

    @model_validator(mode="after")
    def validate_diameters(self) -> "GeneralLineType":
        if self.inner_diameter >= self.outer_diameter:
            raise ValueError("inner diameter must be below outer diameter")
        return self


class Pipeline(BaseModel):
    """
    Complete pipeline definition including material, dimensions, and segmentation.

    Attributes:
        name: Pipeline name/identifier for OrcaFlex (e.g., "30'' Line").
        material: Material grade label; API 5L qualification is not validated.
            See docs/domains/orcaflex/generator-standards.md,
            pipeline-grade-label (NOT_EVALUATED).
        dimensions: Cross-section dimensions.
        coatings: Coating system definition.
        segments: List of pipeline segments with varying properties.
        youngs_modulus: Optional override for Young's modulus (kN/m2).
        poissons_ratio: Optional override for Poisson's ratio.
        general_line_types: General-category line types that segments name
            instead of the pipe (e.g. a tensioner slider, #7300).
    """

    name: str = Field(..., min_length=1, description="Pipeline name for OrcaFlex")
    material: str = Field(..., description="Material grade (e.g., X65)")
    dimensions: Dimensions = Field(..., description="Cross-section dimensions")
    coatings: Coatings = Field(..., description="Coating system")
    segments: list[Segment] = Field(
        ..., min_length=1, description="Pipeline segments"
    )
    youngs_modulus: Measurement | None = Field(
        default=None, gt=0, description="Young's modulus override (kN/m2)"
    )
    poissons_ratio: float | None = Field(
        default=None, gt=0, lt=0.5, description="Poisson's ratio override"
    )
    general_line_types: list[GeneralLineType] = Field(
        default_factory=list, description="General-category line types of non-pipe sections"
    )

    @field_validator("segments")
    @classmethod
    def validate_segments(cls, v: list[Segment]) -> list[Segment]:
        """An explicit start must match the section order emitted by LinesBuilder."""
        if not v:
            raise ValueError("At least one segment is required")
        start = 0.0
        for segment in v:
            if segment.start_arc_length is not None and not math.isclose(
                segment.start_arc_length, start, abs_tol=1e-9
            ):
                raise ValueError(f"start_arc_length must equal the preceding length {start} m")
            start += segment.length
        return v

    @model_validator(mode="after")
    def validate_general_line_types(self) -> "Pipeline":
        """General line type names are unique and each is used by a segment."""
        names = [t.name for t in self.general_line_types]
        if len(names) != len(set(names)):
            raise ValueError("general line type names must be unique")
        if set(names) - {s.type for s in self.segments}:
            raise ValueError("each general line type must be used by a segment")
        if all(s.type in names for s in self.segments):
            raise ValueError("at least one segment must be the pipe")
        return self

    def general_line_type_names(self) -> set[str]:
        """Names of the segments' General-category line types."""
        return {t.name for t in self.general_line_types}
