"""
ABOUTME: Hull profile schema defining hull shapes as line profiles (waterlines,
sections, profiles) -- the naval architecture source of truth for hull geometry.

Uses Pydantic v2 BaseModel to define:
- HullType: enumeration of standard hull forms
- HullStation: a single cross-section defined by waterline offsets (z, y pairs)
- HullProfile: complete hull definition with principal dimensions, stations,
  and optional hydrostatic properties

Supports YAML serialization/deserialization for catalog storage.
"""

from __future__ import annotations

from enum import Enum
from pathlib import Path
from typing import Annotated, Optional

import numpy as np
import yaml
from pydantic import (
    BaseModel,
    BeforeValidator,
    ConfigDict,
    Field,
    SerializerFunctionWrapHandler,
    field_validator,
    model_serializer,
    model_validator,
)

from digitalmodel.common.validate import in_range


# ---------------------------------------------------------------------------
# Enumerations
# ---------------------------------------------------------------------------


def _numeric_input(value):
    if isinstance(value, (bool, np.bool_)):
        raise ValueError("Boolean is not a hull measurement")
    return value


Measurement = Annotated[float, BeforeValidator(_numeric_input)]


class HullType(str, Enum):
    """Standard hull form types."""

    TANKER = "tanker"
    SEMI_PONTOON = "semi_pontoon"
    BARGE = "barge"
    SHIP = "ship"
    SPAR = "spar"
    CYLINDER = "cylinder"
    SPHERE = "sphere"
    ELLIPSOID = "ellipsoid"
    FPSO = "fpso"
    LNGC = "lngc"
    TLP = "tlp"
    LID = "lid"
    CUSTOM = "custom"


# ---------------------------------------------------------------------------
# Sub-models
# ---------------------------------------------------------------------------


class HullStation(BaseModel):
    """A single hull cross-section at a longitudinal position.

    Each station is defined by its x-position along the hull (measured from
    the aft perpendicular) and a list of waterline offsets. Each offset is a
    (z, y) pair where:

    - **z** is the vertical position measured from the keel upward
      (keel-up convention: z=0 at keel, z=draft at the design waterline,
      z=depth at the deck). Both z and y values must be non-negative.
    - **y** is the half-breadth (distance from centreline) at that z.
    """

    model_config = ConfigDict(allow_inf_nan=False)

    x_position: Measurement = Field(
        ...,
        description="Longitudinal position in meters (from aft perpendicular)",
    )
    waterline_offsets: list[tuple[Measurement, Measurement]] = Field(
        ...,
        description=(
            "List of (z, y) pairs: z = vertical position from keel "
            "(keel-up, z=0 at keel), y = half-breadth"
        ),
    )

    @field_validator("waterline_offsets")
    @classmethod
    def validate_offsets(
        cls, v: list[tuple[float, float]]
    ) -> list[tuple[float, float]]:
        """Validate waterline offsets are non-empty with non-negative values."""
        if len(v) == 0:
            raise ValueError(
                "waterline_offsets must contain at least one (z, y) pair"
            )
        for i, (z, y) in enumerate(v):
            if z < 0:
                raise ValueError(
                    f"waterline_offsets[{i}]: z value must be non-negative "
                    f"(keel-up convention, z=0 at keel), got z={z}"
                )
            if y < 0:
                raise ValueError(
                    f"waterline_offsets[{i}]: half-breadth y must be "
                    f"non-negative, got y={y}"
                )
        return v


class HullProfile(BaseModel):
    """Complete hull profile definition.

    Captures the hull geometry as a set of cross-sectional stations, together
    with principal dimensions and optional hydrostatic properties.
    Every number must be finite (HL-12).
    """

    model_config = ConfigDict(allow_inf_nan=False)

    name: str = Field(..., description="Hull profile identifier")
    hull_type: HullType = Field(..., description="Hull form classification")
    stations: list[HullStation] = Field(
        ...,
        description="Cross-sectional stations defining the hull shape",
    )
    length_bp: Measurement = Field(
        ...,
        gt=0,
        description="Length between perpendiculars in meters",
    )
    beam: Measurement = Field(
        ...,
        gt=0,
        description="Moulded beam (full breadth) in meters",
    )
    draft: Measurement = Field(
        ...,
        gt=0,
        description="Design draft in meters",
    )
    depth: Measurement = Field(
        ...,
        gt=0,
        description="Moulded depth in meters",
    )
    source: str = Field(
        ...,
        description="Data source or reference for this hull profile",
    )

    # Optional fields
    deck_profile: Optional[list[tuple[Measurement, Measurement]]] = Field(
        None,
        description="Deck edge profile as (x, y) pairs",
    )
    keel_profile: Optional[list[tuple[Measurement, Measurement]]] = Field(
        None,
        description="Keel profile as (x, z) pairs",
    )
    block_coefficient: Optional[Measurement] = Field(
        None,
        description="Block coefficient Cb (0 < Cb <= 1)",
    )
    midship_coefficient: Optional[float] = Field(
        None, gt=0, le=1,
        description="Independent midship area divided by beam and draft (0 < Cm <= 1)",
    )
    displacement: Optional[Measurement] = Field(
        None,
        gt=0,
        description="Displacement in tonnes",
    )

    @field_validator("midship_coefficient", mode="before")
    @classmethod
    def validate_midship_coefficient(cls, value: object) -> float:
        """Omit Cm for inference. A supplied Cm must be real and in (0, 1]."""
        try:
            return in_range("midship_coefficient", value, 0, 1, low_inclusive=False)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @model_serializer(mode="wrap")
    def _serialize_profile(self, handler: SerializerFunctionWrapHandler):
        """Keep an omitted Cm absent on every Pydantic 2.x round trip."""
        data = handler(self)
        if self.midship_coefficient is None:
            data.pop("midship_coefficient", None)
        return data

    @field_validator("stations")
    @classmethod
    def validate_minimum_stations(
        cls, v: list[HullStation]
    ) -> list[HullStation]:
        if len(v) < 2:
            raise ValueError(
                "At least two stations are required to define a hull profile"
            )
        return v

    @field_validator("block_coefficient")
    @classmethod
    def validate_block_coefficient(
        cls, v: Optional[float]
    ) -> Optional[float]:
        if v is not None and (v <= 0 or v > 1.0):
            raise ValueError(
                f"block_coefficient must be in range (0, 1], got {v}"
            )
        return v

    @model_validator(mode="after")
    def validate_stations_within_dimensions(self) -> "HullProfile":
        """Cross-validate station geometry against principal dimensions.

        Checks (with tolerances to accommodate real hull data):
        - Station x_positions are within [0, length_bp] (1% tolerance)
        - Station half-breadths do not exceed beam/2 (5% tolerance)
        - Station z values do not exceed depth (5% tolerance)
        - The design draft does not exceed the depth
        - Every station has offsets up to the design draft (HL-22)
        """
        if self.draft > self.depth * (1.0 + 1e-9):
            raise ValueError(
                f"draft {self.draft} exceeds the moulded depth {self.depth}"
            )
        # The mesh and surface builders hold the top half-breadth constant above
        # the last offset, so a short station gives an invented hull side.
        short = [
            station.x_position
            for station in self.stations
            if max(z for z, _ in station.waterline_offsets) < self.draft * (1.0 - 1e-9)
        ]
        if short:
            raise ValueError(
                f"draft {self.draft} is above the highest offset of the station(s) "
                f"at x={short}; offsets must reach the design draft"
            )
        length_tol = 0.01 * self.length_bp
        half_beam = self.beam / 2.0
        beam_tol = 0.05 * half_beam
        depth_tol = 0.05 * self.depth

        for station in self.stations:
            if station.x_position < -length_tol:
                raise ValueError(
                    f"Station x_position {station.x_position} is below "
                    f"0 - 1% tolerance ({-length_tol:.3f})"
                )
            if station.x_position > self.length_bp + length_tol:
                raise ValueError(
                    f"Station x_position {station.x_position} exceeds "
                    f"length_bp {self.length_bp} + 1% tolerance "
                    f"({self.length_bp + length_tol:.3f})"
                )
            for z, y in station.waterline_offsets:
                if y > half_beam + beam_tol:
                    raise ValueError(
                        f"Station at x={station.x_position}: "
                        f"half-breadth {y} exceeds beam/2 "
                        f"({half_beam}) + 5% tolerance "
                        f"({half_beam + beam_tol:.3f})"
                    )
                if z > self.depth + depth_tol:
                    raise ValueError(
                        f"Station at x={station.x_position}: "
                        f"z value {z} exceeds depth "
                        f"({self.depth}) + 5% tolerance "
                        f"({self.depth + depth_tol:.3f})"
                    )
        return self

    # ----- YAML serialization -----

    def to_yaml_dict(self) -> dict:
        """Serialize to a plain dict suitable for YAML output.

        Enum values are converted to strings and tuples to lists so that
        the result round-trips cleanly through ``yaml.safe_load``.
        """
        data: dict = {
            "name": self.name,
            "hull_type": self.hull_type.value,
            "stations": [
                {
                    "x_position": s.x_position,
                    "waterline_offsets": [
                        list(pair) for pair in s.waterline_offsets
                    ],
                }
                for s in self.stations
            ],
            "length_bp": self.length_bp,
            "beam": self.beam,
            "draft": self.draft,
            "depth": self.depth,
            "source": self.source,
        }
        if self.deck_profile is not None:
            data["deck_profile"] = [list(p) for p in self.deck_profile]
        if self.keel_profile is not None:
            data["keel_profile"] = [list(p) for p in self.keel_profile]
        if self.block_coefficient is not None:
            data["block_coefficient"] = self.block_coefficient
        if self.midship_coefficient is not None:
            data["midship_coefficient"] = self.midship_coefficient
        if self.displacement is not None:
            data["displacement"] = self.displacement
        return data

    @classmethod
    def from_yaml_dict(cls, data: dict) -> HullProfile:
        """Deserialize from a plain dict (e.g. from ``yaml.safe_load``).

        Converts list pairs back to tuples for waterline offsets and
        string hull types back to enums.
        """
        stations = [
            HullStation(
                x_position=s["x_position"],
                waterline_offsets=[
                    tuple(pair) for pair in s["waterline_offsets"]
                ],
            )
            for s in data["stations"]
        ]
        kwargs: dict = {
            "name": data["name"],
            "hull_type": HullType(data["hull_type"]),
            "stations": stations,
            "length_bp": data["length_bp"],
            "beam": data["beam"],
            "draft": data["draft"],
            "depth": data["depth"],
            "source": data["source"],
        }
        if "deck_profile" in data:
            kwargs["deck_profile"] = [
                tuple(p) for p in data["deck_profile"]
            ]
        if "keel_profile" in data:
            kwargs["keel_profile"] = [
                tuple(p) for p in data["keel_profile"]
            ]
        if "block_coefficient" in data:
            kwargs["block_coefficient"] = data["block_coefficient"]
        if "midship_coefficient" in data:
            kwargs["midship_coefficient"] = data["midship_coefficient"]
        if "displacement" in data:
            kwargs["displacement"] = data["displacement"]
        return cls(**kwargs)

    def save_yaml(self, path: str | Path) -> Path:
        """Save this hull profile to a YAML file."""
        path = Path(path)
        with open(path, "w") as f:
            yaml.dump(
                self.to_yaml_dict(),
                f,
                default_flow_style=False,
                sort_keys=False,
            )
        return path

    @classmethod
    def load_yaml(cls, path: str | Path) -> HullProfile:
        """Load a hull profile from a YAML file.

        Raises:
            FileNotFoundError: If the file does not exist.
        """
        path = Path(path)
        if not path.exists():
            raise FileNotFoundError(f"Hull profile file not found: {path}")
        with open(path) as f:
            data = yaml.safe_load(f)
        return cls.from_yaml_dict(data)


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

__all__ = [
    "HullType",
    "HullStation",
    "HullProfile",
]
