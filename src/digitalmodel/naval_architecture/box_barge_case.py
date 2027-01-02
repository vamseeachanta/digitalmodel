"""One YAML input for the box barge slice 1 calculation and slice 2 shell model (#9477).

A case holds the box dimensions, plate thicknesses, steel, flat-bar
longitudinals and frames, the weight strips (t/m, weight only), the water
density and the wave height and length. The same case gives:

- ``wave_bending(case)``: the slice 1 shear and bending of
  ``box_barge_wave_bending`` for ``still``, ``hogging`` or ``sagging``;
- ``shell_input(case)``: the slice 2 ``BoxBargeShellInput``, whose load
  strips are the balanced weight and buoyancy pieces of
  ``box_barge_wave_load_strips`` for the same case.

Keys are the field names of this module's ``BoxBargeCase`` plus
``weight_strips``, ``longitudinals`` and ``frames`` as lists of mappings.
A deck or bottom longitudinal has ``plate``; a side longitudinal has ``side``.
Every value is the user's: nothing is defaulted except empty member lists
and the two offset switches (False, concentric members). Unknown keys are
refused so that a misspelt value cannot fall back silently.
"""

from __future__ import annotations

from dataclasses import dataclass, fields
from math import isfinite
from pathlib import Path
from typing import Any, Mapping

import yaml

from .box_barge_shell_model import (
    BoxBargeShellInput,
    FlatBarLongitudinal,
    FlatBarTransverseFrame,
    SideFlatBarLongitudinal,
)
from .box_barge_wave_bending import (
    WeightStrip,
    box_barge_wave_bending,
    box_barge_wave_load_strips,
)
from .hull_girder_screening import StillWaterResult

CASES = ("still", "hogging", "sagging")


@dataclass(frozen=True)
class BoxBargeCase:
    """Slice 1 and slice 2 inputs of one box barge, SI units with E in GPa."""

    length_m: float
    breadth_m: float
    depth_m: float
    deck_thickness_m: float
    bottom_thickness_m: float
    side_thickness_m: float
    end_bulkhead_thickness_m: float
    youngs_modulus_gpa: float
    poissons_ratio: float
    water_density_t_m3: float
    wave_height_m: float
    wave_length_m: float
    weight_strips: tuple[WeightStrip, ...]
    longitudinals: tuple[FlatBarLongitudinal | SideFlatBarLongitudinal, ...] = ()
    frames: tuple[FlatBarTransverseFrame, ...] = ()
    offset_longitudinals: bool = False
    offset_frames: bool = False

    def __post_init__(self) -> None:
        if not self.weight_strips:
            raise ValueError("weight_strips needs at least one strip")
        end = self.weight_strips[-1].x_end_m
        if not (isfinite(end) and abs(end - self.length_m) <= 1e-9 * self.length_m):
            raise ValueError("the last weight strip must end at length_m")

    def wave_bending(self, case: str) -> StillWaterResult:
        """Slice 1: shear and bending in still water or poised on the wave."""
        _check_case(case)
        return box_barge_wave_bending(
            self.weight_strips, breadth_m=self.breadth_m, depth_m=self.depth_m,
            water_density_t_m3=self.water_density_t_m3,
            wave_height_m=self.wave_height_m, wave_length_m=self.wave_length_m,
            case=case,
        )

    def shell_input(self, case: str, pieces_per_strip: int = 20) -> BoxBargeShellInput:
        """Slice 2: the shell model input with the balanced strips of ``case``."""
        _check_case(case)
        strips = box_barge_wave_load_strips(
            self.weight_strips, breadth_m=self.breadth_m, depth_m=self.depth_m,
            water_density_t_m3=self.water_density_t_m3,
            wave_height_m=self.wave_height_m, wave_length_m=self.wave_length_m,
            case=case, pieces_per_strip=pieces_per_strip,
        )
        return BoxBargeShellInput(
            length_m=self.length_m, breadth_m=self.breadth_m, depth_m=self.depth_m,
            deck_thickness_m=self.deck_thickness_m,
            bottom_thickness_m=self.bottom_thickness_m,
            side_thickness_m=self.side_thickness_m,
            end_bulkhead_thickness_m=self.end_bulkhead_thickness_m,
            youngs_modulus_pa=self.youngs_modulus_gpa * 1e9,
            poissons_ratio=self.poissons_ratio,
            strips=strips,
            longitudinals=self.longitudinals,
            frames=self.frames,
            offset_longitudinals=self.offset_longitudinals,
            offset_frames=self.offset_frames,
        )


def _check_case(case: str) -> None:
    if case not in CASES:
        raise ValueError(f"case must be one of {CASES}")


def _member(kind: str, row: Mapping[str, Any], cls, required: tuple[str, ...]):
    if not isinstance(row, Mapping):
        raise ValueError(f"each {kind} must be a mapping")
    unknown = set(row) - set(required)
    missing = [k for k in required if k not in row]
    if unknown or missing:
        raise ValueError(
            f"{kind} keys must be {required}; unknown {sorted(unknown)}, missing {missing}")
    values = [row[k] if isinstance(row[k], str) else float(row[k]) for k in required]
    return cls(*values)


def _longitudinal(row: Mapping[str, Any]):
    if isinstance(row, Mapping) and "side" in row:
        return _member("side longitudinal", row, SideFlatBarLongitudinal,
                       ("side", "z_m", "height_m", "thickness_m"))
    return _member("longitudinal", row, FlatBarLongitudinal,
                   ("plate", "y_m", "height_m", "thickness_m"))


def box_barge_case_from_mapping(data: Mapping[str, Any]) -> BoxBargeCase:
    """Build a case from a mapping (a parsed YAML document); refuse unknown or missing keys."""
    if not isinstance(data, Mapping):
        raise ValueError("a box barge case must be a mapping")
    spec = {f.name: f for f in fields(BoxBargeCase)}
    unknown = sorted(set(data) - set(spec))
    if unknown:
        raise ValueError(f"unknown keys: {unknown}")
    optional = {"longitudinals", "frames", "offset_longitudinals", "offset_frames"}
    missing = [name for name in spec if name not in data and name not in optional]
    if missing:
        raise ValueError(f"missing keys (no defaults): {missing}")

    kwargs: dict[str, Any] = {}
    for name in spec:
        if name not in data:
            continue
        value = data[name]
        if name == "weight_strips":
            kwargs[name] = tuple(
                _member("weight strip", row, WeightStrip, ("x_end_m", "weight_t_per_m"))
                for row in value)
        elif name == "longitudinals":
            kwargs[name] = tuple(_longitudinal(row) for row in value)
        elif name == "frames":
            kwargs[name] = tuple(
                _member("frame", row, FlatBarTransverseFrame,
                        ("x_m", "height_m", "thickness_m"))
                for row in value)
        elif name in ("offset_longitudinals", "offset_frames"):
            if type(value) is not bool:
                raise ValueError(f"{name} must be true or false")
            kwargs[name] = value
        else:
            if isinstance(value, bool) or not isinstance(value, (int, float)):
                raise ValueError(f"{name} must be a number")
            kwargs[name] = float(value)
    return BoxBargeCase(**kwargs)


def load_box_barge_case(path: str | Path) -> BoxBargeCase:
    """Read one box barge case from a YAML file."""
    with open(path, encoding="utf-8") as handle:
        return box_barge_case_from_mapping(yaml.safe_load(handle))
