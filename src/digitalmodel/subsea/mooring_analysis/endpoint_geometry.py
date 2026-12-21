"""Mooring line endpoint coordinates and straight fairlead-to-anchor chord.

Method from a legacy engineering workbook: x = x_f + span*cos(bearing),
y = y_f + span*sin(bearing), reusing ``dynmoor.anchor_position`` (which is
unit-agnostic despite its field names). Bearings are in degrees from +x towards
+y. Optional reflections negate the translated anchor x or y. The chord is the
Euclidean distance from the fairlead to the (possibly reflected) anchor.
Lengths are in m.

No standard is stated in the source for this geometry. Limits: straight-chord
geometry only; not a catenary length, tension or pretension solution. Datum,
axis orientation, reflections and anchor elevation are caller inputs.
"""

from __future__ import annotations

from dataclasses import dataclass, fields
from math import dist, isfinite

from digitalmodel.subsea.mooring_analysis.dynmoor import DynmoorLine, anchor_position


@dataclass(frozen=True)
class EndpointInput:
    fairlead_x_m: float
    fairlead_y_m: float
    fairlead_z_m: float
    horizontal_span_m: float
    bearing_deg: float
    anchor_z_m: float
    reflect_x: bool
    reflect_y: bool


@dataclass(frozen=True)
class EndpointResult:
    anchor_x_m: float
    anchor_y_m: float
    anchor_z_m: float
    chord_length_m: float


def mooring_endpoint_geometry(data: EndpointInput) -> EndpointResult:
    """Return the anchor coordinates and the straight chord from the fairlead."""
    for f in fields(data):
        value = getattr(data, f.name)
        if f.name.startswith("reflect_"):
            if not isinstance(value, bool):
                raise ValueError(f"{f.name} must be a bool")
        elif isinstance(value, bool) or not isinstance(value, (int, float)) or not isfinite(value):
            raise ValueError(f"{f.name} must be a finite number")
    if data.horizontal_span_m < 0:
        raise ValueError("horizontal_span_m must be nonnegative")
    line = DynmoorLine(line_type=1, fairlead_x_ft=0.0, fairlead_y_ft=0.0,
                       angle_deg=data.bearing_deg, pretension_percent=0.0)
    dx, dy = anchor_position(line, data.horizontal_span_m)
    x, y = data.fairlead_x_m + dx, data.fairlead_y_m + dy
    x, y = (-x if data.reflect_x else x), (-y if data.reflect_y else y)
    chord = dist((data.fairlead_x_m, data.fairlead_y_m, data.fairlead_z_m), (x, y, data.anchor_z_m))
    return EndpointResult(x, y, data.anchor_z_m, chord)
