"""Input validation for the pipeline defect screen (inches/psi)."""

from collections.abc import Mapping

import numpy as np

from digitalmodel.common.validate import finite_values, in_range, non_negative_values, positive

POSITIVE_FIELDS = (
    "nominal_od_in",
    "nominal_wt_in",
    "smys_psi",
    "smts_psi",
    "design_pressure_psi",
    "axial_stress_psi",
    "circumferential_width_in",
    "safety_factor",
    "axial_design_factor",
)


def validate(inputs):
    """Check a named UT grid in inches and psi, with optional boolean length confirmation.

    Pipe dimensions, strengths, demands and factors are positive finite scalars.
    The safety factor is at least one. Usage and axial design factors are at
    most one. The bore is positive and tensile strength is at least yield.
    Thickness is in [0, nominal wall] at strictly increasing finite axial positions.
    Each row of the rectangular grid has at least one station, with two or more rows.
    """
    if not isinstance(inputs, Mapping):
        raise ValueError("inputs must be a mapping")
    if not isinstance(inputs.get("length_confirmed", False), bool):
        raise ValueError("length_confirmed must be a boolean")
    try:
        in_range("usage_factor (operational usage factor F2)", inputs.get("usage_factor"),
                 0, 1, low_inclusive=False)
        values = {key: positive(key, inputs.get(key)) for key in POSITIVE_FIELDS}
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if not isinstance(inputs.get("component_id"), str) or not inputs["component_id"]:
        raise ValueError("component_id must be a nonempty string")
    if values["safety_factor"] < 1 or values["axial_design_factor"] > 1:
        raise ValueError("safety_factor >= 1 and design factors <= 1 required")
    t, diameter = values["nominal_wt_in"], values["nominal_od_in"]
    if t >= diameter / 2 or values["smts_psi"] < values["smys_psi"]:
        raise ValueError("Invalid pipe geometry or tensile strength below yield")
    grid = non_negative_values("grid", inputs.get("grid"))
    positions = finite_values("axial_positions_in", inputs.get("axial_positions_in"))
    if (
        grid.ndim != 2
        or grid.shape[0] < 2
        or grid.shape[1] < 1
        or positions.shape != (grid.shape[0],)
    ):
        raise ValueError("A rectangular axial-by-circumferential grid is required")
    if np.any(np.diff(positions) <= 0) or np.any(grid > t):
        raise ValueError("Finite ordered positions and thickness in [0, t] required")
    return positions, grid, t - grid
