"""Input validation for the pipeline defect screen (inches/psi)."""

from collections.abc import Mapping, Sequence

import numpy as np

from digitalmodel.common.validate import finite_values


def _positive_value(inputs, key):
    value = inputs.get(key)
    if not isinstance(value, (int, float)) or isinstance(value, bool):
        raise ValueError(f"{key} must be a number")
    if not np.isfinite(value) or value <= 0:
        raise ValueError(f"{key} must be finite and positive")


def _measurement_array(inputs, key):
    """Read finite real inch measurements from an array or non-text sequence.

    The caller checks the grid shape, wall bounds and axial station order.
    """
    if key not in inputs:
        raise ValueError(f"Missing measurement field: {key}")
    values = inputs[key]
    if isinstance(values, np.ndarray):
        return finite_values(key, values)
    text_or_buffer = (str, bytes, bytearray, memoryview)
    if not isinstance(values, Sequence) or isinstance(values, text_or_buffer):
        raise ValueError(f"{key} requires a sequence of measurements")
    # finite_values inspects lists before NumPy can drop row or cell masks.
    # Snapshot rolling sequences, keeping masked arrays intact at either level.
    values = list(values)
    if key == "grid":
        for index, row in enumerate(values):
            if isinstance(row, np.ndarray):
                continue
            if not isinstance(row, Sequence) or isinstance(row, text_or_buffer):
                raise ValueError("grid requires rows of measurements")
            values[index] = list(row)
    return finite_values(key, values)


def validate(inputs):
    if not isinstance(inputs, Mapping):
        raise ValueError("inputs must be a mapping")
    if not isinstance(inputs.get("length_confirmed", False), bool):
        raise ValueError("length_confirmed must be a boolean")
    keys = (
        "nominal_od_in",
        "nominal_wt_in",
        "smys_psi",
        "smts_psi",
        "design_pressure_psi",
        "axial_stress_psi",
        "circumferential_width_in",
        "safety_factor",
        "usage_factor",
        "axial_design_factor",
    )
    f2 = inputs.get("usage_factor")
    if (
        isinstance(f2, bool)
        or not isinstance(f2, (int, float))
        or not np.isfinite(f2)
        or not 0 < f2 <= 1
    ):
        raise ValueError(
            "usage_factor (operational usage factor F2) must be finite and in (0, 1]"
        )
    for key in keys:
        _positive_value(inputs, key)
    if not isinstance(inputs.get("component_id"), str) or not inputs["component_id"]:
        raise ValueError("component_id must be a nonempty string")
    if inputs["safety_factor"] < 1 or inputs["axial_design_factor"] > 1:
        raise ValueError("safety_factor >= 1 and design factors <= 1 required")
    t, diameter = inputs["nominal_wt_in"], inputs["nominal_od_in"]
    if t >= diameter / 2 or inputs["smts_psi"] < inputs["smys_psi"]:
        raise ValueError("Invalid pipe geometry or tensile strength below yield")
    grid = _measurement_array(inputs, "grid")
    positions = _measurement_array(inputs, "axial_positions_in")
    if (
        grid.ndim != 2
        or grid.shape[0] < 2
        or grid.shape[1] < 1
        or positions.shape != (grid.shape[0],)
    ):
        raise ValueError("A rectangular axial-by-circumferential grid is required")
    if (
        not np.isfinite(grid).all()
        or not np.isfinite(positions).all()
        or np.any(np.diff(positions) <= 0)
        or np.any(grid < 0)
        or np.any(grid > t)
    ):
        raise ValueError("Finite ordered positions and thickness in [0, t] required")
    return positions, grid, t - grid
