"""
Backward compatibility adapter for legacy catenary API.

Provides the dict-based interface matching legacy catenaryMethods.py.
Force calculations delegate to CatenaryCalculator in
digitalmodel.subsea.catenary_riser.legacy.catenary_equation (E1-E2).

Angle and force-component calculations retain the legacy formulas.
The dict inputs and output keys remain compatible with the legacy API.

Usage:
    from digitalmodel.marine_ops.marine_analysis.catenary.adapter import catenaryEquation

    # Force-based method (legacy API)
    result = catenaryEquation({
        "F": 100000.0,     # Force [N]
        "w": 500.0,        # Weight per length [N/m]
        "d": 100.0,        # Vertical distance [m]
        "X": None,
        "q": None
    })
    # Returns: {"S": ..., "X": ..., "THorizontal": ..., "W": ...}

Author: Digital Model Project
Date: 2025-10-03
"""

from typing import Dict, Any, Optional
import warnings
import math
import numpy as np
from digitalmodel.marine_ops.marine_analysis.catenary.simplified import _finite

# Import modern solvers from catenary.solver module
# (The new catenary module structure will be created later)
try:
    from digitalmodel.marine_ops.marine_analysis.catenary.solver import (
        CatenarySolver,
        CatenaryInput,
        CatenaryResults
    )
    HAS_MODERN_SOLVER = True
except ImportError:
    HAS_MODERN_SOLVER = False
    warnings.warn(
        "Modern CatenarySolver not available. Adapter will use fallback implementation.",
        ImportWarning
    )


def catenaryEquation(data: Dict[str, Any]) -> Dict[str, Any]:
    """
    Legacy API compatibility wrapper.

    Matches signature of digitalmodel.subsea.catenary.catenaryMethods.catenaryEquation()

    This function provides backward compatibility with the legacy dict-based API
    while delegating force calculations to the shared CatenaryCalculator.

    Input (dict):
        - F: Force [N] (optional, for force-based method)
        - w: Weight per length [N/m] (optional, for force-based method)
        - d: Vertical distance [m] (required)
        - q: Angle in degrees (optional, for angle-based method)
        - X: Horizontal distance [m] (optional, for X-based method)

    Output (dict):
        - S: Arc length [m]
        - X: Horizontal distance [m]
        - BendRadius: Bend radius [m] (angle-based only)
        - THorizontal: Horizontal tension [N] (force-based only)
        - W: Weight [N] (force-based only)

    Raises:
        ValueError: If insufficient parameters provided
        NotImplementedError: If X-based calculation requested (not in legacy)

    Examples:
        >>> # Force-based method
        >>> result = catenaryEquation({"F": 100000, "w": 500, "d": 100, "X": None, "q": None})
        >>> print(f"Arc length: {result['S']:.2f}m")

        >>> # Angle-based method
        >>> result = catenaryEquation({"d": 100, "q": 30, "F": None, "w": None, "X": None})
        >>> print(f"Bend radius: {result['BendRadius']:.2f}m")
    """
    warnings.warn(
        "catenaryEquation dict API is deprecated. "
        "Use marine_engineering.catenary.CatenarySolver for new code. "
        "This adapter is provided for backward compatibility only.",
        DeprecationWarning,
        stacklevel=2
    )

    # Validate required parameter
    if "d" not in data or data.get("d") is None:
        raise ValueError("Required parameter 'd' (vertical distance) not provided")

    # Route based on available inputs (matching legacy logic)
    if data.get("F") is not None and data.get("w") is not None:
        # Force-based method (matches legacy lines 10-27)
        return _force_based_method(data)

    elif data.get("q") is not None:
        # Angle-based method (matches legacy lines 32-44)
        return _angle_based_method(data)

    elif data.get("X") is not None:
        # X-based method (matches legacy line 30)
        raise NotImplementedError("X-based calculation not implemented in legacy API")

    else:
        raise ValueError(
            "Insufficient parameters for catenary calculation. "
            "Provide either (F, w), (q), or (X) along with d."
        )


def _force_based_method(data: Dict[str, Any]) -> Dict[str, Any]:
    """Use the shared E1-E2 vertex-catenary force route, with w in N/m."""
    from digitalmodel.subsea.catenary_riser.legacy.catenary_equation import (
        CatenaryCalculator,
    )

    for name in ("F", "w", "d"):
        _finite(name, data[name])
    result = CatenaryCalculator().calculate(data.copy())
    result["W"] = result["w"] * result["S"]
    return result


def _positive_input(name, value):
    try:
        if _finite(name, value) > 0:
            return value
    except ValueError:
        pass
    raise ValueError(f"{name} must be positive and finite, got {value}")


def _angle_based_method(data: Dict[str, Any]) -> Dict[str, Any]:
    """
    Angle-based catenary calculation.

    Replicates legacy catenaryMethods.py lines 32-44.

    Given:
      - q: Angle in degrees
      - d: Vertical distance [m]

    Calculates:
      - S: Arc length [m]
      - X: Horizontal distance [m]
      - BendRadius: Bend radius [m]

    Legacy formulas (from original code):
        tanq = tan(radians(90 - q))
        BendRadius = d * cos(radians(90-q)) / (1 - cos(radians(90-q)))
        S = BendRadius * tanq
        X = BendRadius * asinh(tanq)

    Note: The legacy code uses (90 - q) which converts from angle-from-vertical
          to angle-from-horizontal.
    """
    q = _finite("q", data["q"])
    d = data["d"]

    # Validate inputs
    if not 0 <= q <= 90:
        raise ValueError(f"Angle q must be between 0 and 90 degrees, got {q}")
    _positive_input("Vertical distance d", d)

    # Convert angle (legacy uses 90 - q)
    angle_rad = math.radians(90 - q)

    # Calculate tangent
    tanq = math.tan(angle_rad)

    # Bend radius
    cos_angle = math.cos(angle_rad)
    if cos_angle >= 1.0:
        raise ValueError(f"Invalid angle q={q}deg: cos(90-q) >= 1")

    BendRadius = d * cos_angle / (1 - cos_angle)

    # Arc length
    S = BendRadius * tanq

    # Horizontal distance (using asinh = inverse hyperbolic sine)
    X = BendRadius * math.asinh(tanq)

    # Return dict matching legacy output
    result = {
        "S": S,
        "X": X,
        "BendRadius": BendRadius,
        # Preserve original input fields
        "q": q,
        "d": d
    }

    return result


def catenaryForces(data: Dict[str, Any]) -> Dict[str, Any]:
    """
    Legacy API for catenary forces calculation.

    Matches signature of digitalmodel.subsea.catenary.catenaryMethods.catenaryForces()

    Calculates forces on a catenary given:
      - weightPerUnitLength: Weight per unit length [N/m]
      - S: Arc length [m]
      - q: Angle from vertical [degrees]

    Returns:
      - Fv: Vertical force [N]
      - F: Total force along catenary [N]
      - Fh: Horizontal force [N]

    Legacy formulas (from catenaryMethods.py lines 47-57):
        Fv = weightPerUnitLength * S
        F = Fv / sin(radians(90 - q))
        Fh = F * cos(radians(90 - q))

    Examples:
        >>> data = {"weightPerUnitLength": 500, "S": 150, "q": 30}
        >>> result = catenaryForces(data)
        >>> print(f"Vertical force: {result['Fv']:.2f}N")
    """
    warnings.warn(
        "catenaryForces dict API is deprecated. "
        "Use marine_engineering.catenary.CatenarySolver for new code.",
        DeprecationWarning,
        stacklevel=2
    )

    # Validate required parameters
    required = ["weightPerUnitLength", "S", "q"]
    missing = [p for p in required if p not in data or data.get(p) is None]
    if missing:
        raise ValueError(f"Missing required parameters: {missing}")

    weight_per_length = data["weightPerUnitLength"]
    S = data["S"]
    q = _finite("q", data["q"])

    # Validate inputs
    _positive_input("weightPerUnitLength", weight_per_length)
    _positive_input("Arc length S", S)
    if not 0 <= q <= 90:
        raise ValueError(f"Angle q must be between 0 and 90 degrees, got {q}")

    # Vertical load on vessel
    Fv = weight_per_length * S

    # Convert angle
    angle_rad = math.radians(90 - q)
    sin_angle = math.sin(angle_rad)

    if abs(sin_angle) < 1e-10:
        raise ValueError(f"Invalid angle q={q}deg: results in division by zero")

    # Total force along catenary
    F = Fv / sin_angle

    # Horizontal force along catenary
    Fh = F * math.cos(angle_rad)

    # Update data dict (legacy behavior mutates input)
    result = data.copy()
    result.update({
        "Fv": Fv,
        "F": F,
        "Fh": Fh
    })

    return result


# Additional helper functions for full compatibility

def validate_catenary_data(data: Dict[str, Any], method: str) -> None:
    """
    Validate input data for catenary calculations.

    Parameters:
        data: Input dictionary
        method: One of "force", "angle", "X"

    Raises:
        ValueError: If validation fails
    """
    if method == "force":
        required = ["F", "w", "d"]
    elif method == "angle":
        required = ["q", "d"]
    elif method == "X":
        required = ["X", "d"]
    else:
        raise ValueError(f"Unknown method: {method}")

    missing = [p for p in required if p not in data or data.get(p) is None]
    if missing:
        raise ValueError(f"Missing required parameters for {method} method: {missing}")


def convert_legacy_to_modern(data: Dict[str, Any]) -> Optional[object]:
    """
    Convert legacy dict format to modern CatenaryInput dataclass.

    This is used internally when the modern solver is available.

    Parameters:
        data: Legacy dict format

    Returns:
        CatenaryInput object

    Note:
        Not all legacy data maps directly to modern format.
        This is a best-effort conversion.
    """
    if not HAS_MODERN_SOLVER:
        raise ImportError("Modern solver not available")

    # Try to extract parameters
    # Modern solver needs: length, horizontal_span, vertical_span, weight_per_length, ea_stiffness

    # This is challenging because legacy API doesn't provide all these parameters
    # The adapter primarily uses the legacy formulas instead

    raise NotImplementedError(
        "Direct conversion from legacy to modern format not fully supported. "
        "Use modern API directly for new code."
    )


# Module-level constants for testing
LEGACY_API_VERSION = "1.0"
ADAPTER_VERSION = "1.0.0"

__all__ = [
    'catenaryEquation',
    'catenaryForces',
    'validate_catenary_data',
    'LEGACY_API_VERSION',
    'ADAPTER_VERSION'
]
