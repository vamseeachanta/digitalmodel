"""
Simplified catenary calculations for quick analysis.

Provides fast closed-form solutions for common catenary problems:
- Force-based catenary (given F, w, d)
- Angle-based catenary (given q, d)
- Catenary forces calculation

The modern solver uses the closed-form catenary with the low point at the
touchdown:
- a = H / w
- y = a * (cosh(x / a) - 1)
- T = H + w * y
"""

from dataclasses import dataclass
from typing import Optional
import math

from digitalmodel.common import validate


def _finite(name: str, value) -> float:
    """Return value as a float; refuse booleans, non-numbers, NaN and +/-inf.

    Accepts Python and NumPy real scalars (int32, float32, ...).
    """
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _positive(name: str, value) -> float:
    value = _finite(name, value)
    if value <= 0:
        raise ValueError(f"{name} must be positive, got {value}")
    return value


@dataclass(init=False)
class SimplifiedCatenaryInput:
    """Input parameters for simplified catenary calculations.

    Use one of three methods:
    1. Angle-based: angle_from_vertical_deg + vertical_distance
    2. Force-based: force + weight_per_length + vertical_distance
    3. Distance-based: horizontal_distance + vertical_distance (not yet implemented)
    """
    # Angle-based method
    angle_deg: Optional[float] = None  # Legacy storage for the angle from vertical [degrees]
    vertical_distance: Optional[float] = None  # Vertical distance (d) [m]

    # Force-based method
    force: Optional[float] = None  # Applied force (F) [N]
    weight_per_length: Optional[float] = None  # Weight per unit length (w) [N/m]

    # Distance-based (not implemented)
    horizontal_distance: Optional[float] = None  # Horizontal distance (X) [m]

    def __init__(
        self,
        angle_deg: Optional[float] = None,
        vertical_distance: Optional[float] = None,
        force: Optional[float] = None,
        weight_per_length: Optional[float] = None,
        horizontal_distance: Optional[float] = None,
        *,
        angle_from_vertical_deg: Optional[float] = None,
    ) -> None:
        if angle_from_vertical_deg is None:
            angle_from_vertical_deg = angle_deg
        elif angle_deg is not None and angle_deg != angle_from_vertical_deg:
            raise ValueError("angle_deg and angle_from_vertical_deg must agree")
        self.angle_deg = angle_from_vertical_deg
        self.vertical_distance = vertical_distance
        self.force = force
        self.weight_per_length = weight_per_length
        self.horizontal_distance = horizontal_distance

    @property
    def angle_from_vertical_deg(self) -> Optional[float]:
        """Fairlead departure angle measured from vertical [degrees]."""
        return self.angle_deg

    @angle_from_vertical_deg.setter
    def angle_from_vertical_deg(self, value: Optional[float]) -> None:
        self.angle_deg = value


@dataclass
class SimplifiedCatenaryResults:
    """Results from simplified catenary calculations."""
    arc_length: float  # Arc length along catenary (S) [m]
    horizontal_distance: float  # Horizontal span (X) [m]
    bend_radius: Optional[float] = None  # Bend radius (R) [m] - for angle-based
    horizontal_tension: Optional[float] = None  # Horizontal tension (TH) [N] - for force-based
    shape_parameter: Optional[float] = None  # Shape parameter (1/a = w/H) [1/m]
    weight_suspended: Optional[float] = None  # Weight of suspended chain (W) [N]


class SimplifiedCatenarySolver:
    """Fast closed-form catenary solutions.

    This solver provides exact mathematical solutions for simplified catenary
    problems where closed-form expressions exist.

    Example:
        >>> solver = SimplifiedCatenarySolver()
        >>> # Angle-based calculation
        >>> result = solver.solve_from_angle(angle_deg=30.0, vertical_distance=100.0)
        >>> print(f"Arc length: {result.arc_length:.2f} m")
        >>>
        >>> # Force-based calculation
        >>> result = solver.solve_from_force(force=10000.0, weight_per_length=50.0,
        ...                                   vertical_distance=100.0)
        >>> print(f"Horizontal distance: {result.horizontal_distance:.2f} m")
    """

    def solve_from_angle(
        self,
        angle_deg: float,
        vertical_distance: float
    ) -> SimplifiedCatenaryResults:
        """Calculate catenary from angle and vertical distance.

        This method solves the catenary equation when the departure angle
        (q, measured from vertical) and vertical distance (d) are known.

        Mathematical formulation (complementary-angle convention, consistent
        with the canonical catenary workflow + legacy adapter):
        - qc = 90 - q ; tanqc = tan(qc) ; coc = cos(qc)
        - a (bend radius) = d * coc / (1 - coc)
        - S = a * tanqc
        - X = a * asinh(tanqc)

        Args:
            angle_deg: Angle from vertical at departure point [degrees]
                      Valid range: 0° < angle_deg < 90°
            vertical_distance: Vertical distance between endpoints [m]
                             Must be positive

        Returns:
            SimplifiedCatenaryResults with arc_length, horizontal_distance, bend_radius

        Raises:
            ValueError: If an input is a boolean, not a real number, NaN or
                infinite (Python and NumPy real scalars are accepted)
            ValueError: If angle_deg is outside valid range (0, 90)
            ValueError: If vertical_distance is not positive
            ValueError: If calculation results in divide-by-zero

        Example:
            >>> solver = SimplifiedCatenarySolver()
            >>> result = solver.solve_from_angle(30.0, 100.0)
            >>> result.arc_length
            173.205...
        """
        # Input validation
        angle_deg = _finite("angle_deg", angle_deg)
        if not (0 < angle_deg < 90):
            raise ValueError(
                f"angle_deg must be between 0 and 90 degrees, got {angle_deg}"
            )
        vertical_distance = _positive("vertical_distance", vertical_distance)

        # Angle convention: complementary (q measured from vertical), kept
        # consistent with the canonical `catenary` workflow (durable-tested at
        # S=173.2050808 for q=30, d=100) and the legacy catenaryEquation adapter.
        complementary_angle_rad = math.radians(90.0 - angle_deg)
        tanq = math.tan(complementary_angle_rad)
        cos_comp = math.cos(complementary_angle_rad)

        denominator = 1.0 - cos_comp
        if abs(denominator) < 1e-12:
            raise ValueError(
                f"Calculation unstable: angle_deg={angle_deg} gives near-zero sag"
            )

        # The bend radius at touchdown is the catenary parameter a.
        bend_radius = vertical_distance * cos_comp / denominator

        # Calculate arc length
        arc_length = bend_radius * tanq

        # Calculate horizontal distance
        horizontal_distance = bend_radius * math.asinh(tanq)

        return SimplifiedCatenaryResults(
            arc_length=arc_length,
            horizontal_distance=horizontal_distance,
            bend_radius=bend_radius,
            horizontal_tension=None,
            shape_parameter=None,
            weight_suspended=None
        )

    def solve_from_force(
        self,
        force: float,
        weight_per_length: float,
        vertical_distance: float
    ) -> SimplifiedCatenaryResults:
        """Calculate catenary from force, weight per length, and vertical distance.

        This method solves the catenary equation when the total fairlead force (F),
        weight per unit length (w), and vertical distance (d) are known.

        Mathematical formulation:
        - H = F - w*d
        - a = H/w
        - X = a * acosh(1 + d/a)
        - S = a * sinh(X/a)
        - W = w * S
        - b = 1/a = w/H

        Args:
            force: Total fairlead force [N]. Must be greater than w*d so the
                   horizontal tension is positive.
            weight_per_length: Weight per unit length of cable [N/m]
                             Must be positive
            vertical_distance: Vertical distance between endpoints [m]
                             Must be positive

        Returns:
            SimplifiedCatenaryResults with all fields populated

        Raises:
            ValueError: If an input is a boolean, not a real number, NaN or
                infinite (Python and NumPy real scalars are accepted)
            ValueError: If any input is not positive
            ValueError: If force is too small (F <= w*d)
            ValueError: If calculation results in invalid catenary geometry

        Example:
            >>> solver = SimplifiedCatenarySolver()
            >>> result = solver.solve_from_force(10000.0, 50.0, 100.0)
            >>> result.arc_length
            173.205...
        """
        # Input validation
        force = _positive("force", force)
        weight_per_length = _positive("weight_per_length", weight_per_length)
        vertical_distance = _positive("vertical_distance", vertical_distance)

        min_force_needed = weight_per_length * vertical_distance
        if force <= min_force_needed:
            raise ValueError(
                f"force too small: {force} N <= {min_force_needed} N (w*d). "
                f"Need force > {min_force_needed:.2f} N for positive horizontal tension."
            )

        horizontal_tension = force - min_force_needed
        catenary_parameter = horizontal_tension / weight_per_length

        x_over_a = math.acosh(1.0 + vertical_distance / catenary_parameter)
        horizontal_distance = catenary_parameter * x_over_a
        arc_length = catenary_parameter * math.sinh(x_over_a)

        # Calculate weight of suspended chain (W)
        weight_suspended = weight_per_length * arc_length

        # Shape parameter is inverse catenary parameter.
        shape_parameter = weight_per_length / horizontal_tension

        return SimplifiedCatenaryResults(
            arc_length=arc_length,
            horizontal_distance=horizontal_distance,
            bend_radius=None,
            horizontal_tension=horizontal_tension,
            shape_parameter=shape_parameter,
            weight_suspended=weight_suspended
        )

    def calculate_forces(
        self,
        weight_per_length: float,
        arc_length: float,
        angle_deg: float
    ) -> tuple[float, float, float]:
        """Calculate forces on catenary from geometry.

        This method calculates vertical, total, and horizontal force
        components from suspended length and fairlead angle.

        Mathematical formulation:
        - Fv = w * S (vertical force)
        - F = Fv / sin(q) (total force)
        - Fh = F * cos(q) (horizontal force)

        Args:
            weight_per_length: Weight per unit length [N/m]
            arc_length: Arc length of catenary [m]
            angle_deg: Angle from horizontal at departure [degrees]

        Returns:
            Tuple of (Fv, F, Fh) - vertical, total, horizontal forces [N]

        Raises:
            ValueError: If an input is a boolean, not a real number, NaN or
                infinite (Python and NumPy real scalars are accepted)
            ValueError: If weight_per_length or arc_length is not positive,
                angle_deg is outside (0, 90), or the angle gives sin≈0

        Example:
            >>> solver = SimplifiedCatenarySolver()
            >>> Fv, F, Fh = solver.calculate_forces(50.0, 100.0, 30.0)
            >>> Fv
            5000.0
        """
        # Input validation
        weight_per_length = _positive("weight_per_length", weight_per_length)
        arc_length = _positive("arc_length", arc_length)
        angle_deg = _finite("angle_deg", angle_deg)
        if not (0 < angle_deg < 90):
            raise ValueError(
                f"angle_deg must be between 0 and 90, got {angle_deg}"
            )

        angle_rad = math.radians(angle_deg)

        sin_angle = math.sin(angle_rad)
        cos_angle = math.cos(angle_rad)

        # Check for divide-by-zero
        if abs(sin_angle) < 1e-12:
            raise ValueError(
                f"Calculation unstable: angle_deg={angle_deg} results in sin≈0"
            )

        # Calculate vertical load on vessel
        Fv = weight_per_length * arc_length

        # Calculate total force along catenary
        F = Fv / sin_angle

        # Calculate horizontal force along catenary
        Fh = F * cos_angle

        return (Fv, F, Fh)


def _require_fields(data, *fields):
    for field in fields:
        if data.get(field) is None:
            raise ValueError(f"Missing required field: {field}")


def solve_catenary_dict(data: dict) -> dict:
    """Dictionary wrapper that accepts and returns catenary data.

    This function accepts the historic dictionary shape but uses the modern
    closed-form simplified solver semantics.

    Args:
        data: Dictionary with keys:
              - For force-based: 'F', 'w', 'd'. Each supplied angle ('q' or
                'angle_from_vertical_deg') and 'X' must agree with the force
                route within 0.0005 m (#7846)
              - For angle-based: 'angle_from_vertical_deg' (legacy 'q'), 'd'.
                'q' is from vertical unless 'q_reference_axis' is 'horizontal'
              - For distance-based: 'X', 'd' (raises NotImplementedError)

    Returns:
        Updated dictionary with calculated values added

    Raises:
        NotImplementedError: If X-based calculation requested
        ValueError: If inputs are invalid, or a 'q' or 'X' given with 'F'
            conflicts with the force route

    Example:
        >>> data = {'F': 10000.0, 'w': 50.0, 'd': 100.0, 'q': None, 'X': None}
        >>> result = solve_catenary_dict(data)
        >>> result['S']
        173.205...
    """
    solver = SimplifiedCatenarySolver()
    angle_from_vertical_deg = data.get("angle_from_vertical_deg")
    axis = data.get("q_reference_axis")
    if axis not in (None, "vertical", "horizontal"):
        raise ValueError(
            f"q_reference_axis must be 'vertical' or 'horizontal', got {axis!r}"
        )
    q = data.get("q")
    if q is not None and axis == "horizontal":
        q = 90.0 - _finite("q", q)

    # Determine which method to use.
    if data.get("F") is not None:
        # Force-based method
        _require_fields(data, "w", "d")
        result = solver.solve_from_force(
            force=data["F"],
            weight_per_length=data["w"],
            vertical_distance=data["d"]
        )
        _check_force_route_extras(solver, data, result, angle_from_vertical_deg, q)
        data.update({
            "S": result.arc_length,
            "X": result.horizontal_distance,
            "W": result.weight_suspended,
            "THorizontal": result.horizontal_tension,
            "b": result.shape_parameter
        })
        if data.get("q") is not None:
            data["q_reference_axis"] = axis or "vertical"
        return data

    elif data.get("X") is not None:
        # Distance-based (not implemented)
        raise NotImplementedError("X-based calculation not implemented yet")

    elif angle_from_vertical_deg is not None or q is not None:
        # Angle-based method
        _require_fields(data, "d")
        result = solver.solve_from_angle(
            angle_deg=angle_from_vertical_deg if angle_from_vertical_deg is not None else q,
            vertical_distance=data["d"]
        )
        data.update({
            "S": result.arc_length,
            "X": result.horizontal_distance,
            "BendRadius": result.bend_radius,
            # The datum of 'q' travels with the record, so a rounded or
            # re-used geometry record is never re-interpreted.
            "q_reference_axis": axis or "vertical",
        })
        return data

    else:
        raise ValueError(
            "Invalid input: must provide either F, X, or q with d"
        )


# Stored lengths match a datum when within half a millimetre (records kept to
# three decimals in metres, or at full precision).
_LEGACY_GEOMETRY_ABS_TOL_M = 0.0005


def _check_force_route_extras(solver, data, result, *vertical_angles):
    """Refuse a q or X given with F that the force route does not reproduce (#7846 F2).

    F, w and d fix the line, so X and the fairlead angle follow from them. A
    supplied X must match the force-route span, and the geometry of a supplied
    angle (from vertical, after any 'q_reference_axis') must match its span and
    arc length, each within 0.0005 m. A consistent value is kept, so a solved
    record can be solved again.
    """
    def close(a, b):
        return math.isclose(a, b, rel_tol=1e-9, abs_tol=_LEGACY_GEOMETRY_ABS_TOL_M)

    x = data.get("X")
    if x is not None and not close(_finite("X", x), result.horizontal_distance):
        raise ValueError(
            f"X = {x} m conflicts with the force route, which gives "
            f"X = {result.horizontal_distance} m; give F or X, not both")
    for angle_from_vertical_deg in vertical_angles:
        if angle_from_vertical_deg is None:
            continue
        geometry = solver.solve_from_angle(angle_from_vertical_deg, data["d"])
        if not (close(geometry.horizontal_distance, result.horizontal_distance)
                and close(geometry.arc_length, result.arc_length)):
            implied = math.degrees(math.atan2(result.horizontal_tension,
                                              result.weight_suspended))
            raise ValueError(
                f"angle {angle_from_vertical_deg} deg from vertical conflicts with the "
                f"force route, which gives {implied} deg from vertical; give F or q, not both")


def _legacy_geometry_angle_from_vertical(solver, data):
    """Datum of 'q' in a geometry record saved without 'q_reference_axis'.

    Requires finite q in degrees and positive d, X and S in metres.
    Returns the angle from vertical when the stored span and arc length fit
    'q' from vertical, None when they fit 'q' from horizontal, and raises when
    they fit neither (both fit only where the two angles coincide, at 45 deg).
    """
    span = _positive("X", data["X"])
    length = _positive("S", data["S"])

    def fits(angle_from_vertical):
        try:
            geometry = solver.solve_from_angle(angle_from_vertical, data["d"])
        except (TypeError, ValueError):
            return False
        return (math.isclose(geometry.horizontal_distance, span,
                             rel_tol=1e-9, abs_tol=_LEGACY_GEOMETRY_ABS_TOL_M)
                and math.isclose(geometry.arc_length, length,
                                 rel_tol=1e-9, abs_tol=_LEGACY_GEOMETRY_ABS_TOL_M))

    q = _finite("q", data["q"])
    if fits(q):
        return q
    if fits(90.0 - q):
        return None
    raise ValueError(
        "The stored X and S fit neither datum for q within 0.0005 m; supply "
        "angle_from_vertical_deg or q_reference_axis."
    )


def calculate_forces_dict(data: dict) -> dict:
    """Dictionary wrapper for force calculation.

    Args:
        data: Dictionary with keys:
              - Positive finite weight and length, finite angles strictly between 0 and 90 degrees.
              - 'weightPerUnitLength': Weight per unit length [N/m]
              - 'S': Arc length [m]
              - 'angle_from_vertical_deg': Fairlead angle in a geometry result
              - 'q_reference_axis': 'vertical' or 'horizontal', the datum of
                'q'; geometry results write 'vertical'
              - Legacy 'q' without an axis: from horizontal for a standalone
                force input. A record that also carries 'd', 'X' and
                'BendRadius' takes the datum whose span and arc length match
                the stored 'X' and 'S' within 0.0005 m (records stored to
                millimetres or better); a record matching neither raises
                ValueError and needs 'angle_from_vertical_deg' or
                'q_reference_axis'.

    Returns:
        Updated dictionary with Fv, F, Fh added

    Raises:
        ValueError: A required field is missing or invalid.

    Example:
        >>> data = {'weightPerUnitLength': 50.0, 'S': 100.0, 'q': 30.0}
        >>> result = calculate_forces_dict(data)
        >>> result['Fv']
        5000.0
    """
    solver = SimplifiedCatenarySolver()

    angle_from_vertical_deg = data.get("angle_from_vertical_deg")
    axis = data.get("q_reference_axis")
    _require_fields(data, "weightPerUnitLength", "S")
    if angle_from_vertical_deg is None:
        _require_fields(data, "q")
    if angle_from_vertical_deg is None and axis is not None:
        if axis == "vertical":
            angle_from_vertical_deg = data["q"]
        elif axis != "horizontal":
            raise ValueError(
                f"q_reference_axis must be 'vertical' or 'horizontal', got {axis!r}"
            )
    elif angle_from_vertical_deg is None and all(
        data.get(key) is not None for key in ("d", "X", "BendRadius")
    ):
        angle_from_vertical_deg = _legacy_geometry_angle_from_vertical(solver, data)
    if angle_from_vertical_deg is not None:
        angle_from_horizontal_deg = 90.0 - _finite("q", angle_from_vertical_deg)
    else:
        angle_from_horizontal_deg = data["q"]

    Fv, F, Fh = solver.calculate_forces(
        weight_per_length=data["weightPerUnitLength"],
        arc_length=data["S"],
        angle_deg=angle_from_horizontal_deg
    )

    data.update({"Fv": Fv, "F": F, "Fh": Fh})
    return data


# Export public API
__all__ = [
    'SimplifiedCatenaryInput',
    'SimplifiedCatenaryResults',
    'SimplifiedCatenarySolver',
    'solve_catenary_dict',
    'calculate_forces_dict'
]
