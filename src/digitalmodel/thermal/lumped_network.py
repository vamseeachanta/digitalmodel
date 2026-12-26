"""Steady, constant-property thermal resistance networks in SI units.

Chapter and equation numbers refer to Fundamentals of Heat and Mass Transfer,
7th ed. Chapters 3, 7 and 8 cover resistance networks, plates and ducts.
Resistances are in K/W. Lengths are in m, areas in m2, thermal conductivity
in W/(m K), and convection coefficients in W/(m2 K).
"""

from dataclasses import dataclass
from math import fsum, isfinite, log, log1p, nextafter, pi, sqrt, tanh
from numbers import Integral
from typing import Callable, Literal, SupportsIndex

from digitalmodel.common import validate

# Input domain (#7323 after-merge read). Every numeric input is a Python or
# NumPy real scalar (int, float, Fraction, Decimal, a NumPy integer or float,
# or a 0-d numeric array) that converts to a finite float, checked by
# digitalmodel.common.validate. Booleans, NumPy booleans, masked entries, NaN,
# infinities, None, timedelta and datetime values (np.timedelta64 included),
# complex values and text are refused with ValueError for every input. Each
# function then refuses, with ValueError, a result that is not finite, and a
# resistance that underflows to 0 K/W from positive inputs.


@dataclass(frozen=True)
class ConvectionResult:
    """Mean Nu, h in W/(m2 K), and the numerical validity checks that passed."""

    correlation: str
    nusselt: float
    h_w_m2k: float
    validity: tuple[str, ...]

    def __post_init__(self) -> None:
        for name in ("nusselt", "h_w_m2k"):
            value = _scalar(validate.real, name, getattr(self, name))
            _finite_result(name, value, nonzero=True)
            if value < 0:
                raise ValueError(f"{name} is negative for these inputs, got {value!r}")


def _scalar(
    check: Callable[..., float], name: str, value: object, *args: object, **kwargs: bool
) -> float:
    """Run a common.validate scalar check; a refused type is a ValueError too."""
    try:
        return check(name, value, *args, **kwargs)
    except TypeError:
        raise ValueError(f"{name} must be a real number, got {value!r}") from None


def _finite_result(name: str, value: float, *, nonzero: bool = False) -> float:
    """Refuse an overflowed result, or an underflowed 0, from finite inputs."""
    if not isfinite(value):
        raise ValueError(f"{name} is not finite for these inputs, got {value!r}")
    if nonzero and value == 0:
        raise ValueError(f"{name} underflows to 0 for these inputs; result is not finite")
    return value


def _positive(**values: object) -> list[float]:
    """Return each physical dimension or property as a finite, positive float."""
    return [_scalar(validate.positive, name, value) for name, value in values.items()]


def _denominator(name: str, value: float) -> float:
    """Refuse a product of positive inputs that underflows to 0 or overflows."""
    if value == 0 or not isfinite(value):
        raise ValueError(f"{name} is {value!r} for these inputs; result is not finite")
    return value


def _resistances(values: tuple[object, ...]) -> list[float]:
    """Require at least one finite, nonnegative passive resistance."""
    if not values:
        raise ValueError("supply at least one resistance, all finite and nonnegative")
    try:
        return [_scalar(validate.non_negative, "resistance", value) for value in values]
    except ValueError as exc:
        raise ValueError(
            f"supply at least one resistance, all finite and nonnegative ({exc})"
        ) from None


def series_resistance(*resistances: float) -> float:
    """Return R = sum(R_i) for successive elements at equal heat flow (ch. 3)."""
    values = _resistances(resistances)
    try:
        total = fsum(values)
    except OverflowError:
        raise ValueError("series resistance is not finite for these inputs") from None
    return _finite_result("series resistance", total)


def parallel_resistance(*resistances: float) -> float:
    """Return 1/sum(1/R_i) for paths between the same two nodes (ch. 3)."""
    values = _resistances(resistances)
    smallest = min(values)
    if smallest == 0:
        return 0.0
    return smallest / fsum(smallest / value for value in values)


def plane_wall_resistance(thickness: float, conductivity: float, area: float) -> float:
    """Return L/(k A) for 1D conduction through a uniform wall (ch. 3)."""
    thickness, conductivity, area = _positive(
        thickness=thickness, conductivity=conductivity, area=area
    )
    conductance = _denominator("conductivity x area", conductivity * area)
    return _finite_result("plane wall resistance", thickness / conductance, nonzero=True)


def cylinder_resistance(
    inner_radius: float, outer_radius: float, conductivity: float, length: float
) -> float:
    """Return ln(r_o/r_i)/(2 pi k L) for radial shell conduction (ch. 3)."""
    inner_radius, conductivity, length = _positive(
        inner_radius=inner_radius, conductivity=conductivity, length=length
    )
    outer_radius = _scalar(validate.finite, "outer_radius", outer_radius)
    if outer_radius <= inner_radius:
        raise ValueError("outer_radius must be finite and greater than inner_radius")
    denominator = _denominator("2 pi k L", 2 * pi * conductivity * length)
    return _finite_result(
        "cylinder resistance",
        log1p((outer_radius - inner_radius) / inner_radius) / denominator,
        nonzero=True,
    )


def fin_efficiency(
    height: float, width: float, thickness: float, conductivity: float, h: float
) -> float:
    """Return eta = tanh(m H)/(m H) for a straight adiabatic-tip fin (ch. 3).

    Here m = sqrt(h P/(k A_c)), P = 2(w+t) and A_c = w t. H is measured
    from the isothermal base to the tip. All four lateral faces see the
    same h and fluid temperature. Treating the cross section as isothermal
    requires a transverse Biot number h A_c/(k P) below 0.1.
    """
    height, width, thickness, conductivity, h = _positive(
        height=height, width=width, thickness=thickness, conductivity=conductivity, h=h
    )
    perimeter = _finite_result("fin perimeter", 2 * (width + thickness))
    biot = h * (width / perimeter) * (thickness / conductivity)
    if biot >= 0.1:
        raise ValueError(f"transverse Biot number must be below 0.1, got {biot:g}")
    denominator = _denominator("k w t", conductivity * width * thickness)
    m_height = height * sqrt(h * perimeter / denominator)
    if not isfinite(m_height) or m_height == 0:
        raise ValueError(f"fin parameter m H is {m_height!r} for these inputs")
    return tanh(m_height) / m_height


def fin_array_resistance(
    fin_count: SupportsIndex,
    exposed_base_area: float,
    height: float,
    width: float,
    thickness: float,
    conductivity: float,
    h: float,
) -> float:
    """Return 1/[h (A_b + N eta P H)] for identical fins (ch. 3, fin arrays).

    A_b is the exposed base area after subtracting all fin footprints.
    P H is each fin's lateral area. Tips are insulated, and the base and
    fins share a uniform h. Dimensions and properties follow fin_efficiency.
    N is a nonnegative integral scalar. Zero gives the bare-base
    resistance, 1/(h A_b).
    """
    try:
        _scalar(validate.non_negative, "fin_count", fin_count)
    except ValueError as exc:
        raise ValueError(f"fin_count must be a nonnegative integer ({exc})") from None
    if not isinstance(fin_count, Integral):
        raise ValueError("fin_count must be a nonnegative integer")
    count = int(fin_count)
    exposed_base_area = _scalar(
        validate.non_negative, "exposed_base_area", exposed_base_area
    )
    effective_area = exposed_base_area
    if count:
        eta = fin_efficiency(height, width, thickness, conductivity, h)
        height, width, thickness = _positive(
            height=height, width=width, thickness=thickness
        )
        effective_area += count * eta * 2 * (width + thickness) * height
    else:
        # The fin geometry is unused without fins but must still be a number.
        for name, value in (
            ("height", height),
            ("width", width),
            ("thickness", thickness),
            ("conductivity", conductivity),
        ):
            _scalar(validate.non_negative, name, value)
    effective_area, h = _positive(effective_area=effective_area, h=h)
    conductance = _denominator("h x effective area", h * effective_area)
    return _finite_result("fin array resistance", 1 / conductance)


def node_temperature(ambient: float, heat_load: float, resistance: float) -> float:
    """Return T_node = T_ambient + Q R (ch. 3, thermal circuit).

    Q in W is positive for heat rejected to the ambient. Temperatures may
    be in K or degrees C on the same scale. Use bulk-fluid temperature in
    a duct. Supply the resistance from the desired base or junction to it.
    """
    (resistance,) = _resistances((resistance,))
    ambient = _scalar(validate.finite, "ambient", ambient)
    heat_load = _scalar(validate.finite, "heat_load", heat_load)
    return _finite_result("node temperature", ambient + heat_load * resistance)


def _check(name: str, value: float, low: float, high: float | None = None) -> str:
    """Check a closed numerical range and retain the bounds and input for reporting."""
    limits = f"{name} >= {low:g}" if high is None else f"{low:g} <= {name} <= {high:g}"
    try:
        number = _scalar(validate.finite, name, value)
    except ValueError as exc:
        raise ValueError(f"{name} outside validity range ({limits}): {exc}") from None
    if number < low or (high is not None and number > high):
        raise ValueError(f"{name}={value!r} outside validity range ({limits})")
    return f"{name}={number:g} ({limits})"


def _duct_aspect_ratio(
    conductivity: float, hydraulic_diameter: float, length: float
) -> str:
    """Check L/Dh >= 10 as a turbulent entry-length screen (ch. 8)."""
    _, hydraulic_diameter, length = _positive(
        conductivity=conductivity, hydraulic_diameter=hydraulic_diameter, length=length
    )
    return _check("L/Dh", length / hydraulic_diameter, nextafter(10, 0))


def _correlation_inputs(
    reynolds: float, prandtl: float, conductivity: float, length: float
) -> tuple[float, float, float, float]:
    """Return Re, Pr, k and the length scale as checked floats."""
    reynolds = _scalar(validate.finite, "Re", reynolds)
    prandtl = _scalar(validate.finite, "Pr", prandtl)
    conductivity, length = _positive(conductivity=conductivity, length=length)
    return reynolds, prandtl, conductivity, length


def dittus_boelter(
    reynolds: float,
    prandtl: float,
    conductivity: float,
    hydraulic_diameter: float,
    length: float,
    *,
    fluid_mode: Literal["heating", "cooling"],
) -> ConvectionResult:
    """Return Nu = 0.023 Re^0.8 Pr^n and h = Nu k/Dh (ch. 8).

    For fully developed flow in a smooth duct with modest property changes,
    use bulk-fluid properties, Re_Dh >= 10000, 0.6 <= Pr <= 160, L/Dh >= 10.
    The exponent is 0.4 for heating the fluid and 0.3 for cooling it.
    Using Dh = 4 A_flow/P_wetted for a noncircular duct is an approximation.
    """
    checks = (
        _check("Re", reynolds, 10_000),
        _check("Pr", prandtl, 0.6, 160),
        _duct_aspect_ratio(conductivity, hydraulic_diameter, length),
    )
    reynolds, prandtl, conductivity, hydraulic_diameter = _correlation_inputs(
        reynolds, prandtl, conductivity, hydraulic_diameter
    )
    if fluid_mode not in ("heating", "cooling"):
        raise ValueError("fluid_mode must be 'heating' or 'cooling' the fluid")
    exponent = 0.4 if fluid_mode == "heating" else 0.3
    nu = 0.023 * reynolds**0.8 * prandtl**exponent
    return ConvectionResult(
        "Dittus-Boelter", nu, nu * conductivity / hydraulic_diameter, checks
    )


def gnielinski(
    reynolds: float,
    prandtl: float,
    conductivity: float,
    hydraulic_diameter: float,
    length: float,
) -> ConvectionResult:
    """Return Nu = (f/8)(Re-1000)Pr/[1+12.7 sqrt(f/8)(Pr^(2/3)-1)] (ch. 8).

    Use the smooth-duct Darcy factor f = (0.790 ln(Re) - 1.64)^-2 and
    h = Nu k/Dh with bulk-fluid properties. Require fully developed flow,
    3000 <= Re_Dh <= 5e6, 0.5 <= Pr <= 2000, and screen for L/Dh >= 10.
    The hydraulic-diameter substitution for noncircular ducts is approximate.
    """
    checks = (
        _check("Re", reynolds, 3000, 5_000_000),
        _check("Pr", prandtl, 0.5, 2000),
        _duct_aspect_ratio(conductivity, hydraulic_diameter, length),
    )
    reynolds, prandtl, conductivity, hydraulic_diameter = _correlation_inputs(
        reynolds, prandtl, conductivity, hydraulic_diameter
    )
    f_over_8 = (0.790 * log(reynolds) - 1.64) ** -2 / 8
    nu = (
        f_over_8
        * (reynolds - 1000)
        * prandtl
        / (1 + 12.7 * sqrt(f_over_8) * (prandtl ** (2 / 3) - 1))
    )
    return ConvectionResult(
        "Gnielinski", nu, nu * conductivity / hydraulic_diameter, checks
    )


def flat_plate_laminar(
    reynolds: float, prandtl: float, conductivity: float, length: float
) -> ConvectionResult:
    """Return mean Nu_L = 0.664 Re_L^0.5 Pr^(1/3) for an isothermal plate (ch. 7).

    Mean h = Nu_L k/L. Use film-temperature properties and Re_L based on
    free-stream speed and streamwise length. Assume zero pressure gradient,
    100 < Re_L <= 5e5 and Pr >= 0.6. The lower limit screens out cases
    where the boundary-layer estimate delta99/L = 5/sqrt(Re_L) is at least 0.5.
    """
    reynolds, prandtl, conductivity, length = _correlation_inputs(
        reynolds, prandtl, conductivity, length
    )
    try:
        _scalar(validate.in_range, "Re", reynolds, 100, 500_000, low_inclusive=False)
    except ValueError:
        raise ValueError(
            f"Re={reynolds!r} outside validity range (100 < Re <= 500000)"
        ) from None
    checks = (f"Re={reynolds:g} (100 < Re <= 500000)", _check("Pr", prandtl, 0.6))
    nu = 0.664 * sqrt(reynolds) * prandtl ** (1 / 3)
    return ConvectionResult(
        "Flat plate, laminar", nu, nu * conductivity / length, checks
    )


def flat_plate_turbulent(
    reynolds: float, prandtl: float, conductivity: float, length: float
) -> ConvectionResult:
    """Return mean Nu_L = (0.037 Re_L^0.8 - 871) Pr^(1/3) (sec. 7.2.3, Eq. 7.38).

    The average includes a laminar leading edge and transition at Re_x = 5e5.
    Use film-temperature properties, free-stream speed and zero pressure
    gradient. Table 7.7 gives 5e5 <= Re_L <= 1e8 and 0.6 <= Pr <= 60.
    Mean h = Nu_L k/L.
    """
    reynolds, prandtl, conductivity, length = _correlation_inputs(
        reynolds, prandtl, conductivity, length
    )
    checks = (
        _check("Re", reynolds, 500_000, 100_000_000),
        _check("Pr", prandtl, 0.6, 60),
    )
    nu = (0.037 * reynolds**0.8 - 871) * prandtl ** (1 / 3)
    return ConvectionResult(
        "Flat plate, turbulent with laminar leading edge",
        nu,
        nu * conductivity / length,
        checks,
    )
