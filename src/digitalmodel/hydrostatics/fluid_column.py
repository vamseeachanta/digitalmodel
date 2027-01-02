"""
Fluid-column hydrostatics — seabed / hydrostatic pressure.
==========================================================

Closed-form helpers for the static pressure of a fluid column and the
pressure-unit conversions that go with offshore well / riser pressure
calculations.

Core relation (gauge / hydrostatic pressure of a column)::

    Δp = rho * g * h            [Pa]   (rho in kg/m^3, h in m)

and the seabed (absolute) pressure of a fluid column below a surface
pressure::

    p_seabed = p_surface + rho * g * h

Mud / fluid density is frequently quoted in pounds-per-gallon (ppg) and
depths in feet, so unit converters are included.  Pressures convert
between Pa, bar and psi.

References
----------
- Generic hydrostatics (Pascal's law); standard offshore drilling /
  riser pressure practice.

Issue: corpus calculators epic #767 / #779.
"""

from __future__ import annotations

from typing import Union

import numpy as np

from digitalmodel.common.units import PA_PER_PSI
from digitalmodel.common.validate import finite_values, non_negative_values

__all__ = [
    "G_STANDARD",
    "PPG_TO_KG_M3",
    "FT_TO_M",
    "PSI_TO_PA",
    "PA_TO_PSI",
    "BAR_TO_PSI",
    "PSI_TO_BAR",
    "ppg_to_kg_m3",
    "ft_to_m",
    "psi_to_pa",
    "pa_to_psi",
    "bar_to_psi",
    "psi_to_bar",
    "hydrostatic_pressure",
    "seabed_pressure",
]

ArrayLike = Union[float, "object"]  # float or numpy ndarray

# Standard gravity g_n, exact (CODATA 2022; NIST SP 811 B.8), m/s^2.
# PA_PER_PSI uses the same value, so column and psi results agree (#6179).
G_STANDARD = 9.80665

# Unit conversion constants, from the exact definitions (NIST Handbook 44, 2026, App. C):
# 1 lb = 0.45359237 kg, 1 US gal = 231 in^3, 1 in = 0.0254 m.
PPG_TO_KG_M3 = 0.45359237 / (231 * 0.0254**3)  # 1 lb/US-gal -> kg/m^3 (119.8264273...)
FT_TO_M = 0.3048                  # 1 ft -> m
PSI_TO_PA = PA_PER_PSI            # 1 psi -> Pa
PA_TO_PSI = 1.0 / PSI_TO_PA
# 1 bar = 1e5 Pa  -> psi
BAR_TO_PSI = 1.0e5 * PA_TO_PSI
PSI_TO_BAR = 1.0 / BAR_TO_PSI


def ppg_to_kg_m3(density_ppg: ArrayLike) -> ArrayLike:
    """Convert one or more finite, non-negative densities from lb/US gal to kg/m^3."""
    try:
        with np.errstate(over="raise"):
            density = non_negative_values("density_ppg", density_ppg)
            if not density.size:
                raise ValueError("density_ppg must contain at least one value")
            result = density * PPG_TO_KG_M3
    except FloatingPointError as exc:
        raise ValueError("density_ppg is too large to convert to kg/m^3") from exc
    return float(result) if result.ndim == 0 else result


def ft_to_m(depth_ft: ArrayLike) -> ArrayLike:
    """Convert a depth/length from feet to metres."""
    return depth_ft * FT_TO_M


def psi_to_pa(pressure_psi: ArrayLike) -> ArrayLike:
    """Convert pressure from psi to pascals."""
    return pressure_psi * PSI_TO_PA


def pa_to_psi(pressure_pa: ArrayLike) -> ArrayLike:
    """Convert pressure from pascals to psi."""
    return pressure_pa * PA_TO_PSI


def bar_to_psi(pressure_bar: ArrayLike) -> ArrayLike:
    """Convert pressure from bar to psi."""
    return pressure_bar * BAR_TO_PSI


def psi_to_bar(pressure_psi: ArrayLike) -> ArrayLike:
    """Convert pressure from psi to bar."""
    return pressure_psi * PSI_TO_BAR


def hydrostatic_pressure(
    density: ArrayLike,
    height: ArrayLike,
    gravity: float = G_STANDARD,
) -> ArrayLike:
    """Pressure rise down a static column, ``Δp = rho * g * h``.

    This is gauge pressure relative to the pressure at the column top.
    It does not evaluate pipeline-code acceptance. An executable synthetic
    basis is in ``docs/examples/pipeline-hydrostatic-pressure-basis.md``.

    Parameters
    ----------
    density : float or array-like
        Fluid density in kg/m^3.
    height : float or array-like
        Vertical column height in metres, positive downward from the top;
        use the elevation difference rather than an absolute datum.
    gravity : float
        Gravitational acceleration in m/s^2 (default G_STANDARD = 9.80665).

    Returns
    -------
    float or np.ndarray
        Pressure in pascals (Pa).
    """
    for name, value in (("density", density), ("height", height), ("gravity", gravity)):
        non_negative_values(name, value)
    return density * gravity * height


def seabed_pressure(
    density: ArrayLike,
    height: ArrayLike,
    surface_pressure: ArrayLike = 0.0,
    gravity: float = G_STANDARD,
) -> ArrayLike:
    """Bottom pressure on the supplied surface-pressure reference.

    ``p_seabed = p_surface + rho * g * h``

    The result is absolute only when surface pressure is absolute.
    A gauge surface input gives a gauge result; the default gives only
    the column pressure rise. No atmospheric pressure is added implicitly.
    This calculation does not evaluate pipeline-code acceptance.

    Parameters
    ----------
    density : float or array-like
        Fluid density in kg/m^3.
    height : float or array-like
        Vertical column height in metres, positive downward from the top;
        use the elevation difference rather than an absolute datum.
    surface_pressure : float or array-like
        Pressure at the top in Pa, using the intended absolute or gauge
        reference (default zero returns the column pressure rise).
    gravity : float
        Gravitational acceleration in m/s^2 (default G_STANDARD = 9.80665).

    Returns
    -------
    float or np.ndarray
        Seabed (bottom) pressure in pascals (Pa).

    Raises
    ------
    ValueError
        If ``surface_pressure`` is not finite (NaN or infinity), is complex
        (including a complex element in an object array), holds a nested
        array or record in an object array, is a structured (record) array,
        is text, bytes or a time value (``"abc"``, numeric text such as
        ``"100"``, ``np.timedelta64``), or cannot be converted to float
        (such as ``None``); a negative gauge value is allowed. Also if
        ``surface_pressure`` is empty (``[]`` or an empty array).

    A list or tuple of ``surface_pressure``, ``density``, ``height`` or ``gravity`` is
    validated and converted to a float array, so it combines elementwise
    as an array does (#9695). A scalar (including ``Decimal``, ``Fraction``
    and NumPy scalars) is converted to ``float``, and an object-dtype array
    to a float64 array (#9871); an object-dtype container with ``astype``
    (such as a pandas Series) is cast to float64 and keeps its type and
    labels; any other array is passed through unchanged.
    ``density``, ``height`` and ``gravity`` must be finite and non-negative;
    each is refused with ``ValueError`` on the same inputs as above, except
    that an empty one is not refused: it gives an empty result.
    """
    surface = finite_values("surface_pressure", surface_pressure)
    if surface.ndim and not surface.size:
        raise ValueError("surface_pressure must contain at least one value")
    checked = {
        "surface_pressure": (surface_pressure, surface),
        "density": (density, non_negative_values("density", density)),
        "height": (height, non_negative_values("height", height)),
        "gravity": (gravity, non_negative_values("gravity", gravity)),
    }
    values = {}
    for name, (raw, numbers) in checked.items():
        # A scalar, list, tuple or object array (Decimal, Fraction, big int)
        # is replaced by its validated float64 form (#9871).
        if numbers.ndim == 0:
            raw = float(numbers)
        elif isinstance(raw, (list, tuple)) or (
            type(raw) is np.ndarray and raw.dtype == object
        ):
            raw = numbers
        elif getattr(raw, "dtype", None) == object and hasattr(raw, "astype"):
            # A container such as a pandas Series keeps its type and labels,
            # so it still aligns by label with the other inputs.
            raw = raw.astype(np.float64)
        values[name] = raw
    return values["surface_pressure"] + hydrostatic_pressure(
        values["density"], values["height"], values["gravity"]
    )
