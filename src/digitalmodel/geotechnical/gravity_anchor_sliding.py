"""Sliding and bearing screens for a rectangular gravity (deadweight) anchor, one term per function.

Drained sliding (API RP 2GEO (2011) Sec. 7.5 and DNV Classification Note
30.4 (1992) Sec. 4, shallow foundations):

* base friction ``H_f = max(0, (W' - V) tan(phi'))``, with ``W'`` the
  submerged weight and ``V`` the simultaneous uplift;
* passive earth coefficient ``K_p = tan^2(45 + phi'/2)`` and the drained
  horizontal soil reaction factor ``K_rd = K_p - 1/K_p`` (passive less active,
  ``K_a = 1/K_p``);
* resistance on the embedded front face of depth ``D`` and width ``B``,
  ``H_s = 1/2 K_rd gamma' D^2 B``.

Undrained (clay): sliding ``H_u = s_u A'`` and bearing
``Q_u = s_u N_c K_c A'`` (``N_c`` the bearing factor, ``K_c`` the product of
shape/depth/inclination factors, both inputs).

Line load at the padeye: a tension ``T`` at angle ``theta`` above the
horizontal has horizontal part ``T cos(theta)`` and uplift ``T sin(theta)``.

Units: any consistent set (kN, m, kPa, kN/m3).
"""

from __future__ import annotations

import math
import operator
from fractions import Fraction

__all__ = [
    "submerged_weight",
    "line_load_components",
    "base_friction_resistance",
    "passive_earth_coefficient",
    "drained_reaction_factor",
    "drained_front_resistance",
    "undrained_sliding_resistance",
    "undrained_bearing_capacity",
    "factor_of_safety",
]


def _check_phi(phi_deg: float) -> float:
    phi = _finite("phi_deg", phi_deg)
    if not 0.0 <= phi < 90.0:
        raise ValueError(f"friction angle must be in [0, 90) degrees, got {phi_deg}")
    return math.radians(phi)


def _finite(name: str, value) -> float:
    """The value as a finite Python float, else ``ValueError`` (``TypeError`` for text or complex).

    A boolean is refused: ``True`` would otherwise be read as 1 (a 1 deg
    friction angle, a 1 kPa strength). An integer too large for a float is
    refused with ``ValueError`` instead of the ``OverflowError`` of ``float()``.
    """
    # A zero-dimensional object array hides the scalar type from dtype checks.
    if getattr(value, "ndim", None) == 0 and value.dtype.kind == "O":
        value = value[()]
    _check_real(name, value)
    if isinstance(value, bool) or getattr(getattr(value, "dtype", None), "kind", None) == "b":
        raise ValueError(f"{name} must be a number, not a boolean, got {bool(value)}")
    try:
        out = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got an integer too large for a float") from None
    if not math.isfinite(out):
        raise ValueError(f"{name} must be finite, got {value}")
    return out


def _check_nonnegative(**values: float) -> tuple[float, ...]:
    """Refuse NaN, infinite or negative inputs (a NaN would pass ``< 0`` checks).

    Returns the values as Python floats, in order, so that the arithmetic that
    follows never runs in a fixed-width NumPy dtype (``np.uint32(100) -
    np.uint32(200)`` wraps to ``2**32 - 100``; ``np.int16(300) * np.int16(300)``
    wraps to 24,464).
    """
    out = []
    for name, value in values.items():
        number = _finite(name, value)
        if not number >= 0.0:
            raise ValueError(f"{name} must be finite and >= 0, got {value}")
        out.append(number)
    return tuple(out)


def _check_real(name: str, value) -> None:
    """Refuse complex numbers and text, which ``float()`` would otherwise accept.

    ``float(np.complex128(9 + nan*1j))`` returns 9.0 with only a warning, so a
    NaN imaginary part would be dropped and a check could pass on a load that
    is not a number. ``float("5")`` would read text as a number.
    """
    kind = getattr(getattr(value, "dtype", None), "kind", None)
    if isinstance(value, (complex, str, bytes)) or kind in ("c", "S", "U"):
        raise TypeError(f"{name} must be a real number, got {value!r}")


def _exact(value) -> int | Fraction:
    """The exact value of a checked input: integers as Python ``int``, floats as ``Fraction``.

    Converting a large integer to float first can lose units
    (``float(2**53 + 1) == 2**53``), so a difference of two loads is taken
    exactly and rounded once. Anything with ``__index__`` counts as an integer:
    Python ``int`` and ``bool``, NumPy integer scalars and 0-d NumPy integer
    arrays (which are not ``numbers.Integral``). Floats, 0-d float arrays and
    ``Fraction`` raise ``TypeError`` there and take the float path. Booleans
    never reach this function: ``_finite`` refuses them first.
    """
    try:
        return operator.index(value)
    except TypeError:
        return Fraction(float(value))


def submerged_weight(mass: float, volume: float, water_density: float, gravity: float = 1.0) -> float:
    """``(m - rho_w V) g``.

    The default ``gravity = 1`` returns a submerged mass (e.g. t), not a
    force; pass ``gravity = 9.80665`` (m/s2) for a weight in kN from t.
    Each input must be finite and >= 0; the result is negative for a body
    lighter than the water it displaces.
    """
    mass, volume, water_density, gravity = _check_nonnegative(
        mass=mass, volume=volume, water_density=water_density, gravity=gravity)
    return (mass - water_density * volume) * gravity


def line_load_components(tension: float, angle_above_horizontal_deg: float) -> tuple[float, float]:
    """Horizontal and vertical (uplift) parts ``(T cos theta, T sin theta)``.

    The tension must be finite and >= 0 and the angle finite.
    """
    (tension,) = _check_nonnegative(tension=tension)
    a = math.radians(_finite("angle_above_horizontal_deg", angle_above_horizontal_deg))
    return tension * math.cos(a), tension * math.sin(a)


def base_friction_resistance(submerged_weight_on_base: float, uplift: float, phi_deg: float) -> float:
    """Drained base friction ``max(0, (W' - V) tan phi')``."""
    _check_nonnegative(submerged_weight_on_base=submerged_weight_on_base, uplift=uplift)
    net = float(_exact(submerged_weight_on_base) - _exact(uplift))
    return max(0.0, net * math.tan(_check_phi(phi_deg)))


def passive_earth_coefficient(phi_deg: float) -> float:
    """Rankine passive coefficient ``tan^2(45 + phi/2)``."""
    phi = _check_phi(phi_deg)
    if phi == 0.0:
        return 1.0  # Exact cancellation of passive and active pressure.
    return math.tan(math.pi / 4.0 + 0.5 * phi) ** 2


def drained_reaction_factor(phi_deg: float) -> float:
    """Drained horizontal soil reaction factor ``K_rd = K_p - 1/K_p``."""
    kp = passive_earth_coefficient(phi_deg)
    return kp - 1.0 / kp


def drained_front_resistance(reaction_factor: float, submerged_unit_weight: float, depth: float,
                             width: float) -> float:
    """Front-face resistance ``1/2 K_rd gamma' D^2 B``."""
    gamma, depth, width = _check_nonnegative(submerged_unit_weight=submerged_unit_weight, depth=depth,
                                             width=width)
    return 0.5 * _finite("reaction_factor", reaction_factor) * gamma * depth**2 * width


def undrained_sliding_resistance(undrained_shear_strength: float, effective_area: float) -> float:
    """Undrained sliding resistance ``s_u A'``."""
    su, area = _check_nonnegative(undrained_shear_strength=undrained_shear_strength,
                                  effective_area=effective_area)
    return su * area


def undrained_bearing_capacity(undrained_shear_strength: float, bearing_factor: float,
                               correction_factor: float, effective_area: float) -> float:
    """Undrained bearing capacity ``s_u N_c K_c A'``."""
    su, nc, kc, area = _check_nonnegative(undrained_shear_strength=undrained_shear_strength,
                                          bearing_factor=bearing_factor, correction_factor=correction_factor,
                                          effective_area=effective_area)
    return su * nc * kc * area


def factor_of_safety(resistance: float, load: float) -> float:
    """``resistance / load``, with a finite resistance >= 0 and a finite load > 0."""
    (resistance,) = _check_nonnegative(resistance=resistance)
    load = _finite("load", load)
    if not load > 0.0:
        raise ValueError(f"load must be > 0, got {load}")
    return resistance / load
