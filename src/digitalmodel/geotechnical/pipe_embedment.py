"""Static as-laid pipe embedment from penetration resistance (#7322).

The embedment is the penetration ``z`` at which the vertical penetration
resistance per unit length ``Qv(z)`` equals the pipe's submerged weight.
Two resistance forms are implemented, both attributed to DNV-RP-F114
(Pipe-soil interaction for submarine pipelines):

* undrained, deepwater soft clay::

      Qv = [min(6 (z/D)^0.25, 3.4 (10 z/D)^0.5) + 1.5 gamma' Abm / (D su)] D su

  with ``su`` the undrained shear strength at the pipe invert, taken here
  from a linear profile ``su = su_mudline + gradient * z``;
* drained, bearing-capacity form::

      Qv = 0.5 gamma' N_gamma B^2 + z0 gamma' Nq dq B

  with ``Nq = exp(pi tan phi) tan^2(45 + phi/2)``, Vesic
  ``N_gamma = 2 (Nq + 1) tan phi``, ``dq = 1 + 1.2 (z0/B) tan phi (1 - sin phi)^2``
  and ``z0`` the depth below the active Rankine wedge.

Provenance: the equations and coefficients were read from the open-source
implementation groundhog 0.15.0 (``groundhog.pipelinescables.stability.penetration``,
GPL-3.0; equations only, no code copied), which cites DNV-RP-F114 without an
edition or clause. The DNV-RP-F114 edition and clause locators are not
established: the standard could not be opened from this run. Agreement with
groundhog is a second-implementation check, not an independent validation.

The quasi-static result excludes touchdown load concentration and dynamic lay
effects, which increase the as-laid embedment. Units: m, kPa, kN/m3, kN/m.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

NOT_ESTABLISHED = "not established"
REFERENCE = (
    "DNV-RP-F114 (Pipe-soil interaction for submarine pipelines), equations as "
    "implemented in groundhog 0.15.0 pipelinescables.stability.penetration"
)

# Undrained soft-clay form: coefficients of min(a (z/D)^b, c (10 z/D)^d) + e * buoyancy.
_UNDRAINED_COEFFS = (6.0, 0.25, 3.4, 0.5, 1.5)


class PipeEmbedmentError(ValueError):
    """Invalid input, or an embedment outside the range of the method."""


@dataclass(frozen=True)
class EmbedmentResult:
    penetration_m: float
    z_over_d: float
    resistance_kn_per_m: float
    drainage: str
    reference: str = REFERENCE
    clause_locator: str = NOT_ESTABLISHED
    note: str = "quasi-static; touchdown load concentration and dynamic lay effects excluded"


def _finite(name: str, value: float, *, positive: bool = False) -> float:
    if isinstance(value, bool):
        raise PipeEmbedmentError(f"{name} must be a number, not a boolean")
    try:
        v = float(value)
    except (TypeError, ValueError) as exc:
        raise PipeEmbedmentError(f"{name} must be a number") from exc
    if not math.isfinite(v) or v < 0 or (positive and v == 0):
        raise PipeEmbedmentError(
            f"{name} must be finite and {'> 0' if positive else '>= 0'}, got {value!r}")
    return v


def contact_width_m(diameter_m: float, penetration_m: float) -> float:
    """Pipe-soil contact width B: the chord at the seabed, D once z >= D/2."""
    d = _finite("diameter_m", diameter_m, positive=True)
    z = _finite("penetration_m", penetration_m)
    if z >= d / 2:
        return d
    return 2.0 * math.sqrt(d * z - z * z)


def penetrated_area_m2(diameter_m: float, penetration_m: float) -> float:
    """Displaced soil area Abm: circular segment, then D per metre below D/2."""
    d = _finite("diameter_m", diameter_m, positive=True)
    z = _finite("penetration_m", penetration_m)
    if z >= d / 2:
        return math.pi * d * d / 8.0 + d * (z - d / 2)
    b = contact_width_m(d, z)
    theta = math.asin(b / d)
    return theta * d * d / 4.0 - b * d / 4.0 * math.cos(theta)


def undrained_penetration_resistance_kn_per_m(
    diameter_m: float, penetration_m: float, su_invert_kpa: float,
    gamma_submerged_kn_per_m3: float,
) -> float:
    """Undrained soft-clay penetration resistance Qv [kN/m] at penetration z."""
    d = _finite("diameter_m", diameter_m, positive=True)
    z = _finite("penetration_m", penetration_m)
    su = _finite("su_invert_kpa", su_invert_kpa, positive=True)
    g = _finite("gamma_submerged_kn_per_m3", gamma_submerged_kn_per_m3)
    a, b, c, e_exp, f = _UNDRAINED_COEFFS
    bearing = min(a * (z / d) ** b, c * (10.0 * z / d) ** e_exp)
    buoyancy = f * g * penetrated_area_m2(d, z) / (d * su)
    return (bearing + buoyancy) * d * su


def drained_penetration_resistance_kn_per_m(
    diameter_m: float, penetration_m: float, gamma_submerged_kn_per_m3: float,
    friction_angle_deg: float,
) -> float:
    """Drained penetration resistance Qv [kN/m] with Vesic N_gamma."""
    d = _finite("diameter_m", diameter_m, positive=True)
    z = _finite("penetration_m", penetration_m)
    g = _finite("gamma_submerged_kn_per_m3", gamma_submerged_kn_per_m3, positive=True)
    phi_deg = _finite("friction_angle_deg", friction_angle_deg, positive=True)
    if phi_deg >= 90:
        raise PipeEmbedmentError("friction_angle_deg must be below 90")
    phi = math.radians(phi_deg)
    nq = math.exp(math.pi * math.tan(phi)) * math.tan(math.pi / 4 + phi / 2) ** 2
    n_gamma = 2.0 * (nq + 1.0) * math.tan(phi)
    b = contact_width_m(d, z)
    wedge = math.pi / 4 + phi / 2
    if z < d / 2 * (1 - math.cos(wedge)):
        z0 = 0.0
    else:
        z0 = z - d / 2 + (d / 2 / math.sin(wedge) - b / 2) * math.tan(wedge)
    if b == 0.0:
        return 0.0
    dq = 1.0 + 1.2 * (z0 / b) * math.tan(phi) * (1 - math.sin(phi)) ** 2
    return 0.5 * g * n_gamma * b * b + z0 * g * nq * dq * b


def static_embedment(
    *, diameter_m: float, submerged_weight_kn_per_m: float, drainage: str,
    gamma_submerged_kn_per_m3: float, su_mudline_kpa: float | None = None,
    su_gradient_kpa_per_m: float | None = None,
    friction_angle_deg: float | None = None,
) -> EmbedmentResult:
    """Penetration where Qv(z) equals the submerged weight, by bisection.

    ``drainage='undrained'`` needs ``su_mudline_kpa`` and ``su_gradient_kpa_per_m``
    and is limited to z <= D/2 (the form may understate resistance deeper);
    ``drainage='drained'`` needs ``friction_angle_deg`` and is limited to z <= D.
    A weight that needs a deeper embedment is refused as not established.
    """
    d = _finite("diameter_m", diameter_m, positive=True)
    w = _finite("submerged_weight_kn_per_m", submerged_weight_kn_per_m, positive=True)
    if drainage == "undrained":
        if su_mudline_kpa is None or su_gradient_kpa_per_m is None:
            raise PipeEmbedmentError(
                "undrained embedment needs su_mudline_kpa and su_gradient_kpa_per_m")
        su0 = _finite("su_mudline_kpa", su_mudline_kpa, positive=True)
        k = _finite("su_gradient_kpa_per_m", su_gradient_kpa_per_m)

        def qv(z: float) -> float:
            return undrained_penetration_resistance_kn_per_m(
                d, z, su0 + k * z, gamma_submerged_kn_per_m3)

        z_max = d / 2
    elif drainage == "drained":
        if friction_angle_deg is None:
            raise PipeEmbedmentError("drained embedment needs friction_angle_deg")

        def qv(z: float) -> float:
            return drained_penetration_resistance_kn_per_m(
                d, z, gamma_submerged_kn_per_m3, friction_angle_deg)

        z_max = d
    else:
        raise PipeEmbedmentError(
            f"drainage must be 'undrained' or 'drained', got {drainage!r}")

    q_max = qv(z_max)
    if q_max < w:
        raise PipeEmbedmentError(
            f"embedment {NOT_ESTABLISHED}: weight {w} kN/m exceeds the resistance "
            f"{q_max:.4g} kN/m at the method limit z = {z_max:g} m")
    lo, hi = 0.0, z_max
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if qv(mid) < w:
            lo = mid
        else:
            hi = mid
        if hi - lo <= 1e-12 * d:
            break
    z = 0.5 * (lo + hi)
    return EmbedmentResult(
        penetration_m=z, z_over_d=z / d, resistance_kn_per_m=qv(z), drainage=drainage)
