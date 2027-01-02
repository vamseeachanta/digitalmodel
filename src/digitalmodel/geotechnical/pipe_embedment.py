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
effects, which increase the as-laid embedment. ``touchdown_embedment`` adds the
touchdown load concentration through the lay factor::

      k_lay = 0.6 + 0.4 (EI k / T0^2)^0.25 >= 1,  valid for T0 > (3 sqrt(EI) W)^(2/3)

with ``k = Qv(z)/z`` the secant seabed stiffness and ``T0`` the effective lay
tension at touchdown; the as-laid embedment is the penetration where
``Qv(z) = k_lay(z) W``. Provenance as above: groundhog 0.15.0
``lay_touchdown_factor`` (its ``seabed_stiffness`` argument is Qv/W, so its
``EI k W / (z T0^2)`` is the same group), citing DNV-RP-F114 without a clause.
Dynamic lay effects (vessel motion, cyclic remoulding) are still excluded.
``static_embedment_method1`` adds DNV-RP-F114 undrained method 1 (bearing
capacity with a strength gradient, depth factor and buoyancy); see the block
above that function for its equations and the source of F.
Units: m, kPa, kN/m3, kN/m, kN, kN m2.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.common import validate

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


@dataclass(frozen=True)
class TouchdownEmbedmentResult:
    penetration_m: float
    z_over_d: float
    resistance_kn_per_m: float
    lay_factor: float
    static_penetration_m: float
    minimum_lay_tension_kn: float
    drainage: str
    reference: str = REFERENCE + "; lay_touchdown_factor"
    clause_locator: str = NOT_ESTABLISHED
    note: str = "touchdown load concentration included; dynamic lay effects excluded"


# Upper bound on the drained friction angle: assumed (an implementation bound),
# the top of the range groundhog 0.15.0 ``embedment_drained`` validates
# (15-50 degrees). Not a DNV-RP-F114 limit; exp(pi tan phi) overflows a float
# above about 89.746 degrees.
MAX_FRICTION_ANGLE_DEG = 50.0


def _checked(check, name: str, value: object, *args: object, **kwargs: object) -> float:
    """Run a ``digitalmodel.common.validate`` check; report a refusal as PipeEmbedmentError."""
    try:
        return check(name, value, *args, **kwargs)
    except (TypeError, ValueError) as exc:
        raise PipeEmbedmentError(str(exc)) from exc


def contact_width_m(diameter_m: float, penetration_m: float) -> float:
    """Pipe-soil contact width B: the chord at the seabed, D once z >= D/2.

    Accepted domain: D a real, finite, positive scalar (``validate.positive``)
    and z real, finite, non-negative (``validate.non_negative``), Python or
    NumPy. Booleans, NumPy booleans, masked values, NaN, infinities, None,
    text, arrays, complex, datetime and timedelta values are refused.
    """
    d = _checked(validate.positive, "diameter_m", diameter_m)
    z = _checked(validate.non_negative, "penetration_m", penetration_m)
    if z >= d / 2:
        return d
    # Close to D/2, roundoff can otherwise put B/D above the domain of asin.
    return min(d, 2.0 * math.sqrt(d * z - z * z))


def penetrated_area_m2(diameter_m: float, penetration_m: float) -> float:
    """Displaced soil area Abm: circular segment, then D per metre below D/2.

    Accepted domain as :func:`contact_width_m`.
    """
    d = _checked(validate.positive, "diameter_m", diameter_m)
    z = _checked(validate.non_negative, "penetration_m", penetration_m)
    if z >= d / 2:
        return math.pi * d * d / 8.0 + d * (z - d / 2)
    b = contact_width_m(d, z)
    theta = math.atan2(b, d - 2.0 * z)
    return theta * d * d / 4.0 - b * d / 4.0 * math.cos(theta)


def undrained_penetration_resistance_kn_per_m(
    diameter_m: float, penetration_m: float, su_invert_kpa: float,
    gamma_submerged_kn_per_m3: float,
) -> float:
    """Undrained soft-clay penetration resistance Qv [kN/m] at penetration z.

    Accepted domain: D and su positive, z and gamma' non-negative, each a
    real, finite Python or NumPy scalar (``validate``); booleans, NumPy
    booleans, masked values, NaN, infinities, None, text, arrays, complex,
    datetime and timedelta values are refused.
    """
    d = _checked(validate.positive, "diameter_m", diameter_m)
    z = _checked(validate.non_negative, "penetration_m", penetration_m)
    su = _checked(validate.positive, "su_invert_kpa", su_invert_kpa)
    g = _checked(validate.non_negative, "gamma_submerged_kn_per_m3", gamma_submerged_kn_per_m3)
    a, b, c, e_exp, f = _UNDRAINED_COEFFS
    bearing = min(a * (z / d) ** b, c * (10.0 * z / d) ** e_exp)
    buoyancy = f * g * penetrated_area_m2(d, z) / (d * su)
    return (bearing + buoyancy) * d * su


def drained_penetration_resistance_kn_per_m(
    diameter_m: float, penetration_m: float, gamma_submerged_kn_per_m3: float,
    friction_angle_deg: float,
) -> float:
    """Drained penetration resistance Qv [kN/m] with Vesic N_gamma.

    Accepted domain: D and gamma' positive, z non-negative, friction angle in
    (0, MAX_FRICTION_ANGLE_DEG] = (0, 50] degrees (upper bound assumed, see
    the constant), each a real, finite Python or NumPy scalar (``validate``);
    booleans, NumPy booleans, masked values, NaN, infinities, None, text,
    arrays, complex, datetime and timedelta values are refused.
    """
    d = _checked(validate.positive, "diameter_m", diameter_m)
    z = _checked(validate.non_negative, "penetration_m", penetration_m)
    g = _checked(validate.positive, "gamma_submerged_kn_per_m3", gamma_submerged_kn_per_m3)
    phi_deg = _checked(validate.in_range, "friction_angle_deg", friction_angle_deg,
                       0.0, MAX_FRICTION_ANGLE_DEG, low_inclusive=False)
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
    The D/2 undrained limit follows groundhog 0.15.0 (the form "may underestimate
    the penetration resistance" beyond half the diameter); the z <= D drained
    limit is assumed (an implementation bound, no source states it).

    Accepted domain: real, finite Python or NumPy scalars (``validate``):
    diameter and weight positive; undrained su_mudline positive, su_gradient
    and gamma' non-negative; drained gamma' positive and friction angle in
    (0, 50] degrees (upper bound assumed); ``drainage`` exactly 'undrained' or
    'drained'. Booleans, NumPy booleans, masked values, NaN, infinities, None,
    text, arrays, complex, datetime and timedelta values are refused for every
    input the chosen drainage uses; a soil input of the other drainage is not
    read.
    """
    d = _checked(validate.positive, "diameter_m", diameter_m)
    w = _checked(validate.positive, "submerged_weight_kn_per_m", submerged_weight_kn_per_m)
    if drainage == "undrained":
        if su_mudline_kpa is None or su_gradient_kpa_per_m is None:
            raise PipeEmbedmentError(
                "undrained embedment needs su_mudline_kpa and su_gradient_kpa_per_m")
        su0 = _checked(validate.positive, "su_mudline_kpa", su_mudline_kpa)
        k = _checked(validate.non_negative, "su_gradient_kpa_per_m", su_gradient_kpa_per_m)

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


def _lay_factor_form(ei: float, k: float, t0: float) -> float:
    """Raw form 0.6 + 0.4 (EI k / T0^2)^0.25, before the k_lay >= 1 limit."""
    return 0.6 + 0.4 * (ei * k / (t0 * t0)) ** 0.25


def minimum_lay_tension_kn(bending_stiffness_knm2: float, submerged_weight_kn_per_m: float) -> float:
    """Lowest lay tension for which the lay-factor form applies: (3 sqrt(EI) W)^(2/3)."""
    ei = _checked(validate.positive, "bending_stiffness_knm2", bending_stiffness_knm2)
    w = _checked(validate.positive, "submerged_weight_kn_per_m", submerged_weight_kn_per_m)
    return (3.0 * math.sqrt(ei) * w) ** (2.0 / 3.0)


def _check_lay_tension(ei: float, w: float, t0: float) -> float:
    t_min = minimum_lay_tension_kn(ei, w)
    # The fractional power can round down at equality (e.g. 36 kN).
    if t0 <= t_min or t0 * t0 * t0 <= 9.0 * ei * w * w:
        raise PipeEmbedmentError(
            f"lay_tension_kn {t0:g} kN is not above the minimum {t_min:.4g} kN "
            "for the lay-factor form")
    return t_min


def touchdown_lay_factor(
    *, bending_stiffness_knm2: float, secant_stiffness_kpa: float,
    lay_tension_kn: float, submerged_weight_kn_per_m: float,
) -> float:
    """Touchdown load concentration k_lay = 0.6 + 0.4 (EI k / T0^2)^0.25.

    ``secant_stiffness_kpa`` is Qv/z in kN/m per m. A lay tension at or below the
    minimum, or a factor below 1, is outside the form and refused.

    Accepted domain: every input a real, finite, positive Python or NumPy
    scalar (``validate.positive``); booleans, NumPy booleans, masked values,
    NaN, infinities, None, text, complex, datetime and timedelta values are
    refused, as is a lay tension not above (3 sqrt(EI) W)^(2/3).
    """
    ei = _checked(validate.positive, "bending_stiffness_knm2", bending_stiffness_knm2)
    k = _checked(validate.positive, "secant_stiffness_kpa", secant_stiffness_kpa)
    t0 = _checked(validate.positive, "lay_tension_kn", lay_tension_kn)
    w = _checked(validate.positive, "submerged_weight_kn_per_m", submerged_weight_kn_per_m)
    _check_lay_tension(ei, w, t0)
    k_lay = _lay_factor_form(ei, k, t0)
    if k_lay < 1.0:
        raise PipeEmbedmentError(
            f"lay factor {NOT_ESTABLISHED}: the form gives {k_lay:.4g} < 1")
    return k_lay


def touchdown_embedment(
    *, diameter_m: float, submerged_weight_kn_per_m: float, drainage: str,
    gamma_submerged_kn_per_m3: float, bending_stiffness_knm2: float,
    lay_tension_kn: float, su_mudline_kpa: float | None = None,
    su_gradient_kpa_per_m: float | None = None,
    friction_angle_deg: float | None = None,
) -> TouchdownEmbedmentResult:
    """As-laid embedment where Qv(z) = k_lay(z) W, with k = Qv(z)/z.

    Starts from :func:`static_embedment` (same soil inputs and method limits)
    and bisects the residual Qv(z) - k_lay(z) W between the static penetration
    and the method limit. At static
    penetration a factor below 1 is refused and k_lay = 1 gives the static root.
    Deeper, Qv > W, so flooring the factor at 1 cannot create a root, even
    where Qv/z increases with depth. A concentrated load beyond the limit is
    refused as not established.

    Accepted domain: real, finite Python or NumPy scalars (``validate``):
    diameter, weight, EI and lay tension positive; undrained su_mudline
    positive, su_gradient and gamma' non-negative; drained gamma' positive and
    friction angle in (0, 50] degrees (upper bound assumed); ``drainage`` exactly 'undrained' or
    'drained'. Booleans, NumPy booleans, masked values, NaN, infinities, None,
    text, complex, datetime and timedelta values are refused for active inputs.
    """
    if not isinstance(drainage, str) or drainage not in ("undrained", "drained"):
        raise PipeEmbedmentError(
            f"drainage must be 'undrained' or 'drained', got {drainage!r}")
    d = _checked(validate.positive, "diameter_m", diameter_m)
    w = _checked(validate.positive, "submerged_weight_kn_per_m", submerged_weight_kn_per_m)
    ei = _checked(validate.positive, "bending_stiffness_knm2", bending_stiffness_knm2)
    t0 = _checked(validate.positive, "lay_tension_kn", lay_tension_kn)
    if drainage == "undrained":
        if su_mudline_kpa is None or su_gradient_kpa_per_m is None:
            raise PipeEmbedmentError(
                "undrained embedment needs su_mudline_kpa and su_gradient_kpa_per_m")
        gamma = _checked(validate.non_negative, "gamma_submerged_kn_per_m3",
                         gamma_submerged_kn_per_m3)
        su0 = _checked(validate.positive, "su_mudline_kpa", su_mudline_kpa)
        grad = _checked(validate.non_negative, "su_gradient_kpa_per_m", su_gradient_kpa_per_m)
        phi = None
    else:
        if friction_angle_deg is None:
            raise PipeEmbedmentError("drained embedment needs friction_angle_deg")
        gamma = _checked(validate.positive, "gamma_submerged_kn_per_m3",
                         gamma_submerged_kn_per_m3)
        phi = _checked(validate.in_range, "friction_angle_deg", friction_angle_deg,
                       0.0, MAX_FRICTION_ANGLE_DEG, low_inclusive=False)
        su0 = grad = None
    static = static_embedment(
        diameter_m=d, submerged_weight_kn_per_m=w, drainage=drainage,
        gamma_submerged_kn_per_m3=gamma, su_mudline_kpa=su0,
        su_gradient_kpa_per_m=grad, friction_angle_deg=phi)
    t_min = _check_lay_tension(ei, w, t0)

    if drainage == "undrained":

        def qv(z: float) -> float:
            return undrained_penetration_resistance_kn_per_m(d, z, su0 + grad * z, gamma)

        z_max = d / 2
    else:

        def qv(z: float) -> float:
            return drained_penetration_resistance_kn_per_m(d, z, gamma, phi)

        z_max = d

    lo = static.penetration_m
    k_static = _lay_factor_form(ei, qv(lo) / lo, t0)
    if k_static < 1.0:
        raise PipeEmbedmentError(
            f"lay factor {NOT_ESTABLISHED}: the form gives {k_static:.4g} < 1 "
            f"at the static embedment z = {lo:.6g} m")

    def k_lay(z: float) -> float:
        return max(1.0, _lay_factor_form(ei, qv(z) / z, t0))

    if qv(z_max) < k_lay(z_max) * w:
        raise PipeEmbedmentError(
            f"as-laid embedment {NOT_ESTABLISHED}: k_lay W exceeds the resistance "
            f"at the method limit z = {z_max:g} m")
    hi = z_max
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if qv(mid) < k_lay(mid) * w:
            lo = mid
        else:
            hi = mid
        if hi - lo <= 1e-12 * d:
            break
    z = 0.5 * (lo + hi)
    q = qv(z)
    return TouchdownEmbedmentResult(
        penetration_m=z, z_over_d=z / d, resistance_kn_per_m=q, lay_factor=q / w,
        static_penetration_m=static.penetration_m, minimum_lay_tension_kn=t_min,
        drainage=drainage)


# --- Undrained method 1: bearing capacity with a strength gradient ----------
#
#   Qv     = Qv0 (1 + d_ca) + gamma' Abm
#   Qv0    = F (Nc su0 + rho B/4) B
#   z_su0  = 0 for z < D/2 (1 - sqrt(2)/2), else z + D/2 (sqrt(2) - 1) - B/2
#   su0    = su_mudline + rho z_su0
#   d_ca   = 0.3 (su1/su2) arctan(z_su0/B),  su1 = (su_mudline + su0)/2,  su2 = Qv0/(B Nc)
#
# Provenance: equations read from groundhog 0.15.0 ``embedment_undrained_method1``
# (GPL-3.0; equations only, no code or tabulated data copied), citing
# DNV-RP-F114 without an edition or clause.
# F: groundhog 0.15.0 cites DNV-RP-F114 for the method and interpolates F on
# two unlabelled arrays; that they come from a DNV-RP-F114 figure is assumed
# (groundhog states no origin). Here F is the closed-form fit that groundhog
# 0.15.0 ``verticalcapacity_undrained_api`` attributes to API RP 2GEO (2011)
# for the Davis and Booker (1973) strength-gradient correction (as in
# mudmat_linear_su); both attributions are assumed, not read from the
# standards. The fit is interpolated linearly on roughness r. Over
# x = rho B / su0 in [0, 10] it differs from groundhog's F arrays by at
# most 1.6 %. Clause locators for DNV-RP-F114 and API RP 2GEO are not
# established.

METHOD1_REFERENCE = (
    "DNV-RP-F114 undrained method 1 (bearing capacity), equations as implemented "
    "in groundhog 0.15.0 embedment_undrained_method1, which cites DNV-RP-F114 "
    "for the method; groundhog's F arrays assumed to come from a DNV-RP-F114 "
    "figure (groundhog states no origin); F here is the "
    "closed-form fit of Davis and Booker (1973) that groundhog attributes to "
    "API RP 2GEO (2011), assumed, not read from the standards"
)
_F_X_MAX = 10.0
# Limit of the rough fit as x -> infinity, 2.56 - 0.713; the smooth limit is
# 1.372 + 0.128 = 1.5. Used only as an assumed upper bound of F where x > 10
# (groundhog's F arrays stay below it up to their last point, x 15.9).
_F_UPPER_BOUND = 2.56 - 0.713


def _f_fit(x: float, r: float) -> float:
    """Closed-form F at x >= 0 and roughness r in [0, 1], without checks."""
    f_smooth = 1.372 + 0.07 * x - math.sqrt((-0.128 + 0.07 * x) ** 2 + 0.342 ** 2)
    f_rough = 2.56 + 0.457 * x - math.sqrt((0.713 + 0.457 * x) ** 2 + 1.38 ** 2)
    return f_smooth + r * (f_rough - f_smooth)


def _fit_edge(x_of, inside: float, outside: float) -> float:
    """Point next to x = 10 on the x <= 10 side, given x(inside) <= 10 < x(outside).

    Bisects until the two ends are adjacent floats; ``inside`` and ``outside``
    are finite floats, in either order.
    """
    for _ in range(2100):
        mid = 0.5 * (inside + outside)
        if mid == inside or mid == outside:
            break
        if x_of(mid) <= _F_X_MAX:
            inside = mid
        else:
            outside = mid
    return inside


def _in_unit_interval(name: str, value: object) -> float:
    return validate.in_range(name, value, 0.0, 1.0)


def roughness_factor_f(strength_group: float, roughness: float) -> float:
    """Davis and Booker (1973) strength-gradient factor F at x = rho B / su0.

    Closed-form fit (attributed to API RP 2GEO by groundhog, assumed), linear
    on roughness r between smooth (0) and rough (1).

    Accepted domain: ``strength_group`` a real, finite, non-negative Python or
    NumPy scalar (``validate.non_negative``) not above 10, where the fit is
    established; ``roughness`` real and finite in [0, 1]
    (``validate.in_range``). Booleans, NumPy booleans, masked values, NaN,
    infinities, None, text, complex, datetime and timedelta values are refused.
    """
    x = _checked(validate.non_negative, "strength_group", strength_group)
    r = _checked(_in_unit_interval, "roughness", roughness)
    if x > _F_X_MAX:
        raise PipeEmbedmentError(
            f"F {NOT_ESTABLISHED}: rho B / su0 = {x:.4g} is outside the fit range "
            f"[0, {_F_X_MAX:g}]")
    return _f_fit(x, r)


def _method1_inputs(diameter_m, su_mudline_kpa, su_gradient_kpa_per_m,
                    gamma_submerged_kn_per_m3, bearing_capacity_factor, roughness):
    return (
        _checked(validate.positive, "diameter_m", diameter_m),
        _checked(validate.positive, "su_mudline_kpa", su_mudline_kpa),
        _checked(validate.non_negative, "su_gradient_kpa_per_m", su_gradient_kpa_per_m),
        _checked(validate.non_negative, "gamma_submerged_kn_per_m3",
                 gamma_submerged_kn_per_m3),
        _checked(validate.positive, "bearing_capacity_factor", bearing_capacity_factor),
        _checked(_in_unit_interval, "roughness", roughness),
    )


def _method1_terms(d: float, z: float, su_m: float, rho: float, g: float, nc: float,
                   f_of_x) -> dict:
    """Method 1 terms at penetration z for checked floats; F from ``f_of_x(x)``."""
    b = contact_width_m(d, z)
    abm = penetrated_area_m2(d, z)
    if z < d / 2 * (1 - math.sqrt(2) / 2):
        z_su0 = 0.0
    else:
        z_su0 = z + d / 2 * (math.sqrt(2) - 1) - b / 2
    su0 = su_m + rho * z_su0
    x = rho * b / su0
    f = f_of_x(x)
    if b == 0.0:
        return {"resistance_kn_per_m": 0.0, "Qv0_kn_per_m": 0.0, "F": f, "d_ca": 0.0,
                "B_m": 0.0, "z_su0_m": z_su0, "su0_kpa": su0, "Abm_m2": abm,
                "strength_group": x}
    qv0 = f * (nc * su0 + 0.25 * rho * b) * b
    su1 = 0.5 * (su_m + su0)
    su2 = qv0 / (b * nc)
    d_ca = 0.3 * (su1 / su2) * math.atan(z_su0 / b)
    return {"resistance_kn_per_m": qv0 * (1.0 + d_ca) + g * abm, "Qv0_kn_per_m": qv0,
            "F": f, "d_ca": d_ca, "B_m": b, "z_su0_m": z_su0, "su0_kpa": su0,
            "Abm_m2": abm, "strength_group": x}


def undrained_method1_resistance_kn_per_m(
    *, diameter_m: float, penetration_m: float, su_mudline_kpa: float,
    su_gradient_kpa_per_m: float, gamma_submerged_kn_per_m3: float,
    bearing_capacity_factor: float = 5.14, roughness: float = 0.67,
) -> dict:
    """Undrained method 1 penetration resistance Qv [kN/m] and its terms.

    Returns a value for any z >= 0; the method limit z <= D/2 is enforced
    only by :func:`static_embedment_method1` (groundhog does the same). A
    penetration where x = rho B / su0 > 10 is refused: F is not established.

    Accepted domain: real, finite Python or NumPy scalars (``validate``):
    diameter, su_mudline and Nc positive; penetration, su_gradient and gamma'
    non-negative; roughness in [0, 1]. Booleans, NumPy booleans, masked
    values, NaN, infinities, None, text, complex, datetime and timedelta
    values are refused for every input.
    """
    d, su_m, rho, g, nc, r = _method1_inputs(
        diameter_m, su_mudline_kpa, su_gradient_kpa_per_m, gamma_submerged_kn_per_m3,
        bearing_capacity_factor, roughness)
    z = _checked(validate.non_negative, "penetration_m", penetration_m)
    return _method1_terms(d, z, su_m, rho, g, nc, lambda x: roughness_factor_f(x, r))


def static_embedment_method1(
    *, diameter_m: float, submerged_weight_kn_per_m: float, su_mudline_kpa: float,
    su_gradient_kpa_per_m: float, gamma_submerged_kn_per_m3: float,
    bearing_capacity_factor: float = 5.14, roughness: float = 0.67,
) -> EmbedmentResult:
    """Penetration where method 1 Qv(z) equals the submerged weight, by bisection.

    Limited to z <= D/2, as the soft-clay form in :func:`static_embedment`; a
    weight that needs a deeper embedment is refused as not established.
    Quasi-static: touchdown load concentration and dynamic lay are excluded.

    F is established only for x = rho B / su0 <= 10. With a small su_mudline
    x exceeds 10 over a stretch of shallow z and falls below it deeper (x is
    at most 2/(sqrt(2) - 1) = 4.83 at z = D/2). The search therefore uses
    F(min(x, 10)), a lower bound because F rises with x. A root where
    x > 10 is refused.

    When the final bracket straddles x = 10, the solver compares W with Qv
    at that boundary. At the shallow crossing, x rises through 10 as depth
    increases. W <= Qv gives a root on the x <= 10 side and W > Qv is refused.
    At the deep crossing, x falls through 10, so W < Qv puts the lower-bound
    root on the x > 10 side.

    For a root at or beyond the deep crossing, the solver checks the upper
    resistance at the deep crossing using the assumed upper bound F = 1.847
    (the rough fit's limit). If this resistance is at least W, the solver
    refuses the load because a shallower crossing where x > 10 is possible.

    Accepted domain: finite real Python or NumPy scalars. Diameter, submerged
    weight, mudline strength and bearing capacity factor must be positive
    (``validate.positive``). Strength gradient and submerged unit weight must
    be non-negative (``validate.non_negative``). Roughness must lie in [0, 1]
    (``validate.in_range``).
    """
    d, su_m, rho, g, nc, r = _method1_inputs(
        diameter_m, su_mudline_kpa, su_gradient_kpa_per_m, gamma_submerged_kn_per_m3,
        bearing_capacity_factor, roughness)
    w = _checked(validate.positive, "submerged_weight_kn_per_m", submerged_weight_kn_per_m)

    def lower(z: float) -> dict:
        return _method1_terms(d, z, su_m, rho, g, nc, lambda x: _f_fit(min(x, _F_X_MAX), r))

    def qv(z: float) -> float:
        return lower(z)["resistance_kn_per_m"]

    def x_of(z: float) -> float:
        return lower(z)["strength_group"]

    z_max = d / 2
    q_max = qv(z_max)  # x(D/2) <= 4.83, so F is established here
    if q_max < w:
        raise PipeEmbedmentError(
            f"embedment {NOT_ESTABLISHED}: weight {w} kN/m exceeds the method 1 "
            f"resistance {q_max:.4g} kN/m at the limit z = {z_max:g} m")
    lo, hi = 0.0, z_max
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if qv(mid) < w:
            lo = mid
        else:
            hi = mid
        if hi - lo <= 1e-12 * d:
            break
    # The bracket [lo, hi] may straddle a fit boundary x = 10. Its midpoint
    # alone would then decide the result, so locate the boundary and compare
    # W with Qv there (Qv is established up to the boundary, not past it).
    x_lo, x_hi = x_of(lo), x_of(hi)
    if x_lo <= _F_X_MAX < x_hi:
        edge = _fit_edge(x_of, lo, hi)
        if qv(edge) < w:
            raise PipeEmbedmentError(
                f"F {NOT_ESTABLISHED}: weight {w} kN/m exceeds Qv = {qv(edge):.10g} kN/m "
                f"at the fit boundary rho B / su0 = {_F_X_MAX:g} (z = {edge:.6g} m); "
                f"the root lies where rho B / su0 > {_F_X_MAX:g}")
        hi = edge
    elif x_hi <= _F_X_MAX < x_lo:
        edge = _fit_edge(x_of, hi, lo)
        if qv(edge) < w:
            lo = edge
        else:
            lo = hi = edge  # root at the edge; the stretch check below decides
    z = 0.5 * (lo + hi)
    x_root = x_of(z)
    if x_root > _F_X_MAX:
        raise PipeEmbedmentError(
            f"F {NOT_ESTABLISHED}: rho B / su0 = {x_root:.4g} at the root z = {z:.6g} m "
            f"is outside the fit range [0, {_F_X_MAX:g}]")
    # x(z) rises, then falls (one peak on [0, D/2]); find the peak below the root.
    a, c = 0.0, z
    for _ in range(200):
        m1, m2 = a + (c - a) / 3, c - (c - a) / 3
        if x_of(m1) < x_of(m2):
            a = m1
        else:
            c = m2
        if c - a <= 1e-12 * d:
            break
    z_peak = 0.5 * (a + c)
    if x_of(z_peak) > _F_X_MAX:
        # Deepest edge of the x > 10 stretch below the root (taken on the x <= 10 side).
        a, c = z_peak, z
        for _ in range(200):
            mid = 0.5 * (a + c)
            if x_of(mid) > _F_X_MAX:
                a = mid
            else:
                c = mid
            if c - a <= 1e-12 * d:
                break
        # Qv at a fixed F does not decrease with z, so its value at the edge
        # bounds Qv over the whole stretch.
        q_up = _method1_terms(d, c, su_m, rho, g, nc, lambda x: _F_UPPER_BOUND)[
            "resistance_kn_per_m"]
        if q_up >= w:
            raise PipeEmbedmentError(
                f"embedment {NOT_ESTABLISHED}: with F up to {_F_UPPER_BOUND:.4g}, Qv "
                f"could reach {w} kN/m where rho B / su0 > {_F_X_MAX:g} "
                f"(z <= {c:.6g} m), outside the fit range")
    return EmbedmentResult(
        penetration_m=z, z_over_d=z / d, resistance_kn_per_m=qv(z),
        drainage="undrained_method1", reference=METHOD1_REFERENCE)
