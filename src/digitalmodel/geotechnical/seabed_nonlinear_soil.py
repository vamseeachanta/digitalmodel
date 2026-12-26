"""Non-linear seabed soil model for catenary pipe contact (#7322).

The Randolph and Quiggin (2009) hysteretic model of catenary pipe-seabed
contact: "Non-linear hysteretic seabed model for catenary pipeline contact",
OMAE2009-79259, Eqs (1), (3) and (4) on p. 4 (public copy at
www.orcina.com/wp-content/uploads/OMAE2009-79259.pdf, retrieved 25 Dec 2026),
restated in the OrcaFlex help topic "Seabed nonlinear soil model theory"::

    su(z) = su0 + rho z
    Nc    = a (z/D)^b                    for z/D >= 0.1
    Nc    = Nc(0.1) (10 z/D)^0.5         for z/D <  0.1
    Pu(z) = Nc su(z) D                   ultimate penetration resistance
    zeta  = z / (D / Kmax)
    P(z)  = zeta / (1 + zeta) Pu(z)      initial penetration mode

``D`` is the contact diameter. The static analysis uses only the initial
penetration mode. The uplift, suction-decay and repenetration modes
(Eqs (2), (5) to (14), the degradation under cyclic touchdown contact) and
the soil extra buoyancy force (Eq (15)) are given per mode further down,
with the caller carrying the model state; mode switching over a time
history is not implemented.
The paper gives typical, not default, values (p. 5: (a, b) from (5, 0.2)
to (6.5, 0.3), rounded (6, 0.25); Kmax 150 to 250 for soft clay, p. 4), so
the caller gives a, b and Kmax with their source. The normalised secant
stiffness (P/z)/(Pu/D) = Kmax/(1 + zeta) reproduces the paper's 167, 100
and 40 at z/D = 0.001, 0.005 and 0.02 for Kmax = 200 (p. 5). Units: m,
kPa, kN/m.
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.common import validate

NOT_ESTABLISHED = "not established"
REFERENCE = (
    "Randolph and Quiggin (2009), OMAE2009-79259, Eqs (1), (3), (4): non-linear "
    "seabed model, initial penetration mode"
)
_SHALLOW_Z_OVER_D = 0.1


class SeabedSoilModelError(ValueError):
    """Invalid input to the non-linear seabed soil model."""


def _checked(check, name: str, value: object) -> float:
    try:
        return check(name, value)
    except (TypeError, ValueError) as exc:
        raise SeabedSoilModelError(str(exc)) from exc


def bearing_factor(z_over_d: float, *, a: float, b: float) -> float:
    """Bearing factor Nc(z/D); z/D within 1e-9 of 0.1 counts as on the edge.

    Accepted domain: z/D non-negative, a and b positive, each a real finite
    Python or NumPy scalar (``validate``).
    """
    x = _checked(validate.non_negative, "z_over_d", z_over_d)
    a = _checked(validate.positive, "a", a)
    b = _checked(validate.positive, "b", b)
    if x >= _SHALLOW_Z_OVER_D or math.isclose(x, _SHALLOW_Z_OVER_D, rel_tol=1e-9):
        return a * x ** b
    return a * _SHALLOW_Z_OVER_D ** b * (10.0 * x) ** 0.5


def _soil(contact_diameter_m, su_mudline_kpa, su_gradient_kpa_per_m):
    d = _checked(validate.positive, "contact_diameter_m", contact_diameter_m)
    su0 = _checked(validate.non_negative, "su_mudline_kpa", su_mudline_kpa)
    rho = _checked(validate.non_negative, "su_gradient_kpa_per_m", su_gradient_kpa_per_m)
    if su0 == 0.0 and rho == 0.0:
        raise SeabedSoilModelError(
            "the shear strength profile is zero: su_mudline_kpa and su_gradient_kpa_per_m "
            "cannot both be 0")
    return d, su0, rho


def ultimate_penetration_resistance_kn_per_m(
    *, penetration_m: float, contact_diameter_m: float, su_mudline_kpa: float,
    su_gradient_kpa_per_m: float, a: float, b: float,
) -> float:
    """Ultimate penetration resistance Pu(z) = Nc(z/D) su(z) D [kN/m].

    Accepted domain: penetration, su_mudline and su_gradient non-negative (not
    both strengths zero); contact diameter, a and b positive; each a real
    finite Python or NumPy scalar. Booleans, NumPy booleans, masked values,
    NaN, infinities, None, text, complex, datetime and timedelta are refused.
    """
    z = _checked(validate.non_negative, "penetration_m", penetration_m)
    d, su0, rho = _soil(contact_diameter_m, su_mudline_kpa, su_gradient_kpa_per_m)
    return bearing_factor(z / d, a=a, b=b) * (su0 + rho * z) * d


def initial_penetration_resistance_kn_per_m(
    *, penetration_m: float, contact_diameter_m: float, su_mudline_kpa: float,
    su_gradient_kpa_per_m: float, a: float, b: float, k_max: float,
) -> float:
    """Initial-penetration resistance P(z) = zeta/(1 + zeta) Pu(z) [kN/m].

    Accepted domain: as :func:`ultimate_penetration_resistance_kn_per_m`, and
    ``k_max`` (normalised maximum stiffness) a positive real finite scalar.
    """
    k_max = _checked(validate.positive, "k_max", k_max)
    pu = ultimate_penetration_resistance_kn_per_m(
        penetration_m=penetration_m, contact_diameter_m=contact_diameter_m,
        su_mudline_kpa=su_mudline_kpa, su_gradient_kpa_per_m=su_gradient_kpa_per_m,
        a=a, b=b)
    zeta = float(penetration_m) * k_max / float(contact_diameter_m)
    return zeta / (1.0 + zeta) * pu


def initial_penetration_curve(
    *, penetrations_m: object, contact_diameter_m: float, su_mudline_kpa: float,
    su_gradient_kpa_per_m: float, a: float, b: float, k_max: float,
) -> dict:
    """Initial-penetration resistance and secant stiffness P/z at each penetration.

    ``penetrations_m`` is an array of non-negative finite values
    (``validate.non_negative_values``: booleans, masked entries, complex,
    text and time values are refused). The secant stiffness at z = 0 is its
    limit, 0, because P grows at least as fast as z^1.5 near the mudline.
    """
    z = _checked(validate.non_negative_values, "penetrations_m", penetrations_m)
    resistance = np.array([
        initial_penetration_resistance_kn_per_m(
            penetration_m=float(zi), contact_diameter_m=contact_diameter_m,
            su_mudline_kpa=su_mudline_kpa, su_gradient_kpa_per_m=su_gradient_kpa_per_m,
            a=a, b=b, k_max=k_max)
        for zi in z.ravel()
    ], dtype=float).reshape(z.shape)
    # The checks above ran for each entry; an empty array still checks the scalars.
    if z.size == 0:
        initial_penetration_resistance_kn_per_m(
            penetration_m=0.0, contact_diameter_m=contact_diameter_m,
            su_mudline_kpa=su_mudline_kpa, su_gradient_kpa_per_m=su_gradient_kpa_per_m,
            a=a, b=b, k_max=k_max)
    secant = np.divide(resistance, z, out=np.zeros_like(resistance), where=z > 0)
    return {
        "penetration_m": z,
        "resistance_kn_per_m": resistance,
        "secant_stiffness_kpa": secant,
        "reference": REFERENCE,
        "clause_locator": NOT_ESTABLISHED,
        "note": "initial penetration only; uplift, suction, repenetration and soil "
                "buoyancy excluded",
    }


# --- Uplift, suction decay, repenetration and extra buoyancy (Eqs 2, 5-15) ---
#
# Same paper, pp. 4-5. The caller carries the model state of one pipe element:
# z0 and P0 at the start of the current mode, zmax (largest ever penetration),
# zP=0 (largest penetration at which suction has started during uplift) and,
# for repenetration from a positive resistance, z* (penetration when the
# preceding uplift started). Mode switching and state tracking over a time
# history are not implemented here.

CYCLIC_REFERENCE = (
    "Randolph and Quiggin (2009), OMAE2009-79259, Eqs (2), (5)-(14): uplift, "
    "suction decay and repenetration modes"
)
BUOYANCY_REFERENCE = "Randolph and Quiggin (2009), OMAE2009-79259, Eq (15): soil extra buoyancy"
STANDARD_GRAVITY_M_S2 = 9.80665


def _fraction(name: str, value: object) -> float:
    return _checked(lambda n, v: validate.in_range(n, v, 0.0, 1.0), name, value)


def ultimate_suction_resistance_kn_per_m(
    *, penetration_m: float, contact_diameter_m: float, su_mudline_kpa: float,
    su_gradient_kpa_per_m: float, a: float, b: float, f_suc: float,
) -> float:
    """Ultimate suction resistance Pu-suc(z) = -f_suc Pu(z) [kN/m], Eq (2).

    ``f_suc`` is the suction resistance ratio, 0 to 1 (p. 5).
    """
    f = _fraction("f_suc", f_suc)
    return -f * ultimate_penetration_resistance_kn_per_m(
        penetration_m=penetration_m, contact_diameter_m=contact_diameter_m,
        su_mudline_kpa=su_mudline_kpa, su_gradient_kpa_per_m=su_gradient_kpa_per_m, a=a, b=b)


def _state(z, z0, z_max, z_p0, d):
    z = _checked(validate.non_negative, "penetration_m", z)
    z0 = _checked(validate.non_negative, "start_penetration_m", z0)
    z_max = _checked(validate.positive, "max_penetration_m", z_max)
    if z0 > z_max and not math.isclose(z0, z_max, rel_tol=1e-12):
        raise SeabedSoilModelError(
            f"start_penetration_m {z0!r} exceeds max_penetration_m {z_max!r}")
    if z_p0 is not None:
        z_p0 = _checked(validate.non_negative, "suction_start_penetration_m", z_p0)
        if z_p0 > z_max and not math.isclose(z_p0, z_max, rel_tol=1e-12):
            raise SeabedSoilModelError(
                f"suction_start_penetration_m {z_p0!r} exceeds max_penetration_m {z_max!r}")
    return z, z0, z_max, z_p0


def uplift_resistance_kn_per_m(
    *, penetration_m: float, start_penetration_m: float, start_resistance_kn_per_m: float,
    max_penetration_m: float, suction_start_penetration_m: float | None,
    contact_diameter_m: float, su_mudline_kpa: float, su_gradient_kpa_per_m: float,
    a: float, b: float, k_max: float, f_suc: float, lambda_suc: float,
) -> dict:
    """Uplift-mode resistance P(z) [kN/m], Eqs (5)-(9), with the suction-decay bound.

    ``P = P0 - H_UL (P0 - Pu-suc(z))``, ``H_UL = (zeta0 - zeta)/(A_UL + zeta0 - zeta)``,
    ``A_UL = (P0 - Pu-suc(z))/Pu(z0)``, limited below by
    ``Pmin = exp(min(0, (z - zP=0)/(lambda_suc zmax))) Pu-suc(z)``.

    The uplift runs from ``start_penetration_m`` (z0 > 0, resistance P0)
    upwards, so 0 <= z <= z0 <= zmax. ``suction_start_penetration_m`` is
    zP=0; ``None`` means suction has not started, which is accepted only
    while the unbounded resistance is not negative. P0 must exceed Pu-suc(z)
    so that A_UL is positive. Returns the bounded and unbounded resistance,
    the bound and whether it governs.
    """
    d, su0, rho = _soil(contact_diameter_m, su_mudline_kpa, su_gradient_kpa_per_m)
    z, z0, z_max, z_p0 = _state(penetration_m, start_penetration_m, max_penetration_m,
                                suction_start_penetration_m, d)
    if z0 == 0.0:
        raise SeabedSoilModelError("start_penetration_m must be above 0 for an uplift")
    if z > z0 and not math.isclose(z, z0, rel_tol=1e-12):
        raise SeabedSoilModelError(
            f"uplift needs penetration_m {z!r} at or above the start {z0!r} (z <= z0)")
    z = min(z, z0)
    p0 = _checked(validate.finite, "start_resistance_kn_per_m", start_resistance_kn_per_m)
    k_max = _checked(validate.positive, "k_max", k_max)
    lam = _checked(validate.positive, "lambda_suc", lambda_suc)
    soil = dict(contact_diameter_m=d, su_mudline_kpa=su0, su_gradient_kpa_per_m=rho, a=a, b=b)
    pu_suc = ultimate_suction_resistance_kn_per_m(penetration_m=z, f_suc=f_suc, **soil)
    pu_z0 = ultimate_penetration_resistance_kn_per_m(penetration_m=z0, **soil)
    span = p0 - pu_suc
    if span <= 0.0:
        raise SeabedSoilModelError(
            f"start_resistance_kn_per_m {p0!r} must exceed the ultimate suction "
            f"{pu_suc!r} kN/m at this penetration (A_UL would not be positive)")
    a_ul = span / pu_z0
    dzeta = (z0 - z) * k_max / d
    unbounded = p0 - dzeta / (a_ul + dzeta) * span
    if z_p0 is None:
        if unbounded < 0.0:
            raise SeabedSoilModelError(
                "the uplift resistance is negative here: give suction_start_penetration_m "
                "(zP=0, the largest penetration at which suction has started)")
        bound = pu_suc
    else:
        bound = math.exp(min(0.0, (z - z_p0) / (lam * z_max))) * pu_suc
    limited = unbounded < bound
    return {
        "resistance_kn_per_m": bound if limited else unbounded,
        "unbounded_kn_per_m": unbounded,
        "lower_bound_kn_per_m": bound,
        "suction_limited": limited,
        "reference": CYCLIC_REFERENCE,
    }


def repenetration_resistance_kn_per_m(
    *, penetration_m: float, start_penetration_m: float, start_resistance_kn_per_m: float,
    uplift_start_penetration_m: float, max_penetration_m: float,
    suction_start_penetration_m: float, contact_diameter_m: float, su_mudline_kpa: float,
    su_gradient_kpa_per_m: float, a: float, b: float, k_max: float, lambda_suc: float,
    lambda_rep: float,
) -> dict:
    """Repenetration-mode resistance P(z) [kN/m], Eqs (10)-(14), with its upper bound.

    ``P = P0 + H_RP (Pu(z) - P0)``, ``H_RP = (zeta - zeta0)/(A_RP + zeta - zeta0)``,
    ``A_RP = (Pu(z) - P0)/Pu*`` with ``Pu* = Pu(z)`` if P0 <= 0 and
    ``Pu(z*)`` if P0 > 0, limited above by
    ``Pmax = exp(min(0, (z - zP=0)/(lambda_suc zmax) - lambda_rep)) P_IP(z)``.

    The repenetration runs down from ``start_penetration_m`` (z0, P0), so
    z >= z0. ``uplift_start_penetration_m`` is z*. zmax is taken as the larger
    of ``max_penetration_m`` and z. ``suction_start_penetration_m`` (zP=0) is
    required: Eq (14) is not defined in the paper before suction has started.
    P0 must be below Pu(z) so that A_RP is positive.
    """
    d, su0, rho = _soil(contact_diameter_m, su_mudline_kpa, su_gradient_kpa_per_m)
    if suction_start_penetration_m is None:
        raise SeabedSoilModelError(
            "suction_start_penetration_m (zP=0) is required: the repenetration bound, "
            "Eq (14), is not established before suction has started")
    z, z0, z_max, z_p0 = _state(penetration_m, start_penetration_m, max_penetration_m,
                                suction_start_penetration_m, d)
    if z < z0 and not math.isclose(z, z0, rel_tol=1e-12):
        raise SeabedSoilModelError(
            f"repenetration needs penetration_m {z!r} at or below the start {z0!r} (z >= z0)")
    z = max(z, z0)
    z_max = max(z_max, z)
    z_star = _checked(validate.non_negative, "uplift_start_penetration_m",
                      uplift_start_penetration_m)
    p0 = _checked(validate.finite, "start_resistance_kn_per_m", start_resistance_kn_per_m)
    k_max = _checked(validate.positive, "k_max", k_max)
    lam_suc = _checked(validate.positive, "lambda_suc", lambda_suc)
    lam_rep = _checked(validate.non_negative, "lambda_rep", lambda_rep)
    soil = dict(contact_diameter_m=d, su_mudline_kpa=su0, su_gradient_kpa_per_m=rho, a=a, b=b)
    pu = ultimate_penetration_resistance_kn_per_m(penetration_m=z, **soil)
    if p0 > 0.0:
        if z_star == 0.0:
            raise SeabedSoilModelError(
                "uplift_start_penetration_m must be above 0 when start_resistance_kn_per_m > 0")
        pu_star = ultimate_penetration_resistance_kn_per_m(penetration_m=z_star, **soil)
    else:
        pu_star = pu
    span = pu - p0
    if span <= 0.0 or pu_star <= 0.0:
        raise SeabedSoilModelError(
            f"start_resistance_kn_per_m {p0!r} must be below Pu(z) = {pu!r} kN/m "
            "(A_RP would not be positive)")
    a_rp = span / pu_star
    dzeta = (z - z0) * k_max / d
    unbounded = p0 + dzeta / (a_rp + dzeta) * span
    p_ip = initial_penetration_resistance_kn_per_m(penetration_m=z, k_max=k_max, **soil)
    bound = math.exp(min(0.0, (z - z_p0) / (lam_suc * z_max) - lam_rep)) * p_ip
    limited = unbounded > bound
    return {
        "resistance_kn_per_m": bound if limited else unbounded,
        "unbounded_kn_per_m": unbounded,
        "upper_bound_kn_per_m": bound,
        "repenetration_limited": limited,
        "reference": CYCLIC_REFERENCE,
    }


def soil_extra_buoyancy_kn_per_m(
    *, penetration_m: float, contact_diameter_m: float,
    soil_saturated_density_kg_m3: float, seawater_density_kg_m3: float, f_b: float,
    gravity_m_s2: float = STANDARD_GRAVITY_M_S2,
) -> float:
    """Extra soil buoyancy f_b A_disp (rho_soil - rho_sea) g [kN/m], upwards, Eq (15).

    A_disp is the pipe cross-section below the seabed tangent plane: the
    circular segment of depth z for z < D, the full circle pi D^2/4 for
    z >= D. ``f_b`` shall not be below 1 (Archimedes, p. 5; about 1.5 from
    large-deformation FE, Randolph and White 2008b as cited there). The soil
    saturated density must exceed the seawater density.
    """
    z = _checked(validate.non_negative, "penetration_m", penetration_m)
    d = _checked(validate.positive, "contact_diameter_m", contact_diameter_m)
    rho_soil = _checked(validate.positive, "soil_saturated_density_kg_m3",
                        soil_saturated_density_kg_m3)
    rho_sea = _checked(validate.positive, "seawater_density_kg_m3", seawater_density_kg_m3)
    fb = _checked(validate.finite, "f_b", f_b)
    g = _checked(validate.positive, "gravity_m_s2", gravity_m_s2)
    if fb < 1.0:
        raise SeabedSoilModelError(f"f_b must be at least 1 (Archimedes), got {fb!r}")
    if rho_soil <= rho_sea:
        raise SeabedSoilModelError(
            "soil_saturated_density_kg_m3 must exceed seawater_density_kg_m3")
    r = d / 2.0
    if z >= d:
        area = math.pi * r * r
    else:
        area = r * r * math.acos((r - z) / r) - (r - z) * math.sqrt(max(0.0, 2.0 * r * z - z * z))
    return fb * area * (rho_soil - rho_sea) * g / 1000.0
