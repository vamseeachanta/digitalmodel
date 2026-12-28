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
with the caller carrying the model state, and
:func:`penetration_history_response` switches modes over a penetration
history (pp. 2-3, Figure 1).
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
from scipy.optimize import brentq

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
# preceding uplift started). penetration_history_response, at the end,
# switches modes and carries the state over a penetration history.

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
    while the unbounded resistance is not negative. After reversal under
    suction, A_UL may become negative as Pu-suc approaches zero. Eq (6)
    needs a positive denominator. With negative A_UL only the suction-decay
    bound is established, and only when it governs. At loss of contact
    (z = 0) the reaction is zero. Returns the bounded and unbounded resistance,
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
    if z == 0.0:
        return {
            "resistance_kn_per_m": 0.0, "unbounded_kn_per_m": 0.0,
            "lower_bound_kn_per_m": 0.0, "suction_limited": False,
            "reference": CYCLIC_REFERENCE,
        }
    pu_z0 = ultimate_penetration_resistance_kn_per_m(penetration_m=z0, **soil)
    if pu_z0 == 0.0 or not math.isfinite(pu_z0):
        raise SeabedSoilModelError("undefined A_UL denominator Pu(z0)")
    if p0 > pu_z0 and not math.isclose(p0, pu_z0, rel_tol=1e-12):
        raise SeabedSoilModelError("start_resistance_kn_per_m exceeds Pu(z0)")
    span = p0 - pu_suc
    a_ul = span / pu_z0
    dzeta = (z0 - z) * k_max / d
    denominator = a_ul + dzeta
    if p0 < -f_suc * pu_z0 or denominator <= 0.0 or not math.isfinite(denominator):
        raise SeabedSoilModelError(
            "uplift needs a start resistance within the suction limit and a positive Eq (6) denominator")
    unbounded = p0 - dzeta / denominator * span
    if z_p0 is None:
        if unbounded < 0.0:
            raise SeabedSoilModelError(
                "the uplift resistance is negative here: give suction_start_penetration_m "
                "(zP=0, the largest penetration at which suction has started)")
        bound = pu_suc
    else:
        bound = math.exp(min(0.0, (z - z_p0) / (lam * z_max))) * pu_suc
    limited = unbounded < bound
    if a_ul < 0.0 and not limited:
        # A negative A_UL puts H_UL outside 0 to 1, so Eq (5) no longer lies
        # between P0 and Pu-suc(z). Below the suction-decay bound the bound
        # governs; above it (past the singularity A_UL + delta_zeta = 0) the
        # value can reach many times Pu(z) and is not established.
        raise SeabedSoilModelError(
            f"uplift resistance not established: A_UL = {a_ul!r} is negative and Eq (5) "
            f"gives {unbounded!r} kN/m above the suction bound {bound!r} kN/m")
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
        if not z0 <= z_star <= z_max:
            raise SeabedSoilModelError(
                "uplift_start_penetration_m must lie between start and maximum penetration")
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
    z_max = max(z_max, z)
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


# --- Mode switching over a penetration history (pp. 2-3, Figure 1) ---

HISTORY_REFERENCE = (
    "Randolph and Quiggin (2009), OMAE2009-79259, Penetration Modes and Figure 1, "
    "pp. 2-3: mode switching; Eqs (1)-(14) per mode"
)
NOT_IN_CONTACT = "not_in_contact"
INITIAL_PENETRATION = "initial_penetration"
UPLIFT = "uplift"
REPENETRATION = "repenetration"


def _suction_start_in_step(args: dict, upper: float, lower: float) -> float | None:
    """Find the deepest crossing even if suction ends before the sample."""
    z0, p0 = args["start_penetration_m"], args["start_resistance_kn_per_m"]
    if p0 < 0 or not args["f_suc"] or lower >= upper:
        return None  # Already in suction, no suction capacity or no motion.
    if p0 == 0:
        return z0

    d, su, rho = args["contact_diameter_m"], args["su_mudline_kpa"], args["su_gradient_kpa_per_m"]
    pu0 = ultimate_penetration_resistance_kn_per_m(
        penetration_m=z0, contact_diameter_m=d, su_mudline_kpa=su,
        su_gradient_kpa_per_m=rho, a=args["a"], b=args["b"])
    c = p0 * d / (pu0 * args["k_max"])
    limit = z0 - c

    def unbounded(z):
        return uplift_resistance_kn_per_m(penetration_m=z, **args)["unbounded_kn_per_m"]

    def slope(z, power):
        # Derivative of (limit - z) Pu(z), scaled by z / Pu(z).
        strength_term = rho * z / (su + rho * z) if su else 1.0
        return (limit - z) * (power + strength_term) - z

    # Eqs (5)-(7): suction iff (limit - z) f_suc Pu(z) > c P0.
    # On each bearing-factor branch the left side has a single maximum.
    # Bracket the first zero on its deeper side, starting with the deep branch.
    edge = _SHALLOW_Z_OVER_D * d
    for lo, hi, power in ((max(lower, edge), upper, args["b"]), (lower, min(upper, edge), 0.5)):
        if hi <= lo or lo >= limit or slope(hi, power) >= 0:
            continue
        peak = lo if slope(lo, power) <= 0 else brentq(slope, lo, hi, args=(power,))
        if unbounded(peak) < 0 <= unbounded(hi):
            return brentq(unbounded, peak, hi, xtol=1e-15)
    return None


def penetration_history_response(
    *, penetrations_m: object, contact_diameter_m: float, su_mudline_kpa: float,
    su_gradient_kpa_per_m: float, a: float, b: float, k_max: float, f_suc: float,
    lambda_suc: float, lambda_rep: float,
) -> dict:
    """Seabed resistance of one pipe element over a penetration history [kN/m].

    Mode switching of Randolph and Quiggin (2009), pp. 2-3 and Figure 1. The
    first entry is the static position: Initial Penetration if the
    penetration is positive, Not In Contact otherwise. Then, step by step:
    Not In Contact goes to Initial Penetration at the first positive
    penetration and to Repenetration at any later contact; Initial
    Penetration and Repenetration go to Uplift when the penetration
    decreases; Uplift goes to Not In Contact when the penetration falls to
    zero or below and to Repenetration when it increases. An unchanged
    penetration keeps the mode. Each new episode starts at the previous
    step's penetration and resistance (z0, P0); z* is the start of the
    latest uplift.

    The state is carried as the paper defines it (p. 2): zmax is the largest
    penetration so far, and zP=0 the largest penetration at which suction
    has started during uplift, located inside the step where the unbounded
    uplift resistance crosses zero. Repenetration before any suction has
    started is refused, because Eq (14) needs zP=0 and the paper defines it
    only after suction has started (not established). The search for zP=0
    includes the in-contact part of a step that ends out of contact.
    An uplift step with a negative A_UL whose Eq (5) value lies above the
    suction-decay bound is refused as not established (see uplift_resistance_kn_per_m).

    ``penetrations_m`` is a non-empty array of finite values (negative
    means above the mudline). The soil extra buoyancy, Eq (15), is not
    included; :func:`soil_extra_buoyancy_kn_per_m` gives it per step.
    Returns per-step arrays of penetration, resistance, zmax and zP=0 (NaN
    before suction has started) and the list of modes.
    """
    try:
        z_hist = validate.finite_values("penetrations_m", penetrations_m).ravel()
    except (TypeError, ValueError) as exc:
        raise SeabedSoilModelError(str(exc)) from exc
    if z_hist.size == 0:
        raise SeabedSoilModelError("penetrations_m must hold at least one value")
    soil = dict(contact_diameter_m=contact_diameter_m, su_mudline_kpa=su_mudline_kpa,
                su_gradient_kpa_per_m=su_gradient_kpa_per_m, a=a, b=b)
    _soil(contact_diameter_m, su_mudline_kpa, su_gradient_kpa_per_m)
    k_max = _checked(validate.positive, "k_max", k_max)
    f_suc = _fraction("f_suc", f_suc)
    lambda_suc = _checked(validate.positive, "lambda_suc", lambda_suc)
    lambda_rep = _checked(validate.non_negative, "lambda_rep", lambda_rep)

    n = z_hist.size
    modes: list[str] = []
    resistance = np.zeros(n)
    z_max_hist = np.zeros(n)
    z_p0_hist = np.full(n, np.nan)

    mode = None
    contacted = False
    z_max = 0.0
    z_p0 = None
    z0 = p0 = z_star = 0.0
    z_prev = p_prev = 0.0

    def ip(z):
        return initial_penetration_resistance_kn_per_m(penetration_m=z, k_max=k_max, **soil)

    for i, z in enumerate(float(v) for v in z_hist):
        try:
            if mode is None:  # static position
                mode = INITIAL_PENETRATION if z > 0.0 else NOT_IN_CONTACT
            elif mode == NOT_IN_CONTACT:
                if z > 0.0:
                    mode = REPENETRATION if contacted else INITIAL_PENETRATION
                    z0, p0 = 0.0, 0.0
            elif mode in (INITIAL_PENETRATION, REPENETRATION):
                if z < z_prev:
                    mode = UPLIFT
                    z0 = z_star = z_prev
                    p0 = p_prev
            elif mode == UPLIFT and z > z_prev:
                mode = REPENETRATION
                z0, p0 = z_prev, p_prev

            if mode == NOT_IN_CONTACT:
                p = 0.0
            elif mode == INITIAL_PENETRATION:
                contacted = True
                z_max = max(z_max, z)
                p = ip(z)
            elif mode == UPLIFT:
                args = dict(start_penetration_m=z0, start_resistance_kn_per_m=p0,
                            max_penetration_m=z_max, suction_start_penetration_m=z_max,
                            k_max=k_max, f_suc=f_suc, lambda_suc=lambda_suc, **soil)
                start = _suction_start_in_step(args, z_prev, max(z, z_p0 or 0.0))
                if start is not None:
                    z_p0 = start
                if z <= 0.0:
                    mode = NOT_IN_CONTACT
                    p = 0.0
                else:
                    args["suction_start_penetration_m"] = z_p0
                    p = uplift_resistance_kn_per_m(penetration_m=z, **args)["resistance_kn_per_m"]
            else:  # REPENETRATION
                if z_p0 is None:
                    raise SeabedSoilModelError(
                        "repenetration before any suction has started: zP=0 and so "
                        "Eq (14) are not established")
                contacted = True
                p = repenetration_resistance_kn_per_m(
                    penetration_m=z, start_penetration_m=z0, start_resistance_kn_per_m=p0,
                    uplift_start_penetration_m=z_star, max_penetration_m=z_max,
                    suction_start_penetration_m=z_p0, k_max=k_max, lambda_suc=lambda_suc,
                    lambda_rep=lambda_rep, **soil)["resistance_kn_per_m"]
                z_max = max(z_max, z)
        except SeabedSoilModelError as exc:
            raise SeabedSoilModelError(f"step {i} (penetration {z!r} m): {exc}") from exc
        modes.append(mode)
        resistance[i] = p
        z_max_hist[i] = z_max
        if z_p0 is not None:
            z_p0_hist[i] = z_p0
        z_prev, p_prev = z, p

    return {
        "penetration_m": z_hist,
        "mode": modes,
        "resistance_kn_per_m": resistance,
        "max_penetration_m": z_max_hist,
        "suction_start_penetration_m": z_p0_hist,
        "reference": HISTORY_REFERENCE,
        "note": "soil extra buoyancy (Eq 15) excluded",
    }
