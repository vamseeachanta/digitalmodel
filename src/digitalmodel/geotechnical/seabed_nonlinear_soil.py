"""Initial-penetration backbone of the non-linear seabed soil model (#7322).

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
penetration mode, which is what is implemented here. The uplift, suction
decay and repenetration modes (the degradation under cyclic touchdown
contact) and the soil extra buoyancy force (Eq 15) are not implemented.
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
