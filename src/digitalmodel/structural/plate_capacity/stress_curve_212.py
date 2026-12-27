"""Arithmetic audit of PlateBuckling_212.py, revision 7ff12fff, stress curves.

The empirical coefficients, fixed strip sizes and stress range are assumed.
A source edition, clause and branch selection rule are not established.
These alternatives cannot establish a design resistance.
"""

from dataclasses import dataclass, field
from math import sqrt

from digitalmodel.common import validate


@dataclass(frozen=True)
class StressCurve212:
    """Raw ordinates (psi), strip areas (in²) and forces (lbf) in script notation."""

    x1: float
    n: float
    sig_cr10: float
    sig_cr11: float
    sig_cr12: float
    a_1: float
    a_2: float
    a_3: float
    p_1: float
    P_2: float
    p_3: float
    capacity_status: str = field(default="NOT_EVALUATED", init=False)


def stress_curve_212(
    *,
    b_p: float,
    t_p: float,
    k_5: float,
    x2: float,
    sig_y: float,
    sig_1: float,
    sig_2: float,
) -> StressCurve212:
    """Evaluate the legacy alternatives without selecting a governing curve.

    b_p and t_p are positive inches. k_5 and the independent second abscissa
    x2 are positive and dimensionless. The assumed example domain is compression
    from zero through yield (psi). Raw curve values may exceed yield.
    """
    b_p = validate.positive("b_p", b_p)
    t_p = validate.positive("t_p", t_p)
    k_5 = validate.positive("k_5", k_5)
    x2 = validate.positive("x2", x2)
    sig_y = validate.positive("sig_y", sig_y)
    sig_1 = validate.in_range("sig_1", sig_1, 0, sig_y)
    sig_2 = validate.in_range("sig_2", sig_2, 0, sig_y)

    x1 = validate.positive("x1 from b_p, t_p and k_5", (b_p / t_p) / sqrt(k_5))
    n = validate.positive("n from sig_y", sig_y / 4770)
    sig_cr10 = validate.positive("sig_cr10", 1.8 * sig_y - n * x1)
    # Multiplication lets the finite check catch overflow as well as underflow.
    first, second = 4434 / x1, 4434 / x2
    sig_cr11 = validate.positive("sig_cr11 from x1", first * first)
    sig_cr12 = validate.positive("sig_cr12 from x2", second * second)

    # These three example strips have their own fixed thickness of 0.250 in.
    a_1, a_2, a_3 = 20 * 0.25, 5 * 0.25, 4.5 * 0.25
    p_1 = validate.positive("p_1", a_1 * sig_cr12)
    p_3 = validate.non_negative("p_3", a_2 * sig_1)
    P_2 = validate.non_negative("P_2", p_3 + a_3 * sig_2)
    return StressCurve212(
        x1=x1,
        n=n,
        sig_cr10=sig_cr10,
        sig_cr11=sig_cr11,
        sig_cr12=sig_cr12,
        a_1=a_1,
        a_2=a_2,
        a_3=a_3,
        p_1=p_1,
        P_2=P_2,
        p_3=p_3,
    )
