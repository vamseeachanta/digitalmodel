# ABOUTME: Holtrop-Mennen regression coefficients for resistance prediction
# ABOUTME: Intermediate coefficients c1-c16, m1, m2, lambda used by holtrop_mennen.py
"""
Holtrop-Mennen (1982) regression coefficients.

Source: J. Holtrop and G.G.J. Mennen, "An approximate power prediction method",
International Shipbuilding Progress 29 (335), 1982, pp. 166-170 (H82). Every
constant below was checked against the printed equations on pp. 166-168. The
address of the open copy and the check table are in
docs/domains/naval_architecture/holtrop-reference-qualification.md.

lcb_pct is the centre of buoyancy forward of 0.5 LWL as a percentage of LWL
(H82 p. 166), not relative to half the length between perpendiculars.
"""

import math

from digitalmodel.common import validate
from digitalmodel.naval_architecture._checks import finite, non_negative, positive

# --- Physical constants (SI) ---
RHO_SW = 1025.0
NU_SW = 1.1892e-6
G = 9.80665


def length_of_run(lwl: float, cp: float, lcb_pct: float) -> float:
    """Approximate length of run LR (m)."""
    positive(lwl=lwl, cp=cp)
    finite(lcb_pct=lcb_pct)
    return lwl * (1.0 - cp + 0.06 * cp * lcb_pct / (4.0 * cp - 1.0))


def coeff_c12(t_over_l: float) -> float:
    """Draft-ratio coefficient c12 (H82 p. 166)."""
    positive(t_over_l=t_over_l)
    if t_over_l < 0.02:
        return 0.479948
    elif t_over_l > 0.05:
        return t_over_l ** 0.2228446
    else:
        return 48.20 * (t_over_l - 0.02) ** 2.078 + 0.479948


def coeff_c13(cstern: int) -> float:
    """c13 = 1 + 0.003 * Cstern."""
    finite(cstern=cstern)
    return 1.0 + 0.003 * cstern


def coeff_c7(b_over_l: float) -> float:
    """Wave resistance coefficient c7 = f(B/LWL)."""
    if b_over_l < 0.11:
        return 0.229577 * b_over_l ** 0.33333
    elif b_over_l < 0.25:
        return b_over_l
    else:
        return 0.5 - 0.0625 / b_over_l


def half_angle_of_entrance(
    lwl: float, beam: float, cwp: float,
    cp: float, lcb_pct: float, lr: float, cb: float, *, draft: float,
) -> float:
    """Entrance half-angle iE in degrees (H82 p. 167), volume = L*B*T*Cb."""
    volume = lwl * beam * draft * cb
    return 1.0 + 89.0 * math.exp(
        -(lwl / beam) ** 0.80856
        * (1.0 - cwp) ** 0.30484
        * (1.0 - cp - 0.0225 * lcb_pct) ** 0.6367
        * (lr / beam) ** 0.34574
        * (100.0 * volume / lwl ** 3) ** 0.16302
    )


def coeff_c1(
    lwl: float, beam: float, draft: float,
    cb: float, cwp: float, cp: float,
    lcb_pct: float, lr: float,
) -> float:
    """Wave coefficient c1 (H82 p. 167)."""
    validate.positive("lr", lr)
    validate.in_range("cwp", cwp, 0, 1, low_inclusive=False, high_inclusive=False)
    _c7 = coeff_c7(beam / lwl)
    ie = half_angle_of_entrance(
        lwl, beam, cwp, cp, lcb_pct, lr, cb, draft=draft,
    )
    return (
        2223105.0 * _c7 ** 3.78613
        * (draft / beam) ** 1.07961
        * (90.0 - ie) ** (-1.37565)
    )


def coeff_c3(
    abt: float, beam: float, draft: float, tf: float, hb: float,
) -> float:
    """Bulbous bow coefficient c3 (H82 p. 167).

    hb is the height of the centre of the bulb area above the keel line.
    """
    non_negative(abt=abt, hb=hb)
    positive(beam=beam, draft=draft, tf=tf)
    if abt == 0.0:
        return 0.0
    return 0.56 * abt ** 1.5 / (beam * draft * (0.31 * math.sqrt(abt) + tf - hb))


def coeff_c2(c3_val: float) -> float:
    """c2 = exp(-1.89 * sqrt(c3)) (H82 p. 167)."""
    return math.exp(-1.89 * math.sqrt(c3_val))


def coeff_c4(t_over_l: float) -> float:
    """c4 = TF/LWL up to 0.04, else 0.04; TF is the forward draught (H82 p. 168)."""
    positive(t_over_l=t_over_l)
    return min(t_over_l, 0.04)


def coeff_c5(at: float, beam: float, draft: float, cm: float) -> float:
    """Transom coefficient c5, on the midship section area B*T*CM (H82 p. 167)."""
    non_negative(at=at)
    positive(beam=beam, draft=draft, cm=cm)
    if at == 0.0:
        return 1.0
    return 1.0 - 0.8 * at / (beam * draft * cm)


def coeff_c16(cp: float) -> float:
    """c16 = f(Cp) for exponent m1."""
    positive(cp=cp)
    if cp < 0.80:
        return 8.07981 * cp - 13.8673 * cp ** 2 + 6.984388 * cp ** 3
    else:
        return 1.73014 - 0.7067 * cp


def coeff_c15(l3_over_vol: float) -> float:
    """c15 = f(L^3/nabla) for exponent m2 (H82 p. 167).

    H82 prints the upper limit as 1727; the 1984 paper prints 1726.91, where the
    middle branch reaches zero.
    """
    positive(l3_over_vol=l3_over_vol)
    if l3_over_vol < 512.0:
        return -1.69385
    elif l3_over_vol > 1726.91:
        return 0.0
    else:
        return -1.69385 + (l3_over_vol ** (1.0 / 3.0) - 8.0) / 2.36


def exponent_m1(
    lwl: float, draft: float, beam: float,
    vol: float, cp: float,
) -> float:
    """Exponent m1 for wave resistance (H82 p. 167)."""
    positive(lwl=lwl, draft=draft, beam=beam, vol=vol, cp=cp)
    _c16 = coeff_c16(cp)
    return (
        0.0140407 * lwl / draft
        - 1.75254 * vol ** (1.0 / 3.0) / lwl
        - 4.79323 * beam / lwl
        - _c16
    )


def exponent_m2(cp: float, l3_over_vol: float, fn: float) -> float:
    """Exponent m2, the hump and hollow term of wave resistance (H82 p. 167)."""
    positive(cp=cp, l3_over_vol=l3_over_vol, fn=fn)
    return coeff_c15(l3_over_vol) * cp ** 2 * math.exp(-0.1 * fn ** (-2))


def lambda_wave(lwl: float, beam: float, cp: float) -> float:
    """Wave resistance lambda coefficient."""
    positive(lwl=lwl, beam=beam, cp=cp)
    l_over_b = lwl / beam
    if l_over_b < 12.0:
        return 1.446 * cp - 0.03 * l_over_b
    else:
        return 1.446 * cp - 0.36
