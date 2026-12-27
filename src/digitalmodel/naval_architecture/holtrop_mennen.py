# ABOUTME: Holtrop-Mennen (1982) statistical resistance prediction method
# ABOUTME: RT = RF(1+k1) + RAPP + RW + RB + RTR + RA for ship powering
"""Holtrop-Mennen resistance prediction, 1982 formulation.

H82: J. Holtrop and G.G.J. Mennen, "An approximate power prediction method",
International Shipbuilding Progress 29 (335), 1982, pp. 166-170. The numerical
example on p. 170 (total 1793.26 kN) is reproduced component by component in
tests/naval_architecture/test_holtrop_published_example.py.

H84: J. Holtrop, "A statistical re-analysis of resistance and propulsion data",
International Shipbuilding Progress 31 (363), 1984 (pages 272-276 not checked
against the publisher). Two limits are taken from its section 2, "Re-analysis of
resistance test results". It suggests a wave formula that "closely resembles the
original formula" of H82 "up to a Froude number of 0.4"; this module applies that
limit to the H82 formula. It also says hB "should not exceed the upper limit of
0.6 TF". Both were read in the MARIN reprint held in an open university copy
(docs/domains/naval_architecture/holtrop-reference-qualification.md, SHA-256
3bcdf413...), not in the publisher's text. Its revised form factor and revised
wave exponent m4 are not used; H84 prints no example.
"""

import math
import warnings

import numpy as np

from digitalmodel.common import validate

from digitalmodel.naval_architecture.holtrop_coefficients import (
    G,
    NU_SW,
    RHO_SW,
    coeff_c1,
    coeff_c2,
    coeff_c3,
    coeff_c4,
    coeff_c5,
    coeff_c12,
    coeff_c13,
    exponent_m1,
    exponent_m2,
    lambda_wave,
    length_of_run,
)
from digitalmodel.naval_architecture.resistance import ittc_1957_cf


#: Upper Froude number of the low-speed wave formula that H84 section 2 suggests,
#: which closely resembles the H82 formula used here (read in the MARIN reprint).
FN_MAX_WAVE = 0.4

#: Upper limit of bulb centre height over forward draught (H84 section 2, read
#: in the MARIN reprint).
HB_OVER_TF_MAX = 0.6

#: Hull-form envelope over all ship types of the method, (low, high). Secondary
#: source: W.R. Gaafer, Int. J. Interdisciplinary Research and Innovations 9 (1),
#: 2021, p. 4 (limitation table by ship type). H82 and H84 print no such table, so
#: a value outside is flagged by range_flags and not refused.
FORM_ENVELOPE = {"Cp": (0.55, 0.85), "L/B": (3.9, 9.5), "B/T": (2.1, 4.0)}

#: Stern shape parameters tabulated in H82 p. 166.
CSTERN_RANGE = (-10, 10)


def _validate_positive(**kwargs: float) -> None:
    """Raise ValueError if any argument is non-finite or non-positive."""
    for name, value in kwargs.items():
        # NA-07: NaN passes ``value <= 0``; finiteness is checked explicitly.
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and positive, got {value}")


def _validate_coefficient(**kwargs: float) -> None:
    """Raise ValueError unless each hull form coefficient is finite in (0, 1]."""
    for name, value in kwargs.items():
        if not math.isfinite(value) or not 0.0 < value <= 1.0:
            raise ValueError(f"{name} must be finite and in (0, 1], got {value}")


def _validate_finite(**kwargs: float) -> None:
    """Raise ValueError if any argument is non-finite."""
    for name, value in kwargs.items():
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value}")


def _validate_non_negative(**kwargs: float) -> None:
    """Raise ValueError if any argument is non-finite or negative."""
    for name, value in kwargs.items():
        if not math.isfinite(value) or value < 0:
            raise ValueError(f"{name} must be finite and >= 0, got {value}")


def _validate_bulb(abt: float, tf: float, hb: float) -> None:
    """Refuse a bulb outside 0 <= hB <= 0.6 TF (H84 section 2)."""
    _validate_non_negative(abt=abt, hb=hb)
    _validate_positive(tf=tf)
    if abt == 0.0:
        return
    if hb > HB_OVER_TF_MAX * tf:
        raise ValueError(
            f"bulb centre height hb = {hb} exceeds {HB_OVER_TF_MAX} tf = "
            f"{HB_OVER_TF_MAX * tf}, the upper limit of the method"
        )


def _run_length(lwl: float, cp: float, lcb_pct: float) -> float:
    """Length of run, refused where the regression has no real positive value."""
    _validate_finite(lcb_pct=lcb_pct)
    if not 0.25 < cp < 0.95:
        raise ValueError(f"cp must be between 0.25 and 0.95 for the regression, got {cp}")
    lr = length_of_run(lwl, cp, lcb_pct)
    if lr <= 0.0 or 1.0 - cp - 0.0225 * abs(lcb_pct) <= 0.0:
        raise ValueError(
            f"cp = {cp} with lcb_pct = {lcb_pct} is outside the regression: the "
            "length of run or a (1 - cp +/- 0.0225 lcb) term is not positive"
        )
    return lr


def range_flags(
    lwl: float, beam: float, draft: float, cp: float, cstern: float,
) -> list[str]:
    """List the hull-form parameters outside the stated range of the method."""
    _validate_positive(lwl=lwl, beam=beam, draft=draft, cp=cp)
    _validate_finite(cstern=cstern)
    values = {"Cp": cp, "L/B": lwl / beam, "B/T": beam / draft}
    flags = [
        f"{name} = {values[name]:.3f} is outside {low} to {high}"
        for name, (low, high) in FORM_ENVELOPE.items()
        if not low <= values[name] <= high
    ]
    low, high = CSTERN_RANGE
    if not low <= cstern <= high:
        flags.append(f"Cstern = {cstern} is outside {low} to {high}")
    return flags


def form_factor_k1(
    lwl: float, beam: float, draft: float,
    cp: float, lcb_pct: float, cstern: int,
) -> float:
    """Form factor (1+k1) from hull parameters (H82 p. 166).

    lcb_pct is forward of 0.5 LWL as a percentage of LWL.
    """
    _validate_positive(lwl=lwl, beam=beam, draft=draft, cp=cp)
    t_over_l = draft / lwl
    lr = _run_length(lwl, cp, lcb_pct)
    _c12 = coeff_c12(t_over_l)
    _c13 = coeff_c13(cstern)
    k1_inner = (
        0.93
        + _c12 * (beam / lr) ** 0.92497
        * (0.95 - cp) ** (-0.521448)
        * (1.0 - cp + 0.0225 * lcb_pct) ** 0.6906
    )
    return _c13 * k1_inner


def wetted_surface_holtrop(
    lwl: float, beam: float, draft: float,
    cb: float, cm: float, cwp: float, abt: float,
) -> float:
    """Wetted surface approximation in m^2 (H82 p. 166)."""
    _validate_positive(lwl=lwl, beam=beam, draft=draft)
    _validate_coefficient(cb=cb, cm=cm, cwp=cwp)
    _validate_non_negative(abt=abt)
    s = lwl * (2.0 * draft + beam) * math.sqrt(cm) * (
        0.4530 + 0.4425 * cb - 0.2862 * cm
        - 0.003467 * beam / draft + 0.3696 * cwp
    ) + 2.38 * abt / cb
    return s


def frictional_resistance(
    lwl: float, speed_ms: float, wetted_surface: float,
) -> float:
    """Frictional resistance RF using ITTC 1957 (N)."""
    _validate_positive(
        lwl=lwl, speed_ms=speed_ms, wetted_surface=wetted_surface,
    )
    cf = ittc_1957_cf(speed_ms * lwl / NU_SW)
    return 0.5 * RHO_SW * speed_ms ** 2 * wetted_surface * cf


def wave_resistance(
    lwl: float, beam: float, draft: float,
    cb: float, cm: float, cwp: float, cp: float,
    lcb_pct: float, cstern: int, speed_ms: float,
    abt: float, tf: float, hb: float, at: float,
) -> float:
    """Wave-making resistance RW in N for Fn <= 0.4 (H82 p. 167).

    Raises ValueError for non-finite inputs, form coefficients outside (0, 1],
    a bulb or transom outside the hull section, and Fn above 0.4 (NA-07).
    """
    _validate_positive(lwl=lwl, beam=beam, draft=draft, speed_ms=speed_ms)
    _validate_coefficient(cb=cb, cm=cm, cwp=cwp, cp=cp)
    _validate_finite(tf=tf, hb=hb, lcb_pct=lcb_pct, cstern=cstern)
    _validate_bulb(abt, tf, hb)
    _validate_non_negative(at=at)
    if cwp == 1.0:
        raise ValueError("cwp must be below 1: the entrance half-angle reaches 90 deg")
    if at > beam * draft * cm:
        raise ValueError(
            f"transom area at = {at} exceeds the midship area {beam * draft * cm}"
        )
    fn = speed_ms / math.sqrt(G * lwl)
    if fn > FN_MAX_WAVE:
        raise ValueError(
            f"Froude number {fn:.3f} exceeds the Holtrop-Mennen wave-resistance "
            f"range Fn <= {FN_MAX_WAVE}"
        )
    vol = lwl * beam * draft * cb
    weight = RHO_SW * G * vol

    lr = _run_length(lwl, cp, lcb_pct)
    # Allow tabulation of Cp to three decimal places.
    if abs(cp - cb / cm) > 0.0005:
        raise ValueError(f"cp = {cp} is inconsistent with cb / cm = {cb / cm}")
    _c1 = coeff_c1(lwl, beam, draft, cb, cwp, cp, lcb_pct, lr)
    _c2 = coeff_c2(coeff_c3(abt, beam, draft, tf, hb))
    _c5 = coeff_c5(at, beam, draft, cm)

    _m1 = exponent_m1(lwl, draft, beam, vol, cp)
    d = -0.9
    _m2 = exponent_m2(cp, lwl ** 3 / vol, fn)
    _lambda = lambda_wave(lwl, beam, cp)

    rw_over_w = (
        _c1 * _c2 * _c5
        * math.exp(_m1 * fn ** d + _m2 * math.cos(_lambda * fn ** (-2)))
    )
    rw = rw_over_w * weight
    # NA-07: max(0.0, nan) returns 0.0, so a non-finite result is refused
    # before the clamp of a finite negative regression value to zero.
    if not math.isfinite(rw):
        raise ValueError(f"wave resistance is not finite ({rw}); check hull inputs")
    return max(0.0, rw)


def appendage_resistance(
    speed_ms: float, appendage_areas: list[float],
    appendage_factors: list[float], lwl: float,
) -> float:
    """Appendage resistance RAPP in N; factors are 1+k2 (H82 p. 167)."""
    # NA-08: zip() truncates to the shorter list, so missing factors silently
    # drop appendages from (1+k2); the lists must correspond one-to-one.
    if len(appendage_areas) != len(appendage_factors):
        raise ValueError(
            f"appendage_factors ({len(appendage_factors)}) must match "
            f"appendage_areas ({len(appendage_areas)}) one-to-one"
        )
    _validate_positive(speed_ms=speed_ms, lwl=lwl)
    if not appendage_areas:
        return 0.0
    for i, (area, factor) in enumerate(zip(appendage_areas, appendage_factors)):
        if not math.isfinite(area) or area < 0.0:
            raise ValueError(f"appendage_areas[{i}] must be finite and >= 0, got {area}")
        if area > 0 and factor == 0:
            raise ValueError(f"appendage_factors[{i}] must be positive for a positive area")
        if not math.isfinite(factor) or factor < 0.0:
            raise ValueError(
                f"appendage_factors[{i}] must be finite and >= 0, got {factor}"
            )
    _validate_positive(speed_ms=speed_ms, lwl=lwl)
    cf = ittc_1957_cf(speed_ms * lwl / NU_SW)
    s_app = sum(appendage_areas)
    if s_app == 0.0:
        return 0.0
    k2_equiv = sum(
        a * f for a, f in zip(appendage_areas, appendage_factors)
    ) / s_app
    return 0.5 * RHO_SW * speed_ms ** 2 * s_app * cf * k2_equiv


def bulbous_bow_resistance(
    speed_ms: float, abt: float, tf: float, hb: float,
) -> float:
    """Bulbous bow resistance RB in N (H82 p. 168)."""
    _validate_bulb(abt, tf, hb)
    _validate_positive(speed_ms=speed_ms)
    if abt == 0.0:
        return 0.0
    radicand = G * (tf - hb - 0.25 * math.sqrt(abt)) + 0.15 * speed_ms ** 2
    if radicand <= 0.0:
        raise ValueError(
            f"bulb area abt = {abt} is too large for tf = {tf} and hb = {hb}: the "
            "immersion Froude number has no real value"
        )
    fn_i = speed_ms / math.sqrt(radicand)
    pb = 0.56 * math.sqrt(abt) / (tf - 1.5 * hb)
    return (
        0.11 * math.exp(-3.0 * pb ** (-2))
        * fn_i ** 3 * abt ** 1.5 * RHO_SW * G
        / (1.0 + fn_i ** 2)
    )


def transom_resistance(
    speed_ms: float, at: float, beam: float,
    cwp: float, lwl: float,
) -> float:
    """Immersed transom resistance RTR in N (H82 p. 168)."""
    _validate_non_negative(at=at)
    _validate_positive(speed_ms=speed_ms, beam=beam, lwl=lwl)
    _validate_coefficient(cwp=cwp)
    if at == 0.0:
        return 0.0
    fn_t = speed_ms / math.sqrt(2.0 * G * at / (beam + beam * cwp))
    c6 = max(0.0, 0.2 * (1.0 - 0.2 * fn_t))
    return 0.5 * RHO_SW * speed_ms ** 2 * at * c6


def correlation_allowance(
    lwl: float, cb: float, draft: float, c2: float = 1.0,
) -> float:
    """Model-ship correlation allowance CA (H82 p. 168).

    draft is the forward draught TF. c2 is the bulb coefficient of the wave
    resistance, coeff_c2(coeff_c3(...)); 1.0 is its value without a bulb.
    """
    _validate_positive(lwl=lwl, draft=draft)
    _validate_coefficient(cb=cb, c2=c2)
    _c4 = coeff_c4(draft / lwl)
    ca = (
        0.006 * (lwl + 100.0) ** (-0.16)
        - 0.00205
        + 0.003 * math.sqrt(lwl / 7.5)
        * cb ** 4 * c2 * (0.04 - _c4)
    )
    return ca


def total_resistance(
    lwl: float, beam: float, draft: float,
    cb: float, cm: float, cwp: float, cp: float,
    lcb_pct: float, cstern: int, speed_ms: float,
    abt: float, tf: float, hb: float, at: float,
    appendage_areas: list[float] | None = None,
    appendage_factors: list[float] | None = None,
) -> float:
    """Total resistance RT in N, the sum of all components (H82 p. 166).

    tf is needed without a bulb too: it enters the correlation allowance.
    A UserWarning names each parameter outside the range given by range_flags.
    """
    _validate_positive(lwl=lwl, speed_ms=speed_ms, tf=tf)
    for flag in range_flags(lwl, beam, draft, cp, cstern):
        warnings.warn(f"Holtrop-Mennen range: {flag}", UserWarning, stacklevel=2)
    s = wetted_surface_holtrop(lwl, beam, draft, cb, cm, cwp, abt)
    k1 = form_factor_k1(lwl, beam, draft, cp, lcb_pct, cstern)
    rf = frictional_resistance(lwl, speed_ms, s)
    rw = wave_resistance(
        lwl, beam, draft, cb, cm, cwp, cp,
        lcb_pct, cstern, speed_ms, abt, tf, hb, at,
    )
    rapp = appendage_resistance(
        speed_ms, appendage_areas or [], appendage_factors or [], lwl,
    )
    rb = bulbous_bow_resistance(speed_ms, abt, tf, hb)
    rtr = transom_resistance(speed_ms, at, beam, cwp, lwl)
    c2 = coeff_c2(coeff_c3(abt, beam, draft, tf, hb))
    ca = correlation_allowance(lwl, cb, tf, c2)
    ra = 0.5 * RHO_SW * speed_ms ** 2 * s * ca
    return rf * k1 + rapp + rw + rb + rtr + ra


def effective_power(resistance_n: float, speed_ms: float) -> float:
    """Effective power PE = RT * V (watts)."""
    _validate_non_negative(resistance_n=resistance_n, speed_ms=speed_ms)
    return resistance_n * speed_ms


#: International knot, 1852 m per hour (NIST SP 811, 2008, table 9).
KNOT_MS = 1852.0 / 3600.0

#: Method references reported with every speed sweep.
REFERENCES = (
    "J. Holtrop and G.G.J. Mennen, An approximate power prediction method, "
    "International Shipbuilding Progress 29 (335), 1982, pp. 166-170",
    "J. Holtrop, A statistical re-analysis of resistance and propulsion data, "
    "International Shipbuilding Progress 31 (363), 1984, section 2 'Re-analysis of "
    "resistance test results': a wave formula close to the 1982 one is suggested up to "
    "Fn = 0.4, and hB should not exceed 0.6 TF (read in the MARIN reprint, not in the "
    "publisher's text)",
    "ITTC 1957 model-ship correlation line for the frictional coefficient",
)


def hull_resistance_holtrop(
    *,
    length_waterline_m: float,
    beam_m: float,
    draft_m: float,
    draft_forward_m: float,
    displacement_volume_m3: float,
    midship_coefficient: float,
    waterplane_coefficient: float,
    lcb_percent_lwl_forward: float,
    stern_shape_cstern: int,
    bulb_transverse_area_m2: float,
    bulb_centre_height_m: float,
    transom_area_m2: float,
    appendage_areas_m2: list[float],
    appendage_form_factors: list[float],
    speeds_knots: list[float],
) -> dict:
    """Calm-water resistance and effective power over a speed range (H82, H84).

    Shaped for the Deckhand tool ``hull_resistance_holtrop``. CB and CP are
    derived from the displacement volume on the waterline length, as in H82.
    Each row reports RF, RAPP, RW, RB, RTR and RA in N, RT in N and PE in kW.
    A speed above Fn = 0.4 (H84 section 2) is reported ``not established``
    instead of computed. Hull-form values outside the method envelope are
    listed in ``warnings``; the result is still computed.

    Accepted input domain, checked with ``digitalmodel.common.validate`` before
    any speed is computed, so a hull is refused even when every speed lies
    above Fn = 0.4. Each scalar is a Python or NumPy real (integers included):

    - length, beam, draught, forward draught and displacement volume: positive;
    - midship coefficient CM: in (0, 1]; waterplane coefficient CWP: in (0, 1);
    - LCB (percent of LWL forward of midships) and Cstern: finite;
    - bulb area ABT, bulb centre height hB and transom area AT: non-negative;
    - appendage areas and form factors: one-dimensional, non-negative, paired
      with positive multipliers for positive areas
      one to one (both may be empty);
    - speeds: one-dimensional, at least one, each finite and positive.

    Booleans, NumPy booleans, masked entries, NaN, infinity, None, timedelta,
    datetime, complex values and text are refused for every input. The derived
    hull is then refused if CB is above 1, CP is outside the length-of-run
    regression, hB exceeds 0.6 TF (with a bulb) or AT exceeds B T CM.
    """
    lwl = validate.positive("length_waterline_m", length_waterline_m)
    beam = validate.positive("beam_m", beam_m)
    draft = validate.positive("draft_m", draft_m)
    tf = validate.positive("draft_forward_m", draft_forward_m)
    volume = validate.positive("displacement_volume_m3", displacement_volume_m3)
    cm = validate.in_range("midship_coefficient", midship_coefficient, 0.0, 1.0,
                           low_inclusive=False)
    cwp = validate.in_range("waterplane_coefficient", waterplane_coefficient, 0.0, 1.0,
                            low_inclusive=False, high_inclusive=False)
    lcb_pct = validate.finite("lcb_percent_lwl_forward", lcb_percent_lwl_forward)
    cstern = validate.finite("stern_shape_cstern", stern_shape_cstern)
    abt = validate.non_negative("bulb_transverse_area_m2", bulb_transverse_area_m2)
    hb = validate.non_negative("bulb_centre_height_m", bulb_centre_height_m)
    at = validate.non_negative("transom_area_m2", transom_area_m2)
    areas = validate.non_negative_values("appendage_areas_m2", appendage_areas_m2)
    factors = validate.non_negative_values("appendage_form_factors",
                                           appendage_form_factors)
    speeds = validate.non_negative_values("speeds_knots", speeds_knots)
    if areas.ndim != 1 or factors.ndim != 1 or areas.shape != factors.shape:
        raise ValueError(
            f"appendage_areas_m2 {areas.shape} and appendage_form_factors "
            f"{factors.shape} must be one-dimensional and paired one to one"
        )
    if np.any((areas > 0) & (factors == 0)):
        raise ValueError("appendage_form_factors must be positive for positive areas")
    if speeds.ndim != 1 or speeds.size == 0:
        raise ValueError("speeds_knots must be a one-dimensional list of at least one speed")
    if np.any(speeds == 0.0):
        raise ValueError("each speed must be finite and positive, got 0.0")
    cb = volume / (lwl * beam * draft)
    cp = cb / cm
    _validate_bulb(abt, tf, hb)
    if at > beam * draft * cm:
        raise ValueError(f"transom area at = {at} exceeds the midship area {beam * draft * cm}")
    hull = {
        "lwl": lwl, "beam": beam, "draft": draft, "cb": cb, "cm": cm,
        "cwp": cwp, "cp": cp, "lcb_pct": lcb_pct, "cstern": cstern,
        "abt": abt, "tf": tf, "hb": hb, "at": at,
    }
    s = wetted_surface_holtrop(lwl, beam, draft, cb, cm, cwp, abt)
    k1 = form_factor_k1(lwl, beam, draft, cp, lcb_pct, cstern)
    c2 = coeff_c2(coeff_c3(abt, beam, draft, tf, hb))
    ca = correlation_allowance(lwl, cb, tf, c2)

    rows = []
    for speed_kn in speeds.tolist():
        v = speed_kn * KNOT_MS
        fn = v / math.sqrt(G * lwl)
        row = {"speed_knots": speed_kn, "speed_m_s": v, "froude_number": fn}
        if fn > FN_MAX_WAVE:
            row.update(
                status="not established", rf_n=None, rapp_n=None, rw_n=None,
                rb_n=None, rtr_n=None, ra_n=None, rt_n=None, pe_kw=None,
                reason=f"Fn = {fn:.3f} exceeds Fn = {FN_MAX_WAVE}, the upper limit "
                       "H84 section 2 gives for a wave formula close to the 1982 "
                       "one (read in the MARIN reprint)",
            )
            rows.append(row)
            continue
        rf = frictional_resistance(lwl, v, s)
        rapp = appendage_resistance(v, areas.tolist(), factors.tolist(), lwl)
        rw = wave_resistance(speed_ms=v, **hull)
        rb = bulbous_bow_resistance(v, abt, tf, hb)
        rtr = transom_resistance(v, at, beam, cwp, lwl)
        ra = 0.5 * RHO_SW * v ** 2 * s * ca
        rt = rf * k1 + rapp + rw + rb + rtr + ra
        row.update(
            status="computed", rf_n=rf, rapp_n=rapp, rw_n=rw, rb_n=rb,
            rtr_n=rtr, ra_n=ra, rt_n=rt, pe_kw=effective_power(rt, v) / 1000.0,
        )
        rows.append(row)

    return {
        "method": "Holtrop-Mennen 1982 statistical resistance prediction",
        "derived": {
            "block_coefficient": cb,
            "prismatic_coefficient": cp,
            "wetted_surface_m2": s,
            "form_factor_1_plus_k1": k1,
            "correlation_allowance": ca,
        },
        "rows": rows,
        "warnings": [
            f"Holtrop-Mennen range: {flag}"
            for flag in range_flags(lwl, beam, draft, cp, cstern)
        ],
        "references": list(REFERENCES),
    }
