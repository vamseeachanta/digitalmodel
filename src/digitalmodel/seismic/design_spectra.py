"""Code-based target design response spectra (#1184), in units of g.

Three spectra: the ASCE 7 two-period design spectrum (below), and the
Eurocode 8 elastic spectrum (``ec8_elastic_spectrum``) and ISO 19901-2
offshore site spectrum (``iso19901_site_spectrum``), each in its docstring.

ASCE 7 two-period design response spectrum: from the design spectral
response accelerations SDS (short period) and SD1 (1 s), both in g, and
the long-period transition period TL (s), with T0 = 0.2*SD1/SDS and
TS = SD1/SDS:

- T < T0:        Sa = SDS*(0.4 + 0.6*T/T0)
- T0 <= T <= TS: Sa = SDS
- TS < T <= TL:  Sa = SD1/T
- T > TL:        Sa = SD1*TL/T²

Basis (assumed, not checked against the standard text): ASCE/SEI 7-16,
Section 11.4.6 and Figure 11.4-1. The two-period form is the same in
ASCE 7-10; ASCE 7-22 adds a multi-period spectrum that this function does
not build. The 5% damping of the code spectrum is implied by SDS and SD1.

Accepted inputs: periods_s is a scalar or array of finite periods >= 0 s;
sds_g, sd1_g and long_period_tl_s are finite real scalars > 0, and TL must
be at least TS so that the branches stay in order. Booleans, None, text,
complex, time values, NaN, infinity and masked entries are refused.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import (
    in_range,
    non_negative,
    non_negative_values,
    positive,
)


@dataclass(frozen=True)
class DesignSpectrum:
    """Design spectral acceleration Sa (g) at each period, with its corners."""

    period_s: np.ndarray
    sa_g: np.ndarray
    t0_s: float
    ts_s: float
    tl_s: float


def asce7_design_spectrum(
    periods_s: float | list[float] | np.ndarray,
    *,
    sds_g: float,
    sd1_g: float,
    long_period_tl_s: float,
) -> DesignSpectrum:
    """Build the ASCE 7 two-period design spectrum (see module docstring).

    Raises:
        TypeError: A site value that is not a real scalar (bool, None, text,
            complex, a time value).
        ValueError: An empty or invalid period array, a site value that is
            not finite and positive, or TL below TS.
    """
    periods = non_negative_values("periods_s", periods_s).astype(float).ravel()
    if periods.size == 0:
        raise ValueError("periods_s must contain at least one period")
    sds = positive("sds_g", sds_g)
    sd1 = positive("sd1_g", sd1_g)
    tl = positive("long_period_tl_s", long_period_tl_s)
    t0 = 0.2 * sd1 / sds
    ts = sd1 / sds
    if tl < ts:
        raise ValueError(
            f"long_period_tl_s {tl:g} s must be at least TS = SD1/SDS = {ts:g} s"
        )
    # Guard the divisions so T = 0 does not warn in branches it never uses.
    safe = np.where(periods > 0.0, periods, 1.0)
    sa = np.select(
        [periods < t0, periods <= ts, periods <= tl],
        [sds * (0.4 + 0.6 * periods / t0), np.full_like(periods, sds), sd1 / safe],
        default=sd1 * tl / (safe * safe),
    )
    return DesignSpectrum(period_s=periods, sa_g=sa, t0_s=t0, ts_s=ts, tl_s=tl)


# Recommended (S, TB s, TC s, TD s) per ground type, EN 1998-1:2004
# Table 3.2 (Type 1) and Table 3.3 (Type 2). A National Annex may set others.
_EC8_GROUND = {
    1: {"A": (1.0, 0.15, 0.4, 2.0), "B": (1.2, 0.15, 0.5, 2.0),
        "C": (1.15, 0.20, 0.6, 2.0), "D": (1.35, 0.20, 0.8, 2.0),
        "E": (1.4, 0.15, 0.5, 2.0)},
    2: {"A": (1.0, 0.05, 0.25, 1.2), "B": (1.35, 0.05, 0.25, 1.2),
        "C": (1.5, 0.10, 0.25, 1.2), "D": (1.8, 0.10, 0.30, 1.2),
        "E": (1.6, 0.05, 0.25, 1.2)},
}
_EC8_MAX_PERIOD_S = 4.0
_EC8_ETA_FLOOR = 0.55


@dataclass(frozen=True)
class Ec8Spectrum:
    """Elastic spectral acceleration Se (g) at each period, with its basis."""

    period_s: np.ndarray
    sa_g: np.ndarray
    soil_factor: float
    tb_s: float
    tc_s: float
    td_s: float
    eta: float


def ec8_elastic_spectrum(
    periods_s: float | list[float] | np.ndarray,
    *,
    ag_g: float,
    ground_type: str,
    spectrum_type: int = 1,
    damping_percent: float = 5.0,
) -> Ec8Spectrum:
    """Build the Eurocode 8 horizontal elastic response spectrum Se(T) in g.

    With design ground acceleration ag on type A ground (g), soil factor S,
    corner periods TB, TC, TD and damping correction
    eta = max(sqrt(10/(5 + xi)), 0.55), xi in percent:

    - 0 <= T <= TB:  Se = ag*S*(1 + T/TB*(2.5*eta - 1))
    - TB <= T <= TC: Se = 2.5*ag*S*eta
    - TC <= T <= TD: Se = 2.5*ag*S*eta*TC/T
    - TD <= T <= 4 s: Se = 2.5*ag*S*eta*TC*TD/T²

    S, TB, TC and TD are the recommended values for ground types A to E of
    the Type 1 or Type 2 spectrum; ground types S1 and S2 need special
    studies and are refused. Basis (assumed, not checked against the
    standard text; the official JRC Eurocodes site was unavailable):
    EN 1998-1:2004 clause 3.2.2.2, Eq. 3.2 to 3.6, Tables 3.2 and 3.3.

    Accepted inputs: periods_s is a scalar or array of finite periods in
    [0, 4] s; ag_g is a finite real scalar > 0; ground_type is the text "A"
    to "E" (either case, no spaces); spectrum_type is the whole number 1
    or 2; damping_percent is a finite real scalar >= 0. Booleans, None,
    complex, time values, NaN, infinity and masked entries are refused.

    Raises:
        TypeError: A scalar input of the wrong kind (bool, None, text where
            a number is due, complex, a time value; a non-text ground type).
        ValueError: An empty or invalid period array, a period above 4 s,
            a value out of its domain, or an unknown ground or spectrum type.
    """
    periods = non_negative_values("periods_s", periods_s).astype(float).ravel()
    if periods.size == 0:
        raise ValueError("periods_s must contain at least one period")
    if periods.max() > _EC8_MAX_PERIOD_S:
        raise ValueError(
            f"periods_s must not exceed {_EC8_MAX_PERIOD_S:g} s, the end of "
            f"the EN 1998-1 spectrum; got {periods.max():g} s"
        )
    ag = positive("ag_g", ag_g)
    kind = in_range("spectrum_type", spectrum_type, 1, 2)
    if kind not in (1.0, 2.0):
        raise ValueError(f"spectrum_type must be 1 or 2, got {spectrum_type!r}")
    if not isinstance(ground_type, str):
        raise TypeError(f"ground_type must be text 'A' to 'E', got {ground_type!r}")
    ground = _EC8_GROUND[int(kind)].get(ground_type.upper())
    if ground is None:
        raise ValueError(f"ground_type must be one of A to E, got {ground_type!r}")
    xi = non_negative("damping_percent", damping_percent)
    eta = max(float(np.sqrt(10.0 / (5.0 + xi))), _EC8_ETA_FLOOR)
    soil, tb, tc, td = ground
    plateau = 2.5 * ag * soil * eta
    safe = np.where(periods > 0.0, periods, 1.0)
    sa = np.select(
        [periods <= tb, periods <= tc, periods <= td],
        [ag * soil * (1.0 + periods / tb * (2.5 * eta - 1.0)),
         np.full_like(periods, plateau), plateau * tc / safe],
        default=plateau * tc * td / (safe * safe),
    )
    return Ec8Spectrum(
        period_s=periods, sa_g=sa, soil_factor=soil, tb_s=tb, tc_s=tc,
        td_s=td, eta=eta,
    )


_ISO_SHORT_PERIOD_S = 0.2
_ISO_LONG_PERIOD_S = 4.0
_EDGE_RTOL = 1e-9


@dataclass(frozen=True)
class Iso19901Spectrum:
    """ISO 19901-2 site spectral acceleration (g), horizontal and vertical."""

    period_s: np.ndarray
    sa_g: np.ndarray
    sa_vertical_g: np.ndarray
    t0_s: float
    damping_factor: float


def iso19901_site_spectrum(
    periods_s: float | list[float] | np.ndarray,
    *,
    sa_map_02_g: float,
    sa_map_10_g: float,
    ca: float,
    cv: float,
    damping_percent: float = 5.0,
) -> Iso19901Spectrum:
    """Build the ISO 19901-2 simplified-method 1000-year site spectrum in g.

    This is the offshore spectrum that DNV practice refers to. From the
    1000-year rock-outcrop map accelerations Sa,map(0.2) and Sa,map(1.0)
    (g) and the site coefficients Ca and Cv, with T0 = Cv*Sa,map(1.0) /
    (Ca*Sa,map(0.2)):

    - T <= 0.2 s:      Sa = (3*T + 0.4)*Ca*Sa,map(0.2)
    - 0.2 s < T <= 4 s: Sa = min(Cv*Sa,map(1.0)/T, Ca*Sa,map(0.2))
    - T > 4 s:         Sa = min(4*Cv*Sa,map(1.0)/T², Ca*Sa,map(0.2))

    Every ordinate is then multiplied by D = ln(100/eta)/ln(20), with eta
    the damping in percent of critical (D = 1 at 5 %). The vertical
    ordinate is half the horizontal one. A period within a relative 1e-9
    of 0.2 s or 4 s counts as on that edge. Ca and Cv come from the
    standard's site-class tables and are supplied by the caller.

    Basis: DNV report EP034373-2011-01 rev. 1 (BOEMRE TA&R 677, 2012),
    section 10.2.5 and page 121, quoting ISO 19901-2 (first edition).
    Not checked against the ISO text itself (assumed for later editions).

    Accepted inputs: periods_s is a scalar or array of finite periods
    >= 0 s; sa_map_02_g, sa_map_10_g, ca and cv are finite real scalars
    > 0; damping_percent is a finite real scalar in (0, 100). Booleans,
    None, text, complex, time values, NaN, infinity and masked entries are
    refused.

    Raises:
        TypeError: A scalar input that is not a real number.
        ValueError: An empty or invalid period array, or a value outside
            its domain.
    """
    periods = non_negative_values("periods_s", periods_s).astype(float).ravel()
    if periods.size == 0:
        raise ValueError("periods_s must contain at least one period")
    s02 = positive("sa_map_02_g", sa_map_02_g)
    s10 = positive("sa_map_10_g", sa_map_10_g)
    short = positive("ca", ca) * s02
    long_ = positive("cv", cv) * s10
    eta = in_range(
        "damping_percent", damping_percent, 0.0, 100.0,
        low_inclusive=False, high_inclusive=False,
    )
    factor = float(np.log(100.0 / eta) / np.log(20.0))
    on_short = np.isclose(periods, _ISO_SHORT_PERIOD_S, rtol=_EDGE_RTOL, atol=0.0)
    on_long = np.isclose(periods, _ISO_LONG_PERIOD_S, rtol=_EDGE_RTOL, atol=0.0)
    periods_edge = np.where(on_short, _ISO_SHORT_PERIOD_S, periods)
    periods_edge = np.where(on_long, _ISO_LONG_PERIOD_S, periods_edge)
    safe = np.where(periods_edge > 0.0, periods_edge, 1.0)
    sa = np.select(
        [periods_edge <= _ISO_SHORT_PERIOD_S, periods_edge <= _ISO_LONG_PERIOD_S],
        [(3.0 * periods_edge + 0.4) * short, long_ / safe],
        default=_ISO_LONG_PERIOD_S * long_ / (safe * safe),
    )
    sa = np.minimum(sa, short) * factor
    return Iso19901Spectrum(
        period_s=periods, sa_g=sa, sa_vertical_g=0.5 * sa,
        t0_s=long_ / short, damping_factor=factor,
    )
