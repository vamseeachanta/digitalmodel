"""Code-based target design response spectra (#1184), in units of g.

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

from digitalmodel.common.validate import non_negative_values, positive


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
