"""
Frequency-Domain (Spectral) Fatigue Analysis
=============================================

Methods for estimating fatigue damage from a stress power spectral density
(PSD), avoiding the need for time-domain simulation + rainflow counting.

Implemented methods:

1. **Narrow-band approximation** — Bendat (1964), upper bound for most
   real-world loading.
2. **Wirsching-Light correction** — empirical correction to narrow-band
   for wide-band processes (Wirsching & Light, 1980).
3. **Dirlik method** — semi-empirical closed-form, widely regarded as the
   most accurate single-method spectral approach (Dirlik, 1985).
4. **Benasciutti-Tovo method** — two-boundary method interpolating between
   narrow-band and wide-band estimates (Benasciutti & Tovo, 2005).

All methods take spectral moments (m₀, m₁, m₂, m₄) and an S-N curve
slope *m*, and return fatigue damage per unit time or an equivalent
stress range.

References
----------
- Dirlik, T. (1985), Application of computers in fatigue analysis, PhD thesis
- Wirsching, P.H. & Light, M.C. (1980), J. Struct. Div., ASCE, 106(6)
- Benasciutti, D. & Tovo, R. (2005), Int. J. Fatigue, 27(8), pp. 867-877
- DNV-RP-C203 (2021), Section 4.6 — Frequency domain fatigue analysis
"""

import math
from typing import Union

import numpy as np
from scipy import special
from pydantic import BaseModel

from digitalmodel.common.validate import non_negative_values

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------

class SpectralMoments(BaseModel):
    """Angular-frequency moments of a stress PSD, m_n = integral omega**n S_f df.

    Attributes
    ----------
    m0 : float — zeroth moment (= variance σ²)
    m1 : float — first moment
    m2 : float — second moment
    m4 : float — fourth moment
    """
    m0: float
    m1: float
    m2: float
    m4: float

    @property
    def rms(self) -> float:
        """Root-mean-square stress (MPa)."""
        return math.sqrt(self.m0)

    @property
    def nu_p(self) -> float:
        """Expected number of peaks per second (peak rate)."""
        return math.sqrt(self.m4 / self.m2) / (2.0 * math.pi)

    @property
    def nu_0(self) -> float:
        """Expected zero-upcrossing rate per second."""
        return math.sqrt(self.m2 / self.m0) / (2.0 * math.pi)

    @property
    def bandwidth_parameter(self) -> float:
        """Vanmarcke bandwidth parameter ε = sqrt(1 − m2²/(m0·m4))."""
        ratio = self.m2 ** 2 / (self.m0 * self.m4)
        return math.sqrt(max(1.0 - ratio, 0.0))

    @property
    def irregularity_factor(self) -> float:
        """Irregularity factor α₂ = m2 / sqrt(m0·m4)."""
        return self.m2 / math.sqrt(self.m0 * self.m4)


class SpectralFatigueResult(BaseModel):
    """Result of spectral fatigue computation.

    Attributes
    ----------
    damage_rate : float
        Fatigue damage per second (1/s).
    damage_per_year : float
        Fatigue damage per year (assuming continuous operation).
    equivalent_stress_range : float
        Equivalent constant-amplitude stress range (MPa) that produces
        the same damage at the peak crossing rate.
    method : str
        Name of the method used.
    bandwidth_parameter : float
        ε of the PSD.
    peak_rate : float
        Expected peaks per second (Hz).
    """
    damage_rate: float
    damage_per_year: float = 0.0
    equivalent_stress_range: float = 0.0
    method: str = ""
    bandwidth_parameter: float = 0.0
    peak_rate: float = 0.0


# ---------------------------------------------------------------------------
# Helper: compute spectral moments from a PSD
# ---------------------------------------------------------------------------

def compute_spectral_moments(
    frequency: Union[np.ndarray, list],
    psd: Union[np.ndarray, list],
) -> SpectralMoments:
    """Compute spectral moments m0, m1, m2, m4 from a one-sided PSD.

    Parameters
    ----------
    frequency : array-like
        Frequency axis (Hz), length N.
    psd : array-like
        One-sided power spectral density of stress (MPa²/Hz), length N.

    Returns
    -------
    SpectralMoments
        Angular-frequency moments: m_n = integral (2*pi*f)**n S_f df.
        The density and integration axis remain per Hz and Hz, respectively.
    """
    f = non_negative_values("frequency", frequency)
    S = non_negative_values("psd", psd)
    if f.ndim != 1 or S.ndim != 1 or f.size < 2 or np.any(np.diff(f) <= 0):
        raise ValueError("expected one-dimensional samples at strictly increasing frequencies")
    if len(f) != len(S):
        raise ValueError("frequency and psd must have equal length")

    omega = 2.0 * math.pi * f
    m0 = float(_trapezoid(S, f))
    m1 = float(_trapezoid(S * omega, f))
    m2 = float(_trapezoid(S * omega ** 2, f))
    m4 = float(_trapezoid(S * omega ** 4, f))

    return SpectralMoments(m0=m0, m1=m1, m2=m2, m4=m4)


# ---------------------------------------------------------------------------
# Narrow-band approximation
# ---------------------------------------------------------------------------

def narrow_band_damage(
    moments: SpectralMoments,
    sn_slope: float,
    sn_intercept: float,
    duration: float = 1.0,
) -> SpectralFatigueResult:
    """Narrow-band fatigue damage estimate (Bendat, 1964).

    Assumes all cycles are Rayleigh-distributed::

        D = ν₀ · T · (2√2 · √m₀)^m · Γ(1 + m/2) / A

    where A = 10^(log_a), m = SN slope.

    Parameters
    ----------
    moments : SpectralMoments
    sn_slope : float
        S-N curve slope *m* (e.g. 3.0 for DNV D-curve).
    sn_intercept : float
        log10 of S-N intercept *a*.
    duration : float
        Duration in seconds (default 1.0).

    Returns
    -------
    SpectralFatigueResult
    """
    _check_sn_inputs(sn_slope, sn_intercept, duration)
    m = sn_slope
    A = 10.0 ** sn_intercept
    nu0 = moments.nu_0

    # E[S^m] for Rayleigh distribution with scale √(2·m0)
    gamma_m = special.gamma(1.0 + m / 2.0)
    E_Sm = (2.0 * math.sqrt(2.0 * moments.m0)) ** m * gamma_m

    damage_rate = nu0 * E_Sm / A

    # N(range)=A/range**m: match unrounded damage at the reported peak rate.
    s_eq = (A * damage_rate / moments.nu_p) ** (1.0 / m) if damage_rate > 0 else 0.0

    return SpectralFatigueResult(
        damage_rate=damage_rate,
        damage_per_year=damage_rate * 365.25 * 24 * 3600,
        equivalent_stress_range=round(s_eq, 3),
        method="Narrow-band (Rayleigh)",
        bandwidth_parameter=moments.bandwidth_parameter,
        peak_rate=moments.nu_p,
    )


# ---------------------------------------------------------------------------
# Wirsching-Light correction
# ---------------------------------------------------------------------------

def wirsching_light_damage(
    moments: SpectralMoments,
    sn_slope: float,
    sn_intercept: float,
    duration: float = 1.0,
) -> SpectralFatigueResult:
    """Wirsching-Light wide-band correction to narrow-band damage.

    DNV-RP-C203 (2021) Section 4.6.3.

    The correction factor λ is::

        λ = a(m) + [1 − a(m)] · (1 − ε)^b(m)

    where a(m) = 0.926 − 0.033·m, b(m) = 1.587·m − 2.323.

    Parameters
    ----------
    moments : SpectralMoments
    sn_slope : float
    sn_intercept : float
    duration : float

    Returns
    -------
    SpectralFatigueResult
    """
    nb = narrow_band_damage(moments, sn_slope, sn_intercept, duration)

    m = sn_slope
    eps = moments.bandwidth_parameter

    a_m = 0.926 - 0.033 * m
    b_m = 1.587 * m - 2.323

    lam = a_m + (1.0 - a_m) * (1.0 - eps) ** b_m

    damage_rate = nb.damage_rate * lam
    # Apply the same peak-rate definition without scaling a rounded NB range.
    A = 10.0 ** sn_intercept
    s_eq = (A * damage_rate / moments.nu_p) ** (1.0 / m) if damage_rate > 0 else 0.0

    return SpectralFatigueResult(
        damage_rate=damage_rate,
        damage_per_year=damage_rate * 365.25 * 24 * 3600,
        equivalent_stress_range=round(s_eq, 3),
        method=f"Wirsching-Light (lambda={lam:.4f})",
        bandwidth_parameter=eps,
        peak_rate=moments.nu_p,
    )


# ---------------------------------------------------------------------------
# Dirlik method
# ---------------------------------------------------------------------------

# Input guard, not a standard value: a log10(a) above 30 is taken as a raw
# intercept (for example 1e12 in place of 12), issue #5043.
_MAX_LOG10_INTERCEPT = 30.0
# Relative allowance on the moment inequalities for roundoff in computed
# moments. A spectral line meets both inequalities with equality.
_MOMENT_RATIO_TOLERANCE = 1e-9


def _is_real(value) -> bool:
    return isinstance(value, (int, float, np.integer, np.floating)) and not isinstance(
        value, (bool, np.bool_)
    )


def _check_sn_inputs(sn_slope: float, sn_intercept: float, duration: float) -> None:
    # Same slope bound as benasciutti_tovo_damage; S-N slopes of DNV-RP-C203
    # Table 2-1 to 2-4 are 3 to 5.
    if not _is_real(sn_slope) or not math.isfinite(sn_slope) or sn_slope < 1.0:
        raise ValueError(
            f"sn_slope must be a finite number of at least 1, got {sn_slope!r}"
        )
    if not _is_real(sn_intercept):
        raise ValueError(f"sn_intercept must be a number, got {sn_intercept!r}")
    if not _is_real(duration) or not math.isfinite(duration) or duration <= 0:
        raise ValueError(
            f"duration must be a finite positive number of seconds, got {duration!r}"
        )
    if not math.isfinite(sn_intercept) or sn_intercept > _MAX_LOG10_INTERCEPT:
        raise ValueError(
            "sn_intercept is log10(a), not a: it must be finite and at most "
            f"{_MAX_LOG10_INTERCEPT:g}, got {sn_intercept!r}"
        )


def _check_dirlik_inputs(
    moments: SpectralMoments,
    sn_slope: float,
    sn_intercept: float,
    duration: float,
) -> None:
    """Raise ValueError naming the input for unusable Dirlik inputs."""
    if not isinstance(moments, SpectralMoments):
        raise ValueError(
            f"moments must be a SpectralMoments, got {type(moments).__name__}"
        )
    _check_sn_inputs(sn_slope, sn_intercept, duration)
    m0, m1, m2, m4 = moments.m0, moments.m1, moments.m2, moments.m4
    if not all(math.isfinite(v) and v > 0 for v in (m0, m1, m2, m4)):
        raise ValueError("moments must be finite and positive")
    # Cauchy-Schwarz on m_n = integral omega**n S df with S >= 0. Separate
    # square roots avoid overflow of products of representable moments.
    limit = 1.0 + _MOMENT_RATIO_TOLERANCE
    if m1 / math.sqrt(m0) / math.sqrt(m2) > limit:
        raise ValueError("inconsistent moments: m1**2 exceeds m0*m2")
    if m2 / math.sqrt(m0) / math.sqrt(m4) > limit:
        raise ValueError("inconsistent moments: m2**2 exceeds m0*m4")


def dirlik_damage(
    moments: SpectralMoments,
    sn_slope: float,
    sn_intercept: float,
    duration: float = 1.0,
) -> SpectralFatigueResult:
    """Dirlik closed-form spectral fatigue (Dirlik, 1985).

    The PDF of stress ranges is modelled as a mixture of one exponential
    and two Rayleigh distributions.  This is widely considered the most
    accurate single closed-form spectral method.

    Parameters
    ----------
    moments : SpectralMoments
        Finite positive angular-frequency moments of the stress PSD,
        MPa**2 * (rad/s)**n, with m1**2 <= m0*m2 and m2**2 <= m0*m4.
    sn_slope : float
        S-N curve slope *m* (-), finite and at least 1. The caller supplies
        it from a sourced curve, for example DNV-RP-C203 (October 2011)
        Sec. 2.4, Table 2-1 (in air): curve D, m = 3.0, log10(a) = 12.164
        for N <= 1e7, as checked in ``fatigue.c203_sn_tables`` (#2165; the
        2021 edition was not checked). A one-slope curve is assumed over all ranges.
    sn_intercept : float
        log10 of the S-N intercept *a* for stress ranges in MPa, not *a*
        itself; finite and at most 30.
    duration : float
        Seconds, finite and positive. Retained for API compatibility and
        not used: the returned damage is a rate, so multiply
        ``damage_rate`` by the exposure time.

    Returns
    -------
    SpectralFatigueResult
        ``damage_rate`` is the Miner damage per second (1/s);
        ``damage_per_year`` is that rate times 365.25 days;
        ``equivalent_stress_range`` is E[S**m]**(1/m) in MPa, rounded to
        3 decimals; ``bandwidth_parameter`` is Vanmarcke's epsilon;
        ``peak_rate`` is sqrt(m4/m2)/(2 pi) in 1/s.

    Notes
    -----
    Range PDF: Dirlik (1985), PhD thesis, University of Warwick,
    as restated in Metals (2021) Eqs. (8), (9). Damage rate
    D = nu_p * E[S**m] / a (Palmgren-Miner), with
    E[S**m] = (2 sqrt(m0))**m * (D1 Q**m Gamma(1+m)
    + sqrt(2)**m Gamma(1+m/2) (D2 |R|**m + D3)).

    Worked case (issue #5061, hand-checked in
    tests/fatigue/test_dirlik_damage_5061.py): m0 100, m1 60, m2 40,
    m4 20, m 3, log10(a) 12.164 gives damage_rate 1.8904e-09 1/s,
    damage_per_year 0.05966, equivalent_stress_range 29.046 MPa,
    bandwidth 0.4472, peak_rate 0.11254 1/s.

    Raises
    ------
    ValueError
        Naming the input: ``moments`` not a SpectralMoments, a moment not
        finite and positive or the moments breaking either inequality;
        ``sn_slope`` not finite, boolean or below 1; ``sn_intercept``
        boolean, not finite or above 30; ``duration`` not finite and
        positive.
    """
    _check_dirlik_inputs(moments, sn_slope, sn_intercept, duration)
    m0 = moments.m0
    m1 = moments.m1
    m2 = moments.m2
    m4 = moments.m4
    m_sn = sn_slope
    A = 10.0 ** sn_intercept

    xm = m1 / m0 * math.sqrt(m2 / m4)
    eps = moments.bandwidth_parameter
    alpha2 = moments.irregularity_factor

    sqrt_m0 = math.sqrt(m0)

    # E[S^m] = integral of s^m * p_dirlik(s) ds  (s normalised by √m0)
    # Analytical: D1·Q^m·Γ(1+m) + (√2)^m·Γ(1+m/2)·(D2·|R|^m + D3)
    gamma_m = special.gamma(1.0 + m_sn)
    gamma_m2 = special.gamma(1.0 + m_sn / 2.0)

    # A spectral line has alpha2=xm=1. Eq. (8) is singular there, while
    # Eq. (9) tends to the Rayleigh moment used by narrow_band_damage.
    # gamma_4 (also used by BT2 below) covers arithmetic roundoff at unity.
    unit_roundoff = math.ulp(1.0) / 2.0
    roundoff = 4.0 * unit_roundoff / (1.0 - 4.0 * unit_roundoff)
    if abs(alpha2 - 1.0) <= roundoff and abs(xm - 1.0) <= roundoff:
        E_Zm = math.sqrt(2.0) ** m_sn * gamma_m2
    else:
        # Metals (2021), Eqs. (8), (9), transcribed with independent anchors
        # in tests/fatigue/test_benasciutti_tovo.py:32-53. Use alpha2, not eps.
        D1 = 2.0 * (xm - alpha2 ** 2) / (1.0 + alpha2 ** 2)
        # Extend gamma_4 to gamma_12: squaring a ratio with four rounded
        # operations uses at most nine, then subtraction, denominator addition
        # and division use three more. Propagate this relative bound through
        # the subtraction as an absolute bound, scaled by 2/(1+alpha2**2).
        # Only roundoff-sized negative weights represent the D1=Q=0 limit;
        # larger negatives invalidate the exponential PDF and fractional Q**m.
        gamma_12 = 12.0 * unit_roundoff / (1.0 - 12.0 * unit_roundoff)
        d1_roundoff = (2.0 * gamma_12 * (abs(xm) + alpha2 ** 2)
                      / (1.0 + alpha2 ** 2))
        if D1 < -d1_roundoff:
            raise ValueError("Dirlik D1 is negative beyond roundoff tolerance")
        D1 = max(D1, 0.0)

        r_denominator = 1.0 - alpha2 - D1 + D1 ** 2
        # Eq. (8) loses its mixture parametrisation at a spectral line.
        # gamma_4 times the sum of term magnitudes bounds cancellation in
        # this four-term denominator. Treat an unresolved denominator as the
        # R=1 Rayleigh limit before dividing, including near-line PSDs whose
        # alpha2 and xm fall outside the unity guard above.
        r_roundoff = roundoff * (1.0 + abs(alpha2) + abs(D1) + D1 ** 2)
        if abs(r_denominator) <= r_roundoff:
            R = 1.0
        else:
            R = (alpha2 - xm - D1 ** 2) / r_denominator
        # The second Eq. (8) denominator can also round to zero: approach
        # R=1 from either side within gamma_4 and use the same Eq. (9) limit.
        if abs(1.0 - R) <= roundoff * max(1.0, abs(R)):
            E_Zm = math.sqrt(2.0) ** m_sn * gamma_m2
        else:
            D2 = r_denominator / (1.0 - R)
            D3 = 1.0 - D1 - D2
            # Substitute D3 and D2*(1-R): the numerator is D1**2.
            # Q=1.25*D1 also covers a zero exponential weight without 0/0.
            Q = 1.25 * D1
            E_Zm = (D1 * Q ** m_sn * gamma_m
                    + math.sqrt(2.0) ** m_sn * gamma_m2 * (D2 * abs(R) ** m_sn + D3))

    E_Sm = E_Zm * (2.0 * sqrt_m0) ** m_sn

    nu_p = moments.nu_p
    damage_rate = nu_p * E_Sm / A

    s_eq = E_Sm ** (1.0 / m_sn) if E_Sm > 0 else 0.0

    return SpectralFatigueResult(
        damage_rate=damage_rate,
        damage_per_year=damage_rate * 365.25 * 24 * 3600,
        equivalent_stress_range=round(s_eq, 3),
        method="Dirlik (1985)",
        bandwidth_parameter=eps,
        peak_rate=nu_p,
    )


# ---------------------------------------------------------------------------
# Benasciutti-Tovo method
# ---------------------------------------------------------------------------

def benasciutti_tovo_damage(
    moments: SpectralMoments,
    sn_slope: float,
    sn_intercept: float,
    duration: float = 1.0,
) -> SpectralFatigueResult:
    """Benasciutti-Tovo correction using the fitted BT2 weight (2005).

    Metals 11 (2021), 1333, Eqs. (11), (13),
    https://doi.org/10.3390/met11091333, gives
    ``lambda = w + (1-w)*alpha2**(m-1)``. The method assumes a stationary
    Gaussian stress process and a single-slope S-N curve without a fatigue
    limit. Finite positive moments must satisfy
    ``0 < alpha2 <= alpha1 <= 1``; slopes below unity are rejected because
    the reduction bound then no longer follows from Eq. (11).

    Moment and rate conventions are inherited from ``narrow_band_damage``.
    This correction does not qualify their absolute frequency units.

    Parameters
    ----------
    moments : SpectralMoments
    sn_slope : float
        Finite S-N slope, at least unity (algebraic reduction domain).
    sn_intercept : float
        Finite log10 of the range-based S-N intercept.
    duration : float
        Retained for API compatibility; returned damage is a rate.

    Returns
    -------
    SpectralFatigueResult
    """
    if not all(math.isfinite(v) and v > 0 for v in (
        moments.m0, moments.m1, moments.m2, moments.m4,
    )):
        raise ValueError("moments must be finite and positive")
    _check_sn_inputs(sn_slope, sn_intercept, duration)

    # Metals (2021), Eq. (2): dimensionless moment ratios. Separate square
    # roots avoid overflowing products of otherwise representable moments.
    alpha1 = moments.m1 / math.sqrt(moments.m0) / math.sqrt(moments.m2)
    alpha2 = moments.m2 / math.sqrt(moments.m0) / math.sqrt(moments.m4)
    # Accuracy and Stability of Numerical Algorithms, 2nd ed. (2002),
    # Sections 2.2 and 3.1, Lemma 3.1: two roots and two divisions give
    # alpha_hat/alpha=(1+d1)*(1+d2)/((1+d3)*(1+d4)), |di|<=u.
    # Hence |alpha_hat/alpha-1|<=gamma_4=4*u/(1-4*u). Ordering uses
    # both relative error bounds expressed in terms of the computed ratios.
    unit_roundoff = math.ulp(1.0) / 2.0
    roundoff = 4.0 * unit_roundoff / (1.0 - 4.0 * unit_roundoff)
    ordering_roundoff = roundoff / (1.0 - roundoff) * (alpha1 + alpha2)
    if not (0 < alpha2 <= 1.0 + roundoff
            and 0 < alpha1 <= 1.0 + roundoff
            and alpha2 - alpha1 <= ordering_roundoff):
        raise ValueError("moments must satisfy 0 < alpha2 <= alpha1 <= 1")
    # Normalize the same uncertainty interval on both sides of unity.
    if abs(alpha1 - 1.0) <= roundoff:
        alpha1 = 1.0
    if abs(alpha2 - 1.0) <= roundoff:
        alpha2 = 1.0
    alpha2 = min(alpha2, 1.0)
    alpha1 = min(max(alpha1, alpha2), 1.0)

    if alpha2 == 1.0:
        # Eq. (11) gives lambda=1 for a spectral line; Eq. (13) is 0/0.
        weight = 1.0
    else:
        # Eq. (13), factored using 1+a1*a2-a1-a2=(1-a1)*(1-a2).
        # Both fitted coefficients, 1.112 and 2.11, are from that equation.
        ratio = (alpha1 - alpha2) / (1.0 - alpha2)
        weight = ratio * (
            ratio + 1.112 * (1.0 - alpha1) * math.exp(2.11 * alpha2)
        )

    # Eq. (11): the convex mixture gives alpha2**(m-1) <= lambda <= 1.
    lam = weight + (1.0 - weight) * alpha2 ** (sn_slope - 1.0)
    nb_result = narrow_band_damage(moments, sn_slope, sn_intercept, duration)
    damage_rate = nb_result.damage_rate * lam
    # Eq. (4), N(range)=A/range**m: match damage at the reported peak rate.
    # Use unrounded damage rather than scaling an already rounded range.
    s_eq = (damage_rate * 10.0 ** sn_intercept / moments.nu_p) ** (1.0 / sn_slope)

    return SpectralFatigueResult(
        damage_rate=damage_rate,
        damage_per_year=damage_rate * 365.25 * 24 * 3600,
        equivalent_stress_range=round(s_eq, 3),
        method=f"Benasciutti-Tovo (BT2, rho={weight:.3f})",
        bandwidth_parameter=moments.bandwidth_parameter,
        peak_rate=moments.nu_p,
    )
