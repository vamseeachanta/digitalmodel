"""
Spectral fatigue analysis per DNV-RP-C203.

Stdlib-only implementation of narrow-band spectral fatigue damage
using trapezoidal integration for spectral moments.

Functions
---------
spectral_moment : Compute nth spectral moment from discrete spectrum.
zero_crossing_period : Zero-crossing period Tz from m0, m2.
bandwidth_parameter : Bandwidth epsilon from m0, m2, m4.
narrow_band_damage : Rayleigh-based narrow-band fatigue damage.
"""

from dataclasses import dataclass
import math

from digitalmodel.common._screening import require_finite, require_non_negative, require_positive
from digitalmodel.common.validate import non_negative_values


@dataclass
class FatigueDamageResult:
    """Result of a narrow-band fatigue damage calculation."""

    damage: float
    cycles: float
    stress_range_rms: float
    standard: str = "DNV-RP-C203"
    clause: str = "October 2011, App. D, Eq. (D.13-6), one sea state"


def spectral_moment(freqs: list, spectrum: list, n: int = 0) -> float:
    """Compute the nth spectral moment using trapezoidal integration.

    mn = integral of f^n * S(f) df

    Parameters
    ----------
    freqs : list[float]
        Frequency values in Hz (ascending order).
    spectrum : list[float]
        Spectral density values corresponding to *freqs*.
    n : int
        Moment order (0, 1, 2, 4, ...).

    Returns
    -------
    float
        The nth spectral moment.

    Raises
    ------
    ValueError
        If inputs are empty or mismatched in length.
    """
    freqs = non_negative_values("freqs", freqs)
    spectrum = non_negative_values("spectrum", spectrum)
    if freqs.ndim != 1 or spectrum.ndim != 1:
        raise ValueError("freqs and spectrum must be one-dimensional")
    n = require_non_negative("n", n)
    if not n.is_integer():
        raise ValueError("n must be a whole number")
    if len(freqs) == 0 or len(spectrum) == 0:
        raise ValueError("freqs and spectrum must be non-empty")
    if len(freqs) != len(spectrum):
        raise ValueError("freqs and spectrum must have same length")
    if len(freqs) < 2:
        raise ValueError("Need at least 2 points for integration")

    if (freqs[1:] <= freqs[:-1]).any():
        raise ValueError("freqs must be strictly increasing")
    total = 0.0
    try:
        for i in range(len(freqs) - 1):
            f0, f1 = float(freqs[i]), float(freqs[i + 1])
            y0 = (f0 ** n) * float(spectrum[i])
            y1 = (f1 ** n) * float(spectrum[i + 1])
            total += 0.5 * (y0 + y1) * (f1 - f0)
    except OverflowError as exc:
        raise ValueError("spectral moment out of range for n") from exc
    return require_finite("spectral moment", total)


def zero_crossing_period(m0: float, m2: float) -> float:
    """Zero-crossing period Tz = sqrt(m0 / m2).

    Parameters
    ----------
    m0 : float
        0th spectral moment (variance of process).
    m2 : float
        2nd spectral moment.

    Returns
    -------
    float
        Zero-crossing period in seconds.

    Raises
    ------
    ValueError
        If m0 <= 0 or m2 <= 0.
    """
    m0 = require_positive("m0", m0)
    m2 = require_positive("m2", m2)
    return math.sqrt(m0 / m2)


def bandwidth_parameter(m0: float, m2: float, m4: float) -> float:
    """Bandwidth parameter epsilon = sqrt(1 - m2^2 / (m0 * m4)).

    Parameters
    ----------
    m0 : float
        0th spectral moment.
    m2 : float
        2nd spectral moment.
    m4 : float
        4th spectral moment.

    Returns
    -------
    float
        Bandwidth parameter (0 = narrow-band, 1 = wide-band).
    """
    m0 = require_positive("m0", m0)
    m2 = require_positive("m2", m2)
    m4 = require_positive("m4", m4)
    # Cauchy-Schwarz for 1 and f² under the spectral measure.
    ratio = (m2 / math.sqrt(m0)) / math.sqrt(m4)
    if ratio > 1.0 and not math.isclose(ratio, 1.0, rel_tol=1e-12):
        raise ValueError("m2 squared must not exceed m0 times m4")
    return math.sqrt(max(0.0, 1.0 - ratio * ratio))


def narrow_band_damage(
    m0: float,
    tz_seconds: float,
    duration_seconds: float,
    sn_log_a: float,
    sn_m: float,
) -> FatigueDamageResult:
    """Narrow-band fatigue damage, DNV-RP-C203 (October 2011) App. D, Eq. (D.13-6).

    The equation is applied to one sea state and one heading (r_ij = 1);
    nu_0 * T_d is the cycle count N below (#4275 item 35).

    Uses Rayleigh distribution of stress ranges for a Gaussian
    narrow-band process.

    D = (N / a) * (2 * sqrt(2 * m0))^m * Gamma(1 + m/2)

    where N = duration / Tz, a = 10^sn_log_a.

    Parameters
    ----------
    m0 : float
        0th spectral moment of stress process (units: MPa^2).
    tz_seconds : float
        Zero-crossing period in seconds.
    duration_seconds : float
        Exposure duration in seconds.
    sn_log_a : float
        Log10 of S-N curve intercept (e.g. 12.164 for DNV D-curve).
    sn_m : float
        S-N curve inverse slope (e.g. 3.0).

    Returns
    -------
    FatigueDamageResult
        Damage, cycle count, and RMS stress range.
    """
    m0 = require_non_negative("m0", m0)
    tz_seconds = require_positive("tz_seconds", tz_seconds)
    duration_seconds = require_non_negative("duration_seconds", duration_seconds)
    sn_m = require_positive("sn_m", sn_m)
    sn_log_a = require_finite("sn_log_a", sn_log_a)
    if m0 <= 0:
        return FatigueDamageResult(
            damage=0.0, cycles=0.0, stress_range_rms=0.0
        )

    # RMS stress range (Rayleigh parameter)
    stress_range_rms = 2.0 * math.sqrt(2.0 * m0)

    # Number of cycles in exposure
    n_cycles = duration_seconds / tz_seconds

    # Narrow-band damage using gamma function
    try:
        a = 10.0 ** sn_log_a
        gamma_factor = math.gamma(1.0 + sn_m / 2.0)
        damage = (n_cycles / a) * (stress_range_rms ** sn_m) * gamma_factor
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("sn_log_a or sn_m out of range for damage") from exc
    require_finite("damage", damage)

    return FatigueDamageResult(
        damage=damage,
        cycles=n_cycles,
        stress_range_rms=stress_range_rms,
    )
