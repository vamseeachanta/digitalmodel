# ABOUTME: Steel Catenary Riser (SCR) fatigue calculations for deepwater applications.
# ABOUTME: Implements Allen 1995 VIV, Brooks 1987 screening, KC number, and TDZ fatigue.

"""Steel Catenary Riser (SCR) fatigue calculation module.

References:
- Allen, D.W. (1995) — Vortex-Induced Vibration Analysis of a TLP, OTC.
- Brooks, I.H. (1987) — A Pragmatic Approach to Vortex-Induced Vibrations, OTC.
- OTC1997-8494 — Code Conflicts: pipeline codes for SCR design.
- OTC2001-13109 — SCR Fatigue at Low Keulegan-Carpenter Number.
"""

from typing import List, Tuple

from digitalmodel.common import _screening as _checks
from digitalmodel.common._screening import damage_sum
from digitalmodel.wave_loads.coefficients import keulegan_carpenter

# Threshold reduced velocity for VIV onset (Brooks 1987)
_VR_ONSET = 4.0

# Brooks (1987) lock-in amplitude ratio A/D
_BROOKS_LOCK_IN_A_OVER_D = 0.9

# KC threshold below which soil interaction increases fatigue damage
_KC_SOIL_THRESHOLD = 10.0


def keulegan_carpenter_number(
    u_m: float,
    period: float,
    diameter: float,
) -> float:
    """Compute the Keulegan-Carpenter (KC) number for oscillatory flow.

    KC = U_m * T / D

    KC characterises the ratio of fluid particle displacement to pipe diameter
    in oscillatory flow. For sinusoidal flow the Morison peak drag to
    inertia ratio is Cd*KC/(pi²*Cm). Low KC favours inertia for fixed coefficients.

    Args:
        u_m: Maximum oscillatory flow velocity amplitude [m/s].
        period: Wave or oscillation period [s].
        diameter: Pipe outer diameter [m].

    Returns:
        Keulegan-Carpenter number (dimensionless).

    Raises:
        ValueError: If diameter or period are non-positive, or u_m is negative.
    """
    _checks.require_positive("diameter", diameter)
    _checks.require_positive("period", period)
    _checks.require_non_negative("u_m", u_m)
    return float(keulegan_carpenter(u_m, period, diameter))


def soil_interaction_fatigue_factor(kc: float) -> float:
    """Compute the soil interaction fatigue correction factor for the TDZ.

    At low KC numbers (< 10) the soil-pipe interaction at the touch-down zone
    damps relative motion differently than at higher KC, leading to elevated
    effective stress ranges. This factor amplifies fatigue damage to account
    for that effect (OTC2001-13109).

    Factor model:
        kc >= 10  → factor = 1.0   (no correction)
        kc < 10   → factor = 1.0 + 0.5 * (1 - kc / 10)^2  (parabolic ramp)

    Args:
        kc: Keulegan-Carpenter number (dimensionless).

    Returns:
        Soil interaction correction factor, dimensionless (>= 1.0). The
        threshold KC = 10 and the coefficient 0.5 are attributed to
        OTC2001-13109 here; the paper is not in the repository and they have
        not been checked against it.

    Raises:
        ValueError: If kc is negative.
    """
    _checks.require_non_negative("kc", kc)
    if kc >= _KC_SOIL_THRESHOLD:
        return 1.0
    fraction = 1.0 - kc / _KC_SOIL_THRESHOLD
    return float(1.0 + 0.5 * fraction**2)


def fatigue_damage_tdz(
    stress_ranges: List[float],
    cycle_counts: List[float],
    kc_numbers: List[float],
    a_param: float,
    m_param: float,
) -> float:
    """Compute accumulated fatigue damage at the SCR touch-down zone (TDZ).

    Applies Miner's rule with a soil interaction correction for low KC regimes:
        N_fi = A / (Delta_sigma_i)^m / soil_factor_i
        D = sum(n_i / N_fi)

    The soil interaction factor amplifies damage for KC < 10 following
    the approach in OTC2001-13109.

    Args:
        stress_ranges: Hot-spot stress ranges per bin [Pa or consistent units].
        cycle_counts: Applied cycle count per bin, zero or more.
        kc_numbers: Keulegan-Carpenter number for each bin (dimensionless).
        a_param: S-N curve intercept constant A, in the stress unit of
            ``stress_ranges`` raised to the power m, times cycles (for
            example MPa^m cycles when the stress ranges are in MPa).
        m_param: S-N curve slope exponent m (dimensionless).

    Returns:
        Total Miner's damage sum (dimensionless).

    Raises:
        ValueError: If input lists have different lengths, a stress range is
            not positive, or A or m is not positive.
            A negative, NaN, infinite or missing cycle count raises
            ValueError naming it (assetutilities #320).
    """
    _checks.require_positive("a_param", a_param)
    _checks.require_positive("m_param", m_param)
    if not (len(stress_ranges) == len(cycle_counts) == len(kc_numbers)):
        raise ValueError(
            "stress_ranges, cycle_counts, and kc_numbers must have the same length; "
            f"got {len(stress_ranges)}, {len(cycle_counts)}, {len(kc_numbers)}"
        )
    for i, n_i in enumerate(cycle_counts):
        _checks.require_non_negative(f"cycle_counts[{i}]", n_i)
    fractions = []
    for i, (sigma, n_i, kc) in enumerate(zip(stress_ranges, cycle_counts, kc_numbers)):
        sigma = _checks.require_positive(f"stress_ranges[{i}]", sigma)
        _checks.require_non_negative(f"kc_numbers[{i}]", kc)
        soil_factor = soil_interaction_fatigue_factor(kc)
        n_f = float(a_param / sigma**m_param)
        fractions.append(n_i / n_f * soil_factor)
    return damage_sum(fractions)


def scr_sn_fatigue_life(
    sigma_a: float,
    a_param: float,
    m_param: float,
) -> float:
    """Compute the S-N fatigue life for an SCR stress amplitude.

    The stress range is double the amplitude:
        Delta_sigma = 2 * sigma_a
        N_f = A / (Delta_sigma)^m

    Args:
        sigma_a: Stress amplitude (half range) [Pa or consistent units].
        a_param: S-N curve intercept constant A, in the stress unit of
            ``sigma_a`` raised to the power m, times cycles (for example
            MPa^m cycles when sigma_a is in MPa).
        m_param: S-N curve slope exponent m (dimensionless).

    Returns:
        Number of cycles to failure N_f (cycles).

    Raises:
        ValueError: If sigma_a or a_param are non-positive, or m_param is
            not positive.

    Reference: derived here, N_f = A / (2 * sigma_a)^m: the one-slope S-N
    curve with the stress range
    taken as twice the amplitude.
    """
    _checks.require_positive("sigma_a", sigma_a)
    _checks.require_positive("a_param", a_param)
    _checks.require_positive("m_param", m_param)
    delta_sigma = 2.0 * sigma_a
    return float(a_param / delta_sigma**m_param)


def allen_viv_amplitude_ratio(vr: float) -> float:
    """Predict VIV amplitude ratio A/D for an SCR using Allen's (1995) curve fit.

    Piecewise linear model fitted to Allen's TLP riser VIV data:
        Vr < 4.0               → A/D = 0.0  (no lock-in)
        4.0 <= Vr <= 8.0       → A/D = 0.2 * (Vr - 4.0)  (linear onset)
        Vr > 8.0               → A/D = 0.8  (saturation)

    The reduced velocity Vr = U / (f_n * D) where U is the current speed,
    f_n is the riser natural frequency, and D is the diameter.

    Args:
        vr: Reduced velocity (dimensionless).

    Returns:
        VIV amplitude-to-diameter ratio A/D (dimensionless).

    Raises:
        ValueError: If vr is negative.
    """
    _checks.require_non_negative("vr", vr)
    if vr < 4.0:
        return 0.0
    if vr <= 8.0:
        return float(0.2 * (vr - 4.0))
    return 0.8


def brooks_viv_screening(vr: float) -> Tuple[bool, float]:
    """Apply Brooks' (1987) pragmatic VIV screening criterion for SCRs.

    Screening rule:
        Vr <= 4.0  → no VIV risk; A/D = 0.0
        Vr > 4.0   → potential VIV; A/D ≈ 0.9 (lock-in estimate)

    Brooks' lock-in amplitude of A/D ≈ 0.9 is a conservative upper-bound
    estimate used for initial screening of deepwater riser designs.

    Args:
        vr: Reduced velocity Vr = U / (f_n * D) (dimensionless).

    Returns:
        Tuple of (viv_risk: bool, a_over_d: float).
        viv_risk is True when Vr > 4.0.
        a_over_d is the predicted amplitude ratio.

    Raises:
        ValueError: If vr is negative.
    """
    _checks.require_non_negative("vr", vr)
    if vr > _VR_ONSET:
        return True, float(_BROOKS_LOCK_IN_A_OVER_D)
    return False, 0.0
