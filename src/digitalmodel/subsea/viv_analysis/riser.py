# ABOUTME: Riser VIV and hydrodynamics calculations for offshore pipeline/riser design.
# ABOUTME: Covers drag, vortex shedding, lock-in, VIV amplitude, fatigue, and effective tension.
"""Riser VIV and hydrodynamics calculations.

Implements formulae from:
  - Strouhal (1878), Bearman (1984) — vortex shedding frequency
  - Vandiver (1993), Eq. 3 — Skop-Griffin parameter definition
  - DNV-RP-C203 (October 2011) Tables 2-1 and 2-2, bilinear D-curve — VIV
    fatigue damage (Palmgren-Miner)
  - Sparks (1984) — effective tension accounting for internal/external pressure
  - Shear7 pinned-pinned beam natural frequency model (Vandiver, MIT)

Consistent SI units throughout: Pa, N, m, kg, s, Hz.
"""

import math
import numbers
from typing import Sequence

from digitalmodel.common import _screening as _checks
from digitalmodel.common._screening import at_limit, damage_sum, decimal_fraction
from digitalmodel.subsea.viv_analysis.vortex_shedding import VortexSheddingAnalyzer
from digitalmodel.viv_lock_in_bands import CF_LOCK_IN_VR_HIGH_MASS_RATIO

_LEGACY_SINGLE_SLOPE = "legacy_single_slope"
_SN_D_CURVES = ("air", "seawater_cp")

# Conventional VIV lock-in reduced velocity bounds (Blevins, 1990)
_VR_LOCK_IN_LOW, _VR_LOCK_IN_HIGH = CF_LOCK_IN_VR_HIGH_MASS_RATIO

# Validity range of the bundle interference correlation, as the docstring of
# drag_coefficient_bundle states it (p/D)
_PITCH_RATIO_LOW = 1.5
_PITCH_RATIO_HIGH = 4.0

# Strouhal number default for subcritical smooth cylinder
_ST_DEFAULT = 0.2


def _require_non_negative(name: str, value: float) -> None:
    """Raise ValueError naming the argument when it is negative or non-finite."""
    if not math.isfinite(value) or value < 0.0:
        raise ValueError(f"{name} must be zero or positive and finite, got {value}")


def _is_positive_finite(value: object) -> bool:
    """True for a real, finite number above zero (bool and None are not)."""
    return (
        isinstance(value, numbers.Real)
        and not isinstance(value, bool)
        and math.isfinite(value)
        and value > 0.0
    )


# ---------------------------------------------------------------------------
# Drag coefficient — smooth cylinder (piecewise Reynolds approximation)
# Based on Achenbach (1968) measurements.
# ---------------------------------------------------------------------------


def drag_coefficient_smooth_cylinder(Re: float) -> float:
    """Drag coefficient for a smooth circular cylinder.

    Piecewise model based on experimental data (Achenbach, 1968):
      - Subcritical  (Re < 2e5):  Cd ≈ 1.2
      - Critical     (2e5-5e5):   drag crisis — Cd falls to ≈ 0.3
      - Supercritical (Re > 5e5): Cd recovers to ≈ 0.5-0.7

    This is the baseline used for the bundle fit before
    bundle interference factors are applied.

    Args:
        Re: Reynolds number (U * D / nu), dimensionless. Must be positive.

    Returns:
        Drag coefficient Cd (dimensionless).

    Raises:
        ValueError: If Re is not positive and finite, or is missing; NaN is
            refused (assetutilities #319).
    """
    _checks.require_positive("Re", Re)

    if Re < 2.0e5:
        # Subcritical — approximately constant
        return 1.2

    if Re < 5.0e5:
        # Drag crisis — linear drop from 1.2 to 0.3
        fraction = (Re - 2.0e5) / (5.0e5 - 2.0e5)
        return 1.2 - fraction * (1.2 - 0.3)

    if Re < 1.0e6:
        # Post-critical recovery — linear rise from 0.3 to 0.6
        fraction = (Re - 5.0e5) / (1.0e6 - 5.0e5)
        return 0.3 + fraction * (0.6 - 0.3)

    # Fully turbulent supercritical — approximately constant
    return 0.6


# ---------------------------------------------------------------------------
# Drag coefficient — riser bundle
# ---------------------------------------------------------------------------


def drag_coefficient_bundle(
    Re: float,
    n_risers: int,
    pitch_diameter_ratio: float,
) -> float:
    """Effective drag coefficient for a riser bundle.

    For multiple parallel cylinders the inherited fit is

        Cd_bundle = Cd_single * (1 + k_interference * (n - 1) / (p/D))

    where k_interference = 0.5 is the interference amplification factor
    for p/D in [1.5, 4.0].

    Args:
        Re: Reynolds number for individual riser diameter (dimensionless).
        n_risers: Number of risers in the bundle (>= 1).
        pitch_diameter_ratio: Centre-to-centre spacing / riser diameter (p/D),
            a dimensionless ratio. Positive and finite; for two or more risers
            it must lie in the stated validity range [1.5, 4.0] (assetutilities #321).
            It is not used for a single riser.

    Returns:
        Effective bundle drag coefficient (dimensionless).

    Raises:
        ValueError: If n_risers is not a whole number >= 1, Re is not
            positive and finite, pitch_diameter_ratio is not positive and
            finite, or, for two or more risers, pitch_diameter_ratio is
            outside [1.5, 4.0] (assetutilities #321). The message names the argument.

    Reference: source for the fit and pitch range not established.
    """
    _checks.require_finite("n_risers", n_risers)
    if n_risers < 1 or n_risers != int(n_risers):
        raise ValueError(f"n_risers must be >= 1 and a whole number, got {n_risers!r}")
    _checks.require_positive("pitch_diameter_ratio", pitch_diameter_ratio)

    Cd_single = drag_coefficient_smooth_cylinder(Re)

    if n_risers == 1:
        return Cd_single

    _checks.require_in_range(
        "pitch_diameter_ratio",
        pitch_diameter_ratio,
        _PITCH_RATIO_LOW,
        _PITCH_RATIO_HIGH,
    )
    k_interference = 0.5
    amplification = 1.0 + k_interference * (n_risers - 1) / pitch_diameter_ratio
    return Cd_single * amplification


# ---------------------------------------------------------------------------
# Strouhal vortex shedding frequency
# ---------------------------------------------------------------------------


def strouhal_frequency(U: float, D: float, St: float = _ST_DEFAULT) -> float:
    """Vortex shedding frequency using the Strouhal relationship.

    f_s = St * U / D

    Args:
        U: Flow speed [m/s]. Zero or positive.
        D: Riser outer diameter [m]. Must be positive.
        St: Strouhal number, dimensionless (default 0.2 for subcritical
            smooth cylinder). Zero or positive.

    Returns:
        Vortex shedding frequency f_s [Hz].

    Raises:
        ValueError: If D <= 0, U or St is negative, or any input is non-finite.

    Reference: the Strouhal relation f_s = St * U / D ((m/s) / m = Hz); the
    module header cites Strouhal (1878) and Bearman (1984) for it.
    """
    if not _is_positive_finite(D):
        raise ValueError(f"D: Diameter must be positive and finite, got {D!r}")
    _require_non_negative("U", U)
    _require_non_negative("St", St)
    if St == 0:
        return 0.0
    return VortexSheddingAnalyzer().shedding_frequency(D, U, St)


# ---------------------------------------------------------------------------
# Reduced velocity
# ---------------------------------------------------------------------------


def reduced_velocity(U: float, f_n: float, D: float) -> float:
    """Reduced velocity for VIV assessment.

    Vr = U / (f_n * D)

    VIV lock-in typically occurs for Vr in [4, 8] (smooth cylinder,
    Blevins 1990).

    Args:
        U: Flow speed [m/s]. Zero or positive.
        f_n: Natural frequency of the riser mode [Hz]. Must be positive.
        D: Riser outer diameter [m]. Must be positive.

    Returns:
        Reduced velocity Vr (dimensionless).

    Raises:
        ValueError: If f_n <= 0, D <= 0, U is negative, or any input is non-finite.
    """
    if not _is_positive_finite(f_n):
        raise ValueError(
            f"f_n: Natural frequency must be positive and finite, got {f_n!r}"
        )
    if not _is_positive_finite(D):
        raise ValueError(f"D: Diameter must be positive and finite, got {D!r}")
    _require_non_negative("U", U)
    # Evaluate the decimal inputs before converting the ratio to a float.
    # At U=0.04 and f_n=D=0.1 a binary product would miss lock-in.
    ratio = decimal_fraction(U) / (decimal_fraction(f_n) * decimal_fraction(D))
    return at_limit(ratio, _VR_LOCK_IN_LOW, _VR_LOCK_IN_HIGH)


# ---------------------------------------------------------------------------
# VIV lock-in condition
# ---------------------------------------------------------------------------


def viv_lock_in(Vr: float) -> bool:
    """Determine whether VIV lock-in conditions are met.

    Lock-in occurs when the vortex shedding frequency synchronises with the
    structural natural frequency.  Conventional bounds: Vr in [4, 8].

    Args:
        Vr: Reduced velocity (dimensionless). Zero or positive and finite.

    Returns:
        True if Vr is within the lock-in range [4, 8], else False.

    Raises:
        ValueError: If Vr is negative, NaN, infinite or missing (assetutilities #319).

    Reference: the conventional lock-in band 4 <= Vr <= 8 for a smooth
    cylinder, which this module attributes to Blevins (1990).
    """
    _checks.require_non_negative("Vr", Vr)
    return _VR_LOCK_IN_LOW <= Vr <= _VR_LOCK_IN_HIGH


# ---------------------------------------------------------------------------
# VIV amplitude response (unverified fit)
# ---------------------------------------------------------------------------


def viv_amplitude_response(Vr: float, Ks: float) -> float:
    """Cross-flow VIV amplitude response from an unverified fit.

    The source of the peak and Gaussian envelope is not established.
    Within lock-in the peak 1.29 / (1 + 0.21 * Ks^1.29) is scaled by a
    Gaussian centred at Vr = 6 with sigma = 1.5. Outside, A/D = 0.

    Args:
        Vr: Reduced velocity (dimensionless).
        Ks: Mass-damping parameter (Skop-Griffin): Ks = 8 * pi^2 * St^2 * m* * zeta
            (Vandiver 1993, Eq. 3),
            where m* = m / (rho * D^2) and zeta is the structural damping ratio.
            Zero or positive.

    Returns:
        Non-dimensional cross-flow amplitude A/D (>= 0).

    Raises:
        ValueError: If Ks is negative or non-finite, even outside lock-in.
    """
    _require_non_negative("Ks", Ks)
    if not viv_lock_in(Vr):
        return 0.0

    A_max_peak = 1.29 / (1.0 + 0.21 * Ks**1.29)

    # Gaussian envelope within lock-in band
    Vr_res = 6.0  # resonant reduced velocity
    sigma = 1.5
    envelope = math.exp(-0.5 * ((Vr - Vr_res) / sigma) ** 2)

    return float(A_max_peak * envelope)


# ---------------------------------------------------------------------------
# VIV fatigue damage  (S-N Palmgren-Miner rule, DNV-RP-C203 D-curve)
# ---------------------------------------------------------------------------


def _cycles(stress: float, environment: str) -> float:
    """Use the shorter life at the join of the rounded D-curve branches."""
    # Current assetutilities provides the shared S-N helper. Its v0.2.1
    # release predates that helper, so retain support for the pinned release.
    try:
        from assetutilities.calculations.sn_curve import (
            dnv_rp_c203_2011_d_curve,
            sn_cycles_to_failure,
        )
    except ModuleNotFoundError as exc:
        if exc.name != "assetutilities.calculations.sn_curve":
            raise
    else:
        if environment == _LEGACY_SINGLE_SLOPE:
            curve = dnv_rp_c203_2011_d_curve("air")
            return float(curve.a1_stress_unit_pow_m1_cycles / stress**curve.m1)
        return sn_cycles_to_failure(stress, dnv_rp_c203_2011_d_curve(environment))

    from digitalmodel.fatigue.c203_sn_tables import (
        BILINEAR,
        N_KNEE_AIR,
        N_KNEE_SEAWATER_CP,
    )

    row = BILINEAR["D"]
    cp = environment == "seawater_cp"
    a1 = 10.0 ** (row.log_a1_cp if cp else row.log_a1_air)
    n1 = a1 / stress**row.m1
    if environment == _LEGACY_SINGLE_SLOPE:
        return float(n1)
    knee = N_KNEE_SEAWATER_CP if cp else N_KNEE_AIR
    switch = (a1 / knee) ** (1 / row.m1)
    scale = switch**row.m2
    a2 = 10.0**row.log_a2
    if stress >= switch:
        return float(min(n1, a2 / scale))
    return float(min(a2, knee * scale) / stress**row.m2)


def sn_d_curve_cycles(stress_range_MPa: float, environment: str) -> float:
    """Cycles to failure on the bilinear DNV-RP-C203 (October 2011) D-curve.

    Args:
        stress_range_MPa: Stress range S [MPa], > 0.
        environment: ``"air"`` (Table 2-1) or ``"seawater_cp"`` (Table 2-2,
            seawater with cathodic protection).

    Returns:
        Cycles to failure N. The first segment (m1 = 3) applies while
        N <= knee_cycles, capped at the shorter life at the switch to
        prevent a jump from rounded intercepts. Beyond the knee the second
        segment (m2 = 5) applies.

    Raises:
        ValueError: If ``environment`` is not one of the two tabulated rows,
            or the stress range is not positive.
    """
    if environment not in _SN_D_CURVES:
        raise ValueError(
            f"environment must be one of {sorted(_SN_D_CURVES)}, got {environment!r}"
        )
    if not _is_positive_finite(stress_range_MPa):
        raise ValueError(
            f"stress_range_MPa must be positive and finite, got {stress_range_MPa!r}"
        )
    return _cycles(stress_range_MPa, environment)


def viv_fatigue_damage(
    stress_ranges: Sequence[float],
    cycle_counts: Sequence[int | float],
    *,
    environment: str,
) -> float:
    """Cumulative VIV fatigue damage using the Palmgren-Miner rule.

    D = sum(n_i / N_i)

    N_i is taken from the bilinear DNV-RP-C203 (October 2011) D-curve, see
    :func:`sn_d_curve_cycles`:

    - ``environment="air"``: Table 2-1, m1 = 3 and log a1 = 12.164 up to
      1e7 cycles, m2 = 5 and log a2 = 15.606 beyond.
    - ``environment="seawater_cp"``: Table 2-2, m1 = 3 and log a1 = 11.764
      up to 1e6 cycles, m2 = 5 and log a2 = 15.606 beyond.
    - ``environment="legacy_single_slope"``: the single-slope curve used
      before assetutilities #272 (log a = 12.164, m = 3 at every cycle count). It
      overstates damage for stress ranges below the 52.63 MPa knee and is
      not a DNV-RP-C203 curve; use it only to reproduce earlier results.

    The environment has no default: callers choose the table row. The
    thickness correction and the B1 low-cycle cap are not applied.

    Args:
        stress_ranges: Sequence of stress ranges [Pa]. Zero gives no damage.
        cycle_counts:  Corresponding number of cycles (n_i). Zero gives no
            damage.
        environment:   ``"air"``, ``"seawater_cp"`` or
            ``"legacy_single_slope"`` (keyword only).

    Returns:
        Total Palmgren-Miner fatigue damage sum D (dimensionless).
        D >= 1.0 implies fatigue failure.

    Raises:
        ValueError: If lengths of stress_ranges and cycle_counts differ, a
            stress range or cycle count is negative or non-finite, or the environment
            is not one of the three names above.
    """
    if environment != _LEGACY_SINGLE_SLOPE and environment not in _SN_D_CURVES:
        raise ValueError(
            "environment must be one of "
            f"{sorted(_SN_D_CURVES) + [_LEGACY_SINGLE_SLOPE]}, "
            f"got {environment!r}"
        )
    if len(stress_ranges) != len(cycle_counts):
        raise ValueError(
            f"stress_ranges length ({len(stress_ranges)}) must equal "
            f"cycle_counts length ({len(cycle_counts)})"
        )

    if len(stress_ranges) == 0:
        raise ValueError("stress_ranges and cycle_counts must be nonempty")
    fractions = []
    for i, (sigma_Pa, n_i) in enumerate(zip(stress_ranges, cycle_counts)):
        for name, value in (("stress_ranges", sigma_Pa), ("cycle_counts", n_i)):
            if isinstance(value, bool) or not isinstance(value, numbers.Real):
                raise ValueError(f"{name}[{i}] must be a real number")
        _require_non_negative(f"stress_ranges[{i}]", sigma_Pa)
        _require_non_negative(f"cycle_counts[{i}]", n_i)
        if sigma_Pa == 0.0 or n_i == 0.0:
            continue
        sigma_MPa = sigma_Pa / 1e6
        if environment == _LEGACY_SINGLE_SLOPE:
            N_i = _cycles(sigma_MPa, environment)
        else:
            N_i = sn_d_curve_cycles(sigma_MPa, environment)
        fractions.append(n_i / N_i)

    return damage_sum(fractions)


# ---------------------------------------------------------------------------
# Effective tension  (Sparks (1984) — internal pressure effects on riser tension)
# ---------------------------------------------------------------------------


def effective_tension(
    T_wall: float,
    pi: float,
    pe: float,
    D: float,
    t: float,
) -> float:
    """Effective (Lagrangian) tension accounting for internal and external pressure.

    Per Sparks (1984):
        T_eff = T_wall - pi * A_i + pe * A_e

    where:
        A_i = pi * r_i^2  (internal cross-section area)
        A_e = pi * (D/2)^2 (external cross-section area)
        r_i = D/2 - t      (internal radius)

    The effective tension governs riser dynamics (natural frequency, buckling)
    whereas T_wall is the physical stress resultant in the pipe wall.

    Args:
        T_wall: Wall tension (true wall tension) [N].
        pi: Non-negative internal fluid pressure [Pa].
        pe: Non-negative external hydrostatic pressure [Pa].
        D: Outer diameter [m].
        t: Wall thickness [m].

    Returns:
        Effective tension T_eff [N].
    """
    _checks.require_positive("D", D)
    _checks.require_positive("t", t)
    _checks.require_non_negative("pi", pi)
    _checks.require_non_negative("pe", pe)
    _checks.require_finite("T_wall", T_wall)
    if t >= D / 2:
        raise ValueError(f"t must be less than D/2 ({D / 2}), got {t!r}")
    r_i = D / 2.0 - t
    A_i = math.pi * r_i**2
    A_e = math.pi * (D / 2.0) ** 2
    return float(T_wall - pi * A_i + pe * A_e)


# ---------------------------------------------------------------------------
# Riser natural frequency — pinned-pinned Euler-Bernoulli beam
# ---------------------------------------------------------------------------


def riser_natural_frequency(
    n: int,
    L: float,
    EI: float,
    m: float,
) -> float:
    """Natural frequency of mode n for a pinned-pinned uniform beam (riser).

    Euler-Bernoulli beam, pinned at both ends, no axial tension:

        f_n = (pi / 2) * (n / L)**2 * sqrt(EI / m)

    Reference: derived here. The free-vibration equation
    EI d4w/dx4 + m d2w/dt2 = 0 with the pinned-pinned mode
    w = sin(n pi x / L) sin(omega t) gives EI (n pi / L)**4 = m omega**2,
    so omega_n = (n pi / L)**2 sqrt(EI / m) and f_n = omega_n / (2 pi).

    Units: sqrt(EI / m) = sqrt(N m^2 / (kg/m)) = sqrt(m^4 / s^2) = m^2/s;
    (1/m)^2 * m^2/s = 1/s = Hz.

    Before assetutilities #317 this function returned (n / (2 L)) sqrt(EI / m), which is in
    m/s, not Hz (the taut-string form with EI in place of a tension). The
    frequency now scales with n**2 and 1/L**2. Effective tension, which
    raises the frequency of a real riser, is not included.

    Args:
        n: Mode number (dimensionless, whole number >= 1, 1 = fundamental).
        L: Span between the pinned ends [m]. Positive and finite.
        EI: Bending stiffness [N·m²]. Positive and finite.
        m: Mass per unit length [kg/m], including contents and added mass
            if the caller wants them. Positive and finite.

    Returns:
        Natural frequency f_n [Hz].

    Raises:
        ValueError: If n is not a whole number >= 1, or L, EI or m is not
            positive and finite (the message names the argument).
    """
    if not (_is_positive_finite(n) and n >= 1 and n == int(n)):
        raise ValueError(f"Mode number n must be >= 1 and a whole number, got {n!r}")
    for name, value in (("L", L), ("EI", EI), ("m", m)):
        if not _is_positive_finite(value):
            raise ValueError(f"{name} must be positive and finite, got {value!r}")

    return float((math.pi / 2.0) * (n / L) ** 2 * math.sqrt(EI / m))
