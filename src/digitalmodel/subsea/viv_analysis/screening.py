#!/usr/bin/env python3
"""
ABOUTME: VIV susceptibility screening using reduced velocity criteria, lock-in
detection, and safety factor evaluation per DNV-RP-C205 and DNV-RP-F105.
"""

import numpy as np
from typing import List, Optional, Tuple
import logging

from .models import (
    TubularMember,
    CurrentProfile,
    CurrentProfileType,
    FluidProperties,
    ReducedVelocityResult,
    VIVScreeningResult,
    DesignCode,
    LOCK_IN_RANGES
)
from .frequency_calculator import FrequencyCalculator
from .vortex_shedding import VortexSheddingAnalyzer

from .validation import (
    require_positive, require_nonnegative, validate_lock_in_inputs,
)

logger = logging.getLogger(__name__)

_CROSS_FLOW_VR_MIN, _CROSS_FLOW_VR_MAX = LOCK_IN_RANGES["cross_flow"]


def _profile_pieces(profile: CurrentProfile, length: float) -> list:
    """Split a current profile over depths [0, length] into monotone pieces.

    Each piece is ``(z0, z1, v0, v1, depth_of)``: the speed runs monotonically
    from ``v0`` at ``z0`` to ``v1`` at ``z1``, and ``depth_of(v)`` returns the
    depth of speed ``v`` within the piece (``None`` for a constant piece).
    Piecewise-linear profiles break at the ends and at every in-span custom
    knot, so their extrema are exact. A power law is discontinuous at the
    surface (``velocity_at_depth(0)`` is the surface speed, while the
    submerged speed tends to 0 for a positive exponent), so the surface point
    and the submerged range are separate pieces and are never bridged.
    """
    def speed_at(depth: float) -> float:
        speed = float(profile.velocity_at_depth(depth))
        require_nonnegative("Current velocity", speed)
        return speed

    require_nonnegative("Surface velocity", profile.surface_velocity)
    if profile.profile_type == CurrentProfileType.POWER_LAW:
        v_s, n = profile.surface_velocity, profile.power_exponent
        z_ref = max(profile.reference_depth, 1.0)
        pieces = [(0.0, 0.0, v_s, v_s, None)]
        v_end = speed_at(length)
        if n == 0 or v_s == 0:
            pieces.append((0.0, length, v_end, v_end, None))
        else:
            v_start = 0.0 if n > 0 else np.inf  # limit as depth tends to 0
            pieces.append((
                0.0, length, v_start, v_end,
                lambda v: z_ref * (v / v_s) ** (1.0 / n),
            ))
        return pieces

    knots = []
    if profile.profile_type == CurrentProfileType.CUSTOM:
        if profile.velocities is not None:
            for speed in profile.velocities:
                require_nonnegative("Current velocity", speed)
        if profile.depths is not None:
            knots = sorted(d for d in profile.depths if 0.0 < d < length)
    zs = [0.0, *knots, length]
    pieces = []
    for z0, z1 in zip(zs[:-1], zs[1:]):
        # One-sided limits at interior knots: a repeated custom depth is a
        # step, and its two sides must not be bridged by one linear piece.
        v0 = speed_at(z0 if z0 == 0.0 else np.nextafter(z0, z1))
        v1 = speed_at(z1 if z1 == length else np.nextafter(z1, z0))
        if v0 == v1:
            pieces.append((z0, z1, v0, v1, None))
        else:
            pieces.append((
                z0, z1, v0, v1,
                lambda v, z0=z0, z1=z1, v0=v0, v1=v1:
                    z0 + (v - v0) / (v1 - v0) * (z1 - z0),
            ))
    return pieces


def _band_depth_intervals(pieces: list, v_lo: float, v_hi: float) -> list:
    """Depth intervals (m) where the profile speed lies in [v_lo, v_hi]."""
    intervals = []
    for z0, z1, v0, v1, depth_of in pieces:
        lo, hi = max(min(v0, v1), v_lo), min(max(v0, v1), v_hi)
        if lo > hi:
            continue
        if depth_of is None:
            za, zb = z0, z1
        else:
            za, zb = sorted((depth_of(lo), depth_of(hi)))
            za, zb = max(za, z0), min(zb, z1)
        if intervals and za <= intervals[-1][1] + 1e-12:
            intervals[-1] = (intervals[-1][0], max(intervals[-1][1], zb))
        else:
            intervals.append((float(za), float(zb)))
    return intervals


class VIVScreening:
    """
    VIV susceptibility screening per design codes.

    Implements reduced velocity criteria and lock-in detection
    per DNV-RP-C205, DNV-RP-F105, and API RP 2A.
    """

    def __init__(
        self,
        fluid: Optional[FluidProperties] = None,
        design_code: DesignCode = DesignCode.DNV_RP_C205
    ):
        """
        Initialize VIV screening.

        Args:
            fluid: Fluid properties
            design_code: Design code for criteria
        """
        self.fluid = fluid or FluidProperties()
        self.design_code = design_code
        self.freq_calc = FrequencyCalculator(fluid)
        self.shedding_calc = VortexSheddingAnalyzer(fluid)

    def reduced_velocity(
        self,
        current_velocity: float,
        natural_frequency: float,
        diameter: float
    ) -> float:
        """
        Calculate reduced velocity.

        V_r = V / (f_n * D)

        Args:
            current_velocity: Current velocity (m/s)
            natural_frequency: Natural frequency (Hz)
            diameter: Cylinder diameter (m)

        Returns:
            Reduced velocity (dimensionless)
        """
        require_positive("Natural frequency", natural_frequency)
        require_positive("Diameter", diameter)
        require_nonnegative("Current velocity", current_velocity)

        V_r = current_velocity / (natural_frequency * diameter)
        require_nonnegative("Reduced velocity", V_r)
        return V_r

    def check_lock_in(
        self,
        reduced_velocity: float,
        vr_min: float = _CROSS_FLOW_VR_MIN,
        vr_max: float = _CROSS_FLOW_VR_MAX
    ) -> Tuple[bool, float, str]:
        """
        Check if reduced velocity is in lock-in range.

        Args:
            reduced_velocity: Reduced velocity V_r
            vr_min: Lower reduced-velocity bound (empirical cross-flow default)
            vr_max: Upper reduced-velocity bound (empirical cross-flow default)

        Returns:
            Tuple of (is_lock_in, margin, status)
            - is_lock_in: True if in lock-in range
            - margin: Distance from lock-in range (positive = inside)
            - status: "safe", "marginal", or "lock-in"
        """
        validate_lock_in_inputs(reduced_velocity, vr_min, vr_max)
        # Check if in lock-in range
        in_range = bool(vr_min <= reduced_velocity <= vr_max)

        if in_range:
            # Inside lock-in range
            # Margin = minimum distance to boundaries
            margin_lower = reduced_velocity - vr_min
            margin_upper = vr_max - reduced_velocity
            margin = min(margin_lower, margin_upper)
            status = "lock-in"

        elif reduced_velocity < vr_min:
            # Below lock-in range
            margin = vr_min - reduced_velocity
            if margin < 1.0:
                status = "marginal"  # Close to lock-in
            else:
                status = "safe"

        else:  # reduced_velocity > vr_max
            # Above lock-in range
            margin = reduced_velocity - vr_max  # Positive but above range
            if margin < 1.0:
                status = "marginal"
            else:
                status = "safe"

        return in_range, margin, status

    def calculate_safety_factor(
        self,
        reduced_velocity: float,
        vr_min: float = _CROSS_FLOW_VR_MIN,
        vr_max: float = _CROSS_FLOW_VR_MAX
    ) -> float:
        """
        Calculate safety factor against VIV lock-in.

        Below the lock-in band, SF = V_r_min / V_r. Above the band,
        SF = V_r / V_r_max. Inside the band, SF is at or below 1.0.

        Args:
            reduced_velocity: Reduced velocity
            vr_min: Minimum lock-in V_r
            vr_max: Maximum lock-in V_r

        Returns:
            Safety factor (> 1.0 is safe)
        """
        validate_lock_in_inputs(reduced_velocity, vr_min, vr_max)
        if reduced_velocity == 0:
            return 0.0

        if reduced_velocity < vr_min:
            return vr_min / reduced_velocity

        if reduced_velocity > vr_max:
            return reduced_velocity / vr_max

        lower_ratio = reduced_velocity / vr_min
        upper_ratio = vr_max / reduced_velocity
        return 1.0 / min(lower_ratio, upper_ratio)

    def screen_member(
        self,
        member: TubularMember,
        current_velocity: float,
        mode: int = 1,
        strouhal_number: float = 0.2,
        vr_min: float = _CROSS_FLOW_VR_MIN,
        vr_max: float = _CROSS_FLOW_VR_MAX
    ) -> VIVScreeningResult:
        """
        Screen tubular member for VIV susceptibility.

        Args:
            member: Tubular member
            current_velocity: Current velocity (m/s)
            mode: Mode number to check
            strouhal_number: Strouhal number
            vr_min: Minimum lock-in reduced velocity
            vr_max: Maximum lock-in reduced velocity

        Returns:
            VIVScreeningResult with susceptibility assessment
        """
        # Calculate natural frequency
        freq_result = self.freq_calc.calculate_natural_frequency(
            member,
            mode=mode,
            include_added_mass=True
        )
        f_n = freq_result.frequency

        # Calculate vortex shedding frequency
        shedding_result = self.shedding_calc.analyze_member(
            member,
            current_velocity,
            strouhal_number=strouhal_number
        )
        f_s = shedding_result.shedding_frequency

        # Reduced velocity
        V_r = self.reduced_velocity(
            current_velocity,
            f_n,
            member.outer_diameter
        )

        # Lock-in check
        is_lock_in, margin, status = self.check_lock_in(V_r, vr_min, vr_max)

        # Safety factor
        sf = self.calculate_safety_factor(V_r, vr_min, vr_max)

        # Susceptibility
        is_susceptible = bool(is_lock_in or status == "marginal")

        # Recommendation
        if status == "lock-in":
            recommendation = "VIV suppression REQUIRED - in lock-in range"
        elif status == "marginal":
            recommendation = "VIV suppression RECOMMENDED - near lock-in"
        else:
            if sf < 1.5:
                recommendation = "Monitor VIV - low safety factor"
            else:
                recommendation = "VIV risk acceptable"

        return VIVScreeningResult(
            member_name=member.name,
            natural_frequency=f_n,
            shedding_frequency=f_s,
            reduced_velocity=V_r,
            is_susceptible=is_susceptible,
            lock_in_status=status,
            safety_factor=sf,
            recommendation=recommendation,
            details={
                'mode': mode,
                'current_velocity': current_velocity,
                'diameter': member.outer_diameter,
                'frequency_ratio': f_s / f_n if f_n > 0 else 0.0,
                'reynolds_number': shedding_result.reynolds_number,
                'vr_range': (vr_min, vr_max),
                'lock_in_margin': margin
            }
        )

    def screen_multiple_modes(
        self,
        member: TubularMember,
        current_velocity: float,
        n_modes: int = 3,
        strouhal_number: float = 0.2
    ) -> List[VIVScreeningResult]:
        """
        Screen multiple vibration modes for VIV.

        Args:
            member: Tubular member
            current_velocity: Current velocity (m/s)
            n_modes: Number of modes to check
            strouhal_number: Strouhal number

        Returns:
            List of screening results for each mode
        """
        results = []

        for mode in range(1, n_modes + 1):
            result = self.screen_member(
                member,
                current_velocity,
                mode=mode,
                strouhal_number=strouhal_number
            )
            results.append(result)

        return results

    def screen_with_current_profile(
        self,
        member: TubularMember,
        current_profile: CurrentProfile,
        mode: int = 1,
        use_max_current: bool = True,
        vr_min: float = _CROSS_FLOW_VR_MIN,
        vr_max: float = _CROSS_FLOW_VR_MAX
    ) -> VIVScreeningResult:
        """
        Screen member with current profile.

        With ``use_max_current=True``, the speed at the lock-in band midpoint
        is clipped to each monotone piece. The candidate closest to the
        midpoint governs. Custom knots split the interpolated profile, and
        a power law's surface point is screened separately from its submerged
        portion. The default band uses the empirical cross-flow range.

        Args:
            member: Tubular member
            current_profile: Current velocity profile
            mode: Mode number
            use_max_current: Screen the governing speed over the profile
                range (True) or the RMS speed (False)
            vr_min: Minimum lock-in reduced velocity
            vr_max: Maximum lock-in reduced velocity

        Returns:
            VIVScreeningResult at the screened speed. In ``details``,
            ``profile_velocity_range`` gives the outer speed bounds (m/s).
            They can include an unattained limit and enclose gaps at a
            discontinuity. ``lock_in_depth_intervals`` gives the depth
            intervals (m) where reduced velocity lies in [vr_min, vr_max].
        """
        pieces = _profile_pieces(current_profile, member.length)
        v_lo = float(min(min(p[2], p[3]) for p in pieces))
        v_hi = float(max(max(p[2], p[3]) for p in pieces))
        f_n = self.freq_calc.calculate_natural_frequency(
            member, mode=mode, include_added_mass=True
        ).frequency
        scale = f_n * member.outer_diameter

        if use_max_current:
            # Closest attainable speed to the band centre, piece by piece.
            v_centre = 0.5 * (vr_min + vr_max) * scale
            candidates = [
                float(np.clip(v_centre, min(p[2], p[3]), max(p[2], p[3])))
                for p in pieces
            ]
            V_screen = min(candidates, key=lambda v: abs(v - v_centre))
        else:
            # Use RMS
            depths = np.linspace(0, member.length, 20)
            velocities = [current_profile.velocity_at_depth(d) for d in depths]
            V_screen = np.sqrt(np.mean(np.array(velocities)**2))

        result = self.screen_member(
            member, V_screen, mode=mode, vr_min=vr_min, vr_max=vr_max
        )
        result.details['profile_velocity_range'] = (v_lo, v_hi)
        result.details['lock_in_depth_intervals'] = _band_depth_intervals(
            pieces, vr_min * scale, vr_max * scale
        )
        return result

    def critical_current_velocity(
        self,
        member: TubularMember,
        mode: int = 1,
        vr_target: float = 5.0
    ) -> float:
        """
        Calculate critical current velocity for given reduced velocity.

        V_crit = V_r * f_n * D

        Args:
            member: Tubular member
            mode: Mode number
            vr_target: Target reduced velocity (e.g., 5.0 for lock-in)

        Returns:
            Critical current velocity (m/s)
        """
        # Natural frequency
        freq_result = self.freq_calc.calculate_natural_frequency(
            member,
            mode=mode,
            include_added_mass=True
        )
        f_n = freq_result.frequency
        D = member.outer_diameter

        V_crit = vr_target * f_n * D
        return V_crit
