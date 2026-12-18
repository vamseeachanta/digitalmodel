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


def _lock_in_pair(left, right):
    # NumPy 1.x cannot promote an arbitrary Python int alongside a longdouble.
    if isinstance(left, np.longdouble) and isinstance(right, int):
        return left, np.longdouble(right)
    if isinstance(right, np.longdouble) and isinstance(left, int):
        return np.longdouble(left), right
    return left, right


def _band_direction(vr_min: float, vr_max: float) -> str:
    """Direction whose ``LOCK_IN_RANGES`` band equals [vr_min, vr_max]."""
    for key in ("cross_flow", "in_line"):
        if (vr_min, vr_max) == LOCK_IN_RANGES[key]:
            return key.replace("_", "-")
    return "unspecified (caller band)"


class VIVScreening:
    """
    VIV susceptibility screening against one reduced-velocity band.

    The verdict compares V_r against one lock-in band, default [4, 8],
    which is the cross-flow band of ``LOCK_IN_RANGES``. The in-line band is
    not checked, so a "safe" status does not clear in-line lock-in.
    ``design_code`` is recorded only; it does not select the band.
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
            design_code: Recorded design code; it does not change the
                lock-in band or the direction checked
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
        vr_min: float = 4.0,
        vr_max: float = 8.0
    ) -> Tuple[bool, float, str]:
        """
        Check if reduced velocity is in lock-in range.

        Args:
            reduced_velocity: Reduced velocity V_r
            vr_min: Minimum lock-in reduced velocity (default 4.0)
            vr_max: Maximum lock-in reduced velocity (default 8.0)

        Returns:
            Tuple of (is_lock_in, margin, status)
            - is_lock_in: True if in lock-in range
            - margin: Signed distance to the nearest edge, positive inside,
              zero at either edge and negative outside.
            - status: "safe", "marginal", or "lock-in"
        """
        values = tuple(
            value[()] if isinstance(value, np.ndarray) and value.ndim == 0 else value
            for value in (reduced_velocity, vr_min, vr_max)
        )
        for name, value in zip(
            ("Reduced velocity", "Minimum reduced velocity", "Maximum reduced velocity"), values,
        ):
            if not np.isscalar(value):
                raise ValueError(f"{name} must be a scalar")
        reduced_velocity, vr_min, vr_max = values
        if any(isinstance(value, np.timedelta64) for value in values):
            raise TypeError("Lock-in inputs must be dimensionless")
        if any(isinstance(value, (int, np.integer)) for value in values):
            # Use integer arithmetic for whole values to avoid uint wraparound
            # and rounding a large integer to an adjacent floating-point edge.
            reduced_velocity, vr_min, vr_max = (
                int(value) if isinstance(value, np.integer) or (
                    isinstance(value, (float, np.floating)) and value.is_integer()
                ) else value
                for value in values
            )
        validate_lock_in_inputs(reduced_velocity, *_lock_in_pair(vr_min, vr_max))
        velocity_at_min, lower = _lock_in_pair(reduced_velocity, vr_min)
        upper, velocity_at_max = _lock_in_pair(vr_max, reduced_velocity)
        in_range = bool(lower <= velocity_at_min and velocity_at_max <= upper)
        if velocity_at_min < lower:
            margin = velocity_at_min - lower
        elif velocity_at_max > upper:
            margin = upper - velocity_at_max
        else:
            lower_margin = velocity_at_min - lower
            upper_margin = upper - velocity_at_max
            left, right = _lock_in_pair(lower_margin, upper_margin)
            margin = lower_margin if left <= right else upper_margin

        if in_range:
            status = "lock-in"
        elif reduced_velocity > 0 and margin > -1.0:
            status = "marginal"
        else:
            status = "safe"

        return in_range, margin, status

    def calculate_safety_factor(
        self,
        reduced_velocity: float,
        vr_min: float = 4.0,
        vr_max: float = 8.0
    ) -> float:
        """
        Calculate safety factor against VIV lock-in.

        Below the lock-in band, SF = V_r_min / V_r. Above the band,
        SF = V_r / V_r_max. Inside the band, SF is at or below 1.0.
        At zero reduced velocity the below-band ratio is unbounded.

        Args:
            reduced_velocity: Reduced velocity
            vr_min: Minimum lock-in V_r
            vr_max: Maximum lock-in V_r

        Returns:
            Safety factor (> 1.0 is safe)
        """
        validate_lock_in_inputs(reduced_velocity, vr_min, vr_max)
        if reduced_velocity == 0:
            return float("inf")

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
        vr_min: float = 4.0,
        vr_max: float = 8.0
    ) -> VIVScreeningResult:
        """
        Screen tubular member against one lock-in band (cross-flow by default).

        Only the band [vr_min, vr_max] is checked; ``details['direction']``
        names the ``LOCK_IN_RANGES`` direction it matches. With the default
        band, in-line lock-in is not screened.

        Args:
            member: Tubular member
            current_velocity: Current velocity (m/s)
            mode: Mode number to check
            strouhal_number: Strouhal number
            vr_min: Minimum lock-in reduced velocity
            vr_max: Maximum lock-in reduced velocity

        Returns:
            VIVScreeningResult with susceptibility assessment

        Raises:
            ValueError: A tension-controlled member fails the stability check.
        """
        # Calculate natural frequency
        freq_result = self.freq_calc.calculate_natural_frequency(
            member,
            mode=mode,
            include_added_mass=True
        )
        f_n = freq_result.frequency

        if not self.freq_calc.check_stability(member):
            raise ValueError("Member fails tension stability; VIV screening requires stable tension")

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
        if current_velocity == 0:
            recommendation = "No current-induced VIV excitation"
        elif status == "lock-in":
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
                'direction': _band_direction(vr_min, vr_max),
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
        use_max_current: bool = True
    ) -> VIVScreeningResult:
        """
        Screen member with current profile (uses maximum current).

        Args:
            member: Tubular member
            current_profile: Current velocity profile
            mode: Mode number
            use_max_current: Use maximum current from profile

        Returns:
            VIVScreeningResult using representative current
        """
        # Get current velocities along length
        depths = np.linspace(0, member.length, 20)
        velocities = [current_profile.velocity_at_depth(d) for d in depths]

        # Use maximum (most conservative)
        if use_max_current:
            V_max = max(velocities)
        else:
            # Use RMS
            V_max = np.sqrt(np.mean(np.array(velocities)**2))

        return self.screen_member(member, V_max, mode=mode)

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

        Raises:
            ValueError: A tension-controlled member fails the stability check.
        """
        # Natural frequency
        freq_result = self.freq_calc.calculate_natural_frequency(
            member,
            mode=mode,
            include_added_mass=True
        )
        f_n = freq_result.frequency

        if not self.freq_calc.check_stability(member):
            raise ValueError("Member fails tension stability; VIV screening requires stable tension")

        D = member.outer_diameter

        V_crit = vr_target * f_n * D
        return V_crit
