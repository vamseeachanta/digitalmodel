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

# Default band: cross-flow, DNV-RP-C205 (October 2010) Sec. 9.1.7 low mass ratio, 3 to 16
# (#5287). Pass ``LOCK_IN_RANGES['cross_flow_high_mass_ratio']`` for a wind exposed member.
_CF_VR_MIN, _CF_VR_MAX = LOCK_IN_RANGES['cross_flow']


def _lock_in_pair(left, right):
    # NumPy 1.x cannot promote an arbitrary Python int alongside a longdouble.
    if isinstance(left, np.longdouble) and isinstance(right, int):
        return left, np.longdouble(right)
    if isinstance(right, np.longdouble) and isinstance(left, int):
        return np.longdouble(left), right
    return left, right


def _band_direction(vr_min: float, vr_max: float) -> str:
    """Direction whose ``LOCK_IN_RANGES`` band equals [vr_min, vr_max]."""
    for key in ("cross_flow", "cross_flow_high_mass_ratio", "in_line"):
        if (vr_min, vr_max) == LOCK_IN_RANGES[key]:
            return "cross-flow" if key.startswith("cross_flow") else "in-line"
    return "unspecified (caller band)"


class VIVScreening:
    """
    VIV susceptibility screening against one reduced-velocity band.

    The verdict compares V_r against one lock-in band, default [3, 16],
    which is the cross-flow band of ``LOCK_IN_RANGES``: DNV-RP-C205 (October
    2010) Sec. 9.1.7, low mass ratio (risers, pipelines). A wind exposed
    member is screened by passing the ``cross_flow_high_mass_ratio`` band,
    [4, 8]. The in-line band is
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
        vr_min: float = _CF_VR_MIN,
        vr_max: float = _CF_VR_MAX
    ) -> Tuple[bool, float, str]:
        """
        Check if reduced velocity is in lock-in range.

        Args:
            reduced_velocity: Reduced velocity V_r
            vr_min: Minimum lock-in reduced velocity (default 3.0)
            vr_max: Maximum lock-in reduced velocity (default 16.0)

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
        vr_min: float = _CF_VR_MIN,
        vr_max: float = _CF_VR_MAX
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
        vr_min: float = _CF_VR_MIN,
        vr_max: float = _CF_VR_MAX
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
        if status != "lock-in":
            # Only one band was checked (#4274 item 8); a clear verdict does
            # not cover the other direction.
            direction = _band_direction(vr_min, vr_max)
            other = {"cross-flow": "in-line", "in-line": "cross-flow"}.get(direction)
            if other is None:
                recommendation += f" (caller band [{vr_min}, {vr_max}] only)"
            else:
                recommendation += f" ({direction} band only; {other} lock-in not screened)"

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
        use_max_current: bool = True,
        vr_min: float = _CF_VR_MIN,
        vr_max: float = _CF_VR_MAX,
    ) -> VIVScreeningResult:
        """
        Screen a member over the whole depth range of a current profile.

        The member spans depths 0 to ``member.length``. With
        ``use_max_current=True`` (default) every attained current speed is
        screened against the band [vr_min, vr_max] (#4274 item 7):

        * if any depth reaches the band, the result is lock-in at a speed
          inside the band and ``details['current_profile_screen']`` lists the
          depth intervals that lie in it;
        * otherwise the attained speed nearest to the band governs.

        The profile is evaluated exactly between its breakpoints (member ends,
        custom knots, and the power-law surface point, which is screened
        separately from the positive-depth power law).

        ``use_max_current=False`` screens one RMS speed over 20 equally spaced
        depths; that speed is a representative value and does not establish
        that no depth reaches the band.

        Raises:
            ValueError: The profile is invalid over the member (non-finite or
                negative speeds, unordered custom depths, negative power-law
                exponent) or the member fails the tension stability check.
        """
        if not use_max_current:
            depths = np.linspace(0, member.length, 20)
            velocities = np.array([current_profile.velocity_at_depth(d) for d in depths])
            _require_valid_speeds(velocities)
            return self.screen_member(
                member, float(np.sqrt(np.mean(velocities**2))), mode=mode,
                vr_min=vr_min, vr_max=vr_max,
            )

        validate_lock_in_inputs(vr_min, vr_min, vr_max)
        require_positive("Length", member.length)
        freq_result = self.freq_calc.calculate_natural_frequency(
            member, mode=mode, include_added_mass=True,
        )
        if not self.freq_calc.check_stability(member):
            raise ValueError("Member fails tension stability; VIV screening requires stable tension")
        scale = freq_result.frequency * member.outer_diameter
        require_positive("Velocity scale f_n*D", scale)
        u_low, u_high = vr_min * scale, vr_max * scale

        segments = _profile_segments(current_profile, float(member.length))
        intervals = []
        best = None  # (distance to band, speed, depth)
        lock_in = None  # (speed, depth)
        for seg in segments:
            lo, hi = seg.value_range()
            # Speeds attained on this segment that lie inside the band.
            a, b = max(lo, u_low), min(hi, u_high)
            if a < b or (a == b and seg.attains(a)):
                interval = seg.depths_within(u_low, u_high)
                intervals.append(interval)
                if lock_in is None:
                    speed = 0.5 * (a + b)
                    lock_in = (speed, seg.depth_of(speed))
            # Attained speed nearest to the band.
            for speed in seg.closed_values():
                distance = max(u_low - speed, speed - u_high, 0.0)
                if best is None or distance < best[0]:
                    best = (distance, speed, seg.depth_of(speed))

        speed, depth = lock_in if lock_in is not None else best[1:]
        result = self.screen_member(member, speed, mode=mode, vr_min=vr_min, vr_max=vr_max)
        values = [v for seg in segments for v in seg.value_range()]
        result.details['current_profile_screen'] = {
            'governing_velocity': speed,
            'governing_depth': depth,
            'velocity_range': (min(values), max(values)),
            'reduced_velocity_range': (min(values) / scale, max(values) / scale),
            'lock_in_depth_intervals': _merge_intervals(intervals),
        }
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


def _require_valid_speeds(values) -> None:
    values = np.asarray(values, dtype=float)
    if not np.all(np.isfinite(values)) or np.any(values < 0):
        raise ValueError("Current profile velocities must be finite and nonnegative")


class _Segment:
    """Monotone piece of a current profile on depths [z0, z1].

    ``open_start`` marks a piece whose start value is a limit (the positive-
    depth power law at z -> 0+), which is not attained on the piece.
    """

    def __init__(self, z0, z1, func, open_start=False, start_value=None):
        self.z0, self.z1, self.func, self.open_start = z0, z1, func, open_start
        self.v0 = func(z0) if start_value is None else start_value
        self.v1 = func(z1)
        _require_valid_speeds([self.v0, self.v1])

    def value_range(self):
        return (min(self.v0, self.v1), max(self.v0, self.v1))

    def attains(self, value) -> bool:
        if self.open_start and value == self.v0 and self.v0 != self.v1:
            return False
        lo, hi = self.value_range()
        return lo <= value <= hi

    def closed_values(self):
        return [self.v1] if self.open_start else [self.v0, self.v1]

    def depth_of(self, value) -> float:
        """Depth on the piece where the profile equals ``value`` (bisection)."""
        if self.v0 == self.v1:
            return self.z0
        if value == self.v1:
            return self.z1
        if value == self.v0 and not self.open_start:
            return self.z0
        rising = self.v1 > self.v0
        a, b = self.z0, self.z1
        for _ in range(200):
            mid = 0.5 * (a + b)
            if mid in (a, b):
                break
            if (self.func(mid) < value) == rising:
                a = mid
            else:
                b = mid
        return 0.5 * (a + b)

    def depths_within(self, u_low, u_high):
        """Depth interval on the piece whose speeds lie in [u_low, u_high]."""
        if self.v0 == self.v1:
            return (self.z0, self.z1)
        lo, hi = self.value_range()
        ends = [self.depth_of(min(max(u, lo), hi)) for u in (u_low, u_high)]
        return (min(ends), max(ends))


def _profile_segments(profile: CurrentProfile, length: float) -> List[_Segment]:
    """Split the profile on [0, length] into monotone pieces."""
    from .models import CurrentProfileType

    kind = profile.profile_type
    if kind == CurrentProfileType.UNIFORM:
        return [_Segment(0.0, length, lambda z: float(profile.surface_velocity))]
    if kind == CurrentProfileType.LINEAR:
        return [_Segment(0.0, length, lambda z: float(profile.velocity_at_depth(z)))]
    if kind == CurrentProfileType.POWER_LAW:
        n = profile.power_exponent
        if not np.isfinite(n) or n < 0:
            raise ValueError("Power-law exponent must be finite and nonnegative")
        surface = float(profile.surface_velocity)
        z_ref = profile.power_law_reference_depth()
        func = lambda z: surface * (z / z_ref) ** n  # noqa: E731
        # Below the surface the power law starts from its limit at z -> 0+:
        # 0 for a positive exponent (not attained), V_surface for n = 0.
        positive = _Segment(
            0.0, length, func, open_start=n > 0, start_value=0.0 if n > 0 else surface,
        )
        return [_Segment(0.0, 0.0, lambda z: surface), positive]
    if kind == CurrentProfileType.CUSTOM:
        if profile.depths is None or profile.velocities is None:
            raise ValueError("Custom profile requires depths and velocities")
        depths = np.asarray(profile.depths, dtype=float)
        speeds = np.asarray(profile.velocities, dtype=float)
        if depths.ndim != 1 or depths.shape != speeds.shape or depths.size == 0:
            raise ValueError("Custom profile depths and velocities must be equal-length 1-D lists")
        if not np.all(np.isfinite(depths)) or np.any(np.diff(depths) <= 0):
            raise ValueError("Custom profile depths must be finite and strictly increasing")
        _require_valid_speeds(speeds)
        knots = [0.0] + [float(z) for z in depths if 0.0 < z < length] + [length]
        func = lambda z: float(np.interp(z, depths, speeds))  # noqa: E731
        return [_Segment(a, b, func) for a, b in zip(knots[:-1], knots[1:])]
    raise ValueError(f"Unknown profile type: {kind}")


def _merge_intervals(intervals):
    merged = []
    for start, end in sorted(intervals):
        if merged and start <= merged[-1][1]:
            merged[-1] = (merged[-1][0], max(merged[-1][1], end))
        else:
            merged.append((start, end))
    return merged
