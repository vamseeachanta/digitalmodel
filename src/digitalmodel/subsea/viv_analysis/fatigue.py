#!/usr/bin/env python3
"""
ABOUTME: VIV-induced fatigue damage calculator using stress ranges from VIV
amplitudes and S-N curve methodology per DNV standards.
"""

from dataclasses import asdict
import logging
import math
from numbers import Integral
from typing import Optional

from .models import (
    BoundaryCondition,
    TubularMember,
    VIVFatigueResult,
    canonical_boundary_condition,
)

from digitalmodel.citations import validate_citation
from digitalmodel.fatigue.c203_sn_tables import T_REF_WELDED_MM
from .frequency_calculator import beam_modal_length, validate_section
from .sn_parameters import SN_CITATION, SN_CURVES
from .validation import require_nonnegative, require_positive

logger = logging.getLogger(__name__)


class VIVFatigueCalculator:
    """
    Calculate VIV-induced fatigue damage.

    Uses S-N curve methodology similar to fatigue_analysis module,
    but specific to VIV-induced cyclic stresses.
    """

    # In-air curves only: DNV-RP-C203 October 2011, Table 2-1.
    SN_CURVES = SN_CURVES

    def __init__(self):
        self.citations = (SN_CITATION,)
        self._citation_validated = False

    def calculate_allowable_cycles(self, stress_range: float, sn_curve: str = "DNV-D") -> float:
        """Endurance in cycles, with stress range in MPa (C203 Eq. 2.4.1).

        Use the tabulated second branch below the 10^7-cycle knee. The rounded
        intercepts produce a small discontinuity at the knee (under 0.2%).
        No constant-amplitude endurance cutoff is applied to VIV damage.
        """
        if sn_curve not in self.SN_CURVES:
            raise ValueError(f"Unknown S-N curve: {sn_curve}")
        if not self._citation_validated:
            validate_citation(SN_CITATION)
            self._citation_validated = True
        if not math.isfinite(stress_range) or stress_range < 0:
            raise ValueError("stress_range must be finite and nonnegative")
        if stress_range == 0:
            return math.inf
        curve = self.SN_CURVES[sn_curve]
        log_n = curve.log_a1 - curve.m1 * math.log10(stress_range)
        if log_n > math.log10(curve.knee):
            log_n = curve.log_a2 - curve.m2 * math.log10(stress_range)
        return 10 ** log_n

    def _corrected_stress(self, stress_range, sn_curve, apply, thickness):
        """C203 (2011) Eq. (2.4.3), Table 2-1: S_eff=S*(t/t_ref)^k."""
        if sn_curve not in self.SN_CURVES:
            raise ValueError(f"Unknown S-N curve: {sn_curve}")
        if not apply:
            return stress_range
        if thickness is None or not math.isfinite(thickness) or thickness <= 0:
            raise ValueError("thickness must be finite and positive when correction is requested")
        factor = max(1.0, thickness / T_REF_WELDED_MM) ** self.SN_CURVES[sn_curve].k
        return stress_range * factor

    def calculate_stress_range(
        self,
        *positional,
        viv_amplitude: Optional[float] = None,
        member: Optional[TubularMember] = None,
        location: str = "crown",
        viv_amplitude_ratio: Optional[float] = None,
        mode: int = 1,
    ) -> float:
        """Return the full bending stress range in MPa.

        All arguments are keyword-only. Supply exactly one peak displacement:
        `viv_amplitude` in metres, or `viv_amplitude_ratio` as A/D using the
        member outer diameter. Positional calls are rejected because earlier
        releases read a positional value as A/D for small magnitudes. For pinned
        ends a sine mode of order `mode` has peak curvature A * (mode * pi / L)**2,
        where L is the modal length used for beam vibration. A tension-controlled
        member uses the same sine modes on its physical length (taut-string model).
        Bending is planar through the crown (extreme fibre). The orthogonal
        springline lies on the neutral axis. The range is evaluated at a
        curvature antinode over a fully reversed cycle.
        """
        if positional:
            raise TypeError(
                "calculate_stress_range takes keyword arguments only: "
                "viv_amplitude= (m) or viv_amplitude_ratio= (A/D), member=, location="
            )
        if member is None:
            raise TypeError("member is required")
        validate_section(member)
        boundary = canonical_boundary_condition(member.boundary_condition)
        if boundary not in (BoundaryCondition.PINNED_PINNED, BoundaryCondition.TENSION_CONTROLLED):
            raise ValueError(
                "The sine-mode stress calculation requires a pinned-pinned or tension-controlled member"
            )
        if isinstance(mode, bool) or not isinstance(mode, Integral) or mode < 1:
            raise ValueError("mode must be a positive integer")
        if (viv_amplitude is None) == (viv_amplitude_ratio is None):
            raise ValueError("Supply exactly one of viv_amplitude (m) or viv_amplitude_ratio (A/D)")
        if viv_amplitude_ratio is not None:
            require_nonnegative("viv_amplitude_ratio", viv_amplitude_ratio)
            displacement = viv_amplitude_ratio * member.outer_diameter
        else:
            require_nonnegative("viv_amplitude", viv_amplitude)
            displacement = viv_amplitude

        if location == "crown":
            fibre_distance = member.outer_diameter / 2
        elif location == "springline":
            fibre_distance = 0.0
        else:
            raise ValueError("location must be 'crown' or 'springline'")

        # The taut-string frequency model uses sine modes on the physical length.
        span = member.length if boundary == BoundaryCondition.TENSION_CONTROLLED else beam_modal_length(member)
        require_positive("Length", span)
        curvature = displacement * (mode * math.pi / span)**2
        return 2 * member.material.youngs_modulus_pa * fibre_distance * curvature / 1e6

    def calculate_damage(
        self,
        stress_range: float,
        frequency: float,
        duration: float,
        sn_curve: str = "DNV-D",
        thickness_correction: bool = False,
        thickness: Optional[float] = None
    ) -> float:
        """
        Calculate fatigue damage from VIV.

        Uses Palmgren-Miner rule: D = n / N

        Args:
            stress_range: Stress range (MPa)
            frequency: VIV frequency (Hz); zero produces no damage
            duration: Duration of VIV exposure (seconds)
            sn_curve: S-N curve name
            thickness_correction: Apply thickness effect correction
            thickness: Thickness (mm) for correction

        Returns:
            Fatigue damage (Miner's sum)
        """
        stress_range = self._corrected_stress(
            stress_range, sn_curve, thickness_correction, thickness,
        )
        if not math.isfinite(frequency) or frequency < 0:
            raise ValueError("frequency must be finite and nonnegative")
        if not math.isfinite(duration) or duration < 0:
            raise ValueError("duration must be finite and nonnegative")
        allowable_cycles = self.calculate_allowable_cycles(stress_range, sn_curve)
        # C203 (2011) Eq. (2.2.1): Palmgren-Miner D = n/N.
        return float(frequency) * float(duration) / allowable_cycles

    def calculate_fatigue_life(
        self,
        stress_range: float,
        frequency: float,
        sn_curve: str = "DNV-D",
        target_damage: float = 1.0,
        thickness_correction: bool = False,
        thickness: Optional[float] = None
    ) -> float:
        """
        Calculate fatigue life until target damage is reached.

        Args:
            stress_range: Stress range (MPa)
            frequency: VIV frequency (Hz); zero gives infinite fatigue life
            sn_curve: S-N curve name
            target_damage: Target damage (default 1.0 for failure)

        Returns:
            Fatigue life (years)
        """
        stress_range = self._corrected_stress(
            stress_range, sn_curve, thickness_correction, thickness,
        )
        if not math.isfinite(frequency) or frequency < 0:
            raise ValueError("frequency must be finite and nonnegative")
        if not math.isfinite(target_damage) or target_damage <= 0:
            raise ValueError("target_damage must be finite and positive")
        allowable_cycles = self.calculate_allowable_cycles(stress_range, sn_curve)
        if frequency == 0:
            return math.inf
        # C203 (2011) Eq. (2.2.1), rearranged: t = D*N/f.
        return target_damage * allowable_cycles / frequency / (365.25 * 24 * 3600)

    def analyze_viv_fatigue(
        self,
        member: TubularMember,
        viv_amplitude_ratio: float,
        viv_frequency: float,
        duration_hours: float,
        sn_curve: str = "DNV-D",
        *,
        mode: int = 1,
    ) -> VIVFatigueResult:
        """
        Complete VIV fatigue analysis.

        Args:
            member: Tubular member
            viv_amplitude_ratio: VIV amplitude as ratio of diameter (A/D)
            viv_frequency: VIV frequency (Hz)
            duration_hours: Duration of VIV exposure (hours)
            sn_curve: S-N curve to use
            mode: Responding pinned sine mode (positive integer, default 1)

        Returns:
            VIVFatigueResult with damage and life
        """
        # Calculate stress range
        stress_range = self.calculate_stress_range(
            member=member,
            viv_amplitude_ratio=viv_amplitude_ratio,
            location="crown",
            mode=mode,
        )

        # Duration in seconds
        duration_seconds = duration_hours * 3600

        # Calculate damage
        damage = self.calculate_damage(
            stress_range,
            viv_frequency,
            duration_seconds,
            sn_curve=sn_curve,
            thickness_correction=True,
            thickness=member.wall_thickness * 1000  # m to mm
        )

        # Number of cycles
        num_cycles = viv_frequency * duration_seconds

        # Fatigue life
        life_years = self.calculate_fatigue_life(
            stress_range,
            viv_frequency,
            sn_curve=sn_curve,
            thickness_correction=True,
            thickness=member.wall_thickness * 1000,
        )

        return VIVFatigueResult(
            stress_range=stress_range,
            frequency=viv_frequency,
            duration=duration_seconds,
            num_cycles=num_cycles,
            fatigue_damage=damage,
            fatigue_life_years=life_years,
            sn_curve=sn_curve,
            citations=[asdict(citation) for citation in self.citations],
        )

    def cumulative_damage(
        self,
        stress_ranges: list,
        frequencies: list,
        durations: list,
        sn_curve: str = "DNV-D"
    ) -> float:
        """
        Sum Miner damage from matched stress, frequency and duration lists.

        Args:
            stress_ranges: List of stress ranges (MPa)
            frequencies: List of VIV frequencies (Hz)
            durations: List of durations (seconds)
            sn_curve: S-N curve

        Returns:
            Total cumulative damage
        """
        if not (len(stress_ranges) == len(frequencies) == len(durations)):
            raise ValueError("stress_ranges, frequencies and durations must have equal lengths")
        total_damage = 0.0

        for S_range, freq, duration in zip(stress_ranges, frequencies, durations):
            damage = self.calculate_damage(
                S_range,
                freq,
                duration,
                sn_curve=sn_curve
            )
            total_damage += damage

        return total_damage
