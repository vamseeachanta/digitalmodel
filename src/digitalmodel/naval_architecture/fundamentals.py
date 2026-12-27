# ABOUTME: Engineering fundamentals — unit conversions, density, buoyancy basics
# ABOUTME: Validated against USNA EN400 Chapter 1 worked examples
"""
Naval architecture engineering fundamentals.

Covers unit conversions, water properties, and basic buoyancy calculations
from USNA EN400 Chapter 1.
"""
from __future__ import annotations

import math
import warnings
from numbers import Real
from pathlib import Path
from typing import Optional

from digitalmodel.citations.registry import get_en400_reference
from digitalmodel.citations.schema import CitationResolutionError
from digitalmodel.naval_architecture._checks import non_negative, water_kind

# One-shot guard so standalone mode warns once, not per call (mirrors the
# DNV-OS-E301 mooring pilot's degradation behavior).
_EN400_STANDALONE_WARNED = False

G = 32.17  # ft/s², gravitational acceleration
GAMMA_SW = 64.0  # lb/ft³, specific weight of salt water
GAMMA_FW = 62.4  # lb/ft³, specific weight of fresh water
LT_TO_LB = 2240.0  # 1 long ton = 2240 lb

# Fresh water density table (slug/ft³) by temperature (°F)
_FW_DENSITY_TABLE = {
    50: 1.9400,
    55: 1.9393,
    59: 1.9384,
    60: 1.9383,
    61: 1.9381,
    62: 1.9379,
    63: 1.9377,
    64: 1.9375,
    65: 1.9373,
    70: 1.9362,
    75: 1.9349,
    80: 1.9333,
}


def mass_to_weight(mass_slug: float) -> float:
    """Convert mass in slugs to weight in pounds.

    W = m * g
    """
    non_negative(mass_slug=mass_slug)
    return mass_slug * G


def mass_to_weight_cited(
    mass_slug: float, *, repo_root: Optional[Path] = None
) -> dict:
    """`mass_to_weight` with an EN400 provenance sidecar.

    Mirrors the DNV-OS-E301 mooring pilot's opt-in-by-name design: the legacy
    `mass_to_weight` stays unchanged; callers opt into citation emission by name.
    Returns ``{"value", "units", "citations"}``.

    Fail-closed: a configured-but-missing/stale wiki page raises
    CitationResolutionError. Standalone mode (resolver unconfigured) degrades
    gracefully with a one-shot RuntimeWarning and an empty ``citations`` list.
    """
    global _EN400_STANDALONE_WARNED
    weight = mass_to_weight(mass_slug)
    citations: list = []
    try:
        cited = get_en400_reference(
            "Chapter 1 — Fundamentals (W = m·g, g = 32.17 ft/s²)",
            note="mass-to-weight unit conversion",
            repo_root=repo_root,
        )
        citations = [cited.citation]
    except CitationResolutionError as exc:
        if exc.reason.startswith("resolver_unconfigured"):
            if not _EN400_STANDALONE_WARNED:
                warnings.warn(
                    "digitalmodel standalone mode: EN400 citation unavailable; "
                    "proceeding without a provenance sidecar.",
                    RuntimeWarning,
                    stacklevel=2,
                )
                _EN400_STANDALONE_WARNED = True
            citations = []
        else:
            raise
    return {"value": weight, "units": "lb", "citations": citations}


def displaced_volume_to_weight_lt(
    volume_ft3: float, water: str = "saltwater"
) -> float:
    """Convert displaced volume to weight in long tons.

    W(LT) = gamma * V / 2240
    """
    non_negative(volume_ft3=volume_ft3)
    gamma = GAMMA_SW if water_kind(water) == "saltwater" else GAMMA_FW
    return gamma * volume_ft3 / LT_TO_LB


def interpolate_water_density(
    temp_f: float, water: str = "freshwater"
) -> float:
    """Interpolate water density (slug/ft³) at a given temperature.

    Linear interpolation between table values.
    """
    if water != "freshwater":
        raise NotImplementedError("Only freshwater density table available")

    temps = sorted(_FW_DENSITY_TABLE.keys())
    if (isinstance(temp_f, bool) or not isinstance(temp_f, Real)
            or not temps[0] <= temp_f <= temps[-1]):
        raise ValueError(f"temp_f must be in [{temps[0]}, {temps[-1]}] °F")

    for i in range(len(temps) - 1):
        if temps[i] <= temp_f <= temps[i + 1]:
            t0, t1 = temps[i], temps[i + 1]
            rho0 = _FW_DENSITY_TABLE[t0]
            rho1 = _FW_DENSITY_TABLE[t1]
            return rho0 + (temp_f - t0) / (t1 - t0) * (rho1 - rho0)

    raise ValueError(f"Temperature {temp_f}°F out of table range")


def _validate_strain_length(value: float, name: str) -> None:
    """Validate one length for the engineering-strain helper only."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise TypeError(f"{name} must be a real scalar, not a boolean")
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite")


def engineering_strain(original_length_ft: float, elongation_ft: float) -> float:
    """Return signed dimensionless engineering strain, elongation / original length.

    Both lengths are finite real scalars in feet. Negative elongation denotes
    compression; zero denotes no change. Validation applies only to this helper;
    the older helpers retain their permissive behavior.

    Source: USNA EN400, Principles of Ship Performance, Summer 2020,
    section 5.2.2, printed p. 5-4 (PDF p. 195), Example 5.2.
    https://www.usna.edu/NAOE/_files/documents/Courses/EN400/EN400_Course_Notes,_Summer_2020.pdf
    This length ratio is not a material acceptance criterion or an allowable.

    Args:
        original_length_ft: Strictly positive original length in feet.
        elongation_ft: Signed change in length in feet.

    Returns:
        Signed engineering strain in ft/ft (dimensionless).

    Raises:
        TypeError: Either length is a boolean or is not a real scalar.
        ValueError: Either length is nonfinite or original length is nonpositive.
    """
    _validate_strain_length(original_length_ft, "original_length_ft")
    _validate_strain_length(elongation_ft, "elongation_ft")
    if original_length_ft <= 0:
        raise ValueError("original_length_ft must be strictly positive")
    return float(elongation_ft / original_length_ft)


def _validate_stress_input(value: float, name: str) -> None:
    """Validate one scalar for the circular normal-stress helper only."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise TypeError(f"{name} must be a real scalar, not a boolean")
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite")


def circular_normal_stress(axial_force_lb: float, diameter_in: float) -> float:
    """Return signed normal stress, F / (pi * d**2 / 4), for a solid round section.

    The area is the original, undeformed cross-section. Stress takes the sign of
    the force: positive in tension, negative in compression. Validation applies
    only to this helper; the older helpers retain their permissive behavior.

    Source: USNA EN400, Principles of Ship Performance, Summer 2020,
    section 5.2.1, printed p. 5-3 (PDF p. 194), Example 5.1. The area printed in
    that example (0.785 in^2) is rounded and is not used here.
    https://www.usna.edu/NAOE/_files/documents/Courses/EN400/EN400_Course_Notes,_Summer_2020.pdf
    This stress is not a material acceptance criterion or an allowable.

    Args:
        axial_force_lb: Axial force in pounds.
        diameter_in: Strictly positive original diameter in inches.

    Returns:
        Normal stress in psi.

    Raises:
        TypeError: Either input is a boolean or is not a real scalar.
        ValueError: Either input is nonfinite, the diameter is nonpositive, or
            the stress exceeds the floating-point range.
    """
    _validate_stress_input(axial_force_lb, "axial_force_lb")
    _validate_stress_input(diameter_in, "diameter_in")
    if diameter_in <= 0:
        raise ValueError("diameter_in must be strictly positive")
    # Dividing twice keeps a very small diameter from underflowing when squared.
    try:
        stress = float(axial_force_lb / diameter_in / diameter_in) / (math.pi / 4)
    except OverflowError as exc:
        raise ValueError("normal stress exceeds the floating-point range") from exc
    if not math.isfinite(stress):
        raise ValueError("normal stress exceeds the floating-point range")
    return stress
