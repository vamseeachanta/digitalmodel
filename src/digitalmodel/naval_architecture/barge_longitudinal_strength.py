"""Midship longitudinal strength for ordinary-strength steel ocean barges.

ABS, Rules for Building and Classing Steel Barges, January 2024, 3-2-1,
pp. 24-26. Screen the deck and bottom section moduli and minimum inertia.
The caller selects effective net longitudinal material and supplies the
full loading envelope. Special arrangements (e.g. continuous hatch coamings),
higher-strength steel reductions, still-water shear stress and buckling need
separate assessment. 3-2-1/7, "Still-water Bending Moment and Shear Force
Calculations" (p. 26), sets both the loading conditions to submit and the
shear stress limits; only its conditions are used here. Breadth/depth above
about four can be specially considered under 3-2-1/1 (p. 24). These checks
alone do not establish class compliance.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from math import isfinite

from .hull_girder_screening import (
    G_M_S2,
    LoadStrip,
    SectionElement,
    StillWaterResult,
    section_properties,
    still_water_from_strips,
)
from .hull_girder_strength import wave_coefficient


@dataclass(frozen=True)
class BargeDimensions:
    """ABS 3-1-1/3, /5, /7 and /31, in metres with dimensionless Cb.

    Rule length is 96% of waterline length at 85% of least molded depth.
    Use molded breadth, midship depth to deck at side and molded displacement
    volume divided by rule length, breadth and rule draft for Cb.
    """

    rule_length_m: float
    breadth_m: float
    depth_m: float
    block_coefficient: float

    def __post_init__(self) -> None:
        if not 30 <= self.rule_length_m <= 500:
            raise ValueError("ABS rule length must be in [30, 500] m")
        for value in (self.breadth_m, self.depth_m, self.block_coefficient):
            if not isfinite(value) or value <= 0:
                raise ValueError("breadth, depth and Cb must be finite and positive")


@dataclass(frozen=True)
class BargeRequirements:
    """ABS metric rule terms, with section modulus and inertia converted to SI."""

    c1: float
    basic_sm_m3: float
    ms_kn_m: float
    k: float
    required_sm_m3: float
    required_inertia_m4: float


def abs_barge_requirements(barge: BargeDimensions, ms_kn_m: float) -> BargeRequirements:
    """Apply ABS 3-2-1/3.1 and /5 to the largest absolute still-water moment.

    In rule units C2 = 0.01, SMb is in cm² m and fp = 17.5 kN/cm².
    The floor K = 1 applies even when the still-water moment is zero.
    """
    if not isfinite(ms_kn_m) or ms_kn_m < 0:
        raise ValueError("ms_kn_m must be a finite nonnegative magnitude")
    length = float(barge.rule_length_m)
    if length < 45:
        c1 = 4.11
    elif length < 95:
        ratio = length / 100
        c1 = 16.33 * ratio**2 - 15.47 * ratio + 7.77
    else:
        # For L >= 95 m the ABS metric branches coincide with IACS UR S11.
        c1 = wave_coefficient(length)
    basic_cm2_m = (
        c1 * 0.01 * length**2 * barge.breadth_m * (barge.block_coefficient + 0.7)
    )
    k = max(1.0, 0.629 + ms_kn_m / (17.5 * basic_cm2_m))
    required_m3 = k * basic_cm2_m / 10_000
    return BargeRequirements(
        c1=c1,
        basic_sm_m3=basic_cm2_m / 10_000,
        ms_kn_m=ms_kn_m,
        k=k,
        required_sm_m3=required_m3,
        required_inertia_m4=0.03 * required_m3 * length,
    )


@dataclass(frozen=True)
class MidshipSection:
    """Effective section referred to the molded baseline, ABS 3-2-1/3.3."""

    area_m2: float
    neutral_axis_m: float
    inertia_m4: float
    sm_deck_m3: float
    sm_keel_m3: float


@dataclass(frozen=True)
class BargeStrengthCheck:
    """Demand/capacity ratios for the supplied conditions. Above one fails.

    ``special_consideration`` flags breadth/depth above four, ABS 3-2-1/1.
    A utilisation below one does not resolve this requirement.
    """

    section: MidshipSection
    conditions: dict[str, StillWaterResult]
    governing_condition: str
    rule: BargeRequirements
    special_consideration: bool

    @property
    def deck_utilisation(self) -> float:
        return self.rule.required_sm_m3 / self.section.sm_deck_m3

    @property
    def bottom_utilisation(self) -> float:
        return self.rule.required_sm_m3 / self.section.sm_keel_m3

    @property
    def inertia_utilisation(self) -> float:
        return self.rule.required_inertia_m4 / self.section.inertia_m4

    @property
    def utilisation(self) -> float:
        """Largest utilisation across both section moduli and the inertia check."""
        return max(
            self.deck_utilisation, self.bottom_utilisation, self.inertia_utilisation
        )


def check_barge_strength(
    barge: BargeDimensions,
    elements: Sequence[SectionElement],
    conditions: Mapping[str, Sequence[LoadStrip]],
) -> BargeStrengthCheck:
    """Check a full-width midship table against named still-water conditions.

    Per ABS 3-2-1/3.3 supply effective continuous plates (horizontal or
    vertical) and stiffeners (net area, centroid above baseline, own inertia).
    Use the actual hull span for load strips, distinct from ABS rule length.
    Include full load, ballast and adverse conditions per 3-2-1/7. Inspect
    peak locations outside the middle 0.4L for possible scantling extensions.
    """
    if not conditions:
        raise ValueError("at least one loading condition is required")
    for row in elements:
        if not (
            0 <= row.z_m <= barge.depth_m
            and isfinite(row.area_m2)
            and row.area_m2 > 0
            and isfinite(row.i_self_m4)
            and row.i_self_m4 >= 0
        ):
            raise ValueError(f"invalid section element {row.name!r}")
    section = MidshipSection(**section_properties(list(elements), barge.depth_m))
    if not isfinite(section.inertia_m4) or section.inertia_m4 <= 0:
        raise ValueError("section must have finite positive inertia")

    results = {}
    for name, rows in conditions.items():
        try:
            sw = still_water_from_strips(rows)
        except ValueError as exc:
            raise ValueError(f"{name}: {exc}") from exc
        if sw.x_m[-1] < barge.rule_length_m:
            raise ValueError(f"{name}: load span is shorter than the ABS rule length")
        results[name] = sw

    def peak(name: str) -> float:
        sw = results[name]
        return max(sw.max_hogging_t_m, -sw.max_sagging_t_m)

    # The rule takes the largest peak; conditions tied with it to within
    # rounding (relative 1e-12) name the first of them as governing.
    largest = max(peak(name) for name in results)
    governing = next(n for n in results if peak(n) >= largest - 1e-12 * abs(largest))
    rule = abs_barge_requirements(barge, largest * G_M_S2)
    return BargeStrengthCheck(
        section,
        results,
        governing,
        rule,
        special_consideration=barge.breadth_m / barge.depth_m > 4,
    )
