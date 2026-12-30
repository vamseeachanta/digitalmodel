"""Steel weight against utilisation for a box barge midship section.

Slice 3 of #9477. One plating thickness is used for the deck, bottom and
both sides; flat longitudinals of one size sit on the deck and the bottom
at the spacing asked, rounded so that the bays are never wider. Each point
of the grid is checked with ``check_barge_strength`` (ABS Rules for Building
and Classing Steel Barges, January 2024, 3-2-1/3.1 and /5), so the sweep
adds no strength formula of its own.

Limits: the loading conditions are fixed, so the steel added by a heavier
section is not added to the weight strips; side longitudinals, girders,
bulkheads, plate buckling and shear are outside this screen. The corners
of the grid have not been confirmed with a finite-element model (slice 2
of #9477): that check is not established.
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass

from .barge_longitudinal_strength import BargeDimensions, check_barge_strength
from .hull_girder_screening import LoadStrip, SectionElement


@dataclass(frozen=True)
class BoxStiffener:
    """One longitudinal: net area and centroid distance in from its plate."""

    area_m2: float
    centroid_offset_m: float = 0.0
    i_self_m4: float = 0.0


@dataclass(frozen=True)
class SweepRow:
    plate_thickness_m: float
    requested_spacing_m: float
    actual_spacing_m: float
    longitudinals_per_panel: int
    area_m2: float
    steel_t_per_m: float
    deck_utilisation: float
    bottom_utilisation: float
    inertia_utilisation: float
    utilisation: float
    passes: bool


@dataclass(frozen=True)
class SweepResult:
    rows: tuple[SweepRow, ...]
    lightest_passing: SweepRow | None
    governing_condition: str
    required_sm_m3: float
    required_inertia_m4: float
    limits: tuple[str, ...]


def _positive(name: str, value: float) -> None:
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive")


def box_barge_midship_section(
    breadth_m: float,
    depth_m: float,
    plate_thickness_m: float,
    stiffener_spacing_m: float,
    stiffener: BoxStiffener,
) -> tuple[list[SectionElement], int, float]:
    """Section elements, longitudinals per deck or bottom, and actual spacing.

    The deck plate centroid is at ``depth_m`` and the bottom plate at the
    baseline, as in the slice 1 examples; the two sides are full depth.
    """
    for name, value in (
        ("breadth_m", breadth_m),
        ("depth_m", depth_m),
        ("plate_thickness_m", plate_thickness_m),
        ("stiffener_spacing_m", stiffener_spacing_m),
        ("stiffener area_m2", stiffener.area_m2),
    ):
        _positive(name, value)
    offset = stiffener.centroid_offset_m
    if not math.isfinite(offset) or not 0 <= offset < depth_m / 2:
        raise ValueError("stiffener centroid_offset_m must be in [0, depth/2)")
    if not math.isfinite(stiffener.i_self_m4) or stiffener.i_self_m4 < 0:
        raise ValueError("stiffener i_self_m4 must be finite and nonnegative")
    bays = math.ceil(breadth_m / stiffener_spacing_m - 1e-9)
    n = max(bays - 1, 0)
    elements = [
        SectionElement.horizontal("bottom plate", breadth_m, plate_thickness_m, 0.0),
        SectionElement.horizontal("deck plate", breadth_m, plate_thickness_m, depth_m),
        SectionElement.vertical(
            "sides", depth_m, 2 * plate_thickness_m, depth_m / 2
        ),
    ]
    if n:
        for name, z in (("bottom", offset), ("deck", depth_m - offset)):
            elements.append(
                SectionElement(
                    f"{name} longitudinals",
                    z,
                    n * stiffener.area_m2,
                    n * stiffener.i_self_m4,
                )
            )
    return elements, n, breadth_m / bays


def barge_scantling_sweep(
    barge: BargeDimensions,
    conditions: Mapping[str, Sequence[LoadStrip]],
    plate_thicknesses_m: Sequence[float],
    stiffener_spacings_m: Sequence[float],
    stiffener: BoxStiffener,
    *,
    steel_density_t_m3: float,
) -> SweepResult:
    """Grid of steel weight per metre against slice 1 utilisation.

    Rows run spacing first, then thickness, both in the order given. A row
    passes when its largest utilisation is at most one. Steel density has no
    default: the caller states it.
    """
    if not plate_thicknesses_m or not stiffener_spacings_m:
        raise ValueError("give at least one plate thickness and one spacing")
    _positive("steel_density_t_m3", steel_density_t_m3)
    rows = []
    check = None
    for spacing in stiffener_spacings_m:
        for thickness in plate_thicknesses_m:
            section, n, actual = box_barge_midship_section(
                barge.breadth_m, barge.depth_m, thickness, spacing, stiffener
            )
            check = check_barge_strength(barge, section, conditions)
            area = check.section.area_m2
            rows.append(
                SweepRow(
                    plate_thickness_m=thickness,
                    requested_spacing_m=spacing,
                    actual_spacing_m=actual,
                    longitudinals_per_panel=n,
                    area_m2=area,
                    steel_t_per_m=area * steel_density_t_m3,
                    deck_utilisation=check.deck_utilisation,
                    bottom_utilisation=check.bottom_utilisation,
                    inertia_utilisation=check.inertia_utilisation,
                    utilisation=check.utilisation,
                    passes=check.utilisation <= 1,
                )
            )
    passing = [row for row in rows if row.passes]
    limits = (
        "loading fixed: added steel is not added to the weight strips",
        "side longitudinals, girders, buckling and shear not checked",
        "grid corners not confirmed by a finite-element model: not established",
    )
    if check.special_consideration:
        limits += ("breadth/depth above 4: ABS 3-2-1/1 special consideration",)
    return SweepResult(
        rows=tuple(rows),
        lightest_passing=min(passing, key=lambda r: r.steel_t_per_m)
        if passing
        else None,
        governing_condition=check.governing_condition,
        required_sm_m3=check.rule.required_sm_m3,
        required_inertia_m4=check.rule.required_inertia_m4,
        limits=limits,
    )
