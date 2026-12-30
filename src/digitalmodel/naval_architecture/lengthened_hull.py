# ABOUTME: New midbody section of a lengthened hull: section moduli from its elements
# ABOUTME: and the UR S11 yield check at the lengthened rule length (#5868 step 3).
"""Longitudinal strength of a hull lengthened by a new midbody section.

A midbody insertion raises the rule length L, so the UR S11 wave bending
moment grows with ``C L^2``. This screen takes the new midbody section as
lumped elements (:class:`~.hull_girder_screening.SectionElement`), computes
its neutral axis, inertia and deck and keel section moduli
(:func:`~.hull_girder_screening.section_properties`), and checks the deck and
keel bending stress in hogging and sagging against ``175 / k``
(:func:`~.hull_girder_strength.section_modulus_check`) with the wave moment
at the lengthened L (:func:`~.hull_girder_strength.wave_bending_moment`,
IACS UR S11 Rev.10 (Dec 2020), S11.2.2.1 and S11.3.1.1).

The still-water hogging and sagging moments of the lengthened hull are
caller inputs (for example from ``loading_computer``). The UR S7 minimum
section modulus, shear strength and buckling are not checked here.
"""
from __future__ import annotations

from dataclasses import dataclass

from digitalmodel.common.validate import in_range, non_negative, positive
from digitalmodel.naval_architecture.hull_girder_screening import (
    SectionElement,
    section_properties,
)
from digitalmodel.naval_architecture.hull_girder_strength import (
    SectionModulusCheck,
    WaveBendingMoment,
    section_modulus_check,
    wave_bending_moment,
)


@dataclass(frozen=True)
class MidbodyStressCheck:
    """Bending-stress check at one fibre (deck or keel) for one condition."""

    location: str          # "deck" or "keel"
    condition: str         # "hogging" or "sagging"
    moment_kn_m: float     # still-water plus wave magnitude
    check: SectionModulusCheck


@dataclass(frozen=True)
class MidbodySectionCheck:
    """Section properties of the new midbody and its yield checks."""

    area_m2: float
    neutral_axis_m: float
    inertia_m4: float
    sm_deck_m3: float
    sm_keel_m3: float
    wave: WaveBendingMoment
    checks: tuple[MidbodyStressCheck, ...]
    passes: bool


def _elements(elements: object) -> list[SectionElement]:
    if not isinstance(elements, (list, tuple)) or not elements:
        raise ValueError("elements must be a non-empty list of SectionElement")
    for e in elements:
        if not isinstance(e, SectionElement):
            raise TypeError(f"each element must be a SectionElement, got {e!r}")
    return [
        SectionElement(
            name=e.name,
            z_m=non_negative(f"element {e.name!r} z_m", e.z_m),
            area_m2=positive(f"element {e.name!r} area_m2", e.area_m2),
            i_self_m4=non_negative(f"element {e.name!r} i_self_m4", e.i_self_m4),
        )
        for e in elements
    ]


def midbody_section_check(
    elements: list[SectionElement],
    depth_m: float,
    length_m: float,
    beam_m: float,
    block_coefficient: float,
    still_water_hogging_kn_m: float,
    still_water_sagging_kn_m: float,
    yield_mpa: float,
) -> MidbodySectionCheck:
    """Check the new midbody section of a lengthened hull (UR S11 yield).

    Accepted inputs: ``elements`` a non-empty list or tuple of
    ``SectionElement`` with finite ``z_m >= 0`` (above the keel), area > 0 and
    own inertia >= 0; ``depth_m`` > 0 (deck extreme fibre above the keel);
    ``length_m`` the lengthened rule length in [90, 500] m (the UR S11
    range); ``beam_m`` > 0; ``block_coefficient`` in (0, 1] of the lengthened
    hull; both still-water moments as magnitudes >= 0 (kN·m); ``yield_mpa``
    one of 235, 315, 355 or 390 MPa (UR S11 and UR S4 Rev.4). Booleans,
    NaN, infinity, None, complex and text are refused for each.

    Above-deck structure is outside this screen. The lumped elements lack
    the top height and transverse location needed for the UR S5 distance.

    The total moment per condition is the still-water magnitude plus the UR
    S11 wave magnitude at ``length_m``. A stress equal to ``175 / k`` passes
    (relative tolerance 1e-9).
    """
    elems = _elements(elements)
    depth_m = positive("depth_m", depth_m)
    if any(e.z_m > depth_m for e in elems):
        raise ValueError("element centroid above the deck requires a UR S5 distance")
    length_m = in_range("length_m", length_m, 90.0, 500.0)
    beam_m = positive("beam_m", beam_m)
    block_coefficient = in_range("block_coefficient", block_coefficient,
                                 0.0, 1.0, low_inclusive=False)
    msw = {
        "hogging": non_negative("still_water_hogging_kn_m", still_water_hogging_kn_m),
        "sagging": non_negative("still_water_sagging_kn_m", still_water_sagging_kn_m),
    }
    yield_mpa = positive("yield_mpa", yield_mpa)
    if yield_mpa not in (235, 315, 355, 390):
        raise ValueError("yield_mpa must be 235, 315, 355 or 390 for this UR S11 check")

    props = section_properties(elems, depth_m=depth_m)
    wave = wave_bending_moment(length_m, beam_m, block_coefficient,
                               require_rule_length=True)
    mwv = {"hogging": abs(wave.hogging_kn_m), "sagging": abs(wave.sagging_kn_m)}
    checks = tuple(
        MidbodyStressCheck(
            location=location, condition=condition,
            moment_kn_m=msw[condition] + mwv[condition],
            check=section_modulus_check(msw[condition] + mwv[condition],
                                        props[f"sm_{location}_m3"], yield_mpa),
        )
        for condition in ("hogging", "sagging")
        for location in ("deck", "keel")
    )
    return MidbodySectionCheck(
        area_m2=props["area_m2"], neutral_axis_m=props["neutral_axis_m"],
        inertia_m4=props["inertia_m4"], sm_deck_m3=props["sm_deck_m3"],
        sm_keel_m3=props["sm_keel_m3"], wave=wave, checks=checks,
        passes=all(c.check.passes for c in checks),
    )
