# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Supplied-data air-gap arithmetic, without environmental or code criteria.

Method: docs/domains/asset-integrity/air-gap-method.md. Clearance is
deck underside minus downward subsidence minus still water minus crest height;
margin subtracts the supplied minimum. Zero is the algebraic comparison boundary,
not a selected engineering criterion. Annual labels identify samples only.
``screen_wave_in_deck`` adds a silhouette drag screen with caller-supplied
coefficients when the crest rises above the lowered deck underside.
``screen_remediation_options`` gives the deck raise that restores the supplied
minimum over the supplied samples of a target life, beside continue and
decommission; it does not choose between them.
"""

from __future__ import annotations

from dataclasses import dataclass
from fractions import Fraction
from math import isfinite
from typing import Iterable, Sequence

from digitalmodel.common.limits import within_limit


@dataclass(frozen=True)
class Elevation:
    """Elevation in metres, positive upward from an explicit datum label."""

    value_m: float
    datum: str


@dataclass(frozen=True)
class AirGapBasis:
    """Caller-supplied elevations, crest above still water and minimum, in metres."""

    deck_underside: Elevation
    still_water: Elevation
    crest_height_m: float
    required_clearance_m: float


@dataclass(frozen=True)
class AirGapResult:
    """Arithmetic comparison with the supplied minimum, at the stated datum."""

    datum: str
    clearance_m: float
    margin_m: float
    meets_required_clearance: bool


@dataclass(frozen=True)
class SubsidenceSample:
    """An integer annual date label paired with supplied downward movement in metres."""

    date_label: int
    subsidence_m: float


@dataclass(frozen=True)
class SampledAirGapResult:
    """A supplied date label and its arithmetic result."""

    date_label: int
    air_gap: AirGapResult


@dataclass(frozen=True)
class SampledAirGap:
    """Ordered results and first sampled breach label; None means no sampled breach."""

    samples: tuple[SampledAirGapResult, ...]
    first_sampled_breach: int | None


def _finite_number(value: float, name: str, *, nonnegative: bool = False) -> None:
    """Reject missing, nonnumeric, nonfinite and disallowed negative quantities."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} requires a finite number")
    try:
        finite = isfinite(value)
    except OverflowError as exc:
        raise ValueError(f"{name} requires a finite representable number") from exc
    if not finite or (nonnegative and value < 0):
        raise ValueError(f"{name} requires a finite valid magnitude")


def _validate_air_gap_inputs(basis: AirGapBasis, subsidence_m: float) -> None:
    """Check the common inputs without computing an unused clearance margin."""
    if not isinstance(basis, AirGapBasis):
        raise ValueError("basis requires an AirGapBasis record")
    for name in ("deck_underside", "still_water"):
        elevation = getattr(basis, name)
        if not isinstance(elevation, Elevation):
            raise ValueError(f"{name} requires an Elevation record")
        if not isinstance(elevation.datum, str) or not elevation.datum.strip():
            raise ValueError("An explicit nonblank datum label is required")
        _finite_number(elevation.value_m, "elevation")
    if basis.deck_underside.datum != basis.still_water.datum:
        raise ValueError("Deck and still-water datum labels must match exactly")
    _finite_number(subsidence_m, "subsidence_m", nonnegative=True)
    _finite_number(basis.crest_height_m, "crest_height_m", nonnegative=True)
    _finite_number(basis.required_clearance_m, "required_clearance_m", nonnegative=True)


def calculate_air_gap(basis: AirGapBasis, subsidence_m: float) -> AirGapResult:
    """Subtract supplied quantities and compare clearance >= supplied minimum.

    Args:
        basis: Deck and still-water elevations sharing exactly the same nonblank
            datum label, crest height above that still water and required clearance.
        subsidence_m: Nonnegative supplied downward deck movement in metres.

    Returns:
        Clearance and margin in metres; equality meets the supplied minimum.

    Raises:
        ValueError: Datum labels conflict or are missing, a magnitude is invalid,
            or derived arithmetic is nonfinite.
    """
    _validate_air_gap_inputs(basis, subsidence_m)
    # Use the same exact elevation differences as the inundation screen.
    gap = (Fraction(basis.deck_underside.value_m) - Fraction(subsidence_m)
           - Fraction(basis.still_water.value_m) - Fraction(basis.crest_height_m))
    try:
        clearance = float(gap)
        margin = float(gap - Fraction(basis.required_clearance_m))
    except OverflowError as exc:
        raise ValueError("clearance and margin must be finite") from exc
    _finite_number(clearance, "clearance")
    _finite_number(margin, "margin")
    return AirGapResult(
        datum=basis.deck_underside.datum,
        clearance_m=clearance,
        margin_m=margin,
        meets_required_clearance=within_limit(basis.required_clearance_m, clearance),
    )


def evaluate_sampled_air_gap(
    basis: AirGapBasis, samples: Sequence[SubsidenceSample],
) -> SampledAirGap:
    """Evaluate supplied samples in order without interpolation or subsidence fitting.

    Args:
        basis: Fixed caller-supplied basis for all samples.
        samples: Nonempty sequence of paired integer annual labels and subsidence.
            Labels must strictly increase. Values need not increase.

    Returns:
        Ordered results and the first supplied label below the minimum, if any.

    Raises:
        ValueError: Samples are empty, labels are invalid, duplicated or unordered,
            or any sample fails the scalar input contract.
    """
    if not isinstance(samples, Iterable):
        raise ValueError("samples must contain subsidence records")
    rows = []
    previous = None
    first_breach = None
    for sample in samples:
        if not isinstance(sample, SubsidenceSample):
            raise ValueError("Each sample must be a SubsidenceSample")
        label = sample.date_label
        if isinstance(label, bool) or not isinstance(label, int):
            raise ValueError("Each annual date label must be an integer")
        if previous is not None and label <= previous:
            raise ValueError("Date labels must strictly increase without duplicates")
        result = calculate_air_gap(basis, sample.subsidence_m)
        rows.append(SampledAirGapResult(label, result))
        if first_breach is None and not result.meets_required_clearance:
            first_breach = label
        previous = label
    if not rows:
        raise ValueError("At least one subsidence sample is required")
    return SampledAirGap(tuple(rows), first_breach)


@dataclass(frozen=True)
class DeckSilhouette:
    """Caller-supplied rectangular deck silhouette and drag inputs, SI units.

    ``velocity_m_s`` is the horizontal water speed applied to the silhouette,
    with any kinematics or current-blockage factors already applied by the caller.
    """

    height_m: float
    width_m: float
    drag_coefficient: float
    velocity_m_s: float
    water_density_kg_m3: float


@dataclass(frozen=True)
class WaveInDeckScreen:
    """Screening estimate only; it does not replace a platform assessment."""

    datum: str
    inundation_m: float
    area_m2: float
    force_kN: float
    force_elevation: Elevation | None
    screening_only: bool = True


def screen_wave_in_deck(
    basis: AirGapBasis, subsidence_m: float, silhouette: DeckSilhouette,
) -> WaveInDeckScreen:
    """Estimate deck drag F = 0.5 rho Cd V^2 A on the wetted silhouette.

    Inundation h is crest elevation minus lowered deck underside, floored at
    zero and capped at the silhouette height; A = h * width. Under uniform
    loading the force acts at the wetted area centroid, h/2 above the lowered
    underside. See OpenStax University Physics, Vol. 1, sections 6.4 and 9.6.
    The caller supplies all coefficients.

    Args:
        basis: Air-gap basis; its required clearance does not enter the load.
        subsidence_m: Nonnegative supplied downward deck movement in metres.
        silhouette: Positive height, width, drag coefficient and density;
            nonnegative velocity.

    Returns:
        Inundation, wetted area, force in kN and its elevation (None at zero
        inundation), on the basis datum.

    Raises:
        ValueError: Any input is missing, nonnumeric, nonfinite or out of range.
    """
    _validate_air_gap_inputs(basis, subsidence_m)
    if not isinstance(silhouette, DeckSilhouette):
        raise ValueError("silhouette requires a DeckSilhouette record")
    for name in ("height_m", "width_m", "drag_coefficient", "water_density_kg_m3"):
        value = getattr(silhouette, name)
        _finite_number(value, name, nonnegative=True)
        if value == 0:
            raise ValueError(f"{name} requires a positive value")
    _finite_number(silhouette.velocity_m_s, "velocity_m_s", nonnegative=True)

    # Exact differences preserve subsidence even with a large common datum.
    lowered = Fraction(basis.deck_underside.value_m) - Fraction(subsidence_m)
    crest = Fraction(basis.still_water.value_m) + Fraction(basis.crest_height_m)
    try:
        float(lowered)
        depth = float(crest - lowered)
    except OverflowError as exc:
        raise ValueError("lowered deck and clearance must be finite") from exc
    inundation = min(max(0.0, depth), float(silhouette.height_m))
    area = inundation * float(silhouette.width_m)
    _finite_number(area, "area_m2 for force_kN")
    if inundation > 0 and area == 0:
        raise ValueError("area_m2 underflows for a wetted silhouette")

    # Squaring a small speed in float can lose a representable drag load.
    rho = Fraction(silhouette.water_density_kg_m3)
    cd = Fraction(silhouette.drag_coefficient)
    velocity = Fraction(silhouette.velocity_m_s)
    try:
        force_kn = float(rho * cd * velocity**2 * Fraction(area) / 2) / 1000
    except OverflowError as exc:
        raise ValueError("force_kN requires a finite valid magnitude") from exc
    if area > 0 and velocity > 0 and force_kn == 0:
        raise ValueError("force_kN underflows for a positive drag load")
    elevation = None
    if inundation > 0:
        try:
            centroid = float(lowered + Fraction(inundation) / 2)
        except OverflowError as exc:
            raise ValueError("force_elevation must be finite") from exc
        elevation = Elevation(centroid, basis.deck_underside.datum)
    return WaveInDeckScreen(
        datum=basis.deck_underside.datum,
        inundation_m=inundation,
        area_m2=area,
        force_kN=force_kn,
        force_elevation=elevation,
    )


@dataclass(frozen=True)
class RemediationOption:
    """One remediation option and what the supplied geometry establishes for it.

    ``air_gap_sufficient`` is True or False when the arithmetic decides it and
    None when this screen does not establish it.
    """

    name: str
    air_gap_sufficient: bool | None
    note: str


@dataclass(frozen=True)
class RemediationScreen:
    """Geometric screen of the remediation options; the go/no-go is not made here.

    ``required_lift_m`` is the smallest uniform raise of the deck underside that
    meets the supplied minimum at every supplied sample up to ``through_label``.
    """

    datum: str
    through_label: int
    first_sampled_breach: int | None
    required_lift_m: float
    governing_label: int | None
    lift_capacity_m: float | None
    options: tuple[RemediationOption, ...]
    decision: str = (
        "not established: the choice between the options is an economic and "
        "operational decision outside this screen"
    )
    screening_only: bool = True


def screen_remediation_options(
    basis: AirGapBasis,
    samples: Sequence[SubsidenceSample],
    through_label: int,
    lift_capacity_m: float | None = None,
) -> RemediationScreen:
    """Screen continue, raise-topside and decommission against supplied samples.

    The samples are evaluated with :func:`evaluate_sampled_air_gap`; only those
    with a label at or before ``through_label`` (the end of the target life)
    enter the screen. Raising the deck underside by L adds L to every sampled
    clearance, so the required lift is the largest sampled shortfall:

    ``required_lift = max(0, max(required clearance - clearance))``

    No subsidence rate is fitted and no sample is extrapolated: the target life
    must be covered by a supplied sample.

    Args:
        basis: Fixed caller-supplied air-gap basis.
        samples: Supplied subsidence samples, labels strictly increasing.
        through_label: Last annual label of the target life; a supplied sample
            must carry this label.
        lift_capacity_m: Optional positive raise height the caller's jacking
            scheme can deliver, in metres. None leaves the raise option's
            sufficiency not established.

    Returns:
        The required lift, its governing label and the three options. The
        continue option is decided on air gap only: a breach means it needs a
        wave-in-deck and platform assessment, which this screen does not make.

    Raises:
        ValueError: An input is invalid, no supplied sample carries
            ``through_label``, or the lift capacity is not a positive number.
    """
    if isinstance(through_label, bool) or not isinstance(through_label, int):
        raise ValueError("through_label must be an integer annual label")
    if lift_capacity_m is not None:
        _finite_number(lift_capacity_m, "lift_capacity_m", nonnegative=True)
        if lift_capacity_m == 0:
            raise ValueError("lift_capacity_m requires a positive value")
    sampled = evaluate_sampled_air_gap(basis, samples)
    rows = [row for row in sampled.samples if row.date_label <= through_label]
    if not rows or rows[-1].date_label != through_label:
        raise ValueError(
            "A supplied sample must carry through_label; no extrapolation is made"
        )

    shortfalls = [(-row.air_gap.margin_m, row.date_label) for row in rows]
    worst, worst_label = max(shortfalls, key=lambda item: item[0])
    breaches = [row for row in rows if not row.air_gap.meets_required_clearance]
    first_breach = breaches[0].date_label if breaches else None
    if first_breach is None:
        required_lift, governing = 0.0, None
    else:
        required_lift, governing = max(0.0, worst), worst_label

    if first_breach is None:
        cont = RemediationOption(
            "continue", True,
            "every supplied sample through the target meets the supplied minimum",
        )
    else:
        cont = RemediationOption(
            "continue", False,
            f"sampled breach from {first_breach}: continued operation needs a "
            "wave-in-deck and platform assessment with manning or shut-in "
            "limits, not established by this screen",
        )
    if first_breach is None:
        raise_option = RemediationOption("raise_topside", True, "no lift required")
    elif lift_capacity_m is None:
        raise_option = RemediationOption(
            "raise_topside", None,
            f"lift of {required_lift:.3f} m required (governing sample "
            f"{governing}); jacking capacity not supplied, so sufficiency is "
            "not established",
        )
    else:
        enough = within_limit(required_lift, lift_capacity_m)
        raise_option = RemediationOption(
            "raise_topside", enough,
            f"lift of {required_lift:.3f} m required (governing sample "
            f"{governing}) against a supplied capacity of {lift_capacity_m:.3f} m; "
            "structural, jacking and lift feasibility are not established",
        )
    decommission = RemediationOption(
        "decommission", None,
        "no air-gap condition applies; timing and cost are not established",
    )
    return RemediationScreen(
        datum=basis.deck_underside.datum,
        through_label=through_label,
        first_sampled_breach=first_breach,
        required_lift_m=required_lift,
        governing_label=governing,
        lift_capacity_m=lift_capacity_m,
        options=(cont, raise_option, decommission),
    )
