"""Pipe flexibility and wall-thickness screen: ASME B31.3 plus guided cantilever.

The B31.3-2024 clause references and their applicability are assumed pending
edition verification. The local record corroborates (3a) for 2008 only.

One screening pass over a run between two anchors: required wall and
MAWP under ASME B31.3-2024 304.1.2(a) eq. (3a), free thermal growth, the
allowable displacement stress range of 302.3.5(d) eq. (1a)/(1b), and the
guided-cantilever leg length, bending stress range and anchor force for each
perpendicular leg offered to absorb that growth.

Reuse, not repetition:

* wall thickness and the ordered-wall rules come from
  :func:`digitalmodel.process_piping.pressure.pressure_thickness`, the function
  behind the Deckhand ``pipe_wall_thickness`` tool;
* free growth comes from
  :func:`digitalmodel.subsea.pipeline.thermal_expansion.free_thermal_expansion`,
  the function behind the Deckhand ``thermal_growth`` tool.

Neither formula is written again here. MAWP is the algebraic inverse of eq.
(3a) at the available wall and is derived in :func:`mawp_from_wall`.

Scope and conservatism, stated because the verdict depends on them:

* every leg is screened against the whole free growth of the run, so the
  screen does not distribute growth between legs and is conservative for a
  loop with more than one absorbing leg;
* the guided-cantilever method assumes legs parallel to the coordinate axes,
  no end rotation, a two-anchor layout with no intermediate restraint, and no
  fitting flexibility or stress intensification;
* the assumed 319.4.1 screen uses the resultant movement of the two ends
  under uniform heating or cooling with fixed anchors. Its flag
  ``formal_analysis_required`` stays True unless the caller supplies K1
  (``simplified_criterion_constant``) and ``straight_line_distance_m`` and
  the criterion passes. Check leg adequacy separately. A code exemption
  is not established by this calculation.

No material allowables, stress tables, moduli, expansion coefficients or
criterion constants are supplied by this module. Every one is caller input.

Import path: ``digitalmodel.process_piping.pipe_flexibility``; every name in
``__all__`` is also re-exported from ``digitalmodel.process_piping`` (report
revision V, #7112). The package-level ``pipe_flexibility_screen`` is this
module's function, not the one of the same name in ``flexibility_screen``.
"""

from __future__ import annotations

import math
import sys
from dataclasses import dataclass, field, replace
from typing import Mapping, Optional, Sequence

from numpy.ma import MaskError

from digitalmodel.citations.schema import Citation, validate_citation
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion

from ._basis import _BASIS_ROOT, nonnegative, positive
from .pressure import PressureDesign, pressure_thickness

__all__ = [
    "FlexibilityCase",
    "DisplacementStressRange",
    "GuidedCantileverLeg",
    "FlexibilityScreen",
    "allowable_displacement_stress_range",
    "guided_cantilever_leg",
    "mawp_from_wall",
    "screen_flexibility",
    "pipe_flexibility_screen",
]

#: Source records for this screen, kept here rather than in the package
#: register ``_basis._RECORDS`` because that file's bytes are bound by the
#: process_piping module report's manifest; moving them belongs with the next
#: revision of that report.
_RECORDS = {
    "flexibility": (
        "asme-b31-3",
        "ASME",
        "2024",
        "302.3.5(d), eq. (1a) and (1b); 319.2.3; 319.4.1 (assumed, K1 supplied by caller)",
    ),
    "guided_cantilever": (
        "guided-cantilever",
        "Public engineering references",
        "2026-12-26",
        "Guided-cantilever leg L = sqrt(3 E D delta / SA); fixed-guided beam M = 6 E I delta / L^2",
    ),
}


def _citations(*keys: str) -> tuple[Citation, ...]:
    """Resolve every requested source record or fail before calculation."""
    resolved = []
    for key in keys:
        code, publisher, revision, section = _RECORDS[key]
        citation = Citation(
            code_id=code,
            publisher=publisher,
            revision=revision,
            section=section,
            wiki_path=f"wikis/{code}.md",
            source_sibling="generic",
            note="Public-reference locator only; no reproduced standard tables.",
        )
        validate_citation(citation, repo_root=_BASIS_ROOT)
        resolved.append(citation)
    return tuple(resolved)


EDITION_BASIS = (
    "ASME B31.3-2024 304.1.2(a) eq. (3a), 302.3.5(d) eq. (1a)/(1b), "
    "319.2.3 and 319.4.1. Clause references and applicability assumed pending "
    "edition verification. Code exemption is not established. The "
    "guided cantilever follows beam theory."
)


@dataclass(frozen=True)
class FlexibilityCase:
    """One run between two anchors, in SI units (Pa, m, C, dimensionless).

    ``anchor_spacing_m`` is the developed length of pipe between the anchors,
    used both for free growth and, with ``straight_line_distance_m``, for the
    319.4.1 criterion. ``leg_lengths_m`` are the perpendicular legs available
    to absorb that growth. Allowable stresses, the modulus, the expansion
    coefficient, f, E, W and Y are read by the caller from the governing
    material and code edition.
    """

    outside_diameter_m: float
    nominal_wall_m: float
    corrosion_allowance_m: float
    mill_tolerance_fraction: float
    design_pressure_pa: float
    design_temperature_c: float
    install_temperature_c: float
    anchor_spacing_m: float
    leg_lengths_m: Sequence[float]
    thermal_expansion_coefficient_per_c: float
    elastic_modulus_pa: float
    cold_allowable_stress_pa: float
    hot_allowable_stress_pa: float
    stress_range_factor: float
    allowable_stress_pa: float
    quality_factor: float
    weld_strength_factor: float
    y: float
    mechanical_allowance_m: float = 0.0
    sustained_longitudinal_stress_pa: Optional[float] = None
    simplified_criterion_constant: Optional[float] = None
    straight_line_distance_m: Optional[float] = None


@dataclass(frozen=True)
class DisplacementStressRange:
    stress_range_pa: float
    liberal_allowance_applied: bool
    citations: tuple[Citation, ...] = ()


@dataclass(frozen=True)
class GuidedCantileverLeg:
    leg_length_m: float
    required_leg_length_m: float
    bending_stress_range_pa: float
    utilisation: float
    anchor_force_n: float
    second_moment_of_area_m4: float
    adequate: bool


@dataclass(frozen=True)
class FlexibilityScreen:
    pressure_design_thickness_m: float
    minimum_finished_thickness_m: float
    minimum_nominal_thickness_m: float
    nominal_wall_adequate: bool
    available_wall_m: float
    mawp_pa: Optional[float]
    free_thermal_growth_m: float
    absorbed_growth_m: float
    allowable_stress_range_pa: float
    liberal_allowance_applied: bool
    legs: tuple[GuidedCantileverLeg, ...]
    governing_leg: GuidedCantileverLeg
    simplified_criterion_value: Optional[float]
    simplified_criterion_satisfied: Optional[bool]
    formal_analysis_required: bool
    edition_basis: str
    notes: tuple[str, ...]
    review_block: tuple[str, ...]
    citations: tuple[Citation, ...] = field(default_factory=tuple)


#: Published maximum of the ASME B31.3 stress-range factor f. B31.3 302.3.5
#: permits f above 1 only for qualifying low-cycle ferrous piping; the value of
#: the maximum is taken from a public secondary source and was not verified
#: against the governing edition, so it bounds the input and nothing more.
#: https://docs.hexagonppm.com/r/en-US/CAESAR-II-Users-Guide/Version-14/1473848
MAX_STRESS_RANGE_FACTOR = 1.2


_NORMAL_MIN = sys.float_info.min


def _normal(name: str, value: float) -> float:
    """Refuse a positive result outside the normal float range."""
    if not math.isfinite(value):
        raise ValueError(f"{name} overflows a float")
    if value < _NORMAL_MIN:
        raise ValueError(f"{name} underflows a float")
    return value


def _power(name: str, base: float, exponent: int) -> float:
    """base**exponent, refused with ValueError when it leaves the normal float range."""
    try:
        value = float(base)**exponent
    except OverflowError:
        raise ValueError(f"{name} overflows a float") from None
    return _normal(name, value)


def _leg_lengths(values: object) -> tuple[float, ...]:
    """Accept a nonempty, one-dimensional sequence of finite positive lengths in m."""
    if isinstance(values, Mapping):
        raise ValueError("leg_lengths_m cannot be a mapping")
    if isinstance(values, (str, bytes, bytearray)):
        raise ValueError(
            "leg_lengths_m must be a sequence of numbers, not a string"
        )
    try:
        legs = validate.finite_values("leg_lengths_m", values)
    except (ValueError, MaskError) as exc:
        # Preserve the F17 refusal recorded in the process piping report.
        raise ValueError("leg_lengths_m must be a finite positive number") from exc
    if legs.ndim != 1 or not legs.size or (legs <= 0).any():
        raise ValueError("leg_lengths_m must be a nonempty sequence of positive lengths")
    return tuple(legs.tolist())


def _fraction(name: str, value: float) -> None:
    positive(**{name: value})
    if value > 1:
        raise ValueError(f"{name} must be <= 1")


def _stress_range_factor(value: float) -> float:
    """f: positive, and at most the published maximum of 1.2.

    Refusing everything above 1 would block the low-cycle case B31.3 302.3.5
    permits, so f above 1 is accepted and reported with the qualification it
    carries; the caller states the material, temperature and cycle count that
    justify it.
    """
    positive(stress_range_factor=value)
    if value > MAX_STRESS_RANGE_FACTOR:
        raise ValueError(
            f"stress_range_factor must be <= {MAX_STRESS_RANGE_FACTOR} "
            "(published maximum of the B31.3 stress-range factor)"
        )
    return float(value)


def allowable_displacement_stress_range(
    *,
    cold_allowable_stress_pa: float,
    hot_allowable_stress_pa: float,
    stress_range_factor: float,
    sustained_longitudinal_stress_pa: Optional[float] = None,
) -> DisplacementStressRange:
    """S_A with assumed ASME B31.3-2024 302.3.5(d) attribution and applicability.

    Eq. (1a): S_A = f (1.25 Sc + 0.25 Sh). When the sustained longitudinal
    stress S_L is supplied, the liberal allowance of eq. (1b),
    S_A = f [1.25 (Sc + Sh) - S_L], is returned instead when it is larger;
    eq. (1b) is never returned below eq. (1a).

    Sc, Sh and f are caller inputs: Sc and Sh from the material allowable at
    the cold and hot condition (each capped at 138 MPa for displacement),
    f the stress-range factor for the expected number of equivalent full cycles.
    """
    positive(
        cold_allowable_stress_pa=cold_allowable_stress_pa,
        hot_allowable_stress_pa=hot_allowable_stress_pa,
    )
    stress_range_factor = _stress_range_factor(stress_range_factor)
    if sustained_longitudinal_stress_pa is not None:
        # Preserve rejection of an unrepresentable liberal input combination.
        _normal("combined allowable", 1.25 * (float(cold_allowable_stress_pa)
                                               + float(hot_allowable_stress_pa)))
    # Displacement only, B31.3 302.3.5(d), Bentley defect 974207.
    cold_allowable_stress_pa = min(float(cold_allowable_stress_pa), 138e6)
    hot_allowable_stress_pa = min(float(hot_allowable_stress_pa), 138e6)
    base = stress_range_factor * (
        1.25 * cold_allowable_stress_pa + 0.25 * hot_allowable_stress_pa
    )
    liberal_applied = False
    value = base
    if sustained_longitudinal_stress_pa is not None:
        nonnegative(sustained_longitudinal_stress_pa=sustained_longitudinal_stress_pa)
        liberal = stress_range_factor * (
            1.25 * (cold_allowable_stress_pa + hot_allowable_stress_pa)
            - float(sustained_longitudinal_stress_pa)
        )
        if liberal > base:
            value = liberal
            liberal_applied = True
    _normal("stress_range_pa", value)
    return DisplacementStressRange(value, liberal_applied, _citations("flexibility"))


def guided_cantilever_leg(
    *,
    leg_length_m: float,
    outside_diameter_m: float,
    nominal_wall_m: float,
    absorbed_growth_m: float,
    elastic_modulus_pa: float,
    allowable_stress_range_pa: float,
) -> GuidedCantileverLeg:
    """One perpendicular leg as a fixed-guided beam carrying the displacement.

    sigma = 3 E D delta / L^2, L_required = sqrt(3 E D delta / S_A) and the
    anchor force V = 12 E I delta / L^3, with I from the nominal wall (the
    corrosion allowance is not deducted from the stiffness).
    """
    positive(
        leg_length_m=leg_length_m,
        outside_diameter_m=outside_diameter_m,
        nominal_wall_m=nominal_wall_m,
        elastic_modulus_pa=elastic_modulus_pa,
        allowable_stress_range_pa=allowable_stress_range_pa,
    )
    nonnegative(absorbed_growth_m=absorbed_growth_m)
    if 2 * nominal_wall_m >= outside_diameter_m:
        raise ValueError("nominal_wall_m must be less than half the outside diameter")
    inner = outside_diameter_m - 2 * nominal_wall_m
    outer_fourth = _power("outside_diameter_m to the fourth", outside_diameter_m, 4)
    inertia = _normal("second_moment_of_area_m4", math.pi * (outer_fourth - inner**4) / 64)
    # #7112 F15 and F16: a leg of 1e-200 m underflowed L^2 to 0.0 and raised
    # ZeroDivisionError, and a leg of 1e300 m raised OverflowError in L^3.
    square = _power("leg_length_m squared", leg_length_m, 2)
    cube = _power("leg_length_m cubed", leg_length_m, 3)
    stress = required = force = utilisation = 0.0
    if absorbed_growth_m:
        numerator = 3 * elastic_modulus_pa * outside_diameter_m * absorbed_growth_m
        stress = _normal("bending_stress_range_pa", numerator / square)
        required = _normal("required_leg_length_m", math.sqrt(numerator / allowable_stress_range_pa))
        force = _normal("anchor_force_n", 12 * elastic_modulus_pa * inertia * absorbed_growth_m / cube)
        utilisation = _normal("utilisation", stress / allowable_stress_range_pa)
    return GuidedCantileverLeg(
        leg_length_m=leg_length_m,
        required_leg_length_m=required,
        bending_stress_range_pa=stress,
        utilisation=utilisation,
        anchor_force_n=force,
        second_moment_of_area_m4=inertia,
        adequate=within_limit(utilisation, 1.0),
    )


def mawp_from_wall(
    *,
    available_wall_m: float,
    outside_diameter_m: float,
    allowable_stress_pa: float,
    quality_factor: float,
    weld_strength_factor: float,
    y: float,
) -> float:
    """Inverse of assumed ASME B31.3 eq. (3a) at the available wall, Pa gauge.

    t = P D / [2 (S E W + P Y)] rearranges to
    P = 2 S E W t / (D - 2 Y t). Pressure design only: no sustained,
    occasional, displacement or external-pressure load is included, and the
    component rating of flanges and valves is not screened here.

    The 304.1.2(b) boundary binds the inverse as it binds the forward
    equation: a wall at or above D/6, or a resulting P/(S E) above 0.385,
    needs special consideration and is refused rather than returned as an
    ASME MAWP. ``pressure_thickness`` refuses the same case when that wall is
    the required one.
    """
    positive(
        available_wall_m=available_wall_m,
        outside_diameter_m=outside_diameter_m,
        allowable_stress_pa=allowable_stress_pa,
    )
    _fraction("quality_factor", quality_factor)
    _fraction("weld_strength_factor", weld_strength_factor)
    nonnegative(y=y)
    if y > 1:
        raise ValueError("y must be <= 1")
    denominator = outside_diameter_m - 2 * y * available_wall_m
    if denominator <= 0:
        raise ValueError("available_wall_m: D - 2 Y t must be positive")
    if within_limit(outside_diameter_m / 6, available_wall_m):
        raise ValueError(
            "available_wall_m >= D/6: B31.3 304.1.2(b) special consideration "
            "required; MAWP from eq. (3a) is not established for this wall"
        )
    pressure = (
        2 * allowable_stress_pa * quality_factor * weld_strength_factor * available_wall_m
    ) / denominator
    _normal("mawp_pa", pressure)
    if not within_limit(pressure / (allowable_stress_pa * quality_factor), 0.385):
        raise ValueError(
            "P/(S E) > 0.385 at this wall: B31.3 304.1.2(b) special "
            "consideration required; MAWP from eq. (3a) is not established"
        )
    return pressure


def screen_flexibility(case: FlexibilityCase) -> FlexibilityScreen:
    """Screen a two-anchor FlexibilityCase with finite real inputs in SI units.

    Dimensions, pressure, allowables, modulus, expansion coefficient and
    optional K1 are positive. Temperatures must exceed absolute zero. Allowances
    and optional sustained stress are nonnegative. E and W are in (0, 1],
    Y in [0, 1], mill tolerance in [0, 1) and f in (0, 1.2].
    The nonempty positive legs must total less than the developed length L.
    A supplied anchor distance U must be positive and reachable given the
    longest leg. K1 requires U < L. None denotes an omitted optional input.
    """
    if not isinstance(case, FlexibilityCase):
        raise ValueError("case must be a FlexibilityCase")
    # Normalize before arithmetic so fixed-width NumPy scalars cannot wrap.
    try:
        scalars = {
            name: validate.positive(name, getattr(case, name))
            for name in (
                "outside_diameter_m", "nominal_wall_m", "anchor_spacing_m",
                "elastic_modulus_pa", "design_pressure_pa", "thermal_expansion_coefficient_per_c",
                "allowable_stress_pa", "cold_allowable_stress_pa", "hot_allowable_stress_pa",
                "quality_factor", "weld_strength_factor", "stress_range_factor",
            )
        }
        for name in ("design_temperature_c", "install_temperature_c"):
            scalars[name] = validate.finite(name, getattr(case, name))
            if scalars[name] <= -273.15:
                raise ValueError(f"{name} must be above absolute zero")
        for name in ("corrosion_allowance_m", "mechanical_allowance_m", "mill_tolerance_fraction", "y"):
            scalars[name] = validate.non_negative(name, getattr(case, name))
        if case.sustained_longitudinal_stress_pa is not None:
            scalars["sustained_longitudinal_stress_pa"] = validate.non_negative(
                "sustained_longitudinal_stress_pa", case.sustained_longitudinal_stress_pa
            )
        for name in ("straight_line_distance_m", "simplified_criterion_constant"):
            if getattr(case, name) is not None:
                scalars[name] = validate.positive(name, getattr(case, name))
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    case = replace(case, **scalars)
    legs = _leg_lengths(case.leg_lengths_m)

    wall = pressure_thickness(
        PressureDesign(
            pressure_pa=case.design_pressure_pa,
            outside_diameter_m=case.outside_diameter_m,
            allowable_stress_pa=case.allowable_stress_pa,
            quality_factor=case.quality_factor,
            weld_strength_factor=case.weld_strength_factor,
            y=case.y,
            corrosion_allowance_m=case.corrosion_allowance_m,
            mechanical_allowance_m=case.mechanical_allowance_m,
            mill_tolerance_fraction=case.mill_tolerance_fraction,
        )
    )
    available = (
        case.nominal_wall_m * (1 - case.mill_tolerance_fraction)
        - case.corrosion_allowance_m
        - case.mechanical_allowance_m
    )
    if available <= 0:
        raise ValueError(
            "nominal_wall_m leaves no wall after mill tolerance and allowances"
        )
    mawp: Optional[float] = None
    mawp_note: Optional[str] = None
    try:
        mawp = mawp_from_wall(
            available_wall_m=available,
            outside_diameter_m=case.outside_diameter_m,
            allowable_stress_pa=case.allowable_stress_pa,
            quality_factor=case.quality_factor,
            weld_strength_factor=case.weld_strength_factor,
            y=case.y,
        )
    except ValueError as refusal:
        mawp_note = (
            "MAWP is not established at the ordered wall: "
            f"{refusal}. The flexibility results below are unaffected."
        )

    delta_t = case.design_temperature_c - case.install_temperature_c
    growth = free_thermal_expansion(
        case.anchor_spacing_m,
        case.thermal_expansion_coefficient_per_c,
        delta_t,
    )
    absorbed = abs(growth)

    allowable = allowable_displacement_stress_range(
        cold_allowable_stress_pa=case.cold_allowable_stress_pa,
        hot_allowable_stress_pa=case.hot_allowable_stress_pa,
        stress_range_factor=case.stress_range_factor,
        sustained_longitudinal_stress_pa=case.sustained_longitudinal_stress_pa,
    )

    peak_temperature = max(case.design_temperature_c, case.install_temperature_c)
    if case.stress_range_factor > 1 and peak_temperature > 371:
        raise ValueError("stress_range_factor cannot exceed 1 above 371 degC")
    results = tuple(
        guided_cantilever_leg(
            leg_length_m=leg,
            outside_diameter_m=case.outside_diameter_m,
            nominal_wall_m=case.nominal_wall_m,
            absorbed_growth_m=absorbed,
            elastic_modulus_pa=case.elastic_modulus_pa,
            allowable_stress_range_pa=allowable.stress_range_pa,
        )
        for leg in legs
    )
    if math.fsum(legs) >= case.anchor_spacing_m:
        raise ValueError("leg_lengths_m must total less than the developed anchor_spacing_m")
    if case.straight_line_distance_m is not None:
        # Even if all remaining pipe runs directly back along the longest
        # leg, it can cancel at most L - longest metres of that leg.
        minimum_distance = 2 * max(legs) - case.anchor_spacing_m
        if case.straight_line_distance_m < minimum_distance:
            raise ValueError(
                "straight_line_distance_m is below the minimum separation "
                f"of {minimum_distance:g} m imposed by the longest leg"
            )
    governing = max(results, key=lambda leg: leg.utilisation)

    criterion_value: Optional[float] = None
    criterion_satisfied: Optional[bool] = None
    notes: list[str] = []
    if mawp_note is not None:
        notes.append(mawp_note)
    if case.stress_range_factor > 1:
        notes.append(
            "The screen assumes B31.3 302.3.5 permits stress-range factor f above 1 only "
            "for qualifying low-cycle ferrous piping; the material, "
            "temperature and cycle count behind it are the caller's to state."
        )
    if case.simplified_criterion_constant is not None:
        if case.straight_line_distance_m is None:
            raise ValueError(
                "straight_line_distance_m is required with simplified_criterion_constant"
            )
        span = case.anchor_spacing_m - case.straight_line_distance_m
        if span <= 0:
            raise ValueError(
                "straight_line_distance_m must be less than anchor_spacing_m "
                "(L - U = 0 leaves the 319.4.1 criterion indeterminate)"
            )
        # Uniform strain scales the end-to-end vector, so opposing legs
        # cancel. The guided legs above still take the full developed growth.
        movement = abs(free_thermal_expansion(
            case.straight_line_distance_m, case.thermal_expansion_coefficient_per_c, delta_t
        ))
        # D and movement in mm, L - U in m.
        span_squared = _power("span squared", span, 2)
        criterion_value = case.outside_diameter_m * 1000.0 * movement * 1000.0 / span_squared
        if absorbed:
            _normal("simplified_criterion_value", criterion_value)
        criterion_satisfied = within_limit(
            criterion_value, case.simplified_criterion_constant
        )
        notes.append(
            "Assumed ASME B31.3 319.4.1 criterion with the caller's constant "
            f"K1 = {case.simplified_criterion_constant:g} and resultant movement "
            f"{movement * 1000:g} mm under uniform temperature change between "
            "fixed anchors. The screen assumes a "
            "two-anchor layout with no intermediate restraint."
        )
    else:
        notes.append(
            "No ASME B31.3 319.4.1 criterion constant supplied: the layout is "
            "not exempted from formal flexibility analysis by this screen."
        )

    if not governing.adequate:
        notes.append(
            "Guided-cantilever utilisation "
            f"{governing.utilisation:.2f} > 1 on the {governing.leg_length_m:g} m leg: "
            f"at least {governing.required_leg_length_m:.2f} m is required, or an "
            "expansion loop or joint."
        )
    notes.append(
        "Every leg is screened against the whole free growth of the run; growth "
        "shared between legs is not credited."
    )
    if not within_limit(wall.minimum_nominal_thickness_m, case.nominal_wall_m):
        notes.append(
            "Ordered wall is below the B31.3 minimum nominal wall for pressure "
            "containment."
        )

    formal_required = criterion_satisfied is not True

    return FlexibilityScreen(
        pressure_design_thickness_m=wall.pressure_thickness_m,
        minimum_finished_thickness_m=wall.minimum_finished_thickness_m,
        minimum_nominal_thickness_m=wall.minimum_nominal_thickness_m,
        nominal_wall_adequate=within_limit(
            wall.minimum_nominal_thickness_m, case.nominal_wall_m
        ),
        available_wall_m=available,
        mawp_pa=mawp,
        free_thermal_growth_m=growth,
        absorbed_growth_m=absorbed,
        allowable_stress_range_pa=allowable.stress_range_pa,
        liberal_allowance_applied=allowable.liberal_allowance_applied,
        legs=results,
        governing_leg=governing,
        simplified_criterion_value=criterion_value,
        simplified_criterion_satisfied=criterion_satisfied,
        formal_analysis_required=formal_required,
        edition_basis=EDITION_BASIS,
        notes=tuple(notes),
        review_block=(),
        citations=tuple(wall.citations)
        + _citations("flexibility", "guided_cantilever"),
    )


def pipe_flexibility_screen(
    *,
    outside_diameter_mm: float,
    wall_thickness_mm: float,
    design_pressure_barg: float,
    design_temp_c: float,
    install_temp_c: float,
    leg_lengths_m: Sequence[float],
    anchor_spacing_m: float,
    corrosion_allowance_mm: float,
    mill_tolerance_fraction: float,
    allowable_stress_mpa: float,
    cold_allowable_stress_mpa: float,
    hot_allowable_stress_mpa: float,
    elastic_modulus_gpa: float,
    thermal_expansion_coefficient_per_c: float,
    quality_factor: float,
    weld_strength_factor: float,
    y: float,
    stress_range_factor: float = 1.0,
    mechanical_allowance_mm: float = 0.0,
    sustained_longitudinal_stress_mpa: Optional[float] = None,
    simplified_criterion_constant: Optional[float] = None,
    straight_line_distance_m: Optional[float] = None,
) -> dict:
    """Screening entry point in practical units (mm, barg, C, m, MPa, GPa).

    Thin unit wrapper over :func:`screen_flexibility`; the maths lives there.
    Returns a flat mapping for the Deckhand port, with the edition basis and an
    empty review block when nothing needs an engineer's attention beyond the
    stated notes.
    """
    # Check the raw inputs before arithmetic turns a Boolean into a number.
    positive(
        outside_diameter_mm=outside_diameter_mm,
        wall_thickness_mm=wall_thickness_mm,
        design_pressure_barg=design_pressure_barg,
        elastic_modulus_gpa=elastic_modulus_gpa,
        allowable_stress_mpa=allowable_stress_mpa,
        cold_allowable_stress_mpa=cold_allowable_stress_mpa,
        hot_allowable_stress_mpa=hot_allowable_stress_mpa,
    )
    nonnegative(corrosion_allowance_mm=corrosion_allowance_mm,
                mechanical_allowance_mm=mechanical_allowance_mm)
    if sustained_longitudinal_stress_mpa is not None:
        nonnegative(sustained_longitudinal_stress_mpa=sustained_longitudinal_stress_mpa)
    case = FlexibilityCase(
        outside_diameter_m=outside_diameter_mm / 1000.0,
        nominal_wall_m=wall_thickness_mm / 1000.0,
        corrosion_allowance_m=corrosion_allowance_mm / 1000.0,
        mill_tolerance_fraction=mill_tolerance_fraction,
        design_pressure_pa=design_pressure_barg * 1e5,
        design_temperature_c=design_temp_c,
        install_temperature_c=install_temp_c,
        anchor_spacing_m=anchor_spacing_m,
        leg_lengths_m=_leg_lengths(leg_lengths_m),
        thermal_expansion_coefficient_per_c=thermal_expansion_coefficient_per_c,
        elastic_modulus_pa=elastic_modulus_gpa * 1e9,
        cold_allowable_stress_pa=cold_allowable_stress_mpa * 1e6,
        hot_allowable_stress_pa=hot_allowable_stress_mpa * 1e6,
        stress_range_factor=stress_range_factor,
        allowable_stress_pa=allowable_stress_mpa * 1e6,
        quality_factor=quality_factor,
        weld_strength_factor=weld_strength_factor,
        y=y,
        mechanical_allowance_m=mechanical_allowance_mm / 1000.0,
        sustained_longitudinal_stress_pa=(
            None
            if sustained_longitudinal_stress_mpa is None
            else sustained_longitudinal_stress_mpa * 1e6
        ),
        simplified_criterion_constant=simplified_criterion_constant,
        straight_line_distance_m=straight_line_distance_m,
    )
    r = screen_flexibility(case)
    return {
        "pressure_design_thickness_mm": r.pressure_design_thickness_m * 1000.0,
        "minimum_nominal_thickness_mm": r.minimum_nominal_thickness_m * 1000.0,
        "nominal_wall_adequate": r.nominal_wall_adequate,
        "mawp_barg": None if r.mawp_pa is None else r.mawp_pa / 1e5,
        "free_thermal_growth_mm": r.free_thermal_growth_m * 1000.0,
        "allowable_stress_range_mpa": r.allowable_stress_range_pa / 1e6,
        "liberal_allowance_applied": r.liberal_allowance_applied,
        "legs": [
            {
                "leg_length_m": leg.leg_length_m,
                "required_leg_length_m": leg.required_leg_length_m,
                "bending_stress_range_mpa": leg.bending_stress_range_pa / 1e6,
                "utilisation": leg.utilisation,
                "anchor_force_kn": leg.anchor_force_n / 1000.0,
                "adequate": leg.adequate,
            }
            for leg in r.legs
        ],
        "governing_leg_length_m": r.governing_leg.leg_length_m,
        "governing_utilisation": r.governing_leg.utilisation,
        "simplified_criterion_value": r.simplified_criterion_value,
        "simplified_criterion_satisfied": r.simplified_criterion_satisfied,
        "formal_analysis_required": r.formal_analysis_required,
        "edition_basis": r.edition_basis,
        "notes": list(r.notes),
        "review_block": list(r.review_block),
        "citations": [
            {
                "code_id": c.code_id,
                "publisher": c.publisher,
                "revision": c.revision,
                "section": c.section,
            }
            for c in r.citations
        ],
    }
