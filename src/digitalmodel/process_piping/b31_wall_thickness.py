"""Straight pipe under internal pressure: required wall by four ASME B31 codes.

One engine for a side-by-side screen of the same pipe under ASME B31.1 (power
piping), B31.3 (process piping, through ``pressure_thickness``), B31.4 (liquid
pipelines) and B31.8 (gas pipelines). SI inputs: Pa, m, dimensionless factors.

Implemented equation forms (commonly published; no edition of B31.1, B31.4 or
B31.8 was checked for this module, see basis/wikis/asme-b31-*.md):

- B31.1: tm = P D / (2 (S E W + P y)) + A; ordered wall tm / (1 - mill).
- B31.3: t = P D / (2 (S E W + P Y)); tm = t + c; ordered wall tm / (1 - mill).
- B31.4: t = P D / (2 S), S = F E SMYS; tn = t + A. No mill tolerance deduction.
- B31.8: t = P D / (2 SMYS F E T); tn = t + A. No mill tolerance deduction.

The caller supplies every allowable stress, design, joint, weld strength and
temperature derating factor. No material tables or location-class tables are
built in. Allowable stresses for B31.1 and B31.3 are refused above their
tensile-strength basis (SMTS/3.5 and SMTS/3), which a tabulated value cannot
exceed; this catches yield or tensile strength entered as S.

Scope: positive internal gauge pressure on straight pipe only. No external
pressure, bends, branches, sustained or occasional loads, or fatigue.
"""

from dataclasses import dataclass, fields, replace
from typing import Optional

from digitalmodel.citations.schema import Citation
from digitalmodel.common.limits import within_limit
from ._basis import as_python, citations, nonnegative, positive
from .pressure import PressureDesign, pressure_thickness

# Upper limits used only for refusal of inconsistent input.
B31_1_TENSILE_DIVISOR = 3.5
B31_3_TENSILE_DIVISOR = 3.0
B31_4_MAX_DESIGN_FACTOR = 0.72
B31_8_MAX_DESIGN_FACTOR = 0.80
SPECIAL_CONSIDERATION_RATIO = 0.385


@dataclass(frozen=True)
class PowerPiping:
    """ASME B31.1 inputs. S at design temperature from the code stress table.

    Where the tabulated value for welded pipe already includes the joint
    efficiency, supply joint_efficiency = 1.
    """

    allowable_stress_pa: float
    joint_efficiency: float
    weld_strength_factor: float
    y: float


@dataclass(frozen=True)
class ProcessPiping:
    """ASME B31.3 inputs, passed to ``pressure_thickness``."""

    allowable_stress_pa: float
    quality_factor: float
    weld_strength_factor: float
    y: float


@dataclass(frozen=True)
class LiquidPipeline:
    """ASME B31.4 inputs: design factor F and longitudinal joint factor E."""

    design_factor: float
    joint_factor: float


@dataclass(frozen=True)
class GasPipeline:
    """ASME B31.8 inputs: design factor F (location class), joint factor E and
    temperature derating factor T, all read by the caller from the code."""

    design_factor: float
    joint_factor: float
    temperature_derating_factor: float


@dataclass(frozen=True)
class B31WallCase:
    """One pipe, compared under every code block that is supplied.

    corrosion_allowance_m is the allowance A (or c) added to the pressure
    design thickness by every code. mill_tolerance_fraction is the negative
    wall tolerance of the ordered pipe; B31.1 and B31.3 deduct it, B31.4 and
    B31.8 as implemented here use the nominal wall without deduction.
    smts_pa is required with B31.1 or B31.3, smys_pa with B31.4 or B31.8.
    """

    pressure_pa: float
    outside_diameter_m: float
    corrosion_allowance_m: float
    mill_tolerance_fraction: float
    smys_pa: Optional[float] = None
    smts_pa: Optional[float] = None
    b31_1: Optional[PowerPiping] = None
    b31_3: Optional[ProcessPiping] = None
    b31_4: Optional[LiquidPipeline] = None
    b31_8: Optional[GasPipeline] = None


@dataclass(frozen=True)
class CodeThickness:
    code: str
    pressure_design_thickness_m: float
    minimum_thickness_m: float
    nominal_thickness_m: float
    mill_tolerance_applied: bool
    stress_basis_pa: float
    stress_basis: str
    citations: tuple[Citation, ...]


@dataclass(frozen=True)
class B31Comparison:
    results: tuple[CodeThickness, ...]
    governing_code: str
    governing_nominal_thickness_m: float
    thinnest_nominal_thickness_m: float


DIFFERENCES = (
    "Allowable stress: B31.1 and B31.3 use a tabulated allowable stress S at "
    "design temperature (tensile basis SMTS/3.5 and SMTS/3 respectively); "
    "B31.4 and B31.8 use SMYS times a design factor F.",
    "Location and design factor: B31.8 F depends on location class; B31.4 F "
    "is a single pipeline value.",
    "Temperature: B31.1 and B31.3 derate through S at temperature; B31.8 "
    "applies the factor T; B31.4 has no derating factor in this equation.",
    "Mill tolerance: B31.1 and B31.3 add the negative wall tolerance to the "
    "ordered wall; B31.4 and B31.8 as implemented use nominal wall.",
    "Joint efficiency: each code has its own weld joint factor for the same "
    "pipe, and B31.1 and B31.3 add a weld strength reduction factor W; B31.1 "
    "and B31.3 also add the term P y to the denominator.",
)


def _unit(name: str, value: float) -> None:
    positive(**{name: value})
    if value > 1:
        raise ValueError(f"{name} must be <= 1")


def _y(name: str, value: float) -> None:
    nonnegative(**{name: value})
    if value > 1:
        raise ValueError(f"{name} must be <= 1")


def _ordered(minimum: float, mill: float) -> float:
    return minimum / (1 - mill)


def _check_wall(code: str, nominal: float, d: float) -> None:
    if within_limit(d / 6, nominal):
        raise ValueError(
            f"{code}: ordered wall >= D/6 is outside this thin-wall screen; "
            "check pressure_pa, outside_diameter_m and corrosion_allowance_m"
        )


def _b31_1(case: B31WallCase, c: PowerPiping) -> CodeThickness:
    positive(**{"b31_1.allowable_stress_pa": c.allowable_stress_pa})
    _unit("b31_1.joint_efficiency", c.joint_efficiency)
    _unit("b31_1.weld_strength_factor", c.weld_strength_factor)
    _y("b31_1.y", c.y)
    if case.smts_pa is None:
        raise ValueError("smts_pa is required for B31.1")
    if not within_limit(c.allowable_stress_pa, case.smts_pa / B31_1_TENSILE_DIVISOR):
        raise ValueError("b31_1.allowable_stress_pa exceeds SMTS/3.5")
    p, d = case.pressure_pa, case.outside_diameter_m
    sew = c.allowable_stress_pa * c.joint_efficiency * c.weld_strength_factor
    if not within_limit(
        p / (c.allowable_stress_pa * c.joint_efficiency), SPECIAL_CONSIDERATION_RATIO
    ):
        raise ValueError(
            "pressure_pa: B31.1 P/(SE) > 0.385 requires special consideration"
        )
    t = p * d / (2 * (sew + p * c.y))
    minimum = t + case.corrosion_allowance_m
    nominal = _ordered(minimum, case.mill_tolerance_fraction)
    _check_wall("B31.1", nominal, d)
    return CodeThickness(
        "ASME B31.1", t, minimum, nominal, True, sew,
        "S E W: tabulated allowable stress at design temperature",
        citations("b31_1"),
    )


def _b31_3(case: B31WallCase, c: ProcessPiping) -> CodeThickness:
    positive(**{"b31_3.allowable_stress_pa": c.allowable_stress_pa})
    _unit("b31_3.quality_factor", c.quality_factor)
    _unit("b31_3.weld_strength_factor", c.weld_strength_factor)
    _y("b31_3.y", c.y)
    if case.smts_pa is None:
        raise ValueError("smts_pa is required for B31.3")
    if not within_limit(c.allowable_stress_pa, case.smts_pa / B31_3_TENSILE_DIVISOR):
        raise ValueError("b31_3.allowable_stress_pa exceeds SMTS/3")
    r = pressure_thickness(
        PressureDesign(
            pressure_pa=case.pressure_pa,
            outside_diameter_m=case.outside_diameter_m,
            allowable_stress_pa=c.allowable_stress_pa,
            quality_factor=c.quality_factor,
            weld_strength_factor=c.weld_strength_factor,
            y=c.y,
            corrosion_allowance_m=case.corrosion_allowance_m,
            mechanical_allowance_m=0.0,
            mill_tolerance_fraction=case.mill_tolerance_fraction,
        )
    )
    sew = c.allowable_stress_pa * c.quality_factor * c.weld_strength_factor
    return CodeThickness(
        "ASME B31.3", r.pressure_thickness_m, r.minimum_finished_thickness_m,
        r.minimum_nominal_thickness_m, True, sew,
        "S E W: tabulated allowable stress at design temperature",
        r.citations,
    )


def _smys(case: B31WallCase, code: str) -> float:
    if case.smys_pa is None:
        raise ValueError(f"smys_pa is required for {code}")
    return case.smys_pa


def _b31_4(case: B31WallCase, c: LiquidPipeline) -> CodeThickness:
    smys = _smys(case, "B31.4")
    _unit("b31_4.joint_factor", c.joint_factor)
    positive(**{"b31_4.design_factor": c.design_factor})
    if c.design_factor > B31_4_MAX_DESIGN_FACTOR:
        raise ValueError("b31_4.design_factor must be <= 0.72")
    s = c.design_factor * c.joint_factor * smys
    d = case.outside_diameter_m
    t = case.pressure_pa * d / (2 * s)
    nominal = t + case.corrosion_allowance_m
    _check_wall("B31.4", nominal, d)
    return CodeThickness(
        "ASME B31.4", t, nominal, nominal, False, s,
        "F E SMYS: design factor times joint factor times SMYS",
        citations("b31_4"),
    )


def _b31_8(case: B31WallCase, c: GasPipeline) -> CodeThickness:
    smys = _smys(case, "B31.8")
    _unit("b31_8.joint_factor", c.joint_factor)
    _unit("b31_8.temperature_derating_factor", c.temperature_derating_factor)
    positive(**{"b31_8.design_factor": c.design_factor})
    if c.design_factor > B31_8_MAX_DESIGN_FACTOR:
        raise ValueError("b31_8.design_factor must be <= 0.80")
    s = smys * c.design_factor * c.joint_factor * c.temperature_derating_factor
    d = case.outside_diameter_m
    t = case.pressure_pa * d / (2 * s)
    nominal = t + case.corrosion_allowance_m
    _check_wall("B31.8", nominal, d)
    return CodeThickness(
        "ASME B31.8", t, nominal, nominal, False, s,
        "SMYS F E T: SMYS times design, joint and temperature derating factors",
        citations("b31_8"),
    )


def compare_b31_wall_thickness(case: B31WallCase) -> B31Comparison:
    """Required pressure-design and nominal wall for each supplied code block.

    Results are in the order B31.1, B31.3, B31.4, B31.8. The governing code
    is the one with the largest nominal wall (first in that order on a tie).
    Any refused code block refuses the whole comparison.

    Raises:
        ValueError: naming the input, prefixed with its code block where it
            belongs to one (for example ``b31_8.design_factor``).
    """
    positive(
        pressure_pa=case.pressure_pa,
        outside_diameter_m=case.outside_diameter_m,
    )
    nonnegative(
        corrosion_allowance_m=case.corrosion_allowance_m,
        mill_tolerance_fraction=case.mill_tolerance_fraction,
    )
    if case.mill_tolerance_fraction >= 1:
        raise ValueError("mill_tolerance_fraction must be < 1")
    if case.smts_pa is not None:
        positive(smts_pa=case.smts_pa)
    if case.smys_pa is not None:
        positive(smys_pa=case.smys_pa)
        if case.smts_pa is not None and case.smys_pa > case.smts_pa:
            raise ValueError("smys_pa: SMYS must not exceed SMTS")
    steps = (
        ("b31_1", case.b31_1, PowerPiping, _b31_1),
        ("b31_3", case.b31_3, ProcessPiping, _b31_3),
        ("b31_4", case.b31_4, LiquidPipeline, _b31_4),
        ("b31_8", case.b31_8, GasPipeline, _b31_8),
    )
    for name, block, kind, _ in steps:
        if block is not None and not isinstance(block, kind):
            raise ValueError(f"{name} must be a {kind.__name__} or None, not {type(block).__name__}")
    # Convert fixed-width scalars before any code path multiplies factors.
    def native(record):
        return replace(record, **{f.name: as_python(getattr(record, f.name)) for f in fields(record)})

    case = native(case)
    results = tuple(fn(case, native(block)) for _, block, _, fn in steps if block is not None)
    for result in results:
        positive(stress_basis_pa=result.stress_basis_pa,
                 pressure_design_thickness_m=result.pressure_design_thickness_m,
                 nominal_thickness_m=result.nominal_thickness_m)
    if not results:
        raise ValueError("supply at least one code block")
    governing = max(results, key=lambda r: r.nominal_thickness_m)
    return B31Comparison(
        results,
        governing.code,
        governing.nominal_thickness_m,
        min(r.nominal_thickness_m for r in results),
    )
