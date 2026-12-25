# ABOUTME: Weld fatigue life by EN 1993-1-9, AWS D1.1 and DNV-RP-C203 for one
# ABOUTME: detail and one stress-range histogram, reported side by side.
"""Weld fatigue across codes: detail category, S-N life and Miner damage.

EN 1993-1-9 and AWS D1.1 are evaluated here. DNV-RP-C203 is delegated to
:func:`digitalmodel.fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck`.
Coefficients and their sources are in :mod:`digitalmodel.fatigue.weld_code_data`.

The histogram holds the stress range each code asks for at the detail: nominal
stress in the plate for toe cracking, or stress on the weld throat for the root
and throat-shear details. Stress ranges are in MPa.

A code for which no category or constant is established returns
``NOT_EVALUATED`` with the missing input named. No value is guessed.
"""

from __future__ import annotations

import math
from dataclasses import asdict, dataclass, replace
from typing import Any, Callable, Literal, Sequence

from . import weld_code_data as data
from .weld_classification import (
    WeldDetail,
    c203_class_for_gusset_length,
    classify_weld_detail,
)
from .weld_fatigue_quickcheck import StressBin, weld_fatigue_quickcheck

Detail = Literal[
    "butt_ground_flush", "butt_as_welded", "longitudinal_attachment",
    "transverse_attachment", "cruciform_toe", "root_throat_normal",
    "throat_longitudinal_shear",
]
StressKind = Literal["direct", "shear"]


@dataclass(frozen=True)
class CategoryRef:
    """A detail category with its locator. ``category`` is ``None`` when it is
    not established and must be supplied."""

    category: str | None
    reference: str
    status: str


@dataclass(frozen=True)
class DetailCategories:
    en1993_1_9: CategoryRef
    aws_d11: CategoryRef
    dnv_rp_c203: CategoryRef
    stress_kind: StressKind = "direct"
    en_size_effect: float = 1.0


@dataclass(frozen=True)
class AwsShearCurve:
    """Category F curve, N = (constant / S)**exponent with S in MPa.

    Supply it from the project edition of AWS D1.1; ``source`` records where.
    """

    constant_mpa: float
    exponent: float
    threshold_mpa: float
    source: str

    def __post_init__(self) -> None:
        for name in ("constant_mpa", "exponent", "threshold_mpa"):
            _positive(getattr(self, name), name)
        if not self.source.strip():
            raise ValueError("AwsShearCurve needs a source")


@dataclass(frozen=True)
class CodeFatigueResult:
    """Fatigue result for one code over ``block_years`` of histogram cycles.

    ``life_years`` is ``None`` when no bin causes damage (``infinite_life``) or
    the code is not evaluated.
    """

    code: str
    category: str | None
    status: str
    damage_design_life: float | None
    allowable_damage: float | None
    life_years: float | None
    infinite_life: bool
    endurance_cycles: tuple[float | None, ...]
    reference: str
    notes: tuple[str, ...] = ()

    def to_dict(self) -> dict[str, Any]:
        return asdict(self)


def _positive(value: float, name: str) -> None:
    if not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and > 0")


def en1993_endurance(
    stress_range_mpa: float,
    category: float,
    *,
    stress_kind: StressKind = "direct",
    variable_amplitude: bool = False,
) -> float:
    """Endurance N_R by EN 1993-1-9 clause 7.1; ``inf`` below the limit.

    Direct stress: m = 3 to 5e6 cycles. Constant amplitude then has an infinite
    life at the fatigue limit 0.737 x category; variable amplitude continues at
    m = 5 to the cut-off limit at 1e8 cycles. Shear: m = 5 to 1e8 cycles. Pass
    ``category`` already divided by gamma_Mf for a design curve.
    """
    _positive(stress_range_mpa, "stress_range_mpa")
    _positive(category, "category")
    s, n_c, n_d, n_l = stress_range_mpa, data.EN_N_C, data.EN_N_D, data.EN_N_L
    if stress_kind == "shear":
        cut_off = category * (n_c / n_l) ** (1 / 5)
        return math.inf if s < cut_off else n_c * (category / s) ** 5
    if stress_kind != "direct":
        raise ValueError("stress_kind must be 'direct' or 'shear'")
    cafl = category * (n_c / n_d) ** (1 / 3)
    if s >= cafl:
        return n_c * (category / s) ** 3
    cut_off = cafl * (n_d / n_l) ** (1 / 5)
    if not variable_amplitude or s < cut_off:
        return math.inf
    return n_d * (cafl / s) ** 5


def aws_endurance(
    stress_range_mpa: float,
    category: str,
    *,
    apply_threshold: bool = True,
    shear_curve: AwsShearCurve | None = None,
) -> float:
    """Endurance for an AWS D1.1 category; ``inf`` at or below the threshold."""
    _positive(stress_range_mpa, "stress_range_mpa")
    if category == "F":
        if shear_curve is None:
            raise ValueError("Category F needs an AwsShearCurve (to verify: AWS D1.1)")
        if apply_threshold and stress_range_mpa <= shear_curve.threshold_mpa:
            return math.inf
        return (shear_curve.constant_mpa / stress_range_mpa) ** shear_curve.exponent
    if category not in data.AWS_CATEGORIES:
        raise ValueError(
            f"Unknown AWS category '{category}'. Use one of "
            f"{[*data.AWS_CATEGORIES, 'F']}"
        )
    row = data.AWS_CATEGORIES[category]
    if apply_threshold and stress_range_mpa <= row.threshold_mpa:
        return math.inf
    return row.cf_1e8_ksi3 * 1e8 / (stress_range_mpa / data.KSI_TO_MPA) ** 3


_UNVERIFIED = "not established; supply the category (to verify)"


def _en(category: int | None, locator: str) -> CategoryRef:
    if category is None:
        return CategoryRef(None, f"{data.EN_SOURCE} {locator}", _UNVERIFIED)
    return CategoryRef(str(category), f"{data.EN_SOURCE} {locator}", data.EN_STATUS)


def _aws(category: str | None, locator: str) -> CategoryRef:
    status = (
        _UNVERIFIED if category is None
        else "category checked against AWS D1.1:2000; to verify against the project edition"
    )
    return CategoryRef(category, f"AWS D1.1:2000 {locator}", status)


def _dnv(**detail: Any) -> CategoryRef:
    found = classify_weld_detail(WeldDetail(**detail))
    return CategoryRef(
        found.dnv_class, found.dnv_table,
        f"rule-based classification, confidence {found.confidence}; to verify",
    )


def detail_categories(
    detail: Detail,
    *,
    attachment_length_mm: float | None = None,
    thickness_mm: float | None = None,
) -> DetailCategories:
    """Category of one weld detail in each code, with the table it came from.

    ``attachment_length_mm`` is the length along the stress direction, needed
    for attachments and the cruciform toe. ``thickness_mm`` is needed for butt
    welds and the cruciform toe.
    """
    def need(value: float | None, name: str) -> float:
        if value is None:
            raise ValueError(f"{name} is required for detail '{detail}'")
        _positive(value, name)
        return value

    if detail in ("butt_ground_flush", "butt_as_welded"):
        ks = data.en_butt_size_effect(need(thickness_mm, "thickness_mm"))
        ground = detail == "butt_ground_flush"
        return DetailCategories(
            _en(112, "Table 8.3, detail 1 (NDT)") if ground
            else _en(80, "Table 8.3, detail 11 (convexity <= 20% of width, NDT)"),
            _aws("B", "Table 2.4, CJP splice, ground, NDT") if ground
            else _aws("C", "Table 2.4, CJP splice, reinforcement not removed, NDT"),
            _dnv(description="butt weld", joint_type="butt", ground_flush=ground,
                 inspected=True),
            en_size_effect=ks,
        )
    if detail == "longitudinal_attachment":
        length = need(attachment_length_mm, "attachment_length_mm")
        return DetailCategories(
            _en(data.en_longitudinal_attachment(length), "Table 8.4, detail 1"),
            _aws(data.aws_longitudinal_attachment(length),
                 "Table 2.4, longitudinal loading, transition radius < 50 mm"),
            CategoryRef(c203_class_for_gusset_length(length), "DNV-RP-C203 Appendix A",
                        "class by attachment length; to verify"),
        )
    if detail == "transverse_attachment":
        length = need(attachment_length_mm, "attachment_length_mm")
        return DetailCategories(
            _en(data.en_transverse_attachment(length), "Table 8.4, details 6 to 8"),
            _aws("C", "Table 2.4, toe of transverse stiffener welds"),
            CategoryRef(None, "DNV-RP-C203 Appendix A", _UNVERIFIED),
        )
    if detail == "cruciform_toe":
        length = need(attachment_length_mm, "attachment_length_mm")
        t = need(thickness_mm, "thickness_mm")
        return DetailCategories(
            _en(data.en_cruciform_toe(length, t), "Table 8.5, detail 1"),
            _aws(None, "Table 2.4"),
            _dnv(description="cruciform", joint_type="cruciform"),
        )
    if detail == "root_throat_normal":
        return DetailCategories(
            _en(36, "Table 8.5, detail 3 (36*), stress on the throat by section 5"),
            _aws("F", "Table 2.4, shear stress on throat of fillet welds"),
            _dnv(description="fillet weld root", joint_type="fillet",
                 full_penetration=False),
        )
    if detail == "throat_longitudinal_shear":
        return DetailCategories(
            _en(80, "Table 8.5, detail 8 (m = 5)"),
            _aws("F", "Table 2.4, shear stress on throat of fillet welds"),
            CategoryRef(None, "DNV-RP-C203", _UNVERIFIED),
            stress_kind="shear",
        )
    raise ValueError(f"Unknown detail '{detail}'")


def _result(
    code: str, category: str, bins: Sequence[StressBin],
    endurance: Callable[[float], float], blocks: float, design_life_years: float,
    reference: str, notes: list[str],
) -> CodeFatigueResult:
    lives = [endurance(b.stress_range) for b in bins]
    damage = math.fsum(b.cycles / n for b, n in zip(bins, lives)) * blocks
    return CodeFatigueResult(
        code, category, "PASS" if damage <= 1.0 else "FAIL", damage, 1.0,
        design_life_years / damage if damage > 0 else None, damage == 0,
        tuple(n if math.isfinite(n) else None for n in lives), reference, tuple(notes),
    )


def _skipped(code: str, ref: CategoryRef, reason: str) -> CodeFatigueResult:
    return CodeFatigueResult(
        code, ref.category, "NOT_EVALUATED", None, None, None, False, (),
        ref.reference, (reason,),
    )


def weld_fatigue_comparison(
    histogram: Sequence[StressBin],
    detail: Detail,
    *,
    en_gamma_mf: float,
    en_gamma_ff: float = 1.0,
    attachment_length_mm: float | None = None,
    thickness_mm: float | None = None,
    design_life_years: float = 25.0,
    block_years: float = 1.0,
    dnv_environment: str = "air",
    dnv_design_fatigue_factor: float = 1.0,
    en_category: float | None = None,
    aws_category: str | None = None,
    dnv_class: str | None = None,
    aws_shear_curve: AwsShearCurve | None = None,
) -> dict[str, CodeFatigueResult]:
    """Fatigue damage and life of one detail by EN 1993-1-9, AWS and DNV.

    ``en_gamma_mf`` has no default because it depends on the assessment method
    and the consequence of failure (``weld_code_data.EN_GAMMA_MF``). The three
    category arguments override the table look-up. AWS D1.1 and EN 1993-1-9
    results are in air; only the DNV curve follows ``dnv_environment``.
    """
    bins = list(histogram)
    if not bins:
        raise ValueError("histogram is empty")
    for b in bins:
        _positive(b.stress_range, "stress_range")
        if not math.isfinite(b.cycles) or b.cycles < 0:
            raise ValueError("cycles must be finite and >= 0")
    for name, value in (
        ("en_gamma_mf", en_gamma_mf), ("en_gamma_ff", en_gamma_ff),
        ("design_life_years", design_life_years), ("block_years", block_years),
        ("dnv_design_fatigue_factor", dnv_design_fatigue_factor),
    ):
        _positive(value, name)
    if dnv_design_fatigue_factor < 1.0:
        # Same bound as fatigue.design_fatigue_factor: a factor below 1 would
        # allow Miner damage above 1 to pass.
        raise ValueError("dnv_design_fatigue_factor must be >= 1")
    if thickness_mm is not None:
        _positive(thickness_mm, "thickness_mm")
    bins = [b for b in bins if b.cycles > 0]
    if not bins:
        raise ValueError("histogram has no cycles")

    cats = detail_categories(
        detail, attachment_length_mm=attachment_length_mm, thickness_mm=thickness_mm
    )
    supplied = "supplied by the caller"
    if en_category is not None:
        cats = replace(cats, en1993_1_9=CategoryRef(f"{en_category:g}", supplied, supplied))
    if aws_category is not None:
        cats = replace(cats, aws_d11=CategoryRef(aws_category, supplied, supplied))
    if dnv_class is not None:
        cats = replace(cats, dnv_rp_c203=CategoryRef(dnv_class, supplied, supplied))
    blocks = design_life_years / block_years
    s_max = max(b.stress_range for b in bins)
    out: dict[str, CodeFatigueResult] = {}

    # EN 1993-1-9
    ref = cats.en1993_1_9
    if ref.category is None:
        out["en1993_1_9"] = _skipped("EN 1993-1-9", ref, _UNVERIFIED)
    else:
        strength = float(ref.category) * cats.en_size_effect / en_gamma_mf
        cafl = strength * (data.EN_N_C / data.EN_N_D) ** (1 / 3)
        variable = cats.stress_kind == "direct" and en_gamma_ff * s_max > cafl
        notes = [
            ref.status,
            f"gamma_Mf = {en_gamma_mf:g}, gamma_Ff = {en_gamma_ff:g}, "
            f"k_s = {cats.en_size_effect:.4f} (clauses 7.2.2, A.5)",
            "Stress-range limits of clause 8(1) are not checked.",
        ]
        if cats.stress_kind == "direct" and not variable:
            notes.append("All ranges are within the constant amplitude fatigue limit.")
        out["en1993_1_9"] = _result(
            "EN 1993-1-9", ref.category, bins,
            lambda s: en1993_endurance(
                en_gamma_ff * s, strength, stress_kind=cats.stress_kind,
                variable_amplitude=variable and len(bins) > 1,
            ),
            blocks, design_life_years, ref.reference, notes,
        )

    # AWS D1.1
    ref = cats.aws_d11
    if ref.category is None:
        out["aws_d11"] = _skipped("AWS D1.1", ref, _UNVERIFIED)
    elif ref.category == "F" and aws_shear_curve is None:
        out["aws_d11"] = _skipped(
            "AWS D1.1", ref,
            "Category F constants are not established; supply aws_shear_curve from "
            "the project edition of AWS D1.1 (to verify)",
        )
    else:
        threshold = (
            aws_shear_curve.threshold_mpa
            if ref.category == "F" and aws_shear_curve is not None
            else aws_threshold_mpa(ref.category)
        )
        above = s_max > threshold
        notes = [ref.status, (
            f"Category F curve: {aws_shear_curve.source}"
            if ref.category == "F" and aws_shear_curve is not None
            else f"Constants: {data.AWS_VALUE_SOURCE}. {data.AWS_VALUE_STATUS}"
        )]
        if above and len(bins) > 1:
            notes.append(
                "At least one range exceeds the threshold, so every bin is counted on "
                "the extended sloping line. This is an engineering assumption."
            )
        category = ref.category
        out["aws_d11"] = _result(
            "AWS D1.1", category, bins,
            lambda s: aws_endurance(
                s, category, apply_threshold=not above, shear_curve=aws_shear_curve
            ),
            blocks, design_life_years, ref.reference, notes,
        )

    # DNV-RP-C203, existing engine
    ref = cats.dnv_rp_c203
    if ref.category is None:
        out["dnv_rp_c203"] = _skipped("DNV-RP-C203", ref, _UNVERIFIED)
    else:
        dnv = weld_fatigue_quickcheck(
            bins, ref.category, environment=dnv_environment, thickness_mm=thickness_mm,
            design_life_years=design_life_years, block_years=block_years,
            allowable_damage=1.0 / dnv_design_fatigue_factor,
        )
        out["dnv_rp_c203"] = CodeFatigueResult(
            "DNV-RP-C203", dnv.weld_class, dnv.pass_fail, dnv.total_damage,
            dnv.allowable_damage,
            design_life_years / dnv.total_damage if dnv.total_damage > 0 else None,
            dnv.total_damage == 0,
            tuple(float(n) for n in dnv.bins["allowable_cycles"]), ref.reference,
            (ref.status, f"environment: {dnv_environment}", *dnv.notes),
        )
    return out


def aws_threshold_mpa(category: str) -> float:
    """Constant amplitude threshold of an AWS category with slope 3, in MPa."""
    if category not in data.AWS_CATEGORIES:
        raise ValueError(f"Unknown AWS category '{category}'")
    return data.AWS_CATEGORIES[category].threshold_mpa
