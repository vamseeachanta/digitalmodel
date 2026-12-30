# ABOUTME: Qualitative API 580-style RBI screening — PoF proxy from FFS outputs,
# ABOUTME: CoF category input, 5x5 risk matrix, risk-scaled inspection interval.
"""Risk-based inspection (RBI) screening layer over FFS outputs.

A thin, deterministic, *qualitative* screening in the spirit of API RP 580
(risk-based inspection framework). It is **not** a quantitative API RP 581
implementation: no damage-factor tables, generic failure frequencies, or
consequence-area models are reproduced here. Every band edge and scaling
factor is a **practice parameter** with a documented default in
:class:`RBIParameters` — override them to match an operator's own RBI
procedure. Defaults are engineering-practice values chosen for screening,
not values claimed from API 581.

Pipeline (feeds the risk-prioritization phase of a 7-phase RBI cycle):

1. **PoF proxy category (1-5)** from FFS outputs — the most conservative of
   up to three sub-scores, each banded by parameterized edges:

   * remaining-strength margin ``rsf / rsf_a`` (from the Level-2 FFS result),
   * remaining-life ratio ``remaining_life / reference planned interval``,
   * plus a +1 escalation when the corrosion rate exceeds a "high/active
     corrosion" threshold (trend flag).

2. **CoF category (1-5)** — a direct operator input: consequence class
   ``A``-``E`` (safety / environment / production descriptors) mapped 1-5.
   No consequence modelling is attempted here.

3. **Risk matrix** — 5x5 cell ``(PoF, CoF)`` scored ``PoF * CoF`` and banded
   LOW / MEDIUM / MEDIUM-HIGH / HIGH with a standard symmetric banding
   (configurable edges).

4. **Interval recommendation** — starts from the validated API 510/570/653
   half-life interval in :mod:`digitalmodel.asset_integrity.inspection_planning`
   (reused, not re-implemented) and applies a per-band interval cap. The
   recommendation therefore never exceeds the half-life rule, the code
   maximum interval, or the band cap.

The seven RBI programme phases mirrored in workflow output
(:data:`RBI_PHASES`): define elements -> grouping/baselining -> risk
prioritization -> plan development -> execution -> results analysis ->
programme updating (with a periodic, typically <= 5-yr, review). This module
computes phase 3 and the interval part of phase 4.

:data:`NON_RBI_BASELINE_INTERVALS_YR` carries fixed-calendar baseline
heuristics (subsea pilot-corpus practice values, shown only as the non-RBI
comparison row) — rigid riser 2 yr, catenary 3 yr, touchdown zone 5 yr,
flexibles 3-5 yr.

References: API RP 580 (risk-based inspection — framework only); API 510 /
570 / 653 half-life interval logic via ``inspection_planning``. Code maximum
intervals differ by code and component class, so ``code_max_interval_yr`` is
a parameter (default 10 yr) rather than a hard-coded code citation.
"""

from __future__ import annotations

import math
import re
from collections.abc import Set
from dataclasses import asdict, dataclass, field
from decimal import Decimal, InvalidOperation
from fractions import Fraction
from typing import Any, Mapping, Optional, Sequence

import numpy as np
import pandas as pd

from .inspection_planning import InspectionPlan, plan_inspection
from digitalmodel.common import validate as _v

# 7-phase RBI programme cycle (workflow framing; see module docstring).
RBI_PHASES: tuple[str, ...] = (
    "define elements",
    "grouping and baselining",
    "risk prioritization",
    "plan development",
    "execution",
    "results analysis",
    "programme updating (periodic review)",
)

# Fixed-calendar (non-RBI) baseline interval heuristics [yr] — practice values
# from a subsea RBI pilot corpus, for comparison rows only (not code values).
NON_RBI_BASELINE_INTERVALS_YR: dict[str, tuple[float, float]] = {
    "rigid_riser": (2.0, 2.0),
    "catenary_riser": (3.0, 3.0),
    "touchdown_zone": (5.0, 5.0),
    "flexible_riser": (3.0, 5.0),
}

RISK_BANDS: tuple[str, ...] = ("LOW", "MEDIUM", "MEDIUM-HIGH", "HIGH")

_COF_CLASS_TO_CATEGORY: dict[str, int] = {"A": 1, "B": 2, "C": 3, "D": 4, "E": 5}

# Operator-facing descriptors for the consequence classes (guidance only).
COF_CLASS_DESCRIPTORS: dict[str, str] = {
    "A": "negligible — no injury potential, no release, no production impact",
    "B": "minor — first-aid level, trivial release, brief production upset",
    "C": "moderate — recordable injury, reportable release, partial shutdown",
    "D": "major — serious injury, significant release, extended shutdown",
    "E": "severe — fatality potential, major release, long-term loss",
}


@dataclass(frozen=True)
class RBIParameters:
    """Practice parameters for the qualitative RBI screening.

    All defaults are screening-practice values (documented here, echoed in
    every result's ``basis``), **not** API 581 table values. Band edges are
    descending; a value >= edge[i] lands in category ``i + 1``.

    Attributes:
        rsf_margin_edges: PoF sub-score edges on ``rsf / rsf_a``. Default
            ``(1.10, 1.05, 1.00, 0.90)`` -> categories 1-5 (below the last
            edge is category 5). ``rsf/rsf_a >= 1`` is an FFS pass, so
            category <= 3 means "passes with margin".
        life_ratio_edges: PoF sub-score edges on
            ``remaining_life / reference_interval_yr``. Default
            ``(8.0, 4.0, 2.0, 1.0)`` — a component whose remaining life is
            below one planned interval is category 5.
        reference_interval_yr: planned-interval denominator for the life
            ratio. Default 5.0 yr (typical subsea campaign spacing).
        high_corrosion_rate_mm_yr: corrosion-rate trend flag threshold;
            at/above it the PoF category is escalated by +1 (capped at 5).
            Default 0.25 mm/yr (screening value for "active corrosion").
        risk_band_edges: 5x5 matrix banding on ``score = PoF * CoF``:
            LOW <= edges[0] < MEDIUM <= edges[1] < MEDIUM-HIGH <= edges[2]
            < HIGH. Default ``(4, 9, 15)`` — a standard symmetric banding.
        band_interval_cap_yr: per-band inspection-interval cap [yr] applied
            on top of the API 510/570/653 half-life interval. Default
            LOW 10 / MEDIUM 6 / MEDIUM-HIGH 4 / HIGH 2.
        code_max_interval_yr: code maximum interval passed to
            ``inspection_planning.plan_inspection`` (default 10 yr;
            set per the governing code and component class).
    """

    rsf_margin_edges: tuple[float, float, float, float] = (1.10, 1.05, 1.00, 0.90)
    life_ratio_edges: tuple[float, float, float, float] = (8.0, 4.0, 2.0, 1.0)
    reference_interval_yr: float = 5.0
    high_corrosion_rate_mm_yr: float = 0.25
    risk_band_edges: tuple[int, int, int] = (4, 9, 15)
    band_interval_cap_yr: Mapping[str, float] = field(
        default_factory=lambda: {
            "LOW": 10.0,
            "MEDIUM": 6.0,
            "MEDIUM-HIGH": 4.0,
            "HIGH": 2.0,
        }
    )
    code_max_interval_yr: float = 10.0

    def _cap(self, band: str) -> float:
        if band not in RISK_BANDS or band not in self.band_interval_cap_yr:
            raise ValueError(f"unknown risk band or missing band_interval_cap_yr for {band!r}")
        try:
            return _v.non_negative(f"band_interval_cap_yr[{band}]", self.band_interval_cap_yr[band])
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    def basis_notes(self) -> list[str]:
        """Every parameter default in play, for the result's ``basis``."""
        caps = ", ".join(f"{band}={self._cap(band):g} yr" for band in RISK_BANDS)
        return [
            "qualitative API RP 580-style screening; practice parameters, "
            "not API RP 581 table values",
            f"PoF rsf/rsf_a band edges: {self.rsf_margin_edges}",
            f"PoF remaining-life ratio band edges: {self.life_ratio_edges} "
            f"(reference interval {self.reference_interval_yr:g} yr)",
            "corrosion trend flag: +1 PoF at rate >= "
            f"{self.high_corrosion_rate_mm_yr:g} mm/yr",
            f"risk = PoF x CoF banded LOW/MEDIUM/MEDIUM-HIGH/HIGH at "
            f"{self.risk_band_edges}",
            f"interval = min(API 510/570/653 half-life interval, band cap): {caps}",
            f"code maximum interval parameter: {self.code_max_interval_yr:g} yr",
        ]


@dataclass
class RBIScreeningResult:
    """Per-component RBI screening record (inputs echoed + parameter basis)."""

    component_id: str
    pof_category: int
    cof_category: int
    cof_class: str
    risk_score: int
    risk_band: str
    recommended_interval_yr: float
    half_life_interval_yr: Optional[float]
    code_max_interval_yr: float
    governing: str  # which limit set the interval
    pof_subscores: dict[str, Optional[int]]
    inputs: dict[str, Any]  # every input echoed
    inspection_plan: Optional[InspectionPlan]
    basis: list[str]
    phases: tuple[str, ...] = RBI_PHASES
    # #3279 A36: "SCHEDULED", or "WITHHELD" when the source FFS assessment has
    # unresolved gaps; the interval is then an RBI estimate only.
    scheduling_status: str = "SCHEDULED"
    withheld_reasons: list[str] = field(default_factory=list)
    # #3279 A37: POF_BASIS_TREND_DEMONSTRATED when a corrosion rate was
    # supplied, POF_BASIS_PROVISIONAL_TREND_UNKNOWN when it was omitted (the
    # category then carries no trend contribution); None when constructed
    # directly without a basis.
    pof_basis: Optional[str] = None

    def to_dict(self) -> dict:
        out = asdict(self)
        out["phases"] = list(self.phases)
        return out


def _pof_edges(name: str, edges: Sequence[float]) -> tuple[Fraction, ...]:
    if getattr(edges, "ndim", 1) != 1:
        raise ValueError(f"{name} requires a one-dimensional sequence")
    values = exact_edges(name, edges)
    if len(values) != 4 or values[-1] < 0 or any(a <= b for a, b in zip(values, values[1:])):
        raise ValueError(f"{name} requires four nonnegative strictly descending edges")
    return values


def _band_descending(ratio: Fraction, edges: Sequence[Fraction]) -> int:
    """Compare decimal input ratios without moving equality across an edge."""
    for i, edge in enumerate(edges):
        if ratio >= edge:
            return i + 1
    return len(edges) + 1


def cof_category(consequence_class: str | int) -> tuple[int, str]:
    """Map an operator consequence class (A-E or 1-5) to (category, class).

    A letter A-E (any case, surrounding spaces stripped) or a finite whole
    number 1-5 (Python or NumPy; 3.0 is accepted). A bool, a non-whole or
    non-finite number, None and NA are refused (TypeError or ValueError).
    """
    if isinstance(consequence_class, str):
        cls = consequence_class.strip().upper()
        if cls not in _COF_CLASS_TO_CATEGORY:
            raise ValueError(
                f"consequence class must be A-E or 1-5, got {consequence_class!r}"
            )
        return _COF_CLASS_TO_CATEGORY[cls], cls
    cat = exact_category("consequence category", consequence_class)
    return cat, "ABCDE"[cat - 1]


POF_BASIS_TREND_DEMONSTRATED = "TREND_DEMONSTRATED"
POF_BASIS_PROVISIONAL_TREND_UNKNOWN = "PROVISIONAL_TREND_UNKNOWN"


def pof_basis(subscores: Mapping[str, Optional[int]]) -> str:
    """Basis of a :func:`pof_category` result (#3279 A37).

    ``POF_BASIS_PROVISIONAL_TREND_UNKNOWN`` when the corrosion trend was not
    evaluated (``corrosion_trend_bump`` is None): the category then omits the
    trend contribution and is provisional, not equal to a demonstrated
    below-threshold rate. ``POF_BASIS_TREND_DEMONSTRATED`` otherwise.
    """
    if subscores.get("corrosion_trend_bump") is None:
        return POF_BASIS_PROVISIONAL_TREND_UNKNOWN
    return POF_BASIS_TREND_DEMONSTRATED


def pof_category(
    *,
    rsf: Optional[float] = None,
    rsf_a: Optional[float] = None,
    remaining_life_yr: Optional[float] = None,
    corrosion_rate_mm_yr: Optional[float] = None,
    params: RBIParameters = RBIParameters(),
) -> tuple[int, dict[str, Optional[int]]]:
    """PoF proxy category 1-5 from FFS outputs (most conservative sub-score).

    Returns ``(category, subscores)`` where ``subscores`` records each
    contribution (``None`` when that input was not supplied). At least one of
    the strength-margin or remaining-life inputs is required. Infinite life
    needs an explicit zero corrosion rate. An omitted
    corrosion rate records ``corrosion_trend_bump=None`` (trend unknown, no
    bump applied); a NaN, infinite or negative rate raises ValueError.
    The category is then provisional: :func:`pof_basis` of ``subscores``
    returns ``POF_BASIS_PROVISIONAL_TREND_UNKNOWN`` and
    :func:`screen_component` carries it as ``pof_basis`` (#3279 A37).
    """
    if rsf is not None:
        rsf = exact_value("rsf", rsf)
        if not 0 <= rsf <= 1:
            raise ValueError("rsf must be in [0, 1]")
    if rsf_a is not None:
        rsf_a = exact_value("rsf_a", rsf_a)
        if not 0 < rsf_a <= 1:
            raise ValueError("rsf_a must be in (0, 1]")
    life_edges = _pof_edges("life_ratio_edges", params.life_ratio_edges)
    strength_edges = _pof_edges("rsf_margin_edges", params.rsf_margin_edges)
    if corrosion_rate_mm_yr is not None:
        corrosion_rate_mm_yr = exact_value("corrosion_rate_mm_yr", corrosion_rate_mm_yr)
        if corrosion_rate_mm_yr < 0:
            raise ValueError("corrosion_rate_mm_yr must be nonnegative")
    subscores: dict[str, Optional[int]] = {
        "rsf_margin": None,
        "life_ratio": None,
        "corrosion_trend_bump": None,
    }

    if rsf is not None:
        if rsf_a is None:
            raise ValueError("rsf_a must be positive when rsf is supplied")
        subscores["rsf_margin"] = _band_descending(rsf / rsf_a, strength_edges)

    if remaining_life_yr is not None:
        reference = exact_value("reference_interval_yr", params.reference_interval_yr)
        if reference <= 0:
            raise ValueError("reference_interval_yr must be positive")
        life = _v.real("remaining_life_yr", remaining_life_yr)
        if math.isnan(life) or life < 0 or (math.isinf(life) and corrosion_rate_mm_yr != 0):
            raise ValueError("remaining_life_yr must be nonnegative and finite unless rate is zero")
        subscores["life_ratio"] = 1 if math.isinf(life) else _band_descending(
            exact_value("remaining_life_yr", remaining_life_yr) / reference, life_edges
        )

    base_scores = [s for s in (subscores["rsf_margin"], subscores["life_ratio"]) if s]
    if not base_scores:
        raise ValueError(
            "supply rsf (with rsf_a) and/or remaining_life_yr for a PoF category"
        )
    category = max(base_scores)

    # #3279 A37: an omitted rate leaves the trend unknown (bump recorded as
    # None, not 0); an invalid rate is rejected rather than read as "low".
    bump: Optional[int] = None
    if corrosion_rate_mm_yr is not None:
        threshold = exact_value("high_corrosion_rate_mm_yr", params.high_corrosion_rate_mm_yr)
        if threshold < 0:
            raise ValueError("high_corrosion_rate_mm_yr must be nonnegative")
        bump = int(corrosion_rate_mm_yr >= threshold)
    subscores["corrosion_trend_bump"] = bump
    return min(5, category + (bump or 0)), subscores


def exact_value(name: str, value: object) -> Fraction:
    """Exact value of a finite real scalar, for comparisons and sums.

    Python and NumPy integers, Decimals and Fractions keep their exact value
    (``float()`` would round ``Decimal("4.0000000000000001")`` to 4.0). A
    float is read as its shortest decimal in its own dtype: ``float32(0.1)``
    is 0.1, not the 0.100000001490116... that widening to float64 shows.
    """
    _v.finite(name, value)  # type, NaN, infinity and float-range checks
    scalar = _v._real_scalar(name, value)
    if isinstance(scalar, np.floating):
        return Fraction(Decimal(np.format_float_scientific(scalar, unique=True)))
    if isinstance(scalar, float):
        return Fraction(repr(scalar))
    if isinstance(scalar, np.integer):
        return Fraction(int(scalar))
    try:
        exact = Fraction(scalar)  # int, Decimal, Fraction and other Rationals
    except TypeError:  # another Real type with no exact ratio
        return Fraction(repr(float(scalar)))
    # Fraction(Fraction(np.int64(1), np.int64(10**18))) keeps the int64 parts,
    # so 16 <= that edge computes 16 * 10**18, which wraps past 2**63 - 1.
    return Fraction(int(exact.numerator), int(exact.denominator))


def exact_category(name: str, value: object) -> int:
    """Require a whole category before conversion can round or truncate it."""
    try:
        category = exact_value(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if category.denominator != 1 or not 1 <= category <= 5:
        raise ValueError(f"{name} must be a whole number 1-5, got {value!r}")
    return int(category)


def exact_edges(name: str, edges: object) -> tuple[Fraction, ...]:
    """Read ordered numeric cutoffs without treating bytes or keys as values."""
    if isinstance(edges, (str, bytes, bytearray, Mapping, Set)):
        raise ValueError(f"{name} must be an ordered sequence of numbers")
    # Iterating a DataFrame yields its column labels, not its cells, so a
    # headerless threshold table would supply 0, 1, 2, ... as edges. Refuse
    # any table or array that is not one-dimensional before iterating it.
    if isinstance(edges, pd.DataFrame) or getattr(edges, "ndim", 1) != 1:
        raise ValueError(f"{name} must be a one-dimensional sequence of numbers")
    try:
        return tuple(exact_value(name, edge) for edge in edges)
    except TypeError as exc:
        raise ValueError(f"{name}: {exc}") from exc


def check_risk_band_edges(edges: object) -> tuple[Fraction, Fraction, Fraction]:
    """Three finite, strictly ascending band edges, compared exactly."""
    values = exact_edges("risk_band_edges", edges)
    if len(values) != 3 or not values[0] < values[1] < values[2]:
        raise ValueError(
            f"risk_band_edges must be three finite, strictly ascending values, got {edges!r}"
        )
    return values  # type: ignore[return-value]


def risk_band(
    pof: int, cof: int, params: RBIParameters = RBIParameters()
) -> tuple[int, str]:
    """5x5 matrix cell -> (score = PoF*CoF, band) with symmetric banding."""
    score = exact_category("pof", pof) * exact_category("cof", cof)
    low, med, med_high = check_risk_band_edges(params.risk_band_edges)
    if score <= low:
        return score, "LOW"
    if score <= med:
        return score, "MEDIUM"
    if score <= med_high:
        return score, "MEDIUM-HIGH"
    return score, "HIGH"


def recommend_interval(
    band: str,
    inspection_plan: InspectionPlan,
    params: RBIParameters = RBIParameters(),
) -> tuple[float, str]:
    """Risk-scaled interval = min(half-life-rule interval, band cap).

    ``inspection_plan.next_inspection_interval_years`` already encodes the
    API 510/570/653 rule ``min(remaining_life / 2, code_max)`` — this only
    tightens it by the band cap, so the recommendation can never exceed the
    half-life interval or the code maximum.
    """
    cap = params._cap(band)
    base = _v.non_negative(
        "next_inspection_interval_years", inspection_plan.next_inspection_interval_years
    )
    interval = min(base, cap)
    if inspection_plan.screening_status == "fail" and base <= 0.0:
        return 0.0, "FFS/half-life screening failed — inspect/repair now"
    if cap < base:
        return interval, f"risk-band cap governs ({band}: {cap:g} yr)"
    return interval, "API 510/570/653 half-life / code-max interval governs"


def screen_component(
    component_id: str,
    consequence_class: str | int,
    *,
    current_mm: float,
    required_mm: float,
    corrosion_rate_mm_yr: float | None,
    rsf: Optional[float] = None,
    rsf_a: Optional[float] = None,
    params: RBIParameters = RBIParameters(),
) -> RBIScreeningResult:
    """Full screening for one component from FFS-style condition data.

    Reuses :func:`inspection_planning.plan_inspection` for remaining life and
    the half-life interval, then layers PoF/CoF/risk-band/interval on top.
    """
    if rsf is not None:
        _v.non_negative("rsf", rsf)
    if rsf_a is not None:
        _v.non_negative("rsf_a", rsf_a)
    plan = plan_inspection(
        current_mm=current_mm,
        required_mm=required_mm,
        code_max_interval_years=params.code_max_interval_yr,
        corrosion_rate=corrosion_rate_mm_yr,
    )
    # None remaining life (zero corrosion rate) => effectively unbounded.
    remaining_life = plan.remaining_life_years
    life_for_pof = float("inf") if remaining_life is None else remaining_life
    if remaining_life is not None and remaining_life > 0:
        # Keep the planner's interval. Compare the unrounded wall/rate ratio
        # at PoF edges, e.g. (10.700 - 10.000) / 0.07 is exactly 10 years.
        margin = exact_value("current_mm", current_mm) - exact_value("required_mm", required_mm)
        life_for_pof = margin / exact_value("corrosion_rate_mm_yr", corrosion_rate_mm_yr)

    pof, subscores = pof_category(
        rsf=rsf,
        rsf_a=rsf_a,
        remaining_life_yr=life_for_pof,
        corrosion_rate_mm_yr=corrosion_rate_mm_yr,
        params=params,
    )
    basis_of_pof = pof_basis(subscores)
    cof, cof_class = cof_category(consequence_class)
    score, band = risk_band(pof, cof, params)
    interval, governing = recommend_interval(band, plan, params)

    return RBIScreeningResult(
        component_id=component_id,
        pof_category=pof,
        cof_category=cof,
        cof_class=cof_class,
        risk_score=score,
        risk_band=band,
        recommended_interval_yr=interval,
        half_life_interval_yr=plan.half_life_interval_years,
        code_max_interval_yr=params.code_max_interval_yr,
        governing=governing,
        pof_subscores=subscores,
        inputs={
            "consequence_class": consequence_class,
            "current_mm": current_mm,
            "required_mm": required_mm,
            "corrosion_rate_mm_yr": corrosion_rate_mm_yr,
            "rsf": rsf,
            "rsf_a": rsf_a,
            "remaining_life_yr": remaining_life,
        },
        inspection_plan=plan,
        basis=params.basis_notes() + (
            ["PoF category provisional: corrosion rate not supplied, corrosion "
             "trend unknown and not included in the category"]
            if basis_of_pof == POF_BASIS_PROVISIONAL_TREND_UNKNOWN else []
        ),
        pof_basis=basis_of_pof,
    )


def screen_ffs_result(
    result: Any,
    consequence_class: str | int,
    *,
    corrosion_rate_in_per_yr: Optional[float] = None,
    params: RBIParameters = RBIParameters(),
) -> RBIScreeningResult:
    """Screen a :class:`~.assessment.ffs_coordinator.FFSAssessmentResult`.

    Uses the coordinator's inch-based fields (converted to mm). An explicit
    rate overrides the assessment. Otherwise a recorded rate is retained and
    checked against ``remaining_life_yr``. Only a finite projection without a
    recorded rate supports back-calculation; unbounded life requires explicit
    zero-rate evidence. An unknown or conflicting projection raises ValueError.

    The source disposition is carried (#3279 A36): a missing or unrecognised
    ``verdict`` / ``sufficiency_status`` / ``applicability`` record, an
    ``ESCALATE`` verdict or a not-ok applicability record raises ValueError.
    A non-passing verdict (RE_RATE/REPAIR/REPLACE) or insufficient
    measurements return ``scheduling_status="WITHHELD"`` with the reasons; the
    interval is then an RBI estimate only and must not be used for scheduling.
    """
    withheld = _source_gaps(result)
    mm = Fraction("25.4")
    current_in = _v.positive("t_measured_min_in", result.t_measured_min_in)
    required_in = _v.positive("t_min_in", result.t_min_in)
    current_mm = exact_value("t_measured_min_in", result.t_measured_min_in) * mm
    required_mm = exact_value("t_min_in", result.t_min_in) * mm
    allowance_mm = current_mm - required_mm

    if corrosion_rate_in_per_yr is not None:
        try:
            rate_mm_yr = _v.non_negative("corrosion_rate_in_per_yr", corrosion_rate_in_per_yr) * mm
        except (TypeError, ValueError) as exc:
            raise ValueError("corrosion_rate_in_per_yr must be a finite non-negative rate") from exc
    else:
        try:
            life = _v.real("remaining_life_yr", result.remaining_life_yr)
        except (TypeError, ValueError) as exc:
            raise ValueError("remaining_life_yr must be known and expressed in years") from exc
        if math.isnan(life) or life < 0.0:
            raise ValueError("remaining_life_yr is unknown or invalid; supply a corrosion rate")
        decision = getattr(result, "decision", None)
        rate_record = decision if isinstance(decision, Mapping) else {}
        recorded_rate = rate_record.get("corrosion_rate_in_per_yr")
        if recorded_rate is not None:
            try:
                recorded_rate = _v.real("recorded corrosion rate", recorded_rate)
            except (TypeError, ValueError) as exc:
                raise ValueError("recorded corrosion rate must be finite and non-negative") from exc
            if not math.isfinite(recorded_rate) or recorded_rate < 0.0:
                raise ValueError(
                    "recorded corrosion rate must be finite and non-negative for remaining_life_yr"
                )
        if allowance_mm <= 0.0 and life == 0.0:
            # Wall thickness alone establishes zero interval, but cannot establish a rate.
            rate_mm_yr = None if recorded_rate is None else recorded_rate * mm
        elif allowance_mm > 0.0 and life == math.inf:
            if recorded_rate != 0.0:
                raise ValueError("unbounded remaining_life_yr requires an explicit zero corrosion rate")
            rate_mm_yr = 0.0
        elif allowance_mm > 0.0 and life > 0.0:
            if "corrosion_rate_in_per_yr" in rate_record:
                if recorded_rate is None or recorded_rate == 0.0:
                    raise ValueError("finite positive life requires a finite positive corrosion rate")
                projected_life = (current_in - required_in) / recorded_rate
                # Compare in the FFS equation's inch units; allow float roundoff.
                # The recorded rate, rather than this comparison, governs screening.
                if not math.isfinite(projected_life) or not math.isclose(life, projected_life):
                    raise ValueError("remaining_life_yr conflicts with recorded corrosion rate")
                rate_mm_yr = recorded_rate * mm
            else:
                rate_mm_yr = allowance_mm / exact_value("remaining_life_yr", result.remaining_life_yr)
            if float(rate_mm_yr) == 0.0:
                raise ValueError("remaining_life_yr implies an unrepresentable positive rate")
        else:
            raise ValueError("remaining_life_yr is inconsistent with the remaining wall allowance")

    screened = screen_component(
        component_id=str(result.component_id),
        consequence_class=consequence_class,
        current_mm=current_mm,
        required_mm=required_mm,
        corrosion_rate_mm_yr=rate_mm_yr,
        rsf=exact_value("rsf", result.rsf),
        rsf_a=exact_value("rsf_a", result.rsf_a),
        params=params,
    )
    # Keep the FFS record's numeric fields serializable after exact comparisons.
    for key in ("current_mm", "required_mm", "corrosion_rate_mm_yr", "rsf", "rsf_a"):
        if screened.inputs[key] is not None:
            screened.inputs[key] = float(screened.inputs[key])
    screened.inputs["source_verdict"] = result.verdict
    screened.inputs["source_sufficiency_status"] = result.sufficiency_status
    if withheld:
        screened.scheduling_status = "WITHHELD"
        screened.withheld_reasons = withheld
        screened.governing = (
            "WITHHELD: " + "; ".join(withheld)
            + f" — RBI estimate only, resolve before scheduling ({screened.governing})"
        )
    return screened


_SOURCE_VERDICTS = {"ACCEPT", "MONITOR", "RE_RATE", "REPAIR", "REPLACE", "ESCALATE"}
_PASSING_VERDICTS = {"ACCEPT", "MONITOR"}
_SUFFICIENCY_STATUSES = {"SUFFICIENT", "TAKE_MORE", "ESCALATE"}


def _source_gaps(result: Any) -> list[str]:
    """Validate the source FFS disposition; return reasons to withhold scheduling."""
    verdict = getattr(result, "verdict", None)
    if verdict not in _SOURCE_VERDICTS:
        raise ValueError(
            f"source FFS verdict must be one of {sorted(_SOURCE_VERDICTS)}, got {verdict!r}"
        )
    if verdict == "ESCALATE":
        raise ValueError(
            "source FFS verdict ESCALATE is not an eligible basis for RBI screening"
        )
    sufficiency = getattr(result, "sufficiency_status", None)
    if sufficiency not in _SUFFICIENCY_STATUSES:
        raise ValueError(
            f"source sufficiency_status must be one of {sorted(_SUFFICIENCY_STATUSES)}, "
            f"got {sufficiency!r}"
        )
    applicability = getattr(result, "applicability", None)
    if isinstance(applicability, Mapping):
        ok, flags = applicability.get("ok"), applicability.get("flags") or []
    elif applicability is not None and hasattr(applicability, "ok"):
        ok, flags = applicability.ok, list(getattr(applicability, "flags", []) or [])
    else:
        raise ValueError("source FFS applicability record is missing; applicability unknown")
    if ok is not True or flags:
        raise ValueError(
            f"source FFS applicability is not established (ok={ok!r}, flags={flags}); "
            "not an eligible basis for RBI screening"
        )
    gaps = []
    if verdict not in _PASSING_VERDICTS:
        gaps.append(f"source FFS verdict {verdict}")
    if sufficiency != "SUFFICIENT":
        gaps.append(f"source measurement sufficiency {sufficiency}")
    return gaps


_REGISTER_MEASURES = ("measured_avg_wt_mm", "min_required_wt_mm", "corrosion_rate_mm_per_year")
# Plain decimal text as written in a CSV register; no "nan", "inf", "True" or "1_0".
_DECIMAL_TEXT = re.compile(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?")


def _register_measure(name: str, value: object) -> Fraction:
    """Keep decimal CSV values exact until the screening comparisons."""
    if isinstance(value, str) and _DECIMAL_TEXT.fullmatch(value.strip()):
        try:
            value = Decimal(value.strip())
        except InvalidOperation as exc:
            raise ValueError(f"{name} is outside the decimal range") from exc
    number = _v.finite(name, value)
    if number == 0 and value != 0:
        raise ValueError(f"{name} is too small to represent")
    return exact_value(name, value)


def _check_columns(frame: pd.DataFrame, name: str, required: tuple[str, ...],
                   optional: tuple[str, ...] = ()) -> None:
    if not isinstance(frame, pd.DataFrame) or frame.empty:
        raise ValueError(f"{name} has no rows")
    missing = sorted(set(required) - set(frame.columns))
    if missing:
        raise ValueError(f"{name} missing columns {missing}")
    repeated = sorted(set(frame.columns[frame.columns.duplicated()]) & set(required + optional))
    if repeated:
        raise ValueError(f"{name} repeats columns {repeated}")


def rbi_rank_register(
    register_df: pd.DataFrame,
    *,
    cof_by_joint: Optional[Mapping[str, str | int]] = None,
    default_cof: str | int | None = None,
    params: RBIParameters = RBIParameters(),
) -> pd.DataFrame:
    """Rank an inspection register (one row per scan) by RBI screening.

    Expects the GML results-register schema: ``component``, ``joint_id``,
    ``measured_avg_wt_mm``, ``min_required_wt_mm``,
    ``corrosion_rate_mm_per_year`` (``scan_location`` echoed when present).
    ``cof_by_joint`` maps joint_id -> consequence class (A-E or 1-5). Joints
    not in the map use ``default_cof`` only when it is supplied explicitly,
    and those rows are marked ``cof_basis="ASSUMED_DEFAULT"`` (mapped rows are
    ``"MAPPED"``); without a default an unmapped joint raises ValueError
    (#3279 A38).

    Accepted measurements: real scalars (NumPy integers and floats included)
    or plain decimal text such as ``"21.52"`` from ``read_csv(dtype=str)``.
    Bools, NaN, None, blank or malformed text, datetimes, timedeltas and
    complex values are refused, and so is a register that repeats any of the
    columns read here.

    Returns one row per input row with PoF/CoF/risk band/recommended
    interval, sorted most-critical first (risk score desc, remaining life
    asc). This is the "risk prioritization" phase-3 feed of the RBI cycle.
    """
    _check_columns(register_df, "register", ("joint_id", *_REGISTER_MEASURES),
                   ("component", "scan_location"))
    ids = register_df["joint_id"].astype("string").str.strip().str.lower()
    if ids.isna().any() or ids.isin(["", "nan", "none"]).any():
        raise ValueError("register requires a joint_id for each scan")
    cof_by_joint = cof_by_joint or {}
    if default_cof is None:
        unmapped = sorted(
            {str(j) for j in register_df["joint_id"]} - set(cof_by_joint)
        )
        if unmapped:
            raise ValueError(
                f"no consequence class mapped for joints {unmapped}; supply "
                "cof_by_joint or an explicit default_cof (recorded as assumed)"
            )
    rows: list[dict[str, Any]] = []
    # iterrows widens integer IDs to float in a mixed numeric register.
    for rec in register_df.to_dict("records"):
        joint = str(rec["joint_id"])
        mapped = joint in cof_by_joint
        current, required, rate = (_register_measure(n, rec[n]) for n in _REGISTER_MEASURES)
        res = screen_component(
            component_id=joint,
            consequence_class=cof_by_joint[joint] if mapped else default_cof,
            current_mm=current,
            required_mm=required,
            corrosion_rate_mm_yr=rate,
            params=params,
        )
        rows.append(
            {
                "component": rec.get("component"),
                "joint_id": joint,
                "scan_location": rec.get("scan_location"),
                "remaining_life_yr": res.inputs["remaining_life_yr"],
                "corrosion_rate_mm_yr": float(rate),
                "pof_category": res.pof_category,
                "cof_category": res.cof_category,
                "cof_class": res.cof_class,
                "cof_basis": "MAPPED" if mapped else "ASSUMED_DEFAULT",
                "risk_score": res.risk_score,
                "risk_band": res.risk_band,
                "half_life_interval_yr": res.half_life_interval_yr,
                "recommended_interval_yr": res.recommended_interval_yr,
                "governing": res.governing,
            }
        )
    out = pd.DataFrame(rows)
    return out.sort_values(
        ["risk_score", "remaining_life_yr"],
        ascending=[False, True],
        kind="mergesort",
    ).reset_index(drop=True)


def summarize_ranking(ranked_df: pd.DataFrame) -> dict[str, Any]:
    """Counts per risk band + programme-level rollup (phase-3 output).

    Returns band counts (all four bands always present), PoF distribution,
    the fleet-minimum recommended interval, and the 7-phase framing so the
    summary drops straight into an RBI programme document.

    Raises ValueError when a row lacks a joint identifier, a known risk band, or
    a finite nonnegative interval, or when a score cannot be the product of
    the supplied categories (#2334). Numbers may be real scalars or numeric text; bools,
    datetimes, timedeltas and complex values are refused.
    """
    required = ("joint_id", "risk_band", "recommended_interval_yr", "risk_score", "pof_category")
    _check_columns(ranked_df, "ranking", required, ("cof_category",))
    ids = ranked_df["joint_id"].astype("string").str.strip().str.lower()
    bad = ids.isna() | ids.isin(["", "nan", "none"]) | ~ranked_df["risk_band"].isin(RISK_BANDS)
    # Scores come from a 5 x 5 matrix. Even without the optional CoF column,
    # a score must be the PoF times a whole consequence category from 1 to 5.
    rows = []
    columns = ["pof_category", "risk_score", "recommended_interval_yr"]
    if "cof_category" in ranked_df:
        columns.append("cof_category")
    for i, row in enumerate(ranked_df[columns].itertuples(index=False, name=None)):
        try:
            pof, score, interval, *given_cof = (
                _register_measure(name, value) for name, value in zip(columns, row)
            )
            category = exact_category("pof_category", pof)
            cof = exact_category("cof_category", score / category)
            if interval < 0 or (given_cof and given_cof[0] != cof):
                bad.iloc[i] = True
            rows.append((category, int(score), float(interval)))
        except (TypeError, ValueError):
            bad.iloc[i] = True
    if bad.any():
        raise ValueError(f"ranking has no rows or invalid rows: {list(ranked_df.index[bad])}")
    numbers = pd.DataFrame(rows, columns=["pof_category", "risk_score", "recommended_interval_yr"])
    scores = numbers["risk_score"]
    intervals = numbers["recommended_interval_yr"]
    band_counts = {band: 0 for band in RISK_BANDS}
    for band, n in ranked_df["risk_band"].value_counts().items():
        band_counts[str(band)] = int(n)
    pof_counts = {
        int(k): int(v)
        for k, v in sorted(numbers["pof_category"].value_counts().items())
    }
    return {
        "n_rows": int(len(ranked_df)),
        "band_counts": band_counts,
        "pof_counts": pof_counts,
        "min_recommended_interval_yr": float(intervals.min()),
        "max_risk_score": int(scores.max()),
        "most_critical": ranked_df.iloc[scores.argmax()][["joint_id", "risk_band"]].to_dict(),
        "rbi_phases": list(RBI_PHASES),
        "phase": "risk prioritization",
    }
