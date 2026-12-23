# ABOUTME: API 570 piping screen: short/long-term corrosion rates, B31.3 t-min
# ABOUTME: with unknown material, remaining life and next inspection date (#5910).
"""API 570 piping: corrosion rates, t-min, remaining life, next inspection date.

Four steps, each reported with its basis:

1. Corrosion rates from dated thickness readings at one location (CML)::

       LT = (t_initial  - t_actual) / years(initial  -> actual)
       ST = (t_previous - t_actual) / years(previous -> actual)

   API 570 4th ed. (2016) 7.1.1. The governing rate is the larger of the two.
   The readings are never pooled into one average or regression rate, so a
   short-term spike cannot be hidden by a long, slow history. A lower rate can
   only be used by a person (API 570 7.1.1 leaves the choice to the inspector
   with a corrosion specialist); this screen does not offer that choice.

2. Piping t-min (ASME B31.3-2024)::

       t     = P D / (2 (S E W + P Y))         304.1.2(a), eq. (3a)
       t_m   = t + c                           304.1.1, eq. (2)
       t_min = max(t_m, structural minimum)    API 570 7.1.1 t_required

   computed by :func:`digitalmodel.process_piping.pressure.pressure_thickness`
   with no mill tolerance (a measured wall is an actual wall). With unknown
   material, every stated candidate is evaluated and the one with the lowest
   S x E governs; the result names it and says the material is unknown.

3. Remaining life and interval through
   :func:`digitalmodel.asset_integrity.inspection_planning.plan_inspection`:
   ``RL = (t_actual - t_min) / rate``; interval ``min(RL / 2, code maximum)``
   (API 570 4th ed. 6.3.3 and Table 2).

4. Next inspection date = date of the last reading + interval (whole days,
   rounded down).

Only values and clause numbers are cited, never standard text. Values that are
not confirmed against the standard in hand are labelled "assumed".
"""

from __future__ import annotations

import datetime as _dt
import math
from dataclasses import dataclass, field
from typing import Any

from digitalmodel.asset_integrity.inspection_planning import (
    next_inspection_date,
    plan_inspection,
)
from digitalmodel.common.limits import within_limit
from digitalmodel.process_piping.pressure import PressureDesign, pressure_thickness

DAYS_PER_YEAR = 365.25
NOTICE = "Screening result. Verify with a qualified engineer before use."
TOOL_NAME = "api570_piping_inspection"

EDITION_BASIS = (
    "API 570 4th ed. (2016) with addenda: 7.1.1 corrosion rates and remaining "
    "life; 6.3.3 and Table 2 thickness-measurement interval. ASME B31.3-2024: "
    "304.1.1 eq. (2), 304.1.2(a) eq. (3a), 304.1.2(b), Table 304.1.1-1 (Y), "
    "302.3.5(e) (W), 302.3.2 (allowable stress basis), Table A-1/A-1A (S, E). "
    "API 570 clause numbers are assumed for the 4th edition; confirm against "
    "the edition in use."
)

METHOD_REFERENCES = (
    "API 570 4th ed. 7.1.1: LT and ST corrosion rates, remaining life",
    "API 570 4th ed. 6.3.3, Table 2: interval <= half remaining life, <= class maximum",
    "ASME B31.3-2024 304.1.2(a) eq. (3a): t = PD/(2(SEW + PY))",
    "ASME B31.3-2024 304.1.1 eq. (2): t_m = t + c",
    "ASME B31.3-2024 304.1.2(b): screen limited to t < D/6 and P/(SE) <= 0.385",
)

#: API 570 4th ed. Table 2, maximum thickness-measurement interval in years.
#: Values only; assumed, confirm against the edition in use.
CLASS_MAX_INTERVAL_YEARS: dict[str, float] = {
    "1": 5.0,
    "2": 10.0,
    "3": 10.0,
    "injection_point": 3.0,
}

#: Defaults stated by this screen, each with the limit beyond which it is refused.
DEFAULT_Y = 0.4  # B31.3 Table 304.1.1-1, ferritic and austenitic steels
DEFAULT_Y_MAX_TEMPERATURE_C = 482.0  # 900 F
DEFAULT_W = 1.0  # B31.3 302.3.5(e): seamless, or welds below the creep range
DEFAULT_W_MAX_TEMPERATURE_C = 427.0  # 800 F
LIBRARY_MAX_TEMPERATURE_C = 38.0  # 100 F: room-temperature allowable stress only


@dataclass(frozen=True)
class CandidateMaterial:
    """One material the pipe might be, with its allowable stress and E."""

    name: str
    allowable_stress_mpa: float
    quality_factor: float
    basis: str
    assumed: bool
    max_temperature_c: float | None = None  # None: S was stated at design temperature


def _ksi(value: float) -> float:
    return value * 6.894757293168361


def _library_entry(name: str, tensile_ksi: float, yield_ksi: float, e: float, form: str) -> CandidateMaterial:
    s = min(tensile_ksi / 3.0, 2.0 * yield_ksi / 3.0)
    return CandidateMaterial(
        name=name,
        allowable_stress_mpa=_ksi(round(s, 1)),
        quality_factor=e,
        basis=(
            f"assumed: S = min(ST/3, 2SY/3) = {round(s, 1)} ksi at <= 38 C from public "
            f"minimum ST {tensile_ksi:g} ksi and SY {yield_ksi:g} ksi (B31.3 302.3.2 "
            f"basis); E = {e:.2f} for {form} (Table A-1A). Confirm both against "
            f"Table A-1 and A-1A of the edition in use."
        ),
        assumed=True,
        max_temperature_c=LIBRARY_MAX_TEMPERATURE_C,
    )


#: Room-temperature candidates, derived from public minimum strengths. Values
#: only, not tables from the standard. All marked assumed. Above 38 C the user
#: must state S at design temperature.
CANDIDATE_LIBRARY: dict[str, CandidateMaterial] = {
    entry.name: entry
    for entry in (
        _library_entry("A312 TP304 seamless", 75.0, 30.0, 1.00, "seamless pipe"),
        _library_entry("A312 TP304L seamless", 70.0, 25.0, 1.00, "seamless pipe"),
        _library_entry("A312 TP316 seamless", 75.0, 30.0, 1.00, "seamless pipe"),
        _library_entry("A312 TP316L seamless", 70.0, 25.0, 1.00, "seamless pipe"),
        _library_entry("A312 TP304L welded", 70.0, 25.0, 0.85, "A312 welded pipe"),
        _library_entry("A312 TP316L welded", 70.0, 25.0, 0.85, "A312 welded pipe"),
        _library_entry("A106 Grade B seamless", 60.0, 35.0, 1.00, "seamless pipe"),
    )
}


# ---------------------------------------------------------------------------
# 1. Corrosion rates
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class ThicknessReading:
    date: _dt.date
    thickness_mm: float


@dataclass
class CorrosionRates:
    long_term_mm_yr: float
    short_term_mm_yr: float
    governing_mm_yr: float
    governing_basis: str  # "short_term", "long_term", "equal" or "no_measurable_loss"
    reason: str
    initial: ThicknessReading
    previous: ThicknessReading
    actual: ThicknessReading
    interval_rates_mm_yr: list[dict[str, Any]]
    warnings: list[str] = field(default_factory=list)


def _years(start: _dt.date, end: _dt.date) -> float:
    return (end - start).days / DAYS_PER_YEAR


def _as_date(name: str, value: Any) -> _dt.date:
    if isinstance(value, _dt.datetime):
        return value.date()
    if isinstance(value, _dt.date):
        return value
    if isinstance(value, str):
        try:
            return _dt.date.fromisoformat(value)
        except ValueError as exc:
            raise ValueError(f"{name} must be an ISO date YYYY-MM-DD, got {value!r}") from exc
    raise ValueError(f"{name} must be an ISO date YYYY-MM-DD, got {value!r}")


def _positive(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite positive number, got {value!r}")
    number = float(value)
    if not math.isfinite(number) or number <= 0.0:
        raise ValueError(f"{name} must be a finite positive number, got {value!r}")
    return number


def _nonnegative(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite nonnegative number, got {value!r}")
    number = float(value)
    if not math.isfinite(number) or number < 0.0:
        raise ValueError(f"{name} must be a finite nonnegative number, got {value!r}")
    return number


def parse_readings(readings: Any) -> list[ThicknessReading]:
    """Validate dated readings at one CML and return them oldest first."""
    if not isinstance(readings, (list, tuple)) or len(readings) < 2:
        raise ValueError("readings: supply at least two dated thickness readings at one location")
    parsed = []
    for i, item in enumerate(readings):
        if isinstance(item, ThicknessReading):
            date, wall = item.date, item.thickness_mm
        elif isinstance(item, dict):
            date, wall = item.get("date"), item.get("thickness_mm")
        else:
            raise ValueError(f"readings[{i}] must have a date and thickness_mm")
        parsed.append(
            ThicknessReading(_as_date(f"readings[{i}].date", date),
                             _positive(f"readings[{i}].thickness_mm", wall))
        )
    parsed.sort(key=lambda r: r.date)
    for a, b in zip(parsed, parsed[1:]):
        if a.date == b.date:
            raise ValueError(f"readings: two readings share the date {a.date.isoformat()}; "
                             "keep one reading per date at a location")
    return parsed


def corrosion_rates(
    readings: Any, measurement_uncertainty_mm: float | None = None
) -> CorrosionRates:
    """Long-term and short-term rates (API 570 7.1.1) and the governing rate.

    The governing rate is the larger of LT and ST. Readings are never averaged.
    A negative rate (wall growth) is reported as measured and treated as zero
    for governing, with a warning: wall does not grow, so it is measurement
    scatter or a different location.
    """
    rs = parse_readings(readings)
    initial, previous, actual = rs[0], rs[-2], rs[-1]
    lt = (initial.thickness_mm - actual.thickness_mm) / _years(initial.date, actual.date)
    st = (previous.thickness_mm - actual.thickness_mm) / _years(previous.date, actual.date)
    warnings: list[str] = []

    intervals = []
    for a, b in zip(rs, rs[1:]):
        rate = (a.thickness_mm - b.thickness_mm) / _years(a.date, b.date)
        intervals.append({"from": a.date.isoformat(), "to": b.date.isoformat(), "rate_mm_yr": rate})

    if len(rs) == 2:
        warnings.append("only two readings: the long-term and short-term rates are the same interval")
    for name, rate in (("long-term", lt), ("short-term", st)):
        if rate < 0.0:
            warnings.append(
                f"{name} rate is negative ({rate:.4f} mm/yr): wall cannot grow; check the "
                "readings and location. Treated as zero loss for the governing rate."
            )
    lt_loss, st_loss = max(lt, 0.0), max(st, 0.0)

    if lt_loss == 0.0 and st_loss == 0.0:
        governing, basis = 0.0, "no_measurable_loss"
        reason = ("no measurable metal loss in either rate; the class maximum interval "
                  "governs. Confirm the readings before relying on it.")
    elif math.isclose(lt_loss, st_loss, rel_tol=1e-9):
        governing, basis = st_loss, "equal"
        reason = "long-term and short-term rates are equal"
    elif st_loss > lt_loss:
        governing, basis = st_loss, "short_term"
        reason = (f"short-term rate {st_loss:.4f} mm/yr exceeds long-term {lt_loss:.4f} mm/yr "
                  f"({st_loss / lt_loss:.2f}x)" if lt_loss > 0.0 else
                  f"short-term rate {st_loss:.4f} mm/yr exceeds long-term {lt_loss:.4f} mm/yr")
        reason += ": recent corrosion is faster, so the short-term rate governs and is not "
        reason += "averaged with the older history (API 570 7.1.1)"
    else:
        governing, basis = lt_loss, "long_term"
        reason = (f"long-term rate {lt_loss:.4f} mm/yr exceeds short-term {st_loss:.4f} mm/yr: "
                  "the slower recent rate is not credited by this screen; a lower rate needs "
                  "the inspector and a corrosion specialist (API 570 7.1.1)")

    worst = max(intervals, key=lambda x: x["rate_mm_yr"])
    if len(intervals) > 2 and worst["rate_mm_yr"] > max(lt_loss, st_loss) and worst is not intervals[-1]:
        warnings.append(
            f"an earlier interval {worst['from']} to {worst['to']} lost "
            f"{worst['rate_mm_yr']:.4f} mm/yr, faster than the governing rate; check whether "
            "that condition can return"
        )
    if measurement_uncertainty_mm is not None:
        u = _nonnegative("measurement_uncertainty_mm", measurement_uncertainty_mm)
        st_loss_mm = previous.thickness_mm - actual.thickness_mm
        if abs(st_loss_mm) < 2.0 * u:
            warnings.append(
                f"short-term loss {st_loss_mm:.3f} mm is within twice the stated measurement "
                f"uncertainty ({u:.3f} mm): the short-term rate is uncertain"
            )

    return CorrosionRates(lt, st, governing, basis, reason, initial, previous, actual, intervals, warnings)


# ---------------------------------------------------------------------------
# 2. t-min
# ---------------------------------------------------------------------------


@dataclass
class TminResult:
    t_min_mm: float
    governs: str  # "pressure" or "structural"
    pressure_design_thickness_mm: float  # t, eq. (3a)
    pressure_plus_allowances_mm: float  # t_m = t + c
    structural_minimum_mm: float | None
    governing_material: str
    material_known: bool
    allowable_stress_mpa: float
    quality_factor: float
    weld_strength_factor: float
    y: float
    candidates: list[dict[str, Any]]
    warnings: list[str] = field(default_factory=list)
    assumptions: list[str] = field(default_factory=list)


def _candidate(item: Any, design_temperature_c: float) -> CandidateMaterial:
    if isinstance(item, CandidateMaterial):
        cand = item
    elif isinstance(item, str):
        if item not in CANDIDATE_LIBRARY:
            raise ValueError(
                f"candidate {item!r} is not in the library; state its allowable stress and E "
                f"at design temperature, or use one of: {', '.join(CANDIDATE_LIBRARY)}"
            )
        cand = CANDIDATE_LIBRARY[item]
    elif isinstance(item, dict):
        name = item.get("name")
        if not isinstance(name, str) or not name.strip():
            raise ValueError("each candidate material needs a name")
        if item.get("allowable_stress_mpa") is None and name in CANDIDATE_LIBRARY:
            cand = CANDIDATE_LIBRARY[name]
        else:
            if item.get("allowable_stress_mpa") is None or item.get("quality_factor") is None:
                raise ValueError(
                    f"candidate {name!r}: state allowable_stress_mpa and quality_factor at "
                    "design temperature (B31.3 Table A-1 and A-1A)"
                )
            cand = CandidateMaterial(
                name=name,
                allowable_stress_mpa=_positive(f"{name} allowable_stress_mpa", item["allowable_stress_mpa"]),
                quality_factor=_positive(f"{name} quality_factor", item["quality_factor"]),
                basis=str(item.get("source") or "stated by the user"),
                assumed=bool(item.get("assumed", False)),
            )
    else:
        raise ValueError(f"candidate material must be a library name or an object, got {item!r}")
    if cand.quality_factor > 1.0:
        raise ValueError(f"candidate {cand.name!r}: quality_factor E must be <= 1")
    if cand.max_temperature_c is not None and design_temperature_c > cand.max_temperature_c:
        raise ValueError(
            f"candidate {cand.name!r}: the library value is for <= {cand.max_temperature_c:g} C only; "
            f"state its allowable stress at {design_temperature_c:g} C (B31.3 Table A-1)"
        )
    return cand


def piping_tmin(
    *,
    design_pressure_mpa: float,
    outside_diameter_mm: float,
    design_temperature_c: float,
    candidate_materials: Any,
    material_known: bool,
    y: float | None = None,
    weld_strength_factor: float | None = None,
    mechanical_allowance_mm: float = 0.0,
    corrosion_allowance_mm: float = 0.0,
    structural_minimum_mm: float | None = None,
) -> TminResult:
    """B31.3 pressure-design thickness plus allowances, and the structural minimum.

    With ``material_known=False`` every candidate is evaluated and the lowest
    S x E governs (equal to the lowest allowable stress when E is common).
    With ``material_known=True`` exactly one candidate is required.
    """
    p = _positive("design_pressure_mpa", design_pressure_mpa)
    d = _positive("outside_diameter_mm", outside_diameter_mm)
    if isinstance(design_temperature_c, bool) or not isinstance(design_temperature_c, (int, float)) \
            or not math.isfinite(design_temperature_c):
        raise ValueError("design_temperature_c must be a finite number")
    temp = float(design_temperature_c)
    if not isinstance(material_known, bool):
        raise ValueError("material_known must be true or false")
    c_mech = _nonnegative("mechanical_allowance_mm", mechanical_allowance_mm)
    c_corr = _nonnegative("corrosion_allowance_mm", corrosion_allowance_mm)
    structural = None if structural_minimum_mm is None else _positive("structural_minimum_mm", structural_minimum_mm)

    if not isinstance(candidate_materials, (list, tuple)) or not candidate_materials:
        raise ValueError("candidate_materials: state at least one candidate material")
    cands = [_candidate(item, temp) for item in candidate_materials]
    names = [c.name for c in cands]
    if len(set(names)) != len(names):
        raise ValueError("candidate_materials: each candidate must be named once")
    if material_known and len(cands) != 1:
        raise ValueError("material_known is true: state exactly one material")

    warnings: list[str] = []
    assumptions: list[str] = []

    if y is None:
        if temp > DEFAULT_Y_MAX_TEMPERATURE_C:
            raise ValueError(f"state Y: the default {DEFAULT_Y} applies at <= "
                             f"{DEFAULT_Y_MAX_TEMPERATURE_C:g} C only (B31.3 Table 304.1.1-1)")
        y = DEFAULT_Y
        assumptions.append(f"Y = {DEFAULT_Y} (B31.3 Table 304.1.1-1, ferritic and austenitic "
                           f"steels at <= {DEFAULT_Y_MAX_TEMPERATURE_C:g} C, t < D/6)")
    if weld_strength_factor is None:
        if temp > DEFAULT_W_MAX_TEMPERATURE_C:
            raise ValueError(f"state W: the default {DEFAULT_W} is used at <= "
                             f"{DEFAULT_W_MAX_TEMPERATURE_C:g} C only (B31.3 302.3.5(e))")
        weld_strength_factor = DEFAULT_W
        assumptions.append(f"W = {DEFAULT_W} (B31.3 302.3.5(e); seamless pipe, or a weld below "
                           f"{DEFAULT_W_MAX_TEMPERATURE_C:g} C; assumed, confirm)")
    y = _nonnegative("y", y)
    w = _positive("weld_strength_factor", weld_strength_factor)

    evaluated = []
    for c in cands:
        result = pressure_thickness(
            PressureDesign(
                pressure_pa=p * 1e6,
                outside_diameter_m=d / 1e3,
                allowable_stress_pa=c.allowable_stress_mpa * 1e6,
                quality_factor=c.quality_factor,
                weld_strength_factor=w,
                y=y,
                corrosion_allowance_m=c_corr / 1e3,
                mechanical_allowance_m=c_mech / 1e3,
                mill_tolerance_fraction=0.0,
            )
        )
        evaluated.append((c, result))
    governing, gres = min(evaluated, key=lambda pair: pair[0].allowable_stress_mpa * pair[0].quality_factor)

    t = gres.pressure_thickness_m * 1e3
    tm = gres.minimum_finished_thickness_m * 1e3
    if structural is not None and not within_limit(structural, tm):
        t_min, governs = structural, "structural"
    else:
        t_min, governs = tm, "pressure"

    if not material_known:
        warnings.append(
            f"material unknown: t-min uses the lowest S x E among {len(cands)} stated "
            f"candidate(s), {governing.name} (S = {governing.allowable_stress_mpa:.1f} MPa, "
            f"E = {governing.quality_factor:.2f}). Positive material identification (API 578) "
            "would remove this penalty."
        )
        if len(cands) == 1:
            warnings.append("material unknown but only one candidate stated: the result is only "
                            "as safe as the candidate list")
    if structural is None:
        warnings.append("no structural minimum stated: t-min is the pressure thickness only. Small-"
                        "bore pipe is often governed by a structural minimum (owner's table or "
                        "API 574); state one if it applies.")
    if c_corr > 0.0:
        warnings.append("a corrosion allowance is included in t-min: remaining life then stops "
                        "short of the pressure thickness by that allowance. API 570 remaining "
                        "life normally uses t_required without a future corrosion allowance.")
    for c in cands:
        if c.assumed:
            assumptions.append(f"{c.name}: {c.basis}")

    rows = [
        {
            "name": c.name,
            "allowable_stress_mpa": c.allowable_stress_mpa,
            "quality_factor": c.quality_factor,
            "s_times_e_mpa": c.allowable_stress_mpa * c.quality_factor,
            "pressure_plus_allowances_mm": r.minimum_finished_thickness_m * 1e3,
            "assumed": c.assumed,
            "basis": c.basis,
            "governs": c is governing,
        }
        for c, r in evaluated
    ]
    return TminResult(
        t_min_mm=t_min,
        governs=governs,
        pressure_design_thickness_mm=t,
        pressure_plus_allowances_mm=tm,
        structural_minimum_mm=structural,
        governing_material=governing.name,
        material_known=material_known,
        allowable_stress_mpa=governing.allowable_stress_mpa,
        quality_factor=governing.quality_factor,
        weld_strength_factor=w,
        y=y,
        candidates=rows,
        warnings=warnings,
        assumptions=assumptions,
    )


# ---------------------------------------------------------------------------
# 3 and 4. Remaining life, interval and next inspection date
# ---------------------------------------------------------------------------


def code_max_interval(piping_class: Any = None, code_max_interval_years: Any = None) -> tuple[float, str]:
    """Maximum interval from a stated value, or from API 570 Table 2 by class."""
    if code_max_interval_years is not None:
        return _positive("code_max_interval_years", code_max_interval_years), "stated by the user"
    if piping_class is None:
        raise ValueError("state piping_class (1, 2, 3 or injection_point) or code_max_interval_years")
    key = str(piping_class).strip()
    if key not in CLASS_MAX_INTERVAL_YEARS:
        raise ValueError(f"piping_class must be one of {', '.join(CLASS_MAX_INTERVAL_YEARS)}, got {piping_class!r}")
    years = CLASS_MAX_INTERVAL_YEARS[key]
    return years, f"API 570 4th ed. Table 2, class {key}: {years:g} yr (assumed, confirm)"


def assess_piping(
    *,
    readings: Any,
    design_pressure_mpa: float,
    outside_diameter_mm: float,
    design_temperature_c: float,
    candidate_materials: Any,
    material_known: bool,
    piping_class: Any = None,
    code_max_interval_years: Any = None,
    y: float | None = None,
    weld_strength_factor: float | None = None,
    mechanical_allowance_mm: float = 0.0,
    corrosion_allowance_mm: float = 0.0,
    structural_minimum_mm: float | None = None,
    measurement_uncertainty_mm: float | None = None,
) -> dict[str, Any]:
    """Both rates, governing rate, t-min, remaining life and next inspection date."""
    rates = corrosion_rates(readings, measurement_uncertainty_mm)
    tmin = piping_tmin(
        design_pressure_mpa=design_pressure_mpa,
        outside_diameter_mm=outside_diameter_mm,
        design_temperature_c=design_temperature_c,
        candidate_materials=candidate_materials,
        material_known=material_known,
        y=y,
        weld_strength_factor=weld_strength_factor,
        mechanical_allowance_mm=mechanical_allowance_mm,
        corrosion_allowance_mm=corrosion_allowance_mm,
        structural_minimum_mm=structural_minimum_mm,
    )
    max_years, max_basis = code_max_interval(piping_class, code_max_interval_years)
    actual = rates.actual
    if actual.thickness_mm * 2.0 >= outside_diameter_mm:
        raise ValueError("the latest thickness reading is at least half the outside diameter")

    plan = plan_inspection(
        current_mm=actual.thickness_mm,
        required_mm=tmin.t_min_mm,
        code_max_interval_years=max_years,
        corrosion_rate=rates.governing_mm_yr,
    )
    warnings = list(rates.warnings) + list(tmin.warnings)
    assumptions = list(tmin.assumptions)
    if "assumed" in max_basis:
        assumptions.append(f"maximum interval {max_basis}")
    assumptions.append(f"years between readings = days / {DAYS_PER_YEAR}")

    if plan.screening_status == "fail":
        next_date = actual.date
        interval_basis = "at or below t-min"
        warnings.append(
            f"latest reading {actual.thickness_mm:.2f} mm is at or below t-min "
            f"{tmin.t_min_mm:.3f} mm: repair, replace or re-rate before further service"
        )
    else:
        next_date = next_inspection_date(actual.date, plan.next_inspection_interval_years)
        if plan.half_life_interval_years is None:
            interval_basis = "class maximum (no measurable loss)"
        elif plan.half_life_interval_years < max_years:
            interval_basis = "half remaining life"
        else:
            interval_basis = "class maximum"

    if rates.governing_basis == "short_term" and rates.long_term_mm_yr > 0.0 and plan.screening_status == "pass":
        rl_lt = (actual.thickness_mm - tmin.t_min_mm) / rates.long_term_mm_yr
        warnings.append(
            f"with the long-term rate alone the remaining life would read {rl_lt:.1f} yr, "
            f"against {plan.remaining_life_years:.1f} yr at the governing short-term rate"
        )

    return {
        "long_term_rate_mm_yr": rates.long_term_mm_yr,
        "short_term_rate_mm_yr": rates.short_term_mm_yr,
        "governing_rate_mm_yr": rates.governing_mm_yr,
        "governing_rate_basis": rates.governing_basis,
        "governing_rate_reason": rates.reason,
        "interval_rates_mm_yr": rates.interval_rates_mm_yr,
        "readings_used": {
            "initial": {"date": rates.initial.date.isoformat(), "thickness_mm": rates.initial.thickness_mm},
            "previous": {"date": rates.previous.date.isoformat(), "thickness_mm": rates.previous.thickness_mm},
            "actual": {"date": actual.date.isoformat(), "thickness_mm": actual.thickness_mm},
        },
        "t_min_mm": tmin.t_min_mm,
        "t_min_governs": tmin.governs,
        "pressure_design_thickness_mm": tmin.pressure_design_thickness_mm,
        "pressure_plus_allowances_mm": tmin.pressure_plus_allowances_mm,
        "structural_minimum_mm": tmin.structural_minimum_mm,
        "governing_material": tmin.governing_material,
        "material_known": tmin.material_known,
        "allowable_stress_mpa": tmin.allowable_stress_mpa,
        "quality_factor": tmin.quality_factor,
        "weld_strength_factor": tmin.weld_strength_factor,
        "y": tmin.y,
        "candidates": tmin.candidates,
        "remaining_life_years": plan.remaining_life_years,
        "half_life_interval_years": plan.half_life_interval_years,
        "code_max_interval_years": max_years,
        "code_max_interval_basis": max_basis,
        "next_inspection_interval_years": plan.next_inspection_interval_years,
        "interval_basis": interval_basis,
        "next_inspection_date": next_date.isoformat(),
        "screening_status": plan.screening_status,
        "warnings": warnings,
        "assumptions": assumptions,
    }


# ---------------------------------------------------------------------------
# Deckhand MCP tool
# ---------------------------------------------------------------------------

TOOL_DESCRIPTION = (
    "API 570 piping thickness screen at one location: long-term and short-term "
    "corrosion rates from dated readings, the governing rate and why, ASME B31.3 "
    "t-min (lowest allowable stress among candidate materials when the material is "
    "unknown), remaining life and the next inspection date. Read-only screening."
)

TOOL_INPUT_SCHEMA: dict[str, Any] = {
    "type": "object",
    "additionalProperties": False,
    "required": [
        "readings", "design_pressure_mpa", "outside_diameter_mm",
        "design_temperature_c", "candidate_materials", "material_known",
    ],
    "properties": {
        "readings": {
            "title": "Dated wall thickness readings at one location (mm)",
            "type": "array", "minItems": 2,
            "items": {
                "type": "object", "additionalProperties": False,
                "required": ["date", "thickness_mm"],
                "properties": {
                    "date": {"title": "Reading date (YYYY-MM-DD)", "type": "string", "format": "date"},
                    "thickness_mm": {"title": "Measured wall thickness (mm)", "type": "number", "exclusiveMinimum": 0},
                },
            },
        },
        "design_pressure_mpa": {"title": "Design pressure, gauge (MPa)", "type": "number", "exclusiveMinimum": 0},
        "outside_diameter_mm": {"title": "Pipe outside diameter (mm)", "type": "number", "exclusiveMinimum": 0},
        "design_temperature_c": {"title": "Design temperature (°C)", "type": "number"},
        "material_known": {"title": "Material confirmed by records or PMI (true/false)", "type": "boolean"},
        "candidate_materials": {
            "title": "Candidate materials: library names, or objects with S (MPa) and E at design temperature",
            "type": "array", "minItems": 1,
            "items": {
                "anyOf": [
                    {"type": "string", "enum": list(CANDIDATE_LIBRARY)},
                    {
                        "type": "object", "additionalProperties": False, "required": ["name"],
                        "properties": {
                            "name": {"title": "Material name", "type": "string"},
                            "allowable_stress_mpa": {"title": "Allowable stress S at design temperature (MPa)", "type": "number", "exclusiveMinimum": 0},
                            "quality_factor": {"title": "Quality factor E (-)", "type": "number", "exclusiveMinimum": 0, "maximum": 1},
                            "source": {"title": "Source of S and E", "type": "string"},
                            "assumed": {"title": "Value not confirmed (true/false)", "type": "boolean"},
                        },
                    },
                ]
            },
        },
        "piping_class": {"title": "API 570 piping class (1, 2, 3 or injection_point)", "type": "string", "enum": list(CLASS_MAX_INTERVAL_YEARS)},
        "code_max_interval_years": {"title": "Maximum inspection interval (yr), overrides the class", "type": "number", "exclusiveMinimum": 0},
        "structural_minimum_mm": {"title": "Structural minimum thickness (mm)", "type": "number", "exclusiveMinimum": 0},
        "mechanical_allowance_mm": {"title": "Thread or groove depth allowance (mm), default 0", "type": "number", "minimum": 0},
        "corrosion_allowance_mm": {"title": "Corrosion allowance in t-min (mm), default 0", "type": "number", "minimum": 0},
        "y": {"title": "Coefficient Y (-), default 0.4 at <= 482 °C", "type": "number", "minimum": 0, "maximum": 1},
        "weld_strength_factor": {"title": "Weld strength reduction factor W (-), default 1.0 at <= 427 °C", "type": "number", "exclusiveMinimum": 0, "maximum": 1},
        "measurement_uncertainty_mm": {"title": "Thickness measurement uncertainty (mm)", "type": "number", "minimum": 0},
    },
}

_TOOL_ARGUMENTS = frozenset(TOOL_INPUT_SCHEMA["properties"])


def _review_block() -> dict[str, None]:
    return {"reviewed_by": None, "review_date": None, "review_comment": None}


def run_tool(arguments: dict[str, Any]) -> dict[str, Any]:
    """Deckhand MCP entry point: one JSON object in, one JSON object out.

    A missing or invalid input returns ``status: "refused"`` with the reason,
    so the client asks the user rather than guessing. The review block is
    always left empty for a person to fill.
    """
    base = {
        "tool": TOOL_NAME,
        "method_references": list(METHOD_REFERENCES),
        "edition_basis": EDITION_BASIS,
        "review": _review_block(),
        "notice": NOTICE,
    }
    try:
        if not isinstance(arguments, dict):
            raise ValueError("arguments must be a JSON object")
        unknown = sorted(set(arguments) - _TOOL_ARGUMENTS)
        if unknown:
            raise ValueError(f"unknown input(s): {', '.join(unknown)}")
        missing = [k for k in TOOL_INPUT_SCHEMA["required"] if arguments.get(k) is None]
        if missing:
            raise ValueError(f"missing input(s): {', '.join(missing)}")
        result = assess_piping(**arguments)
    except ValueError as exc:
        return {**base, "status": "refused", "reason": str(exc), "result": None,
                "warnings": [], "assumptions": []}
    warnings = result.pop("warnings")
    assumptions = result.pop("assumptions")
    return {**base, "status": "ok", "result": result, "warnings": warnings, "assumptions": assumptions}


__all__ = [
    "CANDIDATE_LIBRARY",
    "CLASS_MAX_INTERVAL_YEARS",
    "CandidateMaterial",
    "CorrosionRates",
    "NOTICE",
    "TOOL_INPUT_SCHEMA",
    "TOOL_NAME",
    "ThicknessReading",
    "TminResult",
    "assess_piping",
    "code_max_interval",
    "corrosion_rates",
    "parse_readings",
    "piping_tmin",
    "run_tool",
]
