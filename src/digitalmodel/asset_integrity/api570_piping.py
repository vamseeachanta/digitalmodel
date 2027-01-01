# ABOUTME: API 570 piping screen from dated readings: both rates, B31.3 t-min with
# ABOUTME: unknown material, remaining life and next inspection date (#5910).
"""API 570 piping thickness screen at one condition monitoring location (CML).

Builds on :mod:`digitalmodel.asset_integrity.inspection_planning`, which holds
the two-rate rule and the half-life interval. This module adds dated readings,
the piping t-min, the unknown-material case, the interval table by piping
class, the next inspection date and a JSON tool entry point.

Equations (values and clause numbers only, no standard text)::

    LT    = (t_initial  - t_actual) / years(initial  -> actual)   API 570 §7.1.2
    ST    = (t_previous - t_actual) / years(previous -> actual)   API 570 §7.1.2
    rate  = max(LT, ST)              screen's choice (see inspection_planning)
    t     = P D / (2 (S E W + P Y))  ASME B31.3-2024 304.1.2(a) eq. (3a)
    t_m   = t + c                    ASME B31.3-2024 304.1.1 eq. (2)
    t_min = max(t_m, structural minimum when stated)
    RL    = (t_actual - t_min) / rate                             API 570 §7.2
    interval = min(RL / 2, class maximum)            API 570 §6.3.3 and table
    next date = date of t_actual + floor(interval x 365.25) days

The day count for the date is computed exactly (fractions) from the decimals
the inputs read as, then floored: an exact whole number of days keeps its day,
and any real fraction is dropped. Accepted numbers: Python int and float, NumPy
integer and floating scalars, and 0-d NumPy arrays of these. Larger arrays,
booleans, NaN and inf are refused. Integers and extended-precision inputs
whose stated decimals would change on conversion to float are also refused.

Unknown material: every stated candidate is evaluated and the one with the
lowest S x E (the thickest t) governs. The result names it and states that
the material is unknown. No allowable stress is supplied by this module: the
user states S and E at design temperature for each candidate.

Years between dates are days / 365.25.
"""

from __future__ import annotations

import datetime as _dt
import math
from dataclasses import asdict, dataclass, field
from fractions import Fraction
from typing import Any

import numpy as np

from digitalmodel.asset_integrity import inspection_planning as _ip
from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit
from digitalmodel.process_piping.pressure import PressureDesign, pressure_thickness

DAYS_PER_YEAR = 365.25
TOOL_NAME = "api570_piping_inspection"
NOTICE = "Screening result. A qualified inspector or engineer reviews it before use."

#: Maximum thickness-measurement interval by API 570 piping class, years.
#: Screening assumptions for API 570 §6.3.3 and Table 1. Confirm these
#: values against the edition in use. Injection points are their own row.
CLASS_MAX_INTERVAL_YEARS: dict[str, float] = {
    "1": 5.0,
    "2": 10.0,
    "3": 10.0,
    "injection_point": 3.0,
}

METHOD_REFERENCES = (
    "API 570 (5th ed.) §7.1.2: long-term and short-term corrosion rates",
    "API 570 §7.2: remaining life = (t_actual - t_required) / corrosion rate",
    "API 570 §6.3.3 and interval table: interval <= half remaining life and <= class maximum",
    "ASME B31.3-2024 304.1.2(a) eq. (3a): t = PD / (2(SEW + PY))",
    "ASME B31.3-2024 304.1.1 eq. (2): t_m = t + c",
)

# Defaults this screen states, each with the temperature above which it refuses
# to assume them (B31.3 Table 304.1.1-1 for Y; 302.3.5(e) for W).
DEFAULT_Y = 0.4
DEFAULT_Y_MAX_TEMPERATURE_C = 482.0
DEFAULT_W = 1.0
DEFAULT_W_MAX_TEMPERATURE_C = 427.0


# ---------------------------------------------------------------------------
# Numbers: a narrow float keeps the decimal it was given
# ---------------------------------------------------------------------------


def _as_decimal(value: Any, name: str = "value") -> Any:
    """A float32 or float16 scalar becomes the shortest decimal that reproduces it.

    Widening float32 2.2 gives 2.200000047683716, which reads as 4.8e-8 mm above
    a 2.2 mm limit and would pass a wall that equals it. Reading the float32's own
    shortest decimal (2.2) keeps the precision the input had. Rounding down
    (float32 1.8 = 1.7999999523) is treated the same way. A 0-d array is read
    as the scalar it holds. The caller validates the resulting scalar.
    """
    if isinstance(value, np.ndarray) and value.ndim == 0:
        value = value[()]
    if isinstance(value, np.floating) and np.finfo(value.dtype).bits < 64:
        return float(str(value))
    # A lossy conversion could erase measured loss or round an interval up.
    if (
        isinstance(value, (int, np.integer)) and abs(int(value)) >= 2**53
        or isinstance(value, np.floating) and value.itemsize > 8
    ):
        number = _v.finite(name, value)
        if _q(number) != Fraction(str(value)):
            raise ValueError(f"{name} would lose precision as a float")
    return value


def _q(value: float) -> Fraction:
    """A validated float as the exact decimal it reads as (its shortest repr)."""
    return Fraction(repr(float(value)))


def _positive(name: str, value: Any) -> float:
    return _v.positive(name, _as_decimal(value, name))


def _non_negative(name: str, value: Any) -> float:
    return _v.non_negative(name, _as_decimal(value, name))


def _finite(name: str, value: Any) -> float:
    return _v.finite(name, _as_decimal(value, name))


def _in_range(name: str, value: Any, low: float, high: float) -> float:
    return _v.in_range(name, _as_decimal(value, name), low, high)


# ---------------------------------------------------------------------------
# Dates and readings
# ---------------------------------------------------------------------------


def _as_date(name: str, value: Any) -> _dt.date:
    if isinstance(value, _dt.datetime):
        # pandas.NaT is a datetime subclass but has no calendar date.
        if value != value:
            raise ValueError(f"{name} must be a valid calendar date")
        return value.date()
    if isinstance(value, _dt.date):
        return value
    if isinstance(value, str):
        try:
            parsed = _dt.date.fromisoformat(value)
            if parsed.isoformat() != value:
                raise ValueError
            return parsed
        except ValueError as exc:
            raise ValueError(f"{name} must be an ISO date YYYY-MM-DD, got {value!r}") from exc
    raise TypeError(f"{name} must be a date or an ISO date string, got {value!r}")


def years_between(start: Any, end: Any) -> float:
    """Calendar days between two dates divided by 365.25."""
    a, b = _as_date("start", start), _as_date("end", end)
    return (b - a).days / DAYS_PER_YEAR


def next_inspection_date(last_date: Any, interval_years: Any) -> _dt.date:
    """``last_date`` plus ``floor(interval_years x 365.25)`` days.

    ``interval_years`` is read as the decimal it prints as (4.0 gives 1461 d)
    and the product is exact, so rounding down keeps the date on or before the
    interval. :func:`assess_piping` passes the exact day count to
    :func:`_date_after` instead, so float error in the rate never moves it.
    """
    start = _as_date("last_date", last_date)
    years = _non_negative("interval_years", interval_years)
    if not math.isfinite(years):
        raise _past()
    return _date_after(start, _q(years) * Fraction(DAYS_PER_YEAR))


def _past() -> ValueError:
    return ValueError(
        f"next inspection date is past {_dt.date.max.isoformat()}; check the reading dates"
    )


def _date_after(start: _dt.date, days: Fraction) -> _dt.date:
    """``start`` plus ``floor(days)`` whole days; past year 9999 is refused."""
    n = math.floor(days)
    if n > (_dt.date.max - start).days:
        raise _past()
    return start + _dt.timedelta(days=max(n, 0))


@dataclass(frozen=True)
class Reading:
    date: _dt.date
    thickness_mm: float


def parse_readings(readings: Any) -> tuple[list[Reading], list[str]]:
    """Validate dated readings at one CML; return them oldest first, with notes.

    Readings out of date order are sorted and the fact is noted. Two readings
    on one date are refused: the screen cannot tell which one is current.
    """
    if isinstance(readings, (str, bytes)) or not hasattr(readings, "__iter__"):
        raise TypeError("readings must be a list of {date, thickness_mm} items")
    items = list(readings)
    if len(items) < 2:
        raise ValueError("readings: at least two dated readings at one location are needed")
    parsed: list[Reading] = []
    for i, item in enumerate(items):
        if isinstance(item, Reading):
            date, wall = item.date, item.thickness_mm
        elif isinstance(item, dict):
            if "date" not in item or "thickness_mm" not in item:
                raise ValueError(f"readings[{i}] needs date and thickness_mm")
            date, wall = item["date"], item["thickness_mm"]
        elif isinstance(item, (list, tuple)) and len(item) == 2:
            date, wall = item
        else:
            raise TypeError(f"readings[{i}] must be (date, thickness_mm) or a mapping")
        parsed.append(
            Reading(_as_date(f"readings[{i}].date", date),
                    _positive(f"readings[{i}].thickness_mm", wall))
        )
    notes: list[str] = []
    ordered = sorted(parsed, key=lambda r: r.date)
    if ordered != parsed:
        notes.append("readings were not in date order; sorted by date before use")
    for a, b in zip(ordered, ordered[1:]):
        if a.date == b.date:
            raise ValueError(
                f"readings: two readings on {a.date.isoformat()}; keep one per date"
            )
    return ordered, notes


# ---------------------------------------------------------------------------
# 1. Corrosion rates from dated readings
# ---------------------------------------------------------------------------


@dataclass
class DatedRates:
    long_term_mm_yr: float
    short_term_mm_yr: float
    governing_mm_yr: float
    governing_basis: str  # long-term | short-term | single-interval | none | unresolved
    initial: Reading
    previous: Reading
    actual: Reading
    notes: list[str] = field(default_factory=list)


def corrosion_rates(readings: Any) -> DatedRates:
    """LT (first to latest) and ST (second-latest to latest) from dated readings.

    With three or more readings this shares the selection rule with
    :func:`inspection_planning.api570_corrosion_rates`. The larger rate
    governs and a short-term spike is never averaged away. With two readings
    LT and ST are the same interval and the note says so. Intermediate
    readings other than the previous one do not enter either rate.
    """
    return _dated_rates(*parse_readings(readings))


def _loss_per_day(start: Reading, end: Reading) -> Fraction:
    return (_q(start.thickness_mm) - _q(end.thickness_mm)) / (end.date - start.date).days


def _annual_rate(start: Reading, end: Reading) -> float:
    exact = _loss_per_day(start, end) * Fraction(DAYS_PER_YEAR)
    rate = _v.finite("corrosion rate", exact)
    if exact and not rate:
        raise ValueError("corrosion rate underflows a float")
    return rate


def _dated_rates(rs: list[Reading], notes: list[str]) -> DatedRates:
    initial, previous, actual = rs[0], rs[-2], rs[-1]
    rate = _annual_rate(initial, actual)
    if len(rs) == 2:
        notes.append("two readings only: long-term and short-term are the same interval")
        if rate > 0.0:
            basis, governing = "single-interval", rate
            notes.append(f"governing rate {rate:.4g} mm/yr from the single interval")
        elif rate == 0.0:
            basis, governing = "none", 0.0
            notes.append("no measurable metal loss — governing rate taken as zero")
        else:
            basis, governing = "unresolved", 0.0
            notes.append(
                "wall gain with no measured loss — rate unresolved, verify the readings"
            )
        return DatedRates(rate, rate, governing, basis, initial, previous, actual, notes)

    r = _ip._governing_rates(rate, _annual_rate(previous, actual))
    return DatedRates(
        r.long_term_mm_yr, r.short_term_mm_yr, r.governing_mm_yr, r.governing_basis,
        initial, previous, actual, notes + r.notes,
    )


# ---------------------------------------------------------------------------
# 2. Piping t-min, including unknown material
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class Candidate:
    """A material the pipe may be: S at design temperature (MPa) and E (-)."""

    name: str
    allowable_stress_mpa: float
    quality_factor: float  # E, stated: no default (a missing E is not 1)
    source: str = "stated by the user"


@dataclass
class TminResult:
    t_min_mm: float
    governs: str  # "pressure" | "structural"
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
    notes: list[str] = field(default_factory=list)
    assumptions: list[str] = field(default_factory=list)
    #: t_min as an exact fraction of the stated decimals (for the date only).
    t_min_exact: Fraction | None = field(default=None, repr=False)


def _candidate(i: int, item: Any) -> Candidate:
    if isinstance(item, Candidate):
        name, s, e, src = item.name, item.allowable_stress_mpa, item.quality_factor, item.source
    elif isinstance(item, dict):
        name = item.get("name")
        if "allowable_stress_mpa" not in item:
            raise ValueError(
                f"candidate_materials[{i}] {name!r}: state allowable_stress_mpa at design "
                "temperature (no material table is built in)"
            )
        if item.get("quality_factor") is None:
            raise ValueError(
                f"candidate_materials[{i}] {name!r}: state quality_factor E (1.0 for "
                "seamless pipe); it is not assumed"
            )
        s = item["allowable_stress_mpa"]
        e = item["quality_factor"]
        src = item.get("source", "stated by the user")
    else:
        raise TypeError(f"candidate_materials[{i}] must be a mapping with name and S")
    if not isinstance(name, str) or not name.strip():
        raise ValueError(f"candidate_materials[{i}] needs a name")
    if not isinstance(src, str) or not src.strip():
        raise ValueError(f"candidate_materials[{i}] source must be nonempty text")
    s = _positive(f"{name} allowable_stress_mpa", s)
    e = _positive(f"{name} quality_factor", e)
    if e > 1.0:
        raise ValueError(f"{name}: quality_factor E must be <= 1")
    return Candidate(name.strip(), s, e, src)


def piping_tmin(
    *,
    design_pressure_mpa: Any,
    outside_diameter_mm: Any,
    design_temperature_c: Any,
    candidate_materials: Any,
    material_known: bool,
    y: Any = None,
    weld_strength_factor: Any = None,
    mechanical_allowance_mm: Any = 0.0,
    corrosion_allowance_mm: Any = 0.0,
    structural_minimum_mm: Any = None,
) -> TminResult:
    """B31.3 pressure-design thickness plus allowances, or the structural minimum.

    ``material_known=True`` needs exactly one candidate. With
    ``material_known=False`` the candidate with the lowest S x E governs,
    which gives the largest t. No mill tolerance is applied: the reading it is
    compared with is a measured wall.
    """
    p = _positive("design_pressure_mpa", design_pressure_mpa)
    d = _positive("outside_diameter_mm", outside_diameter_mm)
    temp = _finite("design_temperature_c", design_temperature_c)
    if temp <= -273.15:
        raise ValueError("design_temperature_c must be above absolute zero")
    if not isinstance(material_known, bool):
        raise TypeError("material_known must be true or false")
    c_mech = _non_negative("mechanical_allowance_mm", mechanical_allowance_mm)
    c_corr = _non_negative("corrosion_allowance_mm", corrosion_allowance_mm)
    structural = (
        None if structural_minimum_mm is None
        else _positive("structural_minimum_mm", structural_minimum_mm)
    )
    if structural is not None and 2 * structural >= d:
        raise ValueError("structural_minimum_mm must leave a positive pipe bore")
    if isinstance(candidate_materials, (str, bytes, dict)) or not hasattr(
        candidate_materials, "__iter__"
    ):
        raise TypeError("candidate_materials must be a list of materials")
    cands = [_candidate(i, item) for i, item in enumerate(candidate_materials)]
    if not cands:
        raise ValueError("candidate_materials: state at least one material")
    if len({c.name for c in cands}) != len(cands):
        raise ValueError("candidate_materials: each name once")
    if material_known and len(cands) != 1:
        raise ValueError("material_known is true: state exactly one material")

    notes: list[str] = []
    assumptions: list[str] = []
    if y is None:
        if temp > DEFAULT_Y_MAX_TEMPERATURE_C:
            raise ValueError(
                f"state y: the default {DEFAULT_Y} is used at <= "
                f"{DEFAULT_Y_MAX_TEMPERATURE_C:g} C only (B31.3 Table 304.1.1-1)"
            )
        y_val = DEFAULT_Y
        assumptions.append(
            f"Y = {DEFAULT_Y} (B31.3 Table 304.1.1-1, ferritic and austenitic steel, "
            f"<= {DEFAULT_Y_MAX_TEMPERATURE_C:g} C, t < D/6)"
        )
    else:
        y_val = _in_range("y", y, 0.0, 1.0)
    if weld_strength_factor is None:
        if temp > DEFAULT_W_MAX_TEMPERATURE_C:
            raise ValueError(
                f"state weld_strength_factor: the default {DEFAULT_W} is used at <= "
                f"{DEFAULT_W_MAX_TEMPERATURE_C:g} C only (B31.3 302.3.5(e))"
            )
        w = DEFAULT_W
        assumptions.append(
            f"W = {DEFAULT_W} (B31.3 302.3.5(e), seamless pipe or a weld at or below "
            f"{DEFAULT_W_MAX_TEMPERATURE_C:g} C)"
        )
    else:
        w = _positive("weld_strength_factor", weld_strength_factor)
        if w > 1.0:
            raise ValueError("weld_strength_factor W must be <= 1")

    rows = []
    for c in cands:
        res = pressure_thickness(
            PressureDesign(
                pressure_pa=p * 1e6,
                outside_diameter_m=d / 1e3,
                allowable_stress_pa=c.allowable_stress_mpa * 1e6,
                quality_factor=c.quality_factor,
                weld_strength_factor=w,
                y=y_val,
                corrosion_allowance_m=c_corr / 1e3,
                mechanical_allowance_m=c_mech / 1e3,
                mill_tolerance_fraction=0.0,
            )
        )
        rows.append((c, res.pressure_thickness_m * 1e3, res.minimum_finished_thickness_m * 1e3))
    # Thickest t governs; ties keep the first stated candidate.
    gov, t, tm = min(
        rows, key=lambda row: _q(row[0].allowable_stress_mpa) * _q(row[0].quality_factor)
    )

    # The numerical maximum: on a tie (1.800 against 1.7999999999999998) the
    # larger value is kept, and the structural minimum is named.
    if structural is not None and structural >= tm:
        t_min, governs = structural, "structural"
    else:
        t_min, governs = tm, "pressure"

    # The same t_min exactly: eq. (3a) in MPa and mm on the stated decimals.
    s_e = _q(gov.allowable_stress_mpa) * _q(gov.quality_factor)
    t_exact = _q(p) * _q(d) / (2 * (s_e * _q(w) + _q(p) * _q(y_val)))
    t_min_exact = t_exact + _q(c_corr) + _q(c_mech)
    if structural is not None:
        t_min_exact = max(t_min_exact, _q(structural))

    if not material_known:
        notes.append(
            f"material unknown: t-min uses the lowest S x E of {len(cands)} stated "
            f"candidate(s), {gov.name} (S = {gov.allowable_stress_mpa:g} MPa, "
            f"E = {gov.quality_factor:g}); positive material identification would "
            "remove this assumption"
        )
        if len(cands) == 1:
            notes.append(
                "material unknown with one candidate: t-min is only as bounding as that candidate"
            )
    if structural is None:
        notes.append(
            "no structural minimum stated: t-min is the pressure thickness only; "
            "small-bore pipe is often governed by a structural minimum"
        )
    if c_corr > 0.0:
        notes.append(
            "a corrosion allowance is inside t-min, so remaining life stops that "
            "allowance short of the pressure thickness"
        )
    return TminResult(
        t_min_mm=t_min,
        governs=governs,
        pressure_design_thickness_mm=t,
        pressure_plus_allowances_mm=tm,
        structural_minimum_mm=structural,
        governing_material=gov.name,
        material_known=material_known,
        allowable_stress_mpa=gov.allowable_stress_mpa,
        quality_factor=gov.quality_factor,
        weld_strength_factor=w,
        y=y_val,
        candidates=[
            {
                "name": c.name,
                "allowable_stress_mpa": c.allowable_stress_mpa,
                "quality_factor": c.quality_factor,
                "s_times_e_mpa": c.allowable_stress_mpa * c.quality_factor,
                "pressure_design_thickness_mm": tc,
                "pressure_plus_allowances_mm": tmc,
                "source": c.source,
                "governs": c is gov,
            }
            for c, tc, tmc in rows
        ],
        notes=notes,
        assumptions=assumptions,
        t_min_exact=t_min_exact,
    )


# ---------------------------------------------------------------------------
# 3 and 4. Interval, remaining life, next inspection date
# ---------------------------------------------------------------------------


def code_max_interval(
    piping_class: Any = None, code_max_interval_years: Any = None
) -> tuple[float, str]:
    """Maximum interval: the stated value, else the API 570 class row."""
    if piping_class is None:
        if code_max_interval_years is None:
            raise ValueError("state piping_class (1, 2, 3, injection_point) or code_max_interval_years")
        return _positive("code_max_interval_years", code_max_interval_years), "stated"
    if isinstance(piping_class, bool):
        raise TypeError("piping_class must be 1, 2, 3 or injection_point")
    key = str(int(piping_class)) if isinstance(piping_class, int) else str(piping_class).strip()
    if key not in CLASS_MAX_INTERVAL_YEARS:
        raise ValueError(
            f"piping_class must be one of {', '.join(CLASS_MAX_INTERVAL_YEARS)}, got {piping_class!r}"
        )
    if code_max_interval_years is not None:
        return _positive("code_max_interval_years", code_max_interval_years), "stated"
    years = CLASS_MAX_INTERVAL_YEARS[key]
    return years, f"API 570 class {key} maximum {years:g} yr (confirm against the edition in use)"


def _interval_days(rates: DatedRates, tmin: TminResult, max_years: float) -> Fraction:
    """min(RL / 2, maximum) in days, exactly, from the stated decimals.

    Rate per day = loss / days for the long-term and the short-term interval;
    the larger governs. RL / 2 in days = (t_actual - t_min) / (2 x rate per day),
    so 365.25 cancels. Zero rate: the maximum governs.
    """
    cap = _q(max_years) * Fraction(DAYS_PER_YEAR)
    t_a = _q(rates.actual.thickness_mm)
    per_day = max(_loss_per_day(r, rates.actual) for r in (rates.initial, rates.previous))
    if per_day <= 0:
        return cap
    return max(min((t_a - tmin.t_min_exact) / (2 * per_day), cap), Fraction(0))


def assess_piping(
    *,
    readings: Any,
    design_pressure_mpa: Any,
    outside_diameter_mm: Any,
    design_temperature_c: Any,
    candidate_materials: Any,
    material_known: bool,
    piping_class: Any = None,
    code_max_interval_years: Any = None,
    y: Any = None,
    weld_strength_factor: Any = None,
    mechanical_allowance_mm: Any = 0.0,
    corrosion_allowance_mm: Any = 0.0,
    structural_minimum_mm: Any = None,
    required_remaining_life_years: Any = None,
) -> dict[str, Any]:
    """Both rates, the governing rate, t-min, remaining life and next inspection date.

    Readings that show wall gain with no measured loss raise ``ValueError``
    (no pass on unverified readings), unless the latest wall is already at or
    below t-min, which fails at once.
    """
    ordered, notes = parse_readings(readings)
    diameter = _positive("outside_diameter_mm", outside_diameter_mm)
    if any(2.0 * r.thickness_mm >= diameter for r in ordered):
        raise ValueError("a wall reading is at least half the outside diameter")
    rates = _dated_rates(ordered, notes)
    tmin = piping_tmin(
        design_pressure_mpa=design_pressure_mpa,
        outside_diameter_mm=diameter,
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
    if required_remaining_life_years is not None:
        required_remaining_life_years = _non_negative(
            "required_remaining_life_years", required_remaining_life_years
        )

    # A wall equal to t-min (within 1e-9 relative, float32 inputs read as their decimal)
    # is at t-min: no margin, no life.
    at_or_below = within_limit(actual.thickness_mm, tmin.t_min_mm)
    # Use the same decimal margin as the date calculation. Equality within
    # the screen tolerance still means zero life, including on wall gain.
    margin = _q(actual.thickness_mm) - tmin.t_min_exact
    plan = _ip._plan_from_margin(
        allowance_remaining=0.0 if at_or_below else float(margin),
        code_max_interval_years=max_years,
        corrosion_rate=rates.governing_mm_yr,
        required_remaining_life_years=required_remaining_life_years,
        rate_notes=[],
        unresolved_gain=rates.governing_basis == "unresolved",
    )
    if plan.screening_status == "fail" and at_or_below:
        next_date = actual.date
        interval_basis = "at or below t-min"
    else:
        next_date = _date_after(actual.date, _interval_days(rates, tmin, max_years))
        cap = "stated maximum" if max_basis == "stated" else "class maximum"
        if plan.half_life_interval_years is None:
            interval_basis = f"{cap} (zero rate)"
        elif plan.half_life_interval_years < max_years:
            interval_basis = "half remaining life"
        else:
            interval_basis = cap

    assumptions = list(tmin.assumptions) + [f"years between dates = days / {DAYS_PER_YEAR}"]
    if max_basis != "stated":
        assumptions.append(f"maximum interval: {max_basis}")
    return {
        "long_term_rate_mm_yr": rates.long_term_mm_yr,
        "short_term_rate_mm_yr": rates.short_term_mm_yr,
        "governing_rate_mm_yr": rates.governing_mm_yr,
        "governing_rate_basis": rates.governing_basis,
        "readings_used": {
            k: {"date": r.date.isoformat(), "thickness_mm": r.thickness_mm}
            for k, r in (("initial", rates.initial), ("previous", rates.previous),
                         ("actual", rates.actual))
        },
        "t_min": {k: v for k, v in asdict(tmin).items()
                  if k not in ("notes", "assumptions", "t_min_exact")},
        "t_min_mm": tmin.t_min_mm,
        "remaining_life_years": plan.remaining_life_years,
        "half_life_interval_years": plan.half_life_interval_years,
        "code_max_interval_years": max_years,
        "next_inspection_interval_years": plan.next_inspection_interval_years,
        "interval_basis": interval_basis,
        "next_inspection_date": next_date.isoformat(),
        "screening_status": plan.screening_status,
        "warnings": rates.notes + tmin.notes + plan.notes,
        "assumptions": assumptions,
    }


# ---------------------------------------------------------------------------
# MCP tool entry point
# ---------------------------------------------------------------------------

_NUM = {"type": "number"}

TOOL_INPUT_SCHEMA: dict[str, Any] = {
    "type": "object",
    "additionalProperties": False,
    "required": [
        "readings", "design_pressure_mpa", "outside_diameter_mm",
        "design_temperature_c", "candidate_materials", "material_known",
    ],
    "properties": {
        "readings": {
            "title": "Dated wall readings at one location (mm)",
            "type": "array", "minItems": 2,
            "items": {
                "type": "object", "required": ["date", "thickness_mm"],
                "properties": {
                    "date": {"type": "string", "format": "date"},
                    "thickness_mm": {**_NUM, "exclusiveMinimum": 0},
                },
            },
        },
        "design_pressure_mpa": {"title": "Design pressure, gauge (MPa)", **_NUM, "exclusiveMinimum": 0},
        "outside_diameter_mm": {"title": "Outside diameter (mm)", **_NUM, "exclusiveMinimum": 0},
        "design_temperature_c": {"title": "Design temperature (C)", **_NUM, "exclusiveMinimum": -273.15},
        "material_known": {"title": "Material confirmed by records or PMI", "type": "boolean"},
        "candidate_materials": {
            "title": "Candidate materials with S at design temperature (MPa) and E",
            "type": "array", "minItems": 1,
            "items": {
                "type": "object",
                "required": ["name", "allowable_stress_mpa", "quality_factor"],
                "properties": {
                    "name": {"type": "string"},
                    "allowable_stress_mpa": {**_NUM, "exclusiveMinimum": 0},
                    "quality_factor": {**_NUM, "exclusiveMinimum": 0, "maximum": 1},
                    "source": {"type": "string"},
                },
            },
        },
        "piping_class": {"title": "API 570 piping class", "type": "string",
                         "enum": list(CLASS_MAX_INTERVAL_YEARS)},
        "code_max_interval_years": {"title": "Maximum interval (yr), overrides class", **_NUM},
        "structural_minimum_mm": {"title": "Structural minimum thickness (mm)", **_NUM},
        "mechanical_allowance_mm": {"title": "Thread or groove allowance (mm)", **_NUM},
        "corrosion_allowance_mm": {"title": "Corrosion allowance inside t-min (mm)", **_NUM},
        "y": {"title": "Coefficient Y (-)", **_NUM},
        "weld_strength_factor": {"title": "Weld strength reduction factor W (-)", **_NUM},
        "required_remaining_life_years": {"title": "Required remaining life (yr)", **_NUM, "minimum": 0},
    },
}


def run_tool(arguments: Any) -> dict[str, Any]:
    """JSON in, JSON out. Bad input returns ``status: "refused"`` with the reason."""
    base = {
        "tool": TOOL_NAME,
        "method_references": list(METHOD_REFERENCES),
        "notice": NOTICE,
    }
    try:
        if not isinstance(arguments, dict):
            raise TypeError("arguments must be a JSON object")
        unknown = sorted(set(arguments) - set(TOOL_INPUT_SCHEMA["properties"]))
        if unknown:
            raise ValueError(f"unknown input(s): {', '.join(unknown)}")
        missing = [k for k in TOOL_INPUT_SCHEMA["required"] if arguments.get(k) is None]
        if missing:
            raise ValueError(f"missing input(s): {', '.join(missing)}")
        result = assess_piping(**arguments)
    except (TypeError, ValueError) as exc:
        return {**base, "status": "refused", "reason": str(exc), "result": None,
                "warnings": [], "assumptions": []}
    warnings = result.pop("warnings")
    assumptions = result.pop("assumptions")
    return {**base, "status": "ok", "result": result,
            "warnings": warnings, "assumptions": assumptions}


__all__ = [
    "CLASS_MAX_INTERVAL_YEARS",
    "Candidate",
    "DatedRates",
    "Reading",
    "TOOL_INPUT_SCHEMA",
    "TminResult",
    "assess_piping",
    "code_max_interval",
    "corrosion_rates",
    "next_inspection_date",
    "parse_readings",
    "piping_tmin",
    "run_tool",
    "years_between",
]
