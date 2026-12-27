# ABOUTME: Condition-based inspection-interval planning (API 510/570/653).
# ABOUTME: Remaining life from corrosion rate + half-life inspection interval.
"""Inspection planning — remaining life and next-inspection interval.

Condition-based (thickness/corrosion) inspection planning per the API
510 (pressure vessels) / 570 (piping) / 653 (tanks) approach:

    corrosion_rate = (t_previous - t_current) / years_between      [mm/yr]
    remaining_life = (t_current - t_required) / corrosion_rate     [yr]
    next_interval  = min(remaining_life / 2, code_max_interval)    [yr]

With an initial (baseline) reading as well, API 570 defines two rates:
long-term (initial to current) and short-term (previous to current). Section
numbers, as API's public material gives them: rates §7.1.2, remaining life
§7.2, intervals §6.3.3 and Table 1 (Piping Inspector Body of Knowledge for the
5th edition, February 2024; Addendum 1 (2017) to the 4th edition (2016), the
edition the atlas register records, also puts the short-term equation in
§7.1.2). The licensed text was not checked here.

Taking the larger of the two rates is this screen's own conservative choice,
so a recent spike is not averaged away and a slowing rate does not hide the
longer history. No public API material showed that the code requires the
larger rate.

When both rates show wall gain (neither shows loss), the readings are
unresolved. The screen then grants no pass. A wall at or below t_min still
fails at once; any other wall raises ``ValueError`` asking for the readings
to be verified, as a single negative two-point rate already does.

The "half-life rule" sets the next inspection at no more than half the
remaining life, capped by the code maximum interval. The component is flagged
for repair/retirement when the current thickness is already at or below the
minimum required thickness.

References: API 510 (pressure vessel inspection), API 570 (piping inspection),
API 653 (tank inspection) — remaining-life and inspection-interval rules.
"""

from __future__ import annotations

import json
import math
from dataclasses import asdict, dataclass
from pathlib import Path
from typing import Any

from digitalmodel.common.limits import within_limit
from digitalmodel.common import validate as _v


@dataclass
class InspectionPlan:
    standard: str
    corrosion_rate_mm_yr: float | None
    corrosion_allowance_remaining_mm: float
    remaining_life_years: float | None  # None => unbounded at an explicit zero rate
    half_life_interval_years: float | None
    code_max_interval_years: float
    next_inspection_interval_years: float
    screening_status: str
    notes: list[str]


def corrosion_rate_mm_yr(
    previous_mm: float, current_mm: float, years_between: float
) -> float:
    """Long-term corrosion rate from two thickness readings."""
    # Signed floats before subtracting: unsigned NumPy readings would wrap.
    previous_mm = _v.non_negative("previous_mm", previous_mm)
    current_mm = _v.non_negative("current_mm", current_mm)
    years_between = _v.real("years_between", years_between)
    if not math.isfinite(years_between) or years_between <= 0.0:
        raise ValueError("years_between must be finite and positive")
    return (previous_mm - current_mm) / years_between


@dataclass
class CorrosionRates:
    long_term_mm_yr: float
    short_term_mm_yr: float
    governing_mm_yr: float
    # "long-term" | "short-term" | "none" (both rates exactly zero) |
    # "unresolved" (wall gain, no loss on either rate: not a measured zero)
    governing_basis: str
    notes: list[str]


def api570_corrosion_rates(
    initial_mm: float,
    previous_mm: float,
    current_mm: float,
    years_since_initial: float,
    years_since_previous: float,
) -> CorrosionRates:
    """Long-term and short-term rates (API 570 §7.1.2).

    The larger governs: the screen's choice, not a quoted code rule. When
    neither rate shows loss and at least one shows gain, the basis is
    ``"unresolved"``. The 0.0 rate it then reports is a floor, not a
    measurement.
    """
    # Signed floats before subtracting: unsigned NumPy readings would wrap.
    initial_mm = _v.real("initial_mm", initial_mm)
    previous_mm = _v.real("previous_mm", previous_mm)
    current_mm = _v.real("current_mm", current_mm)
    years_since_initial = _v.real("years_since_initial", years_since_initial)
    years_since_previous = _v.real("years_since_previous", years_since_previous)
    for name, wall in (
        ("initial_mm", initial_mm),
        ("previous_mm", previous_mm),
        ("current_mm", current_mm),
    ):
        if not math.isfinite(wall) or wall <= 0.0:
            raise ValueError(f"{name} must be finite and positive")
    if not (math.isfinite(years_since_previous) and years_since_previous > 0.0):
        raise ValueError("years_since_previous must be finite and positive")
    if not (math.isfinite(years_since_initial) and years_since_initial > years_since_previous):
        raise ValueError("years_since_initial must be finite and exceed years_since_previous")

    long_term = (initial_mm - current_mm) / years_since_initial
    short_term = (previous_mm - current_mm) / years_since_previous
    return _governing_rates(long_term, short_term)


def _governing_rates(long_term: float, short_term: float) -> CorrosionRates:
    """Apply the same rate selection and wall-gain rule to dated and elapsed inputs."""
    long_term = _v.finite("long-term rate", long_term)
    short_term = _v.finite("short-term rate", short_term)
    notes: list[str] = []
    for label, rate in (("long-term", long_term), ("short-term", short_term)):
        if rate < 0.0:
            notes.append(f"{label} rate is negative (wall gain) — check the readings")
    governing = max(long_term, short_term, 0.0)
    if governing == 0.0 and min(long_term, short_term) < 0.0:
        basis = "unresolved"
        notes.append(
            "wall gain with no measured loss — rate unresolved, verify the "
            "readings (0.0 is a floor, not a measured zero)"
        )
    elif governing == 0.0:
        basis = "none"
        notes.append("no measurable metal loss — governing rate taken as zero")
    else:
        basis = "short-term" if short_term >= long_term else "long-term"
        notes.append(
            f"governing rate {governing:.4g} mm/yr is the {basis} rate "
            f"(long-term {long_term:.4g}, short-term {short_term:.4g} mm/yr; "
            "API 570 §7.1.2 rates; using the larger is this screen's choice)"
        )
    return CorrosionRates(long_term, short_term, governing, basis, notes)


def plan_inspection(
    current_mm: float,
    required_mm: float,
    code_max_interval_years: float,
    corrosion_rate: float | None = None,
    previous_mm: float | None = None,
    years_between: float | None = None,
    required_remaining_life_years: float | None = None,
    initial_mm: float | None = None,
    years_since_initial: float | None = None,
) -> InspectionPlan:
    """Remaining life and next-inspection interval (API 510/570/653)."""
    # Signed floats before any subtraction: unsigned NumPy readings would wrap
    # (uint16 9 - 10 gives 65535), turning a wall below t_min into a pass.
    current_mm = _v.real("current_mm", current_mm)
    required_mm = _v.real("required_mm", required_mm)
    code_max_interval_years = _v.real("code_max_interval_years", code_max_interval_years)
    corrosion_rate = None if corrosion_rate is None else _v.real("corrosion_rate", corrosion_rate)
    previous_mm = None if previous_mm is None else _v.real("previous_mm", previous_mm)
    years_between = None if years_between is None else _v.real("years_between", years_between)
    if required_remaining_life_years is not None:
        required_remaining_life_years = _v.non_negative(
            "required_remaining_life_years", required_remaining_life_years
        )
    initial_mm = None if initial_mm is None else _v.real("initial_mm", initial_mm)
    if years_since_initial is not None:
        years_since_initial = _v.real("years_since_initial", years_since_initial)
    if not all(math.isfinite(wall) and wall > 0.0 for wall in (current_mm, required_mm)):
        raise ValueError("current_mm and required_mm must be finite and positive")
    if not math.isfinite(code_max_interval_years) or code_max_interval_years <= 0.0:
        raise ValueError("code_max_interval_years must be finite and positive")
    if corrosion_rate is not None and (previous_mm is not None or years_between is not None):
        raise ValueError("supply corrosion_rate or previous_mm and years_between, not both")

    rate_notes: list[str] = []
    unresolved_gain = False
    if (initial_mm is None) != (years_since_initial is None):
        raise ValueError("supply initial_mm and years_since_initial together")
    if initial_mm is not None:
        if corrosion_rate is not None or previous_mm is None or years_between is None:
            raise ValueError(
                "initial_mm needs previous_mm and years_between, and no corrosion_rate"
            )
        rates = api570_corrosion_rates(
            initial_mm, previous_mm, current_mm, years_since_initial, years_between
        )
        rate_notes = rates.notes
        if rates.governing_basis == "unresolved":
            # Wall gain on the readings is not a measured zero: no rate.
            unresolved_gain = True
        else:
            corrosion_rate = rates.governing_mm_yr
    elif corrosion_rate is None and previous_mm is not None and years_between is not None:
        corrosion_rate = corrosion_rate_mm_yr(previous_mm, current_mm, years_between)
    if corrosion_rate is not None and (not math.isfinite(corrosion_rate) or corrosion_rate < 0.0):
        raise ValueError("corrosion_rate must be finite and non-negative (metal loss)")

    return _plan_from_margin(
        current_mm - required_mm, code_max_interval_years, corrosion_rate,
        required_remaining_life_years, rate_notes, unresolved_gain,
    )


def _plan_from_margin(
    allowance_remaining: float,
    code_max_interval_years: float,
    corrosion_rate: float | None,
    required_remaining_life_years: float | None,
    rate_notes: list[str],
    unresolved_gain: bool,
) -> InspectionPlan:
    """Apply the inspection rules to a validated margin and rate history."""
    notes = list(rate_notes)

    if allowance_remaining <= 0.0:
        # Already at or below the minimum required thickness.
        return InspectionPlan(
            standard="API 510 / 570 / 653",
            corrosion_rate_mm_yr=corrosion_rate,
            corrosion_allowance_remaining_mm=allowance_remaining,
            remaining_life_years=0.0,
            half_life_interval_years=0.0,
            code_max_interval_years=code_max_interval_years,
            next_inspection_interval_years=0.0,
            screening_status="fail",
            notes=notes
            + ["current thickness at or below t_min — repair/retire/re-rate now"],
        )

    if unresolved_gain:
        # Same outcome as a negative two-point rate: no pass on unverified
        # readings. The t_min failure above still comes first.
        raise ValueError(
            "readings show wall gain with no measured loss on the API 570 rates; "
            "verify the readings, or give a verified corrosion_rate in place of "
            "the readings — no pass granted"
        )
    if corrosion_rate is None:
        raise ValueError("supply corrosion_rate, or previous_mm and years_between to derive it")
    if corrosion_rate == 0.0:
        # Not corroding: remaining life is unbounded; interval = code maximum.
        notes.append("corrosion rate is zero — interval set by the code maximum")
        return InspectionPlan(
            standard="API 510 / 570 / 653",
            corrosion_rate_mm_yr=0.0,
            corrosion_allowance_remaining_mm=allowance_remaining,
            remaining_life_years=None,
            half_life_interval_years=None,
            code_max_interval_years=code_max_interval_years,
            next_inspection_interval_years=code_max_interval_years,
            screening_status="pass",
            notes=notes,
        )

    remaining_life = allowance_remaining / corrosion_rate
    if not math.isfinite(remaining_life):
        raise ValueError("remaining life at a positive corrosion_rate must be finite")
    half_life = remaining_life / 2.0
    next_interval = min(half_life, code_max_interval_years)
    if half_life < code_max_interval_years:
        notes.append("half-life rule governs (below the code maximum interval)")
    else:
        notes.append("code maximum interval governs")

    status = "pass"
    if (
        required_remaining_life_years is not None
        and not within_limit(required_remaining_life_years, remaining_life)
    ):
        status = "fail"
        notes.append(
            f"remaining life {remaining_life:.1f} yr < "
            f"required {required_remaining_life_years:.1f} yr"
        )

    return InspectionPlan(
        standard="API 510 / 570 / 653",
        corrosion_rate_mm_yr=corrosion_rate,
        corrosion_allowance_remaining_mm=allowance_remaining,
        remaining_life_years=remaining_life,
        half_life_interval_years=half_life,
        code_max_interval_years=code_max_interval_years,
        next_inspection_interval_years=next_interval,
        screening_status=status,
        notes=notes,
    )


def router(cfg: dict) -> dict:
    settings = cfg.get("inspection_planning") if isinstance(cfg, dict) else None
    if not isinstance(settings, dict):
        raise ValueError("inspection_planning must be a mapping")
    thickness = settings.get("thickness")
    if not isinstance(thickness, dict) or not {"current_mm", "required_mm"} <= thickness.keys():
        raise ValueError("thickness requires current_mm and required_mm")
    corrosion = settings.get("corrosion", {})
    design = settings.get("design", {})
    for name, section in (("corrosion", corrosion), ("design", design)):
        if not isinstance(section, dict):
            raise ValueError(f"{name} must be a mapping")

    # Values go to the planner as given: its scalar checks reject a YAML
    # boolean, which float() here would turn into 1.0 or 0.0.
    plan = plan_inspection(
        current_mm=thickness["current_mm"],
        required_mm=thickness["required_mm"],
        code_max_interval_years=design.get("code_max_interval_years", 10.0),
        corrosion_rate=corrosion.get("rate_mm_per_year"),
        previous_mm=corrosion.get("previous_mm"),
        years_between=corrosion.get("years_between"),
        required_remaining_life_years=design.get("required_remaining_life_years"),
        initial_mm=corrosion.get("initial_mm"),
        years_since_initial=corrosion.get("years_since_initial"),
    )

    payload = {**settings, "result": asdict(plan)}
    payload["screening_status"] = plan.screening_status
    payload["summary_json"] = str(
        _write_summary(cfg, settings.get("outputs", {}), payload)
    )
    cfg["inspection_planning"] = payload
    cfg["screening_status"] = plan.screening_status
    return cfg


def _write_summary(cfg: dict, output_cfg: dict, payload: dict[str, Any]) -> Path:
    directory = Path(output_cfg.get("directory", "results/inspection_planning"))
    if not directory.is_absolute():
        directory = Path(cfg.get("_config_dir_path", Path.cwd())) / directory
    directory.mkdir(parents=True, exist_ok=True)
    summary_path = directory / output_cfg.get(
        "summary_json", "inspection_planning_summary.json"
    )
    summary_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    return summary_path
