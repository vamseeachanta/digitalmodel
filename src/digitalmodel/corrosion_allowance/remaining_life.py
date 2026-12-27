"""API 570 / API 579 remaining life from thickness readings.

The arithmetic is :mod:`digitalmodel.asset_integrity.inspection_planning`
(``corrosion_rate_mm_yr`` and ``plan_inspection``); this module binds it to the
corrosion register so each result carries its clause references:

    rate           = (t_previous - t_actual) / years_between     API 570 7.1.2
    remaining life = (t_actual - t_required) / rate              API 570 7.2
    interval       = min(half the remaining life, class maximum) API 570 6.3.3, Table 1
    FCA            = rate x future time                          API 579 Annex 2C (2C.2.8, 2C.2.9)

Thickness in mm, time in years. Clause references are ``to verify``.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.asset_integrity.inspection_planning import (
    InspectionPlan,
    corrosion_rate_mm_yr,
    plan_inspection,
)
from digitalmodel.common.validate import non_negative, positive
from digitalmodel.corrosion_allowance.sources import load_register

RATE_KEY = "api570.rate.two_readings"
LIFE_KEY = "api570.remaining_life"
INTERVAL_KEY = "api570.interval.class2_max"
FCA_KEY = "api579.fca"


@dataclass(frozen=True)
class RemainingLife:
    t_previous_mm: float
    t_actual_mm: float
    years_between: float
    t_required_mm: float
    rate_mm_per_yr: float
    plan: InspectionPlan
    basis: tuple[str, ...]

    @property
    def remaining_life_yr(self) -> float:
        """Years to ``t_required``; ``inf`` at a zero rate, 0 at or below ``t_required``."""
        rl = self.plan.remaining_life_years
        return math.inf if rl is None else rl


def rate_from_readings(t_previous_mm: float, t_actual_mm: float, years_between: float) -> float:
    """Wall-loss rate (mm/yr) from two thickness readings (API 570 7.1.2)."""
    for name, v in (("t_previous_mm", t_previous_mm), ("t_actual_mm", t_actual_mm)):
        if not math.isfinite(v) or v < 0.0:
            raise ValueError(f"{name} must be finite and >= 0, got {v}")
    return corrosion_rate_mm_yr(t_previous_mm, t_actual_mm, years_between)


def remaining_life_api570(
    t_previous_mm: float,
    t_actual_mm: float,
    years_between: float,
    t_required_mm: float,
    max_interval_yr: float | None = None,
) -> RemainingLife:
    """Rate from two readings, remaining life and next thickness interval.

    ``max_interval_yr`` may shorten the registered Class 2 maximum. A thickness
    gain between readings (negative rate) raises ``ValueError``: it signals a
    measurement problem, not a negative wall loss.
    """
    reg = load_register()
    class_max = float(reg[INTERVAL_KEY].require())
    if max_interval_yr is None:
        max_interval_yr = class_max
    else:
        max_interval_yr = min(positive("max_interval_yr", max_interval_yr), class_max)
    rate = rate_from_readings(t_previous_mm, t_actual_mm, years_between)
    if rate < 0.0:
        raise ValueError(
            f"thickness increased between readings ({t_previous_mm} -> {t_actual_mm} mm); "
            "check the readings before computing a rate"
        )
    plan = plan_inspection(t_actual_mm, t_required_mm, max_interval_yr, corrosion_rate=rate)
    basis = tuple(reg[k].cite() for k in (RATE_KEY, LIFE_KEY, INTERVAL_KEY))
    return RemainingLife(t_previous_mm, t_actual_mm, years_between, t_required_mm, rate, plan, basis)


def future_corrosion_allowance(rate_mm_per_yr: float, years: float) -> float:
    """API 579 future corrosion allowance (Annex 2C), FCA = rate x years (mm)."""
    return non_negative("rate_mm_per_yr", rate_mm_per_yr) * non_negative("years", years)
