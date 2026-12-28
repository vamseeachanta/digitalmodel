# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Sum independent scalar well profiles over a finite field-time horizon.

Time and start days are days, rates are bbl/day, volumes are bbl and nominal
initial decline is in 1/day. Elapsed well time is field time minus start
day. Each well may specify a terminal oil rate. There is no facility cap,
interference or inferred reserves constraint.
Schedules are consumed once and validated in full, including inactive wells.
Finite negative field times and empty schedules return zero after validation.
"""

import math
from collections.abc import Callable, Iterable
from dataclasses import dataclass

from digitalmodel.marine_ops.arps import arps_cumulative

from .production_profile import _validate_number, cumulative_production, rate_at_time


@dataclass(frozen=True)
class WellSchedule:
    """Immutable start day and caller-supplied scalar profile parameters.

    Durations/start are days, plateau rate is bbl/day, decline is 1/day.
    The Arps exponent b ranges from 0 (exponential) to 1 (harmonic).
    A positive economic limit shuts in only the declining tail.
    All values must be finite nonnegative real numbers, excluding booleans.
    Validation occurs when a field total is requested, including future wells.
    """

    start_day: float
    ramp_duration_days: float
    plateau_duration_days: float
    plateau_rate_bbl_per_day: float
    decline_rate_per_day: float
    b_factor: float = 0.0
    economic_limit_bbl_per_day: float = 0.0


def _parameters(well: WellSchedule) -> dict[str, float]:
    return dict(
        ramp_duration_days=well.ramp_duration_days,
        plateau_duration_days=well.plateau_duration_days,
        plateau_rate_bbl_per_day=well.plateau_rate_bbl_per_day,
        decline_rate_per_day=well.decline_rate_per_day,
        b_factor=well.b_factor,
        economic_limit_bbl_per_day=well.economic_limit_bbl_per_day,
    )


def _field_total(
    time_days: float,
    wells: Iterable[WellSchedule],
    scalar: Callable[..., float],
) -> float:
    _validate_number("time_days", time_days, signed=True)
    contributions = []
    for well in wells:
        _validate_number("start_day", well.start_day)
        # Avoid subtracting a large start day from an already negative time.
        # The scalar functions validate inactive profiles before returning zero.
        elapsed = time_days if time_days < 0 else float(time_days) - float(well.start_day)
        contributions.append(scalar(elapsed, **_parameters(well)))
    return math.fsum(contributions)


def field_rate_at_time(time_days: float, wells: Iterable[WellSchedule]) -> float:
    """Return summed instantaneous rates in bbl/day at finite field time.

    Wells contribute zero before startup. At startup, a zero ramp jumps to
    peak; otherwise rate is zero. Ramp and plateau endpoints retain the peak.
    Zero plateau starts decline at ramp end; zero decline holds the peak.

    Raises:
        ValueError: Time is nonfinite, non-real or boolean, or any well has an
            invalid start day or scalar profile, even when it is inactive.
    """
    return _field_total(time_days, wells, rate_at_time)


def field_cumulative_production(
    time_days: float, wells: Iterable[WellSchedule]
) -> float:
    """Return summed finite-horizon production through field time, in bbl.

    Each well integrates from its own startup; its volume at startup is zero.
    Partial ramps, plateaus and Arps tails use the analytic scalar API.
    This volume has no reserves qualification or infinite-tail EUR meaning.

    Raises:
        ValueError: Time is nonfinite, non-real or boolean, or any well has an
            invalid start day or scalar profile, even when it is inactive.
    """
    return _field_total(time_days, wells, cumulative_production)


def estimated_ultimate_recovery(
    wells: Iterable[WellSchedule], *, end_day: float | None = None
) -> float:
    """Oil EUR in bbl through final abandonment, including ramp and plateau.

    Supply end_day for a fixed field cessation date. Otherwise integrate each
    well to its economic limit or the asymptote. Positive constant production
    and unlimited harmonic tails have no finite asymptote.
    """
    if end_day is not None:
        _validate_number("end_day", end_day)
        total = field_cumulative_production(end_day, wells)
    else:
        volumes = []
        for well in wells:
            _validate_number("start_day", well.start_day)
            rate_at_time(0, **_parameters(well))  # validate before extrapolation
            peak = float(well.plateau_rate_bbl_per_day)
            tail = arps_cumulative(
                peak,
                well.decline_rate_per_day,
                well.b_factor,
                math.inf,
                well.economic_limit_bbl_per_day,
            )
            volumes.append(
                peak * (float(well.ramp_duration_days) / 2 + float(well.plateau_duration_days)) + tail
            )
        total = math.fsum(volumes)
    if not math.isfinite(total):
        raise ValueError("Unbounded EUR requires a finite end_day or economic limit")
    return total


def optimize_plateau(
    candidates: Iterable[WellSchedule],
    *,
    minimum_recovery_bbl: float,
    end_day: float | None = None,
) -> WellSchedule:
    """Maximize plateau rate subject to a minimum field oil recovery.

    Each candidate is a whole-field profile. The caller supplies the change
    in duration and decline with rate from reservoir scenarios. A candidate
    must reach peak before abandonment. Prefer higher EUR at equal rates,
    then the first supplied scenario.
    """
    _validate_number("minimum_recovery_bbl", minimum_recovery_bbl)
    best = None
    best_key = None
    for candidate in candidates:
        eur = estimated_ultimate_recovery([candidate], end_day=end_day)
        if (
            end_day is not None
            and float(candidate.start_day) + float(candidate.ramp_duration_days) >= float(end_day)
        ):
            continue
        key = (candidate.plateau_rate_bbl_per_day, eur)
        if eur >= minimum_recovery_bbl and (best_key is None or key > best_key):
            best, best_key = candidate, key
    if best is None:
        raise ValueError("No plateau candidate meets minimum_recovery_bbl")
    return best
