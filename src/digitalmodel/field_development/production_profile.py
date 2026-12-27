# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Field production profiles and analytic cumulative volumes.

Time is measured in days from the start of the ramp (t=0); rates are bbl/day,
nominal initial decline D is per day, and cumulative volume is bbl.
All profile parameters are supplied by the caller, with no economic defaults.
Finite negative times return zero, after validation of the entire profile.

For ramp duration R, plateau duration P and plateau rate Q, the segments are
q(t)=Q*t/R during the ramp, q(t)=Q during the plateau, then
an Arps tail with exponent b (default 0, exponential). A zero ramp starts
immediately at Q. A zero plateau starts decline at the ramp end.
D=0 holds Q indefinitely after the ramp.
Nonnegative finite real parameters are required; booleans are not parameters.

Mathematical basis:
    OpenStax Calculus Volume 1, section 6.8, Exponential Growth and Decay:
    dq/dt=-D*q with q(0)=Q gives q(s)=Q*exp(-D*s).
    https://openstax.org/books/calculus-volume-1/pages/6-8-exponential-growth-and-decay

    Section 5.2, The Definite Integral, supplies the accumulation basis:
    N(t)=integral(q(u) du), so (bbl/day)*day=bbl. Ramp area is Q*R/2,
    plateau area is Q*P, and exponential tail area is Q*(1-exp(-D*s))/D. The factor
    1/2 follows from integral(u du)=u**2/2; zero is the startup baseline.
    https://openstax.org/books/calculus-volume-1/pages/5-2-the-definite-integral

An optional terminal rate shuts in the declining tail only. Very large
volumes can exceed the floating point representable range.
"""

from __future__ import annotations

import math
from collections.abc import Iterable, Sequence
from dataclasses import dataclass
from numbers import Real
from typing import TYPE_CHECKING

from digitalmodel.marine_ops.arps import arps_cumulative, arps_rate

if TYPE_CHECKING:
    from .production_schedule import WellSchedule


def _validate_number(name: str, value: float, *, signed: bool = False) -> None:
    try:
        valid = (
            isinstance(value, Real)
            and not isinstance(value, bool)
            and math.isfinite(value)
            and (signed or value >= 0.0)
        )
    except OverflowError:
        valid = False
    if not valid:
        requirement = "finite" if signed else "finite nonnegative"
        raise ValueError(f"{name} must be a {requirement} real number")


def _validate_profile(
    time_days: float,
    ramp: float,
    plateau: float,
    peak: float,
    decline: float,
    b: float,
    limit: float,
) -> tuple[float, ...]:
    _validate_number("time_days", time_days, signed=True)
    _validate_number("ramp_duration_days", ramp)
    _validate_number("plateau_duration_days", plateau)
    _validate_number("plateau_rate_bbl_per_day", peak)
    _validate_number("decline_rate_per_day", decline)
    _validate_number("b_factor", b)
    _validate_number("economic_limit_bbl_per_day", limit)
    if b > 1:
        raise ValueError("b_factor must be in [0, 1]")
    if limit and limit >= peak:
        raise ValueError("economic_limit_bbl_per_day must be below peak rate")
    # Widen validated NumPy scalars before segment arithmetic.
    return tuple(map(float, (time_days, ramp, plateau, peak, decline, b, limit)))


def _scaled_product_ratio(factors: tuple[float, ...], divisor: float = 1.0) -> float:
    """Combine finite nonnegative ramp factors before rounding the exponent."""
    mantissa, exponent = math.frexp(divisor)
    mantissa = 1.0 / mantissa
    exponent = -exponent
    for factor in factors:
        fraction, shift = math.frexp(factor)
        mantissa *= fraction
        exponent += shift
    try:
        return math.ldexp(mantissa, exponent)
    except OverflowError:
        # A cumulative volume may exceed the representable floating range.
        return math.inf


def rate_at_time(
    time_days: float,
    *,
    ramp_duration_days: float,
    plateau_duration_days: float,
    plateau_rate_bbl_per_day: float,
    decline_rate_per_day: float,
    b_factor: float = 0.0,
    economic_limit_bbl_per_day: float = 0.0,
) -> float:
    """Return the instantaneous production rate in bbl/day.

    Args:
        time_days: Finite elapsed days from the ramp start; negatives give zero.
        ramp_duration_days: Nonnegative time to reach the plateau rate, in days.
        plateau_duration_days: Nonnegative duration at the plateau rate, in days.
        plateau_rate_bbl_per_day: Nonnegative peak rate, in bbl/day.
        decline_rate_per_day: Nonnegative nominal initial decline, in 1/day.
        b_factor: Arps exponent from 0 (exponential) to 1 (harmonic).
        economic_limit_bbl_per_day: Shut in below this rate during decline.

    Returns:
        Rate in bbl/day. With a zero ramp, the rate at time zero is the peak.

    Raises:
        ValueError: An argument is nonfinite, non-real or a boolean, or a profile
            parameter is negative. Negative finite times are accepted.
    """
    (
        time_days, ramp_duration_days, plateau_duration_days, plateau_rate_bbl_per_day,
        decline_rate_per_day, b_factor, economic_limit_bbl_per_day,
    ) = _validate_profile(
        time_days,
        ramp_duration_days,
        plateau_duration_days,
        plateau_rate_bbl_per_day,
        decline_rate_per_day,
        b_factor,
        economic_limit_bbl_per_day,
    )

    if time_days < 0.0:
        return 0.0
    if time_days < ramp_duration_days:
        return _scaled_product_ratio(
            (plateau_rate_bbl_per_day, time_days), ramp_duration_days
        )
    after_ramp = time_days - ramp_duration_days
    if after_ramp <= plateau_duration_days:
        return plateau_rate_bbl_per_day
    decline_days = after_ramp - plateau_duration_days
    rate = arps_rate(
        plateau_rate_bbl_per_day, decline_rate_per_day, b_factor, decline_days
    )
    if math.isclose(rate, economic_limit_bbl_per_day, rel_tol=1e-14):
        return economic_limit_bbl_per_day
    return rate if rate >= economic_limit_bbl_per_day else 0.0


def cumulative_production(
    time_days: float,
    *,
    ramp_duration_days: float,
    plateau_duration_days: float,
    plateau_rate_bbl_per_day: float,
    decline_rate_per_day: float,
    b_factor: float = 0.0,
    economic_limit_bbl_per_day: float = 0.0,
) -> float:
    """Return analytic production from time zero through time_days, in bbl.

    Args:
        time_days: Finite elapsed days from the ramp start; negatives give zero.
        ramp_duration_days: Nonnegative time to reach the plateau rate, in days.
        plateau_duration_days: Nonnegative duration at the plateau rate, in days.
        plateau_rate_bbl_per_day: Nonnegative peak rate, in bbl/day.
        decline_rate_per_day: Nonnegative nominal initial decline, in 1/day.
        b_factor: Arps exponent from 0 (exponential) to 1 (harmonic).
        economic_limit_bbl_per_day: Shut in below this rate during decline.

    Returns:
        Cumulative volume in bbl, including partial segments. For zero decline,
        the tail is a rectangle; expm1 avoids cancellation near that limit.

    Raises:
        ValueError: An argument is nonfinite, non-real or a boolean, or a profile
            parameter is negative. Negative finite times are accepted.
    """
    (
        time_days, ramp_duration_days, plateau_duration_days, plateau_rate_bbl_per_day,
        decline_rate_per_day, b_factor, economic_limit_bbl_per_day,
    ) = _validate_profile(
        time_days,
        ramp_duration_days,
        plateau_duration_days,
        plateau_rate_bbl_per_day,
        decline_rate_per_day,
        b_factor,
        economic_limit_bbl_per_day,
    )

    if time_days <= 0.0:
        return 0.0
    if time_days < ramp_duration_days:
        return _scaled_product_ratio(
            (plateau_rate_bbl_per_day, time_days, time_days, 0.5),
            ramp_duration_days,
        )
    ramp_volume = _scaled_product_ratio(
        (plateau_rate_bbl_per_day, ramp_duration_days, 0.5)
    )
    after_ramp = time_days - ramp_duration_days
    plateau_volume = plateau_rate_bbl_per_day * min(after_ramp, plateau_duration_days)
    decline_days = max(after_ramp - plateau_duration_days, 0.0)
    tail_volume = arps_cumulative(
        plateau_rate_bbl_per_day,
        decline_rate_per_day,
        b_factor,
        decline_days,
        economic_limit_bbl_per_day,
    )
    return ramp_volume + plateau_volume + tail_volume


@dataclass(frozen=True)
class GasCap:
    """Independent free gas production starting at the specified field day."""

    start_day: float
    initial_rate_scf_per_day: float
    decline_rate_per_day: float
    b_factor: float = 0.0

    def __post_init__(self) -> None:
        _validate_number("start_day", self.start_day)
        _validate_number("initial_rate_scf_per_day", self.initial_rate_scf_per_day)
        _validate_number("decline_rate_per_day", self.decline_rate_per_day)
        _validate_number("b_factor", self.b_factor)
        if self.b_factor > 1:
            raise ValueError("b_factor must be in [0, 1]")

    def cumulative_scf(self, day: float) -> float:
        """Cumulative gas cap withdrawal at standard conditions."""
        _validate_number("day", day)
        return arps_cumulative(
            self.initial_rate_scf_per_day,
            self.decline_rate_per_day,
            self.b_factor,
            max(0.0, float(day) - float(self.start_day)),
        )


@dataclass(frozen=True)
class ProductionPeriod:
    """Surface volumes in one field interval. Solution gas is part of associated gas."""

    start_day: float
    end_day: float
    oil_bbl: float
    cumulative_oil_bbl: float
    water_bbl: float
    associated_gas_scf: float
    solution_gas_scf: float
    gas_cap_scf: float

    def __post_init__(self) -> None:
        for name, value in vars(self).items():
            _validate_number(name, value)
        if self.end_day <= self.start_day:
            raise ValueError("end_day must follow start_day")
        if self.oil_bbl > self.cumulative_oil_bbl:
            raise ValueError("Period oil cannot exceed cumulative oil")
        if self.solution_gas_scf > self.associated_gas_scf:
            raise ValueError("Solution gas cannot exceed associated gas")
        _validate_number("gas_scf", self.gas_scf)

    @property
    def gas_scf(self) -> float:
        return self.associated_gas_scf + self.gas_cap_scf

    @property
    def oil_rate_bbl_per_day(self) -> float:
        return self.oil_bbl / (self.end_day - self.start_day)

    @property
    def gas_rate_scf_per_day(self) -> float:
        return self.gas_scf / (self.end_day - self.start_day)

    @property
    def water_rate_bbl_per_day(self) -> float:
        return self.water_bbl / (self.end_day - self.start_day)

    @property
    def watercut_fraction(self) -> float:
        """Volume-weighted watercut, zero for a dry interval."""
        liquid = self.oil_bbl + self.water_bbl
        return self.water_bbl / liquid if liquid else 0.0


def generate_production_profile(
    wells: Iterable[WellSchedule],
    *,
    period_ends_days: Iterable[float],
    watercut_knots: Sequence[tuple[float, float]] | None = None,
    associated_gor_scf_per_bbl: float | None = None,
    solution_gor_scf_per_bbl: float = 0.0,
    gas_cap: GasCap | None = None,
) -> tuple[ProductionPeriod, ...]:
    """Integrate staggered wells over successive intervals beginning at day 0.

    Period boundaries may cross well starts, phase changes and shut-ins.
    Watercut is piecewise linear in field cumulative oil (bbl). Omission
    assumes dry oil. The total associated gas/oil ratio includes solution
    gas and defaults to the solution ratio. Gas cap production is additional.
    For annual DCF include every year end (365, 730, ...) in the grid.
    """
    from .production_schedule import field_cumulative_production
    from .water_production import water_volume

    scheduled = tuple(wells)
    _validate_number("solution_gor_scf_per_bbl", solution_gor_scf_per_bbl)
    if associated_gor_scf_per_bbl is None:
        associated_gor_scf_per_bbl = solution_gor_scf_per_bbl
    _validate_number("associated_gor_scf_per_bbl", associated_gor_scf_per_bbl)
    if solution_gor_scf_per_bbl > associated_gor_scf_per_bbl:
        raise ValueError("Solution GOR cannot exceed total associated GOR")

    periods = []
    start = previous_oil = previous_cap = 0.0
    for end in period_ends_days:
        _validate_number("period_ends_days", end)
        if end <= start:
            raise ValueError("period_ends_days must increase strictly from day 0")
        cumulative = field_cumulative_production(end, scheduled)
        cap = gas_cap.cumulative_scf(end) if gas_cap else 0.0
        oil = cumulative - previous_oil
        water = (
            water_volume(previous_oil, cumulative, watercut_knots)
            if watercut_knots is not None
            else 0.0
        )
        period = ProductionPeriod(
            start,
            end,
            oil,
            cumulative,
            water,
            oil * associated_gor_scf_per_bbl,
            oil * solution_gor_scf_per_bbl,
            cap - previous_cap,
        )
        periods.append(period)
        start, previous_oil, previous_cap = end, cumulative, cap
    if not periods:
        raise ValueError("At least one period end is required")
    return tuple(periods)


def generate_type_curve(
    analog_rates: Iterable[Iterable[float]], *, peak_rate_bbl_per_day: float
) -> tuple[float, ...]:
    """Average peak-normalized analog histories on a common age grid.

    Supply calendar-average rates aligned by field age, one series per field.
    Only periods observed for every field are used. Each field has equal
    weight regardless of size or rate units. Scale the mean to the target peak.
    """
    _validate_number("peak_rate_bbl_per_day", peak_rate_bbl_per_day)
    histories = [tuple(rates) for rates in analog_rates]
    count = min(map(len, histories), default=0)
    if count == 0:
        raise ValueError("Nonempty analog histories are required")
    shapes = []
    for rates in histories:
        for rate in rates:
            _validate_number("analog rate", rate)
        peak = max(rates[:count])
        if peak == 0:
            raise ValueError("Each analog needs production in the common interval")
        shapes.append([rate / peak for rate in rates[:count]])
    mean = [math.fsum(column) / len(shapes) for column in zip(*shapes)]
    peak = max(mean)
    return tuple((value / peak) * peak_rate_bbl_per_day for value in mean)


@dataclass(frozen=True)
class Reserves:
    """Cumulative remaining oil categories in bbl, in order of decreasing certainty."""

    one_p_bbl: float
    two_p_bbl: float
    three_p_bbl: float


def classify_reserves(
    eur_samples_bbl: Iterable[float], *, produced_bbl: float = 0.0
) -> Reserves:
    """Estimate remaining 1P/2P/3P from equally likely field EUR realizations.

    PRMS §2.2.1.2 uses exceedance P90/P50/P10, hence ascending distribution
    quantiles 0.1/0.5/0.9. Linear interpolation is used between samples.
    This screening calculation assumes the caller has established commercial
    eligibility and supplied joint field scenarios, including dependencies.
    """
    from numpy import quantile

    _validate_number("produced_bbl", produced_bbl)
    remaining = []
    for eur in eur_samples_bbl:
        _validate_number("eur_samples_bbl", eur)
        if eur < produced_bbl:
            raise ValueError("EUR cannot be less than produced_bbl")
        remaining.append(eur - produced_bbl)
    if not remaining:
        raise ValueError("At least one EUR sample is required")
    return Reserves(*map(float, quantile(remaining, [0.1, 0.5, 0.9])))
