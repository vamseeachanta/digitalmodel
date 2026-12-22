"""Proportional weather allowance for ordered installation phases."""

from collections.abc import Mapping
from dataclasses import dataclass
from math import isfinite
from numbers import Real

from digitalmodel.common.limits import within_limit


@dataclass(frozen=True)
class PhaseEstimate:
    name: str
    work_h: float
    elapsed_h: float | None

    @property
    def standby_h(self) -> float | None:
        return None if self.elapsed_h is None else self.elapsed_h - self.work_h


@dataclass(frozen=True)
class SequenceEstimate:
    phases: tuple[PhaseEstimate, ...]
    weather_pct: float
    available_pct: float
    dynamic_load_te: float
    capacity_te: float

    @property
    def work_h(self) -> float:
        return sum(phase.work_h for phase in self.phases)

    @property
    def elapsed_h(self) -> float | None:
        total = 0.0
        for phase in self.phases:
            if phase.elapsed_h is None:
                return None
            total += phase.elapsed_h
        return total

    @property
    def standby_h(self) -> float | None:
        elapsed = self.elapsed_h
        return None if elapsed is None else elapsed - self.work_h


def _finite(value: float) -> bool:
    return isinstance(value, Real) and not isinstance(value, bool) and isfinite(value)


def estimate_sequence(
    work_h: Mapping[str, float],
    *,
    weather_pct: float,
    dynamic_load_te: float,
    capacity_te: float,
) -> SequenceEstimate:
    """Budget productive hours in input order under one common wave envelope.

    Supply the weighted percentage from weather_window_operability and
    the governing crane rating at the lift radius. The proportional model in
    examples/marine_ops/wow1_weather_downtime credits work at a constant
    fraction of elapsed time. Scatter counts cannot establish persistence,
    a start time or an uninterrupted lift window.

    An overload vetoes the entire sequence without changing the weather
    statistic. Zero usable availability gives no finite duration (None).
    """
    if not work_h or any(
        not isinstance(name, str) or not name.strip() for name in work_h
    ):
        raise ValueError("provide at least one named phase")
    if any(not _finite(hours) or hours <= 0 for hours in work_h.values()):
        raise ValueError("phase hours must be finite and positive")
    if not _finite(weather_pct) or not 0 <= weather_pct <= 100:
        raise ValueError("weather_pct must be between 0 and 100")
    if any(not _finite(t) or t <= 0 for t in (dynamic_load_te, capacity_te)):
        raise ValueError("dynamic load and crane capacity must be finite and positive")

    available = weather_pct if within_limit(dynamic_load_te, capacity_te) else 0.0
    fraction = available / 100
    phases = tuple(
        PhaseEstimate(name, hours, hours / fraction if fraction else None)
        for name, hours in work_h.items()
    )
    return SequenceEstimate(
        phases, weather_pct, available, dynamic_load_te, capacity_te
    )
