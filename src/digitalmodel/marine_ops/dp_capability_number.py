"""DP capability numbers on a caller's environment table (#3832).

DNV-ST-0111 reports static (Level 1) station-keeping capability as a DP
capability number per heading: the highest step of a Beaufort-based
environment table, with wind, waves and current rising together, that the
thrusters hold in static balance. The standard's text was not consulted here
(the official edition needs a sign-in), so this reading of the definition is
assumed, from DNV's public description of the service. The table rows, the
environment parameters and the load model are the caller's; no environment
value or load coefficient from the standard is assumed.

At each heading every row's load is the fixed load of ``capability_polar``
with no scaled load, so a row is held or not. The capability number is the
largest number ``n`` such that every row up to and including ``n`` is held.
Rows above the first row not held are not checked: a vessel that loses a
lower step is not credited with a higher one. ``number`` is ``None`` when the
lowest row is not held, and ``failed_number`` is ``None`` when every row is
held. Thrust limits only, as in ``dp_capability``.
"""

from __future__ import annotations

from collections.abc import Callable, Iterable, Mapping, Sequence
from dataclasses import dataclass

from digitalmodel.common.validate import finite, finite_values, non_negative
from digitalmodel.marine_ops.dp_capability import Thruster, _no_thrust_point, capability_polar

__all__ = ["CapabilityNumber", "capability_numbers", "worst_case_capability_numbers"]

EnvironmentLoad = Callable[[float, Mapping[str, float]], Sequence[float]]


@dataclass(frozen=True)
class CapabilityNumber:
    """Capability number at one heading, and the first row not held."""

    heading_deg: float
    number: int | None
    failed_number: int | None


def _zero(_heading: float) -> tuple[float, float, float]:
    return (0.0, 0.0, 0.0)


def _table(environments: Mapping[object, Mapping[str, object]]) -> list[tuple[int, dict]]:
    """Rows sorted by number; numbers whole and nonnegative, values finite and nonnegative."""
    if not isinstance(environments, Mapping) or not environments:
        raise ValueError("environments must be a nonempty mapping of number to parameters")
    rows: dict[int, dict] = {}
    for key, params in environments.items():
        value = non_negative("environment number", key)
        if not value.is_integer():
            raise ValueError(f"environment number must be a whole number, got {key!r}")
        number = int(value)
        if not isinstance(params, Mapping) or not params:
            raise ValueError(f"environment {number} must be a nonempty mapping of parameters")
        if not all(isinstance(name, str) for name in params):
            raise TypeError(f"environment {number} parameter names must be text")
        rows[number] = {name: non_negative(f"environment {number} {name}", v)
                        for name, v in params.items()}
    return sorted(rows.items())


def _numbers(thrusters: Sequence[Thruster], headings: Sequence[float], table: list[tuple[int, dict]],
             load: EnvironmentLoad, n_sides: int) -> list[CapabilityNumber]:
    out = []
    for heading in headings:
        number = failed = None
        for n, env in table:
            def fixed(h, n=n, env=env):
                return finite_values(f"load for environment {n}", load(h, dict(env)))

            if thrusters:
                held = capability_polar(thrusters, [heading], _zero, fixed, n_sides=n_sides)[0]
            else:
                held = _no_thrust_point(heading, fixed, _zero)
            if not held.feasible:
                failed = n
                break
            number = n
        out.append(CapabilityNumber(heading, number, failed))
    return out


def _check(thrusters, headings_deg, environments, load):
    if not thrusters or not all(isinstance(t, Thruster) for t in thrusters):
        raise TypeError("thrusters must be a nonempty sequence of Thruster")
    if len({t.name for t in thrusters}) != len(thrusters):
        raise ValueError("thruster names must be unique")
    if not callable(load):
        raise TypeError("load must be callable as load(heading_deg, environment)")
    return [finite("heading_deg", h) for h in headings_deg], _table(environments)


def capability_numbers(thrusters: Sequence[Thruster], headings_deg: Iterable[float],
                       environments: Mapping[int, Mapping[str, float]], load: EnvironmentLoad,
                       *, n_sides: int = 72) -> list[CapabilityNumber]:
    """Capability number at each heading for the intact thrusters.

    Accepted input: ``thrusters`` a nonempty sequence of ``Thruster`` with
    unique names; each heading a finite real (deg); ``environments`` a
    nonempty mapping from a whole nonnegative number (int, NumPy integer or
    whole float) to a nonempty mapping of text names to finite nonnegative
    reals (for example wind speed, Hs and current); ``load(heading_deg,
    environment)`` returns finite body-frame (Fx kN, Fy kN, Mz kN m) for that
    row. Booleans, NaN, None, complex, time values and text are refused.
    """
    headings, table = _check(thrusters, headings_deg, environments, load)
    return _numbers(thrusters, headings, table, load, n_sides)


def worst_case_capability_numbers(
    thrusters: Sequence[Thruster], failure_groups: Mapping[str, Iterable[str]],
    headings_deg: Iterable[float], environments: Mapping[int, Mapping[str, float]],
    load: EnvironmentLoad, *, n_sides: int = 72,
) -> list[tuple[CapabilityNumber, str]]:
    """Lowest capability number over the failure groups, with the governing group.

    Inputs as in ``capability_numbers``; each group lists the thrusters lost
    together (``dp_capability.failure_groups`` builds them from
    ``redundancy_group``). ``None`` governs every number; on equal numbers
    the first group in order governs.
    """
    headings, table = _check(thrusters, headings_deg, environments, load)
    if not failure_groups:
        raise ValueError("at least one failure group is required")
    known = {t.name for t in thrusters}
    worst: list[tuple[CapabilityNumber, str]] | None = None
    for group, lost in failure_groups.items():
        lost = set(lost)
        if not lost <= known:
            raise ValueError(f"failure group {group!r} names unknown thrusters {sorted(lost - known)}")
        remaining = [t for t in thrusters if t.name not in lost]
        result = _numbers(remaining, headings, table, load, n_sides)
        if worst is None:
            worst = [(r, group) for r in result]
            continue
        worst = [(r, group) if _rank(r) < _rank(w) else (w, g)
                 for r, (w, g) in zip(result, worst)]
    return worst


def _rank(point: CapabilityNumber) -> int:
    """Numbers are nonnegative, so -1 ranks ``None`` below every number."""
    return -1 if point.number is None else point.number
