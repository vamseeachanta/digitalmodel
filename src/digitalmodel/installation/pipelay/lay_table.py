"""Lay table between near and far limits; the solver is a supplied function.

The technique of #4823 (Orcina example E08, rebuilt from its description only):

1. Evaluate the base position. It shall meet every criterion.
2. Move the line end in fixed steps each way until a criterion fails. The last
   passing positions are the near and far limits.
3. Evaluate a set number of evenly spaced positions between the limits.

``evaluate(position)`` returns the criteria checks
(:class:`~digitalmodel.installation.pipelay.ils.criteria.Check`) and any values
to tabulate. It may be a closed-form catenary, the in-house beam model or a
licensed solver. A failing base case, or an evaluation that raises (a static
solve that does not converge), stops the run with :class:`LayLimitError`.

The limits are resolved to one step. The criteria are data supplied with the
checks; this module holds no limit values.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Callable, Mapping, Sequence

from digitalmodel.common import validate as _v
from digitalmodel.installation.pipelay.ils.criteria import Check

Evaluation = tuple[Sequence[Check], Mapping[str, float]]


class LayLimitError(RuntimeError):
    """The limit search cannot continue; the message names the position and cause."""


@dataclass(frozen=True)
class LayRow:
    """One evaluated position."""

    position_m: float
    checks: tuple[Check, ...]
    values: Mapping[str, float] = field(default_factory=dict)

    def __post_init__(self) -> None:
        if not self.checks:
            raise LayLimitError(f"evaluation at {self.position_m:.3f} m returned no criteria")
        for check in self.checks:
            _v.positive(f"{check.name} limit", check.limit)
            _v.finite(f"{check.name} demand", check.demand)

    @property
    def passes(self) -> bool:
        return all(check.passes for check in self.checks)

    @property
    def failed(self) -> tuple[str, ...]:
        return tuple(check.name for check in self.checks if not check.passes)

    @property
    def governing(self) -> Check:
        """The check with the highest utilisation."""
        return max(self.checks, key=lambda check: check.utilisation)


@dataclass(frozen=True)
class LayLimits:
    """Near and far limits and the first failing row beyond each."""

    base: LayRow
    near: LayRow
    far: LayRow
    beyond_near: LayRow
    beyond_far: LayRow
    step_m: float


def evaluate_row(evaluate: Callable[[float], Evaluation], position: float) -> LayRow:
    """Evaluate one position; any solver failure becomes a :class:`LayLimitError`."""
    try:
        checks, values = evaluate(position)
    except Exception as exc:  # the solver is caller-supplied; report its failure
        raise LayLimitError(
            f"evaluation at {position:.3f} m did not converge: {exc}") from exc
    return LayRow(position, tuple(checks), dict(values))


def find_limits(evaluate: Callable[[float], Evaluation], base_position: float,
                step: float, max_steps: int = 200) -> LayLimits:
    """Step each way from the base position until a criterion fails.

    ``step`` is positive and in the units of ``base_position``. The near limit
    is on the side of smaller positions. Each limit is the last passing position.
    """
    if not (math.isfinite(base_position) and math.isfinite(step)) or step <= 0:
        raise ValueError("base_position must be finite and step finite and positive")
    if max_steps < 1:
        raise ValueError("max_steps must be at least 1")
    base = evaluate_row(evaluate, base_position)
    if not base.passes:
        raise LayLimitError(
            f"base case at {base_position:.3f} m fails its own criteria: "
            + ", ".join(base.failed))
    found = []
    for direction in (-1, 1):
        last = base
        for k in range(1, max_steps + 1):
            row = evaluate_row(evaluate, base_position + direction * k * step)
            if not row.passes:
                found.append((last, row))
                break
            last = row
        else:
            side = "near" if direction < 0 else "far"
            raise LayLimitError(f"no {side} limit within {max_steps} steps of {step:g} m")
    (near, beyond_near), (far, beyond_far) = found
    return LayLimits(base, near, far, beyond_near, beyond_far, step)


def lay_table(evaluate: Callable[[float], Evaluation], limits: LayLimits,
              count: int) -> list[LayRow]:
    """``count`` evenly spaced rows from the near to the far limit, both included."""
    if count < 2:
        raise ValueError("count must be at least 2")
    near, far = limits.near.position_m, limits.far.position_m
    return [evaluate_row(evaluate, near + (far - near) * i / (count - 1))
            for i in range(count)]


__all__ = ["LayLimitError", "LayLimits", "LayRow", "evaluate_row", "find_limits",
           "lay_table"]
