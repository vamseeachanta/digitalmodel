"""Declared invariants over a lookup table and the cells that break them.

Each invariant returns :class:`Violation` records that name the cells by their
swept inputs, so a reader can re-run the direct calculation at those points.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Any, Callable, Iterable, Mapping, Optional, Sequence

from digitalmodel.lookup.table import Table, _num

__all__ = [
    "Violation",
    "CheckReport",
    "Invariant",
    "Monotone",
    "NotAbove",
    "NoNaN",
    "MaxJump",
    "RowRule",
    "check",
]


@dataclass
class Violation:
    """One broken invariant at one cell (or one neighbouring pair of cells)."""

    invariant: str
    cells: list  # inputs of the cell(s) involved
    detail: str
    values: list = field(default_factory=list)

    def key(self, digits: int = 9) -> tuple:
        """Hashable identity: invariant name and rounded cell inputs."""
        return (
            self.invariant,
            tuple(
                tuple((k, round(float(v), digits)) for k, v in sorted(c.items()))
                for c in self.cells
            ),
        )


@dataclass
class CheckReport:
    """Result of :func:`check`."""

    violations: list
    checked: dict  # invariant name to the number of cells or pairs examined

    @property
    def ok(self) -> bool:
        return not self.violations

    def counts(self) -> dict:
        out = {name: 0 for name in self.checked}
        for v in self.violations:
            out[v.invariant] = out.get(v.invariant, 0) + 1
        return out

    def keys(self, digits: int = 9) -> set:
        return {v.key(digits) for v in self.violations}

    def cells(self) -> list:
        """Distinct cells named by any violation, in first-seen order."""
        seen, out = set(), []
        for v in self.violations:
            for c in v.cells:
                k = tuple(sorted(c.items()))
                if k not in seen:
                    seen.add(k)
                    out.append(c)
        return out


class Invariant:
    """Base class. Subclasses set ``name`` and implement :meth:`evaluate`."""

    name: str = "invariant"

    def evaluate(self, table: Table) -> tuple[list, int]:  # pragma: no cover
        raise NotImplementedError


def _exceeds(b: float, a: float, abs_tol: float, rel_tol: float) -> bool:
    return b > a + abs_tol + rel_tol * abs(a)


class Monotone(Invariant):
    """``output`` is non-increasing (or non-decreasing) along axis ``along``."""

    def __init__(
        self,
        output: str,
        along: str,
        direction: str = "non_increasing",
        *,
        abs_tol: float = 0.0,
        rel_tol: float = 1e-9,
        name: Optional[str] = None,
    ) -> None:
        if direction not in ("non_increasing", "non_decreasing"):
            raise ValueError("direction must be 'non_increasing' or 'non_decreasing'")
        self.output, self.along, self.direction = output, along, direction
        self.abs_tol, self.rel_tol = abs_tol, rel_tol
        self.name = name or f"{output} {direction} in {along}"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                a, b = _num(table[i][self.output]), _num(table[j][self.output])
                if math.isnan(a) or math.isnan(b):
                    continue
                n += 1
                bad = (
                    _exceeds(b, a, self.abs_tol, self.rel_tol)
                    if self.direction == "non_increasing"
                    else _exceeds(a, b, self.abs_tol, self.rel_tol)
                )
                if bad:
                    out.append(
                        Violation(
                            self.name,
                            [table.inputs_of(table[i]), table.inputs_of(table[j])],
                            f"{self.output} {a:.6g} -> {b:.6g} as {self.along} increases",
                            [a, b],
                        )
                    )
        return out, n


class NotAbove(Invariant):
    """``output`` is not above column ``limit`` (times ``factor``) in any cell."""

    def __init__(
        self,
        output: str,
        limit: str,
        *,
        factor: float = 1.0,
        abs_tol: float = 0.0,
        rel_tol: float = 1e-9,
        name: Optional[str] = None,
    ) -> None:
        for key, value in (("factor", factor), ("abs_tol", abs_tol), ("rel_tol", rel_tol)):
            if not math.isfinite(_num(value)) or _num(value) < 0:
                raise ValueError(f"{key} must be finite and non-negative")
        self.output, self.limit, self.factor = output, limit, float(factor)
        self.abs_tol, self.rel_tol = float(abs_tol), float(rel_tol)
        self.name = name or f"{output} not above {limit}"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out = []
        for r in table:
            v, lim = _num(r.get(self.output)), self.factor * _num(r.get(self.limit))
            if not (math.isfinite(v) and math.isfinite(lim)):
                out.append(Violation(self.name, [table.inputs_of(r)],
                                     f"non-finite {self.output} or {self.limit}", [v, lim]))
            elif _exceeds(v, lim, self.abs_tol, self.rel_tol):
                out.append(
                    Violation(
                        self.name,
                        [table.inputs_of(r)],
                        f"{self.output} {v:.6g} > {self.limit} {lim:.6g} "
                        f"(ratio {v / lim if lim else math.inf:.4f})",
                        [v, lim],
                    )
                )
        return out, len(table)


def _non_finite(value: Any) -> bool:
    return value is None or not math.isfinite(_num(value))


class NoNaN(Invariant):
    """No NaN or infinite value in the named columns (default: all outputs)."""

    def __init__(self, columns: Optional[Sequence[str]] = None, name: str = "no NaN") -> None:
        self.columns = list(columns) if columns else None
        self.name = name

    def evaluate(self, table: Table) -> tuple[list, int]:
        cols = self.columns or table.outputs
        out = []
        for r in table:
            bad = [c for c in cols if _non_finite(r.get(c))]
            if bad:
                out.append(Violation(self.name, [table.inputs_of(r)], f"non-finite {bad}"))
        return out, len(table)


class MaxJump(Invariant):
    """No neighbour-to-neighbour change in ``output`` along ``along`` above ``limit``.

    A jump between two cells whose ``boundaries`` flags differ is a recorded
    boundary and is not reported. With ``relative=True`` the jump is divided
    by ``scale`` (a column, e.g. the intact pressure) before the comparison.
    """

    def __init__(
        self,
        output: str,
        along: str,
        limit: float,
        *,
        boundaries: Sequence[str] = (),
        scale: Optional[str] = None,
        name: Optional[str] = None,
    ) -> None:
        self.output, self.along, self.limit = output, along, limit
        self.boundaries, self.scale = list(boundaries), scale
        self.name = name or f"{output} jump in {along} <= {limit:g}"

    def evaluate(self, table: Table) -> tuple[list, int]:
        out, n = [], 0
        for line in table.lines(self.along):
            for i, j in zip(line, line[1:]):
                ri, rj = table[i], table[j]
                if any(bool(ri.get(f)) != bool(rj.get(f)) for f in self.boundaries):
                    continue
                a, b = _num(ri[self.output]), _num(rj[self.output])
                if math.isnan(a) or math.isnan(b):
                    continue
                n += 1
                jump = abs(b - a)
                if self.scale:
                    s = max(abs(_num(ri[self.scale])), abs(_num(rj[self.scale])))
                    jump = jump / s if s else math.inf
                if jump > self.limit:
                    out.append(
                        Violation(
                            self.name,
                            [table.inputs_of(ri), table.inputs_of(rj)],
                            f"{self.output} {a:.6g} -> {b:.6g} (jump {jump:.4g})",
                            [a, b],
                        )
                    )
        return out, n


class RowRule(Invariant):
    """Any per-cell rule: ``predicate(row)`` returns True when the cell is valid."""

    def __init__(
        self,
        name: str,
        predicate: Callable[[Mapping[str, Any]], bool],
        describe: Optional[Callable[[Mapping[str, Any]], str]] = None,
    ) -> None:
        self.name, self.predicate, self.describe = name, predicate, describe

    def evaluate(self, table: Table) -> tuple[list, int]:
        out = []
        for r in table:
            if not self.predicate(r):
                detail = self.describe(r) if self.describe else ""
                out.append(Violation(self.name, [table.inputs_of(r)], detail))
        return out, len(table)


def check(table: Table, invariants: Iterable[Invariant]) -> CheckReport:
    """Run every invariant over ``table`` and list the violating cells."""
    violations, checked = [], {}
    for inv in invariants:
        v, n = inv.evaluate(table)
        violations.extend(v)
        checked[inv.name] = n
    return CheckReport(violations, checked)
