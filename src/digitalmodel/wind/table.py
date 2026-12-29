"""Results table with a max/min spread row per numeric column."""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from numbers import Real
from typing import Any, Mapping, Sequence


@dataclass(frozen=True)
class Spread:
    column: str
    minimum: float
    maximum: float
    min_row: str
    max_row: str

    @property
    def difference(self) -> float:
        return self.maximum - self.minimum

    @property
    def ratio(self) -> float:
        """max / min; ``nan`` when the minimum is zero or the signs differ."""
        if self.minimum == 0.0 or (self.minimum < 0.0) != (self.maximum < 0.0):
            return math.nan
        return self.maximum / self.minimum


@dataclass(frozen=True)
class ResultsTable:
    """Rows keyed by a label column; numeric columns get a spread."""

    label: str
    columns: Sequence[str]
    rows: Sequence[Mapping[str, Any]] = field(default_factory=list)

    def spread(self) -> dict[str, Spread]:
        out: dict[str, Spread] = {}
        for column in self.columns:
            pairs = [
                (row[self.label], float(row[column]))
                for row in self.rows
                if isinstance(row.get(column), Real)
                and not isinstance(row.get(column), bool)
                and math.isfinite(float(row[column]))
            ]
            if not pairs:
                continue
            low = min(pairs, key=lambda p: p[1])
            high = max(pairs, key=lambda p: p[1])
            out[column] = Spread(column, low[1], high[1], str(low[0]), str(high[0]))
        return out

    def to_markdown(self, digits: int = 3) -> str:
        def fmt(value: Any) -> str:
            if isinstance(value, bool):
                return "yes" if value else "no"
            if isinstance(value, float):
                return f"{value:.{digits}f}"
            return "" if value is None else str(value)

        header = [self.label, *self.columns]
        lines = [
            "| " + " | ".join(header) + " |",
            "|" + "|".join("---" for _ in header) + "|",
        ]
        for row in self.rows:
            lines.append("| " + " | ".join(fmt(row.get(c)) for c in header) + " |")
        spread = self.spread()
        if spread:
            for name, pick in (
                ("min", lambda s: s.minimum),
                ("max", lambda s: s.maximum),
                ("max/min", lambda s: s.ratio),
            ):
                cells = [fmt(pick(spread[c])) if c in spread else "" for c in self.columns]
                lines.append("| **" + name + "** | " + " | ".join(cells) + " |")
        return "\n".join(lines)
