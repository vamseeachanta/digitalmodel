# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Read workbook formulas and cached values without recalculation or writes.

openpyxl is optional until extract_formulas is called. A cached value can be
absent or stale; its presence never establishes a verified calculation result.
Only trusted, reasonably sized workbook inputs should be supplied.
"""

import hashlib
from collections.abc import Mapping
from dataclasses import dataclass
from io import BytesIO
from pathlib import Path

from digitalmodel.common.validate import finite

Address = tuple[str, str]


@dataclass(frozen=True)
class WorkbookFormula:
    """Formula location and text, with the unverified stored result if present."""

    sheet: str
    cell: str
    formula: str
    cached_value: object


@dataclass(frozen=True)
class WorkbookExtraction:
    """Digest binds extraction to exact input bytes; no source path is exported."""

    source_sha256: str
    formulas: tuple[WorkbookFormula, ...]
    comparison_status: str = "NOT_EVALUATED"

    def cached_differences(
        self, calculated: Mapping[Address, float]
    ) -> dict[Address, float]:
        """Return calculated minus cached values for selected formula cells.

        Supply a nonempty mapping keyed by exact (sheet, A1 cell) pairs.
        Each pair must identify one formula. Both values must be finite real
        scalars in the same units, with units checked by the caller. Differences
        use float arithmetic. No tolerance or cache freshness is inferred.
        """
        if not isinstance(calculated, Mapping) or not calculated:
            raise ValueError("provide a nonempty mapping of formula cells to results")
        selected = {}
        for record in self.formulas:
            key = (record.sheet, record.cell)
            if key not in calculated:
                continue
            if key in selected:
                raise ValueError(f"duplicate formula at {key!r}")
            selected[key] = record.cached_value

        differences = {}
        for key, value in calculated.items():
            if key not in selected:
                raise ValueError(f"no formula at {key!r}")
            result = finite(f"calculated value at {key!r}", value)
            cached = finite(f"cached value at {key!r}", selected[key])
            differences[key] = finite(f"difference at {key!r}", result - cached)
        return differences


def extract_formulas(path: str | Path) -> WorkbookExtraction:
    """Read ordinary formulas from all sheets, retaining hidden-sheet formulas.

    The same immutable byte snapshot supplies both formula and cached-value
    views. Unsupported non-text array/data-table formulas fail explicitly.
    Mismatched sheet, row or cell counts between views raise ValueError.
    Extracted sheet names and formula text may contain confidential data;
    extraction does not authorize publication of the resulting records.
    """
    from openpyxl import load_workbook

    payload = Path(path).read_bytes()
    formulas = load_workbook(
        BytesIO(payload), data_only=False, read_only=True, keep_links=False
    )
    try:
        cached = load_workbook(
            BytesIO(payload), data_only=True, read_only=True, keep_links=False
        )
        try:
            records = []
            for sheet, values in zip(
                formulas.worksheets, cached.worksheets, strict=True
            ):
                for row, value_row in zip(
                    sheet.iter_rows(), values.iter_rows(), strict=True
                ):
                    for cell, value in zip(row, value_row, strict=True):
                        if cell.data_type != "f":
                            continue
                        if not isinstance(cell.value, str):
                            raise ValueError(
                                "only ordinary text formulas are supported"
                            )
                        records.append(
                            WorkbookFormula(
                                sheet.title, cell.coordinate, cell.value, value.value
                            )
                        )
            return WorkbookExtraction(
                hashlib.sha256(payload).hexdigest(), tuple(records)
            )
        finally:
            cached.close()
    finally:
        formulas.close()
