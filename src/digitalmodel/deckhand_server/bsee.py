"""Read the BSEE annual production table that ships with the package.

The table is cut from BSEE's OGOR-A files by
``scripts/deckhand/build_bsee_annual.py``. Nothing is downloaded, and there is
no synthetic fallback: a missing or altered table raises.
"""

from __future__ import annotations

import csv
import hashlib
import io
import json
from collections import defaultdict
from dataclasses import dataclass
from functools import lru_cache
from pathlib import Path
from typing import Any, Literal

_DATA = Path(__file__).with_name("data")

Totals = tuple[int, int, int]  # oil [bbl], gas [Mcf], water [bbl]


class BseeDataError(RuntimeError):
    """The shipped table is missing, altered or incomplete."""


@dataclass(frozen=True)
class BseeTable:
    """Annual totals by field and by lease, with the source of each year."""

    by_field: dict[str, dict[int, Totals]]
    by_lease: dict[str, dict[int, Totals]]
    sources: dict[int, dict[str, Any]]
    publisher: str
    licence: str

    def annual_totals(
        self, lookup_by: Literal["field", "lease"], code: str
    ) -> dict[int, Totals] | None:
        """Totals by year, or None when the code has no production on file."""
        return (self.by_field if lookup_by == "field" else self.by_lease).get(code)


@lru_cache(maxsize=1)
def load_table() -> BseeTable:
    """Load the table once and check it against its recorded sha256."""
    try:
        description = json.loads(
            (_DATA / "bsee_annual_production.json").read_text(encoding="ascii")
        )
        # Text mode undoes a CRLF checkout, so the hash holds on every platform.
        text = (_DATA / "bsee_annual_production.csv").read_text(encoding="ascii")
    except OSError as error:
        raise BseeDataError("the BSEE table is not in this installation") from error
    if hashlib.sha256(text.encode("ascii")).hexdigest() != description["csv_sha256"]:
        raise BseeDataError("the BSEE table does not match its recorded sha256")

    by_field: dict[str, dict[int, Totals]] = defaultdict(dict)
    by_lease: dict[str, dict[int, Totals]] = defaultdict(dict)
    for row in csv.DictReader(io.StringIO(text)):
        year = int(row["year"])
        volumes = (int(row["oil_bbl"]), int(row["gas_mcf"]), int(row["water_bbl"]))
        for index, code in ((by_field, row["field"]), (by_lease, row["lease"])):
            if code:
                oil, gas, water = index[code].get(year, (0, 0, 0))
                index[code][year] = (
                    oil + volumes[0],
                    gas + volumes[1],
                    water + volumes[2],
                )
    return BseeTable(
        by_field=dict(by_field),
        by_lease=dict(by_lease),
        sources={int(year): source for year, source in description["years"].items()},
        publisher=description["publisher"],
        licence=description["licence"],
    )
