"""Which standard editions the package's values were checked against (#1588).

The record lives in ``edition_evidence.yaml`` next to this module. A result
may name a standard edition only if a record covers it; the guard is
:func:`require_edition_evidence`, pinned by
``tests/structural/test_edition_evidence.py``.
"""

from __future__ import annotations

import re
from functools import lru_cache
from pathlib import Path
from typing import Mapping

import yaml

RECORD_PATH = Path(__file__).with_name("edition_evidence.yaml")


class EditionNotEvidencedError(LookupError):
    """A label names a standard edition that no evidence record covers."""


class EditionLabelWarning(UserWarning):
    """An edition argument names an edition other than the one checked."""


@lru_cache(maxsize=1)
def edition_records() -> tuple[Mapping, ...]:
    """The evidence records, in file order."""
    data = yaml.safe_load(RECORD_PATH.read_text(encoding="utf-8"))
    return tuple(data["records"])


def _key(standard: str) -> str:
    """Family key: DNV-OS-F101, DNV-ST-F101 and DNVGL-ST-F101 are one family."""
    s = standard.upper().replace("DNVGL", "DNV").replace(" ", "-")
    return re.sub(r"^DNV-(OS|ST|OS/ST)-", "DNV-OS/ST-", s)


def _year(edition: str | int) -> str:
    m = re.search(r"(19|20)\d\d", str(edition))
    return m.group(0) if m else str(edition)


def edition_record(standard: str, edition: str | int) -> Mapping | None:
    """The record covering ``standard`` at ``edition``, or ``None``."""
    key, year = _key(standard), _year(edition)
    for record in edition_records():
        if _key(record["standard"]) == key and str(record["edition"]) == year:
            return record
    return None


def require_edition_evidence(standard: str, edition: str | int) -> Mapping:
    """Return the record for ``standard`` at ``edition``; raise if none exists."""
    record = edition_record(standard, edition)
    if record is None:
        raise EditionNotEvidencedError(
            f"{standard} ({edition}): no edition evidence record; the values "
            f"were not recorded as checked against this edition ({RECORD_PATH.name})"
        )
    return record
