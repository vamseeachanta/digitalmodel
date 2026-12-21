"""Register of code values for current loads, each with document and clause.

Values live in ``data/current_basis_register.yml``. Each entry carries
``clause_status``: ``confirmed`` or ``to verify``. A value marked ``to verify``
is usable, but results built from it report that status so a design check can
see which inputs still need to be read against the document.
"""

from __future__ import annotations

from dataclasses import dataclass
from functools import lru_cache
from pathlib import Path
from typing import Any, Mapping

import yaml

REGISTER_PATH = Path(__file__).with_name("data") / "current_basis_register.yml"
CLAUSE_STATES = ("confirmed", "to verify")


class MissingCodeValue(LookupError):
    """A code value is needed but the register holds none; pass it as an input."""


@dataclass(frozen=True)
class CodeValue:
    key: str
    value: Any
    unit: str
    document: str
    edition: str
    clause: str
    clause_status: str
    meaning: str = ""

    def require(self) -> Any:
        if self.value is None:
            raise MissingCodeValue(
                f"{self.key}: no value held; read {self.document} ({self.edition}), "
                f"{self.clause}, or pass the value as an input"
            )
        return self.value

    def cite(self) -> str:
        return f"{self.document} ({self.edition}), {self.clause} [{self.clause_status}]"


def parse_register(data: Mapping[str, Any]) -> dict[str, CodeValue]:
    documents = data["documents"]
    out: dict[str, CodeValue] = {}
    for key, entry in data["values"].items():
        doc = entry["document"]
        if doc not in documents:
            raise ValueError(f"{key}: unknown document {doc!r}")
        status = entry["clause_status"]
        if status not in CLAUSE_STATES:
            raise ValueError(f"{key}: clause_status must be one of {CLAUSE_STATES}")
        if not str(entry.get("clause", "")).strip():
            raise ValueError(f"{key}: clause is required")
        out[key] = CodeValue(
            key=key,
            value=entry["value"],
            unit=entry["unit"],
            document=documents[doc]["title"],
            edition=documents[doc]["edition"],
            clause=entry["clause"],
            clause_status=status,
            meaning=entry.get("meaning", ""),
        )
    return out


@lru_cache(maxsize=1)
def load_register(path: str | None = None) -> dict[str, CodeValue]:
    with open(path or REGISTER_PATH, encoding="utf-8") as fh:
        return parse_register(yaml.safe_load(fh))
