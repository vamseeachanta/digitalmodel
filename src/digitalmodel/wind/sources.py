"""Sourced values: every code number carries the document and locator it came from.

A code coefficient enters this package in one of two ways:

* as a direct input from the caller, who is then responsible for its source; or
* as a :class:`SourcedValue`, which names the document, the edition and the
  clause, table or equation where the number is printed.

A register entry whose ``value`` is ``None`` records where the number is to be
read from but holds no number yet. Using it raises :class:`MissingCodeValue`
naming that locator, so a missing transcription stops the calculation instead
of falling back to a remembered value.
"""

from __future__ import annotations

import copy

from dataclasses import dataclass, field
from pathlib import Path
from typing import Any, Mapping

import yaml

from digitalmodel.common import validate

REGISTER_PATH = Path(__file__).with_name("data") / "wind_basis_register.yml"

#: Locator states accepted in the register.
LOCATOR_STATES = ("confirmed", "unconfirmed")


class MissingCodeValue(LookupError):
    """A code value is required but has not been transcribed from its source."""

    def __init__(self, key: str, source: "Source") -> None:
        self.key = key
        self.source = source
        super().__init__(
            f"{key}: no value transcribed; read it from {source.document} "
            f"({source.edition}), {source.locator} [locator {source.locator_status}] "
            "or pass the value as an input"
        )


@dataclass(frozen=True)
class Source:
    """Where a number is printed."""

    document: str
    edition: str
    locator: str
    locator_status: str = "unconfirmed"
    note: str = ""

    def __post_init__(self) -> None:
        for name in ("document", "edition", "locator"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"Source.{name} must be a non-empty string")
        if self.locator_status not in LOCATOR_STATES:
            raise ValueError(f"Source.locator_status must be one of {LOCATOR_STATES}")

    def cite(self) -> str:
        return f"{self.document} ({self.edition}), {self.locator}"


@dataclass(frozen=True)
class SourcedValue:
    """A number (or a list of numbers) together with its source."""

    key: str
    value: Any
    unit: str
    source: Source
    meaning: str = ""

    @property
    def available(self) -> bool:
        return self.value is not None

    def require(self) -> Any:
        """Return the value, or raise :class:`MissingCodeValue`."""
        if self.value is None:
            raise MissingCodeValue(self.key, self.source)
        if self.source.locator_status != "confirmed":
            raise MissingCodeValue(self.key, self.source)
        return self.value


def as_number(value: float | SourcedValue, name: str) -> float:
    """Accept a plain input or a sourced value; return a finite float.

    Accepted: a finite Python or NumPy real scalar (``int``, ``float``,
    ``np.int32``, ``np.float64`` ...) or a zero-dimensional numeric array.
    Booleans (Python or NumPy), text, ``None``, complex, date and time values
    and masked entries raise :class:`ValueError`, as do NaN and infinities.
    """
    raw = value.require() if isinstance(value, SourcedValue) else value
    try:
        return validate.finite(name, raw)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def non_negative_number(value: float | SourcedValue, name: str) -> float:
    number = as_number(value, name)
    if number < 0:
        raise ValueError(f"{name} must be non-negative")
    return number


def positive_number(value: float | SourcedValue, name: str) -> float:
    number = as_number(value, name)
    if number <= 0:
        raise ValueError(f"{name} must be positive")
    return number


@dataclass(frozen=True)
class Register:
    """Parsed register of code values (see ``data/wind_basis_register.yml``)."""

    entries: Mapping[str, SourcedValue] = field(default_factory=dict)

    def __getitem__(self, key: str) -> SourcedValue:
        return self.entries[key]

    def __contains__(self, key: object) -> bool:
        return key in self.entries

    def keys(self):
        return self.entries.keys()

    def missing(self) -> list[str]:
        """Keys that still need a value transcribed and a confirmed locator."""
        return [
            key
            for key, entry in self.entries.items()
            if entry.value is None or entry.source.locator_status != "confirmed"
        ]


def parse_register(data: Mapping[str, Any]) -> Register:
    """Validate and parse a register mapping."""
    documents = data.get("documents") or {}
    entries: dict[str, SourcedValue] = {}
    for key, raw in (data.get("values") or {}).items():
        doc_id = raw.get("document")
        if doc_id not in documents:
            raise ValueError(f"{key}: document {doc_id!r} is not listed under 'documents'")
        doc = documents[doc_id]
        source = Source(
            document=doc["title"],
            edition=str(doc["edition"]),
            locator=raw["locator"],
            locator_status=raw.get("locator_status", "unconfirmed"),
            note=raw.get("note", ""),
        )
        value = raw.get("value")
        if value is not None and source.locator_status != "confirmed":
            raise ValueError(
                f"{key}: a value is present but its locator is {source.locator_status}; "
                "confirm the locator against the document before entering a number"
            )
        entries[key] = SourcedValue(
            key=key,
            value=value,
            unit=str(raw.get("unit", "-")),
            source=source,
            meaning=raw.get("meaning", ""),
        )
    return Register(entries=entries)


_YAML_CACHE: dict = {}


def _read_yaml(path: Path) -> Any:
    """Parsed YAML of a file, reread only when its size or modification time changes.

    Each call returns a fresh deep copy, so a caller cannot change the cached data.
    """
    stat = path.stat()
    key = (str(path.resolve()), stat.st_mtime_ns, stat.st_size)
    if key not in _YAML_CACHE:
        with open(path, encoding="utf-8") as handle:
            _YAML_CACHE[key] = yaml.safe_load(handle)
    return copy.deepcopy(_YAML_CACHE[key])


def load_register(path: str | Path | None = None) -> Register:
    """Load the package register, or a project copy with values filled in."""
    return parse_register(_read_yaml(Path(path or REGISTER_PATH)))
