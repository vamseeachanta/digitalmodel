# ABOUTME: Typed loader and dwt lookup for the packaged oil tanker size-class table.
# ABOUTME: Validates units, range order, source ids and per-scheme band overlap on load.
"""Oil tanker size classes (ULCC to General Purpose).

The packaged ``data/tanker_size_classes.yml`` holds one record per class with
deadweight bands, typical principal dimensions, governing constraint and
typical trade. Every number carries a source id and a ``kind`` (``limit`` or
``typical``). Values with ``status: ASSUMED`` have no source and are excluded
from lookups unless requested.

Usage::

    from digitalmodel.naval_architecture.tanker_size_classes import (
        load_tanker_size_classes, tanker_classes_for_dwt,
    )
    db = load_tanker_size_classes()
    tanker_classes_for_dwt(100_000)          # ['aframax', 'lr2']
    tanker_classes_for_dwt(100_000, scheme="afra_scale")   # ['lr2']
"""

from __future__ import annotations

from dataclasses import dataclass, field
from importlib import resources
from pathlib import Path
from typing import Any, Iterable, Mapping

import yaml

__all__ = [
    "Quantity",
    "SourceRef",
    "TankerSizeClass",
    "TankerSizeClassDatabase",
    "get_tanker_size_class",
    "load_tanker_size_classes",
    "tanker_classes_for_dwt",
]

_DATA_PACKAGE = "digitalmodel.naval_architecture.data"
_DATA_FILE = "tanker_size_classes.yml"

KINDS = ("limit", "typical")
STATUSES = ("SOURCED", "ASSUMED")
CLASS_QUANTITY_FIELDS = (
    "dwt_t",
    "loa_m",
    "beam_m",
    "scantling_draft_m",
    "cargo_capacity_bbl",
)
_REQUIRED_UNITS = CLASS_QUANTITY_FIELDS


@dataclass(frozen=True)
class SourceRef:
    """Bibliographic record for one source."""

    id: str
    title: str
    publisher: str
    year: int
    url: str
    note: str = ""


@dataclass(frozen=True)
class Quantity:
    """A sourced value or range. ``min == max`` marks a single value."""

    min: float
    max: float
    kind: str
    status: str
    source: str | None = None
    scheme: str | None = None
    locator: str | None = None
    note: str = ""

    @property
    def is_point(self) -> bool:
        return self.min == self.max

    def contains(self, value: float) -> bool:
        """Half-open band membership ``min <= value < max``; points never match."""
        return (not self.is_point) and self.min <= value < self.max


@dataclass(frozen=True)
class TankerSizeClass:
    """One tanker size class record."""

    key: str
    name: str
    aliases: tuple[str, ...]
    cargo: str
    afra_band: str
    quantities: Mapping[str, tuple[Quantity, ...]]
    governing_constraint: Mapping[str, Any]
    typical_trades: Mapping[str, Any]
    notes: str = ""

    @property
    def dwt_t(self) -> tuple[Quantity, ...]:
        return self.quantities["dwt_t"]

    def matches_dwt(
        self,
        dwt: float,
        *,
        scheme: str | None = None,
        kinds: Iterable[str] = KINDS,
        include_assumed: bool = False,
    ) -> bool:
        kinds = tuple(kinds)
        for q in self.dwt_t:
            if q.kind not in kinds:
                continue
            if q.status == "ASSUMED" and not include_assumed:
                continue
            if scheme is not None and q.scheme != scheme:
                continue
            if q.contains(dwt):
                return True
        return False


@dataclass(frozen=True)
class TankerSizeClassDatabase:
    """Parsed and validated tanker size-class table."""

    meta: Mapping[str, Any]
    sources: Mapping[str, SourceRef]
    canal_limits: Mapping[str, Mapping[str, Any]]
    classes: tuple[TankerSizeClass, ...] = field(default_factory=tuple)

    def get(self, key: str) -> TankerSizeClass:
        wanted = key.strip().lower()
        for record in self.classes:
            if record.key == wanted or wanted in (a.lower() for a in record.aliases):
                return record
        raise KeyError(f"unknown tanker size class: {key!r}")

    def classes_for_dwt(
        self,
        dwt: float,
        *,
        scheme: str | None = None,
        kinds: Iterable[str] = KINDS,
        include_assumed: bool = False,
    ) -> list[str]:
        if dwt is None or not dwt > 0:
            raise ValueError(f"dwt must be a positive number of tonnes, got {dwt!r}")
        kinds = tuple(kinds)
        return [
            c.key
            for c in self.classes
            if c.matches_dwt(
                dwt, scheme=scheme, kinds=kinds, include_assumed=include_assumed
            )
        ]

    def all_quantities(self) -> Iterable[tuple[str, str, Quantity]]:
        """Yield ``(owner, field, quantity)`` for every class and canal-limit value."""
        for c in self.classes:
            for name, values in c.quantities.items():
                for q in values:
                    yield c.key, name, q
        for limit_key, limit in self.canal_limits.items():
            for name, values in limit.items():
                if isinstance(values, tuple):
                    for q in values:
                        yield f"canal_limits.{limit_key}", name, q


def _parse_quantity(
    raw: Any, where: str, sources: Mapping[str, SourceRef], schemes: Mapping[str, Any]
) -> Quantity:
    if not isinstance(raw, Mapping):
        raise ValueError(f"{where}: quantity must be a mapping")
    try:
        lo = float(raw["min"])
        hi = float(raw["max"])
    except (KeyError, TypeError, ValueError) as exc:
        raise ValueError(f"{where}: numeric min and max are required") from exc
    if not lo > 0 or not hi > 0:
        raise ValueError(f"{where}: values must be positive, got {lo}..{hi}")
    if lo > hi:
        raise ValueError(f"{where}: min {lo} exceeds max {hi}")
    kind = raw.get("kind")
    if kind not in KINDS:
        raise ValueError(f"{where}: kind must be one of {KINDS}, got {kind!r}")
    status = raw.get("status")
    if status not in STATUSES:
        raise ValueError(f"{where}: status must be one of {STATUSES}, got {status!r}")
    source = raw.get("source")
    if status == "SOURCED" and source not in sources:
        raise ValueError(f"{where}: SOURCED value cites unknown source {source!r}")
    if status == "ASSUMED" and source is not None:
        raise ValueError(f"{where}: ASSUMED value must not cite a source")
    scheme = raw.get("scheme")
    if scheme is not None and scheme not in schemes:
        raise ValueError(f"{where}: unknown scheme {scheme!r}")
    return Quantity(
        min=lo,
        max=hi,
        kind=kind,
        status=status,
        source=source,
        scheme=scheme,
        locator=None if raw.get("locator") is None else str(raw["locator"]),
        note=str(raw.get("note") or ""),
    )


def _parse_quantity_list(
    raw: Any, where: str, sources: Mapping[str, SourceRef], schemes: Mapping[str, Any]
) -> tuple[Quantity, ...]:
    if raw is None:
        raw = []
    if not isinstance(raw, list):
        raise ValueError(f"{where}: expected a list of quantities")
    return tuple(
        _parse_quantity(r, f"{where}[{i}]", sources, schemes) for i, r in enumerate(raw)
    )


def _parse_sourced_text(
    raw: Any, where: str, sources: Mapping[str, SourceRef], canal_keys: Iterable[str]
) -> Mapping[str, Any]:
    if not isinstance(raw, Mapping) or not str(raw.get("text") or "").strip():
        raise ValueError(f"{where}: text is required")
    source = raw.get("source")
    status = raw.get("status", "SOURCED")
    if status == "SOURCED" and source not in sources:
        raise ValueError(f"{where}: cites unknown source {source!r}")
    limit_ref = raw.get("limit_ref")
    if limit_ref is not None and limit_ref not in canal_keys:
        raise ValueError(f"{where}: unknown limit_ref {limit_ref!r}")
    return dict(raw, status=status)


def _check_scheme_overlap(classes: Iterable[TankerSizeClass]) -> None:
    by_scheme: dict[str, list[tuple[float, float, str]]] = {}
    for c in classes:
        for q in c.dwt_t:
            if q.scheme is not None:
                by_scheme.setdefault(q.scheme, []).append((q.min, q.max, c.key))
    for scheme, bands in by_scheme.items():
        bands.sort()
        for (lo_a, hi_a, key_a), (lo_b, _hi_b, key_b) in zip(bands, bands[1:]):
            if lo_b < hi_a:
                raise ValueError(
                    f"scheme {scheme!r}: bands {key_a} ({lo_a:.0f}-{hi_a:.0f}) and "
                    f"{key_b} (from {lo_b:.0f}) overlap"
                )


def parse_tanker_size_classes(payload: Mapping[str, Any]) -> TankerSizeClassDatabase:
    """Validate a raw YAML payload and return a typed database."""

    if not isinstance(payload, Mapping):
        raise ValueError("tanker size class data must be a YAML mapping")
    meta = payload.get("meta") or {}
    units = meta.get("units") or {}
    missing_units = [u for u in _REQUIRED_UNITS if not units.get(u)]
    if missing_units:
        raise ValueError(f"meta.units missing entries for {missing_units}")
    schemes = meta.get("schemes") or {}

    sources: dict[str, SourceRef] = {}
    for raw in payload.get("sources") or []:
        for key in ("id", "title", "publisher", "year", "url"):
            if not raw.get(key):
                raise ValueError(f"source {raw.get('id')!r}: {key} is required")
        if raw["id"] in sources:
            raise ValueError(f"duplicate source id {raw['id']!r}")
        sources[raw["id"]] = SourceRef(
            id=raw["id"],
            title=raw["title"],
            publisher=raw["publisher"],
            year=int(raw["year"]),
            url=raw["url"],
            note=str(raw.get("note") or ""),
        )

    canal_limits: dict[str, dict[str, Any]] = {}
    for limit_key, raw_limit in (payload.get("canal_limits") or {}).items():
        parsed: dict[str, Any] = {"name": raw_limit.get("name", limit_key)}
        for name, value in raw_limit.items():
            if name == "name":
                continue
            parsed[name] = _parse_quantity_list(
                value, f"canal_limits.{limit_key}.{name}", sources, schemes
            )
        canal_limits[limit_key] = parsed

    classes: list[TankerSizeClass] = []
    seen: set[str] = set()
    for raw in payload.get("classes") or []:
        key = raw.get("key")
        if not key or key in seen:
            raise ValueError(f"class key missing or duplicated: {key!r}")
        seen.add(key)
        quantities = {
            name: _parse_quantity_list(raw.get(name), f"{key}.{name}", sources, schemes)
            for name in CLASS_QUANTITY_FIELDS
        }
        if not quantities["dwt_t"]:
            raise ValueError(f"{key}: at least one dwt_t entry is required")
        classes.append(
            TankerSizeClass(
                key=key,
                name=str(raw.get("name") or key),
                aliases=tuple(raw.get("aliases") or ()),
                cargo=str(raw.get("cargo") or ""),
                afra_band=str(raw.get("afra_band") or ""),
                quantities=quantities,
                governing_constraint=_parse_sourced_text(
                    raw.get("governing_constraint"),
                    f"{key}.governing_constraint",
                    sources,
                    canal_limits,
                ),
                typical_trades=_parse_sourced_text(
                    raw.get("typical_trades"),
                    f"{key}.typical_trades",
                    sources,
                    canal_limits,
                ),
                notes=str(raw.get("notes") or ""),
            )
        )
    _check_scheme_overlap(classes)
    return TankerSizeClassDatabase(
        meta=meta, sources=sources, canal_limits=canal_limits, classes=tuple(classes)
    )


def load_tanker_size_classes(path: str | Path | None = None) -> TankerSizeClassDatabase:
    """Load the packaged table, or a caller-supplied YAML file with the same schema."""

    if path is None:
        resource = resources.files(_DATA_PACKAGE).joinpath(_DATA_FILE)
        with resource.open("r", encoding="utf-8") as stream:
            return parse_tanker_size_classes(yaml.safe_load(stream))
    with Path(path).open("r", encoding="utf-8") as stream:
        return parse_tanker_size_classes(yaml.safe_load(stream))


def get_tanker_size_class(key: str) -> TankerSizeClass:
    """Return the packaged class record by key or alias (case-insensitive)."""

    return load_tanker_size_classes().get(key)


def tanker_classes_for_dwt(
    dwt: float,
    *,
    scheme: str | None = None,
    kinds: Iterable[str] = KINDS,
    include_assumed: bool = False,
) -> list[str]:
    """Return keys of packaged classes whose sourced dwt band contains ``dwt`` (t).

    Bands are half-open ``[min, max)``. Single-value entries are ignored. Several
    classes may match because sources and naming schemes overlap (for example
    Aframax and LR2). Pass ``scheme="afra_scale"`` or ``"man_2021_table1"`` to
    restrict to one non-overlapping scheme.
    """

    return load_tanker_size_classes().classes_for_dwt(
        dwt, scheme=scheme, kinds=kinds, include_assumed=include_assumed
    )
