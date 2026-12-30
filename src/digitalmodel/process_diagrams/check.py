"""First-pass consistency checks on an explicitly connected P&ID sheet."""

from __future__ import annotations

from collections import defaultdict
from collections.abc import Iterable, Mapping
from dataclasses import dataclass
from itertools import combinations
from math import isfinite
from numbers import Real
from typing import Literal

from .tags import LineNumber, Tag, TagError, parse_line_number, parse_tag


LoopRole = Literal["controller", "final", "hand", "none"]


@dataclass(frozen=True)
class Item:
    """A placed device. Set loop_role when the project legend uses a special role."""

    kind: Literal["valve", "inline", "instrument"]
    tag: str | None = None
    size_in: float | None = None
    loop_role: LoopRole | None = None

    def __post_init__(self):
        if self.kind not in ("valve", "inline", "instrument"):
            raise ValueError(f"Unknown item kind {self.kind!r}")
        if self.kind != "instrument" and (
            isinstance(self.size_in, bool) or not isinstance(self.size_in, Real)
            or not isfinite(self.size_in) or self.size_in <= 0
        ):
            raise ValueError(f"{self.kind} requires a positive nominal size in inches")
        if self.loop_role not in (None, "controller", "final", "hand", "none"):
            raise ValueError(f"Unknown loop role {self.loop_role!r}")


@dataclass(frozen=True)
class Connection:
    """An undirected connection. Both marks apply only between these endpoints."""

    a: str
    b: str
    reducer: bool = False
    spec_break: bool = False

    def __post_init__(self):
        for name in ("reducer", "spec_break"):
            if not isinstance(getattr(self, name), bool):
                raise ValueError(f"{name} must be a boolean")


@dataclass(frozen=True)
class Finding:
    """A review flag for an item, loop number, index tag or pair of line IDs."""

    rule_id: str
    item: str
    message: str


def _loop_role(item: Item, tag: Tag) -> LoopRole:
    if item.loop_role is not None:
        return item.loop_role
    if tag.letters in {"HV", "PSV"}:
        return "none"
    if "V" in tag.functions or "Z" in tag.functions:
        return "final"
    if "C" in tag.functions:
        return "controller"
    if tag.variable == "H" and tag.functions in {"S", "K"}:
        return "hand"
    return "none"


def _tag_findings(items: Mapping[str, Item], index: Iterable[str]):
    indexed = set()
    for entry in index:
        try:
            tag = parse_tag(entry)
        except TagError as exc:
            yield Finding("invalid-tag", entry, f"Index entry: {exc}")
            continue
        indexed.add(f"{tag.letters}-{tag.loop}")

    first_item = {}
    roles = defaultdict(set)
    for name, item in items.items():
        # A non-text tag (NaN from a spreadsheet, a number) is not missing:
        # parse_tag refuses it below and it is reported as invalid (#8459).
        if item.tag is None or (isinstance(item.tag, str) and not item.tag.strip()):
            yield Finding("missing-tag", name, f"The {item.kind} has no tag.")
            continue
        try:
            tag = parse_tag(item.tag)
        except TagError as exc:
            yield Finding("invalid-tag", name, str(exc))
            continue
        key = f"{tag.letters}-{tag.loop}"
        if key in first_item:
            yield Finding("duplicate-tag", name, f"Tag {key} is also used on {first_item[key]}.")
        else:
            first_item[key] = name
            if key not in indexed:
                yield Finding("missing-from-index", name, f"Tag {key} is missing from the index.")
        roles[tag.loop].add(_loop_role(item, tag))

    for key in sorted(indexed - first_item.keys()):
        yield Finding("missing-from-sheet", key, f"Index tag {key} is missing from the sheet.")
    for loop, members in roles.items():
        if "controller" in members and "final" not in members:
            yield Finding("missing-final-element", loop,
                          f"Loop {loop} has a controller but no final element.")
        if "final" in members and not members.intersection({"controller", "hand"}):
            yield Finding("missing-controller", loop,
                          f"Loop {loop} has a final element but no controller or hand station.")


def _connection_findings(lines, items, connections):
    parsed: dict[str, LineNumber] = {}
    for name, number in lines.items():
        try:
            parsed[name] = parse_line_number(number)
        except (TagError, ZeroDivisionError):
            yield Finding("invalid-line", name, f"Cannot parse line number {number!r}.")

    # Each unmarked device port joins its line to the other unmarked ports.
    ports = defaultdict(set)
    boundaries = set()
    for edge in connections:
        a, b = edge.a, edge.b
        for endpoint in (a, b):
            if endpoint not in lines and endpoint not in items:
                raise ValueError(f"Unknown connection endpoint {endpoint!r}")
        if b in lines:
            a, b = b, a
        if a not in parsed:
            continue
        if b in parsed:
            pair = tuple(sorted((a, b)))
            if not edge.reducer and parsed[a].size_in != parsed[b].size_in:
                yield Finding("size-mismatch", " / ".join(pair),
                              f"Line {a} is {parsed[a].size_in:g} in and line {b} is "
                              f"{parsed[b].size_in:g} in with no reducer.")
            if not edge.spec_break:
                boundaries.add(pair)
        elif b in items and items[b].kind != "instrument":
            size = items[b].size_in
            if not edge.reducer and parsed[a].size_in != size:
                yield Finding("size-mismatch", b,
                              f"Line {a} is {parsed[a].size_in:g} in and {b} is {size:g} in with no reducer.")
            if not edge.spec_break:
                ports[b].add(a)

    for adjacent in ports.values():
        boundaries.update(combinations(sorted(adjacent), 2))
    for a, b in sorted(boundaries):
        left, right = parsed[a], parsed[b]
        if (left.service, left.piping_class) != (right.service, right.piping_class):
            yield Finding("unmarked-spec-break", f"{a} / {b}",
                          f"{a} ({left.service}, {left.piping_class}) connects to "
                          f"{b} ({right.service}, {right.piping_class}) without a marked spec break.")


def check_sheet(
    lines: Mapping[str, str],
    items: Mapping[str, Item],
    connections: Iterable[Connection],
    index: Iterable[str],
) -> list[Finding]:
    """Check line numbers and devices keyed by distinct placement IDs.

    Connections name those IDs in either order. Compare line service and class
    across direct joins and across the unmarked ports of a valve or inline item.
    Give each intervening pipe segment its own ID. The index contains tag text.
    Tag identity uses parsed letters and loop; (SIS) is an annotation.
    """
    if lines.keys() & items.keys():
        raise ValueError("Line and item placement IDs must be distinct")
    return [*_tag_findings(items, index), *_connection_findings(lines, items, connections)]
