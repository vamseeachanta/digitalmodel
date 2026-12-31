# ABOUTME: Reconcile two weight lists item by item: matches, one-list items, double counts,
# ABOUTME: sign errors, unit and datum differences, each with its exact effect on W, LCG, TCG, VCG
"""
Weight-list reconciler with moment effects.

Two lists of the same weights rarely agree line for line: a source table (a lightship
estimate, a weight report) and the items entered in a stability program, for example. A
small entry error moves the centre of gravity more than its weight suggests: an item
counted inside a group total and again on its own, or a deduction entered with the wrong
sign. Comparing the two totals shows that they differ; this module shows which items make
the difference and by how much.

Input
-----
Each list is a :class:`WeightList` of :class:`WeightEntry` rows: ``name``, ``weight``,
``lcg``, ``tcg``, ``vcg``, optionally the weight unit, the length unit and the datum of that
row, and ``includes`` (the names of items a group total already contains). Lists can be
built from rows (:func:`weight_list_from_rows`, :func:`read_weight_csv`) or read from
stability-program ``WEIGHT`` lines (:func:`read_weight_lines`).

Weight units: tonnes ``"t"``, long tons ``"LT"`` (2240 lb), short tons ``"ST"`` (2000 lb)
and kilonewtons ``"kN"`` (weight force, turned into mass with ``gravity``, by default the
standard acceleration of gravity 9.80665 m/s2). Length units: ``"m"`` and ``"ft"``.
Factors: 1 lb = 0.45359237 kg and 1 ft = 0.3048 m, both exact.

A :class:`Datum` places a list's numbers in the common frame of the reconciliation:
``common = origin + sign * value`` per axis (x = LCG, y = TCG, z = VCG), with ``origin`` in
the row's own length unit. The common frame is whatever the caller takes it to be; give
both lists a datum in that one frame.

Method
------
1. **Normalise** every row to the report units (``weight_unit``, ``length_unit``) and the
   common frame.
2. **Counted twice.** Inside each list, a row whose name is a member of another row of the
   same list (by ``includes`` on either list's row of that group name, or by the
   ``groups`` argument) is counted twice. Names in B's ``includes`` and in ``groups``
   pass through ``aliases`` like B's row names. A name repeated in one list more often than in
   the other is counted twice as well (the first copy is matched or is a one-list item).
3. **Match** the remaining rows by name (case and spacing ignored, ``aliases`` maps
   names of list B to names of list A), then the rest by value: equal weight and centre
   within the tolerances, with a ``name differs`` finding. Value matching takes the
   largest set of compatible pairs and, among those, the smallest summed distance, so
   the order of identical rows does not matter.
4. **Classify** each matched pair:

   * ``sign_error``: the weight of B is minus that of A, or one coordinate is minus A's
     while the list as a whole shows no reversed axis;
   * ``unit_mismatch``: the weight ratio B/A equals the ratio of two weight units (for
     example 1.016047 for tonnes read as long tons, 0.984207 for long tons read as
     tonnes); the finding prints the measured B/A and the unit factor separately. A
     coordinate ratio equal to 0.3048 or 1/0.3048 is a feet/metres slip;
   * ``datum``: a coordinate differs by the offset (or reversal) that at least
     ``datum_min_items`` and at least half of the matched pairs share; the list-level
     :class:`DatumFinding` gives the datum (origin in B's own length unit, sign) that
     list B would need to remove it. Its value (report length unit) is
     the midpoint of the sorted window of offsets (spanning at most ``2 * length_abs``)
     that holds the most of them, and a pair counts (and is classed ``datum``) exactly
     when its offset lies within ``length_abs`` of that value, even when the offset alone
     is within tolerance of zero. The report prints value and origin in full. A reversal is
     counted only on pairs that differ, so a pair on the reflection plane (``x_A =
     value / 2``) does not count towards ``datum_min_items``;
   * ``differs``: any other difference beyond tolerance;
   * ``matched``: equal within tolerance.

5. **Effects by moments.** Every row of both lists belongs to exactly one reconciled item.
   For item ``i`` with weight change ``dW_i = sum(w_B) - sum(w_A)`` and moment change
   ``dM_i = sum(w_B * x_B) - sum(w_A * x_A)``, its effect on a centre is::

       effect_i = (dM_i - dW_i * G_A) / W_B

   where ``G_A`` is the centre of list A and ``W_B`` the total of list B. Summed over all
   items, ``sum(dW_i) = W_B - W_A`` and ``sum(effect_i) = M_B / W_B - G_A = G_B - G_A``
   exactly, so the effects add up to the total difference without an order-dependent
   remainder. (Taking effects one at a time, each against the running total, gives the
   same sum but values that depend on the order.)

Missing centres: a centre is not defined for a list whose total weight is zero (an empty
list, or deductions that cancel); the centre effects are then ``None``.

Unnamed rows (a ``WEIGHT`` line without a name) carry a line label for display only:
they are matched by value, never by that label.

Limits: matching is by name and then by value, never by position alone. A finding is a
screening indication for the reviewer, not a verdict on either list.

Command line::

    python -m digitalmodel.naval_architecture.weight_list_reconcile source.csv entered.txt \\
        --a-weight-unit LT --a-length-unit ft --b-weight-unit LT --b-length-unit ft \\
        --b-longitudinal-positive fwd --markdown out.md
"""

from __future__ import annotations

import argparse
import csv
import math
import numbers
import re
from collections import Counter
from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass, field, replace
from pathlib import Path
from typing import Any

__all__ = [
    "G_N",
    "LB_KG",
    "FT_M",
    "KINDS",
    "Datum",
    "WeightEntry",
    "WeightList",
    "Tolerances",
    "ListTotals",
    "ReconciledItem",
    "DatumFinding",
    "Reconciliation",
    "weight_factor_t",
    "length_factor_m",
    "weight_list_from_rows",
    "read_weight_csv",
    "read_weight_lines",
    "reconcile_weight_lists",
    "main",
]

G_N = 9.80665
"""Standard acceleration of gravity [m/s2] (3rd CGPM 1901; NIST SP 811 B.8, exact)."""

LB_KG = 0.45359237
"""Pound (avoirdupois) in kilograms, exact."""

FT_M = 0.3048
"""Foot in metres, exact."""

_LONG_TON_T = 2240.0 * LB_KG / 1000.0  # 1.0160469088 t
_SHORT_TON_T = 2000.0 * LB_KG / 1000.0  # 0.90718474 t

_WEIGHT_ALIASES = {
    "t": "t",
    "tonne": "t",
    "tonnes": "t",
    "metric ton": "t",
    "metric tons": "t",
    "lt": "LT",
    "long ton": "LT",
    "long tons": "LT",
    "lton": "LT",
    "st": "ST",
    "short ton": "ST",
    "short tons": "ST",
    "ston": "ST",
    "kn": "kN",
}
_LENGTH_ALIASES = {
    "m": "m",
    "metre": "m",
    "metres": "m",
    "meter": "m",
    "meters": "m",
    "ft": "ft",
    "foot": "ft",
    "feet": "ft",
}
WEIGHT_UNITS = ("t", "LT", "ST", "kN")
LENGTH_UNITS = ("m", "ft")

KINDS = (
    "matched",
    "counted_twice",
    "only_in_a",
    "only_in_b",
    "sign_error",
    "unit_mismatch",
    "datum",
    "differs",
)
"""Kinds of reconciled item, in report order."""

_AXES = ("lcg", "tcg", "vcg")


def _weight_unit(unit: Any) -> str:
    key = " ".join(str(unit).strip().lower().split())
    if key not in _WEIGHT_ALIASES:
        raise ValueError(f"weight unit {unit!r} must be one of {list(WEIGHT_UNITS)}")
    return _WEIGHT_ALIASES[key]


def _length_unit(unit: Any) -> str:
    key = str(unit).strip().lower()
    if key not in _LENGTH_ALIASES:
        raise ValueError(f"length unit {unit!r} must be one of {list(LENGTH_UNITS)}")
    return _LENGTH_ALIASES[key]


def weight_factor_t(unit: str, gravity: float = G_N) -> float:
    """Tonnes (mass) per one ``unit``; for kN the weight force is divided by ``gravity``."""
    unit = _weight_unit(unit)
    if unit == "t":
        return 1.0
    if unit == "LT":
        return _LONG_TON_T
    if unit == "ST":
        return _SHORT_TON_T
    gravity = _number(gravity, "gravity")
    if gravity <= 0:
        raise ValueError("gravity must be positive")
    return 1.0 / gravity


def length_factor_m(unit: str) -> float:
    """Metres per one ``unit``."""
    return 1.0 if _length_unit(unit) == "m" else FT_M


def _number(value: Any, what: str) -> float:
    """A finite float from a real number (Python or NumPy); bool, NaN and inf refused."""
    if isinstance(value, bool) or not isinstance(value, numbers.Real):
        raise ValueError(f"{what} must be a real number, got {value!r}")
    out = float(value)
    if not math.isfinite(out):
        raise ValueError(f"{what} must be finite, got {value!r}")
    return out


def _key(name: str) -> str:
    return " ".join(str(name).split()).casefold()


@dataclass(frozen=True)
class Datum:
    """Where a list's zero sits in the common frame and which way its axes run.

    ``common = origin + sign * value`` per axis (x = LCG, y = TCG, z = VCG). ``origin`` is
    in the length unit of the rows it applies to; ``signs`` are +1 or -1.
    """

    origin: tuple[float, float, float] = (0.0, 0.0, 0.0)
    signs: tuple[int, int, int] = (1, 1, 1)
    label: str = ""

    def __post_init__(self) -> None:
        origin = tuple(self.origin)
        signs = tuple(self.signs)
        if len(origin) != 3 or len(signs) != 3:
            raise ValueError("datum origin and signs need three values (x, y, z)")
        origin = tuple(_number(v, f"datum origin {a}") for v, a in zip(origin, "xyz"))
        clean = []
        for s, a in zip(signs, "xyz"):
            if (
                isinstance(s, bool)
                or not isinstance(s, numbers.Real)
                or float(s) not in (1.0, -1.0)
            ):
                raise ValueError(f"datum sign {a} must be +1 or -1, got {s!r}")
            clean.append(int(s))
        object.__setattr__(self, "origin", origin)
        object.__setattr__(self, "signs", tuple(clean))


@dataclass(frozen=True)
class WeightEntry:
    """One row of a weight list. ``None`` units or datum mean the list's own."""

    name: str
    weight: float
    lcg: float
    tcg: float
    vcg: float
    weight_unit: str | None = None
    length_unit: str | None = None
    datum: str | None = None
    includes: tuple[str, ...] = ()
    source: str = ""
    named: bool = True
    """False when ``name`` is only a display label (it then plays no part in matching)."""

    def __post_init__(self) -> None:
        if not isinstance(self.named, bool):
            raise ValueError(f"named must be True or False, got {self.named!r}")
        name = " ".join(str(self.name).split())
        if not name:
            raise ValueError("weight entry needs a non-empty name")
        object.__setattr__(self, "name", name)
        for attr in ("weight", "lcg", "tcg", "vcg"):
            object.__setattr__(
                self, attr, _number(getattr(self, attr), f"item {name!r}: {attr}")
            )
        if self.weight_unit is not None:
            object.__setattr__(self, "weight_unit", _weight_unit(self.weight_unit))
        if self.length_unit is not None:
            object.__setattr__(self, "length_unit", _length_unit(self.length_unit))
        if isinstance(self.includes, str):
            raise ValueError(
                f"item {name!r}: includes must be a sequence of names, not a string"
            )
        object.__setattr__(
            self,
            "includes",
            tuple(" ".join(str(n).split()) for n in self.includes if str(n).strip()),
        )


@dataclass(frozen=True)
class WeightList:
    """Rows with their default units and datum; ``datums`` names other datums for rows."""

    entries: tuple[WeightEntry, ...] = ()
    weight_unit: str = "t"
    length_unit: str = "m"
    datum: Datum = field(default_factory=Datum)
    datums: Mapping[str, Datum] = field(default_factory=dict)
    label: str = ""

    def __post_init__(self) -> None:
        entries = tuple(self.entries)
        for e in entries:
            if not isinstance(e, WeightEntry):
                raise ValueError(
                    f"weight list rows must be WeightEntry, got {type(e).__name__}"
                )
            if e.datum is not None and e.datum not in self.datums:
                raise ValueError(
                    f"item {e.name!r}: datum {e.datum!r} not in {sorted(self.datums)}"
                )
        object.__setattr__(self, "entries", entries)
        object.__setattr__(self, "weight_unit", _weight_unit(self.weight_unit))
        object.__setattr__(self, "length_unit", _length_unit(self.length_unit))
        if not isinstance(self.datum, Datum):
            raise ValueError("datum must be a Datum")
        object.__setattr__(self, "datums", dict(self.datums))


@dataclass(frozen=True)
class Tolerances:
    """Equality and recognition limits, in the report units.

    Weights agree when ``|wB - wA| <= weight_abs + weight_rel * |wA|``; coordinates when
    they differ by at most ``length_abs``. A ratio is recognised as a unit ratio when it is
    within ``ratio_rel`` of it.
    """

    weight_abs: float = 1e-6
    weight_rel: float = 1e-6
    length_abs: float = 1e-3
    ratio_rel: float = 1e-3
    datum_min_items: int = 3

    def __post_init__(self) -> None:
        for name in ("weight_abs", "weight_rel", "length_abs", "ratio_rel"):
            value = _number(getattr(self, name), name)
            if value < 0.0:
                raise ValueError(f"{name} must be >= 0, got {value}")
            object.__setattr__(self, name, value)
        n = self.datum_min_items
        if isinstance(n, bool) or not isinstance(n, numbers.Integral) or n < 2:
            raise ValueError(f"datum_min_items must be an integer >= 2, got {n!r}")
        object.__setattr__(self, "datum_min_items", int(n))


@dataclass(frozen=True)
class _Row:
    """A normalised row: report units, common frame."""

    side: str
    index: int
    name: str
    key: str
    w: float
    x: tuple[float, float, float]
    named: bool = True


@dataclass(frozen=True)
class ListTotals:
    """Totals of one list in the report units; centres ``None`` when the weight is zero."""

    count: int
    weight: float
    moments: tuple[float, float, float]
    lcg: float | None
    tcg: float | None
    vcg: float | None


@dataclass(frozen=True)
class ReconciledItem:
    """One reconciled item: the rows of A and B it holds, its findings and its effects.

    ``delta_weight`` and ``delta_moments`` are B minus A. ``effects`` are its share of the
    change of (LCG, TCG, VCG), ``None`` where a centre is not defined.
    """

    kind: str
    findings: tuple[str, ...]
    name_a: str | None
    name_b: str | None
    index_a: int | None
    index_b: int | None
    weight_a: float | None
    weight_b: float | None
    centre_a: tuple[float, float, float] | None
    centre_b: tuple[float, float, float] | None
    delta_weight: float
    delta_moments: tuple[float, float, float]
    effects: tuple[float | None, float | None, float | None]

    @property
    def name(self) -> str:
        return self.name_b if self.name_b is not None else str(self.name_a)


@dataclass(frozen=True)
class DatumFinding:
    """A coordinate difference that most matched pairs share.

    ``kind`` is ``"offset"`` (``x_B = x_A + value``) or ``"reversed"`` (``x_B = value -
    x_A``); ``value`` is in the report length unit. ``origin`` and ``sign`` are the whole
    datum on this axis that list B would need to remove it, in B's own length unit and
    including B's present origin and sign, so they can be given as B's datum (``--b-origin``,
    ``--b-signs``) as printed. They apply to B's rows on B's list datum and length unit; a
    row with its own datum or length unit needs the same shift in its own terms.
    """

    axis: str
    kind: str
    value: float
    count: int
    of: int
    origin: float
    sign: int


@dataclass(frozen=True)
class Reconciliation:
    """Result of :func:`reconcile_weight_lists` in ``weight_unit`` and ``length_unit``."""

    weight_unit: str
    length_unit: str
    a: ListTotals
    b: ListTotals
    items: tuple[ReconciledItem, ...]
    datum_findings: tuple[DatumFinding, ...]
    labels: tuple[str, str] = ("A", "B")
    b_length_unit: str | None = None

    @property
    def delta_weight(self) -> float:
        return self.b.weight - self.a.weight

    @property
    def delta_centres(self) -> tuple[float | None, float | None, float | None]:
        """Centre of B minus centre of A per axis (LCG, TCG, VCG)."""
        out = []
        for ga, gb in zip(
            (self.a.lcg, self.a.tcg, self.a.vcg), (self.b.lcg, self.b.tcg, self.b.vcg)
        ):
            out.append(None if ga is None or gb is None else gb - ga)
        return tuple(out)

    @property
    def discrepancies(self) -> tuple[ReconciledItem, ...]:
        """Items other than ``matched``."""
        return tuple(i for i in self.items if i.kind != "matched")

    def by_kind(self, kind: str) -> tuple[ReconciledItem, ...]:
        if kind not in KINDS:
            raise ValueError(f"kind {kind!r} must be one of {list(KINDS)}")
        return tuple(i for i in self.items if i.kind == kind)

    def effect_sums(
        self,
    ) -> tuple[float, tuple[float | None, float | None, float | None]]:
        """(sum of weight changes, sums of centre effects) over all items."""
        dw = math.fsum(i.delta_weight for i in self.items)
        sums = []
        for k, delta in enumerate(self.delta_centres):
            if delta is None:
                sums.append(None)
                continue
            vals = [i.effects[k] for i in self.items]
            sums.append(None if any(v is None for v in vals) else math.fsum(vals))
        return dw, tuple(sums)

    def rows(self) -> list[dict[str, Any]]:
        """One mapping per item, for CSV or a DataFrame."""
        out = []
        for i in self.items:
            row: dict[str, Any] = {
                "kind": i.kind,
                "findings": "; ".join(i.findings),
                "name_a": i.name_a or "",
                "name_b": i.name_b or "",
                "weight_a": i.weight_a,
                "weight_b": i.weight_b,
                "delta_weight": i.delta_weight,
            }
            for k, axis in enumerate(_AXES):
                row[f"{axis}_a"] = None if i.centre_a is None else i.centre_a[k]
                row[f"{axis}_b"] = None if i.centre_b is None else i.centre_b[k]
            for k, axis in enumerate(_AXES):
                row[f"effect_{axis}"] = i.effects[k]
            out.append(row)
        return out

    def to_markdown(self, *, digits: int = 3, all_items: bool = False) -> str:
        """Totals, datum findings and the discrepancies (or every item) as Markdown."""
        wu, lu = self.weight_unit, self.length_unit

        def f(v: float | None) -> str:
            return "n/a" if v is None else f"{v:,.{digits}f}"

        la, lb = self.labels
        lines = [
            f"| | weight [{wu}] | LCG [{lu}] | TCG [{lu}] | VCG [{lu}] |",
            "|---|---:|---:|---:|---:|",
        ]
        for label, t in ((la, self.a), (lb, self.b)):
            lines.append(
                f"| {label} ({t.count} rows) | {f(t.weight)} | {f(t.lcg)} | {f(t.tcg)} | {f(t.vcg)} |"
            )
        dc = self.delta_centres
        lines.append(
            f"| {lb} - {la} | {f(self.delta_weight)} | {f(dc[0])} | {f(dc[1])} | {f(dc[2])} |"
        )
        dw, sums = self.effect_sums()
        lines.append(
            f"| sum of item effects | {f(dw)} | {f(sums[0])} | {f(sums[1])} | {f(sums[2])} |"
        )
        lines.append("")
        if self.datum_findings:
            for d in self.datum_findings:
                lines.append(
                    f"- Datum: {d.axis.upper()} {d.kind} {_exact(d.value)} {lu} in {d.count} "
                    f"of {d.of} matched pairs (B datum origin {_exact(d.origin)} "
                    f"{self.b_length_unit or lu}, sign {d.sign:+d} would remove it)."
                )
            lines.append("")
        shown = self.items if all_items else self.discrepancies
        lines += [
            f"| kind | item | findings | dW [{wu}] | dLCG [{lu}] | dTCG [{lu}] | dVCG [{lu}] |",
            "|---|---|---|---:|---:|---:|---:|",
        ]
        for i in shown:
            names = (
                i.name
                if i.name_a in (None, i.name_b) or i.name_b is None
                else f"{i.name_a} / {i.name_b}"
            )
            lines.append(
                f"| {i.kind} | {names} | {'; '.join(i.findings)} | {f(i.delta_weight)} | "
                f"{f(i.effects[0])} | {f(i.effects[1])} | {f(i.effects[2])} |"
            )
        if not shown:
            lines.append("| (none) | | | | | | |")
        return "\n".join(lines) + "\n"


# -- loading -------------------------------------------------------------------------------


def _exact(v: float) -> str:
    """A number as the shortest text that reads back as the same float."""
    return repr(float(v) + 0.0)


def _text(raw: Any) -> str:
    if raw is None:
        return ""
    if isinstance(raw, float) and math.isnan(raw):
        return ""
    return str(raw).strip()


def _parse(raw: Any, what: str) -> float:
    if isinstance(raw, str):
        text = raw.strip()
        if not text:
            raise ValueError(f"{what} is required")
        try:
            raw = float(text)
        except ValueError as exc:
            raise ValueError(f"{what}={raw!r} is not a number") from exc
    return _number(raw, what)


def weight_list_from_rows(
    rows: Iterable[Mapping[str, Any]] | Any,
    *,
    weight_unit: str = "t",
    length_unit: str = "m",
    datum: Datum | None = None,
    datums: Mapping[str, Datum] | None = None,
    column_map: Mapping[str, str] | None = None,
    label: str = "",
) -> WeightList:
    """Build a list from row mappings (or a DataFrame, read by ``to_dict("records")``).

    Columns: ``name``, ``weight``, ``lcg``, ``tcg``, ``vcg``, and optionally
    ``weight_unit``, ``length_unit``, ``datum`` and ``includes`` (names separated by ``;``).
    ``column_map`` renames source columns to these. Blank rows are skipped; row numbers in
    errors count a header as row 1.
    """
    if hasattr(rows, "to_dict"):
        rows = rows.to_dict("records")
    rename = dict(column_map or {})
    entries = []
    for line, raw in enumerate(rows, start=2):
        row = {rename.get(k, k): v for k, v in raw.items()}
        if all(_text(v) == "" for v in row.values()):
            continue
        missing = [
            c
            for c in ("name", "weight", "lcg", "tcg", "vcg")
            if _text(row.get(c)) == ""
        ]
        if missing:
            raise ValueError(f"row {line}: missing {missing}")
        name = _text(row["name"])
        includes = tuple(
            n.strip() for n in _text(row.get("includes")).split(";") if n.strip()
        )
        entries.append(
            WeightEntry(
                name=name,
                weight=_parse(row["weight"], f"row {line} weight"),
                lcg=_parse(row["lcg"], f"row {line} lcg"),
                tcg=_parse(row["tcg"], f"row {line} tcg"),
                vcg=_parse(row["vcg"], f"row {line} vcg"),
                weight_unit=_text(row.get("weight_unit")) or None,
                length_unit=_text(row.get("length_unit")) or None,
                datum=_text(row.get("datum")) or None,
                includes=includes,
                source=f"row {line}",
            )
        )
    return WeightList(
        tuple(entries),
        weight_unit=weight_unit,
        length_unit=length_unit,
        datum=datum or Datum(),
        datums=datums or {},
        label=label,
    )


def read_weight_csv(path: str | Path, **kwargs: Any) -> WeightList:
    """:func:`weight_list_from_rows` on a CSV file with a header row."""
    path = Path(path)
    with path.open(newline="", encoding="utf-8-sig") as handle:
        reader = csv.DictReader(handle)
        rename = kwargs.get("column_map") or {}
        headers = [rename.get(k, k) for k in reader.fieldnames or ()]
        if len(set(headers)) != len(headers):
            raise ValueError("duplicate weight CSV header")
        rows = list(reader)
        if any(None in row for row in rows):
            raise ValueError("surplus weight CSV fields")
    kwargs.setdefault("label", path.name)
    return weight_list_from_rows(rows, **kwargs)


_WEIGHT_LINE = re.compile(r"^\s*WEIGHT\b(.*)$", re.IGNORECASE)
_NUMBER = r"[+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?"
_SUFFIXED = re.compile(rf"^({_NUMBER})\s*([A-Za-z]?)$")


def _suffixed(
    field_text: str, letters: tuple[str, str], positive: str | None, what: str
) -> float:
    """A number with an optional direction letter: letters = (positive word letter, other)."""
    m = _SUFFIXED.match(field_text.strip())
    if not m:
        raise ValueError(f"{what}: {field_text.strip()!r} is not a number")
    value = float(m.group(1))
    letter = m.group(2).lower()
    if not letter:
        return value
    if letter not in letters:
        raise ValueError(
            f"{what}: suffix {m.group(2)!r} must be one of {list(letters)}"
        )
    if positive is None:
        raise ValueError(
            f"{what}: suffix {m.group(2)!r} needs the program's positive direction"
        )
    return value if letter == positive else -value


def read_weight_lines(
    text: str,
    *,
    longitudinal_positive: str,
    transverse_positive: str | None = None,
    weight_unit: str = "t",
    length_unit: str = "m",
    datum: Datum | None = None,
    label: str = "",
) -> WeightList:
    """Read stability-program lines ``WEIGHT w, lcg[a|f], tcg, vcg [, name]``.

    ``WEIGHT`` is matched without regard to case; other lines are ignored. An LCG with the
    suffix ``a`` (aft) or ``f`` (forward) is turned into the program's own signed value:
    ``longitudinal_positive`` (``"aft"`` or ``"fwd"``) states which way an unsuffixed
    positive LCG runs, so ``10a`` reads +10 when it is ``"aft"`` and -10 when ``"fwd"``.
    A TCG may carry ``p`` or ``s`` only when ``transverse_positive`` (``"port"`` or
    ``"stbd"``) is given. Anything after the fourth field is the item name (quotes
    stripped); without one the name is the display label ``WEIGHT line <n>`` and the row
    is matched by value only (``named=False``). ``datum`` then places the
    program's numbers in the common frame. Weight and VCG are plain numbers.
    """
    long_key = {"aft": "a", "fwd": "f", "forward": "f"}.get(
        str(longitudinal_positive).strip().lower()
    )
    if long_key is None:
        raise ValueError(
            f"longitudinal_positive must be 'aft' or 'fwd', got {longitudinal_positive!r}"
        )
    trans_key = None
    if transverse_positive is not None:
        trans_key = {"port": "p", "stbd": "s", "starboard": "s"}.get(
            str(transverse_positive).strip().lower()
        )
        if trans_key is None:
            raise ValueError(
                f"transverse_positive must be 'port' or 'stbd', got {transverse_positive!r}"
            )
    entries = []
    for n, line in enumerate(str(text).removeprefix("\ufeff").splitlines(), start=1):
        m = _WEIGHT_LINE.match(line)
        if not m:
            continue
        fields = [f.strip() for f in m.group(1).split(",")]
        if len(fields) < 4 or any(f == "" for f in fields[:4]):
            raise ValueError(
                f"line {n}: WEIGHT needs w, lcg, tcg, vcg; got {line.strip()!r}"
            )
        where = f"line {n}"
        try:
            w = float(fields[0])
            vcg = float(fields[3])
        except ValueError as exc:
            raise ValueError(
                f"{where}: weight and vcg must be plain numbers, got {line.strip()!r}"
            ) from exc
        lcg = _suffixed(fields[1], ("a", "f"), long_key, f"{where} lcg")
        tcg = _suffixed(fields[2], ("p", "s"), trans_key, f"{where} tcg")
        name = ",".join(fields[4:]).strip().strip("\"'").strip()
        entries.append(
            WeightEntry(
                name or f"WEIGHT line {n}",
                w,
                lcg,
                tcg,
                vcg,
                source=where,
                named=bool(name),
            )
        )
    return WeightList(
        tuple(entries),
        weight_unit=weight_unit,
        length_unit=length_unit,
        datum=datum or Datum(),
        label=label,
    )


# -- reconciliation ------------------------------------------------------------------------


def _normalise(
    wl: WeightList, side: str, weight_unit: str, length_unit: str, gravity: float
) -> list[_Row]:
    out_w = weight_factor_t(weight_unit, gravity)
    out_l = length_factor_m(length_unit)
    rows = []
    for index, e in enumerate(wl.entries):
        wu = e.weight_unit or wl.weight_unit
        lu = e.length_unit or wl.length_unit
        datum = wl.datums[e.datum] if e.datum is not None else wl.datum
        w = e.weight * weight_factor_t(wu, gravity) / out_w
        scale = length_factor_m(lu) / out_l
        x = tuple(
            (datum.origin[k] + datum.signs[k] * v) * scale
            for k, v in enumerate((e.lcg, e.tcg, e.vcg))
        )
        rows.append(_Row(side, index, e.name, _key(e.name), w, x, e.named))
    return rows


def _totals(rows: Sequence[_Row]) -> ListTotals:
    w = math.fsum(r.w for r in rows)
    moments = tuple(math.fsum(r.w * r.x[k] for r in rows) for k in range(3))
    scale = math.fsum(abs(r.w) for r in rows)
    if not rows or abs(w) <= 1e-12 * scale or w == 0.0:
        centres: tuple[float | None, ...] = (None, None, None)
    else:
        centres = tuple(m / w for m in moments)
    return ListTotals(len(rows), w, moments, *centres)


def _unit_ratios(gravity: float) -> list[tuple[float, str]]:
    out = []
    for u in WEIGHT_UNITS:
        for v in WEIGHT_UNITS:
            if u != v:
                ratio = weight_factor_t(v, gravity) / weight_factor_t(u, gravity)
                out.append((ratio, f"{u} read as {v}"))
    return out


def _members(values: Sequence[float], centre: float, tol: float) -> set[int]:
    """Indices of the values within ``tol`` of ``centre``: the one membership rule."""
    return {i for i, v in enumerate(values) if abs(v - centre) <= tol}


def _cluster(values: Sequence[float], tol: float) -> tuple[float, int]:
    """A value and the number of entries within ``tol`` of it, the largest such number.

    Any set of entries that one value fits within ``tol`` spans at most ``2 * tol``, so
    every sorted window of entries spanning at most ``2 * tol`` (each left end with each
    right end) is tried, and its midpoint is the candidate; on equal counts the wider
    window wins. The count is taken against the candidate itself, by the same test
    the caller uses to classify the entries, so the value fits every entry counted.
    """
    ordered = sorted(values)
    best, rank = 0.0, (0, -1.0)
    for i, lo in enumerate(ordered):
        # every right end, not only the farthest: in floating point the farthest
        # window's midpoint can drop both ends while a shorter one keeps more. On a
        # tie in count the wider window wins, so its midpoint centres the whole set.
        for hi in ordered[i:]:
            if hi - lo > 2.0 * tol:
                break
            mid = 0.5 * (lo + hi)
            r = (len(_members(values, mid, tol)), hi - lo)
            if r > rank:
                best, rank = mid, r
    return best, rank[0]


def _short(value: float, values: Sequence[float], tol: float) -> float:
    """``value`` rounded to a thousandth of ``tol`` or finer, as short as that allows.

    The rounding moves the value by at most ``tol / 2000``, and it is kept only when the
    same entries stay within ``tol`` and the value stays on the same side of ``tol``. The
    report prints this number exactly, so copying it back as a datum origin removes the
    difference on every entry counted.
    """
    keep = _members(values, value, tol)
    beyond = abs(value) > tol
    start = max(0, math.ceil(-math.log10(tol)) + 3) if tol > 0.0 else 16
    for decimals in range(start, 16):
        v = round(value, decimals)
        if _members(values, v, tol) == keep and (abs(v) > tol) == beyond:
            return v
    return value


def _value_pairs(
    left_a: Sequence[_Row], left_b: Sequence[_Row], cost
) -> list[tuple[int, int]]:
    """A largest set of compatible (A, B) pairs, then the smallest summed distance.

    ``cost(ra, rb)`` is None for an incompatible pair and otherwise a distance in
    ``[0, 4]``. A pair left incompatible costs more than any set of compatible pairs, so
    the assignment first maximises the number of pairs and then prefers exact matches.
    """
    if not left_a or not left_b:
        return []
    from scipy.optimize import linear_sum_assignment

    big = 4.0 * (min(len(left_a), len(left_b)) + 1)
    table = [[cost(ra, rb) for rb in left_b] for ra in left_a]
    matrix = [[big if c is None else c for c in row] for row in table]
    rows, cols = linear_sum_assignment(matrix)
    return sorted(
        (int(i), int(j)) for i, j in zip(rows, cols) if table[i][j] is not None
    )


def reconcile_weight_lists(
    a: WeightList,
    b: WeightList,
    *,
    weight_unit: str = "t",
    length_unit: str = "m",
    gravity: float = G_N,
    tolerances: Tolerances | None = None,
    groups: Mapping[str, Sequence[str]] | None = None,
    aliases: Mapping[str, str] | None = None,
) -> Reconciliation:
    """Reconcile list ``b`` against list ``a`` item by item; see the module docstring.

    ``groups`` maps a group name to the names it contains, for both lists. ``aliases`` maps
    a name in ``b`` to its name in ``a``.
    """
    if not isinstance(a, WeightList) or not isinstance(b, WeightList):
        raise ValueError("a and b must be WeightList")
    gravity = _number(gravity, "gravity")
    if gravity <= 0.0:
        raise ValueError(f"gravity must be > 0, got {gravity}")
    tol = tolerances or Tolerances()
    weight_unit = _weight_unit(weight_unit)
    length_unit = _length_unit(length_unit)
    rows_a = _normalise(a, "a", weight_unit, length_unit, gravity)
    rows_b = _normalise(b, "b", weight_unit, length_unit, gravity)
    alias = {_key(k): _key(v) for k, v in (aliases or {}).items()}

    def resolve(name: str) -> str:
        """A name in A's spelling: B's names pass through the aliases."""
        k = _key(name)
        return alias.get(k, k)

    rows_b = [replace(r, key=resolve(r.name)) for r in rows_b]
    # report units per unit of B's list length, for the datum B would need
    b_scale = length_factor_m(b.length_unit) / length_factor_m(length_unit)
    tot_a, tot_b = _totals(rows_a), _totals(rows_b)

    # group membership, by key, from both lists and the argument
    members: dict[str, set[str]] = {}
    for g, names in (groups or {}).items():
        if isinstance(names, str):
            raise ValueError(f"groups[{g!r}] must be a sequence of names, not a string")
        members.setdefault(resolve(g), set()).update(resolve(n) for n in names)
    for wl, rows, name_key in ((a, rows_a, _key), (b, rows_b, resolve)):
        for e, r in zip(wl.entries, rows):
            if e.includes and r.named:
                members.setdefault(r.key, set()).update(name_key(n) for n in e.includes)

    pending: list[tuple[str, list[_Row], list[_Row], list[str]]] = []
    twice_findings: dict[tuple[str, int], str] = {}

    # 1. counted twice inside a group of the same list
    free = {"a": [], "b": []}
    for side, rows in (("a", rows_a), ("b", rows_b)):
        keys = {r.key for r in rows if r.named}
        for r in rows:
            holders = [
                g
                for g in keys
                if r.named and g != r.key and r.key in members.get(g, ())
            ]
            if holders:
                holder = next(x.name for x in rows if x.key == sorted(holders)[0])
                twice_findings[(side, r.index)] = (
                    f"also inside group {holder!r} in {side.upper()}"
                )
            else:
                free[side].append(r)

    def same_w(wa: float, wb: float) -> bool:
        return abs(wb - wa) <= tol.weight_abs + tol.weight_rel * abs(wa)

    def same_x(xa: tuple, xb: tuple) -> bool:
        return all(abs(p - q) <= tol.length_abs for p, q in zip(xa, xb))

    def distance(ra: _Row, rb: _Row) -> float | None:
        if not (same_w(ra.w, rb.w) and same_x(ra.x, rb.x)):
            return None

        def part(d: float, t: float) -> float:
            return 0.0 if d == 0.0 else (min(1.0, d / t) if t > 0.0 else 1.0)

        wt = tol.weight_abs + tol.weight_rel * abs(ra.w)
        return part(abs(rb.w - ra.w), wt) + sum(
            part(abs(p - q), tol.length_abs) for p, q in zip(ra.x, rb.x)
        )

    # 2. names repeated in one list more often than in the other
    count_a = Counter(r.key for r in free["a"] if r.named)
    count_b = Counter(r.key for r in free["b"] if r.named)
    pairs: list[tuple[_Row, _Row, list[str]]] = []
    paired = {"a": set(), "b": set()}
    for key in count_a:
        if not count_b[key] or count_a[key] == count_b[key] == 1:
            continue
        a_group = [r for r in free["a"] if r.named and r.key == key]
        b_group = [r for r in free["b"] if r.named and r.key == key]
        for i, j in _value_pairs(a_group, b_group, distance):
            ra, rb = a_group[i], b_group[j]
            pairs.append((ra, rb, []))
            paired["a"].add(ra.index)
            paired["b"].add(rb.index)
    kept = {"a": [], "b": []}
    for side, rows, mine, other in (
        ("a", free["a"], count_a, count_b),
        ("b", free["b"], count_b, count_a),
    ):
        seen = Counter(r.key for r in rows if r.index in paired[side])
        for r in rows:
            if r.index in paired[side]:
                continue
            if not r.named:
                kept[side].append(r)
                continue
            seen[r.key] += 1
            allowed = max(1, other[r.key])
            if mine[r.key] > 1 and seen[r.key] > allowed:
                twice_findings[(side, r.index)] = (
                    f"name repeated in {side.upper()} ({mine[r.key]} times)"
                )
            else:
                kept[side].append(r)
    for (side, index), note in twice_findings.items():
        row = (rows_a if side == "a" else rows_b)[index]
        pending.append(
            (
                "counted_twice",
                [row] if side == "a" else [],
                [row] if side == "b" else [],
                [note],
            )
        )

    # 3. match remaining rows by name, then by value
    left_b = list(kept["b"])
    left_a: list[_Row] = []
    for ra in kept["a"]:
        hit = (
            next((rb for rb in left_b if rb.named and rb.key == ra.key), None)
            if ra.named
            else None
        )
        if hit is None:
            left_a.append(ra)
        else:
            left_b.remove(hit)
            pairs.append((ra, hit, []))

    matched = _value_pairs(left_a, left_b, distance)
    used_a = {i for i, _ in matched}
    used_b = {j for _, j in matched}
    for i, j in matched:
        ra, hit = left_a[i], left_b[j]
        notes = (
            [f"name differs ({ra.name!r} / {hit.name!r})"]
            if ra.named and hit.named
            else []
        )
        pairs.append((ra, hit, notes))
    unmatched_a = [ra for i, ra in enumerate(left_a) if i not in used_a]
    left_b = [rb for j, rb in enumerate(left_b) if j not in used_b]
    for ra in unmatched_a:
        pending.append(("only_in_a", [ra], [], ["not in B"]))
    for rb in left_b:
        pending.append(("only_in_b", [], [rb], ["not in A"]))

    # 4. list-level datum patterns over matched pairs
    datum_findings: list[DatumFinding] = []
    datum_fit: dict[int, set[int]] = {0: set(), 1: set(), 2: set()}
    reversed_axis: set[int] = set()
    n_pairs = len(pairs)
    need = max(tol.datum_min_items, math.ceil(0.5 * n_pairs))
    for k, axis in enumerate(_AXES):
        diffs = [rb.x[k] - ra.x[k] for ra, rb, _ in pairs]
        sums = [rb.x[k] + ra.x[k] for ra, rb, _ in pairs]
        o_b, s_b = b.datum.origin[k], b.datum.signs[k]
        off, n_off = _cluster(diffs, tol.length_abs)
        off = _short(off, diffs, tol.length_abs)
        # the shift in B's unit, rounded on B's numbers so the printed origin is exact
        off_b = _short(
            off / b_scale, [d / b_scale for d in diffs], tol.length_abs / b_scale
        )
        # a reversal only counts on pairs that actually differ
        differing = [s for d, s in zip(diffs, sums) if abs(d) > tol.length_abs]
        rev, n_rev = _cluster(differing, tol.length_abs)
        rev = _short(rev, differing, tol.length_abs)
        rev_b = _short(
            rev / b_scale, [d / b_scale for d in differing], tol.length_abs / b_scale
        )
        if (
            n_pairs >= need
            and abs(off) > tol.length_abs
            and n_off >= need
            and n_off >= n_rev
        ):
            datum_findings.append(
                DatumFinding(axis, "offset", off, n_off, n_pairs, o_b - off_b, s_b)
            )
            datum_fit[k] = _members(diffs, off, tol.length_abs)
        elif n_pairs >= need and n_rev >= need:
            datum_findings.append(
                DatumFinding(axis, "reversed", rev, n_rev, n_pairs, rev_b - o_b, -s_b)
            )
            datum_fit[k] = {
                i
                for i, (d, s) in enumerate(zip(diffs, sums))
                if abs(d) > tol.length_abs and abs(s - rev) <= tol.length_abs
            }
            reversed_axis.add(k)

    # 5. classify matched pairs
    ratios = _unit_ratios(gravity)
    for i, (ra, rb, notes) in enumerate(pairs):
        found: list[tuple[str, str]] = [("matched", n) for n in notes]
        if not same_w(ra.w, rb.w):
            if ra.w != 0.0 and same_w(-ra.w, rb.w):
                found.append(("sign_error", "weight sign reversed"))
            else:
                ratio = rb.w / ra.w if ra.w != 0.0 else math.inf
                hit = next(
                    (
                        (r, t)
                        for r, t in ratios
                        if abs(ratio / r - 1.0) <= tol.ratio_rel
                    ),
                    None,
                )
                if hit is not None:
                    found.append(
                        (
                            "unit_mismatch",
                            f"weight looks like {hit[1]} (measured B/A = {ratio:.6g};"
                            f" unit factor {hit[0]:.7g})",
                        )
                    )
                else:
                    found.append(
                        (
                            "differs",
                            f"weight differs by {rb.w - ra.w:.6g} {weight_unit}",
                        )
                    )
        for k, axis in enumerate(_AXES):
            xa, xb = ra.x[k], rb.x[k]
            # a pair the datum finding counts is classed datum, even when its own
            # offset is within tolerance of zero
            if i in datum_fit[k]:
                found.append(
                    (
                        "datum",
                        f"{axis.upper()} fits the list {('reversal' if k in reversed_axis else 'offset')}",
                    )
                )
                continue
            if abs(xb - xa) <= tol.length_abs:
                continue
            elif abs(xb + xa) <= tol.length_abs and k not in reversed_axis:
                found.append(("sign_error", f"{axis.upper()} sign reversed"))
            elif abs(xa) > tol.length_abs and any(
                abs((xb / xa) / r - 1.0) <= tol.ratio_rel for r in (FT_M, 1.0 / FT_M)
            ):
                found.append(
                    (
                        "unit_mismatch",
                        f"{axis.upper()} looks like a feet/metres slip (B/A = {xb / xa:.6g})",
                    )
                )
            else:
                found.append(
                    (
                        "differs",
                        f"{axis.upper()} differs by {xb - xa:.6g} {length_unit}",
                    )
                )
        kinds = [k for k, _ in found]
        kind = next(
            (
                k
                for k in ("sign_error", "unit_mismatch", "datum", "differs")
                if k in kinds
            ),
            "matched",
        )
        pending.append((kind, [ra], [rb], [t for _, t in found]))

    # 6. effects by moments
    w_b = tot_b.weight
    centre_a = (tot_a.lcg, tot_a.tcg, tot_a.vcg)
    items = []
    for kind, ra_rows, rb_rows, notes in pending:
        dw = math.fsum(r.w for r in rb_rows) - math.fsum(r.w for r in ra_rows)
        dm = tuple(
            math.fsum(r.w * r.x[k] for r in rb_rows)
            - math.fsum(r.w * r.x[k] for r in ra_rows)
            for k in range(3)
        )
        if tot_b.lcg is None or centre_a[0] is None:
            effects: tuple[float | None, ...] = (None, None, None)
        else:
            effects = tuple((dm[k] - dw * centre_a[k]) / w_b for k in range(3))
        ra0 = ra_rows[0] if ra_rows else None
        rb0 = rb_rows[0] if rb_rows else None
        items.append(
            ReconciledItem(
                kind=kind,
                findings=tuple(notes),
                name_a=ra0.name if ra0 else None,
                name_b=rb0.name if rb0 else None,
                index_a=ra0.index if ra0 else None,
                index_b=rb0.index if rb0 else None,
                weight_a=ra0.w if ra0 else None,
                weight_b=rb0.w if rb0 else None,
                centre_a=ra0.x if ra0 else None,
                centre_b=rb0.x if rb0 else None,
                delta_weight=dw,
                delta_moments=dm,
                effects=effects,
            )
        )
    order = {k: n for n, k in enumerate(KINDS)}
    items.sort(
        key=lambda it: (
            order[it.kind],
            it.index_a if it.index_a is not None else math.inf,
            it.index_b if it.index_b is not None else math.inf,
        )
    )
    return Reconciliation(
        weight_unit=weight_unit,
        length_unit=length_unit,
        a=tot_a,
        b=tot_b,
        items=tuple(items),
        datum_findings=tuple(datum_findings),
        labels=(a.label or "A", b.label or "B"),
        b_length_unit=b.length_unit,
    )


# -- command line --------------------------------------------------------------------------


def _load(path: str, prefix: str, args: argparse.Namespace) -> WeightList:
    datum = Datum(
        tuple(getattr(args, f"{prefix}_origin")),
        tuple(getattr(args, f"{prefix}_signs")),
    )
    wu = getattr(args, f"{prefix}_weight_unit")
    lu = getattr(args, f"{prefix}_length_unit")
    if Path(path).suffix.lower() == ".csv":
        return read_weight_csv(path, weight_unit=wu, length_unit=lu, datum=datum)
    positive = getattr(args, f"{prefix}_longitudinal_positive")
    if positive is None:
        raise SystemExit(
            f"--{prefix}-longitudinal-positive is needed to read WEIGHT lines from {path}"
        )
    return read_weight_lines(
        Path(path).read_text(encoding="utf-8-sig"),
        longitudinal_positive=positive,
        transverse_positive=getattr(args, f"{prefix}_transverse_positive"),
        weight_unit=wu,
        length_unit=lu,
        datum=datum,
        label=Path(path).name,
    )


def _same_file(p: Path, q: Path) -> bool:
    """True when two paths name one file (same spelling resolved, link or hard link)."""
    if p.resolve() == q.resolve():
        return True
    try:
        return p.exists() and q.exists() and p.samefile(q)
    except OSError:
        return False


def _check_outputs(parser: argparse.ArgumentParser, args: argparse.Namespace) -> None:
    """Refuse an output that is an input or the other output, before writing anything."""
    outputs = [
        (f"--{o}", Path(getattr(args, o)))
        for o in ("csv", "markdown")
        if getattr(args, o)
    ]
    inputs = [("list A", Path(args.a)), ("list B", Path(args.b))]
    for n, (flag, out) in enumerate(outputs):
        for what, other in inputs + outputs[n + 1 :]:
            if _same_file(out, other):
                parser.error(f"{flag} {out} is the same file as {what} {other}")


def main(argv: Sequence[str] | None = None) -> int:
    p = argparse.ArgumentParser(description="Reconcile two weight lists item by item.")
    p.add_argument(
        "a", help="list A: CSV (name, weight, lcg, tcg, vcg, ...) or WEIGHT lines"
    )
    p.add_argument("b", help="list B: CSV or WEIGHT lines")
    for side in ("a", "b"):
        p.add_argument(f"--{side}-weight-unit", default="t", choices=WEIGHT_UNITS)
        p.add_argument(f"--{side}-length-unit", default="m", choices=LENGTH_UNITS)
        p.add_argument(f"--{side}-origin", type=float, nargs=3, default=(0.0, 0.0, 0.0))
        p.add_argument(f"--{side}-signs", type=int, nargs=3, default=(1, 1, 1))
        p.add_argument(f"--{side}-longitudinal-positive", choices=("aft", "fwd"))
        p.add_argument(f"--{side}-transverse-positive", choices=("port", "stbd"))
    p.add_argument("--weight-unit", default="t", choices=WEIGHT_UNITS)
    p.add_argument("--length-unit", default="m", choices=LENGTH_UNITS)
    p.add_argument("--csv", help="write one row per item")
    p.add_argument("--markdown", help="write the Markdown report")
    args = p.parse_args(argv)
    _check_outputs(p, args)
    result = reconcile_weight_lists(
        _load(args.a, "a", args),
        _load(args.b, "b", args),
        weight_unit=args.weight_unit,
        length_unit=args.length_unit,
    )
    text = result.to_markdown()
    if args.markdown:
        Path(args.markdown).write_text(text, encoding="utf-8", newline="\n")
    if args.csv:
        rows = result.rows()
        with Path(args.csv).open("w", newline="", encoding="utf-8") as handle:
            writer = csv.DictWriter(
                handle,
                fieldnames=list(rows[0]) if rows else ["kind"],
                lineterminator="\n",
            )
            writer.writeheader()
            writer.writerows(rows)
    print(text, end="")
    return 0


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main())
