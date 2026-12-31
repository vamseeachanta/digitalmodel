# ABOUTME: Compare the tank tables (compartment capacities) of two stability models: match
# ABOUTME: compartments by centroid, allow grouped tanks, report % differences and likely causes
"""
Tank-table comparator for two stability models (issue #6133).

Two stability programs describe the same ship with tank tables that rarely agree name for
name: one model splits a tank in two, another measures LCG from midship instead of the aft
perpendicular, a third reports volume net of a different permeability. This module compares
two such tables on their geometry, not their names.

Input
-----
Each table holds one row per compartment with the columns of :data:`COLUMNS`:

``name``, ``volume_m3`` (capacity at 100 % full), ``permeability``, ``spgr`` (specific
gravity of the contents, relative to fresh water at 1.000 t/m3), ``weight_t``, ``lcg_m``,
``tcg_m``, ``vcg_m`` and ``fsm_tm`` (maximum free-surface moment, t*m).

A table is a :class:`pandas.DataFrame`, a mapping of column name to sequence, a sequence of
row mappings or the path of a CSV file. ``column_map`` renames source columns to these names.
Each table carries its own :class:`TableFrame`: the position of its origin in the common frame
and the sign of each axis, and whether ``volume_m3`` is net of permeability (``"net"``, the
usual tank-table capacity) or gross moulded volume (``"gross"``).

Method
------
1. **Normalise** each centroid into the common frame: ``common = origin + sign * value``.
   The common frame is the one the caller names (for example LCG positive forward from the
   aft perpendicular, TCG positive to port, VCG above the base line).
2. **Match** compartments by centroid, because names differ between models:

   * pass 1, one to one: every centroid component within ``tolerance_m`` and the gross volume
     within ``volume_tolerance`` of side A's, ``|B - A| / A``;
   * pass 2, groups: one tank on one side against two to ``max_group`` tanks on the other.
     The group's centroid is the gross-volume-weighted mean of its members and its volume, weight
     and free-surface moment are their sums; the same centroid test and the same A-relative
     volume test apply whichever side holds the group;
   * pass 3, one to one on centroid only, every tolerance times ``loose_factor``: these are
     the pairs whose volume disagrees (a partial definition or an un-deducted void).

   Passes 1 and 3 are greedy on the normalised centroid distance, with names breaking ties.
   Pass 2 visits the single tanks from the largest gross volume down, first in A, then in
   B, and repeats until no group is found. For each single it keeps the ``group_candidates``
   nearest tanks of the other side and picks the group with the smallest A-relative volume
   error, then the smallest centroid distance, then the fewest members, then the name. No
   pass depends on row order.
3. **Report** for each match the % difference ``(B - A) / A * 100`` of volume, weight and
   FSM as reported, and of volume and weight at equal permeability and SpGr (gross volume
   ``V / mu``, weight ``W / (mu * SpGr)``), with the centroid differences in metres.
   A convention difference such as permeability 0.95 against 0.985 reads -3.6 % as reported
   and 0.0 % at equal permeability.
4. **List** the rows left unmatched on each side and the rows that cannot take part
   (a non-finite or non-positive volume or a non-finite centroid), with the reason.
5. **Flag** likely causes on each match:

   * ``partial definition``: the smaller side's gross volume is at least
     ``partial_volume_fraction`` below the larger's and its TCG lies at least
     ``outboard_shift_m`` further outboard;
   * ``un-deducted void``: the gross volume of one side is at least ``void_volume_fraction``
     higher and the largest single-axis centroid change (not the vector distance) is at
     least ``centroid_shift_m``;
   * ``permeability or SpGr convention``: the reported volume, weight or FSM differs by more than
     ``convention_fraction`` while the value at equal permeability and SpGr agrees within it;
   * ``weight differs from volume x SpGr``: inside one table, ``weight_t`` disagrees with
     ``volume_m3 * spgr`` (net basis) by more than ``convention_fraction``. Each member of a
     group is checked on its own and named, so errors of opposite sign cannot cancel.

   "At least" and "within" include the limit, with a roundoff allowance of 1e-9 (so
   ``40.05 - 40 = 0.04999999999999716`` m meets 0.05 m); "more than" excludes it. A NaN
   difference is never "within" a limit.
   A flag is a screening indication for the reviewer, not a finding on the model.

   Every default threshold is a project choice, not a value from a code or standard:
   matching tolerance 1.0, 0.5, 0.5 m and 10 % volume, groups of up to 4 from 8 candidates,
   centroid-only pass at 3.0, 1.5, 1.5 m; flags at 20 % and 0.10 m, 3 % and 0.05 m, 0.5 %.

Free-surface moment
-------------------
The free-surface moment of a rectangular tank of length ``l`` (along the ship) and breadth
``b`` (across the ship) is ``rho * l * b**3 / 12`` (transverse second moment of the free
surface times the liquid density). A longitudinal centre-line bulkhead halves ``b`` in each
tank and so quarters the total; a group of two half tanks therefore reads -75 % FSM against
the undivided tank. That is a real difference in free-surface effect, reported as such.
The formula ``M_fs = l * b**3 * rho / 12`` and the sum of the moments of the tanks are in
UK MCA, MSIS 43 Rev 05.23, Part B, Annex 1, 2.1.1, p. 103. The synthetic examples also
scale FSM by the permeability; whether a source program does so is not established. The
equal-basis FSM ``FSM / (mu * SpGr)`` compares like with like only when both programs
scale FSM by the volume permeability. A group's equal-basis weight and FSM are the sums of
each member's own normalised value.

Missing values in ``spgr``, ``weight_t`` or ``fsm_tm`` leave the affected differences as
``None`` (not established); they are never taken as zero. A missing ``permeability`` does
the same on a ``"gross"`` table. On a ``"net"`` table (the default) it is an exception:
the gross volume, which every matching pass uses, is not established, so the row is
rejected with that reason and takes no part. Give that table as ``"gross"`` when its
``volume_m3`` is the moulded volume.

The command line refuses an output path that names an input table, or one file for both
outputs (also through a link), before it writes anything.

Command line::

    python -m digitalmodel.naval_architecture.tank_table_compare A.csv B.csv \\
        --b-origin 60 0 0 --b-signs 1 -1 1 --csv out.csv --markdown out.md
"""

from __future__ import annotations

import argparse
import csv
import itertools
import math
import numbers
import os
import re
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Iterable, Mapping, Optional, Sequence

__all__ = [
    "COLUMNS",
    "TableFrame",
    "Compartment",
    "MatchTolerances",
    "TankMatch",
    "RejectedRow",
    "TankTableComparison",
    "load_tank_table",
    "compare_tank_tables",
    "main",
]

COLUMNS = ("name", "volume_m3", "permeability", "spgr", "weight_t", "lcg_m", "tcg_m", "vcg_m",
           "fsm_tm")
_REQUIRED = ("name", "volume_m3", "lcg_m", "tcg_m", "vcg_m")
_OPTIONAL = ("permeability", "spgr", "weight_t", "fsm_tm")


@dataclass(frozen=True)
class TableFrame:
    """Origin and sign convention of one table, and the basis of its volume column.

    ``origin_m`` is the position of the table's zero in the common frame (x, y, z), and
    both transverse origins must be on the centreline.
    ``signs`` is +1 or -1 per axis: ``common = origin + sign * table_value``.
    """

    origin_m: tuple = (0.0, 0.0, 0.0)
    signs: tuple = (1, 1, 1)
    volume_basis: str = "net"

    def __post_init__(self) -> None:
        origin = tuple(_finite(v, f"origin_m[{i}]") for i, v in enumerate(self.origin_m))
        if len(origin) != 3:
            raise ValueError(f"origin_m needs 3 values (x, y, z), got {len(origin)}")
        if origin[1] != 0:
            raise ValueError("transverse origin must be on the centreline")
        signs = tuple(self.signs)
        if len(signs) != 3 or any(s not in (1, -1) for s in signs):
            raise ValueError(f"signs must be three values of +1 or -1, got {self.signs!r}")
        if self.volume_basis not in ("net", "gross"):
            raise ValueError(f"volume_basis must be 'net' or 'gross', got {self.volume_basis!r}")
        object.__setattr__(self, "origin_m", origin)
        object.__setattr__(self, "signs", tuple(int(s) for s in signs))

    def to_common(self, lcg: float, tcg: float, vcg: float) -> tuple:
        o, s = self.origin_m, self.signs
        return (o[0] + s[0] * lcg, o[1] + s[1] * tcg, o[2] + s[2] * vcg)


@dataclass(frozen=True)
class Compartment:
    """One compartment, or a group of compartments, in the common frame."""

    names: tuple
    volume_m3: float                  # as reported (net or gross per the table's basis)
    gross_volume_m3: float            # moulded volume, permeability removed
    permeability: Optional[float]
    spgr: Optional[float]
    weight_t: Optional[float]
    centroid_m: tuple                 # (LCG, TCG, VCG) in the common frame
    fsm_tm: Optional[float]
    members: tuple = ()               # the single compartments of a group; () for a single

    @property
    def name(self) -> str:
        return " + ".join(self.names)

    @property
    def singles(self) -> tuple:
        """The single compartments this row stands for (itself when it is not a group)."""
        return self.members or (self,)

    @property
    def weight_equal_basis(self) -> Optional[float]:
        """Weight at permeability 1 and SpGr 1: ``W / (mu * SpGr)`` on the net basis.

        A group sums each member's own normalised weight; dividing the summed weight by a
        mean permeability and SpGr would be wrong when the members differ."""
        if self.members:
            return _sum_or_none([m.weight_equal_basis for m in self.members])
        if self.weight_t is None or self.permeability is None or self.spgr is None:
            return None
        return self.weight_t / (self.permeability * self.spgr)

    @property
    def fsm_equal_basis(self) -> Optional[float]:
        """FSM at permeability 1 and SpGr 1 (free-surface second moment, m^4).

        A group sums each member's own normalised FSM. This assumes the source program
        scales FSM by the volume permeability; see the module notes."""
        if self.members:
            return _sum_or_none([m.fsm_equal_basis for m in self.members])
        if self.fsm_tm is None or self.permeability is None or self.spgr is None:
            return None
        return self.fsm_tm / (self.permeability * self.spgr)


@dataclass(frozen=True)
class RejectedRow:
    table: str
    name: str
    reason: str


@dataclass(frozen=True)
class MatchTolerances:
    """Matching and flagging thresholds. Lengths in metres, fractions as ratios."""

    tolerance_m: tuple = (1.0, 0.5, 0.5)
    volume_tolerance: float = 0.10
    max_group: int = 4
    group_candidates: int = 8
    loose_factor: float = 3.0
    partial_volume_fraction: float = 0.20
    outboard_shift_m: float = 0.10
    void_volume_fraction: float = 0.03
    centroid_shift_m: float = 0.05
    convention_fraction: float = 0.005

    def __post_init__(self) -> None:
        tol = tuple(_finite(v, f"tolerance_m[{i}]") for i, v in enumerate(self.tolerance_m))
        if len(tol) != 3 or any(t <= 0 for t in tol):
            raise ValueError(f"tolerance_m needs three positive lengths, got {self.tolerance_m!r}")
        object.__setattr__(self, "tolerance_m", tol)
        for name in ("volume_tolerance", "loose_factor", "partial_volume_fraction",
                     "outboard_shift_m", "void_volume_fraction", "centroid_shift_m",
                     "convention_fraction"):
            value = _finite(getattr(self, name), name)
            if value <= 0:
                raise ValueError(f"{name} must be positive, got {value}")
            object.__setattr__(self, name, value)
        if self.loose_factor < 1:
            raise ValueError(f"loose_factor must be at least 1, got {self.loose_factor}")
        for name in ("max_group", "group_candidates"):
            value = getattr(self, name)
            if isinstance(value, bool) or not isinstance(value, numbers.Integral) or value < 1:
                raise ValueError(f"{name} must be a positive integer, got {value!r}")
            object.__setattr__(self, name, int(value))


@dataclass(frozen=True)
class TankMatch:
    """One matched pair; either side may be a group of compartments."""

    a: Compartment
    b: Compartment
    method: str                       # "one-to-one", "group" or "centroid only"
    flags: tuple = ()

    def pct(self, quantity: str) -> Optional[float]:
        """% difference (B - A) / A * 100; None when either value is not established."""
        va, vb = _quantity(self.a, quantity), _quantity(self.b, quantity)
        return _pct(va, vb)

    def delta_m(self, axis: int) -> float:
        return self.b.centroid_m[axis] - self.a.centroid_m[axis]


_QUANTITIES = {
    "volume": "volume_m3",
    "volume_equal_basis": "gross_volume_m3",
    "weight": "weight_t",
    "weight_equal_basis": "weight_equal_basis",
    "fsm": "fsm_tm",
    "fsm_equal_basis": "fsm_equal_basis",
}

_REPORT_COLUMNS = (
    "a", "b", "method", "volume_a_m3", "volume_b_m3", "volume_pct", "volume_equal_basis_pct",
    "weight_a_t", "weight_b_t", "weight_pct", "weight_equal_basis_pct",
    "lcg_a_m", "lcg_b_m", "lcg_delta_m", "lcg_pct", "tcg_a_m", "tcg_b_m", "tcg_delta_m",
    "tcg_pct", "vcg_a_m", "vcg_b_m", "vcg_delta_m", "vcg_pct", "fsm_a_tm", "fsm_b_tm",
    "fsm_pct", "fsm_equal_basis_pct", "flags",
)


@dataclass(frozen=True)
class TankTableComparison:
    matches: tuple
    unmatched_a: tuple
    unmatched_b: tuple
    rejected: tuple
    tolerances: MatchTolerances
    reference_lengths_m: Optional[tuple] = None
    labels: tuple = ("A", "B")

    def centroid_pct(self, match: TankMatch, axis: int) -> Optional[float]:
        """Centroid difference as % of the reference length of that axis, when one is given;
        otherwise as % of side A's coordinate in the common frame (origin dependent), and
        None at a zero coordinate."""
        delta = match.delta_m(axis)
        if self.reference_lengths_m is not None:
            return 100.0 * delta / self.reference_lengths_m[axis]
        base = match.a.centroid_m[axis]
        return None if abs(base) < 1e-12 else 100.0 * delta / base

    def rows(self) -> list:
        out = []
        for m in self.matches:
            row: dict = {"a": m.a.name, "b": m.b.name, "method": m.method,
                         "volume_a_m3": m.a.volume_m3, "volume_b_m3": m.b.volume_m3,
                         "volume_pct": m.pct("volume"),
                         "volume_equal_basis_pct": m.pct("volume_equal_basis"),
                         "weight_a_t": m.a.weight_t, "weight_b_t": m.b.weight_t,
                         "weight_pct": m.pct("weight"),
                         "weight_equal_basis_pct": m.pct("weight_equal_basis")}
            for axis, key in enumerate(("lcg", "tcg", "vcg")):
                row[f"{key}_a_m"] = m.a.centroid_m[axis]
                row[f"{key}_b_m"] = m.b.centroid_m[axis]
                row[f"{key}_delta_m"] = m.delta_m(axis)
                row[f"{key}_pct"] = self.centroid_pct(m, axis)
            row.update({"fsm_a_tm": m.a.fsm_tm, "fsm_b_tm": m.b.fsm_tm, "fsm_pct": m.pct("fsm"),
                        "fsm_equal_basis_pct": m.pct("fsm_equal_basis"),
                        "flags": "; ".join(m.flags)})
            out.append(row)
        return out

    def write_csv(self, path) -> Path:
        path = Path(path)
        with path.open("w", newline="", encoding="utf-8") as fh:
            writer = csv.DictWriter(fh, fieldnames=_REPORT_COLUMNS)
            writer.writeheader()
            for row in self.rows():
                writer.writerow({k: _csv_value(v) for k, v in row.items()})
        return path

    def to_markdown(self) -> str:
        la, lb = self.labels
        n_a = sum(len(m.a.names) for m in self.matches)
        n_b = sum(len(m.b.names) for m in self.matches)
        lines = [
            f"# Tank-table comparison: {la} against {lb}",
            "",
            f"{len(self.matches)} matches cover {n_a} compartments of {la} and {n_b} of {lb}; "
            f"{len(self.unmatched_a)} of {la} and {len(self.unmatched_b)} of {lb} are "
            f"unmatched; {len(self.rejected)} rows cannot take part. "
            f"Differences are ({lb} - {la}) / {la}. 'Equal basis' removes permeability and SpGr. "
            "'n/e' marks a value that is not established.",
            "",
            "| " + " | ".join((la, lb, "Method", "Volume %", "Volume % equal basis", "Weight %",
                               "Weight % equal basis", "dLCG m", "dTCG m", "dVCG m", "FSM %",
                               "Flags")) + " |",
            "|" + "---|" * 12,
        ]
        for m in self.matches:
            cells = (m.a.name, m.b.name, m.method, _fmt(m.pct("volume")),
                     _fmt(m.pct("volume_equal_basis")), _fmt(m.pct("weight")),
                     _fmt(m.pct("weight_equal_basis")), _fmt(m.delta_m(0), 3),
                     _fmt(m.delta_m(1), 3), _fmt(m.delta_m(2), 3), _fmt(m.pct("fsm")),
                     "; ".join(m.flags) or "-")
            lines.append("| " + " | ".join(str(c).replace("|", "/") for c in cells) + " |")
        lines += ["", "Table 1: matched compartments.", ""]
        for label, items in ((la, self.unmatched_a), (lb, self.unmatched_b)):
            lines.append(f"Unmatched in {label}: "
                         + (", ".join(c.name for c in items) if items else "none") + ".")
        if self.rejected:
            lines += ["", "Rows that cannot take part:"]
            lines += [f"- {r.table} `{r.name}`: {r.reason}" for r in self.rejected]
        tol = self.tolerances
        lines += ["", f"Matching tolerances: centroid {tol.tolerance_m} m, gross volume "
                      f"{100 * tol.volume_tolerance:g} %, groups up to {tol.max_group}, "
                      f"centroid-only pass at x{tol.loose_factor:g}. "
                      "Flags are screening indications for review.", ""]
        return "\n".join(lines)

    def write_markdown(self, path) -> Path:
        path = Path(path)
        path.write_text(self.to_markdown(), encoding="utf-8")
        return path


# --------------------------------------------------------------------------- input


def _finite(value: Any, name: str) -> float:
    if isinstance(value, bool) or not isinstance(value, numbers.Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value}")
    return value


def _cell(value: Any) -> Optional[float]:
    """A numeric cell as float, or None for an empty / NaN / non-numeric cell."""
    if value is None or isinstance(value, bool):
        return None
    if isinstance(value, str):
        text = value.strip()
        if not text:
            return None
        try:
            value = float(text)
        except ValueError:
            return None
    if not isinstance(value, numbers.Real):
        return None
    value = float(value)
    return value if math.isfinite(value) else None


def _check_columns(columns):
    seen = set()
    for name in columns:
        if name in seen:
            raise ValueError(f"duplicate column {name!r}")
        seen.add(name)


def _records(table: Any) -> list:
    if isinstance(table, (str, Path)):
        with Path(table).open(newline="", encoding="utf-8-sig") as fh:
            reader = csv.DictReader(fh)
            _check_columns(reader.fieldnames or [])
            return list(reader)
    if hasattr(table, "to_dict") and hasattr(table, "columns"):       # pandas DataFrame
        _check_columns(table.columns)
        return table.to_dict(orient="records")
    if isinstance(table, Mapping):
        keys = list(table)
        for k in keys:
            if isinstance(table[k], (str, bytes, bytearray)):
                raise ValueError(f"column {k} needs a sequence of cells")
        lengths = {len(table[k]) for k in keys}
        if len(lengths) > 1:
            raise ValueError(f"columns of the table have different lengths: {sorted(lengths)}")
        n = lengths.pop() if lengths else 0
        return [{k: table[k][i] for k in keys} for i in range(n)]
    if isinstance(table, Iterable):
        rows = list(table)
        if not all(isinstance(r, Mapping) for r in rows):
            raise ValueError("a table given as a sequence must hold one mapping per row")
        return [dict(r) for r in rows]
    raise ValueError(f"cannot read a tank table from {type(table).__name__}")


def load_tank_table(table: Any, frame: Optional[TableFrame] = None, *, label: str = "A",
                    column_map: Optional[Mapping[str, str]] = None) -> tuple:
    """Read one table into common-frame :class:`Compartment` rows.

    Returns ``(compartments, rejected)``. A missing required column, a duplicate name, a
    permeability outside (0, 1] or a non-positive SpGr raises ValueError naming the row.
    A non-finite or non-positive volume, a non-finite centroid or a gross volume
    (``volume / permeability`` on a net basis) that overflows to inf rejects that row, with
    the reason, instead of failing the table.
    """
    frame = frame or TableFrame()
    rename = dict(column_map or {})
    records = []
    for row in _records(table):
        columns = [rename.get(str(k).strip(), str(k).strip()).strip() for k in row]
        _check_columns(columns)
        records.append(dict(zip(columns, row.values())))
    if not records:
        raise ValueError(f"table {label} has no rows")
    present = set().union(*(r.keys() for r in records))
    missing = [c for c in _REQUIRED if c not in present]
    if missing:
        raise ValueError(f"table {label} lacks required column(s) {missing}; "
                         f"columns found: {sorted(present)}")

    compartments, rejected, seen = [], [], set()
    for index, r in enumerate(records):
        raw_name = r.get("name")
        name = "" if raw_name is None else str(raw_name).strip()
        if not name or name.lower() == "nan":
            raise ValueError(f"table {label} row {index + 1} has no compartment name")
        if name in seen:
            raise ValueError(f"table {label} repeats compartment name {name!r}")
        seen.add(name)
        volume = _cell(r.get("volume_m3"))
        centroid = [_cell(r.get(c)) for c in ("lcg_m", "tcg_m", "vcg_m")]
        if volume is None or volume <= 0:
            rejected.append(RejectedRow(label, name,
                                        f"volume_m3 {r.get('volume_m3')!r} is not a positive number"))
            continue
        if any(c is None for c in centroid):
            bad = [k for k, c in zip(("lcg_m", "tcg_m", "vcg_m"), centroid) if c is None]
            rejected.append(RejectedRow(label, name, f"{', '.join(bad)} not a finite number"))
            continue
        perm, spgr = _cell(r.get("permeability")), _cell(r.get("spgr"))
        if perm is not None and not 0 < perm <= 1:
            raise ValueError(f"table {label} {name!r}: permeability {perm} outside (0, 1]")
        if spgr is not None and spgr <= 0:
            raise ValueError(f"table {label} {name!r}: spgr {spgr} must be positive")
        if frame.volume_basis == "net":
            gross = None if perm is None else volume / perm
        else:
            gross = volume
        if gross is None:
            rejected.append(RejectedRow(label, name, "permeability missing, so the gross volume "
                                        "of a net-basis table is not established"))
            continue
        if not math.isfinite(gross):
            rejected.append(RejectedRow(label, name, f"gross volume {volume!r} / {perm!r} "
                                        "overflows; it is not a finite number"))
            continue
        fsm = _cell(r.get("fsm_tm"))
        if fsm is not None and fsm < 0:
            raise ValueError(f"table {label} row {index + 1}: fsm_tm must be nonnegative")
        compartments.append(Compartment(
            names=(name,), volume_m3=volume, gross_volume_m3=gross, permeability=perm,
            spgr=spgr, weight_t=_cell(r.get("weight_t")),
            centroid_m=frame.to_common(*centroid), fsm_tm=fsm,
        ))
    return compartments, rejected


# --------------------------------------------------------------------------- matching


def _quantity(c: Compartment, quantity: str) -> Optional[float]:
    return getattr(c, _QUANTITIES[quantity])


def _pct(a: Optional[float], b: Optional[float]) -> Optional[float]:
    if a is None or b is None or a == 0:
        return None
    return 100.0 * (b - a) / a


def _sum_or_none(values: Sequence[Optional[float]]) -> Optional[float]:
    return None if any(v is None for v in values) else float(sum(values))


def _group(members: Sequence[Compartment]) -> Compartment:
    if len(members) == 1:
        return members[0]
    gross = sum(m.gross_volume_m3 for m in members)
    volume = sum(m.volume_m3 for m in members)
    centroid = tuple(sum(m.gross_volume_m3 * m.centroid_m[i] for m in members) / gross
                     for i in range(3))
    perms = [m.permeability for m in members]
    perm = None if any(p is None for p in perms) else (
        sum(m.gross_volume_m3 * m.permeability for m in members) / gross)
    weight = _sum_or_none([m.weight_t for m in members])
    spgr = None
    if perm is not None and all(m.spgr is not None for m in members):
        net = sum(m.gross_volume_m3 * m.permeability for m in members)
        spgr = sum(m.gross_volume_m3 * m.permeability * m.spgr for m in members) / net
    return Compartment(names=tuple(n for m in members for n in m.names), volume_m3=volume,
                       gross_volume_m3=gross, permeability=perm, spgr=spgr, weight_t=weight,
                       centroid_m=centroid, fsm_tm=_sum_or_none([m.fsm_tm for m in members]),
                       members=tuple(s for m in members for s in m.singles))


_EPS = 1e-9   # roundoff allowance on a fraction or a length in metres


def _at_least(value: float, limit: float) -> bool:
    """``value >= limit`` with a roundoff allowance (40.05 - 40 is 0.04999999999999716).
    NaN as value or limit gives False."""
    return value >= limit - _EPS * max(1.0, abs(limit))


def _at_most(value: float, limit: float) -> bool:
    """``value <= limit`` with the same allowance. NaN as value or limit gives False, so a
    NaN error never reads as "within" (``not _more_than`` would read it as within)."""
    return value <= limit + _EPS * max(1.0, abs(limit))


def _more_than(value: float, limit: float) -> bool:
    """``value > limit`` beyond roundoff, so a value equal to the limit is not 'more'.
    NaN gives False: use it only where False is the safe answer (no flag, keep a member)."""
    return value > limit + _EPS * max(1.0, abs(limit))


def _distance(a: Compartment, b: Compartment, tol: tuple) -> float:
    return math.sqrt(sum(((a.centroid_m[i] - b.centroid_m[i]) / tol[i]) ** 2 for i in range(3)))


def _within(a: Compartment, b: Compartment, tol: tuple) -> bool:
    return all(abs(a.centroid_m[i] - b.centroid_m[i]) <= tol[i] + 1e-9 for i in range(3))


def _volume_close(a: Compartment, b: Compartment, fraction: float) -> bool:
    """Gross volumes within ``fraction`` of side A's (the A-relative test of every pass)."""
    return _at_most(_volume_error(a, b), fraction)


def _volume_error(a: Compartment, b: Compartment) -> float:
    """``|B - A| / A`` on gross volume; ``a`` is always the table-A side."""
    return abs(b.gross_volume_m3 - a.gross_volume_m3) / a.gross_volume_m3


def _group_too_large(one_volume: float, group_volume: float, one_is_a: bool,
                     fraction: float) -> bool:
    """True when a group of ``group_volume`` fails the final ``|B - A| / A`` test (with its
    roundoff allowance) by being too large. The error grows with the group volume once the
    group is larger than the single, so a lower bound on a group's volume that fails here
    means every group containing it fails."""
    if group_volume <= one_volume:
        return False
    a, b = (one_volume, group_volume) if one_is_a else (group_volume, one_volume)
    return _more_than(abs(b - a) / a, fraction)


def _pairs(left: list, right: list, tol: tuple, volume_fraction: Optional[float]) -> list:
    candidates = []
    for a in left:
        for b in right:
            if not _within(a, b, tol):
                continue
            if volume_fraction is not None and not _volume_close(a, b, volume_fraction):
                continue
            candidates.append((_distance(a, b, tol), a.name, b.name, a, b))
    candidates.sort(key=lambda t: t[:3])
    used_a, used_b, pairs = set(), set(), []
    for _, na, nb, a, b in candidates:
        if na in used_a or nb in used_b:
            continue
        used_a.add(na)
        used_b.add(nb)
        pairs.append((a, b))
    return pairs


def _best_group(one: Compartment, pool: list, tol: MatchTolerances,
                one_is_a: bool = True) -> Optional[tuple]:
    """Best group from ``pool`` for the single ``one``. The volume test and the ranking use
    ``|B - A| / A`` whichever side the single is on, as in pass 1."""
    f = tol.volume_tolerance
    # A group has at least two members, so a member's group holds at least the member plus
    # its smallest distinct partner. Drop a member whose lightest pair already fails the
    # final volume test, before the pool is cut to ``group_candidates``.
    vols = sorted((c.gross_volume_m3, i) for i, c in enumerate(pool))

    def lightest_pair(i: int, c: Compartment) -> float:
        partner = vols[1][0] if vols[0][1] == i else vols[0][0]
        return c.gross_volume_m3 + partner

    near = sorted((c for i, c in enumerate(pool) if len(pool) >= 2
                   and not _group_too_large(one.gross_volume_m3, lightest_pair(i, c),
                                            one_is_a, f)),
                  key=lambda c: (_distance(one, c, tol.tolerance_m), c.name))
    near = near[:tol.group_candidates]
    best = None
    for size in range(2, min(tol.max_group, len(near)) + 1):
        for combo in itertools.combinations(near, size):
            group = _group(sorted(combo, key=lambda c: c.name))
            a, b = (one, group) if one_is_a else (group, one)
            if not (_within(a, b, tol.tolerance_m) and _volume_close(a, b, f)):
                continue
            key = (_volume_error(a, b), _distance(one, group, tol.tolerance_m), size,
                   group.name)
            if best is None or key < best[0]:
                best = (key, combo, group)
    return None if best is None else (best[1], best[2])


def _flags(a: Compartment, b: Compartment, tol: MatchTolerances) -> tuple:
    flags = []
    small, large, small_side = (a, b, "A") if a.gross_volume_m3 <= b.gross_volume_m3 else (b, a, "B")
    large_side = "B" if small_side == "A" else "A"
    deficit = (large.gross_volume_m3 - small.gross_volume_m3) / large.gross_volume_m3
    excess = (large.gross_volume_m3 - small.gross_volume_m3) / small.gross_volume_m3
    outboard = abs(small.centroid_m[1]) - abs(large.centroid_m[1])
    # largest single-axis change (Chebyshev), not the vector distance
    shift = max(abs(a.centroid_m[i] - b.centroid_m[i]) for i in range(3))
    if _at_least(deficit, tol.partial_volume_fraction) and \
            _at_least(outboard, tol.outboard_shift_m):
        flags.append(f"partial definition in {small_side}: gross volume {100 * deficit:.1f} % "
                     f"below, TCG {outboard:.3f} m further outboard")
    elif _at_least(excess, tol.void_volume_fraction) and _at_least(shift, tol.centroid_shift_m):
        flags.append(f"un-deducted void in {large_side}: gross volume {100 * excess:.1f} % "
                     f"higher, centroid moved {shift:.3f} m")
    conv = tol.convention_fraction
    for quantity, equal in (("volume", "volume_equal_basis"), ("weight", "weight_equal_basis"),
                            ("fsm", "fsm_equal_basis")):
        raw, norm = _pct(_quantity(a, quantity), _quantity(b, quantity)), \
            _pct(_quantity(a, equal), _quantity(b, equal))
        # compare fractions, as the member weight check below does (same roundoff unit)
        if raw is not None and norm is not None and _more_than(abs(raw) / 100, conv) \
                and _at_most(abs(norm) / 100, conv):
            flags.append(f"permeability or SpGr convention: {quantity} {_fmt(raw)} % as "
                         f"reported, {_fmt(norm)} % at equal basis")
    # each member on its own: in a group, errors of opposite sign cancel in the sum
    for side, row in (("A", a), ("B", b)):
        for c in row.singles:
            if c.weight_t is None or c.spgr is None or c.permeability is None:
                continue
            net = c.gross_volume_m3 * c.permeability
            if _more_than(abs(c.weight_t / (net * c.spgr) - 1), conv):
                flags.append(f"weight differs from volume x SpGr in {side} `{c.name}`")
    return tuple(flags)


def compare_tank_tables(table_a: Any, table_b: Any, *, frame_a: Optional[TableFrame] = None,
                        frame_b: Optional[TableFrame] = None,
                        tolerances: Optional[MatchTolerances] = None,
                        reference_lengths_m: Optional[Sequence[float]] = None,
                        column_map_a: Optional[Mapping[str, str]] = None,
                        column_map_b: Optional[Mapping[str, str]] = None,
                        labels: Sequence[str] = ("A", "B")) -> TankTableComparison:
    """Match the compartments of two tank tables by centroid and report the differences.

    ``reference_lengths_m`` (length, breadth, depth) expresses centroid differences as % of
    those lengths; without it they are % of side A's common-frame coordinate.
    """
    tol = tolerances or MatchTolerances()
    labels = tuple(str(x) for x in labels)
    if len(labels) != 2 or labels[0] == labels[1]:
        raise ValueError(f"labels must be two different names, got {labels!r}")
    ref = None
    if reference_lengths_m is not None:
        ref = tuple(_finite(v, f"reference_lengths_m[{i}]")
                    for i, v in enumerate(reference_lengths_m))
        if len(ref) != 3 or any(v <= 0 for v in ref):
            raise ValueError("reference_lengths_m needs three positive lengths (L, B, D)")
    a_rows, rej_a = load_tank_table(table_a, frame_a, label=labels[0], column_map=column_map_a)
    b_rows, rej_b = load_tank_table(table_b, frame_b, label=labels[1], column_map=column_map_b)

    left, right, matches = list(a_rows), list(b_rows), []

    # pass 1: one to one, centroid and volume
    for a, b in _pairs(left, right, tol.tolerance_m, tol.volume_tolerance):
        left.remove(a)
        right.remove(b)
        matches.append(TankMatch(a, b, "one-to-one", _flags(a, b, tol)))

    # pass 2: one tank against a group on the other side, largest tanks first
    progress = True
    while progress:
        progress = False
        for side in ("a", "b"):
            singles, pool = (left, right) if side == "a" else (right, left)
            for one in sorted(singles, key=lambda c: (-c.gross_volume_m3, c.name)):
                found = _best_group(one, pool, tol, one_is_a=side == "a")
                if found is None:
                    continue
                members, group = found
                singles.remove(one)
                for m in members:
                    pool.remove(m)
                a, b = (one, group) if side == "a" else (group, one)
                matches.append(TankMatch(a, b, "group", _flags(a, b, tol)))
                progress = True

    # pass 3: centroid only, wider tolerance
    loose = tuple(t * tol.loose_factor for t in tol.tolerance_m)
    for a, b in _pairs(left, right, loose, None):
        left.remove(a)
        right.remove(b)
        matches.append(TankMatch(a, b, "centroid only", _flags(a, b, tol)))

    order = {c.names[0]: i for i, c in enumerate(a_rows)}
    matches.sort(key=lambda m: min(order[n] for n in m.a.names))
    return TankTableComparison(matches=tuple(matches), unmatched_a=tuple(left),
                               unmatched_b=tuple(right), rejected=tuple(rej_a + rej_b),
                               tolerances=tol, reference_lengths_m=ref, labels=labels)


# --------------------------------------------------------------------------- output helpers


def _fmt(value: Optional[float], digits: int = 2) -> str:
    if value is None:
        return "n/e"
    text = f"{value:+.{digits}f}"
    return "+" + text[1:] if text.startswith("-") and float(text) == 0 else text


def _csv_value(value: Any) -> Any:
    if value is None:
        return ""
    if isinstance(value, float):
        return f"{value + 0.0:.6g}"
    return value


# --------------------------------------------------------------------------- command line


def _parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        prog="python -m digitalmodel.naval_architecture.tank_table_compare",
        description="Compare two tank tables by compartment centroid; write CSV and Markdown.")
    p.add_argument("table_a", help="CSV of table A")
    p.add_argument("table_b", help="CSV of table B")
    for side in ("a", "b"):
        p.add_argument(f"--{side}-origin", nargs=3, type=float, default=(0.0, 0.0, 0.0),
                       metavar=("X", "Y", "Z"),
                       help=f"position of table {side.upper()}'s origin in the common frame, m")
        p.add_argument(f"--{side}-signs", nargs=3, type=int, default=(1, 1, 1),
                       metavar=("SX", "SY", "SZ"), help="+1 or -1 per axis")
        p.add_argument(f"--{side}-basis", choices=("net", "gross"), default="net",
                       help="volume_m3 net of permeability (default) or gross")
    p.add_argument("--tolerance", nargs=3, type=float, default=(1.0, 0.5, 0.5),
                   metavar=("DX", "DY", "DZ"), help="centroid match tolerance, m")
    p.add_argument("--volume-tolerance", type=float, default=0.10,
                   help="gross volume match tolerance as a fraction (default 0.10)")
    p.add_argument("--max-group", type=int, default=4)
    p.add_argument("--reference-lengths", nargs=3, type=float, default=None,
                   metavar=("L", "B", "D"), help="express centroid differences as % of these")
    p.add_argument("--labels", nargs=2, default=("A", "B"))
    p.add_argument("--csv", type=Path, help="write the matched rows to this CSV file")
    p.add_argument("--markdown", type=Path, help="write the Markdown report to this file")
    return p


_WINDOWS = os.name == "nt"


def _windows_key(p: Path) -> str:
    """The name Windows opens for ``p``: case folded, and each component's trailing dots
    and spaces dropped (Microsoft KB 2829981), so ``same.out.`` and ``SAME.OUT`` are
    ``same.out``."""
    parts = re.split(r"[\\/]", str(Path(p).resolve()))
    return "\\".join(x if x in (".", "..") else x.rstrip(". ") for x in parts).lower()


def _windows_ambiguous(p: Path) -> bool:
    """True when a path component ends in a dot or a space, which Windows strips."""
    return any(x not in (".", "..") and x != x.rstrip(". ")
               for x in re.split(r"[\\/]", str(p)))


def _windows_unsupported(p: Path) -> Optional[str]:
    r"""Why Windows could open ``p`` as an alias of a plain name, or None. Two forms are
    refused: a ``\\?\`` or ``\\.\`` namespace prefix (Win32 file namespaces), and a
    colon after the drive, which names a file stream (``same.out::$DATA`` is the unnamed
    data stream of ``same.out``, so the file itself)."""
    text = str(p)
    if text.replace("/", "\\").startswith(("\\\\?\\", "\\\\.\\", "\\??\\")):
        return "uses a \\\\?\\ or \\\\.\\ namespace prefix"
    rest = text[2:] if re.match(r"^[A-Za-z]:", text) else text
    if ":" in rest:
        return "names a file stream (a colon after the drive)"
    return None


def _same_path(p: Path, q: Path, windows: bool = False) -> bool:
    """True when two paths name one file (same resolved path, or a link to it). With
    ``windows``, paths that differ only in case or trailing dots and spaces are one file."""
    if Path(p).resolve() == Path(q).resolve():
        return True
    if windows and _windows_key(p) == _windows_key(q):
        return True
    try:
        return os.path.samefile(p, q)
    except OSError:              # one of them does not exist yet
        return False


def _output_clash(args, windows: Optional[bool] = None) -> Optional[str]:
    """A message when an output path would overwrite an input or the other output.
    ``windows`` (default: running on Windows) adds the Windows name rules."""
    windows = _WINDOWS if windows is None else windows
    outputs = [(f"--{k}", getattr(args, k)) for k in ("csv", "markdown") if getattr(args, k)]
    inputs = [("table A", Path(args.table_a)), ("table B", Path(args.table_b))]
    if windows:
        for flag, out in outputs:
            why = _windows_unsupported(out)
            if why:
                return (f"{flag} {out!s} {why}, which Windows can open as another name "
                        "for a plain file; give a plain path")
            if _windows_ambiguous(out):
                return (f"{flag} {out!s} ends a name in a dot or a space, which Windows "
                        "drops; give the name without it")
    for flag, out in outputs:
        for label, src in inputs:
            if _same_path(out, src, windows):
                return f"{flag} {out} is {label}; refusing to overwrite an input table"
    if len(outputs) == 2 and _same_path(outputs[0][1], outputs[1][1], windows):
        return f"--csv and --markdown both name {outputs[0][1]}; give two different files"
    return None


def main(argv: Optional[Sequence[str]] = None) -> int:
    args = _parser().parse_args(argv)
    clash = _output_clash(args)
    if clash:
        print(f"error: {clash}")
        return 2
    try:
        result = compare_tank_tables(
            args.table_a, args.table_b,
            frame_a=TableFrame(tuple(args.a_origin), tuple(args.a_signs), args.a_basis),
            frame_b=TableFrame(tuple(args.b_origin), tuple(args.b_signs), args.b_basis),
            tolerances=MatchTolerances(tolerance_m=tuple(args.tolerance),
                                       volume_tolerance=args.volume_tolerance,
                                       max_group=args.max_group),
            reference_lengths_m=args.reference_lengths, labels=tuple(args.labels))
    except (ValueError, OSError) as exc:
        print(f"error: {exc}")
        return 2
    if args.csv:
        result.write_csv(args.csv)
    if args.markdown:
        if args.csv and _same_path(args.csv, args.markdown):
            # Backstop for any alias the name checks miss (e.g. an 8.3 short name): the
            # CSV now exists, so samefile sees it; stop rather than overwrite it.
            print(f"error: --markdown {args.markdown} is the --csv file {args.csv}; "
                  "the Markdown report was not written")
            return 2
        result.write_markdown(args.markdown)
    print(result.to_markdown())
    return 0


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main())
