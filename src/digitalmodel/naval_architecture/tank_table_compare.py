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
     within ``volume_tolerance``;
   * pass 2, groups: one tank on one side against two to ``max_group`` tanks on the other.
     The group's centroid is the volume-weighted mean of its members and its volume, weight
     and free-surface moment are their sums; the same centroid and volume tests apply;
   * pass 3, one to one on centroid only, every tolerance times ``loose_factor``: these are
     the pairs whose volume disagrees (a partial definition or an un-deducted void).

   Each pass is greedy on the normalised centroid distance, with names breaking ties, so the
   result does not depend on row order.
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
     higher and the centroid has moved by at least ``centroid_shift_m``;
   * ``permeability or SpGr convention``: the reported volume, weight or FSM differs by more than
     ``convention_fraction`` while the value at equal permeability and SpGr agrees within it;
   * ``weight differs from volume x SpGr``: inside one table, ``weight_t`` disagrees with
     ``volume_m3 * spgr`` (net basis) by more than ``convention_fraction``.

   A flag is a screening indication for the reviewer, not a finding on the model.

Free-surface moment
-------------------
The free-surface moment of a rectangular tank of length ``l`` (along the ship) and breadth
``b`` (across the ship) is ``rho * l * b**3 / 12`` (transverse second moment of the free
surface times the liquid density). A longitudinal centre-line bulkhead halves ``b`` in each
tank and so quarters the total; a group of two half tanks therefore reads -75 % FSM against
the undivided tank. That is a real difference in free-surface effect, reported as such.

Missing values in ``permeability``, ``spgr``, ``weight_t`` or ``fsm_tm`` leave the affected
differences as ``None`` (not established); they are never taken as zero.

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
    ``signs`` is +1 or -1 per axis: ``common = origin + sign * table_value``.
    """

    origin_m: tuple = (0.0, 0.0, 0.0)
    signs: tuple = (1, 1, 1)
    volume_basis: str = "net"

    def __post_init__(self) -> None:
        origin = tuple(_finite(v, f"origin_m[{i}]") for i, v in enumerate(self.origin_m))
        if len(origin) != 3:
            raise ValueError(f"origin_m needs 3 values (x, y, z), got {len(origin)}")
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

    @property
    def name(self) -> str:
        return " + ".join(self.names)

    @property
    def weight_equal_basis(self) -> Optional[float]:
        """Weight at permeability 1 and SpGr 1: ``W / (mu * SpGr)`` on the net basis."""
        if self.weight_t is None or self.permeability is None or self.spgr is None:
            return None
        return self.weight_t / (self.permeability * self.spgr)

    @property
    def fsm_equal_basis(self) -> Optional[float]:
        """FSM at permeability 1 and SpGr 1 (free-surface second moment, m^4)."""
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


def _records(table: Any) -> list:
    if isinstance(table, (str, Path)):
        with Path(table).open(newline="", encoding="utf-8-sig") as fh:
            return [dict(r) for r in csv.DictReader(fh)]
    if hasattr(table, "to_dict") and hasattr(table, "columns"):       # pandas DataFrame
        return table.to_dict(orient="records")
    if isinstance(table, Mapping):
        keys = list(table)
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
    A non-finite or non-positive volume or a non-finite centroid rejects that row, with the
    reason, instead of failing the table.
    """
    frame = frame or TableFrame()
    rename = dict(column_map or {})
    records = [{rename.get(str(k).strip(), str(k).strip()): v for k, v in r.items()}
               for r in _records(table)]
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
        compartments.append(Compartment(
            names=(name,), volume_m3=volume, gross_volume_m3=gross, permeability=perm,
            spgr=spgr, weight_t=_cell(r.get("weight_t")),
            centroid_m=frame.to_common(*centroid), fsm_tm=_cell(r.get("fsm_tm")),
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
    centroid = tuple(sum(m.volume_m3 * m.centroid_m[i] for m in members) / volume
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
                       centroid_m=centroid, fsm_tm=_sum_or_none([m.fsm_tm for m in members]))


def _distance(a: Compartment, b: Compartment, tol: tuple) -> float:
    return math.sqrt(sum(((a.centroid_m[i] - b.centroid_m[i]) / tol[i]) ** 2 for i in range(3)))


def _within(a: Compartment, b: Compartment, tol: tuple) -> bool:
    return all(abs(a.centroid_m[i] - b.centroid_m[i]) <= tol[i] + 1e-9 for i in range(3))


def _volume_close(a: Compartment, b: Compartment, fraction: float) -> bool:
    return abs(b.gross_volume_m3 - a.gross_volume_m3) <= fraction * a.gross_volume_m3 + 1e-12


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


def _best_group(one: Compartment, pool: list, tol: MatchTolerances) -> Optional[tuple]:
    limit = one.gross_volume_m3 * (1 + tol.volume_tolerance)
    near = sorted((c for c in pool if c.gross_volume_m3 < limit),
                  key=lambda c: (_distance(one, c, tol.tolerance_m), c.name))
    near = near[:tol.group_candidates]
    best = None
    for size in range(2, min(tol.max_group, len(near)) + 1):
        for combo in itertools.combinations(near, size):
            group = _group(sorted(combo, key=lambda c: c.name))
            if not (_within(one, group, tol.tolerance_m)
                    and _volume_close(one, group, tol.volume_tolerance)):
                continue
            key = (abs(group.gross_volume_m3 / one.gross_volume_m3 - 1),
                   _distance(one, group, tol.tolerance_m), size, group.name)
            if best is None or key < best[0]:
                best = (key, combo, group)
    return None if best is None else (best[1], best[2])


def _flags(a: Compartment, b: Compartment, tol: MatchTolerances) -> tuple:
    flags = []
    small, large, small_side = (a, b, "A") if a.gross_volume_m3 <= b.gross_volume_m3 else (b, a, "B")
    large_side = "B" if small_side == "A" else "A"
    deficit = 1 - small.gross_volume_m3 / large.gross_volume_m3
    outboard = abs(small.centroid_m[1]) - abs(large.centroid_m[1])
    shift = max(abs(a.centroid_m[i] - b.centroid_m[i]) for i in range(3))
    if deficit >= tol.partial_volume_fraction and outboard >= tol.outboard_shift_m:
        flags.append(f"partial definition in {small_side}: gross volume {100 * deficit:.1f} % "
                     f"below, TCG {outboard:.3f} m further outboard")
    elif large.gross_volume_m3 / small.gross_volume_m3 - 1 >= tol.void_volume_fraction and \
            shift >= tol.centroid_shift_m:
        excess = 100 * (large.gross_volume_m3 / small.gross_volume_m3 - 1)
        flags.append(f"un-deducted void in {large_side}: gross volume {excess:.1f} % higher, "
                     f"centroid moved {shift:.3f} m")
    conv = tol.convention_fraction
    for quantity, equal in (("volume", "volume_equal_basis"), ("weight", "weight_equal_basis"),
                            ("fsm", "fsm_equal_basis")):
        raw, norm = _pct(_quantity(a, quantity), _quantity(b, quantity)), \
            _pct(_quantity(a, equal), _quantity(b, equal))
        if raw is not None and norm is not None and abs(raw) > 100 * conv >= abs(norm):
            flags.append(f"permeability or SpGr convention: {quantity} {_fmt(raw)} % as "
                         f"reported, {_fmt(norm)} % at equal basis")
    for side, c in (("A", a), ("B", b)):
        if (len(c.names) == 1 and c.weight_t is not None and c.spgr is not None
                and c.permeability is not None):
            net = c.gross_volume_m3 * c.permeability
            if abs(c.weight_t / (net * c.spgr) - 1) > conv:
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
                found = _best_group(one, pool, tol)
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


def main(argv: Optional[Sequence[str]] = None) -> int:
    args = _parser().parse_args(argv)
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
        result.write_markdown(args.markdown)
    print(result.to_markdown())
    return 0


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main())
