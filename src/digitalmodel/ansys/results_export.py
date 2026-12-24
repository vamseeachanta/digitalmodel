"""Results export block (APDL to CSV), CSV parser and equilibrium gate (#6787).

One APDL block, appended to a deck by :func:`append_results_export`, writes the
run's metadata, support reactions and applied nodal forces to CSV in /POST1;
:func:`parse_results` reads those files into one schema without the binary
result file. Units are mm, N and MPa. Every value cell is checked: an empty,
non-numeric, non-finite or sentinel cell fails the run and never counts as zero.

Equilibrium gate (:func:`check_equilibrium`): in each component the residual
``|sum(reactions) + sum(applied)|`` shall not exceed
``max(rel_tol * |sum(applied)|, abs_floor_n)``; defaults 0.1 % (issue #6787)
and 1 N (assumed floor for near-zero components). A miss raises
:class:`EquilibriumError` as a model error.

Assumed, not yet run on a licensed host: the ``*GET`` items ``NODE,n,RF,FX``
(reaction) and ``NODE,n,F,FX`` (applied nodal force) in /POST1. Applied forces
cover ``F`` commands only; pressure and inertia totals are not in that table.
Writers for linearised, element and buckling tables are not in this block yet;
the parser schema already holds them.
"""

from __future__ import annotations

import csv
import hashlib
import math
import numbers
import re
from dataclasses import dataclass
from pathlib import Path

import numpy as np

SCHEMA = "1"
UNITS = "mm-N-MPa"
_UNITS = {"N", "MPa", "mm", "-"}
_FORCE = ("node", "fx[N]", "fy[N]", "fz[N]")
TABLES = {
    "reactions": _FORCE,
    "applied_loads": _FORCE,
    "linearised_stress": ("path", "membrane[MPa]", "membrane_bending[MPa]"),
    "element_stress": ("element", "seqv[MPa]"),
    "buckling": ("mode", "factor[-]"),
}
SENTINEL = 9.876543210123456e90  # preset before each *GET; a value left at it was not retrieved
_ROW_FMT = "(F10.0,',',E24.16,',',E24.16,',',E24.16)"


class ResultsExportError(ValueError):
    """Missing, malformed or non-finite results data, or an invalid argument."""


class EquilibriumError(ResultsExportError):
    """Reactions do not balance applied loads: a model error that stops the run."""


def _real(value, label: str) -> float:
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, numbers.Real):
        raise ResultsExportError(f"{label} must be a real number, got {value!r}")
    if not math.isfinite(float(value)):
        raise ResultsExportError(f"{label} must be finite, got {value!r}")
    return float(value)


def results_export_block(load_case: str, mesh_level: int, deck_hash: str) -> str:
    """Return the APDL export block; the text depends only on these three values."""
    if not isinstance(load_case, str) or not re.fullmatch(r"[A-Za-z0-9_.-]{1,64}", load_case):
        raise ResultsExportError(f"load_case must be 1-64 of [A-Za-z0-9_.-], got {load_case!r}")
    if isinstance(mesh_level, (bool, np.bool_)) or not isinstance(mesh_level, numbers.Integral) \
            or mesh_level < 0:
        raise ResultsExportError(f"mesh_level must be a non-negative integer, got {mesh_level!r}")
    if not isinstance(deck_hash, str) or not re.fullmatch(r"[0-9a-f]{64}", deck_hash):
        raise ResultsExportError("deck_hash must be a 64-character lowercase SHA-256 hex digest")
    lines = [f"! ===== Results export (#6787), schema {SCHEMA}, units {UNITS} =====",
             "FINISH", "/POST1", "SET,LAST", "ALLSEL,ALL", "*CFOPEN,results_meta,csv"]
    for key, value in (("key", "value"), ("schema", SCHEMA), ("units", UNITS),
                       ("load_case", load_case), ("mesh_level", int(mesh_level)),
                       ("deck_hash", deck_hash)):
        lines += ["*VWRITE", f"('{key},{value}')"]
    lines += ["*CFCLOS", "*GET,DMXNMAX,NODE,0,NUM,MAX"]
    for table, item in (("reactions", "RF"), ("applied_loads", "F")):
        lines += [f"*CFOPEN,{table},csv", "*VWRITE", f"('{','.join(_FORCE)}')",
                  "*DO,DMXI,1,DMXNMAX", "*IF,NSEL(DMXI),EQ,1,THEN"]
        for c in ("FX", "FY", "FZ"):
            lines += [f"DMX{c}={SENTINEL:.15E}", f"*GET,DMX{c},NODE,DMXI,{item},{c}"]
        lines += ["*VWRITE,DMXI,DMXFX,DMXFY,DMXFZ", _ROW_FMT, "*ENDIF", "*ENDDO", "*CFCLOS"]
    return "\n".join(lines + ["FINISH", ""])


def append_results_export(deck: str, load_case: str, mesh_level: int) -> str:
    """Append the export block to ``deck``; the deck hash is SHA-256 of ``deck`` as given."""
    if not isinstance(deck, str) or not deck.strip():
        raise ResultsExportError("deck must be non-empty APDL text")
    digest = hashlib.sha256(deck.encode("utf-8")).hexdigest()
    return deck.rstrip("\n") + "\n" + results_export_block(load_case, mesh_level, digest)


def write_export(folder, meta: dict, tables: dict) -> None:
    """Write metadata and tables in the export format (synthetic fixtures, fake solver output)."""
    folder = Path(folder)
    rows = [("schema", SCHEMA), ("units", UNITS)] + [(k, meta[k]) for k in
                                                     ("load_case", "mesh_level", "deck_hash")]
    _write(folder / "results_meta.csv", ("key", "value"), rows)
    for name, data in tables.items():
        _write(folder / f"{name}.csv", TABLES[name], data)


def _write(path: Path, header, rows) -> None:
    with open(path, "w", encoding="utf-8", newline="") as f:
        csv.writer(f, lineterminator="\n").writerows([header, *rows])


@dataclass(frozen=True)
class ResultsExport:
    load_case: str
    mesh_level: int
    deck_hash: str
    units: str
    tables: dict  # table name -> tuple of rows of floats, columns as in TABLES


def _read(path: Path) -> list[list[str]]:
    if not path.is_file():
        raise ResultsExportError(f"missing table '{path.stem}' ({path.name})")
    with open(path, encoding="utf-8", newline="") as f:
        return [row for row in csv.reader(f) if row]


def _table(folder: Path, name: str) -> tuple:
    rows = _read(folder / f"{name}.csv")
    header = [c.strip() for c in rows[0]] if rows else []
    for col in header:
        unit = re.fullmatch(r"[^\[]*\[(.*)\]", col)
        if unit and unit.group(1) not in _UNITS:
            raise ResultsExportError(f"{name}: unknown unit '{unit.group(1)}' in column '{col}'")
    if tuple(header) != TABLES[name]:
        raise ResultsExportError(f"{name}: header {header} is not {list(TABLES[name])}")
    if len(rows) < 2:
        raise ResultsExportError(f"{name}: no rows")
    out = []
    for i, row in enumerate(rows[1:], start=2):
        if len(row) != len(header):
            raise ResultsExportError(f"{name} line {i}: {len(row)} cells, expected {len(header)}")
        try:
            values = tuple(float(c) for c in row)
        except ValueError:
            raise ResultsExportError(f"{name} line {i}: non-numeric cell in {row}") from None
        if not all(math.isfinite(v) and abs(v) < 0.5 * SENTINEL for v in values):
            raise ResultsExportError(f"{name} line {i}: non-finite or unretrieved value in {row}")
        if values[0] != int(values[0]) or values[0] < 1:
            raise ResultsExportError(f"{name} line {i}: id {row[0]!r} is not a positive integer")
        out.append(values)
    return tuple(out)


def parse_results(folder, tables=("reactions", "applied_loads")) -> ResultsExport:
    """Read the metadata and the named tables; any missing or bad value raises."""
    folder = Path(folder)
    unknown = set(tables) - set(TABLES)
    if unknown or not tables:
        raise ResultsExportError(f"tables must be a non-empty subset of {list(TABLES)}")
    rows = _read(folder / "results_meta.csv")
    if any(len(row) != 2 for row in rows):
        raise ResultsExportError("results_meta: every row must be key,value")
    meta = dict(rows[1:])
    if meta.get("schema") != SCHEMA or meta.get("units") != UNITS:
        raise ResultsExportError(f"metadata schema/units {meta} are not {SCHEMA}/{UNITS}")
    try:
        results_export_block(meta.get("load_case"), int(meta.get("mesh_level")), meta.get("deck_hash"))
    except (TypeError, ValueError) as err:
        raise ResultsExportError(f"bad metadata {meta}: {err}") from None
    return ResultsExport(meta["load_case"], int(meta["mesh_level"]), meta["deck_hash"], UNITS,
                         {name: _table(folder, name) for name in tables})


def check_equilibrium(reaction_sum, applied_sum, *, rel_tol=1e-3, abs_floor_n=1.0) -> dict:
    """Per-component gate on force sums (N); returns the comparison or raises EquilibriumError."""
    rel, floor = _real(rel_tol, "rel_tol"), _real(abs_floor_n, "abs_floor_n")
    if rel <= 0 or floor < 0:
        raise ResultsExportError("rel_tol must be > 0 and abs_floor_n >= 0")
    if len(reaction_sum) != 3 or len(applied_sum) != 3:
        raise ResultsExportError("force sums must have three components (fx, fy, fz)")
    out, misses = {}, []
    for c, r, a in zip(("fx", "fy", "fz"), reaction_sum, applied_sum):
        r, a = _real(r, f"reaction {c}"), _real(a, f"applied {c}")
        residual, tol = abs(r + a), max(rel * abs(a), floor)
        out[c] = {"reaction_n": r, "applied_n": a, "residual_n": residual, "tolerance_n": tol}
        if residual > tol:
            misses.append(f"{c}: |{r:.6g} + {a:.6g}| = {residual:.6g} N > {tol:.6g} N")
    if misses:
        raise EquilibriumError("model error, reactions do not balance applied loads: "
                               + "; ".join(misses))
    return out


def equilibrium_gate(export: ResultsExport, **tolerances) -> dict:
    """Sum the reactions and applied_loads tables of ``export`` and gate them."""
    sums = [tuple(math.fsum(row[k] for row in export.tables[t]) for k in (1, 2, 3))
            for t in ("reactions", "applied_loads")]
    return check_equilibrium(*sums, **tolerances)
