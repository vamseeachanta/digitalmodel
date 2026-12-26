"""Results export block (APDL to CSV), CSV parser and equilibrium gate (#6787).

One APDL block, appended to a deck by :func:`append_results_export`, writes the
run's metadata, support reactions, applied nodal forces and nodal rotation angles
to CSV in /POST1;
:func:`parse_results` reads those files into one schema without the binary
result file. Units are mm, N and MPa. Every value cell is checked: an empty,
non-numeric, non-finite or sentinel cell fails the run and never counts as zero.

Equilibrium gate (:func:`check_equilibrium`): in each component the residual
``|sum(reactions) + sum(applied)|`` shall not exceed
``max(rel_tol * |sum(applied)|, abs_floor_n)``; defaults 0.1 % (issue #6787)
and 1 N (assumed floor for near-zero components). A miss raises
:class:`EquilibriumError` as a model error. :func:`equilibrium_gate` first
requires the reactions, applied_loads and node_rotations tables to be present
and non-empty, with rows of four finite cells and unique positive node ids; an
empty table is never summed as zero.

Coordinate systems: ``RF`` and ``F`` are reported in each node's nodal
coordinate system, so they are summed as global components only for unrotated
nodes. A node with a non-zero rotation angle (THXY, THYZ, THZX, e.g. from
NROTAT or a cylindrical support) that carries a non-zero reaction or applied
force raises :class:`ResultsExportError` ("rotated nodes not supported"); the
gate does not rotate components to global axes.

Assumed, not yet run on a licensed host: the ``*GET`` items ``NODE,n,RF,FX``
(reaction), ``NODE,n,F,FX`` (applied nodal force) and ``NODE,n,ANG,XY``
(rotation angle, degrees) in /POST1. Applied forces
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
_UNITS = {"N", "MPa", "mm", "deg", "-"}
_FORCE = ("node", "fx[N]", "fy[N]", "fz[N]")
TABLES = {
    "reactions": _FORCE,
    "applied_loads": _FORCE,
    "node_rotations": ("node", "thxy[deg]", "thyz[deg]", "thzx[deg]"),
    "linearised_stress": ("path", "membrane[MPa]", "membrane_bending[MPa]"),
    "element_stress": ("element", "seqv[MPa]"),
    "buckling": ("mode", "factor[-]"),
}
SENTINEL = 9.876543210123456e90  # preset before each *GET; a value left at it was not retrieved
_ROW_FMT = "(F10.0,',',E24.16,',',E24.16,',',E24.16)"
_BLOCK_TABLES = (("reactions", "RF", ("FX", "FY", "FZ")),
                 ("applied_loads", "F", ("FX", "FY", "FZ")),
                 ("node_rotations", "ANG", ("XY", "YZ", "ZX")))
_GATE_TABLES = ("reactions", "applied_loads", "node_rotations")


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
    for table, item, comps in _BLOCK_TABLES:
        lines += [f"*CFOPEN,{table},csv", "*VWRITE", f"('{','.join(TABLES[table])}')",
                  "*DO,DMXI,1,DMXNMAX", "*IF,NSEL(DMXI),EQ,1,THEN"]
        for p, c in zip(("DMXFX", "DMXFY", "DMXFZ"), comps):
            lines += [f"{p}={SENTINEL:.15E}", f"*GET,{p},NODE,DMXI,{item},{c}"]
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
    out, seen = [], set()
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
        if values[0] in seen:
            raise ResultsExportError(f"{name} line {i}: duplicate id {row[0]!r}")
        seen.add(values[0])
        out.append(values)
    return tuple(out)


def parse_results(folder, tables=_GATE_TABLES) -> ResultsExport:
    """Read the metadata and the named tables; any missing or bad value raises."""
    if not isinstance(folder, (str, Path)):
        raise ResultsExportError(f"folder must be a path, got {folder!r}")
    folder = Path(folder)
    if not isinstance(tables, (tuple, list)) or not tables \
            or not all(isinstance(t, str) for t in tables) or set(tables) - set(TABLES):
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
    try:
        three = len(reaction_sum) == 3 and len(applied_sum) == 3
    except TypeError:
        three = False
    if not three or isinstance(reaction_sum, dict) or isinstance(applied_sum, dict):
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


def _gate_rows(export, name: str) -> dict:
    """Validated rows of one gate table, keyed by node id; missing or empty raises."""
    rows = export.tables.get(name) if isinstance(export.tables, dict) else None
    if not isinstance(rows, (tuple, list)) or not rows:
        raise ResultsExportError(f"equilibrium gate needs a non-empty '{name}' table")
    out = {}
    for i, row in enumerate(rows):
        if not isinstance(row, (tuple, list)) or len(row) != 4:
            raise ResultsExportError(f"{name} row {i}: expected 4 cells, got {row!r}")
        values = tuple(_real(v, f"{name} row {i}") for v in row)
        node = values[0]
        if node != int(node) or node < 1:
            raise ResultsExportError(f"{name} row {i}: node {row[0]!r} is not a positive integer")
        if node in out:
            raise ResultsExportError(f"{name} row {i}: duplicate node {int(node)}")
        out[node] = values[1:]
    return out


def equilibrium_gate(export: ResultsExport, **tolerances) -> dict:
    """Check the reactions, applied_loads and node_rotations tables, then gate the force sums.

    Forces are summed as global components, so a rotated node carrying a
    non-zero reaction or applied force raises ResultsExportError.
    """
    if not isinstance(export, ResultsExport):
        raise ResultsExportError(f"export must be a ResultsExport, got {type(export).__name__}")
    reactions, applied, rotations = (_gate_rows(export, t) for t in _GATE_TABLES)
    for name, rows in (("reactions", reactions), ("applied_loads", applied)):
        for node, force in rows.items():
            if not any(force):
                continue
            angles = rotations.get(node)
            if angles is None:
                raise ResultsExportError(f"{name}: node {int(node)} has no node_rotations row")
            if any(angles):
                raise ResultsExportError(
                    f"rotated nodes not supported: node {int(node)} carries {name} {force} "
                    f"in nodal axes rotated {angles} deg")
    sums = [tuple(math.fsum(f[k] for f in rows.values()) for k in range(3))
            for rows in (reactions, applied)]
    return check_equilibrium(*sums, **tolerances)
