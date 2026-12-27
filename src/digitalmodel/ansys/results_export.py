"""Results export block (APDL to CSV), CSV parser and equilibrium gate (#6787).

One APDL block, appended to a deck by :func:`append_results_export`, writes the
run's metadata, support reactions, applied nodal forces and nodal rotation angles
to CSV in /POST1.
:func:`parse_results` reads those files into one schema without the binary
result file. Units are mm, N and MPa. Every value cell is checked: an empty,
non-numeric, non-finite or sentinel cell fails the run and never counts as zero.

The force check follows OpenStax University Physics Vol. 1, §12.1.
In each component the residual
``|sum(reactions) + sum(applied)|`` shall not exceed
``max(rel_tol * |sum(applied)|, abs_floor_n)``. The defaults are 0.1 %
(issue #6787) and 1 N (assumed floor for near-zero components). A miss raises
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

The ANSYS PyMAPDL 0.74.1 command reference lists NODE RF under postprocessing
and NODE F and ANG under preprocessing. Retrieval of F and ANG in /POST1 and
zero RF on unconstrained nodes are not established by a licensed run. Applied forces
cover ``F`` commands only; pressure and inertia totals are not in that table.

Element stress (optional, ``tables=STATIC_TABLES + ("element_stress",)``):
``ETABLE,DMXSEQV,S,EQV`` stores one value per selected element (ETABLE
``Option`` defaults to AVG, the averaged element centroid value), and
``*GET,Par,ELEM,N,ETAB,Lab`` reads it (PyMAPDL 0.74.1 ``etable`` docstring
and ``get`` docstring, "*GET Postprocessing Items, Entity = ELEM").
The block does not issue SHELL or LAYER, so for shell elements the deck's own
setting selects the layer. Whether an element type with no stress output
stores 0 in the element table is not established by a licensed run; the deck
should select stress-bearing elements only before the block. The block saves
that element selection as component ``DMXESEL`` (``CM,DMXESEL,ELEM``) before
``ALLSEL,ALL`` and restores it (``CMSEL,S,DMXESEL``) before ``ETABLE``; both
commands are valid in any processor (PyMAPDL 0.74.1 ``cm`` and ``cmsel``
docstrings). The behaviour of ``CM`` with no element selected is not
established by a licensed run.

Buckling factors: :func:`buckling_export_block` is a separate block for an
eigenvalue buckling run. It loops every data set on the result file
(``SET,FIRST`` then ``*GET,Par,ACTIVE,0,SET,NSET``), reads each with ``SET`` by its ``NSET``
field and takes ``*GET,Par,ACTIVE,0,SET,FREQ``, which the PyMAPDL 0.74.1
``get`` docstring ("*GET Postprocessing Items, Entity = ACTIVE") gives as the
load factor for ANTYPE=BUCKLE. The block does not check the analysis type;
on a static or modal result file it would export times or frequencies.
Mode numbers are data-set numbers, so the block must follow a result file
that holds the buckling sets only. Neither block has been run on a licensed
host.

Linearised stress (optional, ``tables=STATIC_TABLES + ("linearised_stress",)``
with ``paths=[(inside_node, outside_node), ...]``): for each path the block
defines a two-point path by nodes (``PATH,DMXLP,2`` then ``PPATH,1,n1`` and
``PPATH,2,n2``; a path of the same name is replaced, and for linearised
stress the path must be defined with nodes), runs ``PRSECT`` and reads
``*GET,Par,SECTION,MEMBRANE,INSIDE,S,<measure>`` and
``*GET,Par,SECTION,SUM,INSIDE|OUTSIDE,S,<measure>`` (PyMAPDL 0.74.1 ``path``,
``ppath`` and ``prsect`` docstrings; ``get`` docstring, "*GET Postprocessing
Items, Entity = SECTION", which states that MEMBRANE is valid only with
INSIDE and that the values reflect the last ``PRSECT``). ``membrane[MPa]`` is
the membrane value; ``membrane_bending[MPa]`` is the larger of the two
membrane-plus-bending end values, i.e. the governing surface. The measure is
``EQV`` (equivalent stress, default) or ``INT`` (stress intensity) and is
written to the metadata as ``linearised_measure``. ``PRSECT`` runs with its
defaults (plane or 3D section, ``RHO`` = 0), with every element selected and
the path interpolated in the active display coordinate system (``DSYS``),
which the block does not change. ``PRSECT`` integrates the stress components
in the active results coordinate system and its notes say the calculation
should be done in a rectangular system, so the block saves the active system
(``*GET,Par,ACTIVE,0,RSYS``), issues ``RSYS,0`` (global Cartesian) for the
paths and restores the saved value afterwards (PyMAPDL 0.74.1 ``prsect``,
``rsys`` and ``get`` docstrings). The value that ``*GET`` returns for
``RSYS,SOLU`` or ``RSYS,-1``, and so their restoration, is not established by
a licensed run. Which measure and which category a design
code requires is the caller's decision; the block does not apply a code.

Invariant checked by the parser: both measures are seminorms of the stress
tensor (von Mises is a scaled norm of the deviator; stress intensity is the
largest minus the smallest principal value). For a linear through-thickness
distribution the end values are ``M + B`` and ``M - B``, so by convexity
``f(M) <= (f(M + B) + f(M - B)) / 2 <= max``. A row with negative stress, or
with membrane above membrane-plus-bending, is a path or export defect and
fails the parse. The linearised writer has not been run on a licensed host.
"""

from __future__ import annotations

import csv
import hashlib
import math
import numbers
import re
from collections.abc import Sequence
from dataclasses import dataclass
from decimal import Decimal, InvalidOperation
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
STATIC_TABLES = _GATE_TABLES
_ROW2_FMT = "(F10.0,',',E24.16)"
_ROW3_FMT = "(F10.0,',',E24.16,',',E24.16)"
_OPTIONAL = ("element_stress", "linearised_stress")
MEASURES = ("EQV", "INT")


class ResultsExportError(ValueError):
    """Missing, malformed or non-finite results data, or an invalid argument."""


class EquilibriumError(ResultsExportError):
    """Reactions do not balance applied loads: a model error that stops the run."""


def _real(value, label: str) -> float:
    if isinstance(value, (bool, np.bool_, np.timedelta64)) or not isinstance(value, numbers.Real):
        raise ResultsExportError(f"{label} must be a real number")
    try:
        result = float(value)
    except (OverflowError, TypeError, ValueError):
        raise ResultsExportError(f"{label} must be representable as a float") from None
    if not math.isfinite(result) or (result == 0 and value != 0):
        raise ResultsExportError(f"{label} must be finite and representable")
    if isinstance(value, numbers.Integral) and int(result) != int(value):
        raise ResultsExportError(f"{label} loses integer precision")
    return result


def _validate_metadata(load_case, mesh_level, deck_hash) -> None:
    if not isinstance(load_case, str) or not re.fullmatch(r"[A-Za-z0-9_.-]{1,64}", load_case):
        raise ResultsExportError("load_case must be 1-64 of [A-Za-z0-9_.-]")
    # *VWRITE allows 80 format characters. ('mesh_level,') uses 15.
    if (isinstance(mesh_level, (bool, np.bool_, np.timedelta64))
            or not isinstance(mesh_level, numbers.Integral) or not 0 <= int(mesh_level) < 10**65):
        raise ResultsExportError("mesh_level must be a non-negative integer of at most 65 digits")
    if not isinstance(deck_hash, str) or not re.fullmatch(r"[0-9a-f]{64}", deck_hash):
        raise ResultsExportError("deck_hash must be a 64-character lowercase SHA-256 hex digest")


def _meta_lines(load_case, mesh_level, deck_hash, extra=()) -> list[str]:
    lines = ["*CFOPEN,results_meta,csv"]
    for key, value in (("key", "value"), ("schema", SCHEMA), ("units", UNITS),
                       ("load_case", load_case), ("mesh_level", int(mesh_level)),
                       ("deck_hash", deck_hash), *extra):
        lines += ["*VWRITE", f"('{key},{value}')"]
    return lines + ["*CFCLOS"]


def _static_tables(tables) -> tuple:
    extras = tuple(tables[3:]) if isinstance(tables, (tuple, list)) else None
    if (extras is None or tuple(tables[:3]) != STATIC_TABLES
            or extras not in ((), *((t,) for t in _OPTIONAL), _OPTIONAL)):
        raise ResultsExportError(
            f"tables must be {list(STATIC_TABLES)}, optionally followed by "
            f"'element_stress' and/or 'linearised_stress' in that order")
    return tuple(tables)


def _paths(paths, measure, wanted: bool) -> tuple:
    if not wanted:
        if paths is not None or measure != "EQV":
            raise ResultsExportError("paths and measure apply only with 'linearised_stress'")
        return ()
    if measure not in MEASURES:
        raise ResultsExportError(f"measure must be one of {list(MEASURES)}")
    if not isinstance(paths, (tuple, list)) or not paths:
        raise ResultsExportError("'linearised_stress' needs a non-empty list of node pairs")
    out = []
    for i, pair in enumerate(paths, start=1):
        if (not isinstance(pair, (tuple, list)) or len(pair) != 2
                or any(isinstance(n, (bool, np.bool_)) or not isinstance(n, numbers.Integral)
                       or not 1 <= int(n) < 10**9 for n in pair)
                or int(pair[0]) == int(pair[1])):
            raise ResultsExportError(
                f"path {i}: expected two different positive node numbers, got {pair!r}")
        out.append((int(pair[0]), int(pair[1])))
    return tuple(out)


def _linearised_lines(paths, measure) -> list[str]:
    # PRSECT integrates components in the active RSYS, which should be rectangular:
    # save it, linearise in the global Cartesian system and restore it afterwards.
    lines = ["*GET,DMXRSYS,ACTIVE,0,RSYS", "RSYS,0", "*CFOPEN,linearised_stress,csv", "*VWRITE",
             f"('{','.join(TABLES['linearised_stress'])}')"]
    for k, (inside, outside) in enumerate(paths, start=1):
        lines += [f"! path {k}: node {inside} (inside) to node {outside} (outside)",
                  "PATH,DMXLP,2", f"PPATH,1,{inside}", f"PPATH,2,{outside}", "PRSECT"]
        for par, cat, end in (("DMXM", "MEMBRANE", "INSIDE"), ("DMXB1", "SUM", "INSIDE"),
                              ("DMXB2", "SUM", "OUTSIDE")):
            lines += [f"{par}={SENTINEL:.15E}", f"*GET,{par},SECTION,{cat},{end},S,{measure}"]
        # The governing surface; an unretrieved end stays at the sentinel and fails the parse.
        lines += ["DMXB=DMXB1", "*IF,DMXB2,GT,DMXB1,THEN", "DMXB=DMXB2", "*ENDIF",
                  f"DMXK={k}", "*VWRITE,DMXK,DMXM,DMXB", _ROW3_FMT]
    return lines + ["*CFCLOS", "RSYS,DMXRSYS"]


def results_export_block(load_case: str, mesh_level: int, deck_hash: str,
                         tables=STATIC_TABLES, paths=None, measure: str = "EQV") -> str:
    """Return the APDL export block for this case, mesh level and deck hash.

    ``tables`` is :data:`STATIC_TABLES` (default), optionally followed by
    ``"element_stress"`` and/or ``"linearised_stress"``. ``paths`` (node pairs,
    inside then outside) and ``measure`` (``EQV`` or ``INT``) apply only with
    ``"linearised_stress"``. The default block text is unchanged by these options.
    """
    _validate_metadata(load_case, mesh_level, deck_hash)
    tables = _static_tables(tables)
    paths = _paths(paths, measure, "linearised_stress" in tables)
    extra = (("linearised_measure", measure),) if paths else ()
    lines = [f"! ===== Results export (#6787), schema {SCHEMA}, units {UNITS} =====",
             "FINISH", "/POST1", "SET,LAST"]
    if "element_stress" in tables:
        lines.append("CM,DMXESEL,ELEM")  # save the deck's element selection before ALLSEL
    lines.append("ALLSEL,ALL")
    lines += _meta_lines(load_case, mesh_level, deck_hash, extra) + ["*GET,DMXNMAX,NODE,0,NUM,MAX"]
    for table, item, comps in _BLOCK_TABLES:
        lines += [f"*CFOPEN,{table},csv", "*VWRITE", f"('{','.join(TABLES[table])}')",
                  "*DO,DMXI,1,DMXNMAX", "*IF,NSEL(DMXI),EQ,1,THEN"]
        for p, c in zip(("DMXFX", "DMXFY", "DMXFZ"), comps):
            lines += [f"{p}={SENTINEL:.15E}", f"*GET,{p},NODE,DMXI,{item},{c}"]
        lines += ["*VWRITE,DMXI,DMXFX,DMXFY,DMXFZ", _ROW_FMT, "*ENDIF", "*ENDDO", "*CFCLOS"]
    if paths:  # while every element is still selected, before element_stress restores DMXESEL
        lines += _linearised_lines(paths, measure)
    if "element_stress" in tables:
        lines += ["CMSEL,S,DMXESEL", "ETABLE,DMXSEQV,S,EQV", "*GET,DMXEMAX,ELEM,0,NUM,MAX",
                  "*CFOPEN,element_stress,csv", "*VWRITE",
                  f"('{','.join(TABLES['element_stress'])}')",
                  "*DO,DMXI,1,DMXEMAX", "*IF,ESEL(DMXI),EQ,1,THEN",
                  f"DMXS={SENTINEL:.15E}", "*GET,DMXS,ELEM,DMXI,ETAB,DMXSEQV",
                  "*VWRITE,DMXI,DMXS", _ROW2_FMT, "*ENDIF", "*ENDDO", "*CFCLOS"]
    return "\n".join(lines + ["FINISH", ""])


def append_results_export(deck: str, load_case: str, mesh_level: int,
                          tables=STATIC_TABLES, paths=None, measure: str = "EQV") -> str:
    """Append the export block to ``deck``; the deck hash is SHA-256 of ``deck`` as given."""
    return _append(deck, results_export_block, load_case, mesh_level, tables=tables,
                   paths=paths, measure=measure)


def buckling_export_block(load_case: str, mesh_level: int, deck_hash: str) -> str:
    """Return the APDL block that writes metadata and one load factor per buckling set."""
    _validate_metadata(load_case, mesh_level, deck_hash)
    lines = [f"! ===== Buckling export (#6787), schema {SCHEMA}, units {UNITS} =====",
             "FINISH", "/POST1"]
    lines += _meta_lines(load_case, mesh_level, deck_hash)
    lines += ["SET,FIRST", "*GET,DMXNSET,ACTIVE,0,SET,NSET", "*CFOPEN,buckling,csv", "*VWRITE",
              f"('{','.join(TABLES['buckling'])}')", "*DO,DMXI,1,DMXNSET",
              "SET,,,,,,,DMXI", f"DMXF={SENTINEL:.15E}", "*GET,DMXF,ACTIVE,0,SET,FREQ",
              "*VWRITE,DMXI,DMXF", _ROW2_FMT, "*ENDDO", "*CFCLOS"]
    return "\n".join(lines + ["FINISH", ""])


def append_buckling_export(deck: str, load_case: str, mesh_level: int) -> str:
    """Append the buckling block to ``deck``; the deck hash is SHA-256 of ``deck`` as given."""
    return _append(deck, buckling_export_block, load_case, mesh_level)


def _append(deck, block, load_case, mesh_level, **kwargs) -> str:
    if not isinstance(deck, str) or not deck.strip():
        raise ResultsExportError("deck must be non-empty APDL text")
    digest = hashlib.sha256(deck.encode("utf-8")).hexdigest()
    return deck.rstrip("\n") + "\n" + block(load_case, mesh_level, digest, **kwargs)


def write_export(folder, meta: dict, tables: dict) -> None:
    """Write metadata and tables in the export format (synthetic fixtures, fake solver output)."""
    folder = Path(folder)
    rows = [("schema", SCHEMA), ("units", UNITS)] + [(k, meta[k]) for k in
                                                     ("load_case", "mesh_level", "deck_hash")]
    if "linearised_measure" in meta:
        rows.append(("linearised_measure", meta["linearised_measure"]))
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
    linearised_measure: str | None = None  # EQV or INT when linearised_stress was exported


def _read(path: Path) -> list[list[str]]:
    try:
        if not path.is_file():
            raise FileNotFoundError
        with path.open(encoding="utf-8", newline="") as f:
            return list(csv.reader(f, strict=True))
    except FileNotFoundError:
        raise ResultsExportError(f"missing table '{path.stem}' ({path.name})") from None
    except (OSError, csv.Error, ValueError) as err:
        raise ResultsExportError(f"cannot read {path.name}: {err}") from err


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
            if any("_" in c for c in row):
                raise ValueError
            values = tuple(float(c) for c in row)
            # A rounded id can select another node's axes. An angle must not vanish.
            exact_id = Decimal(row[0])
            for c, v in zip(row[1:], values[1:]):
                if (v == 0 or abs(v) >= 2**53) and Decimal(c) != v:
                    raise ValueError
        except (ValueError, InvalidOperation):
            raise ResultsExportError(f"{name} line {i}: non-numeric or unrepresentable cell in {row}") from None
        if not all(math.isfinite(v) and abs(v) < 0.5 * SENTINEL for v in values):
            raise ResultsExportError(f"{name} line {i}: non-finite or unretrieved value in {row}")
        if values[0] < 1 or exact_id != int(values[0]):
            raise ResultsExportError(f"{name} line {i}: id {row[0]!r} is not a positive integer")
        if values[0] in seen:
            raise ResultsExportError(f"{name} line {i}: duplicate id {row[0]!r}")
        seen.add(values[0])
        if name == "linearised_stress":
            m, mb = values[1:]
            if m < 0 or mb < 0 or m > mb + 1e-9 * max(abs(mb), 1.0):
                raise ResultsExportError(
                    f"{name} line {i}: membrane {m:.6g} and membrane_bending {mb:.6g} MPa "
                    f"must satisfy 0 <= membrane <= membrane_bending (path or export defect)")
        out.append(values)
    return tuple(out)


def parse_results(folder, tables=_GATE_TABLES) -> ResultsExport:
    """Read the metadata and the named tables; any missing or bad value raises."""
    if not isinstance(folder, (str, Path)) or not folder:
        raise ResultsExportError("folder must be a non-empty path")
    folder = Path(folder)
    if not isinstance(tables, (tuple, list)) or not tables \
            or not all(isinstance(t, str) for t in tables) or set(tables) - set(TABLES):
        raise ResultsExportError(f"tables must be a non-empty subset of {list(TABLES)}")
    rows = _read(folder / "results_meta.csv")
    if not rows or rows[0] != ["key", "value"] or any(len(row) != 2 for row in rows):
        raise ResultsExportError("results_meta: every row must be key,value")
    meta = dict(rows[1:])
    if len(meta) != len(rows) - 1:
        raise ResultsExportError("results_meta: duplicate metadata key")
    if meta.get("schema") != SCHEMA or meta.get("units") != UNITS:
        raise ResultsExportError(f"metadata schema/units {meta} are not {SCHEMA}/{UNITS}")
    if not re.fullmatch(r"[0-9]{1,65}", meta.get("mesh_level", "")):
        raise ResultsExportError("bad metadata: invalid mesh_level")
    level = int(meta["mesh_level"])
    _validate_metadata(meta.get("load_case"), level, meta.get("deck_hash"))
    measure = meta.get("linearised_measure")
    if measure is not None and measure not in MEASURES:
        raise ResultsExportError(f"bad metadata: linearised_measure {measure!r} is not in {list(MEASURES)}")
    if "linearised_stress" in tables and measure is None:
        raise ResultsExportError("bad metadata: linearised_stress needs linearised_measure")
    return ResultsExport(meta["load_case"], level, meta["deck_hash"], UNITS,
                         {name: _table(folder, name) for name in tables}, measure)


def check_equilibrium(reaction_sum, applied_sum, *, rel_tol=1e-3, abs_floor_n=1.0) -> dict:
    """Per-component gate on force sums (N); returns the comparison or raises EquilibriumError."""
    rel, floor = _real(rel_tol, "rel_tol"), _real(abs_floor_n, "abs_floor_n")
    if rel <= 0 or floor < 0:
        raise ResultsExportError("rel_tol must be > 0 and abs_floor_n >= 0")
    for vector in (reaction_sum, applied_sum):
        if isinstance(vector, np.ndarray):
            valid = vector.shape == (3,)
        else:
            valid = (isinstance(vector, Sequence) and not isinstance(vector, (str, bytes, bytearray))
                     and len(vector) == 3)
        if not valid:
            raise ResultsExportError("force sums must have three ordered components (fx, fy, fz)")
    out, misses = {}, []
    for c, r, a in zip(("fx", "fy", "fz"), reaction_sum, applied_sum):
        r, a = _real(r, f"reaction {c}"), _real(a, f"applied {c}")
        residual, tol = abs(r + a), max(rel * abs(a), floor)
        if not math.isfinite(residual) or not math.isfinite(tol):
            raise ResultsExportError(f"{c}: residual and tolerance must be finite")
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
        if any(abs(v) >= 0.5 * SENTINEL for v in values):
            raise ResultsExportError(f"{name} row {i}: unretrieved value")
        node = int(values[0])
        if row[0] != node or node < 1:
            raise ResultsExportError(f"{name} row {i}: node {row[0]!r} is not a positive integer")
        if node in out:
            raise ResultsExportError(f"{name} row {i}: duplicate node {node}")
        out[node] = values[1:]
    return out


def equilibrium_gate(export: ResultsExport, **tolerances) -> dict:
    """Check the reactions, applied_loads and node_rotations tables, then gate the force sums.

    Forces are summed as global components, so a rotated node carrying a
    non-zero reaction or applied force raises ResultsExportError.
    """
    if not isinstance(export, ResultsExport):
        raise ResultsExportError(f"export must be a ResultsExport, got {type(export).__name__}")
    if not isinstance(export.units, str) or export.units != UNITS:
        raise ResultsExportError(f"export units must be {UNITS}")
    _validate_metadata(export.load_case, export.mesh_level, export.deck_hash)
    reactions, applied, rotations = (_gate_rows(export, t) for t in _GATE_TABLES)
    for name, rows in (("reactions", reactions), ("applied_loads", applied)):
        for node, force in rows.items():
            if not any(force):
                continue
            angles = rotations.get(node)
            if angles is None:
                raise ResultsExportError(f"{name}: node {node} has no node_rotations row")
            if any(angles):
                raise ResultsExportError(
                    f"rotated nodes not supported: node {node} carries {name} {force} "
                    f"in nodal axes rotated {angles} deg")
    sums = [tuple(math.fsum(f[k] for f in rows.values()) for k in range(3))
            for rows in (reactions, applied)]
    return check_equilibrium(*sums, **tolerances)
