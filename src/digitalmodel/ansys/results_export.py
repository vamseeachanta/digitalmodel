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
The caller passes them to :func:`equilibrium_gate` as ``distributed_loads``:
a mapping of name to a global (fx, fy, fz) resultant in N, added to the
applied sum. :func:`inertia_load_n` gives the inertia resultant of an
``ACEL`` command as ``-mass * ACEL``: the PyMAPDL 0.74.1 ``acel`` notes state
that the structure accelerates opposite in sign to ``ACEL``, so gravity is
simulated by an ``ACEL`` opposite to it. The block does not export these
totals; a pressure resultant (``SFE``/``SFA``) is computed by the caller from
the loaded area, and its direction is the caller's, because the pressure sign
convention is not established from the held command reference.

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

Panel stresses (optional, ``tables=STATIC_TABLES + ("panel_stress",)`` with
``panels=[(component, kcn), ...]``): for each named element component the
block resets the layer selection (``LAYER,0``) before ``SHELL,MID``, clears
the element selection before each ``CMSEL,S,<component>``, and omits the row
if no elements were selected. The parser rejects missing panels. For each
nonempty selection the block issues ``RSYS,<kcn>``, fills the element table
with the element volume
(``ETABLE,DMXPV,VOLU``) and the centroid-averaged component stresses
``S,X``, ``S,Y`` and ``S,XY``, forms the volume-weighted products with
``SMULT``, sums them over the selected elements with ``SSUM`` and reads each
sum with ``*GET,Par,SSUM,0,ITEM,<label>`` (PyMAPDL 0.74.1 ``cmsel``,
``shell``, ``rsys``, ``etable``, ``smult`` and ``ssum`` docstrings; ``get``
docstring, "*GET Postprocessing Items, Entity = SSUM"). The ``etable``
notes state that component results are transformed into the active ``RSYS``
when ``ETABLE`` is issued and that element results depend on ``SHELL``; the
``shell`` notes state that ``MID`` averages the TOP and BOT values by
default (KEYOPT(8) = 2 on SHELL181/281 reads MID directly). The CSV holds the
raw sums (``volume[mm3]`` and ``vsx``/``vsy``/``vsxy`` in N.mm, i.e. mm3 x
MPa); :func:`panel_mean_stress` divides them in Python, so no division is
made in APDL and an unretrieved sum stays at the sentinel and fails the
parse. The mean is ``sum(S_e V_e) / sum(V_e)``: area-weighted for a panel
of uniform thickness, thickness-weighted otherwise. ``kcn`` is 0 (global
Cartesian) or a local system number above 10 that the deck defines; the
system should be Cartesian with x and y in the panel plane, which the block
does not check. Before the products the block issues ``SABS,0`` (algebraic
values): the PyMAPDL 0.74.1 ``sabs``, ``smult`` and ``ssum`` docstrings state
that ``SABS,1`` makes ``SMULT`` and ``SSUM`` use absolute values, which would
export a compressed panel as positive and stop stresses of opposite sign
from cancelling. The block saves the active RSYS and restores it after the
panels; it leaves ``LAYER,0``, ``SHELL,MID`` and ``SABS,0`` active (the deck's earlier
``SABS`` key is not restored: a ``*GET`` item for it is not established) and
the last panel component selected, and it runs last, before ``FINISH``. Whether ``VOLU`` of a shell
element includes its thickness, and what a non-shell element in the
component stores, are not established by a licensed run; the component
should hold the plate-field shell elements only. Which stresses a buckling
code takes from a panel is the caller's decision. The panel writer has not
been run on a licensed host.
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
_UNITS = {"N", "MPa", "mm", "mm3", "N.mm", "deg", "-"}
_FORCE = ("node", "fx[N]", "fy[N]", "fz[N]")
TABLES = {
    "reactions": _FORCE,
    "applied_loads": _FORCE,
    "node_rotations": ("node", "thxy[deg]", "thyz[deg]", "thzx[deg]"),
    "linearised_stress": ("path", "membrane[MPa]", "membrane_bending[MPa]"),
    "element_stress": ("element", "seqv[MPa]"),
    "buckling": ("mode", "factor[-]"),
    "panel_stress": ("panel", "volume[mm3]", "vsx[N.mm]", "vsy[N.mm]", "vsxy[N.mm]"),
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
_ROW5_FMT = "(F10.0,',',E24.16,',',E24.16,',',E24.16,',',E24.16)"
_OPTIONAL = ("element_stress", "linearised_stress", "panel_stress")
_PANEL_ITEMS = (("DMXPSX", "X", "DMXPVX"), ("DMXPSY", "Y", "DMXPVY"), ("DMXPSXY", "XY", "DMXPVXY"))
_RESERVED_CNAMES = {"ALL", "STAT", "DEFA", "DMXESEL"}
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
    order = [_OPTIONAL.index(t) if t in _OPTIONAL else -1 for t in extras or ()]
    if (extras is None or tuple(tables[:3]) != STATIC_TABLES
            or -1 in order or order != sorted(set(order))):
        raise ResultsExportError(
            f"tables must be {list(STATIC_TABLES)}, optionally followed by any of "
            f"{list(_OPTIONAL)} in that order")
    return tuple(tables)


def _panels(panels, wanted: bool) -> tuple:
    if not wanted:
        if panels is not None:
            raise ResultsExportError("panels apply only with 'panel_stress'")
        return ()
    if not isinstance(panels, (tuple, list)) or not panels:
        raise ResultsExportError("'panel_stress' needs a non-empty list of (component, kcn) pairs")
    out, names = [], set()
    for i, pair in enumerate(panels, start=1):
        ok = isinstance(pair, (tuple, list)) and len(pair) == 2
        name, kcn = pair if ok else (None, None)
        ok = (ok and isinstance(name, str) and re.fullmatch(r"[A-Za-z][A-Za-z0-9_.]{0,31}", name)
              and name.upper() not in _RESERVED_CNAMES
              and not isinstance(kcn, (bool, np.bool_)) and isinstance(kcn, numbers.Integral)
              and (int(kcn) == 0 or 10 < int(kcn) < 10**6))
        if not ok:
            raise ResultsExportError(
                f"panel {i}: expected (element component name, RSYS 0 or a local system > 10), "
                f"got {pair!r}")
        if name.upper() in names:
            raise ResultsExportError(f"panel {i}: duplicate component {name!r}")
        names.add(name.upper())
        out.append((name, int(kcn)))
    return tuple(out)


def _panel_lines(panels) -> list[str]:
    # SABS,0: with SABS,1 left active by the deck, SMULT and SSUM use absolute values
    # (PyMAPDL 0.74.1 sabs, smult and ssum docstrings) and the signed sums are lost.
    lines = ["*GET,DMXPRSYS,ACTIVE,0,RSYS", "LAYER,0", "SHELL,MID", "SABS,0",
             "*CFOPEN,panel_stress,csv", "*VWRITE", f"('{','.join(TABLES['panel_stress'])}')"]
    for k, (name, kcn) in enumerate(panels, start=1):
        lines += [f"! panel {k}: component {name}, results system {kcn}",
                  "ESEL,NONE", f"CMSEL,S,{name}", "*GET,DMXPN,ELEM,0,COUNT",
                  "*IF,DMXPN,GT,0,THEN", f"RSYS,{kcn}", "ETABLE,DMXPV,VOLU"]
        lines += [f"ETABLE,{lab},S,{comp}" for lab, comp, _ in _PANEL_ITEMS]
        lines += [f"SMULT,{prod},{lab},DMXPV" for lab, _, prod in _PANEL_ITEMS]
        lines.append("SSUM")
        for par, lab in (("DMXPV0", "DMXPV"), ("DMXPX", "DMXPVX"), ("DMXPY", "DMXPVY"),
                         ("DMXPXY", "DMXPVXY")):
            lines += [f"{par}={SENTINEL:.15E}", f"*GET,{par},SSUM,0,ITEM,{lab}"]
        lines += [f"DMXK={k}", "*VWRITE,DMXK,DMXPV0,DMXPX,DMXPY,DMXPXY", _ROW5_FMT, "*ENDIF"]
    return lines + ["*CFCLOS", "RSYS,DMXPRSYS"]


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
                         tables=STATIC_TABLES, paths=None, measure: str = "EQV",
                         panels=None) -> str:
    """Return the APDL export block for this case, mesh level and deck hash.

    ``tables`` is :data:`STATIC_TABLES` (default), optionally followed by
    any of ``"element_stress"``, ``"linearised_stress"`` and ``"panel_stress"``
    in that order. ``paths`` (node pairs, inside then outside) and ``measure``
    (``EQV`` or ``INT``) apply only with ``"linearised_stress"``; ``panels``
    (element component name, results coordinate system) only with
    ``"panel_stress"``. The default block text is unchanged by these options.
    """
    _validate_metadata(load_case, mesh_level, deck_hash)
    tables = _static_tables(tables)
    paths = _paths(paths, measure, "linearised_stress" in tables)
    panels = _panels(panels, "panel_stress" in tables)
    extra = (("linearised_measure", measure),) if paths else ()
    extra += tuple((f"panel_{k}", f"{name} rsys {kcn}") for k, (name, kcn) in
                   enumerate(panels, start=1))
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
    if panels:  # last: it changes SHELL and the element selection
        lines += _panel_lines(panels)
    return "\n".join(lines + ["FINISH", ""])


def append_results_export(deck: str, load_case: str, mesh_level: int,
                          tables=STATIC_TABLES, paths=None, measure: str = "EQV",
                          panels=None) -> str:
    """Append the export block to ``deck``; the deck hash is SHA-256 of ``deck`` as given."""
    return _append(deck, results_export_block, load_case, mesh_level, tables=tables,
                   paths=paths, measure=measure, panels=panels)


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
    rows += [(k, v) for k, v in meta.items() if re.fullmatch(r"panel_[0-9]+", k)]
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
    panels: tuple = ()  # (panel id, component name, RSYS) when panel_stress was exported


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
        if name == "panel_stress" and not values[1] > 0:
            raise ResultsExportError(
                f"{name} line {i}: volume {values[1]:.6g} mm3 must be positive "
                f"(empty component or no element volume)")
        out.append(values)
    return tuple(out)


def _panel_meta(meta: dict) -> tuple:
    out = []
    for key in sorted((k for k in meta if k.startswith("panel_")), key=lambda k: k[6:].zfill(12)):
        match = re.fullmatch(r"panel_([1-9][0-9]{0,8})", key)
        value = re.fullmatch(r"([A-Za-z][A-Za-z0-9_.]{0,31}) rsys (0|[1-9][0-9]{1,5})",
                             meta[key].strip())
        if not match or not value or int(value.group(2)) in range(1, 11):
            raise ResultsExportError(f"bad metadata: {key},{meta[key]!r} is not "
                                     f"'panel_<k>,<component> rsys <kcn>'")
        out.append((int(match.group(1)), value.group(1), int(value.group(2))))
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
    panels = _panel_meta(meta)
    data = {name: _table(folder, name) for name in tables}
    if "panel_stress" in tables:
        ids = sorted(int(row[0]) for row in data["panel_stress"])
        if ids != [k for k, _, _ in panels]:
            raise ResultsExportError(
                f"panel_stress: panel ids {ids} do not match the metadata panels "
                f"{[k for k, _, _ in panels]}")
    return ResultsExport(meta["load_case"], level, meta["deck_hash"], UNITS, data, measure,
                         panels)


def panel_mean_stress(export: ResultsExport) -> tuple:
    """Volume-weighted mean SX, SY and SXY (MPa) of each exported panel.

    Each mean is ``sum(S_e V_e) / sum(V_e)`` over the panel component's
    elements, in the panel's results coordinate system at the shell
    mid-surface. Returns one dict per panel in id order.
    """
    if not isinstance(export, ResultsExport):
        raise ResultsExportError(f"export must be a ResultsExport, got {type(export).__name__}")
    by_id = _validated_rows(export, "panel_stress")
    if sorted(by_id) != [k for k, _, _ in export.panels]:
        raise ResultsExportError("panel_stress rows do not match the export's panels")
    out = []
    for k, name, kcn in export.panels:
        volume, vsx, vsy, vsxy = by_id[k]
        if not volume > 0:
            raise ResultsExportError(f"panel {k}: volume must be positive")
        out.append({"panel": k, "component": name, "rsys": kcn, "volume_mm3": volume,
                    "sx_mpa": vsx / volume, "sy_mpa": vsy / volume, "sxy_mpa": vsxy / volume})
    return tuple(out)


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


def _vector(value, label: str) -> tuple:
    """Three finite real components; bools, strings and other lengths raise."""
    if isinstance(value, np.ndarray):
        value = value.tolist()
    if (not isinstance(value, Sequence) or isinstance(value, (str, bytes, bytearray))
            or len(value) != 3):
        raise ResultsExportError(f"{label}: expected three components (x, y, z)")
    return tuple(_real(v, f"{label} {c}") for c, v in zip("xyz", value))


def inertia_load_n(mass_t, acel_mm_s2) -> tuple:
    """Global inertia resultant (N) of an ``ACEL`` command: ``-mass * ACEL``.

    ``mass_t`` in tonnes and ``acel_mm_s2`` in mm/s², the mm, N, t unit set.
    Sign from the PyMAPDL 0.74.1 ``acel`` notes (the structure accelerates
    opposite in sign to ``ACEL``; gravity is an ``ACEL`` opposite to it).
    """
    mass = _real(mass_t, "mass_t")
    if not mass > 0:
        raise ResultsExportError("mass_t must be > 0")
    return tuple(-mass * a + 0.0 for a in _vector(acel_mm_s2, "acel_mm_s2"))


def _distributed(loads) -> tuple:
    """Validated name -> resultant mapping and its component sums (N)."""
    if not isinstance(loads, dict) or not loads:
        raise ResultsExportError("distributed_loads must be a non-empty dict of name -> (fx, fy, fz)")
    out = {}
    for name, value in loads.items():
        if not isinstance(name, str) or not name.strip():
            raise ResultsExportError(f"distributed load name must be a non-empty string, got {name!r}")
        out[name] = _vector(value, f"distributed load {name!r}")
    try:
        sums = tuple(math.fsum(v[k] for v in out.values()) for k in range(3))
    except OverflowError:
        raise ResultsExportError("distributed load sums must be finite") from None
    return out, sums


def _validated_rows(export, name: str) -> dict:
    """Validate directly constructed tables before indexing by node or panel id."""
    width = len(TABLES[name])
    entity = TABLES[name][0]
    rows = export.tables.get(name) if isinstance(export.tables, dict) else None
    if not isinstance(rows, (tuple, list)) or not rows:
        raise ResultsExportError(f"expected a non-empty '{name}' table")
    out = {}
    for i, row in enumerate(rows):
        if not isinstance(row, (tuple, list)) or len(row) != width:
            raise ResultsExportError(f"{name} row {i}: expected {width} cells, got {row!r}")
        values = tuple(_real(v, f"{name} row {i}") for v in row)
        if any(abs(v) >= 0.5 * SENTINEL for v in values):
            raise ResultsExportError(f"{name} row {i}: unretrieved value")
        key = int(values[0])
        if row[0] != key or key < 1:
            raise ResultsExportError(f"{name} row {i}: {entity} {row[0]!r} is not a positive integer")
        if key in out:
            raise ResultsExportError(f"{name} row {i}: duplicate {entity} {key}")
        out[key] = values[1:]
    return out


def equilibrium_gate(export: ResultsExport, distributed_loads=None, **tolerances) -> dict:
    """Check the reactions, applied_loads and node_rotations tables, then gate the force sums.

    Forces are summed as global components, so a rotated node carrying a
    non-zero reaction or applied force raises ResultsExportError.
    ``distributed_loads`` (optional) maps a name to a global (fx, fy, fz)
    resultant in N, such as :func:`inertia_load_n` or a pressure total; the
    resultants are added to the applied sum and echoed under
    ``"distributed_loads"`` in the result.

    Omitting distributed loads can cause a force imbalance. If the omitted
    loads cancel, the gate can pass without verifying either pressure on
    opposing mudmat faces. Check the individual loads separately.
    """
    extra = None if distributed_loads is None else _distributed(distributed_loads)
    if not isinstance(export, ResultsExport):
        raise ResultsExportError(f"export must be a ResultsExport, got {type(export).__name__}")
    if not isinstance(export.units, str) or export.units != UNITS:
        raise ResultsExportError(f"export units must be {UNITS}")
    _validate_metadata(export.load_case, export.mesh_level, export.deck_hash)
    reactions, applied, rotations = (_validated_rows(export, t) for t in _GATE_TABLES)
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
    if extra is None:
        return check_equilibrium(*sums, **tolerances)
    try:
        sums[1] = tuple(math.fsum((a, d)) for a, d in zip(sums[1], extra[1]))
    except OverflowError:
        raise ResultsExportError("applied sum must be finite") from None
    out = check_equilibrium(*sums, **tolerances)
    out["distributed_loads"] = extra[0]
    return out
