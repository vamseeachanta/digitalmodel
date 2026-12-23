# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Fixed, recorded OpenFOAM decomposition so that two runs can be compared (#4832).

Identical cases have differed by up to 2.5 % when the scotch partition changed
between runs (``docs/domains/cfd/cfd-programme-2026-12.md`` section 1.2). This
module fixes the partition and records it:

* :func:`write_decompose_par_dict` writes ``system/decomposeParDict`` with
  every entry the method takes that changes the partition: ``n`` and ``order``
  for ``hierarchical``, ``n`` for ``simple``, ``strategy`` for ``scotch`` and
  ``dataFile`` for ``manual``. OpenFOAM's scotch interface exposes no seed, so
  a scotch partition is fixed only by pinning it afterwards.
* :func:`pin_partition` stores a cell-to-rank map (the ``constant/
  cellDecomposition`` labelList written by ``decomposePar -cellDist``) in the
  case and switches the method to ``manual``, so later runs on the same mesh
  reuse it. Use ``hierarchical`` where the mesh changes.
* :func:`record_decomposition` writes ``decomposition-record.json``: method,
  rank count, coefficients, cells per part, a SHA-256 of the partition, a
  SHA-256 of the mesh and the solver version.
* :func:`store_cell_decomposition` reads the partition a decomposed run used
  from its ``processorN/.../cellProcAddressing`` files, so a run whose
  ``Allrun`` called ``decomposePar`` without ``-cellDist`` is still recorded.
* :func:`compare_records` says whether two runs are comparable and names the
  first difference.

Hash definitions. The partition hash is SHA-256 of the labels written as
decimal text, one per line, after a first line with their count; a re-written
file with other spacing gives the same hash. The mesh hash is SHA-256 over
``boundary``, ``faces``, ``neighbour``, ``owner`` and ``points`` in that order,
each from its ``FoamFile`` header onward (the banner comment before it names
the writer's version and is not mesh data); a ``.gz`` file is decompressed
first. An ASCII and a binary copy of one mesh hash differently.

No threshold is used: every comparison is equality.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass
import gzip
import hashlib
import json
from pathlib import Path
import re
import shutil
import sys
from typing import Any

__all__ = [
    "Comparison",
    "DecompositionError",
    "DecompositionSpec",
    "RECORD_NAME",
    "compare_records",
    "mesh_sha256",
    "partition_sha256",
    "pin_partition",
    "read_label_list",
    "record_decomposition",
    "cell_decomposition_from_processors",
    "solver_version_from_log",
    "store_cell_decomposition",
    "write_decompose_par_dict",
    "write_label_list",
]

RECORD_NAME = "decomposition-record.json"
SCHEMA = "decomposition-record/1"
METHODS = ("simple", "hierarchical", "scotch", "manual")
MESH_FILES = ("boundary", "faces", "neighbour", "owner", "points")
# Entries that decide the partition, per method.
_TAKES = {"simple": {"n"}, "hierarchical": {"n", "order"}, "scotch": {"strategy"},
          "manual": {"data_file"}}
_COMMENT = re.compile(r"//[^\n]*|/\*.*?\*/", re.DOTALL)
_HEADER = re.compile(r"FoamFile\s*\{(.*?)\}", re.DOTALL)


class DecompositionError(ValueError):
    """A decomposition input is malformed, missing or inconsistent with the mesh."""


# ---------------------------------------------------------------- spec and dictionary


@dataclass(frozen=True)
class DecompositionSpec:
    """Every entry that decides the partition. ``None`` means the method takes none."""

    method: str
    number_of_subdomains: int
    n: tuple[int, int, int] | None = None
    order: str | None = None
    strategy: str | None = None
    data_file: str | None = None

    def __post_init__(self):
        if self.method not in METHODS:
            raise DecompositionError(f"method must be one of {METHODS}")
        if type(self.number_of_subdomains) is not int or self.number_of_subdomains < 1:
            raise DecompositionError("number_of_subdomains must be a positive integer")
        self._check_method_entries()

    def _check_method_entries(self) -> None:
        takes = _TAKES[self.method]
        given = {k for k in ("n", "order", "strategy", "data_file") if getattr(self, k) is not None}
        if given - takes:
            raise DecompositionError(f"{self.method} takes no {sorted(given - takes)}")
        if missing := (takes - {"strategy"}) - given:
            raise DecompositionError(f"{self.method} needs {sorted(missing)}")
        if self.n is not None:
            if len(self.n) != 3 or any(type(v) is not int or v < 1 for v in self.n):
                raise DecompositionError("n must be three positive integers")
            if self.n[0] * self.n[1] * self.n[2] != self.number_of_subdomains:
                raise DecompositionError("product of n must equal number_of_subdomains")
        if self.order is not None and sorted(self.order) != ["x", "y", "z"]:
            raise DecompositionError("order must be a permutation of 'xyz'")
        for key in ("strategy", "data_file"):
            value = getattr(self, key)
            if value is not None and (not value or re.search(r'["\\;\n]', value)):
                raise DecompositionError(f"{key} must be plain text without quotes or ';'")

    def coeffs(self) -> dict[str, Any]:
        out = {"n": list(self.n) if self.n else None, "order": self.order,
               "strategy": self.strategy, "data_file": self.data_file}
        return {k: v for k, v in out.items() if v is not None}


def _dict_text(spec: DecompositionSpec) -> str:
    entries = []
    if spec.n is not None:
        entries.append(f"    n               ({spec.n[0]} {spec.n[1]} {spec.n[2]});")
    if spec.order is not None:
        entries.append(f"    order           {spec.order};")
    if spec.strategy is not None:
        entries.append(f'    strategy        "{spec.strategy}";')
    if spec.data_file is not None:
        entries.append(f'    dataFile        "{spec.data_file}";')
    body = "\n".join(entries)
    return (
        "FoamFile\n{\n    version     2.0;\n    format      ascii;\n"
        "    class       dictionary;\n    object      decomposeParDict;\n}\n\n"
        "// Written by digitalmodel.solvers.openfoam.decomposition_record (#4832).\n\n"
        f"numberOfSubdomains {spec.number_of_subdomains};\n\nmethod          {spec.method};\n\n"
        f"{spec.method}Coeffs\n{{\n{body}\n}}\n"
    )


def _region(base: Path, region: str | None) -> Path:
    if region is None:
        return base
    if not re.fullmatch(r"[A-Za-z0-9_.-]+", region) or region in (".", ".."):
        raise DecompositionError("region must be a plain directory name")
    return base / region


def write_decompose_par_dict(case_dir: Path | str, spec: DecompositionSpec,
                             region: str | None = None, overwrite: bool = False) -> Path:
    """Write ``system/[region/]decomposeParDict``; an existing different file is refused."""
    path = _region(Path(case_dir) / "system", region) / "decomposeParDict"
    text = _dict_text(spec)
    if path.exists() and not overwrite and path.read_text(encoding="utf-8") != text:
        raise DecompositionError(f"{path.name} exists with other content; pass overwrite=True")
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return path


def read_decompose_par_dict(path: Path) -> DecompositionSpec:
    """Read ``method``, ``numberOfSubdomains`` and the live method's coefficients.

    Only the ``<method>Coeffs`` block, else the generic ``coeffs`` block, is
    read (OpenFOAM's own order), so the
    unused blocks that tutorial dictionaries carry for other methods are ignored.
    Within that block only the entries the method takes are read: OpenFOAM
    v2606 tutorials pair ``method scotch`` with a generic ``coeffs { n (...); }``
    that scotch ignores.
    """
    text = _COMMENT.sub("", Path(path).read_text(encoding="utf-8"))
    method = re.search(r"^\s*method\s+(\w+)\s*;", text, re.MULTILINE)
    count = re.search(r"^\s*numberOfSubdomains\s+([0-9]+)\s*;", text, re.MULTILINE)
    if method is None or count is None:
        raise DecompositionError("decomposeParDict needs 'method' and 'numberOfSubdomains'")
    # OpenFOAM's order (decompositionMethod.C, cfindCoeffsDict): the named
    # <method>Coeffs block, else the generic coeffs block.
    block = (re.search(rf"\b{method.group(1)}Coeffs\s*\{{([^{{}}]*)\}}", text)
             or re.search(r"\bcoeffs\s*\{([^{}]*)\}", text))
    body = block.group(1) if block else ""

    def entry(pattern: str) -> str | None:
        m = re.search(pattern, body)
        return m.group(1) if m else None

    takes = _TAKES.get(method.group(1), set())
    n = entry(r"\bn\s+\(\s*([0-9]+\s+[0-9]+\s+[0-9]+)\s*\)\s*;") if "n" in takes else None
    return DecompositionSpec(
        method=method.group(1), number_of_subdomains=int(count.group(1)),
        n=tuple(int(v) for v in n.split()) if n else None,
        order=entry(r"\border\s+(\w+)\s*;") if "order" in takes else None,
        strategy=entry(r'\bstrategy\s+"([^"]*)"\s*;') if "strategy" in takes else None,
        data_file=entry(r'\bdataFile\s+"([^"]*)"\s*;') if "data_file" in takes else None,
    )


# ---------------------------------------------------------------- partition and mesh


def _open_text(path: Path) -> str:
    if path.is_file():
        return path.read_bytes().decode("utf-8", errors="strict")
    gz = path.with_name(path.name + ".gz")
    if gz.is_file():
        return gzip.decompress(gz.read_bytes()).decode("utf-8", errors="strict")
    raise DecompositionError(f"{path.name} not found")


def _header(text: str) -> str:
    m = _HEADER.search(_COMMENT.sub("", text))
    return m.group(1) if m else ""


def read_label_list(path: Path | str) -> list[int]:
    """Parse an ASCII OpenFOAM labelList: ``N ( l0 l1 ... )`` or ``N{v}``."""
    try:
        text = _open_text(Path(path))
    except UnicodeDecodeError as exc:
        raise DecompositionError(f"{Path(path).name}: not text (binary format?)") from exc
    if re.search(r"\bformat\s+binary\s*;", _header(text)):
        raise DecompositionError(f"{Path(path).name}: binary format is not read; write it in ascii")
    body = _HEADER.sub("", _COMMENT.sub("", text), count=1)
    m = re.search(r"([0-9]+)\s*([({])", body)
    if not m:
        raise DecompositionError(f"{Path(path).name}: no 'N (' list")
    count, opener = int(m.group(1)), m.group(2)
    rest = body[m.end():]
    if opener == "{":
        uniform = re.match(r"\s*([0-9]+)\s*\}", rest)
        if not uniform:
            raise DecompositionError(f"{Path(path).name}: malformed uniform list")
        return [int(uniform.group(1))] * count
    inner, close, _ = rest.partition(")")
    tokens = inner.split()
    if not close or not all(t.isdigit() and t.isascii() for t in tokens):
        raise DecompositionError(f"{Path(path).name}: list is not closed or holds non-labels")
    if len(tokens) != count:
        raise DecompositionError(f"{Path(path).name}: header says {count}, list holds {len(tokens)}")
    return [int(t) for t in tokens]


def partition_sha256(labels: list[int]) -> str:
    text = f"{len(labels)}\n" + "".join(f"{v}\n" for v in labels)
    return hashlib.sha256(text.encode("ascii")).hexdigest()


def _poly_mesh(case_dir: Path, region: str | None) -> Path:
    return _region(Path(case_dir) / "constant", region) / "polyMesh"


def mesh_sha256(case_dir: Path | str, region: str | None = None) -> str:
    """SHA-256 of the polyMesh files from their ``FoamFile`` header onward."""
    poly = _poly_mesh(Path(case_dir), region)
    digest = hashlib.sha256()
    for name in MESH_FILES:
        path = poly / name
        raw = path.read_bytes() if path.is_file() else None
        if raw is None and path.with_name(name + ".gz").is_file():
            raw = gzip.decompress(path.with_name(name + ".gz").read_bytes())
        if raw is None:
            raise DecompositionError(f"polyMesh/{name} not found")
        start = raw.find(b"FoamFile")
        digest.update(name.encode() + b"\0" + hashlib.sha256(raw[max(start, 0):]).digest())
    return digest.hexdigest()


def mesh_cell_count(case_dir: Path | str, region: str | None = None) -> int:
    """Cells from the ``nCells:`` note of ``owner``, else the largest owner label + 1."""
    owner = _poly_mesh(Path(case_dir), region) / "owner"
    try:
        m = re.search(r"nCells:\s*([0-9]+)", _header(_open_text(owner)))
    except UnicodeDecodeError:
        m = None
    if m:
        return int(m.group(1))
    labels = read_label_list(owner)
    return max(labels) + 1 if labels else 0


def _check_partition(labels: list[int], ranks: int, cells: int) -> list[int]:
    if len(labels) != cells:
        raise DecompositionError(f"partition has {len(labels)} cells, mesh has {cells}")
    if labels and (min(labels) < 0 or max(labels) >= ranks):
        raise DecompositionError(f"partition labels must lie in 0..{ranks - 1}")
    per_part = [0] * ranks
    for v in labels:
        per_part[v] += 1
    if 0 in per_part:
        raise DecompositionError(f"rank {per_part.index(0)} receives no cell")
    return per_part


def pin_partition(case_dir: Path | str, cell_decomposition: Path | str,
                  region: str | None = None, data_file: str = "cellDecomposition") -> Path:
    """Store a cell-to-rank map in ``constant/[region/]`` and write a ``manual`` dictionary.

    The map must have one label per mesh cell and use every rank. An existing
    stored map with other content is refused, so the first run's partition is
    never silently replaced.
    """
    case = Path(case_dir)
    labels = read_label_list(cell_decomposition)
    ranks = max(labels) + 1 if labels else 0
    _check_partition(labels, ranks, mesh_cell_count(case, region))
    dst = _region(case / "constant", region) / data_file
    src = Path(cell_decomposition)
    if dst.exists() and dst.resolve() != src.resolve():
        if read_label_list(dst) != labels:
            raise DecompositionError(f"constant/{data_file} exists with another partition")
    elif not dst.exists():
        shutil.copyfile(src, dst)
    spec = DecompositionSpec("manual", ranks, data_file=data_file)
    return write_decompose_par_dict(case, spec, region, overwrite=True)


def write_label_list(path: Path | str, labels: list[int], object_name: str,
                     location: str = "constant") -> Path:
    """Write an ASCII OpenFOAM labelList, one label per line, as ``decomposePar`` does."""
    path = Path(path)
    body = "".join(f"{v}\n" for v in labels)
    path.write_text(
        "FoamFile\n{\n    version     2.0;\n    format      ascii;\n"
        f"    class       labelList;\n    location    \"{location}\";\n"
        f"    object      {object_name};\n}}\n\n"
        "// Written by digitalmodel.solvers.openfoam.decomposition_record (#4832).\n\n"
        f"{len(labels)}\n(\n{body})\n",
        encoding="utf-8",
    )
    return path


def cell_decomposition_from_processors(case_dir: Path | str,
                                       region: str | None = None) -> list[int]:
    """The cell-to-rank map a decomposed run used, from its processor directories.

    Each ``processorN/constant/[region/]polyMesh/cellProcAddressing`` lists the
    global cells that rank N holds, so the map is the partition the run solved
    on, read after the run (``decomposePar -cellDist`` is not needed). The rank
    count is ``numberOfSubdomains`` of ``system/[region/]decomposeParDict``;
    every ``processor0`` to ``processor{N-1}`` must exist, no other may, and
    every mesh cell must be held by exactly one rank. Collated
    (``processorsN``) and binary files are refused.
    """
    case = Path(case_dir)
    spec = read_decompose_par_dict(_region(case / "system", region) / "decomposeParDict")
    ranks = spec.number_of_subdomains
    if any(case.glob("processors[0-9]*")):
        raise DecompositionError("collated processorsN output is not read; run uncollated")
    found = sorted(int(p.name[9:]) for p in case.glob("processor[0-9]*") if p.name[9:].isdigit())
    if found != list(range(ranks)):
        raise DecompositionError(
            f"expected processor0..processor{ranks - 1} for {ranks} ranks, found {found or 'none'}")
    cells = mesh_cell_count(case, region)
    labels = [-1] * cells
    for rank in range(ranks):
        addressing = (_region(case / f"processor{rank}" / "constant", region)
                      / "polyMesh" / "cellProcAddressing")
        for cell in read_label_list(addressing):
            if cell >= cells:
                raise DecompositionError(f"processor{rank} holds cell {cell}; mesh has {cells}")
            if labels[cell] != -1:
                raise DecompositionError(
                    f"cell {cell} is held by processor{labels[cell]} and processor{rank}")
            labels[cell] = rank
    if -1 in labels:
        raise DecompositionError(f"cell {labels.index(-1)} is held by no processor")
    _check_partition(labels, ranks, cells)
    return labels


def store_cell_decomposition(case_dir: Path | str, region: str | None = None,
                             data_file: str = "cellDecomposition") -> Path:
    """Write the run's map to ``constant/[region/]<data_file>`` for :func:`record_decomposition`.

    An existing map (from ``decomposePar -cellDist`` or a pinned partition) is
    kept only if it is the same partition; a different one is refused.
    """
    case = Path(case_dir)
    labels = cell_decomposition_from_processors(case, region)
    dst = _region(case / "constant", region) / data_file
    if dst.exists() or dst.with_name(data_file + ".gz").exists():
        if read_label_list(dst) != labels:
            raise DecompositionError(
                f"constant/{data_file} holds another partition than the processor directories")
        return dst
    return write_label_list(dst, labels, data_file)


# ---------------------------------------------------------------- record and comparison


def solver_version_from_log(log_path: Path | str) -> str | None:
    """``Version:`` and ``Build`` from a solver log banner, joined; ``None`` if absent."""
    text = Path(log_path).read_text(encoding="utf-8", errors="replace")[:20000]
    version = re.search(r"Version:\s*([^\s|]+)", text)
    build = re.search(r"^Build\s*:\s*(.+?)\s*$", text, re.MULTILINE)
    if not version:
        return None
    return version.group(1) + (f" build {build.group(1)}" if build else "")


def record_decomposition(case_dir: Path | str, solver_version: str, region: str | None = None,
                         cell_decomposition: Path | str | None = None) -> dict[str, Any]:
    """Write and return ``decomposition-record.json`` for the case.

    ``cell_decomposition`` defaults to ``constant/[region/]cellDecomposition``
    (``decomposePar -cellDist``). Without it the partition fields are ``None``,
    and :func:`compare_records` will call the run not comparable.
    """
    if not isinstance(solver_version, str) or not solver_version.strip():
        raise DecompositionError("solver_version is required (for example from the log banner)")
    case = Path(case_dir)
    spec = read_decompose_par_dict(_region(case / "system", region) / "decomposeParDict")
    cells = mesh_cell_count(case, region)
    src = Path(cell_decomposition) if cell_decomposition else (
        _region(case / "constant", region) / "cellDecomposition")
    labels = read_label_list(src) if src.is_file() else None
    record = {
        "schema": SCHEMA, "region": region, "method": spec.method,
        "number_of_subdomains": spec.number_of_subdomains, "coeffs": spec.coeffs(),
        "n_cells": cells, "mesh_sha256": mesh_sha256(case, region),
        "cells_per_part": None if labels is None else _check_partition(
            labels, spec.number_of_subdomains, cells),
        "partition_sha256": None if labels is None else partition_sha256(labels),
        "solver_version": solver_version.strip(),
    }
    (case / RECORD_NAME).write_text(json.dumps(record, indent=1) + "\n", encoding="utf-8")
    return record


@dataclass(frozen=True)
class Comparison:
    comparable: bool
    first_difference: str | None
    a: Any = None
    b: Any = None

    def message(self) -> str:
        if self.comparable:
            return "comparable: same mesh, solver version and partition"
        return f"not comparable: {self.first_difference} differs ({self.a!r} vs {self.b!r})"


_ORDER = ("schema", "region", "mesh_sha256", "n_cells", "solver_version", "method",
          "number_of_subdomains", "coeffs", "partition_sha256", "cells_per_part")
_REQUIRED = ("schema", "mesh_sha256", "solver_version", "partition_sha256")


def compare_records(a: dict[str, Any], b: dict[str, Any]) -> Comparison:
    """Comparable only when every field in :data:`_ORDER` is equal and recorded.

    A field that either record lacks among ``schema``, ``mesh_sha256``,
    ``solver_version`` and ``partition_sha256`` makes the pair not comparable
    ("<field> not recorded"): an unknown value cannot be shown to be equal.
    """
    for key in _ORDER:
        if key in _REQUIRED and (a.get(key) is None or b.get(key) is None):
            return Comparison(False, f"{key} not recorded", a.get(key), b.get(key))
        if a.get(key) != b.get(key):
            return Comparison(False, key, a.get(key), b.get(key))
    return Comparison(True, None)


# ---------------------------------------------------------------- CLI


def _cli_record(a: argparse.Namespace) -> int:
    version = a.solver_version or (solver_version_from_log(a.log) if a.log else None)
    if version is None:
        raise DecompositionError("give --solver-version or a --log with a version banner")
    print(json.dumps(record_decomposition(a.case, version, a.region), indent=1))
    return 0


def _cli_compare(a: argparse.Namespace) -> int:
    result = compare_records(*(json.loads(Path(p).read_text(encoding="utf-8")) for p in (a.a, a.b)))
    print(result.message())
    return 0 if result.comparable else 1


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Fixed, recorded OpenFOAM decomposition (#4832).")
    sub = ap.add_subparsers(dest="cmd", required=True)
    rec = sub.add_parser("record", help=f"write {RECORD_NAME} into the case")
    rec.add_argument("case", type=Path)
    rec.add_argument("--solver-version")
    rec.add_argument("--log", type=Path)
    rec.add_argument("--region")
    pin = sub.add_parser("pin", help="store a cellDecomposition map and switch to manual")
    pin.add_argument("case", type=Path)
    pin.add_argument("--from", dest="source", type=Path, required=True)
    pin.add_argument("--region")
    frm = sub.add_parser("from-processors",
                         help="write constant/cellDecomposition from processor*/cellProcAddressing")
    frm.add_argument("case", type=Path)
    frm.add_argument("--region")
    cmp_ = sub.add_parser("compare", help="exit 0 when two records are comparable, else 1")
    cmp_.add_argument("a", type=Path)
    cmp_.add_argument("b", type=Path)
    a = ap.parse_args(argv)
    try:
        if a.cmd == "record":
            return _cli_record(a)
        if a.cmd == "pin":
            print(pin_partition(a.case, a.source, a.region))
            return 0
        if a.cmd == "from-processors":
            print(store_cell_decomposition(a.case, a.region))
            return 0
        return _cli_compare(a)
    except DecompositionError as exc:
        print(f"refused: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    sys.exit(main())
