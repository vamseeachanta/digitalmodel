"""Shared pieces of the heat-transfer run generators (OpenFOAM v2606).

- ``write`` / ``field``: dictionary and field files from plain Python dicts.
- ``Lattice``: a rectilinear multi-block ``blockMeshDict`` with one cell zone per
  region, for geometries whose region boundaries all lie on grid planes.
- ``execute``: mesh, decompose and solve a case with a fixed partition, and
  record what was run in ``manifest.json``.

Strings are written verbatim, so ``uniform (0 0 0)`` passes through unchanged.
"""

from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import time
from pathlib import Path

import numpy as np

BASHRC = os.environ.get("FOAM_BASHRC", "/usr/lib/openfoam/openfoam2606/etc/bashrc")
COUPLED = "compressible::turbulentTemperatureRadCoupledMixed"


def _value(v, pad):
    if isinstance(v, dict):
        return "\n" + pad + "{\n" + _body(v, pad + "    ") + pad + "}"
    if isinstance(v, bool):
        return "true" if v else "false"
    if isinstance(v, float):
        return repr(v)
    if isinstance(v, (list, tuple)):
        return "(" + " ".join(_value(x, pad) for x in v) + ")"
    return str(v)


def _body(d, pad=""):
    out = []
    for k, v in d.items():
        if ".*" in k and not k.startswith('"'):
            k = f'"{k}"'                       # patch-name patterns must be quoted
        if k.startswith("#"):
            out.append(f"{pad}{k} {v}\n")
        else:
            out.append(f"{pad}{k} {_value(v, pad)}" + ("\n" if isinstance(v, dict) else ";\n"))
    return "".join(out)


def write(path, body, cls="dictionary"):
    """Write ``body`` (dict, or verbatim text) as an OpenFOAM file."""
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    head = (f"FoamFile\n{{\n    version 2.0;\n    format ascii;\n    class {cls};\n"
            f"    object {path.name};\n}}\n\n")
    path.write_text(head + (body if isinstance(body, str) else _body(body)), encoding="utf-8")


def field(path, dims, internal, patches, cls="volScalarField"):
    write(path, {"dimensions": dims, "internalField": internal, "boundaryField": patches}, cls)


def coupled(kind, value):
    """Conjugate interface condition; ``kind`` is fluidThermo or solidThermo."""
    return {"type": COUPLED, "Tnbr": "T", "kappaMethod": kind, "value": f"uniform {value}"}


def g_file(path, vec):
    write(path, {"dimensions": "[0 1 -2 0 0 0 0]", "value": vec}, "uniformDimensionedVectorField")


def decompose_dicts(case, regions, np, n_by_region):
    """Geometric (hierarchical) split: the same mesh always gives the same partition."""
    for r in [None, *regions]:
        n = n_by_region.get(r, n_by_region[None])
        write(Path(case) / "system" / (r or "") / "decomposeParDict",
              {"numberOfSubdomains": np, "method": "hierarchical",
               "coeffs": {"n": tuple(n), "order": "xyz"}})


class Lattice:
    """Blocks on the planes ``x[i]``, ``y[j]``, ``z[k]`` (metres).

    ``nx/ny/nz`` hold (cells, grading) per interval; grading is a number
    (last/first cell) or ``two_sided(r)``. ``zone(i, j, k)`` names the region of
    a block, or returns None for a hole. ``patch(i, j, k, side)`` names the patch
    of an outer face; side is one of -x +x -y +y -z +z.
    """

    SIDES = {"-x": (0, 4, 7, 3), "+x": (1, 2, 6, 5), "-y": (0, 1, 5, 4),
             "+y": (3, 7, 6, 2), "-z": (0, 3, 2, 1), "+z": (4, 5, 6, 7)}
    STEP = {"-x": (-1, 0, 0), "+x": (1, 0, 0), "-y": (0, -1, 0),
            "+y": (0, 1, 0), "-z": (0, 0, -1), "+z": (0, 0, 1)}

    def __init__(self, planes, cells, zone, patch, types):
        self.planes, self.cells, self.zone, self.patch, self.types = planes, cells, zone, patch, types

    def _blocks(self):
        for k in range(len(self.cells[2])):
            for j in range(len(self.cells[1])):
                for i in range(len(self.cells[0])):
                    z = self.zone(i, j, k)
                    if z:
                        yield i, j, k, z

    def counts(self):
        out = {}
        for i, j, k, z in self._blocks():
            out[z] = out.get(z, 0) + self.cells[0][i][0] * self.cells[1][j][0] * self.cells[2][k][0]
        return out

    def write(self, path):
        px, py, pz = self.planes
        mx, my = len(px), len(py)

        def vid(i, j, k):
            return i + mx * (j + my * k)

        verts = "\n".join(f"    ({x:.9g} {y:.9g} {z:.9g})" for z in pz for y in py for x in px)
        hexes, faces = [], {}
        solid = {(i, j, k) for i, j, k, _ in self._blocks()}
        for i, j, k, z in self._blocks():
            v = [vid(i + a, j + b, k + c) for c in (0, 1) for a, b in ((0, 0), (1, 0), (1, 1), (0, 1))]
            n = (self.cells[0][i], self.cells[1][j], self.cells[2][k])
            hexes.append(f"    hex ({' '.join(map(str, v))}) {z} ({' '.join(str(a[0]) for a in n)}) "
                         f"simpleGrading ({' '.join(str(a[1]) for a in n)})")
            for side, ids in self.SIDES.items():
                d = self.STEP[side]
                if (i + d[0], j + d[1], k + d[2]) not in solid:
                    faces.setdefault(self.patch(i, j, k, side), []).append(
                        "(" + " ".join(str(v[a]) for a in ids) + ")")
        patches = "\n".join(
            f"    {n}\n    {{\n        type {self.types.get(n, 'patch')};\n        faces ({' '.join(f)});\n    }}"
            for n, f in faces.items())
        write(path, "scale 1;\nvertices\n(\n" + verts + "\n);\nblocks\n(\n" + "\n".join(hexes)
              + "\n);\nedges ();\nboundary\n(\n" + patches + "\n);\n")


def two_sided(ratio):
    """Half the cells to each end, middle cell ``ratio`` times the end cell."""
    return f"((0.5 0.5 {ratio}) (0.5 0.5 {1.0 / ratio:.9g}))"


def foam(cmd, case, log, check=True):
    """Run one OpenFOAM command in ``case`` and return its wall time in seconds."""
    t = time.time()
    script = f'source "{BASHRC}" && {cmd}'
    with open(Path(case) / log, "w", encoding="utf-8") as fh:
        rc = subprocess.run(["bash", "--norc", "-c", script], cwd=case, stdout=fh,
                            stderr=subprocess.STDOUT).returncode
    if rc and check:
        tail = "\n".join((Path(case) / log).read_text(encoding="utf-8", errors="replace").splitlines()[-30:])
        raise SystemExit(f"{cmd} failed ({rc}) in {case}:\n{tail}")
    return time.time() - t


def _internal(path):
    """Internal field of a binary (native double, 32-bit label) or ASCII OpenFOAM file, or None if uniform."""
    data = Path(path).read_bytes()
    m = re.search(rb"internalField\s+nonuniform\s+List<(scalar|vector)>\s*(\d+)\s*\(", data)
    if not m:
        return None
    comp, n = (3 if m.group(1) == b"vector" else 1), int(m.group(2))
    if re.search(rb"format\s+binary", data[:m.start()]):
        a = np.frombuffer(data, "<f8", n * comp, m.end())
    else:
        body = data[m.end():data.index(b"\n)", m.end())]
        a = np.array(re.sub(rb"[()]", b" ", body).split(), float)
    return a.reshape(n, comp)


def map_fields(case, source, np_, regions, scale=None):
    """Give ``case`` (meshed, not decomposed) the nearest-cell values of the last fields of ``source``.

    ``scale`` maps a field name to (factor, old zero, new zero), for a source at another flow.

    A search tree over the cell centres: seconds, where mapFields and mapFieldsPar
    took over eight minutes for 1.2 million cells.
    """
    from scipy.spatial import cKDTree

    t0, case, source = time.time(), Path(case), Path(source)
    last = max((float(d.name), d.name) for d in (source / "processor0").iterdir() if _isnum(d.name))[1]
    for r in regions:
        foam(f"mpirun --bind-to none -np {np_} postProcess -func writeCellCentres -region {r} -latestTime -parallel",
             source, f"log.centres.{r}")
        foam(f"postProcess -func writeCellCentres -region {r} -time 0", case, f"log.centres.{r}")
        src = [source / f"processor{i}" / last / r for i in range(np_)]
        idx = cKDTree(np.vstack([_internal(d / "C") for d in src])).query(_internal(case / "0" / r / "C"), workers=1)[1]
        for f in sorted((case / "0" / r).iterdir()):
            if f.name in ("C", "Cx", "Cy", "Cz"):
                f.unlink()
                continue
            parts = [_internal(d / f.name) for d in src if (d / f.name).exists()]
            if len(parts) != np_ or any(q is None for q in parts):
                continue
            factor, old, new = (scale or {}).get(f.name, (1.0, 0.0, 0.0))
            v = new + factor * (np.vstack(parts)[idx] - old)
            kind = "vector" if v.shape[1] == 3 else "scalar"
            rows = "\n".join("(%.9g %.9g %.9g)" % tuple(x) for x in v) if kind == "vector" else "\n".join(
                "%.9g" % x for x in v[:, 0])
            txt = f.read_text(encoding="utf-8")
            ref = re.search(r"internalField\s+(uniform[^;]*);", txt).group(1)
            txt = txt.replace("$internalField", ref)           # patches keep the uniform value
            f.write_text(re.sub(r"internalField\s+uniform[^;]*;",
                                lambda _: f"internalField nonuniform List<{kind}>\n{len(v)}\n(\n{rows}\n)\n;", txt, count=1), encoding="utf-8")
    print(f"fields mapped from {source.name} in {time.time() - t0:.0f} s", flush=True)


def partition_md5(case, regions):
    """Checksum of the stored cell-to-rank map: equal means the same partition."""
    h = hashlib.md5()
    for r in regions:
        for p in sorted(Path(case).glob(f"processor*/constant/{r}/polyMesh/cellProcAddressing"),
                        key=lambda q: int(re.search(r"processor(\d+)", str(q)).group(1))):
            data = p.read_bytes()
            h.update(data[data.index(b"}") + 1:])
    return h.hexdigest()


def execute(case, regions, np, solver, mesh_cmds, after_mesh=None):
    """Mesh, decompose and solve; write manifest.json."""
    case = Path(case)
    wall = {}
    for n, cmd in enumerate(mesh_cmds):
        wall[cmd.split()[0] + (f" {n}" if n else "")] = foam(cmd, case, f"log.mesh{n}")
    if after_mesh:
        after_mesh(case)
    cells = {}
    for r in regions:
        foam(f"checkMesh -region {r} -constant", case, f"log.checkMesh.{r}")
        txt = (case / f"log.checkMesh.{r}").read_text(encoding="utf-8")
        cells[r] = int(re.search(r"^\s*cells:\s+(\d+)", txt, re.M).group(1))
        if "Mesh OK" not in txt:
            print(f"note: checkMesh {r}: " + "; ".join(x.strip() for x in txt.splitlines() if "***" in x))
    if np > 1:
        wall["decomposePar"] = foam("decomposePar -allRegions -force", case, "log.decomposePar")
    run = f"mpirun --bind-to none -np {np} {solver} -parallel" if np > 1 else solver
    wall["solver"] = foam(run, case, "log.solver", check=False)
    log = (case / "log.solver").read_text(encoding="utf-8", errors="replace")
    steps = len(re.findall(r"^Time = ", log, re.M))
    manifest = {
        "solver": solver, "openfoam_build": re.search(r"^Build\s*:\s*(.*)$", log, re.M).group(1).strip(),
        "cpu": next((x.split(":", 1)[1].strip() for x in Path("/proc/cpuinfo").read_text(encoding="utf-8").splitlines()
                     if x.startswith("model name")), "unknown"),
        "ranks": np, "partition": "hierarchical" if np > 1 else "none (serial)",
        "partition_md5": partition_md5(case, regions) if np > 1 else None,
        "cells": cells, "cells_total": sum(cells.values()), "steps": steps,
        "finished": bool(re.search(r"^(End|Finalising parallel run)", log, re.M)) and "FOAM FATAL" not in log,
        "wall_s": {k: round(v, 1) for k, v in wall.items()},
        "us_per_cell_step": round(1e6 * wall["solver"] / max(steps, 1) / sum(cells.values()), 3),
        "machine_state": "shared with other work during the run; rates are upper bounds",
    }
    (case / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    return manifest


def table(path):
    """Rows of a function-object .dat file as lists of floats (vectors flattened)."""
    rows = []
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if line.strip() and not line.startswith("#"):
            rows.append([float(x) for x in re.sub(r"[()]", " ", line).split() if _isnum(x)])
    return rows


def _isnum(x):
    try:
        float(x)
        return True
    except ValueError:
        return False
