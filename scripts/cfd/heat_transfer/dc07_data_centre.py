"""DC-07: air-cooled data centre (Kuzay et al. 2022), rack-rear temperatures on three grids.

Rung 7 of the thermal-enclosure validation ladder. The authors' OpenFOAM 8 case
(Zenodo 7035829) holds a snappyHexMesh grid whose generator is not published, so
this script reads their mesh once, keeps its geometry (fluid region, server and
door zones, wall surfaces) and rebuilds it on three uniform Cartesian grids that
form a refinement family. Each grid runs buoyantSimpleFoam (OpenFOAM v2606,
k-omega SST, the authors' boundary conditions) and is compared with the 2-hour
means of the twelve rack-3 rear sensors.

usage: dc07_data_centre.py fetch    --root DIR
       dc07_data_centre.py geometry --root DIR          (reads the authors' mesh)
       dc07_data_centre.py mesh     --root DIR --grid coarse|medium|fine
       dc07_data_centre.py run      --root DIR --grid G [--variant table1|authors_file]
       dc07_data_centre.py reduce   --root DIR
       dc07_data_centre.py recompare --root DIR         (comparison from the stored results.json; needs data.tar.xz only)

The raw downloads, meshes and fields stay under ``--root``; only the reduced
results in ``docs/domains/cfd/runs/dc-07-data-centre`` are kept in git.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import json
import math
import numbers
import os
import re
import shutil
import sys
import tarfile
import tempfile
import urllib.request
from datetime import date, datetime
from pathlib import Path

import htlib as ht
import numpy as np
import yaml

DOC = ht.RUNS_DOC / "dc-07-data-centre"
CASE_REL = "experimental/retrofittedDesign/case"
SENSOR_FILE = "data/retrofittedDesign/netbotz_sensor_values_door_closed_temperature.txt"
COOLER_LOG = "data/retrofittedDesign/inrow_cooler_sensor_door_closed.txt"
PUBLISHED = "data/Plots/retrofittedDesign/exhaust_temp.csv"   # same file under previousDesign
AUTHORS_LINE = "data/Plots/retrofittedDesign/data.csv"
WALLS = ".*"          # every patch but the two cooler openings, which are named explicitly
ZONE_TRIM = 0.002     # m
LINE_N = 198          # probes along the measurement line, 10 mm apart from z0
TOOL_ID = "dc07_data_centre"   # written into every case_setup.json; checked before a case is replaced
RUNS = ("table1-coarse", "table1-medium", "table1-fine", "authors_file-medium", "authors_file-authors")
CASE_YAML = DOC / "case.yaml"  # benchmark iteration counts are read from here, never from a smoke override
PROBE_EVERY = 10               # probes write every 10 iterations
NO_READING_C = 1e3             # |value| above this (deg C or K) is no reading: a probe outside every cell writes -VGREAT
SUPPLY_TOL_K = 1e-6            # the run's 0/T supply may differ from the configured one by text rounding only


def load() -> dict:
    return yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))


def benchmark_iterations() -> dict:
    """Iterations per grid of the benchmark runs, from the committed case.yaml."""
    return yaml.safe_load(CASE_YAML.read_text(encoding="utf-8"))["iterations"]


def run_problems(runs: dict) -> list[str]:
    """Why ``runs`` cannot be published: a missing name, a record of another variant or grid under the
    name, or a manifest whose iterations differ from the benchmark count (a smoke run) or whose cells
    differ from the record. Empty when all five runs are the benchmark runs."""
    bench = benchmark_iterations()
    problems = []
    for name in RUNS:
        rec = runs.get(name)
        if rec is None:
            problems.append(f"{name}: missing")
            continue
        variant, grid = name.split("-", 1)
        if (rec.get("variant"), rec.get("grid")) != (variant, grid):
            problems.append(f"{name}: holds {rec.get('variant')}-{rec.get('grid')}")
            continue
        man = rec.get("manifest", {})
        if man.get("iterations") != bench[grid]:
            problems.append(f"{name}: {man.get('iterations')} iterations, benchmark {bench[grid]}")
        if man.get("cells") != rec.get("cells"):
            problems.append(f"{name}: manifest cells {man.get('cells')}, record {rec.get('cells')}")
        for key, n in (("sensor_c", 12), ("sensor_half_range_k", 12), ("sensor_drift_k", 12), ("line_c", LINE_N)):
            got = rec.get(key)
            if not isinstance(got, list) or len(got) != n:
                problems.append(f"{name}: {key} holds {len(got) if isinstance(got, list) else got!r} values, need {n}")
                continue
            bad = [i for i, v in enumerate(got) if not (v is None and key == "line_c") and not _reading(v)]
            if bad:                        # only a line point may be null (outside the mesh); sensors never
                problems.append(f"{name}: {key} has no finite reading at index {bad}")
    return problems


def _reading(v) -> bool:
    """A finite number within NO_READING_C: not null, NaN, infinite or the probes' -VGREAT fill."""
    return isinstance(v, (int, float)) and not isinstance(v, bool) and math.isfinite(v) and abs(v) <= NO_READING_C


# ------------------------------------------------------------------ data ---
def fetch(root: Path, cfg: dict) -> None:
    ref = root / "ref"
    ref.mkdir(parents=True, exist_ok=True)
    for name, spec in cfg["reference"]["files"].items():
        path = ref / name
        if not path.is_file():
            urllib.request.urlretrieve(spec["url"], path)  # noqa: S310 - fixed https address from case.yaml
        digest = hashlib.md5(path.read_bytes()).hexdigest()  # noqa: S324 - Zenodo publishes md5
        if digest != spec["md5"]:
            raise RuntimeError(f"{name}: md5 {digest}, expected {spec['md5']}")
        with tarfile.open(path) as tar:
            tar.extractall(ref, filter="data")


def sensor_log(path: Path) -> dict:
    """2-hour record of the rack-3 rear sensors: unit -> mean, standard deviation, samples."""
    rows = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.startswith("{"):
            (stamp, values), = ast.literal_eval(line).items()
            rows.append((stamp, {int(re.search(r"(\d+)U", k).group(1)): v
                                 for item in values for k, v in item.items() if "Cabin" in k}))
    units = sorted(rows[0][1])
    data = np.array([[r[1][u] for u in units] for r in rows])
    stamps = [r[0] for r in rows]
    return {"start": min(stamps, key=_when), "end": max(stamps, key=_when), "samples": len(rows),
            "unit": units, "mean_c": data.mean(0).tolist(), "std_c": data.std(0, ddof=1).tolist()}


COOLER_TAGS = {"supply_c": "SupplyAirTemp", "return_c": "ReturnAirTemp", "flow_metric": "GroupStatusAirFlowMetric",
               "cool_output": "CoolOutput"}


def _when(stamp) -> datetime:
    """The log stamp as a date and time, so a window runs from the earliest to the latest reading in any order.

    A date alone is refused: ``datetime.fromisoformat`` would read it as midnight and time a span that the log
    never recorded. An explicit ``00:00:00`` is a time and is accepted.
    """
    text = str(stamp)
    try:
        date.fromisoformat(text)
    except ValueError:
        pass
    else:
        raise ValueError(f"log stamp {stamp!r} has a date but no time")
    try:
        return datetime.fromisoformat(text)
    except ValueError:
        raise ValueError(f"log stamp {stamp!r} is not a date and time") from None


def _finite(v) -> bool:
    """A finite real reading (Python or NumPy number); a flag, text, NaN or infinity is no reading."""
    return isinstance(v, numbers.Real) and not isinstance(v, (bool, np.bool_)) and math.isfinite(v)


def cooler_means(records) -> dict:
    """Mean of each cooler metric over ``(stamp, {key: value})`` records, with the window each mean covers.

    ``windows[metric]`` holds the earliest and latest stamp (by date and time, whatever the record order) and the
    number of stamps with a finite reading of that metric; a stamp missing the metric does not count toward it. The top-level start, end and samples are
    given only when every reported metric covers the same stamps, so one window never stands for means taken
    over different readings.
    """
    vals: dict[str, list[float]] = {k: [] for k in COOLER_TAGS}
    seen: dict[str, list[str]] = {k: [] for k in COOLER_TAGS}
    for stamp, flat in records:
        for out, tag in COOLER_TAGS.items():
            got = [float(v) for k, v in flat.items() if tag in k and _finite(v)]
            if got:
                vals[out] += got
                seen[out].append(stamp)
    res: dict = {k: float(np.mean(v)) for k, v in vals.items() if v}
    seen = {k: sorted(s, key=_when) for k, s in seen.items() if s}
    res["windows"] = {k: {"start": s[0], "end": s[-1], "samples": len(s)} for k, s in seen.items()}
    stamp_sets = {tuple(s) for s in seen.values()}
    if len(stamp_sets) == 1:       # one shared window: every mean holds the same stamps
        s = stamp_sets.pop()
        res.update(start=s[0], end=s[-1], samples=len(s))
    return res


def cooler_log(path: Path) -> dict:
    records = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.startswith("{"):
            (stamp, values), = ast.literal_eval(line).items()
            records.append((stamp, {k: v for item in values for k, v in item.items()}))
    return cooler_means(records)


def measured_window(meas: dict) -> str:
    """'<span> mean (<n> samples, <start> to <end>)' from the log's own time stamps, never a fixed label."""
    n = int(meas.get("samples", 0))
    try:
        t0, t1 = (_when(meas[k]) for k in ("start", "end"))
    except (KeyError, ValueError):
        return f"mean over an unrecorded window ({n} samples)"
    sec = (t1 - t0).total_seconds()
    span = f"{sec / 3600:g} h" if sec >= 3600 else f"{sec / 60:g} min" if sec >= 60 else f"{sec:g} s"
    return f"{span} mean ({n} samples, {meas['start']} to {meas['end']})"


# -------------------------------------------------------------- geometry ---
def _internal(path: Path, vector: bool) -> np.ndarray:
    text = path.read_text(encoding="utf-8")
    m = re.search(r"internalField\s+nonuniform List<\w+>\s*\n(\d+)\n\(", text)
    body = text[m.end(): text.index("\n)\n", m.end())]
    arr = np.array(re.sub(r"[()]", " ", body).split(), dtype=float)
    return arr.reshape(-1, 3) if vector else arr


def _boundary(mesh: Path) -> list[tuple[str, str, int, int]]:
    text = (mesh / "boundary").read_text(encoding="utf-8")
    return [(n, t, int(a), int(b)) for n, t, a, b in re.findall(
        r"\n    (\w+)\n    \{[^}]*?type\s+(\w+);[^}]*?nFaces\s+(\d+);\s*startFace\s+(\d+);", text)]


def boundary_faces(mesh: Path) -> dict:
    """Centre, area vector and patch index of every boundary face of an ASCII polyMesh."""
    patches = _boundary(mesh)
    start = min(p[3] for p in patches)
    end = max(p[3] + p[2] for p in patches)
    text = (mesh / "points").read_text(encoding="utf-8")
    m = re.search(r"\n(\d+)\n\(", text)
    pts = np.array(re.sub(r"[()]", " ", text[m.end(): text.index("\n)\n", m.end())]).split(), dtype=float)
    pts = pts.reshape(-1, 3)
    cen, area = [], []
    with open(mesh / "faces", encoding="utf-8") as fh:
        k = -1
        for line in fh:
            if k < 0:
                k = 0 if line.strip() == "(" else -1
                continue
            if k >= end:
                break
            if k >= start:
                q = pts[np.array(line[line.index("(") + 1: line.index(")")].split(), dtype=np.int64)]
                c = q.mean(0)
                s = sum(np.cross(q[j] - c, q[(j + 1) % len(q)] - c) for j in range(len(q)))
                cen.append(c)
                area.append(0.5 * s)
            k += 1
    pid = np.zeros(end - start, dtype=np.int64)
    for j, (_, _, n, s0) in enumerate(patches):
        pid[s0 - start: s0 - start + n] = j
    return {"cen": np.array(cen), "area": np.array(area), "pid": pid,
            "names": np.array([p[0] for p in patches])}


def cell_zones(mesh: Path) -> dict[str, np.ndarray]:
    text = (mesh / "cellZones").read_text(encoding="utf-8")
    out = {}
    for m in re.finditer(r"\n(\w+)\n\{\n\s*type cellZone;\ncellLabels\s+List<label>\s*\n(\d+)\n\(", text):
        lab = np.array(text[m.end(): text.index(")", m.end())].split(), dtype=np.int64)
        if len(lab) != int(m.group(2)):
            raise ValueError(m.group(1))
        out[m.group(1)] = lab
    return out


def fv_options(path: Path) -> dict:
    """Zone -> porosity (d, f), heat (W/m3, specific) and fixed velocity from the authors' fvOptionsInclude."""
    out: dict[str, dict] = {}
    for m in re.finditer(r"\n(\w+)\n\{(.*?)\n\}", path.read_text(encoding="utf-8"), re.S):
        body = m.group(2)
        rec = out.setdefault(re.search(r"cellZone\s+(\w+);", body).group(1), {})
        if "explicitPorositySource" in body:
            rec["d"] = [float(x) for x in re.search(r"\bd\s+\(([^)]*)\)", body).group(1).split()]
            rec["f"] = [float(x) for x in re.search(r"\bf\s+\(([^)]*)\)", body).group(1).split()]
        elif "semiImplicitSource" in body:
            rec["heat_w_m3"] = float(re.search(r"explicit\s+([-\d.eE+]+)", body).group(1))
        elif "FixedValueConstraint" in body:
            rec["u"] = [float(x) for x in re.search(r"U\s+\(([^)]*)\)", body).group(1).split()]
    return out


def geometry(root: Path, cfg: dict) -> None:
    """Read the authors' mesh once: cell centres and volumes, wall faces, zones -> root/geometry.npz.

    OpenFOAM runs in a fresh temporary case under ``root`` that is removed afterwards, so no existing
    directory is ever reused or written into; the mesh link always points at the extracted archive.
    """
    src = root / "ref" / CASE_REL
    for need in ("constant/polyMesh", "system/fvSchemes", "system/fvSolution"):
        if not (src / need).exists():
            raise FileNotFoundError(f"{src / need} missing: run the fetch step first")
    with tempfile.TemporaryDirectory(prefix="authors-mesh-", dir=root) as tmp:
        case = Path(tmp)
        (case / "constant").mkdir()
        (case / "system").mkdir()
        link = case / "constant/polyMesh"
        link.symlink_to((src / "constant/polyMesh").resolve())
        ht.write_dict(case / "system/controlDict", {"application": "buoyantSimpleFoam", "startFrom": "startTime",
                                                     "startTime": 0, "stopAt": "endTime", "endTime": 1,
                                                     "deltaT": 1, "writeControl": "timeStep", "writeInterval": 1})
        for name in ("fvSchemes", "fvSolution"):
            shutil.copy(src / "system" / name, case / "system" / name)
        env = ht.foam_env()
        ht.sh(case, env, "checkMesh", ["checkMesh", "-constant"])
        ht.sh(case, env, "centres", ["postProcess", "-constant", "-func", "writeCellCentres"])
        ht.sh(case, env, "volumes", ["postProcess", "-constant", "-func", "writeCellVolumes"])
        C = _internal(case / "constant/C", True)
        V = _internal(case / "constant/V", False)
        quality = ht.mesh_quality(case / "log.checkMesh")
    link = src / "constant/polyMesh"
    bf = boundary_faces(link)
    zones = cell_zones(link)
    np.savez(root / "geometry.npz", C=C, V=V, **{f"bf_{k}": v for k, v in bf.items()},
             zone_names=np.array(list(zones)), **{f"zone_{k}": v for k, v in zones.items()})
    h = np.cbrt(V)
    summary = {"cells": len(V), "fluid_volume_m3": float(V.sum()),
               "bbox_m": [bf["cen"].min(0).round(4).tolist(), bf["cen"].max(0).round(4).tolist()],
               "boundary_faces": len(bf["pid"]), "zones": {}}
    for name, lab in zones.items():
        c, hh = C[lab], h[lab][:, None] / 2
        summary["zones"][name] = {"cells": len(lab), "volume_m3": float(V[lab].sum()),
                                  "lo": (c - hh).min(0).round(4).tolist(), "hi": (c + hh).max(0).round(4).tolist()}
    summary["checkMesh"] = quality
    ht.write_json(DOC / "authors_mesh.json", summary)


# ------------------------------------------------------------------ grid ---
def spacing(cfg: dict, grid: str) -> tuple[float, float]:
    hz = cfg["grid"]["rack_unit_m"] / cfg["grid"]["levels"][grid]
    return cfg["grid"]["aspect_xy"] * hz, hz


def lattice(cfg: dict, grid: str, lo: np.ndarray, hi: np.ndarray) -> tuple[np.ndarray, list[int], np.ndarray]:
    """Origin, cell counts and spacing of the Cartesian grid that covers [lo, hi]."""
    hxy, hz = spacing(cfg, grid)
    nx, ny = (max(1, round((hi[a] - lo[a]) / hxy)) for a in (0, 1))
    za = cfg["grid"]["z_anchor_m"]
    z0 = za - math.ceil((za - lo[2]) / hz - 1e-9) * hz
    nz = math.ceil((hi[2] - z0) / hz - 1e-9)
    origin = np.array([lo[0], lo[1], z0])
    h = np.array([(hi[0] - lo[0]) / nx, (hi[1] - lo[1]) / ny, hz])
    return origin, [nx, ny, nz], h


def inside(points: np.ndarray, C: np.ndarray, V: np.ndarray, k: int = 64, chunk: int = 100_000) -> np.ndarray:
    """True where a point lies inside one of the authors' cells (snappyHexMesh cells are near-cubic hexes).

    The containing cell can be large next to refined small cells, so many neighbours are tested.
    """
    from scipy.spatial import cKDTree

    half = 0.5 * np.cbrt(V) * 1.25      # snapped cells are not cubes: allow 25 %
    tree = cKDTree(C)
    out = np.zeros(len(points), bool)
    for s in range(0, len(points), chunk):
        p = points[s: s + chunk]
        _, idx = tree.query(p, k=k, workers=-1)
        gap = np.abs(p[:, None, :] - C[idx]).max(2)
        out[s: s + chunk] = (gap <= half[idx]).any(1)
    return out


def zone_cells(centres: np.ndarray, fluid: np.ndarray, boxes: dict[str, tuple]) -> dict[str, np.ndarray]:
    """Cells whose centre is in a zone box; a cell in two boxes goes to the box it is deepest in."""
    depth = np.full((len(centres), len(boxes)), -np.inf)
    names = list(boxes)
    for j, name in enumerate(names):
        lo, hi = (np.array(b) for b in boxes[name])
        d = np.minimum(centres - lo, hi - centres).min(1)
        depth[:, j] = np.where((d >= 0) & fluid, d, -np.inf)
    best = depth.argmax(1)
    has = np.isfinite(depth.max(1))
    out = {name: np.flatnonzero(has & (best == j)) for j, name in enumerate(names)}
    for j, name in enumerate(names):                  # a zone thinner than one cell keeps its nearest layer
        if len(out[name]):
            continue
        lo, hi = (np.array(b) for b in boxes[name])
        mid = 0.5 * (lo + hi)
        gap = np.abs(centres - mid) - 0.5 * (hi - lo)
        score = np.where(fluid, np.clip(gap, 0, None).max(1), np.inf)
        out[name] = np.flatnonzero(score <= score.min() + 1e-9)
        for other in names:
            if other != name:
                out[other] = np.setdiff1d(out[other], out[name])
    return out


def write_set(path: Path, kind: str, labels: np.ndarray) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    head = f'FoamFile\n{{\n    version 2.0;\n    format ascii;\n    class {kind};\n    object {path.name};\n}}\n\n'
    path.write_text(head + f"{len(labels)}\n(\n" + "\n".join(map(str, labels)) + "\n)\n", encoding="utf-8")


def read_labels(path: Path) -> np.ndarray:
    text = path.read_text(encoding="utf-8")
    m = re.search(r"\n(\d+)\s*\n\(", text)
    return np.array(text[m.end(): text.index(")", m.end())].split(), dtype=np.int64)


def mark_baffles(geo: dict, origin: np.ndarray, n: list[int], h: np.ndarray) -> list[np.ndarray]:
    """Per axis a, a boolean array over grid planes 1..n_a-1: True where the authors' walls cover the face."""
    names = geo["bf_names"]
    keep = ~np.isin(names[geo["bf_pid"]], ["inrowInlet", "inrowOutlet"])
    cen, area = geo["bf_cen"][keep], geo["bf_area"][keep]
    mag = np.linalg.norm(area, axis=1)
    out = []
    for a in range(3):
        b, c = [x for x in range(3) if x != a]
        sel = np.abs(area[:, a]) > 0.95 * mag
        plane = np.rint((cen[sel, a] - origin[a]) / h[a]).astype(int)
        ib = np.floor((cen[sel, b] - origin[b]) / h[b]).astype(int)
        ic = np.floor((cen[sel, c] - origin[c]) / h[c]).astype(int)
        ok = (plane >= 1) & (plane <= n[a] - 1) & (ib >= 0) & (ib < n[b]) & (ic >= 0) & (ic < n[c])
        sign = area[sel, a][ok] > 0
        cover = np.zeros((2, n[a] + 1, n[b], n[c]))
        np.add.at(cover, (sign.astype(int), plane[ok], ib[ok], ic[ok]), mag[sel][ok])
        out.append(cover.max(0) >= 0.5 * h[b] * h[c])
    return out


MESH_MARK = ".dc07_mesh"   # written first into every mesh directory this script creates


def claim_mesh_dir(case: Path) -> None:
    """Make ``case`` an empty mesh directory owned by this script.

    An existing directory is replaced only if it carries the marker; anything else under that name
    (a user's files, another tool's mesh) is left alone and the build stops.
    """
    if case.exists() or case.is_symlink():
        if case.is_symlink() or not (case / MESH_MARK).is_file():
            raise RuntimeError(f"{case} exists and was not written by this script; move it away first")
        shutil.rmtree(case)
    (case / "system").mkdir(parents=True)
    (case / MESH_MARK).write_text("mesh directory written by dc07_data_centre.py build_mesh\n", encoding="utf-8")


def build_mesh(root: Path, cfg: dict, grid: str) -> dict:
    case = root / f"mesh-{grid}"
    claim_mesh_dir(case)          # before any other work, so an unowned directory is never touched
    geo = dict(np.load(root / "geometry.npz"))
    summary = json.loads((DOC / "authors_mesh.json").read_text(encoding="utf-8"))
    lo, hi = (np.array(v) for v in summary["bbox_m"])
    origin, n, h = lattice(cfg, grid, lo, hi)
    top = origin + h * n
    verts = [[origin[0] if i in (0, 3, 4, 7) else top[0], origin[1] if i in (0, 1, 4, 5) else top[1],
              origin[2] if i < 4 else top[2]] for i in range(8)]
    hexes = "(\n    hex (0 1 2 3 4 5 6 7) (%d %d %d) simpleGrading (1 1 1)\n)" % tuple(n)
    walls = "((0 4 7 3) (1 2 6 5) (0 1 5 4) (3 7 6 2) (0 3 2 1) (4 5 6 7))"
    text = ("FoamFile { version 2.0; format ascii; class dictionary; object blockMeshDict; }\n"
            "scale 1;\nvertices (" + " ".join("(%.6f %.6f %.6f)" % tuple(v) for v in verts) + ");\n"
            f"blocks {hexes};\nedges ();\nboundary\n(\n    walls {{ type wall; faces {walls}; }}\n"
            "    solids { type wall; faces (); }\n);\n")
    (case / "system/blockMeshDict").write_text(text, encoding="utf-8")
    ht.write_dict(case / "system/controlDict", {"application": "buoyantSimpleFoam", "startFrom": "startTime",
                                                 "startTime": 0, "stopAt": "endTime", "endTime": 1, "deltaT": 1,
                                                 "writeControl": "timeStep", "writeInterval": 1})
    ht.write_dict(case / "system/fvSchemes", {"ddtSchemes": {"default": "steadyState"},
                                               "gradSchemes": {"default": "Gauss linear"},
                                               "divSchemes": {"default": "none"},
                                               "laplacianSchemes": {"default": "Gauss linear corrected"},
                                               "interpolationSchemes": {"default": "linear"},
                                               "snGradSchemes": {"default": "corrected"}})
    ht.write_dict(case / "system/fvSolution", {})
    env = ht.foam_env()
    ht.sh(case, env, "blockMesh", ["blockMesh"])
    nx, ny, nz = n
    ii, jj, kk = np.meshgrid(np.arange(nx), np.arange(ny), np.arange(nz), indexing="ij")
    ijk = np.stack([ii.ravel("F"), jj.ravel("F"), kk.ravel("F")], 1)        # label = i + nx (j + ny k)
    centres = origin + (ijk + 0.5) * h
    fluid = inside(centres, geo["C"], geo["V"])
    # baffles on internal faces between two fluid cells
    mesh = case / "constant/polyMesh"
    nb = read_labels(mesh / "neighbour")
    own = read_labels(mesh / "owner")[: len(nb)]
    step = nb - own
    axis = np.select([step == 1, step == nx, step == nx * ny], [0, 1, 2], -1)
    if (axis < 0).any():
        raise RuntimeError("blockMesh cell numbering is not i + nx (j + ny k)")
    cover = mark_baffles(geo, origin, n, h)
    q = ijk[nb]
    hit = np.zeros(len(nb), bool)
    for a in range(3):
        m = axis == a
        b, c = [x for x in range(3) if x != a]
        hit[m] = cover[a][q[m, a], q[m, b], q[m, c]]
    hit &= fluid[own] & fluid[nb]
    # keep the fluid region connected to the cooler; pockets sealed by the walls would leave p_rgh singular
    from scipy.sparse import coo_matrix
    from scipy.sparse.csgraph import connected_components

    link = fluid[own] & fluid[nb] & ~hit
    graph = coo_matrix((np.ones(link.sum()), (own[link], nb[link])), shape=(len(fluid), len(fluid)))
    _, comp = connected_components(graph, directed=False)
    main = np.bincount(comp[fluid]).argmax()
    sealed = fluid & (comp != main)
    fluid &= comp == main
    hit &= fluid[own] & fluid[nb]
    auth = summary["zones"]
    # the box from cell centres +- half a cell overshoots the zone by up to a millimetre or two
    boxes = {z: (np.array(auth[z]["lo"]) + ZONE_TRIM, np.array(auth[z]["hi"]) - ZONE_TRIM) for z in auth}
    zones = zone_cells(centres, fluid, boxes)
    sets = mesh / "sets"
    write_set(sets / "baffleFaces", "faceSet", np.flatnonzero(hit))
    actions = []
    for z, lab in zones.items():
        write_set(sets / f"{z}Set", "cellSet", lab)
        actions.append({"name": z, "type": "cellZoneSet", "action": "new", "source": "setToCellZone",
                        "set": f"{z}Set"})
    actions.append({"name": "baffleZone", "type": "faceZoneSet", "action": "new", "source": "setToFaceZone",
                    "faceSet": "baffleFaces"})
    _topo(case, env, actions, "zones")
    ht.write_dict(case / "system/createBafflesDict", {"internalFacesOnly": True, "baffles": {"walls": {
        "type": "faceZone", "zoneName": "baffleZone",
        "patches": {"owner": {"name": "baffles", "type": "wall"}, "neighbour": {"name": "baffles", "type": "wall"}}}}})
    ht.sh(case, env, "createBaffles", ["createBaffles", "-overwrite"])
    write_set(sets / "fluid", "cellSet", np.flatnonzero(fluid))     # createBaffles clears the sets; cells keep labels
    ht.sh(case, env, "subsetMesh", ["subsetMesh", "fluid", "-patch", "solids", "-overwrite"])
    wall_type(mesh / "boundary", "solids")
    # cooler return (inrowInlet, outward normal +y) and supply (inrowOutlet, outward normal -y)
    faces = []
    for patch, normal in (("inrowInlet", "(0 1 0)"), ("inrowOutlet", "(0 -1 0)")):
        sel = geo["bf_pid"] == list(geo["bf_names"]).index(patch)
        plo, phi = geo["bf_cen"][sel].min(0), geo["bf_cen"][sel].max(0)
        y = origin[1] + h[1] * round((plo[1] - origin[1]) / h[1])
        box = f"({plo[0] - h[0] / 2:.5f} {y - h[1] / 2:.5f} {plo[2] - h[2] / 2:.5f}) " \
              f"({phi[0] + h[0] / 2:.5f} {y + h[1] / 2:.5f} {phi[2] + h[2] / 2:.5f})"
        faces += [{"name": f"{patch}Faces", "type": "faceSet", "action": "new", "source": "patchToFace",
                   "patch": "solids"},
                  {"name": f"{patch}Faces", "type": "faceSet", "action": "subset", "source": "boxToFace",
                   "box": box},
                  {"name": f"{patch}Faces", "type": "faceSet", "action": "subset", "source": "normalToFace",
                   "normal": normal, "cos": 0.9}]
    _topo(case, env, faces, "cooler")
    patches = "\n".join(f"    {{ name {p}; patchInfo {{ type patch; }} constructFrom set; set {p}Faces; }}"
                        for p in ("inrowInlet", "inrowOutlet"))
    (case / "system/createPatchDict").write_text(
        "FoamFile { version 2.0; format ascii; class dictionary; object createPatchDict; }\n"
        f"pointSync false;\npatches\n(\n{patches}\n);\n", encoding="utf-8")
    ht.sh(case, env, "createPatch", ["createPatch", "-overwrite"])
    ht.sh(case, env, "checkMesh", ["checkMesh", "-constant"])
    if "Mesh has 3 solution (non-empty) directions" not in (case / "log.checkMesh").read_text(encoding="utf-8"):
        raise RuntimeError("the mesh is not three-dimensional for OpenFOAM (an empty patch is left)")
    vol = np.prod(h)
    record = {"grid": grid, "spacing_m": h.round(6).tolist(), "lattice": n, "lattice_cells": int(np.prod(n)),
              "cells": ht.mesh_cells(case / "log.checkMesh"), "fluid_volume_m3": float(fluid.sum() * vol),
              "baffle_faces": int(hit.sum()), "sealed_cells_removed": int(sealed.sum()), "quality": ht.mesh_quality(case / "log.checkMesh"),
              "patches": _patch_faces(case / "log.checkMesh"),
              "zones": {z: {"cells": len(lab), "volume_m3": len(lab) * vol,
                            "depth_m": float(h[1] * len(np.unique(ijk[lab, 1]))) if len(lab) else 0.0}
                        for z, lab in zones.items()}}
    ht.write_json(case / "mesh.json", record)
    return record


def wall_type(boundary: Path, patch: str) -> None:
    """subsetMesh -patch makes the exposed faces an ``empty`` patch, which removes all three solution
    directions; turn it into a wall."""
    text = boundary.read_text(encoding="utf-8")
    pat = re.compile(r"(\n    %s\n    \{\n\s*type\s+)empty;(\s*\n\s*inGroups\s+)[^;]*;" % patch)
    new, n = pat.subn(r"\1wall;\2List<word> 1(wall);", text)
    if n != 1 and f"{patch}\n    {{\n        type            wall" not in text:
        raise RuntimeError(f"patch {patch} not found as empty in {boundary}")
    boundary.write_text(new, encoding="utf-8")


def _topo(case: Path, env: dict, actions: list[dict], tag: str) -> None:
    lines = ["FoamFile { version 2.0; format ascii; class dictionary; object topoSetDict; }", "actions", "("]
    for act in actions:
        lines.append("    { " + " ".join(f"{k} {v};" for k, v in act.items()) + " }")
    lines += [");", ""]
    (case / "system/topoSetDict").write_text("\n".join(lines), encoding="utf-8")
    ht.sh(case, env, f"topoSet.{tag}", ["topoSet"])


def _patch_faces(log: Path) -> dict:
    """Patch -> face count from the patch-topology table of checkMesh."""
    table = log.read_text(encoding="utf-8").split("Checking patch topology", 1)[1].split("\n\n", 1)[0]
    return {n: int(f) for n, f in re.findall(r"^\s+(\w+)\s+(\d+)\s+\d+\s", table, re.M)}


# ------------------------------------------------------------------ case ---
def sources(cfg: dict, variant: str, mesh: dict, auth: dict, opts: dict) -> tuple[dict, list[dict]]:
    """fvOptions body and the per-server record (zone, W, m3/s, fixed velocity)."""
    zones = mesh["zones"]
    auth_zones = auth["zones"]
    active: dict[str, tuple[float, float]] = {}
    if variant == "table1":
        for rack, row, _, watts, flow in cfg["table1"]:
            active[f"rack{rack}fr{row}CellZone"] = (float(watts), float(flow))
    else:
        for z, o in opts.items():
            if "heat_w_m3" in o:
                v = auth_zones[z]["volume_m3"]
                area = v / (auth_zones[z]["hi"][1] - auth_zones[z]["lo"][1])
                active[z] = (o["heat_w_m3"] * v, -o["u"][1] * area)
    template = opts["rack3fr37CellZone"]          # an idle 2U Dell server of rack 3 in the authors' file
    body: dict = {}
    record = []
    for z, o in opts.items():
        if z in active:
            continue
        # idle servers and rack doors keep the authors' coefficients; a server the authors ran but this
        # variant leaves idle takes the 2U template. Scaling by the volume ratio keeps the total drag.
        coeffs = o if "d" in o else template
        scale = auth_zones[z]["volume_m3"] / zones[z]["volume_m3"]
        body[z.replace("CellZone", "") + "Porosity"] = _porosity(z, coeffs, scale)
    for z, (watts, flow) in active.items():
        if not zones[z]["cells"]:
            raise RuntimeError(f"{z} has no cells")
        area = zones[z]["volume_m3"] / zones[z]["depth_m"]
        u = flow / area
        key = z.replace("CellZone", "")
        body[key + "Heat"] = {"type": "scalarSemiImplicitSource", "selectionMode": "cellZone", "cellZone": z,
                              "volumeMode": "absolute", "sources": {"h": {"explicit": watts, "implicit": 0.0}}}
        body[key + "Fan"] = {"type": "vectorFixedValueConstraint", "selectionMode": "cellZone", "cellZone": z,
                             "fieldValues": {"U": f"(0 {-u:.6g} 0)"}}
        record.append({"zone": z, "power_w": watts, "flow_m3_s": flow, "u_m_s": u,
                       "cells": zones[z]["cells"], "volume_m3": zones[z]["volume_m3"]})
    return body, record


def _porosity(zone: str, o: dict, scale: float) -> dict:
    d = " ".join(f"{x * scale:.8g}" for x in o["d"])
    f = " ".join(f"{x * scale:.8g}" for x in o["f"])
    return {"type": "explicitPorositySource", "explicitPorositySourceCoeffs": {
        "selectionMode": "cellZone", "cellZone": zone, "type": "DarcyForchheimer",
        "d": f"({d})", "f": f"({f})", "coordinateSystem": {"origin": "(0 0 0)", "rotation": "none"}}}


def probe_points(cfg: dict) -> list[str]:
    s = cfg["sensors"]
    pts = [f"({s['x_m']} {s['y_m']} {s['z0_m'] + z:.4f})" for z in s["Z_m"]]
    pts += [f"({s['x_m']} {s['y_m']} {s['z0_m'] + 0.01 * (i + 0.5):.4f})" for i in range(LINE_N)]
    return pts


def owns_case(case: Path, grid: str, variant: str) -> bool:
    """True only if ``case_setup.json`` is a DC-07 record for this grid and variant."""
    try:
        rec = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return False
    return (isinstance(rec, dict) and rec.get("tool") == TOOL_ID
            and rec.get("grid") == grid and rec.get("variant") == variant)


def setup(root: Path, cfg: dict, grid: str, variant: str) -> Path:
    case = root / f"{variant}-{grid}"
    if case.exists() and not owns_case(case, grid, variant):
        raise RuntimeError(f"{case} exists and is not a DC-07 {variant}-{grid} case; remove it by hand")
    auth = json.loads((DOC / "authors_mesh.json").read_text(encoding="utf-8"))
    if grid == "authors":          # mesh check: the authors' own snappyHexMesh grid and zones
        mesh_case = root / "ref" / CASE_REL
        mesh = {"cells": auth["cells"], "zones": {z: {"cells": v["cells"], "volume_m3": v["volume_m3"],
                                                      "depth_m": v["hi"][1] - v["lo"][1]}
                                                  for z, v in auth["zones"].items()}}
    else:
        mesh_case = root / f"mesh-{grid}"
        mesh = json.loads((mesh_case / "mesh.json").read_text(encoding="utf-8"))
    opts = fv_options(root / "ref" / CASE_REL / "constant/fvOptionsInclude")
    if case.exists():
        shutil.rmtree(case)
    (case / "constant").mkdir(parents=True)
    shutil.copytree(mesh_case / "constant/polyMesh", case / "constant/polyMesh",
                    ignore=shutil.ignore_patterns("sets"))
    air, cool, turb = cfg["air"], cfg["cooler"], cfg["turbulence"]
    ht.write_dict(case / "constant/thermophysicalProperties", {
        "thermoType": {"type": "heRhoThermo", "mixture": "pureMixture", "transport": "sutherland",
                       "thermo": "hConst", "equationOfState": "perfectGas", "specie": "specie",
                       "energy": "sensibleEnthalpy"},
        "mixture": {"specie": {"molWeight": air["mol_weight"]},
                    "thermodynamics": {"Cp": air["cp"], "Hf": 0.0},
                    "transport": {"As": air["sutherland_as"], "Ts": air["sutherland_ts"]}}})
    ht.write_dict(case / "constant/turbulenceProperties", {"simulationType": "RAS", "RAS": {
        "RASModel": "kOmegaSST", "turbulence": "on", "printCoeffs": "on"}})
    ht.write_dict(case / "constant/g", {"dimensions": "[0 1 -2 0 0 0 0]", "value": "(0 0 -9.81)"},
                  "uniformDimensionedVectorField")
    body, servers = sources(cfg, variant, mesh, auth, opts)
    ht.write_dict(case / "constant/fvOptions", body)
    p0, t0 = air["p_abs"], air["t0"]
    fields = {
        "U": ("vector", "[0 1 -1 0 0 0 0]", "uniform (0 0 0)", {
            WALLS: {"type": "noSlip"},
            "inrowInlet": {"type": "pressureInletOutletVelocity", "value": "uniform (0 0 0)"},
            "inrowOutlet": {"type": "flowRateInletVelocity", "volumetricFlowRate": cool["flow_m3_s"],
                            "value": "uniform (0 0 0)"}}),
        "T": ("scalar", "[0 0 0 1 0 0 0]", f"uniform {t0}", {
            WALLS: {"type": "zeroGradient"}, "inrowInlet": {"type": "zeroGradient"},
            "inrowOutlet": {"type": "fixedValue", "value": f"uniform {cool['supply_k']}"}}),
        "p_rgh": ("scalar", "[1 -1 -2 0 0 0 0]", f"uniform {p0}", {
            WALLS: {"type": "fixedFluxPressure", "value": f"uniform {p0}"},
            "inrowInlet": {"type": "fixedValue", "value": f"uniform {p0}"},
            "inrowOutlet": {"type": "fixedFluxPressure", "value": f"uniform {p0}"}}),
        "p": ("scalar", "[1 -1 -2 0 0 0 0]", f"uniform {p0}", {
            ".*": {"type": "calculated", "value": f"uniform {p0}"}}),
        "k": ("scalar", "[0 2 -2 0 0 0 0]", f"uniform {turb['k']}", {
            WALLS: {"type": "kqRWallFunction", "value": f"uniform {turb['k']}"},
            "inrowInlet": {"type": "inletOutlet", "inletValue": f"uniform {turb['k']}",
                           "value": f"uniform {turb['k']}"},
            "inrowOutlet": {"type": "turbulentIntensityKineticEnergyInlet",
                            "intensity": turb["supply_intensity"], "value": f"uniform {turb['k']}"}}),
        "omega": ("scalar", "[0 0 -1 0 0 0 0]", f"uniform {turb['omega']}", {
            WALLS: {"type": "omegaWallFunction", "value": f"uniform {turb['omega']}"},
            "inrowInlet": {"type": "zeroGradient"},
            "inrowOutlet": {"type": "turbulentMixingLengthFrequencyInlet",
                            "mixingLength": turb["supply_mixing_length_m"], "value": f"uniform {turb['omega']}"}}),
        "nut": ("scalar", "[0 2 -1 0 0 0 0]", "uniform 0", {
            WALLS: {"type": "nutUWallFunction", "value": "uniform 0"},
            "(inrowInlet|inrowOutlet)": {"type": "calculated", "value": "uniform 0"}}),
        "alphat": ("scalar", "[1 -1 -1 0 0 0 0]", "uniform 0", {
            WALLS: {"type": "compressible::alphatJayatillekeWallFunction", "Prt": air["prt"], "value": "uniform 0"},
            "(inrowInlet|inrowOutlet)": {"type": "calculated", "value": "uniform 0"}}),
    }
    for name, (kind, dims, internal, patches) in fields.items():
        ht.write_field(case / "0" / name, kind, dims, internal, {f'"{k}"': v for k, v in patches.items()})
    rel = cfg["relaxation"]
    ht.write_dict(case / "system/fvSolution", {
        "solvers": {"p_rgh": {"solver": "GAMG", "smoother": "GaussSeidel", "tolerance": 1e-8, "relTol": 0.01},
                    '"(U|h|k|omega)"': {"solver": "PBiCGStab", "preconditioner": "DILU", "tolerance": 1e-8,
                                        "relTol": 0.1}},
        "SIMPLE": {"momentumPredictor": "yes", "nNonOrthogonalCorrectors": 0},
        "relaxationFactors": {"fields": {"p_rgh": rel["p_rgh"]},
                              "equations": {"U": rel["U"], "h": rel["h"], '"(k|omega)"': rel["turbulence"]}}})
    up = "bounded Gauss upwind"
    ht.write_dict(case / "system/fvSchemes", {
        "ddtSchemes": {"default": "steadyState"}, "gradSchemes": {"default": "Gauss linear"},
        "divSchemes": {"default": "none", "div(phi,U)": up, "div(phi,h)": up, "div(phi,k)": up,
                       "div(phi,omega)": up, "div(phi,K)": up,
                       "div(((rho*nuEff)*dev2(T(grad(U)))))": "Gauss linear"},
        "laplacianSchemes": {"default": "Gauss linear corrected"},
        "interpolationSchemes": {"default": "linear"}, "snGradSchemes": {"default": "corrected"},
        "wallDist": {"method": "meshWave"}})
    ht.write_dict(case / "system/decomposeParDict", ht.decompose_dict(cfg["decomposition"]))
    iters = cfg.get("smoke_iterations") or cfg["iterations"][grid]
    funcs = {"sensors": {"type": "probes", "libs": "(sampling)", "writeControl": "timeStep",
                         "writeInterval": PROBE_EVERY, "fields": "(T U)",
                         "probeLocations": "(\n" + "\n".join(probe_points(cfg)) + "\n)"}}
    for patch in ("inrowInlet", "inrowOutlet"):
        funcs[patch + "Flow"] = {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)",
                                 "writeControl": "timeStep", "writeInterval": 10, "writeFields": False,
                                 "regionType": "patch", "name": patch, "operation": "sum", "fields": "(phi)"}
        funcs[patch + "T"] = {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)",
                              "writeControl": "timeStep", "writeInterval": 10, "writeFields": False,
                              "regionType": "patch", "name": patch, "operation": "weightedAverage",
                              "weightField": "phi", "fields": "(T)"}
    ht.write_dict(case / "system/controlDict", {
        "application": "buoyantSimpleFoam", "startFrom": "startTime", "startTime": 0, "stopAt": "endTime",
        "endTime": iters, "deltaT": 1, "writeControl": "timeStep", "writeInterval": iters,
        "purgeWrite": 0, "writeFormat": "binary", "writePrecision": 8, "timeFormat": "general",
        "runTimeModifiable": "true", "functions": funcs})
    record = {"tool": TOOL_ID, "grid": grid, "variant": variant, "iterations": iters, "servers": servers,
              "total_power_w": sum(s["power_w"] for s in servers), "mesh": mesh}
    (case / "case_setup.json").write_text(json.dumps(record, indent=2), encoding="utf-8")
    return case


def run(root: Path, cfg: dict, grid: str, variant: str) -> dict:
    case = setup(root, cfg, grid, variant)
    env = ht.foam_env()
    split = cfg["decomposition"]
    ranks = split[0] * split[1] * split[2]
    ht.sh(case, env, "decomposePar", ["decomposePar", "-force"])
    seconds = ht.solve(case, env, "buoyantSimpleFoam", ranks)
    ht.sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    rec = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    return ht.manifest(case, env, "buoyantSimpleFoam", ranks, split, seconds, rec["iterations"], rec["mesh"]["cells"])


# ---------------------------------------------------------------- reduce ---
def probe_history(case: Path) -> tuple[np.ndarray, np.ndarray]:
    """Iterations and temperatures (deg C) at every probe from the probes output."""
    rows, width = [], 1 + 12 + LINE_N              # iteration, 12 sensors, the measurement line
    for path in sorted((case / "postProcessing/sensors").glob("*/T"), key=lambda p: float(p.parent.name)):
        for n, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
            if not line.strip() or line.startswith("#"):
                continue
            words = line.split()
            if len(words) != width:
                raise ValueError(f"{case.name}: {path.parent.name}/T line {n} has {len(words)} columns, need {width}")
            rows.append([float(w) for w in words])
    if not rows:
        raise ValueError(f"{case.name}: no probe rows")
    arr = np.array(rows).reshape(-1, width)
    return arr[:, 0], arr[:, 1:] - 273.15


def window_stats(it: np.ndarray, temps: np.ndarray, window: int) -> dict:
    """Mean over the last window, half its range, and the change from the window before."""
    end = it[-1]
    last = temps[it > end - window]
    prev = temps[(it > end - 2 * window) & (it <= end - window)]
    if not len(last) or not len(prev):
        raise ValueError("history shorter than two windows")
    return {"mean": last.mean(0), "half_range": 0.5 * (last.max(0) - last.min(0)),
            "drift": last.mean(0) - prev.mean(0)}


def patch_value(case: Path, function: str, rows: int = 100) -> float:
    """Mean of the last ``rows`` entries of a surfaceFieldValue output."""
    table = ht.read_table(ht.latest(case, function, "surfaceFieldValue.dat"))
    return float(np.mean([r[1] for r in table[-rows:]]))


def interval_check(error: float, u_num: float | None, u_d: float, tol: float, k: float) -> dict:
    """Screening interval rule: pass only if |E| + k u_val <= tol; unresolved when k u_val alone exceeds tol.

    ``u_num`` is None when the three grids show no order (oscillatory or divergent). The numerical
    uncertainty is then not established and the test is unresolved whatever the error.
    """
    if u_num is None:
        return {"E": error, "u_num": None, "u_D": u_d, "u_val": None, "k_u_val": None, "tolerance": tol,
                "verdict": "unresolved", "reason": "no grid order: numerical uncertainty not established"}
    u_val = math.hypot(u_num, u_d)
    if k * u_val > tol:
        verdict = "unresolved"
    elif abs(error) + k * u_val <= tol:
        verdict = "pass"
    else:
        verdict = "fail"
    return {"E": error, "u_num": u_num, "u_D": u_d, "u_val": u_val, "k_u_val": k * u_val, "tolerance": tol,
            "verdict": verdict}


def numerical_uncertainty(cells: list[int], rise: list[float]) -> dict:
    """Three-grid uncertainty of a temperature rise (K), coarse-to-fine lists.

    Only a monotone sequence gives an uncertainty: the GCI with factor 1.25 and order capped at 2
    (``htlib.gci``), halved to a standard uncertainty. That halving and the factor are this PR's
    screening rule, not a cited conversion. Oscillatory and divergent sequences give
    ``U_num_k = None`` (unresolved); their 3 x spread is kept as ``U_num_screening_k``, a diagnostic only.
    """
    rec = ht.gci(cells, rise)
    expanded = rec["uncertainty_pct"] / 100 * abs(rec["values_fine_to_coarse"][0])
    if rec["status"] != "monotone":
        return rec | {"U_num_k": None, "u_num_k": None, "U_num_screening_k": expanded}
    return rec | {"U_num_k": expanded, "u_num_k": expanded / 2, "U_num_screening_k": expanded}


def line_at(z: np.ndarray, zs: np.ndarray, ts: np.ndarray) -> list[float | None]:
    """Linear interpolation of a line at ``z``; None outside the line's extent (no extrapolation)."""
    zs, ts = np.asarray(zs, float), np.asarray(ts, float)
    if np.any(np.diff(zs) <= 0):
        raise ValueError("line heights must increase")
    return [float(np.interp(v, zs, ts)) if zs[0] <= v <= zs[-1] else None for v in np.asarray(z, float)]


def _foam_entries(text: str, refuse) -> dict:
    """OpenFOAM dictionary text (comments already removed) as ``{keyword: [entry, ...]}``, each entry a
    sub-dictionary (dict) or the token list before its ``;``. Line breaks carry no meaning, as in OpenFOAM.
    Text whose structure cannot be established is refused: unbalanced braces, a ``{`` not after exactly one
    keyword, a statement with no ``;``, an unpaired quote, or a ``#`` directive or ``$`` macro (which could
    bring entries in from elsewhere)."""
    tokens = re.findall(r'"[^"]*"|[{};]|[^\s{};"]+|"', text)
    if any(t == '"' or t[0] in "#$" for t in tokens):
        raise refuse("cannot establish the structure of 0/T (unpaired quote, # directive or $ macro)")
    stack, stmt = [{}], []
    for tok in tokens:
        if tok == "{":
            if len(stmt) != 1:
                raise refuse(f"cannot establish the structure of 0/T ('{{' after {stmt})")
            stack[-1].setdefault(stmt[0].strip('"'), []).append({})
            stack.append(stack[-1][stmt[0].strip('"')][-1])
            stmt = []
        elif tok == "}":
            if stmt:
                raise refuse(f"cannot establish the structure of 0/T ({stmt} has no ';')")
            if len(stack) == 1:
                raise refuse("unbalanced braces: '}' with no '{' in 0/T")
            stack.pop()
        elif tok == ";":
            if stmt:
                stack[-1].setdefault(stmt[0].strip('"'), []).append(stmt[1:])
            stmt = []
        else:
            stmt.append(tok)
    if len(stack) > 1:
        raise refuse("unbalanced braces: a dictionary never closed in 0/T")
    if stmt:
        raise refuse(f"cannot establish the structure of 0/T ({stmt} has no ';')")
    return stack[0]


def recorded_supply_k(case: Path, want: float) -> float:
    """The supply temperature (K) the run was solved with: ``boundaryField -> inrowOutlet -> value`` in the
    case's 0/T, the fixedValue ``setup`` wrote. Comments are removed first, as OpenFOAM ignores them, and the
    file is read by its braces and semicolons, never by line, so an entry elsewhere in the file (a saved
    ``inrowOutlet`` under another dictionary) is never taken for the patch. Exactly one top-level
    boundaryField, one inrowOutlet dictionary in it, and one type and value in that must exist, with no
    sub-dictionary in the patch (fixedValue reads its direct ``value``). The value must equal ``want``, the
    configured supply of the run's variant. A file whose structure cannot be established, or a missing,
    duplicated, non-uniform, nonfinite or different boundary, is refused, so no duty or comparison is drawn
    from it."""
    def refuse(why: str) -> ValueError:
        return ValueError(f"{case.name}: supply boundary: {why}")
    path = case / "0/T"
    if not path.is_file():
        raise refuse("no 0/T file")
    text = re.sub(r"/\*.*?\*/|//[^\n]*", " ", path.read_text(encoding="utf-8"), flags=re.S)   # as OpenFOAM reads it
    if "/*" in text:
        raise refuse("unclosed /* comment in 0/T")
    fields = [e for e in _foam_entries(text, refuse).get("boundaryField", []) if isinstance(e, dict)]
    if not fields:
        raise refuse("no boundaryField dictionary in 0/T")
    if len(fields) > 1:
        raise refuse(f"{len(fields)} boundaryField entries in 0/T")
    outlets = fields[0].get("inrowOutlet", [])
    if not outlets:
        raise refuse("no inrowOutlet entry in 0/T")
    if len(outlets) > 1:
        raise refuse(f"{len(outlets)} active inrowOutlet entries in 0/T")
    patch = outlets[0]
    if not isinstance(patch, dict):
        raise refuse("inrowOutlet is not a dictionary in 0/T")
    if any(isinstance(e, dict) for entries in patch.values() for e in entries):
        raise refuse("nested dictionary in the inrowOutlet entry of 0/T (only direct entries are read)")
    types = [" ".join(e) for e in patch.get("type", [])]
    if types != ["fixedValue"]:
        raise refuse(f"not fixedValue in 0/T (active type {types})")
    values = patch.get("value", [])
    if len(values) > 1:
        raise refuse(f"{len(values)} active values in 0/T")
    if not values or len(values[0]) != 2 or values[0][0] != "uniform":
        raise refuse("no uniform value in 0/T")
    try:
        t = float(values[0][1])
    except ValueError:
        t = math.nan
    if not math.isfinite(t):
        raise refuse(f"not a finite temperature ({values[0][1]}) in 0/T")
    if not abs(t - float(want)) <= SUPPLY_TOL_K:
        raise refuse(f"differs from the configured supply: 0/T {t} K, case.yaml {float(want)} K")
    return t


def run_record(case: Path, cfg: dict) -> dict:
    """Reduce one finished run. The probe history must end at the benchmark iteration count of the
    case's grid and hold, over both averaging windows, each iteration every PROBE_EVERY exactly once and in
    order: rows repeated by a restart, gaps and reordering are refused, never averaged."""
    setup_rec = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    end = benchmark_iterations()[setup_rec["grid"]]
    window = min(cfg["average_window"], end // 3)
    it, temps = probe_history(case)
    if int(it[-1]) != end:
        raise ValueError(f"{case.name}: probes end at iteration {int(it[-1])}, benchmark {end}")
    want = np.arange(end - 2 * window + PROBE_EVERY, end + 1, PROBE_EVERY)   # both windows, every sample once
    got = it[it > end - 2 * window]                # file order kept: repeats, gaps and reordering all differ
    if got.shape != want.shape or np.any(got != want):
        raise ValueError(f"{case.name}: iterations {int(want[0])}-{end} hold {len(got)} probe rows, "
                         f"{len(np.unique(got))} distinct; need each of the {len(want)} every {PROBE_EVERY} "
                         f"iterations once, in order")
    sensors = temps[it > end - 2 * window, :12]
    bad = ~np.isfinite(sensors) | (np.abs(sensors) > NO_READING_C)
    if bad.any():                  # an unset sensor (-VGREAT) or NaN is refused, never averaged
        units = [cfg["sensors"]["rack_unit"][j] for j in np.unique(np.nonzero(bad)[1])]
        raise ValueError(f"{case.name}: sensor(s) at {units}U have {int(bad.sum())} unset or nonfinite samples "
                         f"in iterations {int(want[0])}-{end}")
    st = window_stats(it, temps, window)
    t_sup = recorded_supply_k(case, cfg["cooler"]["supply_k"])     # the run's own boundary, checked
    m_out = patch_value(case, "inrowInletFlow")            # kg/s leaving the room through the cooler return
    t_ret = patch_value(case, "inrowInletT")
    mesh = setup_rec["mesh"]
    return {"variant": setup_rec["variant"], "grid": setup_rec["grid"], "cells": mesh["cells"],
            "sensor_c": st["mean"][:12].tolist(), "sensor_half_range_k": st["half_range"][:12].tolist(),
            "sensor_drift_k": st["drift"][:12].tolist(), "line_c": [None if abs(v) > NO_READING_C else float(v) for v in st["mean"][12:]],   # -1e300: probe not in a cell
            "return_c": t_ret - 273.15, "supply_c": t_sup - 273.15, "power_w": setup_rec["total_power_w"],
            "cooler_heat_w": m_out * cfg["air"]["cp"] * (t_ret - t_sup),
            "return_mass_flow_kg_s": m_out, "servers": setup_rec["servers"],
            "manifest": json.loads((case / "manifest.json").read_text(encoding="utf-8")),
            "final_residuals": ht.final_residuals(case / "log.buoyantSimpleFoam"),
            "mesh": {k: mesh[k] for k in ("spacing_m", "lattice", "cells", "fluid_volume_m3", "baffle_faces",
                                          "sealed_cells_removed", "patches") if k in mesh}}


def reduce(root: Path, cfg: dict) -> dict:
    """Reduce the five runs into the stored record. With any run missing, misfiled (other variant or grid),
    short of its benchmark iteration count or with unfilled averaging windows, nothing under DOC is
    touched: the runs found and the problems go to ``root/results.partial.json`` and the call fails."""
    runs, problems = {}, []
    for name in RUNS:
        if not (root / name / "manifest.json").is_file():
            continue
        try:
            runs[name] = run_record(root / name, cfg)
        except ValueError as exc:
            problems.append(str(exc))
    problems += run_problems(runs)
    if problems:
        ht.write_json(root / "results.partial.json", {"runs": runs, "problems": problems})
        raise RuntimeError(f"{len(problems)} problem(s): {'; '.join(problems)}; "
                           f"partial output in {root / 'results.partial.json'}, stored results unchanged")
    ref = root / "ref"
    meas = sensor_log(ref / SENSOR_FILE)
    pub = np.genfromtxt(ref / PUBLISHED, delimiter=",", skip_header=1)
    units = cfg["sensors"]["rack_unit"]
    if meas["unit"] != units or [int(u) for u in pub[:, 0]] != units:
        raise RuntimeError("sensor order differs from case.yaml")
    out = {"measured": meas, "published_file": {"retrofitted_column_c": pub[:, 3].tolist(),
                                                "previous_column_c": pub[:, 2].tolist()},
           "cooler_log": cooler_log(ref / COOLER_LOG), "runs": runs}
    return finish(root, cfg, out)


def recompare(root: Path, cfg: dict) -> dict:
    """Redo the comparison from the stored results.json (runs, measured means) and the authors' line file.

    Needs only ``data.tar.xz`` under ``root/ref``; the solver fields are not read.
    """
    out = json.loads((DOC / "results.json").read_text(encoding="utf-8"))
    out.pop("comparison", None)
    return finish(root, cfg, out)


def finish(root: Path, cfg: dict, out: dict) -> dict:
    problems = run_problems(out.get("runs", {}))
    if problems:                   # never replace the stored benchmark with a depleted or mismatched one
        raise RuntimeError(f"{'; '.join(problems)}; stored results unchanged")
    line = np.genfromtxt(root / "ref" / AUTHORS_LINE, delimiter=",", skip_header=1)
    z_rel = np.array(cfg["sensors"]["Z_m"])
    out["authors_cfd_c"] = line_at(z_rel, line[:, 1], line[:, 0])     # None beyond the line's extent
    out["authors_cfd_line"] = {"z_rel_extent_m": [float(line[0, 1]), float(line[-1, 1])], "points": len(line),
                               "z_rel_m": line[::10, 1].tolist(), "t_c": line[::10, 0].tolist()}
    out["comparison"] = compare(cfg, out)
    publish(cfg, out)
    return out


REPORT_FILES = ("results.json", "results.md", "profiles.png")


def publish(cfg: dict, out: dict) -> None:
    """Write the three report files to a staging directory beside DOC, then move them in as one set.

    Each previous file is copied to ``old/`` before the first move, and ``old/`` is kept until the new set is
    in place or a rollback has been checked byte for byte. On any failure or interrupt during the moves, every
    file is put back from ``old/`` (copied, so the backup survives) and a file that did not exist before is
    removed; no record of which moves ran is needed, so a rename caught mid-flight is covered. If the rollback
    fails or is itself interrupted, the staging directory is kept and its path is named in the error.
    """
    DOC.mkdir(parents=True, exist_ok=True)
    stage = None
    settled = True                 # False from the first move until success or a verified rollback
    try:
        stage = Path(tempfile.mkdtemp(prefix=".dc07-stage-", dir=DOC.parent))
        new, old, back = stage / "new", stage / "old", stage / "restore"
        new.mkdir()
        old.mkdir()
        back.mkdir()
        ht.write_json(new / "results.json", out)
        write_tables(cfg, out, new)
        plot(cfg, out, new)
        missing = [n for n in REPORT_FILES if not (new / n).is_file()]
        if missing:
            raise RuntimeError(f"report files not written: {missing}; stored report unchanged")
        existed = {n: (DOC / n).is_file() for n in REPORT_FILES}
        for name in REPORT_FILES:
            if existed[name]:
                shutil.copy2(DOC / name, old / name)
        try:
            settled = False
            for name in REPORT_FILES:
                os.replace(new / name, DOC / name)
            settled = True
        except BaseException as err:
            failed = _roll_back(existed, old, back)
            if failed:
                raise RuntimeError(f"report move failed ({err}) and the restore failed for {'; '.join(failed)}; "
                                   f"previous report kept in {old}; restore it by hand") from err
            settled = True
            raise
    finally:
        if stage is None:
            pass
        elif settled:
            shutil.rmtree(stage, ignore_errors=True)
        else:                      # rollback failed or was interrupted: the backup stays and is named
            note = f"previous report kept in {old}; restore it by hand"
            exc = sys.exc_info()[1]
            if exc is not None and note not in str(exc):
                exc.add_note(note)
            print(f"dc07: report replacement did not finish; {note}", file=sys.stderr)


def _roll_back(existed: dict, old: Path, back: Path) -> list[str]:
    """Put every report file back as it was; return the files that could not be restored or checked."""
    failed = []
    for name in REPORT_FILES:
        try:
            if existed[name]:
                shutil.copy2(old / name, back / name)          # the backup in old/ is never moved
                os.replace(back / name, DOC / name)
                if (DOC / name).read_bytes() != (old / name).read_bytes():
                    failed.append(f"{name}: restored bytes differ from the backup")
            else:
                (DOC / name).unlink(missing_ok=True)
        except OSError as undo:
            failed.append(f"{name}: {undo}")
    return failed


def _no_verdict(check: dict) -> dict:
    """The diagnostic interval without a verdict key: it is shown, never judged."""
    return {key: val for key, val in check.items() if key != "verdict"}


def compare(cfg: dict, out: dict) -> dict:
    band, meas, runs = cfg["band"], out["measured"], out["runs"]
    grids = list(cfg["grid"]["levels"])
    t_sup = cfg["cooler"]["supply_k"] - 273.15
    cells = [runs[f"table1-{g}"]["cells"] for g in grids]
    k = band["coverage_k"]
    rows = []
    for i, unit in enumerate(meas["unit"]):
        vals = [runs[f"table1-{g}"]["sensor_c"][i] for g in grids]
        num = numerical_uncertainty(cells, [v - t_sup for v in vals])
        half = runs[f"table1-{grids[-1]}"]["sensor_half_range_k"][i]
        u_num = None if num["u_num_k"] is None else math.hypot(num["u_num_k"], half)
        u_scr = math.hypot(num["U_num_screening_k"] / 2, half)
        se = meas["std_c"][i] / math.sqrt(meas["samples"])
        u_d = math.hypot(band["sensor_accuracy_k"] / math.sqrt(3), se)
        u_d_alt = math.hypot(band["sensor_accuracy_alt_k"] / math.sqrt(3), se)
        err = vals[-1] - meas["mean_c"][i]
        rows.append({"unit": unit, "measured_c": meas["mean_c"][i], "measured_std_k": meas["std_c"][i],
                     "cfd_c": vals, "E_k": err, "numerical": num,
                     "check": interval_check(err, u_num, u_d, band["per_sensor_k"], k),
                     "check_alt_accuracy": interval_check(err, u_num, u_d_alt, band["per_sensor_k"], k),
                     # diagnostic only: the 3 x spread fallback in place of a grid order; gives no verdict
                     "screening_diagnostic": _no_verdict(interval_check(err, u_scr, u_d, band["per_sensor_k"], k))})
    errors = np.array([r["E_k"] for r in rows])
    u_nums = [r["check"]["u_num"] for r in rows]
    u_num_mean = None if None in u_nums else float(np.mean(u_nums))
    u_d_bias = band["sensor_accuracy_k"] / math.sqrt(3)
    bias = interval_check(float(errors.mean()), u_num_mean, u_d_bias, band["mean_bias_k"], k)
    bias["k_u_D"] = k * u_d_bias       # above 0.5 K on its own: unresolved whatever the grids give
    verdicts = [r["check"]["verdict"] for r in rows]
    beyond = [r["unit"] for r in rows
              if r["check"]["k_u_val"] is not None and abs(r["E_k"]) - r["check"]["k_u_val"] > band["per_sensor_k"]]
    beyond_diag = [r["unit"] for r in rows
                   if abs(r["E_k"]) - r["screening_diagnostic"]["k_u_val"] > band["per_sensor_k"]]
    mesh_check = {}
    if {"authors_file-medium", "authors_file-authors"} <= set(runs):
        a, b = runs["authors_file-medium"], runs["authors_file-authors"]
        d = np.array(a["sensor_c"]) - np.array(b["sensor_c"])
        prev = (np.array(a["sensor_c"]) - a["sensor_drift_k"]) - (np.array(b["sensor_c"]) - b["sensor_drift_k"])
        j, jp = int(np.abs(d).argmax()), int(np.abs(prev).argmax())
        mesh_check = {"max_abs_k": float(np.abs(d).max()), "mean_k": float(d.mean()), "per_sensor_k": d.tolist(),
                      "previous_window_per_sensor_k": prev.tolist(), "max_abs_unit": meas["unit"][j],
                      # signed previous-window difference at the sensor of the last window's largest |difference|
                      "previous_delta_at_last_max_unit_k": float(prev[j]),
                      # largest |difference| over all sensors in the previous window, and where it is
                      "max_abs_previous_window_k": float(np.abs(prev).max()),
                      "max_abs_previous_window_unit": meas["unit"][jp],
                      "note": "mesh sensitivity with the same solver set-up; not a port-fidelity check"}
    return {"rows": rows, "outside_band_beyond_uncertainty": beyond,
            "outside_band_beyond_screening_diagnostic": beyond_diag, "error_summary": error_summary(out),
            "mapping_check_medium_vs_authors_mesh": mesh_check, "mean_bias": bias,
            "mean_abs_error_k": float(np.abs(errors).mean()),
            "max_abs_error_k": float(np.abs(errors).max()), "rms_error_k": float(np.sqrt((errors ** 2).mean())),
            "verdict_counts": {v: verdicts.count(v) for v in ("pass", "fail", "unresolved")},
            "grid_status_counts": {s: sum(r["numerical"]["status"].startswith(s) for r in rows)
                                   for s in ("monotone", "oscillatory", "no order")},
            "rung": "pass" if all(v == "pass" for v in verdicts) and bias["verdict"] == "pass" else
                    ("fail" if "fail" in verdicts or bias["verdict"] == "fail" else "unresolved")}


def error_summary(out: dict) -> dict:
    """Bias, mean |E| and max |E| (K) of every temperature set against the 2-hour measured means.

    A set with no value at a sensor (None: outside the authors' line) is compared on its covered sensors
    only; ``n`` is that count and the denominator of every figure.
    """
    meas = np.array(out["measured"]["mean_c"])
    sets = {"published file (retrofitted column)": out["published_file"]["retrofitted_column_c"],
            "published file (previous column)": out["published_file"]["previous_column_c"],
            "authors' CFD line (OpenFOAM 8)": out["authors_cfd_c"]}
    sets |= {name: r["sensor_c"] for name, r in out["runs"].items()}
    res = {}
    for name, vals in sets.items():
        ok = np.array([v is not None for v in vals])
        e = np.array([v for v in vals if v is not None], float) - meas[ok]
        res[name] = {"bias_k": float(e.mean()), "mean_abs_k": float(np.abs(e).mean()), "max_abs_k": float(np.abs(e).max()),
                     "within_1p5_k": int((np.abs(e) <= 1.5).sum()), "n": int(ok.sum()),
                     "excluded_units": [u for u, o in zip(out["measured"]["unit"], ok) if not o]}
    return res


def _f(x: float, n: int = 2) -> str:
    return f"{x:.{n}f}"


def write_tables(cfg: dict, out: dict, dest: Path | None = None) -> None:
    runs, meas = out["runs"], out["measured"]
    lines = ["# DC-07 results (generated by `dc07_data_centre.py reduce`; do not edit)", ""]
    lines += ["| Run | Cells | Spacing x, y, z (mm) | Power (W) | Cooler heat (W) | Balance (%) | Return (degC) | "
              "Max probe drift between the last two windows (K) | Solver wall time (s) |",
              "|---|---:|---|---:|---:|---:|---:|---:|---:|"]
    for name, r in runs.items():
        sp = r["mesh"].get("spacing_m")
        spacing_txt = ", ".join(f"{1000 * v:.1f}" for v in sp) if sp else "snappyHexMesh (authors)"
        bal = 100 * (r["cooler_heat_w"] - r["power_w"]) / r["power_w"]
        lines.append(f"| {name} | {r['cells']} | {spacing_txt} | {_f(r['power_w'], 1)} | {_f(r['cooler_heat_w'], 1)} | "
                     f"{_f(bal, 2)} | {_f(r['return_c'])} | {_f(max(abs(x) for x in r['sensor_drift_k']), 3)} | "
                     f"{_f(r['manifest']['solver_wall_s'], 0)} |")
    lines += ["", "Table 1. Runs. Balance is the heat the cooler removes (return mass flow x cp x (return - supply)) "
              "against the heat put into the servers; the walls are adiabatic.", ""]
    head = ["U", "Measured mean (degC)", "Std (K)", "Published file (degC)", "Authors' CFD (degC)"]
    cols = [k for k in ("table1-coarse", "table1-medium", "table1-fine", "authors_file-medium",
                        "authors_file-authors") if k in runs]
    head += cols
    lines += ["| " + " | ".join(head) + " |", "|" + "---:|" * len(head)]
    for i, unit in enumerate(meas["unit"]):
        row = [str(unit), _f(meas["mean_c"][i]), _f(meas["std_c"][i]),
               _f(out["published_file"]["retrofitted_column_c"][i], 1),
               "n/a" if out["authors_cfd_c"][i] is None else _f(out["authors_cfd_c"][i])]
        row += [_f(runs[c]["sensor_c"][i]) for c in cols]
        lines.append("| " + " | ".join(row) + " |")
    lines += ["", f"Table 2. Rack-3 rear temperatures. Measured: {measured_window(meas)} of the door-closed "
              "NetBotz log. Published file: retrofitted column of exhaust_temp.csv. Authors' CFD: "
              "their data.csv line at the same heights; n/a where the sensor lies above the line's end "
              f"(z rel {out['authors_cfd_line']['z_rel_extent_m'][1]} m), with no extrapolation.", ""]
    if "comparison" in out:
        c = out["comparison"]
        lines += ["| U | E fine (K) | Grid status | U_num (K) | 3 x spread (K, diagnostic) | u_val (K) | k u_val (K) | "
                  "\\|E\\| + k u_val (K) | Verdict (1 K sensor) | Verdict (2 K sensor) |",
                  "|---:|---:|---|---:|---:|---:|---:|---:|---|---|"]
        for r in c["rows"]:
            ch, num = r["check"], r["numerical"]

            def opt(v):
                return "n/a" if v is None else _f(v)
            lines.append(f"| {r['unit']} | {_f(r['E_k'])} | {num['status'].split(':')[0]} | {opt(num['U_num_k'])} | "
                         f"{'n/a' if num['U_num_k'] is not None else _f(num['U_num_screening_k'])} | {opt(ch['u_val'])} | {opt(ch['k_u_val'])} | "
                         f"{opt(None if ch['k_u_val'] is None else abs(ch['E']) + ch['k_u_val'])} | {ch['verdict']} | "
                         f"{r['check_alt_accuracy']['verdict']} |")
        b = c["mean_bias"]
        lines += ["", f"Table 3. Fine-grid error against the 1.5 K band, k = {cfg['band']['coverage_k']} "
                  "(screening rule of this PR: U_num = GCI with factor 1.25 and order capped at 2 (shown); "
                  "u_num = U_num / 2 enters u_val; no input or probe-placement uncertainty). A sequence with no grid order (oscillatory or "
                  "divergent) gives no U_num and the test is unresolved; its 3 x spread is shown as a diagnostic "
                  "only. "
                  f"Mean bias {_f(b['E'])} K against 0.5 K: {b['verdict']} (k u_D alone = {_f(b['k_u_D'])} K). "
                  f"Mean |E| {_f(c['mean_abs_error_k'])} K, RMS {_f(c['rms_error_k'])} K, "
                  f"max |E| {_f(c['max_abs_error_k'])} K. Sensors whose |E| exceeds 1.5 K + k u_val: "
                  f"{', '.join(f'{u}U' for u in c['outside_band_beyond_uncertainty']) or 'none'} "
                  f"(with the diagnostic 3 x spread: "
                  f"{', '.join(f'{u}U' for u in c['outside_band_beyond_screening_diagnostic']) or 'none'}). "
                  f"Rung: {c['rung']}.", ""]
        lines += ["| Temperature set | Bias (K) | Mean abs error (K) | Max abs error (K) | Sensors within 1.5 K |",
                  "|---|---:|---:|---:|---:|"]
        for name, e in c["error_summary"].items():
            lines.append(f"| {name} | {_f(e['bias_k'])} | {_f(e['mean_abs_k'])} | {_f(e['max_abs_k'])} | "
                         f"{e['within_1p5_k']} of {e['n']} |")
        port = c.get("mapping_check_medium_vs_authors_mesh")
        lines += ["", f"Table 4. Every temperature set against the measured means ({measured_window(meas)}) at the twelve sensors "
                  "(error only; no uncertainty)." + (
                      " Each set is compared on the sensors it covers (the authors' CFD line ends below 42U)."
                      f" Mesh sensitivity (same solver set-up, so not a port-fidelity check): with the authors' "
                      f"file inputs the medium Cartesian grid differs from the authors' own mesh by at most "
                      f"{_f(port['max_abs_k'])} K at {port['max_abs_unit']}U (mean {_f(port['mean_k'])} K); "
                      f"over the previous averaging window that sensor differs by "
                      f"{_f(port['previous_delta_at_last_max_unit_k'])} K, and the largest difference is "
                      f"{_f(port['max_abs_previous_window_k'])} K at {port['max_abs_previous_window_unit']}U."
                      if port else ""), ""]
    (dest or DOC).joinpath("results.md").write_text("\n".join(lines) + "\n", encoding="utf-8")


def plot(cfg: dict, out: dict, dest: Path | None = None) -> None:
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    z0 = cfg["sensors"]["z0_m"]
    fig, ax = plt.subplots(figsize=(6.0, 5.0))
    zs = np.array(cfg["sensors"]["Z_m"]) + z0
    ax.errorbar(out["measured"]["mean_c"], zs, xerr=cfg["band"]["sensor_accuracy_k"], fmt="ks", ms=4,
                label=f"measured, {measured_window(out['measured']).split(' (')[0]} (bar: 1 K accuracy)")
    ax.plot(out["published_file"]["retrofitted_column_c"], zs, "k^", mfc="none", ms=5, label="published file")
    al = out["authors_cfd_line"]
    ax.plot(al["t_c"], np.array(al["z_rel_m"]) + z0, color=ht.TEXT, ls="--", lw=1.0, label="authors' CFD line (OpenFOAM 8, transient mean)")
    zl = z0 + 0.01 * (np.arange(LINE_N) + 0.5)
    for (name, colour) in zip(("table1-coarse", "table1-medium", "table1-fine", "authors_file-authors"),  # last: mesh check
                              ht.SERIES):
        if name in out["runs"]:
            ax.plot([np.nan if v is None else v for v in out["runs"][name]["line_c"]], zl, color=colour, lw=1.2,
                    label=name)
    ax.set_xlabel("Temperature (degC)")
    ax.set_ylabel("z (m), line x = -10.81 m, y = 9.80 m")
    ax.set_ylim(0.9, 2.35)
    ax.set_xlim(19, 42)
    ax.grid(alpha=0.3)
    ax.legend(fontsize=7, loc="lower right")
    fig.tight_layout()
    fig.savefig((dest or DOC) / "profiles.png", dpi=110)
    plt.close(fig)


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("command", choices=["fetch", "geometry", "mesh", "run", "reduce", "recompare"])
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT / "dc-07")
    ap.add_argument("--grid", choices=["coarse", "medium", "fine", "authors"])
    ap.add_argument("--variant", choices=["table1", "authors_file"], default="table1")
    ap.add_argument("--iterations", type=int, help="override case.yaml (smoke runs)")
    a = ap.parse_args()
    cfg = load()
    if a.iterations:               # smoke run: never matches the benchmark counts, so reduce refuses it
        cfg["smoke_iterations"] = a.iterations
    if a.command == "fetch":
        fetch(a.root, cfg)
    elif a.command == "geometry":
        geometry(a.root, cfg)
    elif a.command == "mesh":
        print(json.dumps(build_mesh(a.root, cfg, a.grid), indent=1)[:3000])
    elif a.command == "run":
        print(json.dumps(run(a.root, cfg, a.grid, a.variant), indent=1))
    elif a.command == "recompare":
        recompare(a.root, cfg)
    else:
        reduce(a.root, cfg)


if __name__ == "__main__":
    main()
