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
       dc07_data_centre.py retable  --root DIR          (stored runs, fresh reference data; no solver)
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
import re
import shutil
import tarfile
import tempfile
import urllib.request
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
AUTHORS_SET = "authors' CFD line (OpenFOAM 8)"
LINE_N = 198          # probes along the measurement line, 10 mm apart from z0
TOOL_ID = "dc07_data_centre"   # written into every case_setup.json; checked before a case is replaced
RUNS = ("table1-coarse", "table1-medium", "table1-fine", "authors_file-medium", "authors_file-authors")
CASE_YAML = DOC / "case.yaml"  # benchmark iteration counts are read from here, never from a smoke override
PROBE_EVERY = 10               # probes write every 10 iterations
NO_READING_C = 1e3             # |value| above this (deg C or K) is no reading: a probe outside every cell writes -VGREAT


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
        man = rec.get("manifest")
        man = man if isinstance(man, dict) else {}
        if not _whole(man.get("iterations")) or man.get("iterations") != bench[grid]:
            problems.append(f"{name}: {man.get('iterations')} iterations, benchmark {bench[grid]}")
        if man.get("cells") != rec.get("cells"):
            problems.append(f"{name}: manifest cells {man.get('cells')}, record {rec.get('cells')}")
        # the cooler figures of Table 1 (review round 7, point 6: a missing cooler history gave "nan" cells)
        lost = [key for key in ("power_w", "cooler_heat_w", "return_c", "return_mass_flow_kg_s")
                if not (_number(rec.get(key)) and math.isfinite(rec.get(key)))]
        if lost:
            problems.append(f"{name}: no finite {', '.join(lost)} (missing cooler or power data)")
        elif rec["power_w"] <= 0:
            problems.append(f"{name}: power {rec['power_w']!r} W is not positive")
        # every report field Table 1 reads (review round 8, point 4: a KeyError came after results.json was replaced)
        wall = man.get("solver_wall_s") if isinstance(man, dict) else None
        if not (_number(wall) and math.isfinite(wall) and wall >= 0):
            problems.append(f"{name}: no finite solver_wall_s in the manifest ({wall!r})")
        if not isinstance(rec.get("mesh"), dict):
            problems.append(f"{name}: no mesh record")
        for key, n in (("sensor_c", 12), ("sensor_half_range_k", 12), ("sensor_drift_k", 12), ("line_c", LINE_N)):
            got = rec.get(key)
            if not isinstance(got, list) or len(got) != n:
                problems.append(f"{name}: {key} holds {len(got) if isinstance(got, list) else got!r} values, need {n}")
                continue
            bad = [i for i, v in enumerate(got) if not (v is None and key == "line_c") and not _reading(v)]
            if bad:                        # only a line point may be null (outside the mesh); sensors never
                problems.append(f"{name}: {key} has no finite reading at index {bad}")
    return problems


def measured_problems(meas: dict, cfg: dict) -> list[str]:
    """Why the measured record cannot be compared with the runs, whose sensors are in case.yaml order.

    The units must be exactly the configured ``rack_unit`` list, in order (NumPy integers are the same
    units; strings or shifted labels are not), with one finite mean and standard deviation per unit and a
    whole sample count of at least two (review round 8, point 2: a log with 22U-44U gave 22U the 20U probe).
    """
    units, n = list(cfg["sensors"]["rack_unit"]), len(cfg["sensors"]["rack_unit"])
    got = meas.get("unit") if isinstance(meas, dict) else None
    if not (isinstance(got, list) and len(got) == n and all(_whole(u) and u == w for u, w in zip(got, units))):
        return [f"measured units {got!r} are not the configured {units}"]
    problems = []
    for key in ("mean_c", "std_c"):
        vals = meas.get(key)
        if not (isinstance(vals, list) and len(vals) == n and all(_number(v) and math.isfinite(v) for v in vals)):
            problems.append(f"measured {key} is not one finite value for each of the {n} units")
    if not (_whole(meas.get("samples")) and meas["samples"] >= 2):
        problems.append(f"measured samples {meas.get('samples')!r} is not a whole count of at least 2")
    return problems


def _reading(v) -> bool:
    """A finite number within NO_READING_C: not null, NaN, infinite or the probes' -VGREAT fill."""
    return _number(v) and math.isfinite(v) and abs(v) <= NO_READING_C


def _number(v) -> bool:
    """A real number, NumPy scalars (int32, float32, ...) included; never a bool or a NumPy bool."""
    return isinstance(v, numbers.Real) and not isinstance(v, (bool, np.bool_))


def _whole(v) -> bool:
    """A whole number of iterations: an int or NumPy integer, never a bool or a float."""
    return isinstance(v, numbers.Integral) and not isinstance(v, (bool, np.bool_))


def json_safe(v):
    """``v`` with every non-finite float (NaN, inf) as None and NumPy scalars as Python numbers, so the JSON
    written is RFC 8259 JSON (review round 7, point 6)."""
    if isinstance(v, dict):
        return {k: json_safe(x) for k, x in v.items()}
    if isinstance(v, (list, tuple)):
        return [json_safe(x) for x in v]
    if isinstance(v, np.ndarray):
        return json_safe(v.tolist())
    if isinstance(v, np.bool_):
        return bool(v)
    if isinstance(v, np.integer):
        return int(v)
    if isinstance(v, (float, np.floating)):
        return float(v) if math.isfinite(v) else None
    return v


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
    return {"start": rows[0][0], "end": rows[-1][0], "samples": len(rows),
            "unit": units, "mean_c": data.mean(0).tolist(), "std_c": data.std(0, ddof=1).tolist()}


def cooler_log(path: Path) -> dict:
    keys = {"supply_c": "SupplyAirTemp", "return_c": "ReturnAirTemp", "flow_metric": "GroupStatusAirFlowMetric",
            "cool_output": "CoolOutput"}
    acc: dict[str, list[float]] = {k: [] for k in keys}
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.startswith("{"):
            (_, values), = ast.literal_eval(line).items()
            flat = {k: v for item in values for k, v in item.items()}
            for out, tag in keys.items():
                acc[out] += [v for k, v in flat.items() if tag in k]
    return {k: float(np.mean(v)) for k, v in acc.items() if v}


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
MESH_WRITER = "dc07_data_centre.py build_mesh"


def owned_mesh(case: Path, grid: str) -> bool:
    """True only when ``case`` holds this driver's marker for the same ``grid``.

    A ``mesh.json`` alone proves nothing: its ``grid`` field is generic, and any folder can carry one.
    Folders without the marker (including meshes built before the marker existed) are refused, so that
    an ambiguous folder is removed by hand and never by this script.
    """
    path = case / MESH_MARK
    if path.is_symlink() or not path.is_file():
        return False
    try:
        mark = json.loads(path.read_text(encoding="utf-8"))
    except ValueError:
        return False
    return isinstance(mark, dict) and mark.get("grid") == grid and mark.get("writer") == MESH_WRITER


def claim_mesh_dir(case: Path, grid: str | None = None) -> None:
    """Make ``case`` an empty mesh directory owned by this script.

    An existing directory is replaced only if it carries this driver's marker for the same grid
    (``owned_mesh``; the grid defaults to the folder's ``mesh-<grid>`` name); anything else under that name
    (a user's files, another tool's mesh, another grid's mesh) is left alone and the build stops.
    """
    grid = grid or case.name.removeprefix("mesh-")
    if case.exists() or case.is_symlink():
        if case.is_symlink() or not owned_mesh(case, grid):
            raise RuntimeError(f"{case} exists and is not a {grid} mesh written by this script (a folder not "
                               "written by this script for that grid); remove it by hand")
        shutil.rmtree(case)
    (case / "system").mkdir(parents=True)
    (case / MESH_MARK).write_text(json.dumps({"grid": grid, "writer": MESH_WRITER}), encoding="utf-8")


def build_mesh(root: Path, cfg: dict, grid: str) -> dict:
    case = root / f"mesh-{grid}"
    claim_mesh_dir(case, grid)    # before any other work, so an unowned directory is never touched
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


SETUP_WRITER = "dc07_data_centre.py setup"     # recorded in every case_setup.json this script writes


# keys of a case_setup.json that describe the case rather than name it; every other key is an identity key
SETUP_BODY_KEYS = frozenset({"tool", "writer", "iterations", "servers", "total_power_w", "mesh"})
EXTENSION_KEY = "extended_from"       # set by dc07b_cooler_boundary.py extend on its copies


def owned_case(case: Path, identity: dict, extension: bool = False) -> bool:
    """True only when ``case`` is a real folder whose case_setup.json names this driver and ``identity``.

    A case_setup.json alone proves nothing (any folder can carry one), so the record must carry this
    driver's mark (``tool`` = TOOL_ID or ``writer`` = SETUP_WRITER; every record written now has both) and
    the record's identity keys must be exactly ``identity``, in both directions: a base run refuses a record
    with a caller's extra key (a DC-07b ``dc07b_variant``), and a caller refuses a record without its key.
    ``extension`` says whether the case is an extension copy (``extended_from``); a first run refuses an
    extension and the reverse (review round 6, point 2). Folders without the mark are refused and are
    removed by hand, never by this script.
    """
    rec_path = case / "case_setup.json"
    if case.is_symlink() or not case.is_dir() or rec_path.is_symlink() or not rec_path.is_file():
        return False
    try:
        rec = json.loads(rec_path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return False
    if not isinstance(rec, dict) or (EXTENSION_KEY in rec) != extension:
        return False
    if rec.get("tool") != TOOL_ID and rec.get("writer") != SETUP_WRITER:
        return False
    named = {k: v for k, v in rec.items() if k not in SETUP_BODY_KEYS and k != EXTENSION_KEY}
    return named == identity


def owns_case(case: Path, grid: str, variant: str) -> bool:
    """True only if ``case_setup.json`` is a DC-07 record for this grid and variant (a base run)."""
    return owned_case(case, {"grid": grid, "variant": variant})


def setup(root: Path, cfg: dict, grid: str, variant: str, identity: dict | None = None) -> Path:
    """Write the case ``root/<variant>-<grid>``; ``identity`` adds a caller's keys to its set-up record.

    An existing folder there is replaced only when it is this driver's case with the same grid, variant
    and identity (``owned_case``); anything else is refused before any file is touched.
    """
    identity = {"grid": grid, "variant": variant} | (identity or {})
    case = root / f"{variant}-{grid}"
    if (case.exists() or case.is_symlink()) and not owned_case(case, identity):
        raise RuntimeError(f"{case} exists and is not a DC-07 {variant}-{grid} case "
                           f"({identity}) written by this script; remove it by hand")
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
                                 "writeControl": "timeStep", "writeInterval": PROBE_EVERY, "writeFields": False,
                                 "regionType": "patch", "name": patch, "operation": "sum", "fields": "(phi)"}
        funcs[patch + "T"] = {"type": "surfaceFieldValue", "libs": "(fieldFunctionObjects)",
                              "writeControl": "timeStep", "writeInterval": PROBE_EVERY, "writeFields": False,
                              "regionType": "patch", "name": patch, "operation": "weightedAverage",
                              "weightField": "phi", "fields": "(T)"}
    ht.write_dict(case / "system/controlDict", {
        "application": "buoyantSimpleFoam", "startFrom": "startTime", "startTime": 0, "stopAt": "endTime",
        "endTime": iters, "deltaT": 1, "writeControl": "timeStep", "writeInterval": iters,
        "purgeWrite": 0, "writeFormat": "binary", "writePrecision": 8, "timeFormat": "general",
        "runTimeModifiable": "true", "functions": funcs})
    record = identity | {"tool": TOOL_ID, "writer": SETUP_WRITER, "iterations": iters, "servers": servers,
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
def probe_history(case: Path, n_probes: int = 12 + LINE_N) -> tuple[np.ndarray, np.ndarray]:
    """Iterations and temperatures (deg C) at every probe from the probes output.

    Every row must hold the iteration and exactly ``n_probes`` values (12 sensors and the measurement line):
    a missing probe column would shift every later probe into the wrong slot. Raises ValueError otherwise.
    The order of the iterations is checked by ``run_record``.
    """
    rows, width = [], 1 + n_probes                 # iteration, the rack sensors, the measurement line
    for path in sorted((case / "postProcessing/sensors").glob("*/T"), key=lambda p: float(p.parent.name)):
        for n, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
            if not line.strip() or line.startswith("#"):
                continue
            words = line.split()
            if len(words) != width:
                raise ValueError(f"{case.name}: {path.parent.name}/T line {n} has {len(words)} columns, need {width} "
                                 f"(the iteration and {n_probes} probes)")
            rows.append([float(w) for w in words])
    if not rows:
        raise ValueError(f"{case.name}: no probe rows")
    arr = np.array(rows).reshape(-1, width)
    return arr[:, 0], arr[:, 1:] - 273.15


# OpenFOAM's probes write -VGREAT (1e300 in double precision) for a probe outside the mesh; a value this
# far from room temperature (deg C) is that marker, never a temperature
UNSET_C = 1e3


def scheduled(it: np.ndarray, end: int, span: int, every: int) -> bool:
    """True when the samples after ``end - span`` are exactly end - span + every, ..., end in steps of ``every``.

    A write every ``every`` iterations (OpenFOAM writeControl timeStep) gives exactly these iterations; a
    row count alone accepts a gap filled by samples from elsewhere (review round 6, point 4). Every
    iteration must be finite.
    """
    it = np.asarray(it, dtype=float)
    if not np.all(np.isfinite(it)):
        return False
    expected = np.arange(end - span + every, end + 1, every, dtype=float)
    return bool(np.array_equal(it[it > end - span], expected))


def window_stats(it: np.ndarray, temps: np.ndarray, window: int, every: int | None = None) -> dict:
    """Mean over the last window, half its range, and the change from the window before.

    Unset samples (|T| > UNSET_C) become NaN before averaging, so they never count as a temperature. An
    unset sample in the last window makes all three values NaN; one only in the window before makes the
    drift NaN and leaves the mean and half-range. DC-07b's run checks refuse a run with any NaN.
    With ``every`` (iterations between samples), the last two windows must hold every scheduled sample
    (``scheduled``): the iterations themselves are compared, not only their count.
    """
    temps = np.where(np.abs(temps) > UNSET_C, np.nan, temps)
    end = it[-1]
    last = temps[it > end - window]
    prev = temps[(it > end - 2 * window) & (it <= end - window)]
    if not len(last) or not len(prev):
        raise ValueError("history shorter than two windows")
    if every and not scheduled(it, end, 2 * window, every):
        raise ValueError(f"the last two {window}-iteration windows do not hold the samples every {every} "
                         f"iterations through {end:g} ({len(prev)} and {len(last)} rows)")
    return {"mean": last.mean(0), "half_range": 0.5 * (last.max(0) - last.min(0)),
            "drift": last.mean(0) - prev.mean(0)}


def _patch_rows(case: Path, function: str) -> np.ndarray | None:
    """Every (iteration, value) row of a surfaceFieldValue output, joined over its time folders.

    A restart writes its rows into a new time folder (``postProcessing/<function>/<start>``), so the
    folders are read in time order and joined, as ``probe_history`` does for the probes (review round 7,
    point 5). None (missing) when there is no file, a row is not one iteration and one number, or a folder
    starts at or before the iteration where the previous one ends (an overlap: no row is chosen between
    two). Gaps are left to ``scheduled``.
    """
    files = sorted((case / "postProcessing" / function).glob("*/surfaceFieldValue.dat"),
                   key=lambda p: float(p.parent.name))
    rows: list[list[float]] = []
    for path in files:
        part = []
        for line in path.read_text(encoding="utf-8").splitlines():
            if not line.strip() or line.startswith("#"):
                continue
            words = line.split()
            if len(words) != 2:
                return None
            try:
                part.append([float(w) for w in words])
            except ValueError:
                return None
        if part and rows and not part[0][0] > rows[-1][0]:
            return None
        rows += part
    return np.array(rows) if rows else None


def patch_series(case: Path, function: str, end: int, window: int, every: int = PROBE_EVERY) -> np.ndarray | None:
    """The values of a surfaceFieldValue output at end - window + every, ..., end, in that order.

    The window must hold every scheduled sample (``scheduled``), each finite; otherwise the series is
    missing (None). A stale file that stops early, or has a gap, is therefore never averaged (review round
    6, point 3). The series of two outputs written on the same schedule are paired sample by sample.
    """
    table = _patch_rows(case, function)
    if table is None or not scheduled(table[:, 0], end, window, every):
        return None
    vals = table[table[:, 0] > end - window, 1]
    return vals if np.all(np.isfinite(vals)) else None


def patch_value(case: Path, function: str, end: int, window: int, every: int = PROBE_EVERY) -> float:
    """Mean of ``patch_series`` (NaN when it is missing); the run checks of DC-07b refuse a NaN."""
    vals = patch_series(case, function, end, window, every)
    return math.nan if vals is None else float(vals.mean())


def cooler_return(case: Path, end: int, window: int, cp: float, supply_k: float) -> dict:
    """Return-air mass flow (kg/s), temperature (K) and removed heat (W) over the final window.

    The heat is cp times the mean of the paired per-iteration products m_i (T_i - supply), the heat that
    leaves over the window. The product of the two means differs from it by cp times the covariance of
    m and T over the window (review round 7, point 4). Each value is NaN when its series is missing.
    """
    m = patch_series(case, "inrowInletFlow", end, window)      # kg/s leaving the room through the cooler return
    t = patch_series(case, "inrowInletT", end, window)          # flow-weighted return temperature (K)
    heat = (float(cp * np.mean(np.asarray(m) * (np.asarray(t) - supply_k)))
            if m is not None and t is not None and np.shape(m) == np.shape(t) else math.nan)
    return {"m": math.nan if m is None else float(np.mean(m)), "t": math.nan if t is None else float(np.mean(t)),
            "heat": heat}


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


def convergence_ratio(fine_to_coarse: list[float]) -> float:
    """R = (medium - fine) / (coarse - medium); monotone convergence needs 0 < R < 1."""
    f1, f2, f3 = fine_to_coarse
    return (f2 - f1) / (f3 - f2) if f3 != f2 else math.inf


# The ladder's three-grid method (llm-wiki PR 1197) needs a constant refinement ratio of at least 1.3.
# Cartesian grids with whole cell counts cannot match exactly, so "constant" is taken as the two ratios
# agreeing within this relative tolerance (a local choice; the ladder gives none).
MIN_RATIO, RATIO_TOLERANCE = 1.3, 0.01


def grid_set(cells: list[int]) -> dict:
    """Refinement ratios (cells^1/3) of a coarse-to-fine grid set and whether they meet the ladder's condition."""
    r = [(cells[i + 1] / cells[i]) ** (1 / 3) for i in range(len(cells) - 1)]
    constant = abs(r[0] / r[1] - 1) <= RATIO_TOLERANCE
    least = min(r) >= MIN_RATIO
    return {"cells": list(cells), "ratios_coarse_to_fine": r, "constant_ratio": constant,
            "ratio_at_least_1p3": least, "met": constant and least}


# What the ladder's three-grid method (llm-wiki PR 1197) needs before a GCI-based ladder verdict, and this
# driver does not supply; until each is supported every ladder verdict is unresolved (review round 5).
LADDER_GAPS = (
    "observed order of accuracy not checked against the formal order: the method requires it near the formal "
    "order before a GCI, and these runs use first-order upwind convection (bounded Gauss upwind)",
    "the GCI-to-standard-uncertainty conversion (half the GCI, order capped at 2) is a local choice the "
    "method does not justify",
    "input (boundary-condition) and sensor-placement uncertainties are not estimated",
)


def apply_grid_requirement(comp: dict, cells: list[int]) -> dict:
    """Record the grid conditions and withhold every ladder verdict; keep the local diagnostics.

    ``cells`` are the grid sizes, coarse to fine. The ladder (llm-wiki PR 1197) needs a constant
    refinement ratio of at least 1.3, monotone convergence, an observed order near the formal order, a
    justified GCI conversion and the input and placement uncertainties. This driver checks only the first
    two, so every ladder verdict (each sensor, the bias and the rung) is unresolved, whatever the grids;
    ``ladder_unresolved_because`` names the gaps. Two local diagnostics are kept beside it and are not
    ladder verdicts: ``monotone_verdict`` (the GCI of ``htlib.gci`` on these grids, whatever their ratios,
    where 0 < R < 1) and ``local_verdict`` (also the 3 x spread substitute where the grids are not
    monotone). Idempotent: it can be applied again to a stored comparison.

    Where the grids show no order, ``compare`` leaves the check without an uncertainty (``k_u_val`` None)
    and keeps the 3 x spread interval as ``screening_diagnostic``; the spread diagnostic is then taken from
    that interval.
    """
    gs = grid_set(cells)
    comp["grid_set"] = gs
    rows = comp["rows"]
    for r in rows:
        ratio = convergence_ratio(r["numerical"]["values_fine_to_coarse"])
        mono = r["numerical"]["status"] == "monotone" and 0 < ratio < 1
        r["convergence_ratio"], r["monotone"] = ratio, mono
        r.pop("grid_requirement_met", None)          # round 4 field: a verdict no longer follows from it
        sd = r.get("screening_diagnostic")
        for key in ("check", "check_alt_accuracy"):
            ch = r[key]
            if "local_verdict" not in ch:
                ch["local_verdict"] = (_spread_verdict(ch, sd) if ch["k_u_val"] is None and sd else ch["verdict"])
            ch["monotone_verdict"] = ch["local_verdict"] if mono else "unresolved"
            ch["verdict"] = "unresolved"
    bias = comp["mean_bias"]          # its u_num averages every sensor
    bias["local_verdict"] = bias.get("local_verdict", bias["verdict"])
    bias["monotone_verdict"] = bias["local_verdict"] if all(r["monotone"] for r in rows) else "unresolved"
    bias["verdict"] = "unresolved"
    why = [] if gs["met"] else ["refinement ratios not constant within 1 % and at least 1.3"]
    not_mono = [r["unit"] for r in rows if not r["monotone"]]
    if not_mono:
        why.append("grids not monotone (0 < R < 1) at " + ", ".join(f"{u}U" for u in not_mono))
    comp["ladder_unresolved_because"] = why + list(LADDER_GAPS)
    comp.pop("grid_requirement_unmet", None)
    band = rows[0]["check"]["tolerance"]
    beyond = [r for r in rows if abs(r["E_k"]) - _local_k_u_val(r) > band]
    comp["outside_band_beyond_uncertainty"] = []                 # no ladder uncertainty is resolved
    comp["outside_band_beyond_monotone_uncertainty"] = [r["unit"] for r in beyond if r["monotone"]]
    comp["outside_band_beyond_local_uncertainty"] = [r["unit"] for r in beyond]
    # cut in review round 7, point 1: it was labelled "3 x spread for every sensor" but used the GCI at the
    # monotone sensors, so it was the spread diagnostic's list again (20U, 38U); 3 x spread everywhere gives 38U
    comp.pop("outside_band_beyond_screening_diagnostic", None)

    def counts(key: str) -> dict:
        v = [r["check"][key] for r in rows]
        return {x: v.count(x) for x in ("pass", "fail", "unresolved")}

    comp["verdict_counts"] = counts("verdict")
    comp["monotone_verdict_counts"], comp["local_verdict_counts"] = counts("monotone_verdict"), counts("local_verdict")
    comp["rung"] = "unresolved"
    return comp


def _spread_verdict(check: dict, sd: dict) -> str:
    """Verdict of ``check``'s interval with the 3 x spread uncertainty of ``sd`` (a local diagnostic only)."""
    k = sd["k_u_val"] / sd["u_val"]
    return interval_check(check["E"], sd["u_num"], check["u_D"], check["tolerance"], k)["verdict"]


def _local_k_u_val(row: dict) -> float:
    """k u_val of the 1 K check, or of the 3 x spread diagnostic where the grids give no uncertainty."""
    ku = row["check"]["k_u_val"]
    return row["screening_diagnostic"]["k_u_val"] if ku is None else ku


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


def run_record(case: Path, cfg: dict, refuse_unset: bool = True) -> dict:
    """Reduce one finished run; raises ValueError on a probe history that is not complete.

    The probe history must end at the set-up's iteration count (the benchmark count of the case's grid when
    the set-up records none) and hold, over both averaging windows, each iteration every PROBE_EVERY exactly
    once and in order: rows repeated by a restart, gaps and reordering are refused, never averaged. The
    iterations of the whole history must increase. With ``refuse_unset`` (DC-07), an unset (-VGREAT) or
    nonfinite sensor sample in those windows is refused; DC-07b passes False, takes the NaN that
    ``window_stats`` gives and fails the run in its own run checks. The same holds for a missing cooler
    history (``cooler_return``): DC-07 refuses it, so a record with a NaN never reaches DOC (review
    round 7, point 6); DC-07b fails the run as missing data.

    The manifest must record the set-up's iteration count: a set-up of 30 iterations under a 4000-iteration
    manifest would otherwise pass ``run_problems``, which sees only the manifest (review round 7, point 6).
    """
    setup_rec = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    end = setup_rec["iterations"] if "iterations" in setup_rec else benchmark_iterations()[setup_rec["grid"]]
    if not _whole(end) or end <= 0:
        raise ValueError(f"{case.name}: set-up iteration count {end!r} is not a positive whole number")
    end = int(end)
    window = min(cfg["average_window"], end // 3)
    n = len(cfg["sensors"]["Z_m"])
    it, temps = probe_history(case, n + LINE_N)
    if int(it[-1]) != end:
        raise ValueError(f"{case.name}: probes end at iteration {int(it[-1])}, need {end}")
    want = np.arange(end - 2 * window + PROBE_EVERY, end + 1, PROBE_EVERY)   # both windows, every sample once
    got = it[it > end - 2 * window]                # file order kept: repeats, gaps and reordering all differ
    if got.shape != want.shape or np.any(got != want):
        raise ValueError(f"{case.name}: iterations {int(want[0])}-{end} hold {len(got)} probe rows, "
                         f"{len(np.unique(got))} distinct; need each of the {len(want)} every {PROBE_EVERY} "
                         f"iterations once, in order (the last two windows do not hold the samples every "
                         f"{PROBE_EVERY} iterations through {end})")
    if np.any(np.diff(it) <= 0):
        raise ValueError(f"{case.name}: probe iterations do not increase (a repeated or reordered row)")
    if refuse_unset:
        sensors = temps[it > end - 2 * window, :n]
        bad = ~np.isfinite(sensors) | (np.abs(sensors) > NO_READING_C)
        if bad.any():              # an unset sensor (-VGREAT) or NaN is refused, never averaged
            units = [cfg["sensors"]["rack_unit"][j] for j in np.unique(np.nonzero(bad)[1])]
            raise ValueError(f"{case.name}: sensor(s) at {units}U have {int(bad.sum())} unset or nonfinite "
                             f"samples in iterations {int(want[0])}-{end}")
    try:
        man = json.loads((case / "manifest.json").read_text(encoding="utf-8"))
    except (OSError, ValueError) as err:
        raise ValueError(f"{case.name}: no readable manifest.json") from err
    if not isinstance(man, dict) or not _whole(man.get("iterations")) or int(man["iterations"]) != end:
        raise ValueError(f"{case.name}: manifest records {man.get('iterations') if isinstance(man, dict) else man!r} "
                         f"iterations, the set-up {end}")
    st = window_stats(it, temps, window, PROBE_EVERY)
    unset_line = (np.abs(temps[it > end - window, n:]) > NO_READING_C).any(0)   # probe outside every cell
    # the cooler return over the same final window, sampled at the same iterations as the probes
    cool = cooler_return(case, end, window, cfg["air"]["cp"], cfg["cooler"]["supply_k"])
    if refuse_unset and not all(math.isfinite(cool[k]) for k in ("m", "t", "heat")):
        raise ValueError(f"{case.name}: the cooler return history (inrowInletFlow, inrowInletT) does not hold "
                         f"every sample every {PROBE_EVERY} iterations from {end - window + PROBE_EVERY} to {end}")
    mesh = setup_rec["mesh"]          # the rack probes come first (layout checked in probe_history)
    return {"variant": setup_rec["variant"], "grid": setup_rec["grid"], "cells": mesh["cells"],
            "sensor_c": st["mean"][:n].tolist(), "sensor_half_range_k": st["half_range"][:n].tolist(),
            "sensor_drift_k": st["drift"][:n].tolist(),
            "line_c": [None if unset else float(v) for unset, v in zip(unset_line, st["mean"][n:])],  # -1e300: probe not in a cell
            "return_c": cool["t"] - 273.15, "power_w": setup_rec["total_power_w"],
            "cooler_heat_w": cool["heat"], "return_mass_flow_kg_s": cool["m"], "servers": setup_rec["servers"],
            "manifest": man,
            "final_residuals": ht.final_residuals(case / "log.buoyantSimpleFoam"),
            "mesh": {k: mesh[k] for k in ("spacing_m", "lattice", "cells", "fluid_volume_m3", "baffle_faces",
                                          "sealed_cells_removed", "patches") if k in mesh}}


def authors_at(z_rel: np.ndarray, line: np.ndarray) -> list[float | None]:
    """The authors' CFD line (columns T, arc length) at the sensor heights; None outside its range.

    np.interp repeats the end value beyond the last point, which would report the line's top
    (z = 1.900 m) as the value at 42U (z = 1.9569 m), so heights the line does not reach are missing.
    """
    z, t = line[:, 1], line[:, 0]
    if np.any(np.diff(z) < 0):
        raise ValueError("the authors' line is not ordered by height")
    return [float(np.interp(zi, z, t)) if z[0] <= zi <= z[-1] else None for zi in np.asarray(z_rel, float)]


def authors_line(ref: Path, cfg: dict) -> dict:
    """The authors' CFD line at the sensor heights (None beyond its extent) and its stored samples, in the
    same form as ``finish`` writes them."""
    line = np.genfromtxt(ref / AUTHORS_LINE, delimiter=",", skip_header=1)
    return {"authors_cfd_c": authors_at(np.array(cfg["sensors"]["Z_m"]), line),
            "authors_cfd_line": {"z_rel_extent_m": [float(line[0, 1]), float(line[-1, 1])], "points": len(line),
                                 "z_rel_m": line[::10, 1].tolist(), "t_c": line[::10, 0].tolist()}}


def reduce(root: Path, cfg: dict) -> dict:
    """Reduce the five runs into the stored record. With any run missing, misfiled (other variant or grid),
    short of its benchmark iteration count or with unfilled averaging windows, nothing under DOC is
    touched: the runs found and the problems go to ``root/results.partial.json`` and the call fails."""
    runs, problems = {}, []
    for name in RUNS:
        if not (root / name / "manifest.json").is_file():
            continue
        variant, grid = name.split("-", 1)
        if not owns_case(root / name, grid, variant):
            # a DC-07b run (its dc07b_variant key) or extension has the same folder name; run_record would drop
            # the key and publish it as the base run (review round 8, point 1)
            problems.append(f"{name}: not this driver's {variant} {grid} run (case_setup.json does not name "
                            f"exactly variant {variant} and grid {grid}, or it is an extension)")
            continue
        try:
            runs[name] = run_record(root / name, cfg)
        except ValueError as exc:
            problems.append(str(exc))
    problems += run_problems(runs)
    if problems:
        ht.write_json(root / "results.partial.json", json_safe({"runs": runs, "problems": problems}))
        raise RuntimeError(f"{len(problems)} problem(s): {'; '.join(problems)}; "
                           f"partial output in {root / 'results.partial.json'}, stored results unchanged")
    ref = root / "ref"
    meas = sensor_log(ref / SENSOR_FILE)
    pub = np.genfromtxt(ref / PUBLISHED, delimiter=",", skip_header=1)
    units = cfg["sensors"]["rack_unit"]
    if measured_problems(meas, cfg) or [int(u) for u in pub[:, 0]] != units:
        raise RuntimeError(f"sensor order differs from case.yaml: {'; '.join(measured_problems(meas, cfg))}")
    out = {"measured": meas, "published_file": {"retrofitted_column_c": pub[:, 3].tolist(),
                                                "previous_column_c": pub[:, 2].tolist()},
           "cooler_log": cooler_log(ref / COOLER_LOG), "runs": runs, "cooler_heat_basis": HEAT_PAIRED}
    return finish(root, cfg, out)


def recompare(root: Path, cfg: dict) -> dict:
    """Redo the comparison from the stored results.json (runs, measured means) and the authors' line file.

    Needs only ``data.tar.xz`` under ``root/ref``; the solver fields are not read.
    """
    out = json.loads((DOC / "results.json").read_text(encoding="utf-8"))
    out.pop("comparison", None)
    return finish(root, cfg, out)


def _checked(cfg: dict, out: dict) -> None:
    """Refuse a record that cannot be published: a depleted or mismatched run set, or measured means that
    are not the configured sensors (review round 8, point 2)."""
    problems = run_problems(out.get("runs", {})) + measured_problems(out.get("measured"), cfg)
    if problems:                   # never replace the stored benchmark with a depleted or mismatched one
        raise RuntimeError(f"{'; '.join(problems)}; stored results unchanged")


def publish(cfg: dict, out: dict) -> dict:
    """Write results.json, results.md and profiles.png from ``out``; returns the record as written.

    Non-finite numbers (an undefined grid ratio R where medium equals coarse) are stored as null and shown
    as n/a (review round 8, point 5). The tables are formed and the figure drawn before results.json and
    results.md are replaced, so a failure there leaves them as they were (point 4).
    """
    out = json_safe(out)
    text = tables_text(cfg, out)
    plot(cfg, out)
    ht.write_json(DOC / "results.json", out)
    (DOC / "results.md").write_text(text, encoding="utf-8")
    return out


def finish(root: Path, cfg: dict, out: dict) -> dict:
    _checked(cfg, out)
    line = np.genfromtxt(root / "ref" / AUTHORS_LINE, delimiter=",", skip_header=1)
    z_rel = np.array(cfg["sensors"]["Z_m"])
    out["authors_cfd_c"] = line_at(z_rel, line[:, 1], line[:, 0])     # None beyond the line's extent
    out["authors_cfd_line"] = {"z_rel_extent_m": [float(line[0, 1]), float(line[-1, 1])], "points": len(line),
                               "z_rel_m": line[::10, 1].tolist(), "t_c": line[::10, 0].tolist()}
    out["comparison"] = compare(cfg, out)
    return publish(cfg, out)


def retable(root: Path, cfg: dict) -> dict:
    """Read the authors' line again from ``root/ref`` and refresh what depends on it; no solver, no run data.

    The stored runs and the grid comparison, with every decision in it, stay as reduced from the
    full-precision run files: results.json keeps 6 significant figures, so recomputing R, the monotone
    decision or a verdict here could change them without a new run (review round 8, point 3; the re-applied
    grid requirement was cut). Only the row of the error summary that uses the authors' line is formed
    again, with the sensors each set covers, and the refinement ratios from the whole cell counts. Without
    ``root/ref`` the stored authors' line is kept.
    """
    out = json.loads((DOC / "results.json").read_text(encoding="utf-8"))
    _checked(cfg, out)
    fresh_line = (root / "ref" / AUTHORS_LINE).is_file()
    if fresh_line:
        out |= authors_line(root / "ref", cfg)
    if "comparison" in out:
        stored, fresh = out["comparison"]["error_summary"], error_summary(out)
        for name, row in stored.items():
            row["n"], row["excluded_units"] = fresh[name]["n"], fresh[name]["excluded_units"]
        if fresh_line:             # the stored row came from the full-precision line; keep it otherwise
            stored[AUTHORS_SET] = fresh[AUTHORS_SET]
        # the refinement ratios come from the whole cell counts, so they are exact here (Table 3 shows 6 decimals)
        out["comparison"]["grid_set"] = grid_set([out["runs"][f"table1-{g}"]["cells"] for g in cfg["grid"]["levels"]])
    return publish(cfg, out)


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
    return apply_grid_requirement({
            "rows": rows, "outside_band_beyond_uncertainty": beyond, "error_summary": error_summary(out),
            "mapping_check_medium_vs_authors_mesh": mesh_check, "mean_bias": bias,
            "mean_abs_error_k": float(np.abs(errors).mean()),
            "max_abs_error_k": float(np.abs(errors).max()), "rms_error_k": float(np.sqrt((errors ** 2).mean())),
            "verdict_counts": {v: verdicts.count(v) for v in ("pass", "fail", "unresolved")},
            "grid_status_counts": {s: sum(r["numerical"]["status"].startswith(s) for r in rows)
                                   for s in ("monotone", "oscillatory", "no order")},
            "rung": "pass" if all(v == "pass" for v in verdicts) and bias["verdict"] == "pass" else
                    ("fail" if "fail" in verdicts or bias["verdict"] == "fail" else "unresolved")}, cells)


def error_summary(out: dict) -> dict:
    """Bias, mean |E| and max |E| (K) of every temperature set against the 2-hour measured means.

    A set with no value at a sensor (None: outside the authors' line) is compared on its covered sensors
    only; ``n`` is that count and the denominator of every figure.
    """
    meas = np.array(out["measured"]["mean_c"])
    sets = {"published file (retrofitted column)": out["published_file"]["retrofitted_column_c"],
            "published file (previous column)": out["published_file"]["previous_column_c"],
            AUTHORS_SET: out["authors_cfd_c"]}
    sets |= {name: r["sensor_c"] for name, r in out["runs"].items()}
    res = {}
    for name, vals in sets.items():
        ok = np.array([v is not None for v in vals])
        e = np.array([v for v in vals if v is not None], float) - meas[ok]
        res[name] = {"bias_k": float(e.mean()), "mean_abs_k": float(np.abs(e).mean()), "max_abs_k": float(np.abs(e).max()),
                     "within_1p5_k": int((np.abs(e) <= 1.5).sum()), "n": int(ok.sum()),
                     "excluded_units": [u for u, o in zip(out["measured"]["unit"], ok) if not o]}
    return res


def _f(x: float | None, n: int = 2) -> str:
    """``x`` to ``n`` decimals; n/a for a missing or undefined value (null in results.json)."""
    return f"{x:.{n}f}" if _number(x) and math.isfinite(x) else "n/a"


HEAT_PAIRED = "mean of the per-iteration products"     # out["cooler_heat_basis"] of a record reduced since round 7


def heat_basis(out: dict) -> str:
    """How the stored cooler heat was formed, for the table captions (review round 7, point 4)."""
    if out.get("cooler_heat_basis") == HEAT_PAIRED:
        return ("Cooler heat: cp x the mean over the final window of the paired per-iteration products "
                "return mass flow x (return - supply).")
    return ("Cooler heat: these stored runs were reduced before review round 7 as cp x (mean return mass flow) x "
            "(mean return - supply) over the final window; that differs from the heat leaving over the window by cp "
            "x the covariance of mass flow and return temperature, which the stored means cannot recover. A new "
            "reduce uses the mean of the per-iteration products.")


def tables_text(cfg: dict, out: dict) -> str:
    """The text of results.md; writes nothing."""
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
    lines += ["", "Table 1. Runs. Balance is the heat the cooler removes against the heat put into the servers; the "
              "walls are adiabatic. " + heat_basis(out), ""]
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
    lines += ["", "Table 2. Rack-3 rear temperatures. Measured: 2-hour mean of the door-closed NetBotz log "
              "(721 samples at 0.1 Hz). Published file: retrofitted column of exhaust_temp.csv. Authors' CFD: "
              "their data.csv line at the same heights; n/a where the sensor lies above the line's end "
              f"(z rel {out['authors_cfd_line']['z_rel_extent_m'][1]} m), with no extrapolation.", ""]
    if "comparison" in out:
        c = out["comparison"]
        gs = c["grid_set"]
        lines += ["| U | E fine (K) | Grid status | R | U_num (K) | 3 x spread (K, diagnostic) | u_val (K) | k u_val (K) | "
                  "\\|E\\| + k u_val (K) | Verdict (1 K sensor) | Monotone-grid diagnostic | Spread diagnostic | "
                  "Verdict (2 K sensor) |",
                  "|---:|---:|---|---:|---:|---:|---:|---:|---:|---|---|---|---|"]
        for r in c["rows"]:
            ch, num = r["check"], r["numerical"]

            def opt(v):
                return "n/a" if v is None else _f(v)
            lines.append(f"| {r['unit']} | {_f(r['E_k'])} | {num['status'].split(':')[0]} | "
                         f"{_f(r['convergence_ratio'], 3)} | {opt(num['U_num_k'])} | "
                         f"{'n/a' if num['U_num_k'] is not None else _f(num['U_num_screening_k'])} | {opt(ch['u_val'])} | {opt(ch['k_u_val'])} | "
                         f"{opt(None if ch['k_u_val'] is None else abs(ch['E']) + ch['k_u_val'])} | {ch['verdict']} | "
                         f"{ch['monotone_verdict']} | {ch['local_verdict']} | {r['check_alt_accuracy']['verdict']} |")
        b, vc = c["mean_bias"], c["verdict_counts"]
        mc, lc = c["monotone_verdict_counts"], c["local_verdict_counts"]
        ratios = ", ".join(f"{x:.6f}" for x in gs["ratios_coarse_to_fine"])
        lines += ["", f"Table 3. Fine-grid error against the 1.5 K band, k = {cfg['band']['coverage_k']} "
                  "(screening rule of this PR: U_num = GCI with factor 1.25 and order capped at 2 (shown); "
                  "u_num = U_num / 2 enters u_val; no input or probe-placement uncertainty). A sequence with no grid order (oscillatory or "
                  "divergent) gives no U_num; its 3 x spread is shown as a diagnostic only. "
                  f"Ladder verdict: {vc['pass']} pass, {vc['fail']} fail, {vc['unresolved']} unresolved. The "
                  "ladder's three-grid method needs a constant refinement ratio of at least 1.3, monotone "
                  "convergence, an observed order near the formal order, a justified GCI conversion and the input "
                  "and placement uncertainties; this driver supplies only the first two checks, so every ladder "
                  "verdict is unresolved. Refinement "
                  f"ratios (cells^1/3, coarse to medium, medium to fine): {ratios}; "
                  + ("constant" if gs["constant_ratio"] else "not constant") + " within 1 %; "
                  + ("each" if gs["ratio_at_least_1p3"] else "not each") + " at least 1.3."
                  + " R = (medium - fine) / (coarse - medium). Two local diagnostics, not ladder verdicts: "
                  "monotone-grid (GCI on these grids, order capped at 2, where 0 < R < 1; otherwise "
                  f"unresolved): {mc['pass']} pass, {mc['fail']} fail, {mc['unresolved']} unresolved; spread "
                  f"(also 3 x the grid spread where not monotone): {lc['pass']} pass, {lc['fail']} fail, "
                  f"{lc['unresolved']} unresolved. "
                  f"Mean bias {_f(b['E'])} K against 0.5 K: {b['verdict']} (k u_D alone = {_f(b['k_u_D'])} K). "
                  f"Mean |E| {_f(c['mean_abs_error_k'])} K, RMS {_f(c['rms_error_k'])} K, "
                  f"max |E| {_f(c['max_abs_error_k'])} K. |E| beyond 1.5 K + k u_val: ladder "
                  f"{', '.join(f'{u}U' for u in c['outside_band_beyond_uncertainty']) or 'none'}; monotone-grid "
                  f"diagnostic {', '.join(f'{u}U' for u in c['outside_band_beyond_monotone_uncertainty']) or 'none'}; "
                  f"spread diagnostic {', '.join(f'{u}U' for u in c['outside_band_beyond_local_uncertainty']) or 'none'}. "
                  f"Rung: {c['rung']}.", ""]
        lines += ["| Temperature set | Bias (K) | Mean abs error (K) | Max abs error (K) | Sensors within 1.5 K |",
                  "|---|---:|---:|---:|---:|"]
        for name, e in c["error_summary"].items():
            lines.append(f"| {name} | {_f(e['bias_k'])} | {_f(e['mean_abs_k'])} | {_f(e['max_abs_k'])} | "
                         f"{e['within_1p5_k']} of {e['n']} |")
        port = c.get("mapping_check_medium_vs_authors_mesh")
        lines += ["", "Table 4. Every temperature set against the 2-hour measured means at the twelve sensors "
                  "(error only; no uncertainty)." + (
                      " Each set is compared on the sensors it covers (the authors' CFD line ends below 42U)."
                      f" Mesh sensitivity (same solver set-up, so not a port-fidelity check): with the authors' "
                      f"file inputs the medium Cartesian grid differs from the authors' own mesh by at most "
                      f"{_f(port['max_abs_k'])} K at {port['max_abs_unit']}U (mean {_f(port['mean_k'])} K); "
                      f"over the previous averaging window that sensor differs by "
                      f"{_f(port['previous_delta_at_last_max_unit_k'])} K, and the largest difference is "
                      f"{_f(port['max_abs_previous_window_k'])} K at {port['max_abs_previous_window_unit']}U."
                      if port else ""), ""]
    return "\n".join(lines) + "\n"


def plot(cfg: dict, out: dict) -> None:
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    z0 = cfg["sensors"]["z0_m"]
    fig, ax = plt.subplots(figsize=(6.0, 5.0))
    zs = np.array(cfg["sensors"]["Z_m"]) + z0
    ax.errorbar(out["measured"]["mean_c"], zs, xerr=cfg["band"]["sensor_accuracy_k"], fmt="ks", ms=4,
                label="measured, 2 h mean (bar: 1 K accuracy)")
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
    fig.savefig(DOC / "profiles.png", dpi=110)
    plt.close(fig)


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("command", choices=["fetch", "geometry", "mesh", "run", "reduce", "retable", "recompare"])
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
    elif a.command == "retable":
        retable(a.root, cfg)
    elif a.command == "recompare":
        recompare(a.root, cfg)
    else:
        reduce(a.root, cfg)


if __name__ == "__main__":
    main()
