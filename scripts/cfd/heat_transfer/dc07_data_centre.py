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

The raw downloads, meshes and fields stay under ``--root``; only the reduced
results in ``docs/domains/cfd/runs/dc-07-data-centre`` are kept in git.
"""

from __future__ import annotations

import argparse
import ast
import hashlib
import json
import math
import re
import shutil
import tarfile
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
PROBE_EVERY = 10      # iterations between probe samples


def load() -> dict:
    return yaml.safe_load((DOC / "case.yaml").read_text(encoding="utf-8"))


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
    text = path.read_text()
    m = re.search(r"internalField\s+nonuniform List<\w+>\s*\n(\d+)\n\(", text)
    body = text[m.end(): text.index("\n)\n", m.end())]
    arr = np.array(re.sub(r"[()]", " ", body).split(), dtype=float)
    return arr.reshape(-1, 3) if vector else arr


def _boundary(mesh: Path) -> list[tuple[str, str, int, int]]:
    text = (mesh / "boundary").read_text()
    return [(n, t, int(a), int(b)) for n, t, a, b in re.findall(
        r"\n    (\w+)\n    \{[^}]*?type\s+(\w+);[^}]*?nFaces\s+(\d+);\s*startFace\s+(\d+);", text)]


def boundary_faces(mesh: Path) -> dict:
    """Centre, area vector and patch index of every boundary face of an ASCII polyMesh."""
    patches = _boundary(mesh)
    start = min(p[3] for p in patches)
    end = max(p[3] + p[2] for p in patches)
    text = (mesh / "points").read_text()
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
    text = (mesh / "cellZones").read_text()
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
    for m in re.finditer(r"\n(\w+)\n\{(.*?)\n\}", path.read_text(), re.S):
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
    """Read the authors' mesh once: cell centres and volumes, wall faces, zones -> root/geometry.npz."""
    src = root / "ref" / CASE_REL
    case = root / "authors-mesh"
    case.mkdir(parents=True, exist_ok=True)
    (case / "constant").mkdir(exist_ok=True)
    link = case / "constant/polyMesh"
    if not link.exists():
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
    summary["checkMesh"] = ht.mesh_quality(case / "log.checkMesh")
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
    text = path.read_text()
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


MESH_MARK = ".dc07-mesh"     # written first into every mesh folder this script builds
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
        mark = json.loads(path.read_text())
    except ValueError:
        return False
    return isinstance(mark, dict) and mark.get("grid") == grid and mark.get("writer") == MESH_WRITER


def build_mesh(root: Path, cfg: dict, grid: str) -> dict:
    case = root / f"mesh-{grid}"
    if case.is_symlink() or (case.exists() and not owned_mesh(case, grid)):
        raise RuntimeError(f"{case} exists and is not a {grid} mesh written by this script; remove it by hand")
    geo = dict(np.load(root / "geometry.npz"))
    summary = json.loads((DOC / "authors_mesh.json").read_text())
    lo, hi = (np.array(v) for v in summary["bbox_m"])
    origin, n, h = lattice(cfg, grid, lo, hi)
    if case.exists():
        shutil.rmtree(case)
    (case / "system").mkdir(parents=True)
    (case / MESH_MARK).write_text(json.dumps({"grid": grid, "writer": MESH_WRITER}))
    top = origin + h * n
    verts = [[origin[0] if i in (0, 3, 4, 7) else top[0], origin[1] if i in (0, 1, 4, 5) else top[1],
              origin[2] if i < 4 else top[2]] for i in range(8)]
    hexes = "(\n    hex (0 1 2 3 4 5 6 7) (%d %d %d) simpleGrading (1 1 1)\n)" % tuple(n)
    walls = "((0 4 7 3) (1 2 6 5) (0 1 5 4) (3 7 6 2) (0 3 2 1) (4 5 6 7))"
    text = ("FoamFile { version 2.0; format ascii; class dictionary; object blockMeshDict; }\n"
            "scale 1;\nvertices (" + " ".join("(%.6f %.6f %.6f)" % tuple(v) for v in verts) + ");\n"
            f"blocks {hexes};\nedges ();\nboundary\n(\n    walls {{ type wall; faces {walls}; }}\n"
            "    solids { type wall; faces (); }\n);\n")
    (case / "system/blockMeshDict").write_text(text)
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
        f"pointSync false;\npatches\n(\n{patches}\n);\n")
    ht.sh(case, env, "createPatch", ["createPatch", "-overwrite"])
    ht.sh(case, env, "checkMesh", ["checkMesh", "-constant"])
    if "Mesh has 3 solution (non-empty) directions" not in (case / "log.checkMesh").read_text():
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
    text = boundary.read_text()
    pat = re.compile(r"(\n    %s\n    \{\n\s*type\s+)empty;(\s*\n\s*inGroups\s+)[^;]*;" % patch)
    new, n = pat.subn(r"\1wall;\2List<word> 1(wall);", text)
    if n != 1 and f"{patch}\n    {{\n        type            wall" not in text:
        raise RuntimeError(f"patch {patch} not found as empty in {boundary}")
    boundary.write_text(new)


def _topo(case: Path, env: dict, actions: list[dict], tag: str) -> None:
    lines = ["FoamFile { version 2.0; format ascii; class dictionary; object topoSetDict; }", "actions", "("]
    for act in actions:
        lines.append("    { " + " ".join(f"{k} {v};" for k, v in act.items()) + " }")
    lines += [");", ""]
    (case / "system/topoSetDict").write_text("\n".join(lines))
    ht.sh(case, env, f"topoSet.{tag}", ["topoSet"])


def _patch_faces(log: Path) -> dict:
    """Patch -> face count from the patch-topology table of checkMesh."""
    table = log.read_text().split("Checking patch topology", 1)[1].split("\n\n", 1)[0]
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
SETUP_BODY_KEYS = frozenset({"writer", "iterations", "servers", "total_power_w", "mesh"})
EXTENSION_KEY = "extended_from"       # set by dc07b_cooler_boundary.py extend on its copies


def owned_case(case: Path, identity: dict, extension: bool = False) -> bool:
    """True only when ``case`` is a real folder whose case_setup.json names this driver and ``identity``.

    A case_setup.json alone proves nothing (any folder can carry one), so the writer must be this
    driver's and the record's identity keys must be exactly ``identity``, in both directions: a base run
    refuses a record with a caller's extra key (a DC-07b ``dc07b_variant``), and a caller refuses a record
    without its key. ``extension`` says whether the case is an extension copy (``extended_from``); a first
    run refuses an extension and the reverse (review round 6, point 2). Folders written before the writer
    was recorded are refused and are removed by hand, never by this script.
    """
    rec_path = case / "case_setup.json"
    if case.is_symlink() or not case.is_dir() or rec_path.is_symlink() or not rec_path.is_file():
        return False
    try:
        rec = json.loads(rec_path.read_text())
    except ValueError:
        return False
    if not isinstance(rec, dict) or rec.get("writer") != SETUP_WRITER or (EXTENSION_KEY in rec) != extension:
        return False
    named = {k: v for k, v in rec.items() if k not in SETUP_BODY_KEYS and k != EXTENSION_KEY}
    return named == identity


def setup(root: Path, cfg: dict, grid: str, variant: str, identity: dict | None = None) -> Path:
    """Write the case ``root/<variant>-<grid>``; ``identity`` adds a caller's keys to its set-up record.

    An existing folder there is replaced only when it is this driver's case with the same grid, variant
    and identity (``owned_case``); anything else is refused before any file is touched.
    """
    identity = {"grid": grid, "variant": variant} | (identity or {})
    auth = json.loads((DOC / "authors_mesh.json").read_text())
    if grid == "authors":          # port check: the authors' own snappyHexMesh grid and zones
        mesh_case = root / "ref" / CASE_REL
        mesh = {"cells": auth["cells"], "zones": {z: {"cells": v["cells"], "volume_m3": v["volume_m3"],
                                                      "depth_m": v["hi"][1] - v["lo"][1]}
                                                  for z, v in auth["zones"].items()}}
    else:
        mesh_case = root / f"mesh-{grid}"
        mesh = json.loads((mesh_case / "mesh.json").read_text())
    case = root / f"{variant}-{grid}"
    if (case.exists() or case.is_symlink()) and not owned_case(case, identity):
        raise RuntimeError(f"{case} exists and is not this script's {variant}-{grid} case "
                           f"({identity}); remove it by hand")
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
    iters = cfg["iterations"][grid]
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
    record = identity | {"writer": SETUP_WRITER, "iterations": iters, "servers": servers,
              "total_power_w": sum(s["power_w"] for s in servers), "mesh": mesh}
    (case / "case_setup.json").write_text(json.dumps(record, indent=2))
    return case


def run(root: Path, cfg: dict, grid: str, variant: str) -> dict:
    case = setup(root, cfg, grid, variant)
    env = ht.foam_env()
    split = cfg["decomposition"]
    ranks = split[0] * split[1] * split[2]
    ht.sh(case, env, "decomposePar", ["decomposePar", "-force"])
    seconds = ht.solve(case, env, "buoyantSimpleFoam", ranks)
    ht.sh(case, env, "reconstructPar", ["reconstructPar", "-latestTime"])
    cells = json.loads((case / "case_setup.json").read_text())["mesh"]["cells"]
    return ht.manifest(case, env, "buoyantSimpleFoam", ranks, split, seconds, cfg["iterations"][grid], cells)


# ---------------------------------------------------------------- reduce ---
def probe_history(case: Path, n_probes: int) -> tuple[np.ndarray, np.ndarray]:
    """Iterations and temperatures (deg C) at every probe from the probes output.

    Every row must hold the iteration and exactly ``n_probes`` values, and the iterations must increase:
    a missing probe column would shift every later probe into the wrong slot, and a repeated row would
    count one sample twice. Raises ValueError otherwise.
    """
    rows = []
    for path in sorted((case / "postProcessing/sensors").glob("*/T"), key=lambda p: float(p.parent.name)):
        for line in path.read_text().splitlines():
            if not line.strip() or line.startswith("#"):
                continue
            words = line.split()
            if len(words) != 1 + n_probes:
                raise ValueError(f"{path}: a row holds {len(words) - 1} values, not the {n_probes} probes "
                                 "of the set-up")
            rows.append([float(w) for w in words])
    if not rows:
        raise ValueError(f"{case.name}: no probe history")
    arr = np.array(rows)
    if np.any(np.diff(arr[:, 0]) <= 0):
        raise ValueError(f"{case.name}: probe iterations do not increase (a repeated or reordered row)")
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


def patch_value(case: Path, function: str, end: int, window: int, every: int = PROBE_EVERY) -> float:
    """Mean of a surfaceFieldValue output over the last ``window`` iterations through ``end``.

    The window must hold every scheduled sample (``scheduled``: end - window + every, ..., end), each row
    an iteration and one finite value; otherwise the value is missing (NaN), and the run checks of DC-07b
    refuse a run with a missing value. A stale file that stops early, or has a gap, is therefore never
    averaged (review round 6, point 3).
    """
    rows = []
    for line in ht.latest(case, function, "surfaceFieldValue.dat").read_text().splitlines():
        if not line.strip() or line.startswith("#"):
            continue
        words = line.split()
        try:
            rows.append([float(w) for w in words])
        except ValueError:
            return math.nan
        if len(words) != 2:
            return math.nan
    if not rows:
        return math.nan
    table = np.array(rows)
    if not scheduled(table[:, 0], end, window, every):
        return math.nan
    vals = table[table[:, 0] > end - window, 1]
    return float(vals.mean()) if np.all(np.isfinite(vals)) else math.nan


def interval_check(error: float, u_num: float, u_d: float, tol: float, k: float) -> dict:
    """Ladder rule: pass only if |E| + k u_val <= tol; unresolved when k u_val alone exceeds tol."""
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
    """
    gs = grid_set(cells)
    comp["grid_set"] = gs
    rows = comp["rows"]
    for r in rows:
        ratio = convergence_ratio(r["numerical"]["values_fine_to_coarse"])
        mono = r["numerical"]["status"] == "monotone" and 0 < ratio < 1
        r["convergence_ratio"], r["monotone"] = ratio, mono
        r.pop("grid_requirement_met", None)          # round 4 field: a verdict no longer follows from it
        for key in ("check", "check_alt_accuracy"):
            ch = r[key]
            ch["local_verdict"] = ch.get("local_verdict", ch["verdict"])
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
    beyond = [r for r in rows if abs(r["E_k"]) - r["check"]["k_u_val"] > band]
    comp["outside_band_beyond_uncertainty"] = []                 # no ladder uncertainty is resolved
    comp["outside_band_beyond_monotone_uncertainty"] = [r["unit"] for r in beyond if r["monotone"]]
    comp["outside_band_beyond_local_uncertainty"] = [r["unit"] for r in beyond]

    def counts(key: str) -> dict:
        v = [r["check"][key] for r in rows]
        return {x: v.count(x) for x in ("pass", "fail", "unresolved")}

    comp["verdict_counts"] = counts("verdict")
    comp["monotone_verdict_counts"], comp["local_verdict_counts"] = counts("monotone_verdict"), counts("local_verdict")
    comp["rung"] = "unresolved"
    return comp


def numerical_uncertainty(cells: list[int], rise: list[float]) -> dict:
    """Three-grid uncertainty of a temperature rise (K), coarse-to-fine lists.

    ``htlib.gci`` gives a percentage of the fine value (GCI with factor 1.25 and order capped at 2 when
    monotone, otherwise 3 x the spread). The standard uncertainty is taken as half of it.
    """
    rec = ht.gci(cells, rise)
    expanded = rec["uncertainty_pct"] / 100 * abs(rec["values_fine_to_coarse"][0])
    return rec | {"U_num_k": expanded, "u_num_k": expanded / 2}


def run_record(case: Path, cfg: dict) -> dict:
    """The reduced record of a finished run; raises ValueError on a probe history that is not complete.

    The history must hold all rack and line probes in every row and run through the set-up's last
    iteration, with every sample of the last two averaging windows.
    """
    setup_rec = json.loads((case / "case_setup.json").read_text())
    it, temps = probe_history(case, len(cfg["sensors"]["Z_m"]) + LINE_N)
    end = setup_rec["iterations"]
    if it[-1] != end:
        raise ValueError(f"{case.name}: probe history ends at iteration {it[-1]:g}, not at the set-up's {end}")
    window = min(cfg["average_window"], int(end) // 3)
    st = window_stats(it, temps, window, PROBE_EVERY)
    # the cooler return over the same final window, sampled at the same iterations as the probes
    m_out = patch_value(case, "inrowInletFlow", end, window)     # kg/s leaving the room through the cooler return
    t_ret = patch_value(case, "inrowInletT", end, window)
    mesh = setup_rec["mesh"]
    n = len(cfg["sensors"]["Z_m"])     # the rack probes come first (layout checked in probe_history)
    return {"variant": setup_rec["variant"], "grid": setup_rec["grid"], "cells": mesh["cells"],
            "sensor_c": st["mean"][:n].tolist(), "sensor_half_range_k": st["half_range"][:n].tolist(),
            "sensor_drift_k": st["drift"][:n].tolist(),
            "line_c": [float(v) if math.isfinite(v) else None for v in st["mean"][n:]],   # None: probe not in a cell
            "return_c": t_ret - 273.15, "power_w": setup_rec["total_power_w"],
            "cooler_heat_w": m_out * cfg["air"]["cp"] * (t_ret - cfg["cooler"]["supply_k"]),
            "return_mass_flow_kg_s": m_out, "servers": setup_rec["servers"],
            "manifest": json.loads((case / "manifest.json").read_text()),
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
    line = np.genfromtxt(ref / AUTHORS_LINE, delimiter=",", skip_header=1)
    return {"authors_cfd_c": authors_at(np.array(cfg["sensors"]["Z_m"]), line),
            "authors_cfd_z_range_m": [float(line[0, 1]), float(line[-1, 1])],
            "authors_cfd_line": {"z_rel_m": line[::10, 1].tolist(), "t_c": line[::10, 0].tolist()}}


def reduce(root: Path, cfg: dict) -> dict:
    ref = root / "ref"
    meas = sensor_log(ref / SENSOR_FILE)
    pub = np.genfromtxt(ref / PUBLISHED, delimiter=",", skip_header=1)
    units = cfg["sensors"]["rack_unit"]
    if meas["unit"] != units or [int(u) for u in pub[:, 0]] != units:
        raise RuntimeError("sensor order differs from case.yaml")
    runs = {}
    for variant, grids in (("table1", list(cfg["grid"]["levels"])), ("authors_file", ["medium", "authors"])):
        for g in grids:
            case = root / f"{variant}-{g}"
            if (case / "manifest.json").is_file():
                runs[f"{variant}-{g}"] = run_record(case, cfg)
    out = {"measured": meas, "published_file": {"retrofitted_column_c": pub[:, 3].tolist(),
                                                "previous_column_c": pub[:, 2].tolist()},
           **authors_line(ref, cfg), "cooler_log": cooler_log(ref / COOLER_LOG), "runs": runs}
    return finish(cfg, out)


def finish(cfg: dict, out: dict) -> dict:
    out.pop("comparison", None)
    if all(f"table1-{g}" in out["runs"] for g in cfg["grid"]["levels"]):
        out["comparison"] = compare(cfg, out)
    ht.write_json(DOC / "results.json", out)
    write_tables(cfg, out)
    plot(cfg, out)
    return out


def retable(root: Path, cfg: dict) -> dict:
    """Read the authors' line again from ``root/ref`` and refresh what depends on it; no solver, no run data.

    The stored runs and the grid comparison stay as reduced from the full-precision run files (results.json
    keeps 6 significant figures, so recomputing them here would move their last digits); only the row of
    the error summary that uses the authors' line is formed again, and the ladder's grid requirement is
    applied to the stored tests. Without ``root/ref`` the stored authors' line is kept.
    """
    out = json.loads((DOC / "results.json").read_text())
    if (root / "ref" / AUTHORS_LINE).is_file():
        out |= authors_line(root / "ref", cfg)
    if "comparison" in out:
        stored, fresh = out["comparison"]["error_summary"], error_summary(out)
        for name, row in stored.items():
            row["sensors_compared"] = fresh[name]["sensors_compared"]
        stored[AUTHORS_SET] = fresh[AUTHORS_SET]
        cells = [out["runs"][f"table1-{g}"]["cells"] for g in cfg["grid"]["levels"]]
        apply_grid_requirement(out["comparison"], cells)
    ht.write_json(DOC / "results.json", out)
    write_tables(cfg, out)
    plot(cfg, out)
    return out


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
        u_num = math.hypot(num["u_num_k"], runs[f"table1-{grids[-1]}"]["sensor_half_range_k"][i])
        u_d = math.hypot(band["sensor_accuracy_k"] / math.sqrt(3), meas["std_c"][i] / math.sqrt(meas["samples"]))
        u_d_alt = math.hypot(band["sensor_accuracy_alt_k"] / math.sqrt(3),
                             meas["std_c"][i] / math.sqrt(meas["samples"]))
        err = vals[-1] - meas["mean_c"][i]
        rows.append({"unit": unit, "measured_c": meas["mean_c"][i], "measured_std_k": meas["std_c"][i],
                     "cfd_c": vals, "E_k": err, "numerical": num,
                     "check": interval_check(err, u_num, u_d, band["per_sensor_k"], k),
                     "check_alt_accuracy": interval_check(err, u_num, u_d_alt, band["per_sensor_k"], k)})
    errors = np.array([r["E_k"] for r in rows])
    u_num_mean = float(np.mean([r["check"]["u_num"] for r in rows]))
    bias = interval_check(float(errors.mean()), u_num_mean, band["sensor_accuracy_k"] / math.sqrt(3),
                          band["mean_bias_k"], k)
    port = {}
    if {"authors_file-medium", "authors_file-authors"} <= set(runs):
        d = np.array(runs["authors_file-medium"]["sensor_c"]) - np.array(runs["authors_file-authors"]["sensor_c"])
        port = {"max_abs_k": float(np.abs(d).max()), "mean_k": float(d.mean()), "per_sensor_k": d.tolist()}
    return apply_grid_requirement(
        {"rows": rows, "error_summary": error_summary(out), "mapping_check_medium_vs_authors_mesh": port,
         "mean_bias": bias, "mean_abs_error_k": float(np.abs(errors).mean()),
         "max_abs_error_k": float(np.abs(errors).max()), "rms_error_k": float(np.sqrt((errors ** 2).mean()))},
        cells)


def error_summary(out: dict) -> dict:
    """Bias, mean |E| and max |E| (K) of every temperature set against the 2-hour measured means."""
    meas = np.array(out["measured"]["mean_c"])
    sets = {"published file (retrofitted column)": out["published_file"]["retrofitted_column_c"],
            "published file (previous column)": out["published_file"]["previous_column_c"],
            AUTHORS_SET: out["authors_cfd_c"]}
    sets |= {name: r["sensor_c"] for name, r in out["runs"].items()}
    res = {}
    for name, vals in sets.items():
        known = [i for i, v in enumerate(vals) if v is not None]       # heights a set does not reach are left out
        e = np.array([vals[i] for i in known]) - meas[known]
        res[name] = {"bias_k": float(e.mean()), "mean_abs_k": float(np.abs(e).mean()), "max_abs_k": float(np.abs(e).max()),
                     "within_1p5_k": int((np.abs(e) <= 1.5).sum()), "sensors_compared": len(known)}
    return res


def _f(x: float, n: int = 2) -> str:
    return f"{x:.{n}f}"


def write_tables(cfg: dict, out: dict) -> None:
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
    lines += ["", "Table 2. Rack-3 rear temperatures. Measured: 2-hour mean of the door-closed NetBotz log "
              "(721 samples at 0.1 Hz). Published file: retrofitted column of exhaust_temp.csv. Authors' CFD: "
              "their data.csv line at the same heights; n/a above its last point "
              f"({out['authors_cfd_z_range_m'][1]:.4f} m above z = 0.33 m), where it is not extrapolated.", ""]
    if "comparison" in out:
        c = out["comparison"]
        gs = c["grid_set"]
        lines += ["| U | E fine (K) | Grid status | R | U_num (K) | u_val (K) | k u_val (K) | abs(E) + k u_val (K) | "
                  "Verdict (1 K sensor) | Monotone-grid diagnostic | Spread diagnostic | Verdict (2 K sensor) |",
                  "|---:|---:|---|---:|---:|---:|---:|---:|---|---|---|---|"]
        for r in c["rows"]:
            ch = r["check"]
            lines.append(f"| {r['unit']} | {_f(r['E_k'])} | {r['numerical']['status'].split(':')[0]} | "
                         f"{_f(r['convergence_ratio'], 3)} | "
                         f"{_f(r['numerical']['U_num_k'])} | {_f(ch['u_val'])} | {_f(ch['k_u_val'])} | "
                         f"{_f(abs(ch['E']) + ch['k_u_val'])} | {ch['verdict']} | {ch['monotone_verdict']} | "
                         f"{ch['local_verdict']} | {r['check_alt_accuracy']['verdict']} |")
        b, vc = c["mean_bias"], c["verdict_counts"]
        mc, lc = c["monotone_verdict_counts"], c["local_verdict_counts"]
        ratios = ", ".join(f"{x:.6f}" for x in gs["ratios_coarse_to_fine"])
        lines += ["", f"Table 3. Fine-grid error against the 1.5 K band, k = {cfg['band']['coverage_k']}. "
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
                  f"Mean bias {_f(b['E'])} K against 0.5 K: k u_val = {_f(b['k_u_val'])} K, {b['verdict']}. "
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
                         f"{e['within_1p5_k']} of {e['sensors_compared']} |")
        port = c.get("mapping_check_medium_vs_authors_mesh")
        lines += ["", "Table 4. Every temperature set against the 2-hour measured means at the twelve sensors "
                  "(error only; no uncertainty). The authors' CFD line is compared at the 11 sensors it reaches "
                  "(20U to 40U)." + (
                      f" Mapping check: with the authors' file inputs the medium Cartesian grid differs from the "
                      f"authors' own mesh by at most {_f(port['max_abs_k'])} K (mean {_f(port['mean_k'])} K)."
                      if port else ""), ""]
    (DOC / "results.md").write_text("\n".join(lines) + "\n", encoding="utf-8")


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
    for (name, colour) in zip(("table1-coarse", "table1-medium", "table1-fine", "authors_file-authors"),  # last: port check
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
    ap.add_argument("command", choices=["fetch", "geometry", "mesh", "run", "reduce", "retable"])
    ap.add_argument("--root", type=Path, default=ht.DEFAULT_RUN_ROOT / "dc-07")
    ap.add_argument("--grid", choices=["coarse", "medium", "fine", "authors"])
    ap.add_argument("--variant", choices=["table1", "authors_file"], default="table1")
    ap.add_argument("--iterations", type=int, help="override case.yaml (smoke runs)")
    a = ap.parse_args()
    cfg = load()
    if a.iterations:
        cfg["iterations"] = {g: a.iterations for g in cfg["iterations"]}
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
    else:
        reduce(a.root, cfg)


if __name__ == "__main__":
    main()
