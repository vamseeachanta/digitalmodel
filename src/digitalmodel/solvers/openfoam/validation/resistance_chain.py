"""Build the #1173 resistance experiments. No OpenFOAM executable is invoked."""

import gzip
import hashlib
import json
import re
import shutil
from pathlib import Path

import numpy as np

from digitalmodel.naval_architecture import kcs_geometry as geometry

from . import chain_block, ship_resistance as ship

# #9294 at 5375162ea1f5, kcs_block. Only the number of ranks is overridden.
TARGET = ship.ShipResistanceConfig(
    end_time=2000, averaging_window=400, write_interval=2000, mesh_scale=0.38, ranks=8
)
PLACEMENT = ship.hull_placement(TARGET)
WATERLINE = float(ship.ship_resistance_tokens(TARGET)["WATERLINE"])
KCS_SHA256 = "8e3965081ceb38e80c7813f8275c49f2c6db9735831e5921ac734c4e0d3e2d41"
# el Moctar et al., Table 1. Preserve DTC Fr, Re and T/Lpp through V1.
SCALE = TARGET.lpp / 5.976
DRAFT = ship.DTC_WATERLINE_Z * SCALE
CASES = ("V1", "V2", "V2D", "V3", "V4", "V5", "CONTROL")
SURFACE = "constant/triSurface/hull.stl"
# V3 as first built put locationInMesh on the y = 0 symmetry plane, and
# snappyHexMesh stopped: "Point (-0.857767 0 0) is not inside the mesh".
# The desk's V3b (2 Jan 2027) moved it into open water, beside and below the
# hull, and changed nothing else. The fine cases keep the tutorial point,
# which meshed in V1, V2 and V2D.
V3_LOCATION = "-0.857767 -2.1 -1.3"
DTC_RESOURCE = "resources/geometry/DTC-scaled.stl.gz"
KCS_SOURCE = (
    "https://www.nmri.go.jp/study/research_organization/fluid_performance/"
    "cfd/cfdws05/Detail/KCS/kcs_g&c.htm"
)


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read_surface(path: Path):
    """Read the two public ASCII STL formats. Check winding after placement."""
    opener = gzip.open if path.suffix == ".gz" else open
    vertices, normals = [], []
    with opener(path, "rt", encoding="ascii") as stream:
        for line in stream:
            row = line.split()
            if row[:1] == ["vertex"]:
                vertices.append(tuple(map(float, row[1:])))
            elif row[:2] == ["facet", "normal"]:
                normals.append(tuple(map(float, row[2:])))
    tris = np.array(vertices).reshape(-1, 3, 3)
    cross = np.cross(tris[:, 1] - tris[:, 0], tris[:, 2] - tris[:, 0])
    if (
        len(normals) != len(tris)
        or not np.isfinite(tris).all()
        or not np.all(np.einsum("ij,ij->i", cross, normals) > 0)
        or np.sum(cross * tris[:, 0]) <= 0
    ):
        raise ValueError("Expected outward, nondegenerate STL facets")
    # Two incident faces, traversing each shared edge in opposite directions.
    edges = set()
    for i in range(0, len(vertices), 3):
        a, b, c = vertices[i : i + 3]
        edges.update(((a, b), (b, c), (c, a)))
    if len(edges) != len(vertices) or any((b, a) not in edges for a, b in edges):
        raise ValueError("Open, non-manifold or inconsistently wound STL")
    return tris


def write_surfaces(root, resource):
    """Place KCS once at each immersion. Uniformly scale DTC to the target LOA."""
    hull = geometry.build_kcs_model_surface()
    full = geometry.transform_surface(
        hull.triangles, mirror_x=True, translate=PLACEMENT["translate"]
    )
    path = root / "V5" / SURFACE
    geometry.write_stl(full, path)
    if sha256(path) != KCS_SHA256:
        raise ValueError("KCS surface differs from #9294")
    read_surface(path)
    for name in ("V2D", "V3", "V4"):
        shutil.copyfile(path, root / name / SURFACE)

    dz = WATERLINE - DRAFT - min(p[2] for t in full for p in t)
    shallow = geometry.transform_surface(full, translate=(0, 0, dz))
    geometry.write_stl(shallow, root / "V1" / SURFACE)
    shutil.copyfile(root / "V1" / SURFACE, root / "V2" / SURFACE)
    dtc = read_surface(resource) * TARGET.hull_scale
    geometry.write_stl(dtc.tolist(), root / "CONTROL" / SURFACE)


def tutorial_grid(tokens):
    """Scale about still water, using the same vertical datum in every case."""

    def z(value):
        return WATERLINE + (value - ship.DTC_WATERLINE_Z) * SCALE

    def vector(point):
        x, y, height = point
        return f"{x * SCALE:.12g} {y * SCALE:.12g} {z(height):.12g}"

    domain = ship.DTC_DOMAIN
    tokens.update(
        X0=str(domain["x"][0] * SCALE),
        X1=str(domain["x"][1] * SCALE),
        Y0=str(domain["y"][0] * SCALE),
    )
    for key, count in domain["divisions"].items():
        tokens[key.upper()] = str(count)
    for index, height in enumerate(domain["z_levels"]):
        tokens[f"Z{index}"] = f"{z(height):.12g}"
    for index, (low, high) in enumerate(domain["boxes"], 1):
        tokens[f"B{index}LO"] = vector(low)
        tokens[f"B{index}HI"] = vector(high)
    tokens["LOCATIONINMESH"] = vector(domain["location_in_mesh"])


def diagnostics(snapshot):
    """Identical write policy and #9294 probes across the chain."""
    points = " ".join(
        f"({x * TARGET.hull_scale} {-0.8 * TARGET.hull_scale} {PLACEMENT['waterline_z']})"
        for x in (7, 3, 0, -2, -5)
    )
    return f"""
    residuals
    {{
        type solverInfo;
        libs (utilityFunctionObjects);
        fields (p_rgh k omega);
        writeResidualFields no;
    }}
    yPlus
    {{
        type yPlus;
        libs (fieldFunctionObjects);
        patches (hull);
        writeControl writeTime;
    }}
    waveProbes
    {{
        type interfaceHeight;
        libs (fieldFunctionObjects);
        alpha alpha.water;
        locations ({points});
    }}
    snapshots {snapshot}
"""


def dictionaries(case, tutorial, snapshot):
    """Emit only active dictionaries. Use the repository's v2606 token templates."""
    name = case.name
    fine = name in ("V1", "V2", "V2D")
    fitted = name in ("V4", "V5", "CONTROL")
    final = name in ("V5", "CONTROL")
    steps = TARGET.end_time if final else 4000
    tokens = ship.ship_resistance_tokens(TARGET)
    tokens.update(STL="hull.stl", EMESH="hull.eMesh")
    if fine:
        tutorial_grid(tokens)
    elif not fitted:
        tokens["LOCATIONINMESH"] = V3_LOCATION
    if name == "V1":
        tokens.update(
            UMEAN=f"{1.668 * SCALE**0.5:.12g}", NU=f"{1.09e-6 * SCALE**1.5:.12g}"
        )

    templates = ship.ship_resistance_templates_dir()
    for src in sorted(templates.rglob("*")):
        if not src.is_file():
            continue
        rel = src.relative_to(templates)
        if not fine and (
            src.name.startswith("topoSetDict.") or src.name == "refineMeshDict"
        ):
            continue
        if fitted and src.name in (
            "snappyHexMeshDict",
            "surfaceFeatureExtractDict",
            "meshQualityDict",
        ):
            continue
        text = src.read_text()
        if not final and src.name in ("nut", "meshQualityDict", "controlDict"):
            text = (tutorial / rel).read_text()
        if src.name == "controlDict":
            text = text.replace("writeInterval   100;", "writeInterval   2000;")
            text = text.replace("functions\n{", "functions\n{" + diagnostics(snapshot))
        if src.name == "g" and final:
            text = text.replace("-9.81", f"-{ship.GRAVITY}")
        if src.name == "blockMeshDict" and not fine:
            block = chain_block.BLOCK
            if not fitted:  # snappy creates its own wall
                block = block.replace("    hull { type wall; faces (); }\n", "")
            text = text.split("scale   1;")[0] + f"scale {TARGET.hull_scale};\n" + block
        text = re.sub(r"@([A-Z0-9]+)@", lambda m: tokens[m[1]], text)
        dest = case / rel
        dest.parent.mkdir(exist_ok=True, parents=True)
        dest.write_text(text)

    return dict(
        case=name,
        geometry=DTC_RESOURCE if name == "CONTROL" else KCS_SOURCE,
        method="fitted" if fitted else "snappy",
        refinement_passes=6 if fine else 0,
        steps=steps,
        ranks=TARGET.ranks,
        expected_cells=845539 if fine else (51910 if fitted else 55000),
        disk_gb=3 if fine else 1,
    )


def build(root, tutorial, resource, functions):
    """Build a fresh directory only. SHA256SUMS covers every prepared input."""
    snapshot = next(
        line.split("|", 1)[1]
        for line in functions.read_text().splitlines()
        if line.startswith("snapshots|")
    )
    root.mkdir(parents=True)
    for name in CASES:
        (root / name / SURFACE).parent.mkdir(parents=True)
    write_surfaces(root, resource)
    for name in CASES:
        case = root / name
        plan = dictionaries(case, tutorial, snapshot)
        (case / "plan.json").write_text(json.dumps(plan, indent=2) + "\n")
        sums = "".join(
            f"{sha256(p)}  {p.relative_to(case).as_posix()}\n"
            for p in sorted(case.rglob("*"))
            if p.is_file()
        )
        (case / "SHA256SUMS").write_text(sums)
        print(
            name,
            plan["expected_cells"],
            "cells expected,",
            plan["ranks"],
            "ranks,",
            plan["disk_gb"],
            "GB,",
            sha256(case / "SHA256SUMS"),
        )
