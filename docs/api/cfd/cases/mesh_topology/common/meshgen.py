"""Build one 2-D rectangular-domain OpenFOAM mesh in a chosen cell topology.

Every topology receives the same sizing request, so that differences come from
the topology and the mesher, not from the sizing:

* a core cell size ``h``;
* one refinement region (a union of axis-aligned boxes) meshed at ``h / 2``.

Topologies and routes (OpenFOAM v2606, cfMesh bundled with it):

========  =====================================================================
hex       blockMesh, multi-block, every line sized ``h`` or ``h/2`` (structured)
snappy    blockMesh background at ``h`` + snappyHexMesh level-1 box refinement
          (hex-dominant: split-hex cells with hanging nodes), front patch
          extruded one layer
tet       distmesh triangles (tri2d.py), extruded one layer: triangular
          prisms, the 2-D analogue of a tetrahedral mesh
poly      median dual of the same triangulation (tri2d.py), extruded one
          layer: the 2-D analogue of a polyhedral mesh converted from tets
polyhex   cfMesh cartesian2DMesh: hex core with polygon cells at the boundary
          and at refinement transitions (the poly-hexcore analogue)
========  =====================================================================

gmsh is not installed on the study host. cfMesh tetMesh and polyDualMesh
were tried and rejected for 2-D use (see tri2d.py), so triangles and their
dual are generated in Python. A tetra-hexahedral (hex core with tet
transition) route has no OpenFOAM mesher and is not built.

usage: python meshgen.py <case_dir> --topology T --width W --height H --h h
       [--refine x0,y0,x1,y1 ...] --patches left=name:type,right=...,bottom=...,top=...
       [--depth D]

The finished mesh is in ``<case_dir>/constant/polyMesh`` with patches named
as requested, ``frontAndBack`` empty, and z spanning ``[0, D]``. Scratch cases
are kept in ``<case_dir>/.mesh_work`` and removed on success.
"""

from __future__ import annotations

import argparse
import json
import re
import shutil
import subprocess
import sys
from dataclasses import dataclass, field
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import tri2d  # noqa: E402

TOPOLOGIES = ("hex", "snappy", "tet", "poly", "polyhex")
SIDES = ("left", "right", "bottom", "top")

HEADER = """FoamFile
{{
    version     2.0;
    format      ascii;
    class       {cls};
    object      {obj};
}}
"""


@dataclass
class Spec:
    width: float
    height: float
    h: float
    refine: list[tuple[float, float, float, float]] = field(default_factory=list)
    patches: dict[str, tuple[str, str]] = field(default_factory=dict)  # side -> (name, type)
    depth: float = 0.01

    def name(self, side: str) -> str:
        return self.patches[side][0]

    def ptype(self, side: str) -> str:
        return self.patches[side][1]


def _hdr(obj: str, cls: str = "dictionary") -> str:
    return HEADER.format(cls=cls, obj=obj)


def _run(cmd: list[str], cwd: Path, log: str) -> str:
    """Run an OpenFOAM utility, keep its log, raise with the tail on failure."""
    r = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, check=False)
    out = r.stdout + r.stderr
    (cwd / f"log.{log}").write_text(out)
    if r.returncode != 0 or "FOAM FATAL" in out:
        raise RuntimeError(f"{' '.join(cmd)} failed in {cwd}:\n{out[-3000:]}")
    return out


def _control(case: Path) -> None:
    (case / "system").mkdir(parents=True, exist_ok=True)
    (case / "constant").mkdir(parents=True, exist_ok=True)
    (case / "system" / "controlDict").write_text(
        _hdr("controlDict")
        + "application none;\nstartFrom startTime;\nstartTime 0;\nstopAt endTime;\n"
        "endTime 1;\ndeltaT 1;\nwriteControl timeStep;\nwriteInterval 1;\n"
        "writeFormat ascii;\nwritePrecision 12;\n"
    )
    for name, body in (
        ("fvSchemes", "ddtSchemes{default none;}gradSchemes{default none;}divSchemes{default none;}"
                      "laplacianSchemes{default none;}interpolationSchemes{default linear;}"
                      "snGradSchemes{default corrected;}\n"),
        ("fvSolution", "\n"),
    ):
        (case / "system" / name).write_text(_hdr(name) + body)


# --------------------------------------------------------------------------- #
# sizing helpers
# --------------------------------------------------------------------------- #


def _breaks(lo: float, hi: float, spans: list[tuple[float, float]]) -> list[float]:
    pts = {lo, hi}
    for a, b in spans:
        pts.add(min(max(a, lo), hi))
        pts.add(min(max(b, lo), hi))
    return sorted(pts)


def _inside_any(a: float, b: float, spans: list[tuple[float, float]]) -> bool:
    mid = 0.5 * (a + b)
    return any(s0 - 1e-12 <= mid <= s1 + 1e-12 for s0, s1 in spans)


def _divisions(lo: float, hi: float, spans: list[tuple[float, float]], h: float) -> list[tuple[float, float, int]]:
    """Split [lo, hi] at span ends; cells of h/2 inside a span, h outside."""
    br = _breaks(lo, hi, spans)
    out = []
    for a, b in zip(br[:-1], br[1:]):
        if b - a < 1e-12:
            continue
        size = 0.5 * h if _inside_any(a, b, spans) else h
        out.append((a, b, max(1, round((b - a) / size))))
    return out


# --------------------------------------------------------------------------- #
# blockMesh (structured hex, and the snappy background)
# --------------------------------------------------------------------------- #


def _blockmesh_dict(spec: Spec, xdiv, ydiv, z0: float, z1: float, nz: int,
                    front_back: tuple[str, str] | None) -> str:
    """Multi-block rectangle; a structured mesh carries each block's line count
    across the whole row/column, which is why refinement propagates."""
    xs = [d[0] for d in xdiv] + [xdiv[-1][1]]
    ys = [d[0] for d in ydiv] + [ydiv[-1][1]]
    nx, ny = len(xs), len(ys)

    def vid(i: int, j: int, k: int) -> int:
        return k * nx * ny + j * nx + i

    verts = [f"({x:.10g} {y:.10g} {z:.10g})" for z in (z0, z1) for y in ys for x in xs]
    blocks, faces = [], {s: [] for s in SIDES}
    faces["front"], faces["back"] = [], []
    for j in range(ny - 1):
        for i in range(nx - 1):
            v = [vid(i, j, 0), vid(i + 1, j, 0), vid(i + 1, j + 1, 0), vid(i, j + 1, 0),
                 vid(i, j, 1), vid(i + 1, j, 1), vid(i + 1, j + 1, 1), vid(i, j + 1, 1)]
            blocks.append(f"hex ({' '.join(map(str, v))}) ({xdiv[i][2]} {ydiv[j][2]} {nz}) simpleGrading (1 1 1)")
            if i == 0:
                faces["left"].append((v[0], v[4], v[7], v[3]))
            if i == nx - 2:
                faces["right"].append((v[1], v[2], v[6], v[5]))
            if j == 0:
                faces["bottom"].append((v[0], v[1], v[5], v[4]))
            if j == ny - 2:
                faces["top"].append((v[3], v[7], v[6], v[2]))
            faces["back"].append((v[0], v[3], v[2], v[1]))
            faces["front"].append((v[4], v[5], v[6], v[7]))

    def flist(fs):
        return " ".join("(" + " ".join(map(str, f)) + ")" for f in fs)

    bnd = [f"    {spec.name(s)} {{ type {spec.ptype(s)}; faces ( {flist(faces[s])} ); }}" for s in SIDES]
    if front_back:
        bnd.append(f"    {front_back[0]} {{ type patch; faces ( {flist(faces['front'])} ); }}")
        bnd.append(f"    {front_back[1]} {{ type patch; faces ( {flist(faces['back'])} ); }}")
    else:
        bnd.append(f"    frontAndBack {{ type empty; faces ( {flist(faces['front'] + faces['back'])} ); }}")
    return (
        _hdr("blockMeshDict") + "scale 1;\nvertices\n(\n    " + "\n    ".join(verts) + "\n);\n"
        "blocks\n(\n    " + "\n    ".join(blocks) + "\n);\nedges ();\nboundary\n(\n"
        + "\n".join(bnd) + "\n);\n"
    )


def _xy_spans(spec: Spec):
    return [(b[0], b[2]) for b in spec.refine], [(b[1], b[3]) for b in spec.refine]


def mesh_hex(case: Path, spec: Spec) -> None:
    """Structured multi-block hex. Refinement is per row and column of blocks,
    so a refined band in y is refined across the whole width (and vice versa)."""
    xs, ys = _xy_spans(spec)
    # A box refined in x only over part of the height still forces h/2 in x
    # over the whole height: structured lines cannot terminate.
    xdiv = _divisions(0.0, spec.width, xs if spec.refine else [], spec.h)
    ydiv = _divisions(0.0, spec.height, ys if spec.refine else [], spec.h)
    _control(case)
    (case / "system" / "blockMeshDict").write_text(
        _blockmesh_dict(spec, xdiv, ydiv, 0.0, spec.depth, 1, None))
    _run(["blockMesh"], case, "blockMesh")


# --------------------------------------------------------------------------- #
# extrusion of a slab's front patch into a one-layer 2-D mesh
# --------------------------------------------------------------------------- #


def _extrude_front(case: Path, slab: Path, spec: Spec) -> None:
    _control(case)
    (case / "system" / "extrudeMeshDict").write_text(
        _hdr("extrudeMeshDict")
        + f'constructFrom patch;\nsourceCase "{slab.resolve()}";\nsourcePatches (front);\n'
        "exposedPatchName back;\nflipNormals false;\nextrudeModel linearNormal;\nnLayers 1;\n"
        f"expansionRatio 1;\nlinearNormalCoeffs {{ thickness {spec.depth:.10g}; }}\n"
        "mergeFaces false;\nmergeTol 0;\n"
    )
    _run(["extrudeMesh"], case, "extrudeMesh")
    # front + back -> one empty patch; walls keep their types
    (case / "system" / "createPatchDict").write_text(
        _hdr("createPatchDict")
        + "pointSync false;\npatches\n(\n    { name frontAndBack; patchInfo { type empty; }"
        " constructFrom patches; patches (front back); }\n);\n"
    )
    _run(["createPatch", "-overwrite"], case, "createPatch")
    for s in SIDES:
        _run(["foamDictionary", "constant/polyMesh/boundary", "-entry",
              f"entry0/{spec.name(s)}/type", "-set", spec.ptype(s)], case, f"type.{s}")
    # put z on [0, depth]
    _flatten_z(case / "constant" / "polyMesh" / "points", spec.depth)


def _flatten_z(points_file: Path, depth: float) -> None:
    """Snap every point to z = 0 or z = depth.

    cfMesh leaves slab-face points a round-off off the plane; a non-planar
    source patch would give edges that are not normal to the 2-D plane."""
    text = points_file.read_text(encoding="utf-8")
    pat = re.compile(r"\(([^()\s]+) ([^()\s]+) ([^()\s]+)\)")
    zs = [float(m.group(3)) for m in pat.finditer(text)]
    mid = 0.5 * (min(zs) + max(zs))

    def sub(m: re.Match) -> str:
        z = 0.0 if float(m.group(3)) < mid else depth
        return f"({m.group(1)} {m.group(2)} {z:.12g})"

    points_file.write_text(pat.sub(sub, text), encoding="utf-8")


# --------------------------------------------------------------------------- #
# snappyHexMesh (hex-dominant)
# --------------------------------------------------------------------------- #


def mesh_snappy(case: Path, spec: Spec, work: Path) -> None:
    slab = work / "slab"
    _control(slab)
    xdiv = _divisions(0.0, spec.width, [], spec.h)
    ydiv = _divisions(0.0, spec.height, [], spec.h)
    (slab / "system" / "blockMeshDict").write_text(
        _blockmesh_dict(spec, xdiv, ydiv, 0.0, spec.h, 1, ("front", "back")))
    _run(["blockMesh"], slab, "blockMesh")
    geom, regions = [], []
    for k, (x0, y0, x1, y1) in enumerate(spec.refine):
        geom.append(f"    box{k} {{ type searchableBox; min ({x0:.10g} {y0:.10g} {-spec.h:.10g});"
                    f" max ({x1:.10g} {y1:.10g} {2 * spec.h:.10g}); }}")
        regions.append(f"        box{k} {{ mode inside; levels ((1e15 1)); }}")
    loc = _interior_point(spec)
    (slab / "system" / "snappyHexMeshDict").write_text(
        _hdr("snappyHexMeshDict")
        + "castellatedMesh true;\nsnap false;\naddLayers false;\n"
        "geometry\n{\n" + "\n".join(geom) + "\n}\n"
        "castellatedMeshControls\n{\n    maxLocalCells 10000000;\n    maxGlobalCells 50000000;\n"
        "    minRefinementCells 0;\n    nCellsBetweenLevels 2;\n    features ();\n"
        "    refinementSurfaces {}\n    resolveFeatureAngle 30;\n"
        "    refinementRegions\n    {\n" + "\n".join(regions) + "\n    }\n"
        f"    locationInMesh ({loc[0]:.10g} {loc[1]:.10g} {0.5 * spec.h:.10g});\n"
        "    allowFreeStandingZoneFaces true;\n}\n"
        "snapControls { nSmoothPatch 3; tolerance 2; nSolveIter 30; nRelaxIter 5; }\n"
        "addLayersControls { relativeSizes true; layers {} expansionRatio 1; finalLayerThickness 0.3;"
        " minThickness 0.1; nGrow 0; featureAngle 60; nRelaxIter 3; nSmoothSurfaceNormals 1;"
        " nSmoothNormals 3; nSmoothThickness 10; maxFaceThicknessRatio 0.5;"
        " maxThicknessToMedialRatio 0.3; minMedialAxisAngle 90; nBufferCellsNoExtrude 0;"
        " nLayerIter 50; }\n"
        "meshQualityControls { maxNonOrtho 65; maxBoundarySkewness 20; maxInternalSkewness 4;"
        " maxConcave 80; minVol 1e-30; minTetQuality 1e-30; minArea -1; minTwist 0.02;"
        " minDeterminant 0.001; minFaceWeight 0.05; minVolRatio 0.01; minTriangleTwist -1;"
        " nSmoothScale 4; errorReduction 0.75; }\n"
        "mergeTolerance 1e-6;\n"
    )
    _run(["snappyHexMesh", "-overwrite"], slab, "snappyHexMesh")
    _extrude_front(case, slab, spec)


def _interior_point(spec: Spec) -> tuple[float, float]:
    # an irrational-ish offset so the point never sits on a face
    return 0.4372 * spec.width, 0.5617 * spec.height


# --------------------------------------------------------------------------- #
# cfMesh: surfaces and dictionaries
# --------------------------------------------------------------------------- #


def _stl(path: Path, solids: dict[str, list[tuple]]) -> None:
    lines = []
    for name, quads in solids.items():
        lines.append(f"solid {name}")
        for q in quads:
            for tri in ((q[0], q[1], q[2]), (q[0], q[2], q[3])):
                a, b, c = tri
                u = [b[i] - a[i] for i in range(3)]
                v = [c[i] - a[i] for i in range(3)]
                n = (u[1] * v[2] - u[2] * v[1], u[2] * v[0] - u[0] * v[2], u[0] * v[1] - u[1] * v[0])
                lines.append(f"  facet normal {n[0]:g} {n[1]:g} {n[2]:g}\n    outer loop")
                for p in tri:
                    lines.append(f"      vertex {p[0]:.10g} {p[1]:.10g} {p[2]:.10g}")
                lines.append("    endloop\n  endfacet")
        lines.append(f"endsolid {name}")
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")


def _box_surface(spec: Spec, z0: float, z1: float, with_ends: bool) -> dict[str, list[tuple]]:
    """Outward-facing quads of the rectangle extruded over z0..z1."""
    W, H = spec.width, spec.height
    s = {
        spec.name("left"): [((0, 0, z0), (0, 0, z1), (0, H, z1), (0, H, z0))],
        spec.name("right"): [((W, 0, z0), (W, H, z0), (W, H, z1), (W, 0, z1))],
        spec.name("bottom"): [((0, 0, z0), (W, 0, z0), (W, 0, z1), (0, 0, z1))],
        spec.name("top"): [((0, H, z0), (0, H, z1), (W, H, z1), (W, H, z0))],
    }
    if with_ends:
        s["back"] = [((0, 0, z0), (0, H, z0), (W, H, z0), (W, 0, z0))]
        s["front"] = [((0, 0, z1), (W, 0, z1), (W, H, z1), (0, H, z1))]
    return s


def _cfmesh_dict(spec: Spec, z0: float, z1: float, rename_types: bool) -> str:
    # 0.505 h: a request of exactly h/2 lands on an octree level boundary and
    # round-off pushes cfMesh one level deeper (h/4)
    refs = []
    for k, (x0, y0, x1, y1) in enumerate(spec.refine):
        refs.append(
            f"    box{k} {{ type box; cellSize {0.505 * spec.h:.10g};"
            f" centre ({0.5 * (x0 + x1):.10g} {0.5 * (y0 + y1):.10g} {0.5 * (z0 + z1):.10g});"
            f" lengthX {x1 - x0:.10g}; lengthY {y1 - y0:.10g}; lengthZ {2 * (z1 - z0):.10g}; }}"
        )
    body = (
        'surfaceFile "surface.fms";\n'
        f"maxCellSize {spec.h:.10g};\n"
        + ("objectRefinements\n{\n" + "\n".join(refs) + "\n}\n" if refs else "")
    )
    if rename_types:
        body += "renameBoundary\n{\n    newPatchNames\n    {\n" + "\n".join(
            f"        {spec.name(s)} {{ newName {spec.name(s)}; type {spec.ptype(s)}; }}" for s in SIDES
        ) + "\n    }\n}\n"
    return _hdr("meshDict") + body


def _cfmesh_surface(case: Path, spec: Spec, z0: float, z1: float, with_ends: bool) -> None:
    _stl(case / "surface.stl", _box_surface(spec, z0, z1, with_ends))
    _run(["surfaceFeatureEdges", "-angle", "45", "surface.stl", "surface.fms"], case, "surfaceFeatureEdges")


def mesh_polyhex(case: Path, spec: Spec) -> None:
    _control(case)
    _cfmesh_surface(case, spec, 0.0, spec.depth, False)
    (case / "system" / "meshDict").write_text(_cfmesh_dict(spec, 0.0, spec.depth, True))
    _run(["cartesian2DMesh"], case, "cartesian2DMesh")
    # cfMesh names the 2-D ends bottomEmptyFaces / topEmptyFaces
    (case / "system" / "createPatchDict").write_text(
        _hdr("createPatchDict")
        + "pointSync false;\npatches\n(\n    { name frontAndBack; patchInfo { type empty; }"
        " constructFrom patches; patches (bottomEmptyFaces topEmptyFaces); }\n);\n"
    )
    _run(["createPatch", "-overwrite"], case, "createPatch")


# --------------------------------------------------------------------------- #
# quality summary
# --------------------------------------------------------------------------- #


def check_mesh(case: Path) -> dict:
    out = _run(["checkMesh", "-constant"], case, "checkMesh")

    def grab(pat: str, cast=float):
        m = re.search(pat, out, re.M)
        return cast(m.group(1)) if m else None

    shapes = {}
    for key in ("hexahedra", "prisms", "wedges", "pyramids", "tet wedges", "tetrahedra", "polyhedra"):
        v = grab(rf"^\s*{key}:\s+(\d+)", int)
        if v:
            shapes[key] = v
    return {
        "cells": grab(r"^\s*cells:\s+(\d+)", int),
        "faces": grab(r"^\s*faces:\s+(\d+)", int),
        "points": grab(r"^\s*points:\s+(\d+)", int),
        "cell_shapes": shapes,
        "max_non_orthogonality_deg": grab(r"Mesh non-orthogonality Max: ([\d.eE+-]+)"),
        "avg_non_orthogonality_deg": grab(r"Mesh non-orthogonality Max: [\d.eE+-]+ average: ([\d.eE+-]+)"),
        "max_skewness": grab(r"Max skewness = ([\d.eE+-]+)"),
        "max_aspect_ratio": grab(r"Max aspect ratio = ([\d.eE+-]+)"),
        "mesh_ok": "Mesh OK." in out,
    }


def build(case: Path, topology: str, spec: Spec, keep_work: bool = False) -> dict:
    if topology not in TOPOLOGIES:
        raise ValueError(f"unknown topology {topology!r}; choose from {TOPOLOGIES}")
    case = Path(case)
    work = case / ".mesh_work"
    if work.exists():
        shutil.rmtree(work)
    work.mkdir(parents=True)
    if topology == "hex":
        mesh_hex(case, spec)
    elif topology == "snappy":
        mesh_snappy(case, spec, work)
    elif topology in ("tet", "poly"):
        _control(case)
        tri2d.build(case / "constant" / "polyMesh", "tri" if topology == "tet" else "dual",
                    spec.width, spec.height, spec.h, spec.refine, spec.patches, spec.depth)
    else:
        mesh_polyhex(case, spec)
    info = check_mesh(case)
    info.update(topology=topology, h=spec.h, refine=spec.refine)
    if not keep_work:
        shutil.rmtree(work, ignore_errors=True)
    return info


def _parse_patches(text: str) -> dict[str, tuple[str, str]]:
    out = {}
    for item in text.split(","):
        side, rhs = item.split("=")
        name, ptype = rhs.split(":")
        out[side] = (name, ptype)
    missing = set(SIDES) - set(out)
    if missing:
        raise SystemExit(f"--patches missing {sorted(missing)}")
    return out


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("case", type=Path)
    ap.add_argument("--topology", required=True, choices=TOPOLOGIES)
    ap.add_argument("--width", type=float, required=True)
    ap.add_argument("--height", type=float, required=True)
    ap.add_argument("--h", type=float, required=True)
    ap.add_argument("--depth", type=float, default=0.01)
    ap.add_argument("--refine", action="append", default=[])
    ap.add_argument("--patches", required=True)
    ap.add_argument("--keep-work", action="store_true")
    a = ap.parse_args()
    spec = Spec(a.width, a.height, a.h,
                [tuple(float(v) for v in r.split(",")) for r in a.refine],
                _parse_patches(a.patches), a.depth)
    print(json.dumps(build(a.case, a.topology, spec, a.keep_work), indent=2))


if __name__ == "__main__":
    main()
