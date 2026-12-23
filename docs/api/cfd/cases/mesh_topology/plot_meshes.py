"""Draw the five topologies of one case and level from a finished work
directory (meshes are not committed; the picture is).

usage: uv run python docs/api/cfd/cases/mesh_topology/plot_meshes.py <work_dir> [--case cavity] [--level coarse]
"""

from __future__ import annotations

import argparse
import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
from matplotlib.collections import PolyCollection  # noqa: E402

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE / "common"))
import foam  # noqa: E402

TOPOLOGIES = ("hex", "snappy", "tet", "poly", "polyhex")
TITLE = {"hex": "structured hex", "snappy": "hex-dominant (snappy)", "tet": "triangular prism",
         "poly": "polygonal (dual)", "polyhex": "poly-hex (cfMesh)"}


def back_faces(case: Path):
    mesh = case / "constant" / "polyMesh"
    pts = foam.read_points(mesh / "points")
    faces = foam.read_faces(mesh / "faces")
    b = foam.read_boundary(mesh / "boundary")["frontAndBack"]
    polys = []
    for f in faces[b["startFace"]:b["startFace"] + b["nFaces"]]:
        v = pts[f]
        if abs(v[:, 2]).max() < 1e-9:
            polys.append(v[:, :2])
    return polys


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("work_dir", type=Path)
    ap.add_argument("--case", default="cavity")
    ap.add_argument("--level", default="coarse")
    a = ap.parse_args()
    fig, axs = plt.subplots(1, 5, figsize=(14, 3.4), dpi=130)
    for ax, t in zip(axs, TOPOLOGIES):
        case = a.work_dir / a.case / f"{t}_{a.level}"
        polys = back_faces(case)
        ax.add_collection(PolyCollection(polys, facecolors="white", edgecolors="#191919", linewidths=0.3))
        ax.set_xlim(0, 0.3)
        ax.set_ylim(0, 0.3)
        ax.set_aspect("equal")
        ax.set_xticks([])
        ax.set_yticks([])
        ax.set_title(f"{TITLE[t]}\n{len(polys)} cells", fontsize=9, color="#191919")
    fig.suptitle(f"{a.case}, {a.level} level, lower-left 0.3 x 0.3 corner", fontsize=9, color="#666666")
    fig.tight_layout()
    out = HERE / "results" / f"{a.case}_meshes_{a.level}.png"
    fig.savefig(out)
    print(out)


if __name__ == "__main__":
    main()
