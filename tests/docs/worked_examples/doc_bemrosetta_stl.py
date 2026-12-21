"""Worked examples of src/digitalmodel/hydrodynamics/bemrosetta/docs/worked-ascii-triangle-round-trip.md, run on the current code (#5416)."""

import tempfile
from pathlib import Path
import numpy as np
from digitalmodel.hydrodynamics.bemrosetta.mesh.stl_handler import STLHandler
from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh

DOCUMENT = (
    "src/digitalmodel/hydrodynamics/bemrosetta/docs/worked-ascii-triangle-round-trip.md"
)


def cases():
    out = []
    for off, bmin, bmax in (
        ((0, 0, 0), (1, 2, 3), (5, 5, 3)),
        ((10, -4, 2), (11, -2, 5), (15, 1, 5)),
    ):
        v = np.array([[1.0, 2, 3], [5, 2, 3], [1, 5, 3]]) + np.array(off, float)
        m = PanelMesh(vertices=v, panels=np.array([[0, 1, 2, -1]], dtype=np.int32))
        with tempfile.TemporaryDirectory() as d:
            p = Path(d) / "triangle.stl"
            h = STLHandler()
            h.write(m, p, binary=False)
            r = h.read(p)
        for lab, it in (("before", m), ("after", r)):
            bb = np.array(it.bounding_box)
            n = it.normals[0]
            out.append(
                dict(
                    label=f"off{off} {lab} area",
                    stated=6.0,
                    computed=float(it.total_area),
                    tolerance=1e-12,
                )
            )
            for k in range(3):
                out.append(
                    dict(
                        label=f"off{off} {lab} bmin{k}",
                        stated=float(bmin[k]),
                        computed=float(bb[0][k]),
                        tolerance=1e-12,
                    )
                )
                out.append(
                    dict(
                        label=f"off{off} {lab} bmax{k}",
                        stated=float(bmax[k]),
                        computed=float(bb[1][k]),
                        tolerance=1e-12,
                    )
                )
                out.append(
                    dict(
                        label=f"off{off} {lab} n{k}",
                        stated=[0.0, 0.0, 1.0][k],
                        computed=float(n[k]),
                        tolerance=1e-12,
                    )
                )
    return out
