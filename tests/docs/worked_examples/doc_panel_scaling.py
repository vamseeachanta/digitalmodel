"""Worked examples of src/digitalmodel/hydrodynamics/hull_library/docs/worked-panel-scaling.md, run on the current code (#5416)."""

import math
import numpy as np
from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh
from digitalmodel.hydrodynamics.hull_library.mesh_scaler import (
    scale_mesh_parametric,
    scale_mesh_uniform,
)

DOCUMENT = "src/digitalmodel/hydrodynamics/hull_library/docs/worked-panel-scaling.md"


def cases():
    src = PanelMesh(
        vertices=np.array([[1, 2, -3], [5, 2, -3], [5, 5, 1], [1, 5, 1]], float),
        panels=np.array([[0, 1, 2, 3]], dtype=np.int32),
        name="synthetic_rectangle",
        reference_point=[2, -1, 3],
    )
    out = [
        dict(
            label="source area",
            stated=20.0,
            computed=float(src.total_area),
            tolerance=1e-12,
        )
    ]
    out += [
        dict(
            label=f"source center{k}",
            stated=[3, 3.5, -1][k],
            computed=float(src.panel_centers[0][k]),
            tolerance=1e-12,
        )
        for k in range(3)
    ]
    out += [
        dict(
            label=f"source normal{k}",
            stated=[0, -0.8, 0.6][k],
            computed=float(src.normals[0][k]),
            tolerance=1e-12,
        )
        for k in range(3)
    ]
    for lab, m, V, R, A in (
        (
            "uniform",
            scale_mesh_uniform(src, 2),
            [[2, 4, -6], [10, 4, -6], [10, 10, 2], [2, 10, 2]],
            [4, -2, 6],
            80.0,
        ),
        (
            "param",
            scale_mesh_parametric(src, 3, 2, 0.5),
            [[3, 4, -1.5], [15, 4, -1.5], [15, 10, 0.5], [3, 10, 0.5]],
            [6, -2, 1.5],
            12 * math.sqrt(40),
        ),
    ):
        out.append(
            dict(
                label=f"{lab} area",
                stated=A,
                computed=float(m.total_area),
                tolerance=1e-12,
            )
        )
        if lab == "param":
            out.append(
                dict(
                    label="param area ~75.9",
                    stated=75.9,
                    computed=float(m.total_area),
                    tolerance=0.05,
                )
            )
        out.append(
            dict(
                label=f"{lab} max vertex err",
                stated=0.0,
                computed=float(np.abs(m.vertices - np.array(V)).max()),
                tolerance=1e-12,
            )
        )
        out.append(
            dict(
                label=f"{lab} ref err",
                stated=0.0,
                computed=float(np.abs(np.array(m.reference_point) - np.array(R)).max()),
                tolerance=1e-12,
            )
        )
    return out
