"""Mesh convergence driver: observed order and GCI from per-mesh scalars (#9051).

Slice 2 of the #153 plan. The caller supplies one scalar result per mesh
with its representative element size; no gmsh call is made here. The three
finest meshes are passed to :func:`digitalmodel.verification.grid_convergence`,
which holds the observed-order, Richardson and GCI formulas (Celik et al.
2008, J. Fluids Eng. 130(7), 078001; NPARC spatial-convergence tutorial).
This module only checks and orders the inputs.

Accepted input domain of :func:`mesh_convergence` (checked with
:mod:`digitalmodel.common.validate`; anything else raises ValueError):

- ``sizes``: a 1-D sequence or array of three or more finite sizes, each
  > 0 (``validate.finite_values``). Any order; they are sorted fine to
  coarse. Two sizes equal within ``math.isclose(rel_tol=1e-9)`` are
  refused as duplicates.
- ``values``: a 1-D sequence or array of finite reals, one per size
  (``validate.finite_values``).
- ``fs``: the GCI safety factor, a finite real > 0 (``validate.positive``),
  default 1.25.

Booleans, NumPy booleans, masked entries, NaN, infinity, None, time values,
complex values and text are refused in every input. A triplet the
verification module cannot estimate (a refinement ratio below 1.1,
identical values, divergence) is refused with its ValueError.

Worked case (h**2 law, r = 2): sizes 0.25, 0.5, 1.0 and values
1.0625, 1.25, 2.0 give p = 2, extrapolated value 1.0 and fine GCI 7.353 %.

>>> rec = mesh_convergence([1.0, 0.5, 0.25], [2.0, 1.25, 1.0625])
>>> round(rec.p, 6), round(rec.f_ext, 9), round(rec.gci_fine_pct, 3)
(2.0, 1.0, 7.353)
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.common import validate
from digitalmodel.verification import FS_THREE_MESH, grid_convergence


@dataclass(frozen=True)
class MeshConvergence:
    p: float  # observed order of accuracy
    f_ext: float  # Richardson extrapolated value
    gci_fine_pct: float  # GCI on the finest mesh, %
    sizes_used: tuple[float, float, float]  # fine, medium, coarse
    values_used: tuple[float, float, float]
    convergence_class: str  # "monotone" or "oscillatory"


def mesh_convergence(sizes, values, fs: float = FS_THREE_MESH) -> MeshConvergence:
    """Observed order, extrapolated value and fine-mesh GCI from the three finest meshes."""
    h = validate.finite_values("sizes", sizes)
    f = validate.finite_values("values", values)
    try:
        fs = validate.positive("fs", fs)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if h.ndim != 1 or f.ndim != 1:
        raise ValueError("sizes and values must be 1-D")
    if h.size != f.size:
        raise ValueError(
            f"need one value per size, got {h.size} sizes and {f.size} values"
        )
    if h.size < 3:
        raise ValueError(f"need at least three meshes, got {h.size}")
    if not (h > 0).all():
        raise ValueError(f"sizes must be > 0, got {h[h <= 0][0]!r}")
    order = np.argsort(h, kind="stable")
    h, f = h[order], f[order]
    for a, b in zip(h[:-1], h[1:]):
        if math.isclose(a, b, rel_tol=1e-9):
            raise ValueError(f"duplicate mesh size {float(a)!r}")
    h3 = tuple(float(x) for x in h[:3])
    f3 = tuple(float(x) for x in f[:3])
    gc = grid_convergence(h3, f3, fs=fs)
    return MeshConvergence(
        p=gc.p,
        f_ext=gc.f_ext,
        gci_fine_pct=gc.gci_fine_pct,
        sizes_used=h3,
        values_used=f3,
        convergence_class="oscillatory" if gc.oscillatory else "monotone",
    )
