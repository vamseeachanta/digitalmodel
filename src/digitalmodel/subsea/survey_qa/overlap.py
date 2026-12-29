"""Gridded overlap of two lines' soundings, screened against the S-44 depth TVU.

Units: metres; depths positive down; x and y are shared map axes. Each line is
``(x_m, y_m, depth_m)``, one entry per sounding, after the patch-test
corrections. Soundings are binned into square cells of side cell_m counted
from the smallest x and y of both lines, so moving both lines 500 km changes
no cell. Each cell seen by both lines gives one difference of the two lines'
mean depths, compared with the depth TVU hypot(a, b*d) at the cell's mean
depth d (a, b from survey._TVU, IHO S-44 ed. 6.2.0 Table 1). As in
``calibrate``, this is a repeatability diagnostic; it does not establish total
survey uncertainty or S-44 compliance. The package
``__init__`` re-exports ``OverlapResult`` and ``grid_overlap``.
"""

from dataclasses import dataclass
from math import fsum, hypot, isclose, sqrt

import numpy as np

from digitalmodel.common import validate

from .survey import _TVU
from .swath import _array, _scalar


@dataclass(frozen=True)
class OverlapResult:
    """Cells shared by both lines, their depth differences and the TVU screen.

    worst_limit_m is the limit in the cell with the smallest margin
    (limit less difference); within_limit counts a difference on the limit,
    within rel 1e-9, as within it.
    """

    cells: int
    max_difference_m: float
    rms_difference_m: float
    order: str
    worst_limit_m: float
    margin_m: float
    within_limit: bool


def _line(line, name: str) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    if not isinstance(line, (tuple, list)) or len(line) != 3:
        raise ValueError(f"{name} must be a triple (x_m, y_m, depth_m)")
    x = _array(validate.finite_values, f"{name} x_m", line[0])
    y = _array(validate.finite_values, f"{name} y_m", line[1])
    z = _array(validate.non_negative_values, f"{name} depth_m", line[2])
    if x.size == 0 or not x.shape == y.shape == z.shape:
        raise ValueError(f"{name} needs one x, y and depth per sounding (non-empty)")
    if not np.all(z > 0):
        raise ValueError(f"{name} depth_m must be positive")
    return x, y, z


def _index(values: np.ndarray, origin: float, cell: float) -> np.ndarray:
    """Index finite real coordinates from a finite origin with positive finite cell size."""
    values = validate.finite_values("values", values)
    origin = _scalar(validate.finite, "origin", origin)
    cell = _scalar(validate.positive, "cell", cell)
    q = (values - origin) / cell
    edge = np.rint(q)
    # Each coordinate can be rounded by half a spacing before subtraction.
    # At zero the spacing is subnormal, far below the grid tolerance.
    with np.errstate(under="ignore"):
        rounding = (np.spacing(np.abs(values)) + np.spacing(abs(origin))) / (2 * cell)
    on = np.isclose(q, edge, rtol=1e-9, atol=np.maximum(1e-9, rounding))
    return np.where(on, edge, np.floor(q)).astype(np.int64)


def _means(line, x0: float, y0: float, cell: float) -> dict:
    x, y, z = line
    sums: dict = {}
    for key, depth in zip(zip(_index(x, x0, cell).tolist(),
                              _index(y, y0, cell).tolist()), z.tolist()):
        sums.setdefault(key, []).append(depth)
    return {key: fsum(v) / len(v) for key, v in sums.items()}


def grid_overlap(first, second, *, cell_m, order: str) -> OverlapResult:
    """Grid both lines into cells of side cell_m and screen shared-cell gaps.

    Positions are finite reals and depths finite and positive (1-D, equal
    lengths per line); cell_m is finite and positive; order is one of
    Exclusive, Special, 1a, 1b or 2. Refuses booleans, NaN, None, complex,
    masked, text and time values, and lines that share no cell.
    """
    a = _line(first, "first")
    b = _line(second, "second")
    cell = _scalar(validate.positive, "cell_m", cell_m)
    if not isinstance(order, str) or order not in _TVU:
        raise ValueError("choose S-44 order Exclusive, Special, 1a, 1b or 2")
    x0 = float(min(a[0].min(), b[0].min()))
    y0 = float(min(a[1].min(), b[1].min()))
    ma, mb = _means(a, x0, y0, cell), _means(b, x0, y0, cell)
    shared = sorted(ma.keys() & mb.keys())
    if not shared:
        raise ValueError("the lines share no cell")
    ta, tb = _TVU[order]
    gaps = [abs(ma[k] - mb[k]) for k in shared]
    limits = [hypot(ta, tb * (ma[k] + mb[k]) / 2) for k in shared]
    worst = min(range(len(shared)), key=lambda i: limits[i] - gaps[i])
    margin = limits[worst] - gaps[worst]
    within = margin >= 0 or isclose(gaps[worst], limits[worst], rel_tol=1e-9)
    return OverlapResult(
        len(shared), max(gaps), sqrt(fsum(g * g for g in gaps) / len(gaps)),
        order, limits[worst], margin, within,
    )
