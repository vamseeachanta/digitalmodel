# ABOUTME: Euler-Bernoulli beam on rigid or elastic point supports, loaded by strip (sectional) forces
# ABOUTME: Concept-level hull-girder / long-structure lift model; numpy/scipy only, no FE licence needed

"""
Beam on point supports
======================

A concept model for a long structure (for example a hull girder) carried by a
set of point supports (lift points, slings, lifting beams, seabed springs).

* The beam is split into 2-node Euler-Bernoulli elements along x. Bending
  stiffness EI may vary element by element.
* Loads are given as strips: each strip carries a vertical force spread
  uniformly between ``x_start`` and ``x_end`` (weight minus buoyancy, say).
  Strip forces are converted to consistent nodal loads.
* Supports are vertical: rigid (prescribed zero displacement) or springs with
  stiffness ``k``. Optional settlement lets a support be jacked up or down.
* With only two supports the reactions are statically determinate and do not
  depend on EI; with more, the split depends on EI and support stiffness.

Units are whatever the caller uses consistently (e.g. N, mm, N/mm, N mm^2).

Example
-------
>>> import numpy as np
>>> strips = [Strip(0.0, 10.0, -100.0)]           # 100 down over 0..10
>>> sup = [Support(0.0), Support(10.0)]
>>> r = solve_beam_on_supports(strips, sup, ei=1.0e6, n_elements=20)
>>> [round(v, 6) for v in r.reactions]
[50.0, 50.0]
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Callable, Sequence

import numpy as np

from digitalmodel.common.validate import finite, positive


@dataclass(frozen=True)
class Strip:
    """A load strip: total vertical force ``fz`` spread uniformly over [x_start, x_end]."""

    x_start: float
    x_end: float
    fz: float

    def __post_init__(self) -> None:
        for name in ("x_start", "x_end", "fz"):
            object.__setattr__(self, name, finite(name, getattr(self, name)))
        if not self.x_end > self.x_start:
            raise ValueError(f"strip needs x_end > x_start, got {self.x_start}, {self.x_end}")


@dataclass(frozen=True)
class Support:
    """A vertical point support. ``k=None`` means rigid. ``settlement`` is an imposed displacement."""

    x: float
    k: float | None = None
    settlement: float = 0.0
    name: str = ""

    def __post_init__(self) -> None:
        object.__setattr__(self, "x", finite("x", self.x))
        object.__setattr__(self, "settlement", finite("settlement", self.settlement))
        if self.k is not None:
            object.__setattr__(self, "k", positive("k", self.k))


@dataclass
class BeamResult:
    x: np.ndarray                 # node positions
    w: np.ndarray                 # vertical displacement at nodes
    reactions: list[float]        # one per support, positive = pushes the beam up
    shear: np.ndarray             # element-end shear, shape (n_elem, 2)
    moment: np.ndarray            # element-end bending moment, shape (n_elem, 2)
    applied_total: float          # sum of applied strip forces
    supports: list[Support] = field(default_factory=list)

    @property
    def residual(self) -> float:
        """Vertical equilibrium residual: sum of reactions + applied load (should be ~0)."""
        return float(sum(self.reactions) + self.applied_total)

    @property
    def max_abs_moment(self) -> float:
        # V varies linearly within each strip element. Integrate its triangle
        # from the left end to any interior zero of V, where M is stationary.
        peak = float(np.max(np.abs(self.moment)))
        left, right = self.shear.T
        crossing = ((left > 0) & (right < 0)) | ((left < 0) & (right > 0))
        if not crossing.any():
            return peak
        v = left[crossing]
        distance = np.diff(self.x)[crossing] * v / (v - right[crossing])
        interior = self.moment[crossing, 0] + 0.5 * v * distance
        return max(peak, float(np.max(np.abs(interior))))


def _mesh(x_min: float, x_max: float, n: int, must_have: Sequence[float]) -> np.ndarray:
    x = np.linspace(x_min, x_max, n + 1)
    x = np.unique(np.concatenate([x, np.asarray(list(must_have), dtype=float)]))
    x = x[(x >= x_min) & (x <= x_max)]
    # merge nodes that differ only by round-off (e.g. 0.3 vs 0.30000000000000004): tiny elements
    # would create spurious short spans
    tol = 1e-9 * max(1.0, x_max - x_min)
    keep = np.concatenate([[True], np.diff(x) > tol])
    return x[keep]


def _check_strips(strips: Sequence[Strip]) -> None:
    if (not isinstance(strips, (Sequence, np.ndarray)) or not len(strips)
            or not all(isinstance(s, Strip) for s in strips)):
        raise ValueError("strips must contain at least one load strip")


def _udl_nodal(q: float, le: float) -> np.ndarray:
    """Consistent nodal loads of a uniform load q (force/length) over one element."""
    return np.array([q * le / 2, q * le**2 / 12, q * le / 2, -q * le**2 / 12])


def solve_beam_on_supports(
    strips: Sequence[Strip],
    supports: Sequence[Support],
    ei: float | Callable[[float], float],
    n_elements: int = 400,
    x_range: tuple[float, float] | None = None,
) -> BeamResult:
    """Solve the beam. ``ei`` is a constant or a function of x (evaluated at element mid-points).

    Mesh nodes are placed at every strip boundary and support so loads and supports
    land exactly; strip load intensity is integrated per element by overlap length.
    """
    _check_strips(strips)
    if (not isinstance(supports, (Sequence, np.ndarray)) or len(supports) < 2
            or not all(isinstance(s, Support) for s in supports)):
        raise ValueError("need at least two supports for a stable beam")
    if isinstance(n_elements, bool) or not isinstance(n_elements, (int, np.integer)) or n_elements < 1:
        raise ValueError("n_elements must be a positive integer")
    pts = [s.x for s in supports] + [s.x_start for s in strips] + [s.x_end for s in strips]
    lo, hi = min(pts), max(pts)
    if x_range is not None:
        start, end = x_range
        lo, hi = finite("x_range start", start), finite("x_range end", end)
        if lo > min(pts) or hi < max(pts):
            raise ValueError("x_range must contain all supports and strips")
    x = _mesh(lo, hi, n_elements, pts)
    ne, nn = len(x) - 1, len(x)
    ndof = 2 * nn
    lengths = np.diff(x)
    rigidity = np.empty(ne)
    F = np.zeros(ndof)
    if not callable(ei):
        ei = positive("ei", ei)

    # strip intensities: element load from overlap of each strip with each element
    s_a = np.array([s.x_start for s in strips])
    s_b = np.array([s.x_end for s in strips])
    s_q = np.array([s.fz / (s.x_end - s.x_start) for s in strips])
    overlap = np.clip(np.minimum(s_b[None, :], x[1:, None]) - np.maximum(s_a[None, :], x[:-1, None]), 0.0, None)
    q_elem = (overlap * s_q[None, :]).sum(axis=1) / lengths

    for e in range(ne):
        rigidity[e] = positive("ei", ei(0.5 * (x[e] + x[e + 1]))) if callable(ei) else ei
        F[2 * e:2 * e + 4] += _udl_nodal(q_elem[e], lengths[e])

    node_of = [int(np.argmin(np.abs(x - s.x))) for s in supports]
    if len(set(node_of)) != len(node_of):
        raise ValueError("two supports fall on the same node; merge them or refine the mesh")

    # Flexibility formulation, well conditioned from very flexible to rigid beams:
    #   1. a "base" beam held vertically at the two outermost supports (a, b) gives the
    #      displacement w0 of every support from the strip loads and the influence matrix C
    #      (displacement at support i per unit upward force at support j);
    #   2. support displacement u_i = alpha + beta (x_i - x_a) + w0_i + C_i . R
    #      (rigid-body motion alpha, beta added explicitly);
    #   3. support law u_i + R_i / k_i = s_i (springs) or u_i = s_i (rigid), plus vertical force
    #      and moment equilibrium, gives n + 2 equations for R and alpha, beta.
    # Solving K u = F directly fails here: a stiff beam on soft springs mixes stiffness terms
    # ~1e10 apart and the reactions lose equilibrium.
    order = np.argsort([x[n] for n in node_of])
    ia, ib = int(order[0]), int(order[-1])
    na, nb = node_of[ia], node_of[ib]

    def base_solve(load: np.ndarray) -> np.ndarray:
        # The base beam is determinate. Equilibrate its consistent nodal
        # loads directly, avoiding EI/L^3 cancellation on short elements.
        forces = load[0::2].copy()
        couples = load[1::2]
        forces[nb] -= (forces @ (x - x[na]) + couples.sum()) / (x[nb] - x[na])
        forces[na] -= forces.sum()
        dm = np.cumsum(forces)[:-1] * lengths
        left = np.r_[0., np.cumsum(dm)[:-1]] - np.cumsum(couples)[:-1]
        # Integrate the linear nodal-load moment diagram twice per element.
        # M(s) = left + dm*s/L. Remove the chord through the two supports.
        slope = np.r_[0., np.cumsum((left + dm / 2) * lengths / rigidity)]
        dw = slope[:-1] * lengths + (left / 2 + dm / 6) * lengths**2 / rigidity
        w = np.r_[0., np.cumsum(dw)]
        chord = (w[nb] - w[na]) / (x[nb] - x[na])
        w -= w[na] + chord * (x - x[na])
        w[na] = w[nb] = 0.0
        return w

    n_s = len(supports)
    w0 = base_solve(F)[node_of]
    C = np.zeros((n_s, n_s))
    for j, nj in enumerate(node_of):
        if j in (ia, ib):
            continue
        unit = np.zeros(ndof)
        unit[2 * nj] = 1.0
        C[:, j] = base_solve(unit)[node_of]
    xa = x[na]
    dx = np.array([x[n] - xa for n in node_of])
    A = np.zeros((n_s + 2, n_s + 2))
    rhs = np.zeros(n_s + 2)
    for i, sup in enumerate(supports):
        A[i, :n_s] = C[i]
        if sup.k is not None:
            A[i, i] += 1.0 / sup.k
        A[i, n_s] = 1.0
        A[i, n_s + 1] = dx[i]
        rhs[i] = sup.settlement - w0[i]
    applied = float(sum(st.fz for st in strips))
    m_applied = float(sum(st.fz * (0.5 * (st.x_start + st.x_end) - xa) for st in strips))
    A[n_s, :n_s] = 1.0
    rhs[n_s] = -applied
    A[n_s + 1, :n_s] = dx
    rhs[n_s + 1] = -m_applied
    # row equilibration: compatibility rows are lengths, equilibrium rows forces
    rs = 1.0 / np.max(np.abs(A), axis=1)
    sol = np.linalg.solve(A * rs[:, None], rhs * rs)
    R, alpha, beta = sol[:n_s], sol[n_s], sol[n_s + 1]
    reactions = [float(v) for v in R]

    Ft = F.copy()
    for r, n in zip(R, node_of):
        Ft[2 * n] += r
    w = base_solve(Ft) + alpha + beta * (x - xa)

    # shear and bending moment from statics (sagging positive): forces left of each section
    xs = np.column_stack((x[:-1], x[1:])).ravel()
    xp = np.array([x[n] for n in node_of])
    # Include the reaction at the left node, exclude the one at the right.
    left = np.repeat(xp[None, :] <= x[:-1, None], 2, axis=0)
    v = (left * R[None, :]).sum(axis=1)
    m = (left * R[None, :] * (xs[:, None] - xp[None, :])).sum(axis=1)
    b_cl = np.minimum(s_b[None, :], xs[:, None])
    ln = np.clip(b_cl - s_a[None, :], 0.0, None)
    v += (s_q[None, :] * ln).sum(axis=1)
    m += (s_q[None, :] * ln * (xs[:, None] - 0.5 * (s_a[None, :] + b_cl))).sum(axis=1)
    shear = v.reshape(ne, 2)
    moment = m.reshape(ne, 2)
    return BeamResult(x=x, w=w, reactions=reactions, shear=shear, moment=moment,
                      applied_total=applied, supports=list(supports))



def two_support_reactions(strips: Sequence[Strip], x1: float, x2: float) -> tuple[float, float]:
    """Statically determinate reactions for two supports (closed form; check for the FE above)."""
    _check_strips(strips)
    x1, x2 = finite("x1", x1), finite("x2", x2)
    if x1 == x2:
        raise ValueError("x1 and x2 must be distinct")
    w = sum(s.fz for s in strips)
    m = sum(s.fz * 0.5 * (s.x_start + s.x_end) for s in strips)
    r2 = -(m - w * x1) / (x2 - x1)
    r1 = -w - r2
    return r1, r2
