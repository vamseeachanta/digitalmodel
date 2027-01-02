# ABOUTME: Static tensioned beam on discrete supports and a Winkler seabed, with lift-off.
# ABOUTME: Engine core of the pipeline crossing first support layout (aceengineer-website #1003).
"""Static profile of a pipeline over a crossing on supports and seabed (screening).

A new line crossing an existing one rests on the seabed on both sides and on
supports (grout bags, sleepers) near the crossing. This module solves the static
two-dimensional profile of the new line for one load case (aceengineer-website
#1003, first slice):

    EI z'''' - T z'' = -w + p_seabed(x) + sum R_i delta(x - x_i)

with z the elevation of the bottom of the pipe (m, up positive), EI the bending
stiffness (N m^2), T the residual lay tension (N, constant), w the submerged
weight (N/m). Every contact pushes only: the seabed (Winkler, k_s N/m per m of
length, at the profile elevation), each support (spring k_sup N/m at its top
elevation) and the existing line at the crossing (same spring, at its top). A
contact in tension is released and the solve repeated until the contact set
no longer changes; a released support is reported as lifted off, never hidden.

Discretisation: two-node Hermite beam elements with the consistent geometric
stiffness of the tension, consistent nodal loads and lumped seabed springs.
The ends are held at the seabed elevation with free rotation (pinned); the
model should extend far enough that the line lies on the seabed near its ends.

Outputs: the profile, the bending moment M = EI z'' (kN m, sagging positive),
the contact reaction of each support, of the existing line and of the two
ends, the gap at the crossing, the free spans between contacts and, with the
pipe section, the bending stress M / Z.

Not covered (later slices of #1003): the search over support count and
height, the free-span limit from the DNV-RP-F105 screen, load cases built from
coating and contents, friction, lay history, pressure effects on the effective
axial force, and three-dimensional geometry. A full model is still needed for
design.

Units: lengths in m, EI in N m^2, loads in N/m, tension in N, stiffness in
N/m (supports) and N/m per m (seabed); results in m, kN, kN m and MPa.
"""

from __future__ import annotations

import math
from typing import Any, Sequence

import numpy as np
from scipy.sparse import lil_matrix
from scipy.sparse.linalg import spsolve

from digitalmodel.common import validate as _v

_SCOPE = (
    "static two-dimensional beam with constant tension: no friction, lay history, "
    "pressure effects or support layout search; a full model is still needed for design"
)
_MAX_NODES = 20000
_MAX_ITER = 200


def _mesh(x0: float, x1: float, h: float, keys: Sequence[float]) -> np.ndarray:
    n = max(1, int(math.ceil((x1 - x0) / h)))
    pts = np.concatenate([np.linspace(x0, x1, n + 1), np.asarray(keys, dtype=float)])
    pts.sort()
    tol = 1e-9 * max(1.0, x1 - x0)
    keep = [pts[0]]
    for p in pts[1:]:
        if p - keep[-1] > tol:
            keep.append(p)
    return np.asarray(keep)


def _element(ei: float, t: float, le: float) -> np.ndarray:
    l2 = le * le
    kb = (
        ei
        / le**3
        * np.array(
            [
                [12.0, 6 * le, -12.0, 6 * le],
                [6 * le, 4 * l2, -6 * le, 2 * l2],
                [-12.0, -6 * le, 12.0, -6 * le],
                [6 * le, 2 * l2, -6 * le, 4 * l2],
            ]
        )
    )
    kg = (
        t
        / (30.0 * le)
        * np.array(
            [
                [36.0, 3 * le, -36.0, 3 * le],
                [3 * le, 4 * l2, -3 * le, -l2],
                [-36.0, -3 * le, 36.0, -3 * le],
                [3 * le, -l2, -3 * le, 4 * l2],
            ]
        )
    )
    return kb + kg


def crossing_static_profile(
    seabed_x_m: Sequence[float],
    seabed_z_m: Sequence[float],
    bending_stiffness_n_m2: float,
    submerged_weight_n_per_m: float,
    tension_n: float,
    soil_stiffness_n_per_m2: float,
    support_x_m: Sequence[float] = (),
    support_top_z_m: Sequence[float] = (),
    support_stiffness_n_per_m: float = 1.0e8,
    crossing_x_m: float | None = None,
    crossing_top_z_m: float | None = None,
    required_gap_m: float | None = None,
    outer_diameter_m: float | None = None,
    wall_thickness_m: float | None = None,
    element_length_m: float = 0.25,
) -> dict[str, Any]:
    """Static profile of the line over seabed, supports and a crossing.

    ``seabed_x_m``/``seabed_z_m`` give the seabed profile (x strictly
    increasing; linear between points); the model spans its first to last x.
    ``support_x_m``/``support_top_z_m`` give each support's position and top
    elevation. ``crossing_x_m``/``crossing_top_z_m`` give the existing line's
    position and top elevation (both or neither). ``required_gap_m`` is the
    vertical gap needed between the bottom of the new line and the top of the
    existing one. ``outer_diameter_m`` with ``wall_thickness_m`` gives the
    steel section for the bending stress.

    Returns ``x_m``, ``z_m`` and ``moment_kn_m`` at the nodes; ``supports``
    (position, top, reaction in kN, gap in m, lifted_off, moment and stress);
    ``crossing`` (gap, reaction, gap_met) or ``None``; ``end_reactions_kn``;
    ``free_spans`` (start, end and length in m); the largest moment and its
    position; ``status`` (``converged`` or ``not converged``); ``iterations``
    and ``warnings``.
    """
    xs = _v.finite_values("seabed_x_m", seabed_x_m)
    zs = _v.finite_values("seabed_z_m", seabed_z_m)
    if xs.ndim != 1 or xs.size < 2 or xs.size != zs.size:
        raise ValueError(
            "seabed_x_m and seabed_z_m must be the same length, at least 2 points"
        )
    if np.any(np.diff(xs) <= 0.0):
        raise ValueError("seabed_x_m must be strictly increasing")
    ei = _v.positive("bending_stiffness_n_m2", bending_stiffness_n_m2)
    w = _v.non_negative("submerged_weight_n_per_m", submerged_weight_n_per_m)
    t = _v.non_negative("tension_n", tension_n)
    k_soil = _v.non_negative("soil_stiffness_n_per_m2", soil_stiffness_n_per_m2)
    k_sup = _v.positive("support_stiffness_n_per_m", support_stiffness_n_per_m)
    h = _v.positive("element_length_m", element_length_m)
    sx = (
        np.atleast_1d(_v.finite_values("support_x_m", list(support_x_m)))
        if len(support_x_m)
        else np.zeros(0)
    )
    sz = (
        np.atleast_1d(_v.finite_values("support_top_z_m", list(support_top_z_m)))
        if len(support_top_z_m)
        else np.zeros(0)
    )
    if sx.size != sz.size:
        raise ValueError("support_x_m and support_top_z_m must be the same length")
    x0, x1 = float(xs[0]), float(xs[-1])
    if np.any((sx <= x0) | (sx >= x1)):
        raise ValueError(
            "every support must lie inside the seabed profile, away from its ends"
        )
    if (crossing_x_m is None) != (crossing_top_z_m is None):
        raise ValueError("give crossing_x_m and crossing_top_z_m together")
    xc = zc = None
    if crossing_x_m is not None:
        xc = _v.finite("crossing_x_m", crossing_x_m)
        zc = _v.finite("crossing_top_z_m", crossing_top_z_m)
        if not x0 < xc < x1:
            raise ValueError(
                "the crossing must lie inside the seabed profile, away from its ends"
            )
    gap_req = (
        None
        if required_gap_m is None
        else _v.non_negative("required_gap_m", required_gap_m)
    )
    if (outer_diameter_m is None) != (wall_thickness_m is None):
        raise ValueError("give outer_diameter_m and wall_thickness_m together")
    z_mod = None
    if outer_diameter_m is not None:
        d = _v.positive("outer_diameter_m", outer_diameter_m)
        wt = _v.positive("wall_thickness_m", wall_thickness_m)
        if 2 * wt >= d:
            raise ValueError(
                "wall_thickness_m must be less than half of outer_diameter_m"
            )
        inertia = math.pi / 64.0 * (d**4 - (d - 2 * wt) ** 4)
        z_mod = inertia / (d / 2.0)

    keys = list(sx) + ([xc] if xc is not None else [])
    x = _mesh(x0, x1, h, keys)
    n = x.size
    if n > _MAX_NODES:
        raise ValueError(
            f"mesh of {n} nodes exceeds {_MAX_NODES}: raise element_length_m"
        )
    zsb = np.interp(x, xs, zs)
    le = np.diff(x)
    trib = np.zeros(n)
    trib[:-1] += le / 2
    trib[1:] += le / 2

    ndof = 2 * n
    k_base = lil_matrix((ndof, ndof))
    f_base = np.zeros(ndof)
    elems = []
    for e in range(n - 1):
        ke = _element(ei, t, le[e])
        dofs = [2 * e, 2 * e + 1, 2 * e + 2, 2 * e + 3]
        fe = -w * np.array([le[e] / 2, le[e] ** 2 / 12, le[e] / 2, -(le[e] ** 2) / 12])
        for a in range(4):
            f_base[dofs[a]] += fe[a]
            for b in range(4):
                k_base[dofs[a], dofs[b]] += ke[a, b]
        elems.append((dofs, ke, fe))
    k_base = k_base.tocsr()

    # Contacts: (node, stiffness, elevation, kind, index).
    contacts: list[tuple[int, float, float, str, int]] = []
    if k_soil > 0.0:
        for i in range(1, n - 1):
            contacts.append((i, k_soil * trib[i], float(zsb[i]), "seabed", i))

    def _node(v: float) -> int:
        return int(np.argmin(np.abs(x - v)))

    for j, (px, pz) in enumerate(zip(sx, sz)):
        contacts.append((_node(px), k_sup, float(pz), "support", j))
    if xc is not None:
        contacts.append((_node(xc), k_sup, float(zc), "crossing", 0))

    fixed = np.array([0, 2 * (n - 1)])
    fixed_val = np.array([zsb[0], zsb[-1]])
    free = np.setdiff1d(np.arange(ndof), fixed)
    active = np.ones(len(contacts), dtype=bool)
    u = np.zeros(ndof)
    status = "not converged"
    iterations = 0
    for iterations in range(1, _MAX_ITER + 1):
        k_mat = k_base.tolil(copy=True)
        f = f_base.copy()
        for c, (i, kc, zc_i, _, _) in enumerate(contacts):
            if active[c]:
                k_mat[2 * i, 2 * i] += kc
                f[2 * i] += kc * zc_i
        k_mat = k_mat.tocsr()
        u = np.zeros(ndof)
        u[fixed] = fixed_val
        rhs = f[free] - k_mat[free][:, fixed] @ fixed_val
        u[free] = spsolve(k_mat[free][:, free].tocsc(), rhs)
        new_active = np.array(
            [u[2 * i] < zc_i for (i, _, zc_i, _, _) in contacts], dtype=bool
        )
        if np.array_equal(new_active, active):
            status = "converged"
            break
        active = new_active

    z = u[0::2]
    # Nodal moment from element end forces: M_left = -f1, M_right = +f3.
    m_sum = np.zeros(n)
    m_cnt = np.zeros(n)
    for e, (dofs, ke, fe) in enumerate(elems):
        fint = ke @ u[dofs] - fe
        m_sum[e] += -fint[1]
        m_cnt[e] += 1
        m_sum[e + 1] += fint[3]
        m_cnt[e + 1] += 1
    moment = m_sum / m_cnt

    resid = k_base @ u - f_base
    for c, (i, kc, zc_i, _, _) in enumerate(contacts):
        if active[c]:
            resid[2 * i] += kc * (u[2 * i] - zc_i)
    end_reactions = [float(resid[0]) / 1000.0, float(resid[2 * (n - 1)]) / 1000.0]

    def _stress(m_nm: float) -> float | None:
        return None if z_mod is None else abs(m_nm) / z_mod / 1.0e6

    warnings: list[str] = [_SCOPE]
    supports = []
    crossing = None
    contact_x = [x[0], x[-1]]
    for c, (i, kc, zc_i, kind, j) in enumerate(contacts):
        react = kc * (zc_i - z[i]) if active[c] else 0.0
        if active[c]:
            contact_x.append(x[i])
        if kind == "support":
            lifted = not active[c]
            supports.append(
                {
                    "x_m": float(sx[j]),
                    "top_z_m": float(sz[j]),
                    "reaction_kn": float(react) / 1000.0,
                    "gap_m": float(z[i] - zc_i),
                    "lifted_off": bool(lifted),
                    "moment_kn_m": float(moment[i]) / 1000.0,
                    "bending_stress_mpa": _stress(moment[i]),
                }
            )
            if lifted:
                warnings.append(
                    f"support at x = {sx[j]:.3f} m lifts off (gap {z[i] - zc_i:.3f} m): it carries no load"
                )
        elif kind == "crossing":
            gap = float(z[i] - zc_i)
            crossing = {
                "x_m": float(xc),
                "top_z_m": float(zc),
                "gap_m": gap,
                "reaction_kn": float(react) / 1000.0,
                "required_gap_m": gap_req,
                "gap_met": None if gap_req is None else bool(gap >= gap_req),
            }
            if active[c]:
                warnings.append(
                    "the new line bears on the existing line at the crossing"
                )
            if gap_req is not None and gap < gap_req:
                warnings.append(
                    f"gap at the crossing {gap:.3f} m is less than the required {gap_req:.3f} m"
                )
    if status != "converged":
        warnings.append(
            f"contact set did not settle in {_MAX_ITER} iterations: results are not established"
        )

    contact_x = np.unique(np.asarray(contact_x))
    span_min = 1.5 * float(le.max())
    free_spans = [
        {"start_m": float(a), "end_m": float(b), "length_m": float(b - a)}
        for a, b in zip(contact_x[:-1], contact_x[1:])
        if b - a > span_min
    ]

    imax = int(np.argmax(np.abs(moment)))
    return {
        "x_m": x.tolist(),
        "z_m": z.tolist(),
        "seabed_z_m": zsb.tolist(),
        "moment_kn_m": (moment / 1000.0).tolist(),
        "supports": supports,
        "crossing": crossing,
        "end_reactions_kn": end_reactions,
        "free_spans": free_spans,
        "max_moment_kn_m": float(moment[imax]) / 1000.0,
        "max_moment_x_m": float(x[imax]),
        "max_bending_stress_mpa": _stress(moment[imax]),
        "status": status,
        "iterations": iterations,
        "warnings": warnings,
    }
