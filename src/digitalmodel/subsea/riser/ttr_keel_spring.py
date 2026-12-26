"""Spring keel guide of a spar TTR: static solve and convergence to the rigid screen (#7292).

The modular-generator bridge (:func:`digitalmodel.subsea.riser.ttr_cases.to_modular_spec`
with ``keel_guide=``) writes the keel guide as linear links of lateral
stiffness ``K`` from the host to the riser node at the keel, on a riser line
that runs on to the tensioner. The screen
:func:`digitalmodel.subsea.riser.ttr_keel.screen_ttr_keel_guide` instead holds
the riser rigidly at the host offset ``X`` at the keel, with the lower span
pinned there. This module solves the spring model in Python, so the two can be
compared without a solver licence.

Model (SI units, small deflection, Euler beam):

* the riser runs from the wellhead (``z = 0``, pinned, ``y = 0``) to the
  tensioner (``z = L``, held at ``y = X`` with zero moment);
* effective tension ``T(z) = T_base + q z`` with ``q`` the submerged weight
  per metre, the same tension line as the screen;
* the current load ``w`` [N/m] acts below the keel only, as in the screen;
* the keel guide is a linear lateral spring ``K`` [N/m] at ``z_k`` from the
  riser to the host at ``X``; its force on the riser is ``K (X - y(z_k))``;
* an optional radial guide clearance ``c`` [m]: the guide pushes only once
  ``|X - y(z_k)| > c``, with force ``K (|X - y(z_k)| - c)`` towards ``X``.
  The response is linear on each side of contact, so the guideless solve
  decides contact and a second solve with the spring's rest point moved by
  ``c`` gives the contact state exactly (no iteration);
* ``keel_joint="hinge"`` releases the moment at the keel (a free keel joint,
  the screen's assumption), optionally with a linear rotational spring
  ``k_r`` [N·m/rad] on the relative rotation of the two sides;
  ``keel_joint="continuous"`` keeps the line continuous through the keel, as
  the bridge writes it. ``k_r`` tends from the free joint at zero to the
  continuous line as it grows.

Cubic Hermite beam elements with the consistent geometric stiffness of the
linearly varying tension (three-point Gauss, exact for this integrand) and
consistent nodal loads. Element boundaries fall on the keel. As ``K`` grows,
the hinge model tends to the rigid screen: the keel gap is ``H / K`` and the
keel force tends to the screen's contact force ``H``. The continuous model
tends to a continuous beam over a rigid support, which carries a keel moment
the screen does not; that moment is reported, not judged.

Not modelled: hull pitch, guide friction, keel-joint taper,
tensioner lateral compliance, current above the keel, large rotation. This
module holds no engineering default.
"""
from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np
from scipy.sparse import coo_matrix
from scipy.sparse.linalg import spsolve

from digitalmodel.common import validate

#: Joint models at the keel.
KEEL_JOINTS = ("hinge", "continuous")

_GAUSS_X = np.array([-math.sqrt(0.6), 0.0, math.sqrt(0.6)])
_GAUSS_W = np.array([5.0, 8.0, 5.0]) / 9.0


@dataclass(frozen=True)
class TTRKeelSpringResult:
    """Static response of the riser with a spring keel guide (SI units)."""

    keel_joint: str
    keel_stiffness_n_per_m: float
    #: Riser deflection at the keel [m].
    keel_deflection_m: float
    #: ``X - y(z_k)`` [m]; tends to zero as the stiffness grows.
    keel_gap_m: float
    #: Lateral force of the guide on the riser, ``K (X - y(z_k))`` [N].
    keel_force_n: float
    #: Slope just below and just above the keel [rad].
    keel_angle_lower_rad: float
    keel_angle_upper_rad: float
    #: Bending moment in the riser at the keel [N·m]; zero for a hinge.
    keel_moment_nm: float
    #: Lateral reactions at the wellhead and the tensioner [N], on the riser.
    wellhead_reaction_n: float
    tensioner_reaction_n: float
    elements_lower: int
    elements_upper: int
    #: Radial guide clearance [m] and whether the riser bears on the guide.
    guide_clearance_m: float = 0.0
    keel_in_contact: bool = True
    #: Rotational stiffness of a hinged keel joint [N·m/rad]; zero is free.
    keel_joint_rotational_stiffness_nm_per_rad: float = 0.0


def _element(h: float, ei: float, t0: float, t1: float, w: float):
    """Element stiffness (bending plus geometric) and consistent load vector."""
    kb = ei / h**3 * np.array([
        [12.0, 6 * h, -12.0, 6 * h],
        [6 * h, 4 * h * h, -6 * h, 2 * h * h],
        [-12.0, -6 * h, 12.0, -6 * h],
        [6 * h, 2 * h * h, -6 * h, 4 * h * h],
    ])
    kg = np.zeros((4, 4))
    for xi, wt in zip(_GAUSS_X, _GAUSS_W):
        s = 0.5 * (xi + 1.0)
        # Derivatives of the Hermite shape functions with respect to z.
        dn = np.array([
            (-6 * s + 6 * s * s) / h,
            1 - 4 * s + 3 * s * s,
            (6 * s - 6 * s * s) / h,
            -2 * s + 3 * s * s,
        ])
        kg += wt * 0.5 * h * (t0 + (t1 - t0) * s) * np.outer(dn, dn)
    f = w * np.array([h / 2, h * h / 12, h / 2, -h * h / 12])
    return kb + kg, f


def _count(n: float, h_max: float) -> int:
    return max(4, int(math.ceil(n / h_max)))


def solve_ttr_keel_spring(
    *,
    length_m: float,
    keel_elevation_m: float,
    ei_nm2: float,
    base_tension_n: float,
    submerged_weight_n_per_m: float,
    top_offset_m: float,
    current_load_n_per_m: float,
    keel_stiffness_n_per_m: float,
    keel_joint: str,
    element_length_m: float,
    guide_clearance_m: float = 0.0,
    keel_joint_rotational_stiffness_nm_per_rad: float = 0.0,
) -> TTRKeelSpringResult:
    """Solve the riser on a linear spring keel guide.

    ``base_tension_n`` is the effective tension at the wellhead; the tension
    rises by ``submerged_weight_n_per_m`` per metre to the tensioner.
    ``element_length_m`` is the largest element length; each span is split
    into equal elements no longer than it (at least four per span). It should
    be a fraction of the bending length ``sqrt(EI / T_base)``.
    ``guide_clearance_m`` is the radial gap between the riser and the guide
    centred at the host offset; zero is the earlier bearing guide.
    ``keel_joint_rotational_stiffness_nm_per_rad`` applies to the hinged
    joint only; zero is the free joint.

    Accepted inputs (checked with :mod:`digitalmodel.common.validate`): every
    length, ``ei_nm2``, ``base_tension_n``, ``submerged_weight_n_per_m``,
    ``keel_stiffness_n_per_m`` and ``element_length_m`` finite and positive;
    ``guide_clearance_m`` and ``keel_joint_rotational_stiffness_nm_per_rad``
    finite and not negative, the latter zero unless ``keel_joint="hinge"``;
    ``keel_elevation_m`` in ``(0, length_m)``; ``top_offset_m`` and
    ``current_load_n_per_m`` finite; ``keel_joint`` one of
    :data:`KEEL_JOINTS`.
    """
    L = validate.positive("length_m", length_m)
    zk = validate.in_range("keel_elevation_m", keel_elevation_m, 0.0, L,
                           low_inclusive=False, high_inclusive=False)
    ei = validate.positive("ei_nm2", ei_nm2)
    tb = validate.positive("base_tension_n", base_tension_n)
    q = validate.positive("submerged_weight_n_per_m", submerged_weight_n_per_m)
    X = validate.finite("top_offset_m", top_offset_m)
    w = validate.finite("current_load_n_per_m", current_load_n_per_m)
    K = validate.positive("keel_stiffness_n_per_m", keel_stiffness_n_per_m)
    h_max = validate.positive("element_length_m", element_length_m)
    if keel_joint not in KEEL_JOINTS:
        raise ValueError(f"keel_joint must be one of {KEEL_JOINTS}, got {keel_joint!r}")
    c = validate.non_negative("guide_clearance_m", guide_clearance_m)
    kr = validate.non_negative("keel_joint_rotational_stiffness_nm_per_rad",
                               keel_joint_rotational_stiffness_nm_per_rad)
    if kr > 0.0 and keel_joint != "hinge":
        raise ValueError("keel_joint_rotational_stiffness_nm_per_rad applies to "
                         f"keel_joint='hinge' only, got {keel_joint!r}")

    n1, n2 = _count(zk, h_max), _count(L - zk, h_max)
    z = np.concatenate([np.linspace(0.0, zk, n1 + 1), np.linspace(zk, L, n2 + 1)[1:]])
    nn = z.size
    kn = n1  # keel node index
    # DOFs: v_i = 2 i, theta_i = 2 i + 1; a hinge adds theta_k+ at the end.
    ndof = 2 * nn + (1 if keel_joint == "hinge" else 0)
    th_up = 2 * nn if keel_joint == "hinge" else 2 * kn + 1

    def solve(guide: bool, rest: float):
        rows, cols, vals = [], [], []
        F = np.zeros(ndof)
        elements = []
        for e in range(nn - 1):
            a, b = z[e], z[e + 1]
            ke, fe = _element(b - a, ei, tb + q * a, tb + q * b, w if b <= zk else 0.0)
            th_a = th_up if e == kn else 2 * e + 1
            dofs = [2 * e, th_a, 2 * e + 2, 2 * e + 3]
            elements.append((dofs, ke, fe))
            for i in range(4):
                F[dofs[i]] += fe[i]
                for j in range(4):
                    rows.append(dofs[i])
                    cols.append(dofs[j])
                    vals.append(ke[i, j])
        if kr > 0.0:
            th_lo = 2 * kn + 1
            for i, j, v in ((th_lo, th_lo, kr), (th_up, th_up, kr),
                            (th_lo, th_up, -kr), (th_up, th_lo, -kr)):
                rows.append(i)
                cols.append(j)
                vals.append(v)
        if guide:
            rows.append(2 * kn)
            cols.append(2 * kn)
            vals.append(K)
            F[2 * kn] += K * rest
        Kg = coo_matrix((vals, (rows, cols)), shape=(ndof, ndof)).tocsr()

        fixed = {0: 0.0, 2 * (nn - 1): X}
        free = np.array([d for d in range(ndof) if d not in fixed])
        u = np.zeros(ndof)
        for d, val in fixed.items():
            u[d] = val
        rhs = F[free] - Kg[free][:, list(fixed)] @ np.array(list(fixed.values()))
        u[free] = spsolve(Kg[free][:, free].tocsc(), rhs)
        reaction = Kg @ u - F
        return u, reaction, elements

    contact = True
    rest = X
    if c > 0.0:
        u, _, _ = solve(False, X)
        free_gap = X - float(u[2 * kn])
        contact = abs(free_gap) > c
        rest = X - math.copysign(c, free_gap)
    u, reaction, elements = solve(contact, rest)

    dofs_low, ke_low, fe_low = elements[kn - 1]
    end = ke_low @ u[dofs_low] - fe_low
    # End force vector entry 3 is the moment the node applies to the element
    # end; the internal moment EI y'' at the element end is its value.
    moment = 0.0 if keel_joint == "hinge" and kr == 0.0 else float(end[3])
    yk = float(u[2 * kn])
    return TTRKeelSpringResult(
        keel_joint=keel_joint,
        keel_stiffness_n_per_m=K,
        keel_deflection_m=yk,
        keel_gap_m=X - yk,
        keel_force_n=K * (rest - yk) if contact else 0.0,
        keel_angle_lower_rad=float(u[2 * kn + 1]),
        keel_angle_upper_rad=float(u[th_up]),
        keel_moment_nm=moment,
        wellhead_reaction_n=float(reaction[0]),
        tensioner_reaction_n=float(reaction[2 * (nn - 1)]),
        elements_lower=n1,
        elements_upper=n2,
        guide_clearance_m=c,
        keel_in_contact=contact,
        keel_joint_rotational_stiffness_nm_per_rad=kr,
    )
