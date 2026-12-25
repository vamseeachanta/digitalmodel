"""Laterally loaded pile on linear Winkler springs, solved by OpenSeesPy (#4180).

Optional dependency: ``pip install digitalmodel[opensees]`` (openseespy 3.7.1.2).
Inputs are checked before OpenSees is imported, so a bad model is refused
without it.

The pile runs down the global X axis from the head (x = 0) to the tip
(x = length) as ``n_elements`` equal elastic beam elements. Each node carries a
lateral zeroLength spring of stiffness ``k * tributary length`` (half an element
at the head and the tip), so ``k`` is the subgrade reaction per unit pile length
per unit deflection (force/length**2). Axial motion is fixed at every node; the
chain is lateral only. Units are the caller's consistent set.

Sign convention: deflection along +Y; rotation and moment counterclockwise
about +Z. A positive ``head_shear`` pushes the head to +Y. A positive
``head_moment`` turns the head counterclockwise, which moves it to -Y, so a
moment that adds to a positive shear is negative. ``moment[0]`` equals
``head_moment``. Nonlinear p-y springs are not in this chain yet.

OpenSees solves the model in float64. Its result is then refined against a
residual computed from element deformations, with float64 banded corrections
of the same discrete model, so round-off in an ill-conditioned chain (a free
length above the mudline, or many elements) does not reach the result. The
returned deflection, rotation and moment are computed from the refined
displacements.
"""

from __future__ import annotations

import numpy as np

from digitalmodel.common.validate import finite, in_range, non_negative_values, positive

# Above about 2000 elements round-off grows as n**4: at beta L = 12 the lateral
# balance error is 3e-7 at 2000 elements and 3e-4 at 10000.
MAX_ELEMENTS = 2000
# Conditioning of the chain: kappa = EI / (k_mean * h**4), h = length / n_elements,
# k_mean the length-weighted mean of k. Above KAPPA_MAX the model is refused
# before the solve. For uniform k, kappa = 1 / (4 (beta h)**4), so the limit is
# beta L >= (2.5e-12)**0.25 n_elements = 1.25743e-3 n_elements. kappa is a cheap
# screen only: with a free length above the mudline (k zero on part of the
# pile) the real condition number is far higher (4.5e15 at kappa 6.1e10 in the
# second reader's repro), so the solve is refined below.
KAPPA_MAX = 1e11
# Iterative refinement of the OpenSees result (Wilkinson): the residual is
# computed from element deformations (chord rotation removed), which round-off
# in a near-rigid motion does not swamp, and each correction is a float64 banded
# solve of the same discrete model. A result is accepted once a correction is at
# most REFINE_RTOL of the result and at most half the one before it (so the
# error left is at most about REFINE_RTOL), or at most 64 eps (round-off noise),
# within REFINE_STEPS steps. A first correction above MAX_CORRECTION of the
# OpenSees result is refused: OpenSees did not solve the model this module
# describes to it.
REFINE_RTOL = 1e-12
REFINE_STEPS = 30
MAX_CORRECTION = 0.1


def is_opensees_available() -> bool:
    """Return True when openseespy is importable.

    openseespy raises RuntimeError, not ImportError, when its native library
    cannot load (for example libblas.so.3 missing), so both count as absent.
    """
    try:
        import openseespy.opensees  # noqa: F401
    except (ImportError, RuntimeError):
        return False
    return True


def _check(length, EI, k, n_elements, head_shear, head_moment):
    """Return checked inputs, node springs and kappa; refuse anything malformed."""
    if not isinstance(n_elements, (int, np.integer)):  # in_range refuses booleans
        raise TypeError(f"n_elements must be an integer, got {n_elements!r}")
    n = int(in_range("n_elements", n_elements, 2, MAX_ELEMENTS))
    length = positive("length", length)
    EI = positive("EI", EI)
    if np.ndim(k) == 0:
        k_nodes = np.full(n + 1, positive("k", k))
    else:
        k_nodes = non_negative_values("k", k)
        if k_nodes.shape != (n + 1,):
            raise ValueError(f"k needs one value per node, shape ({n + 1},), got {k_nodes.shape}")
    # Axial motion is fixed, so springs at two distinct nodes stop both lateral
    # rigid motions (translation and rotation); fewer leave a mechanism.
    if np.count_nonzero(k_nodes > 0.0) < 2:
        raise ValueError("k must be positive at two or more nodes, otherwise the pile is a mechanism")
    shear, moment = finite("head_shear", head_shear), finite("head_moment", head_moment)
    h = length / n
    tributary = np.full(n + 1, h)
    tributary[[0, -1]] *= 0.5
    with np.errstate(all="ignore"):
        spring = k_nodes * tributary
        k_mean = np.sum(spring) / length
        # kappa <= KAPPA_MAX written without a division; an underflowed h**4
        # (zero-length elements) gives 0 here and is refused.
        limit = KAPPA_MAX * k_mean * np.float64(h) ** 4
        if not EI <= limit:
            # kappa <= KAPPA_MAX  <=>  n <= length * (KAPPA_MAX * k_mean / EI)**0.25.
            n_max = length * (KAPPA_MAX * k_mean / EI) ** 0.25
            n_max = int(min(n_max, MAX_ELEMENTS)) if np.isfinite(n_max) else 0
            while n_max >= 2 and not EI <= KAPPA_MAX * k_mean * np.float64(length / n_max) ** 4:
                n_max -= 1
            hint = f"; use n_elements <= {n_max}" if n_max >= 2 else ""
            raise ValueError(
                f"model too ill-conditioned to solve: EI / (k_mean h**4) exceeds {KAPPA_MAX:g}{hint}"
            )
        kappa = float(EI / (k_mean * np.float64(h) ** 4))
    return n, length, EI, spring, shear, moment, kappa


def _forces(z, EI, spring, u):
    """Return element end moments (i end, j end) and shears, and the node residual."""
    v, t = u[0::2], u[1::2]
    h = np.diff(z)
    psi = (v[1:] - v[:-1]) / h  # chord rotation; the rigid part of the motion
    a, b = t[:-1] - psi, t[1:] - psi
    m_i = 2.0 * EI / h * ((a + a) + b)
    m_j = 2.0 * EI / h * (a + (b + b))
    shear_i = (m_i + m_j) / h
    reaction = np.zeros_like(u)
    reaction[0::2] = spring * v
    reaction[0:-2:2] += shear_i
    reaction[2::2] -= shear_i
    reaction[1:-2:2] += m_i
    reaction[3::2] += m_j
    return m_i, m_j, reaction


def _stiffness_bands(z, EI, spring):
    """Return the lateral stiffness (DOFs v0, theta0, v1, ...) in solve_banded form."""
    n = len(z) - 1
    h = np.diff(z)
    a, b, c, d = 12.0 * EI / h**3, 6.0 * EI / h**2, 4.0 * EI / h, 2.0 * EI / h
    ke = np.array([[a, b, -a, b], [b, c, -b, d], [-a, -b, a, -b], [b, d, -b, c]])  # (4, 4, n)
    bands = np.zeros((7, 2 * (n + 1)))
    dof = 2 * np.arange(n)
    for r in range(4):
        for col in range(4):
            np.add.at(bands, (3 + r - col, dof + col), ke[r, col])
    bands[3, 0::2] += spring
    return bands


def _refine(z, EI, spring, shear, moment, deflection, rotation):
    """Refine an OpenSees solution; return deflection, rotation and node moments.

    Raises RuntimeError when the first correction exceeds MAX_CORRECTION or the
    corrections do not converge to REFINE_RTOL within REFINE_STEPS.
    """
    from scipy.linalg import solve_banded

    load = np.zeros(2 * len(z))
    load[0], load[1] = shear, moment
    u = np.empty_like(load)
    u[0::2], u[1::2] = deflection, rotation
    bands = _stiffness_bands(z, EI, spring)
    previous = np.inf
    for step in range(REFINE_STEPS):
        with np.errstate(all="ignore"):
            correction = solve_banded((3, 3), bands, load - _forces(z, EI, spring, u)[2])
            u = u + correction
            size = max(
                float(np.max(np.abs(correction[i::2])) / max(np.max(np.abs(u[i::2])), 1e-300))
                for i in (0, 1)
            )
        if not np.isfinite(size) or (step == 0 and size > MAX_CORRECTION):
            break
        # Corrections at round-off level (64 eps) are noise and need not halve.
        if step > 0 and size <= REFINE_RTOL and (size <= 0.5 * previous or size <= 64 * np.finfo(float).eps):
            m_i, m_j, _ = _forces(z, EI, spring, u)
            return u[0::2], u[1::2], np.append(m_i, -m_j[-1])
        previous = size
    raise RuntimeError("OpenSees result could not be refined to round-off (model too ill-conditioned)")


def solve_lateral_pile(length, EI, k, n_elements=200, head_shear=0.0, head_moment=0.0) -> dict:
    """Solve a free-head pile on linear springs for a head shear and moment.

    Accepted domain: ``length`` and ``EI`` finite and positive; ``k`` a finite
    positive scalar (uniform) or a 1-D array of ``n_elements + 1`` finite,
    non-negative node values from head to tip, positive at two or more nodes;
    ``n_elements`` an integer (Python or NumPy, not boolean) in [2, 2000];
    ``head_shear`` and ``head_moment`` finite; and the conditioning
    ``kappa = EI / (k_mean * h**4)`` at most ``KAPPA_MAX`` = 1e11, where
    ``h = length / n_elements`` and ``k_mean`` is the length-weighted mean of
    ``k``. A model above that limit raises ValueError before the solve; for
    uniform ``k`` the limit is ``beta * length >= 1.25743e-3 * n_elements``
    (beta = (k / 4EI)**0.25), so beta L below 2.51 is refused at 2000 elements
    and below 0.251 at 200; fewer elements solve such a pile, and the message
    gives the largest accepted ``n_elements``. A solve whose result is not
    finite, or that the refinement changes by more than 10 % or cannot refine
    until a correction is at most 1e-12 of the result within 30 steps, raises
    RuntimeError.
    Booleans, NaN, None, complex, time values, masked entries and text are
    refused. OpenSees holds one global model: the call wipes any model the
    caller had open.

    Returns ``z`` (node depths), ``deflection``, ``rotation`` and ``moment``
    (internal bending moment at each node), all 1-D arrays from head to tip.
    """
    n, length, EI, spring, shear, moment, _ = _check(length, EI, k, n_elements, head_shear, head_moment)
    import openseespy.opensees as ops

    z = np.linspace(0.0, length, n + 1)
    ops.wipe()
    try:
        ops.model("basic", "-ndm", 2, "-ndf", 3)
        ops.geomTransf("Linear", 1)
        for i, x in enumerate(z, start=1):
            ops.node(i, float(x), 0.0)
            ops.fix(i, 1, 0, 0)
        for e in range(1, n + 1):
            # Unit area and Iz with E = EI give the bending stiffness EI.
            ops.element("elasticBeamColumn", e, e, e + 1, 1.0, EI, 1.0, 1)
        for i in np.flatnonzero(spring > 0.0):
            anchor, tag = n + 2 + int(i), n + 1 + int(i)
            ops.node(anchor, float(z[i]), 0.0)
            ops.fix(anchor, 1, 1, 1)
            ops.uniaxialMaterial("Elastic", tag, float(spring[i]))
            ops.element("zeroLength", tag, anchor, int(i) + 1, "-mat", tag, "-dir", 2)
        ops.timeSeries("Linear", 1)
        ops.pattern("Plain", 1, 1)
        ops.load(1, 0.0, shear, moment)
        ops.system("BandGeneral")
        ops.numberer("RCM")
        ops.constraints("Plain")
        ops.integrator("LoadControl", 1.0)
        ops.algorithm("Linear")
        ops.analysis("Static")
        if ops.analyze(1) != 0:
            raise RuntimeError("OpenSees static analysis failed")
        deflection = np.array([ops.nodeDisp(i, 2) for i in range(1, n + 2)])
        rotation = np.array([ops.nodeDisp(i, 3) for i in range(1, n + 2)])
    finally:
        ops.wipe()
    if not (np.isfinite(deflection).all() and np.isfinite(rotation).all()):
        raise RuntimeError("OpenSees result is not finite")
    deflection, rotation, bending = _refine(z, EI, spring, shear, moment, deflection, rotation)
    return {"z": z, "deflection": deflection, "rotation": rotation, "moment": bending}
