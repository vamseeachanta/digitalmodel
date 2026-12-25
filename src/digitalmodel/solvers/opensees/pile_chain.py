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
"""

from __future__ import annotations

import numpy as np

from digitalmodel.common.validate import finite, in_range, non_negative_values, positive

# Above about 2000 elements round-off grows as n**4: at beta L = 12 the lateral
# balance error is 3e-7 at 2000 elements and 3e-4 at 10000.
MAX_ELEMENTS = 2000
# Conditioning of the chain: kappa = EI / (k_mean * h**4), h = length / n_elements,
# k_mean the length-weighted mean of k. Round-off in the solve grows with kappa
# (the second reader's OpenSees balance errors were 4 to 14 times eps * kappa
# for 1000 to 2000 elements); above KAPPA_MAX the model is refused before the
# solve. For uniform k, kappa = 1 / (4 (beta h)**4), so the limit is
# beta L >= 1.26e-3 n_elements. Near the limit (kappa 8.8e10) an independent
# numpy beam model loses 5e-5 to 1e-4 of the head deflection to round-off.
KAPPA_MAX = 1e11
# Lateral balance check (spring reactions against head shear): relative
# tolerance max(BALANCE_RTOL, BALANCE_ROUNDOFF * eps * kappa).
BALANCE_RTOL = 1e-6
BALANCE_ROUNDOFF = 100.0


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
            n_max = length * (k_mean / (KAPPA_MAX * EI)) ** 0.25
            hint = f"; use n_elements <= {int(n_max)}" if np.isfinite(n_max) and n_max >= 2 else ""
            raise ValueError(
                f"model too ill-conditioned to solve: EI / (k_mean h**4) exceeds {KAPPA_MAX:g}{hint}"
            )
        kappa = float(EI / (k_mean * np.float64(h) ** 4))
    return n, length, EI, spring, shear, moment, kappa


def _balanced(spring, deflection, shear, kappa) -> bool:
    """Return True when the spring reactions balance the head shear within round-off."""
    reaction = float(np.sum(spring * deflection))
    scale = max(abs(shear), float(np.sum(np.abs(spring * deflection))), 1e-300)
    rtol = max(BALANCE_RTOL, BALANCE_ROUNDOFF * np.finfo(float).eps * kappa)
    return abs(reaction - shear) <= rtol * scale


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
    uniform ``k`` the limit is ``beta * length >= 1.26e-3 * n_elements``
    (beta = (k / 4EI)**0.25), so beta L below 2.51 is refused at 2000 elements
    and below 0.251 at 200; fewer elements solve such a pile. A solve whose
    result is not finite or whose spring reactions miss the head shear by more
    than ``max(1e-6, 100 * eps * kappa)`` (relative) raises RuntimeError.
    Booleans, NaN, None, complex, time values, masked entries and text are
    refused. OpenSees holds one global model: the call wipes any model the
    caller had open.

    Returns ``z`` (node depths), ``deflection``, ``rotation`` and ``moment``
    (internal bending moment at each node), all 1-D arrays from head to tip.
    """
    n, length, EI, spring, shear, moment, kappa = _check(length, EI, k, n_elements, head_shear, head_moment)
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
        local = [ops.eleResponse(e, "localForce") for e in range(1, n + 1)]
    finally:
        ops.wipe()
    # localForce is (N, V, M) at end i then end j; the internal moment at a node is
    # the i-end moment of the element below it, or the j-end moment of the last one.
    bending = np.array([f[2] for f in local] + [-local[-1][5]])
    if not (np.isfinite(deflection).all() and np.isfinite(bending).all()) or not _balanced(
        spring, deflection, shear, kappa
    ):
        raise RuntimeError("OpenSees result is not finite or out of lateral balance")
    return {"z": z, "deflection": deflection, "rotation": rotation, "moment": bending}
