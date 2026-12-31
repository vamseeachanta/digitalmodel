"""Laterally loaded pile on nonlinear p-y springs, solved by OpenSeesPy (#4180).

The beam model, axes, signs and the conditioning limit are those of
``pile_chain.solve_lateral_pile``. Each node with resistance carries an
``ElasticMultiLinear`` zeroLength spring that follows its p-y backbone (a
``geotechnical.py_curves.Curve``, mirrored for negative deflection) times the
node's tributary length, with a constant tail after the last point as in
``Curve.resistance_at``. Units: m, kN, kN m, EI in kN m**2, p in kN/m.

The springs are nonlinear elastic: the response follows the origin-loading
backbone, with no unloading or cyclic hysteresis. A descending backbone can
have more than one equilibrium or none; a solve that does not converge raises
RuntimeError.
"""

from __future__ import annotations

import numpy as np

from digitalmodel.common.validate import in_range
from digitalmodel.geotechnical.py_curves import Curve
from digitalmodel.solvers.opensees.pile_chain import _bending, _check

MAX_STEPS = 1000
# Newton stops when the displacement increment is 1e-12 of the step's first.
NEWTON_RTOL = 1e-12
NEWTON_ITERATIONS = 100
# Spring reactions read back from the backbones must balance the head loads.
BALANCE_RTOL = 1e-8


def _curves(curves) -> tuple[Curve, ...]:
    if isinstance(curves, (str, bytes)) or not hasattr(curves, "__iter__"):
        raise TypeError(f"curves must be a sequence of Curve, got {curves!r}")
    curves = tuple(curves)
    for curve in curves:
        if not isinstance(curve, Curve):
            raise TypeError(f"curves must hold Curve items, got {curve!r}")
        if curve.resistance_unit != "kN/m" or not curve.symmetric:
            raise ValueError("p-y curves must be symmetric lateral curves in kN/m")
    return curves


def solve_py_pile(length, EI, curves, head_shear=0.0, head_moment=0.0, n_steps=10) -> dict:
    """Solve a free-head pile on nonlinear p-y springs for a head shear and moment.

    Accepted domain: ``length`` (m) and ``EI`` (kN m**2) finite and positive;
    ``curves`` a sequence of ``n_elements + 1`` symmetric ``Curve`` items in
    kN/m, one per node from head to tip, so ``n_elements`` is in [2, 2000];
    the initial slope ``resistances[1] / displacements_m[1]`` positive at two
    or more nodes; ``head_shear`` (kN) and ``head_moment`` (kN m) finite;
    ``n_steps`` (equal load increments) an integer (Python or NumPy, not
    boolean) in [1, 1000]. The conditioning limit of ``solve_lateral_pile``
    applies to the initial slopes. Booleans, NaN, None, complex, time values,
    masked entries and text are refused. RuntimeError means OpenSees did not
    converge or the reactions do not balance the head loads within 1e-8.

    Returns ``z``, ``deflection``, ``rotation``, ``moment`` (internal bending
    moment) and ``reaction`` (soil resistance p, kN/m), 1-D arrays from head
    to tip.
    """
    if not isinstance(n_steps, (int, np.integer)) or isinstance(n_steps, (bool, np.bool_)):
        raise TypeError(f"n_steps must be an integer, got {n_steps!r}")
    steps = int(in_range("n_steps", n_steps, 1, MAX_STEPS))
    curves = _curves(curves)
    k_initial = np.array([c.resistances[1] / c.displacements_m[1] for c in curves])
    n_elements = len(curves) - 1
    n, length, EI, _, shear, moment, _ = _check(length, EI, k_initial, n_elements, head_shear, head_moment)
    z = np.linspace(0.0, length, n + 1)
    tributary = np.full(n + 1, length / n)
    tributary[[0, -1]] *= 0.5
    if shear == 0.0 and moment == 0.0:
        zero = np.zeros(n + 1)
        return {"z": z, "deflection": zero, "rotation": zero.copy(), "moment": zero.copy(), "reaction": zero.copy()}
    import openseespy.opensees as ops

    ops.wipe()
    try:
        ops.model("basic", "-ndm", 2, "-ndf", 3)
        ops.geomTransf("Linear", 1)
        for i, x in enumerate(z, start=1):
            ops.node(i, float(x), 0.0)
            ops.fix(i, 1, 0, 0)
        for e in range(1, n + 1):
            ops.element("elasticBeamColumn", e, e, e + 1, 1.0, EI, 1.0, 1)
        for i, curve in enumerate(curves):
            if max(curve.resistances) <= 0.0:
                continue
            y = np.array(curve.displacements_m[1:] + (2.0 * curve.displacements_m[-1],))
            p = np.array(curve.resistances[1:] + (curve.resistances[-1],)) * tributary[i]
            strain = np.concatenate([-y[::-1], [0.0], y]).tolist()
            stress = np.concatenate([-p[::-1], [0.0], p]).tolist()
            anchor, tag = n + 2 + i, n + 1 + i
            ops.node(anchor, float(z[i]), 0.0)
            ops.fix(anchor, 1, 1, 1)
            ops.uniaxialMaterial("ElasticMultiLinear", tag, 0.0, "-strain", *strain, "-stress", *stress)
            ops.element("zeroLength", tag, anchor, i + 1, "-mat", tag, "-dir", 2)
        ops.timeSeries("Linear", 1)
        ops.pattern("Plain", 1, 1)
        ops.load(1, 0.0, shear, moment)
        ops.system("BandGeneral")
        ops.numberer("RCM")
        ops.constraints("Plain")
        ops.test("RelativeNormDispIncr", NEWTON_RTOL, NEWTON_ITERATIONS)
        ops.algorithm("Newton")
        ops.integrator("LoadControl", 1.0 / steps)
        ops.analysis("Static")
        if ops.analyze(steps) != 0:
            raise RuntimeError("OpenSees p-y analysis did not converge")
        deflection = np.array([ops.nodeDisp(i, 2) for i in range(1, n + 2)])
        rotation = np.array([ops.nodeDisp(i, 3) for i in range(1, n + 2)])
    finally:
        ops.wipe()
    if not (np.isfinite(deflection).all() and np.isfinite(rotation).all()):
        raise RuntimeError("OpenSees result is not finite")
    p = np.array([c.resistance_at(float(y)) for c, y in zip(curves, deflection)])
    force = p * tributary
    torque = force * z
    if (abs(force.sum() - shear) > BALANCE_RTOL * (np.abs(force).sum() + abs(shear))
            or abs(torque.sum() - moment) > BALANCE_RTOL * (np.abs(torque).sum() + abs(moment))):
        raise RuntimeError("p-y reactions do not balance the head loads")
    return {"z": z, "deflection": deflection, "rotation": rotation,
            "moment": _bending(z, force, moment), "reaction": p}
