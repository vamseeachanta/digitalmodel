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

OpenSees keeps one global model per process. The solve runs in a fresh Python
process (``_py_pile_worker``), so a model, analysis objects or recorders the
caller has open in this process are left as they were, also when the solve
fails. The worker starts with the interpreter's default ``sys.path`` and
``PYTHONPATH``; entries the caller added to ``sys.path`` at run time are not
passed on.
"""

from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path

import numpy as np

from digitalmodel.common.validate import in_range, positive
from digitalmodel.geotechnical.py_curves import Curve
from digitalmodel.solvers.opensees.pile_chain import _bending, _check

MAX_STEPS = 1000
# Newton stops when the norm of the displacement increment is below 1e-12
# times the largest spring strain (m): the tail point, twice the last backbone
# breakpoint. A relative test (increment over
# the step's first) cannot pass at small loads: ElasticMultiLinear round-off
# leaves increments near eps * breakpoint, a ratio of 5e-12 in the second
# reader's 2 m, 1 kN repro. Head-load balance is checked afterwards to 1e-8.
NEWTON_TOL = 1e-12
NEWTON_ITERATIONS = 100
# Spring reactions read back from the backbones must balance the head loads.
BALANCE_RTOL = 1e-8
# Wall-clock limit on the worker (s). The largest model (2000 elements, 1000
# steps, Matlock clay) solved in 11 s in one native run; a hung child is killed
# and reported as RuntimeError. The worker starts no process of its own.
WORKER_TIMEOUT_S = 600.0


_WORKER = Path(__file__).with_name("_py_pile_worker.py")
_RESULT = "PY_PILE_RESULT "


def _run_worker(job: dict, timeout: float = WORKER_TIMEOUT_S) -> dict:
    """Solve ``job`` in a fresh Python process so the caller's OpenSees model survives.

    ``timeout`` (s) is checked with ``positive``: finite, real and above zero.
    """
    seconds = positive("timeout", timeout)
    try:
        proc = subprocess.run([sys.executable, str(_WORKER)], input=json.dumps(job),
                              capture_output=True, text=True, check=False, timeout=seconds)
    except subprocess.TimeoutExpired:
        raise RuntimeError(f"OpenSees p-y worker timed out after {seconds:g} s") from None
    lines = [ln for ln in proc.stdout.splitlines() if ln.startswith(_RESULT)]
    if not lines:
        raise RuntimeError(f"OpenSees p-y worker exited with code {proc.returncode} "
                           f"and no result: {proc.stderr[-500:]}")
    out = json.loads(lines[-1][len(_RESULT):])
    if out.get("error") == "import":
        raise ImportError(f"openseespy cannot be imported: {out.get('message')}")
    if out.get("error") == "converge":
        raise RuntimeError("OpenSees p-y analysis did not converge")
    if "error" in out:
        raise RuntimeError(f"OpenSees p-y worker failed: {out.get('message')}")
    return out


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
    converge, the worker ran past ``WORKER_TIMEOUT_S`` (600 s), or the
    reactions do not balance the head loads within 1e-8.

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
    springs = []
    for i, curve in enumerate(curves):
        if max(curve.resistances) <= 0.0:
            continue
        y = np.array(curve.displacements_m[1:] + (2.0 * curve.displacements_m[-1],))
        p = np.array(curve.resistances[1:] + (curve.resistances[-1],)) * tributary[i]
        springs.append([i, np.concatenate([-y[::-1], [0.0], y]).tolist(),
                        np.concatenate([-p[::-1], [0.0], p]).tolist()])
    tol = NEWTON_TOL * max(max(map(abs, spring[1])) for spring in springs)
    job = {"z": z.tolist(), "EI": EI, "springs": springs, "shear": shear, "moment": moment,
           "steps": steps, "tol": tol, "iterations": NEWTON_ITERATIONS}
    out = _run_worker(job)
    deflection = np.array(out["deflection"], dtype=float)
    rotation = np.array(out["rotation"], dtype=float)
    if not deflection.shape == rotation.shape == z.shape:
        raise RuntimeError(f"OpenSees result must hold {z.size} deflection and rotation values, "
                           f"got shapes {deflection.shape} and {rotation.shape}")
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
