"""Signed relative vertical motion between two bodies (digitalmodel #578, slice 1).

Arithmetic only: rigid-body small-angle kinematics, no operability limit and no
standard is evaluated. The receiving-point and access-point vertical
displacements come from :func:`.reconstruct.vertical_motion_at` and the
relative velocity from :func:`.reconstruct.time_derivative`::

    dz(t) = z_receiving(t) - z_access(t)          (m, positive = receiving above)
    dv(t) = d(dz)/dt                              (m/s)

Units: translations and offsets in m, rotations in deg, times in s. Both bodies
must share one declared frame, phase reference and unit basis and one time
array; no interpolation, phase correction or unit conversion is applied.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np

from .models import MotionForecast
from .reconstruct import time_derivative, vertical_motion_at

SUPPORTED_UNITS = "m-deg-s"
_REQUIRED_DOFS = ("heave", "roll", "pitch")
_ZONE_EPS = 1e-9  # s, same predictable-zone tolerance as reconstruct_motion


@dataclass(frozen=True)
class MotionBasis:
    """Caller declaration of the frame, phase reference and units of a motion."""

    frame: str
    phase_reference: str
    units: str


@dataclass(frozen=True)
class RelativeVerticalMotion:
    """Signed and magnitude relative vertical motion on the shared time grid."""

    t: np.ndarray                       # s
    displacement: np.ndarray            # m, receiving minus access
    velocity: np.ndarray                # m/s
    displacement_magnitude: np.ndarray  # m, >= 0
    velocity_magnitude: np.ndarray      # m/s, >= 0
    basis: MotionBasis
    qualification: str = "arithmetic only; caller-declared basis, not physically verified"
    limit_status: str = "NOT_EVALUATED"


def _check_basis(name: str, basis: object) -> MotionBasis:
    if not isinstance(basis, MotionBasis):
        raise ValueError(f"{name}_basis must be a MotionBasis declaration")
    for field in ("frame", "phase_reference", "units"):
        value = getattr(basis, field)
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"{name}_basis.{field} must be a nonempty string")
    if basis.units != SUPPORTED_UNITS:
        raise ValueError(f"{name}_basis.units must be {SUPPORTED_UNITS!r}, got {basis.units!r}")
    return basis


def _check_offset(name: str, offset: object) -> tuple:
    try:
        arr = np.asarray(offset, dtype=float)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"{name}_offset must be three finite numbers (m)") from exc
    if arr.shape != (3,) or not np.all(np.isfinite(arr)):
        raise ValueError(f"{name}_offset must be three finite numbers (m)")
    return tuple(float(v) for v in arr)


def _check_body(name: str, motion: object) -> MotionForecast:
    if not isinstance(motion, MotionForecast):
        raise ValueError(f"{name} body must be a MotionForecast")
    t = np.array(motion.t, dtype=float)
    if t.ndim != 1 or t.size < 2 or not np.all(np.isfinite(t)) or np.any(np.diff(t) <= 0):
        raise ValueError(f"{name} time array must hold at least two finite, strictly increasing values")
    t0, horizon = float(motion.origin_time), float(motion.horizon)
    if not np.isfinite(t0):
        raise ValueError(f"{name} origin_time must be finite")
    if not np.isfinite(horizon) or horizon <= 0 or not np.isfinite(t0 + horizon):
        raise ValueError(f"{name} horizon must be finite and positive")
    if t[0] < t0 - _ZONE_EPS or t[-1] > t0 + horizon + _ZONE_EPS:
        raise ValueError(f"{name} time array exceeds its horizon [origin_time, origin_time + horizon]")
    dof = {}
    for d in _REQUIRED_DOFS:
        if d not in motion.dof:
            raise ValueError(f"{name} body is missing {d}")
        x = np.array(motion.dof[d], dtype=float)
        if x.shape != t.shape:
            raise ValueError(f"{name} {d} must match the time array shape")
        if not np.all(np.isfinite(x)):
            raise ValueError(f"{name} {d} must be finite")
        dof[d] = x
    return MotionForecast(t=t, dof=dof, origin_time=t0, horizon=horizon)


def relative_vertical_motion(
    receiving: MotionForecast,
    access: MotionForecast,
    receiving_offset,
    access_offset,
    *,
    receiving_basis: MotionBasis,
    access_basis: MotionBasis,
) -> RelativeVerticalMotion:
    """Receiving-point minus access-point vertical displacement and velocity.

    Offsets are ``(rx, ry, rz)`` in m from each body's motion origin. Every
    malformed or mismatched input raises ``ValueError`` before any arithmetic.
    """
    rec_b = _check_basis("receiving", receiving_basis)
    acc_b = _check_basis("access", access_basis)
    for field in ("frame", "phase_reference", "units"):
        if getattr(rec_b, field) != getattr(acc_b, field):
            raise ValueError(f"declared {field} differs between receiving and access")
    r_off = _check_offset("receiving", receiving_offset)
    a_off = _check_offset("access", access_offset)
    rec = _check_body("receiving", receiving)
    acc = _check_body("access", access)
    if rec.t.shape != acc.t.shape or not np.array_equal(rec.t, acc.t):
        raise ValueError("receiving and access time arrays must be identical")
    if rec.origin_time != acc.origin_time:
        raise ValueError("receiving and access origin_time must be identical")
    if rec.horizon != acc.horizon:
        raise ValueError("receiving and access horizon must be identical")

    with np.errstate(over="ignore", invalid="ignore"):
        dz = vertical_motion_at(rec, r_off) - vertical_motion_at(acc, a_off)
        dv = time_derivative(rec.t, dz)
    if not (np.all(np.isfinite(dz)) and np.all(np.isfinite(dv))):
        raise ValueError("computed relative motion is not finite")
    return RelativeVerticalMotion(
        t=rec.t.copy(), displacement=dz, velocity=dv,
        displacement_magnitude=np.abs(dz), velocity_magnitude=np.abs(dv), basis=rec_b,
    )
