"""
ABOUTME: Modal reconstruction of riser bending strain from a few measured strain
channels (issue #5831, step 2): least-squares fit of the channels to the riser's
mode shapes, then strain along the whole length.

Method
------
The riser displacement is written as a sum of mode shapes,
``w(x, t) = sum_n q_n(t) phi_n(x)``. Bending strain at radial distance ``r`` from
the neutral axis is ``eps(x, t) = r * d2w/dx2 = r * sum_n q_n(t) phi_n''(x)``.
With strain measured at ``S`` sensor positions and ``N <= S`` modes, the modal
amplitudes ``q`` are the least-squares solution of ``A q = eps_s`` with
``A[s, n] = r * phi_n''(x_s)``. Strain anywhere else follows from the same sum.

Mode shapes are those of :mod:`digitalmodel.subsea.viv_analysis.riser`
(``riser_natural_frequency``): pinned-pinned ``phi_n = sin(n pi x / L)``, which
are also the modes of a tension-controlled riser with uniform tension. Their
curvature is ``phi_n'' = -(n pi / L)**2 sin(n pi x / L)``.

Sign convention: positive strain is on the fibre at ``+r`` for positive
curvature. The fit and the reconstruction use the same convention, so measured
strain only needs to come from fibres on one side (or be converted to curvature
times ``r`` beforehand).

Limits: uniform section and uniform tension (sinusoidal modes); strain channels
only (acceleration channels need a frequency-domain step that is not here); one
plane of motion per call (fit cross-flow and in-line separately).
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Optional, Sequence

import numpy as np

from .models import BoundaryCondition, canonical_boundary_condition

_SINUSOIDAL_MODES = (BoundaryCondition.PINNED_PINNED, BoundaryCondition.TENSION_CONTROLLED)


def _as_positions(name: str, x: object, length: float) -> np.ndarray:
    arr = np.atleast_1d(np.asarray(x, dtype=float))
    if arr.ndim != 1 or arr.size == 0:
        raise ValueError(f"{name} must be a non-empty 1-D sequence of positions [m]")
    if not np.all(np.isfinite(arr)):
        raise ValueError(f"{name} must be finite")
    if np.any(arr < 0.0) or np.any(arr > length):
        raise ValueError(f"{name} must lie within 0 and the length {length} m")
    return arr


def _as_modes(modes: Sequence[int]) -> np.ndarray:
    arr = np.atleast_1d(np.asarray(modes))
    if arr.ndim != 1 or arr.size == 0:
        raise ValueError("modes must be a non-empty sequence of mode numbers")
    if not all(float(n) == int(n) and int(n) >= 1 for n in arr):
        raise ValueError(f"mode numbers must be whole numbers >= 1, got {list(arr)}")
    ints = arr.astype(int)
    if len(set(ints.tolist())) != ints.size:
        raise ValueError("mode numbers must not repeat")
    return ints


def _check_length(length: float) -> float:
    length = float(length)
    if not np.isfinite(length) or length <= 0.0:
        raise ValueError(f"length must be positive and finite, got {length!r}")
    return length


def modal_curvature(
    x: Sequence[float],
    length: float,
    modes: Sequence[int],
    boundary: BoundaryCondition = BoundaryCondition.PINNED_PINNED,
) -> np.ndarray:
    """Mode-shape curvature ``phi_n''(x)`` [1/m per m of modal amplitude].

    Args:
        x: Positions along the riser [m], 0 <= x <= length.
        length: Span between the ends [m].
        modes: Mode numbers (1 = fundamental).
        boundary: ``PINNED_PINNED`` or ``TENSION_CONTROLLED`` (both give
            ``phi_n = sin(n pi x / L)``). Other end conditions raise.

    Returns:
        Array of shape ``(len(x), len(modes))``.
    """
    length = _check_length(length)
    xs = _as_positions("x", x, length)
    ns = _as_modes(modes)
    bc = canonical_boundary_condition(boundary)
    if bc not in _SINUSOIDAL_MODES:
        raise ValueError(
            f"modal reconstruction supports pinned-pinned and tension-controlled risers, got {boundary!r}"
        )
    k = ns * np.pi / length
    return -(k**2) * np.sin(np.outer(xs, k))


@dataclass(frozen=True)
class ModalReconstruction:
    """Result of :func:`reconstruct_strain`.

    Attributes:
        modes: Mode numbers used in the fit.
        modal_amplitudes: ``q_n`` [m], shape ``(n_modes,)`` or ``(n_modes, n_times)``.
        x: Output positions [m].
        strain: Reconstructed strain [-] at ``x``, shape ``(n_x,)`` or ``(n_x, n_times)``.
        sensor_residual_rms: RMS of measured minus fitted strain at the sensors [-].
        condition_number: Condition number of the sensor-to-mode matrix; large
            values mean the sensor layout cannot separate the chosen modes.
    """

    modes: np.ndarray
    modal_amplitudes: np.ndarray
    x: np.ndarray
    strain: np.ndarray
    sensor_residual_rms: float
    condition_number: float


def reconstruct_strain(
    sensor_x: Sequence[float],
    measured_strain: Sequence[float] | np.ndarray,
    length: float,
    strain_radius: float,
    modes: Sequence[int],
    output_x: Optional[Sequence[float]] = None,
    boundary: BoundaryCondition = BoundaryCondition.PINNED_PINNED,
    max_condition: float = 1.0e8,
) -> ModalReconstruction:
    """Fit measured strain at a few sensors to the mode shapes; return strain along the length.

    Args:
        sensor_x: Sensor positions along the riser [m].
        measured_strain: Strain [-] at the sensors, shape ``(n_sensors,)`` for one
            instant or ``(n_sensors, n_times)`` for a time series.
        length: Span between the ends [m].
        strain_radius: Radial distance of the strain fibre from the neutral axis [m]
            (usually the outer radius).
        modes: Mode numbers to fit; at most as many as there are sensors.
        output_x: Positions for the reconstructed strain [m]. Default: 201 points
            from 0 to ``length``.
        boundary: End conditions; see :func:`modal_curvature`.
        max_condition: Refuse the fit when the sensor-to-mode matrix condition
            number exceeds this (sensors on mode nodes, repeated positions).

    Returns:
        :class:`ModalReconstruction`.
    """
    length = _check_length(length)
    r = float(strain_radius)
    if not np.isfinite(r) or r <= 0.0:
        raise ValueError(f"strain_radius must be positive and finite, got {strain_radius!r}")
    xs = _as_positions("sensor_x", sensor_x, length)
    ns = _as_modes(modes)
    eps = np.asarray(measured_strain, dtype=float)
    if eps.ndim not in (1, 2) or eps.shape[0] != xs.size:
        raise ValueError(
            f"measured_strain must have shape (n_sensors,) or (n_sensors, n_times) with n_sensors={xs.size}"
        )
    if not np.all(np.isfinite(eps)):
        raise ValueError("measured_strain must be finite")
    if ns.size > xs.size:
        raise ValueError(f"{ns.size} modes cannot be fitted to {xs.size} sensors; use at most {xs.size} modes")

    a = r * modal_curvature(xs, length, ns, boundary)
    singular = np.linalg.svd(a, compute_uv=False)
    cond = float(singular[0] / singular[-1]) if singular[-1] > 0.0 else float("inf")
    if not cond <= max_condition:
        raise ValueError(
            f"sensor layout cannot separate modes {ns.tolist()} (condition number {cond:.3g}); "
            "move sensors off mode nodes or fit fewer modes"
        )
    q, *_ = np.linalg.lstsq(a, eps, rcond=None)
    residual = eps - a @ q
    out_x = np.linspace(0.0, length, 201) if output_x is None else _as_positions("output_x", output_x, length)
    strain = r * modal_curvature(out_x, length, ns, boundary) @ q
    return ModalReconstruction(
        modes=ns,
        modal_amplitudes=q,
        x=out_x,
        strain=strain,
        sensor_residual_rms=float(np.sqrt(np.mean(residual**2))),
        condition_number=cond,
    )


def held_out_strain_error(
    sensor_x: Sequence[float],
    measured_strain: Sequence[float] | np.ndarray,
    held_out: Sequence[int],
    length: float,
    strain_radius: float,
    modes: Sequence[int],
    boundary: BoundaryCondition = BoundaryCondition.PINNED_PINNED,
) -> dict:
    """Reconstruction error at sensors left out of the fit.

    Fits on every sensor except the indices in ``held_out``, predicts strain at
    the held-out positions and compares with what they measured.

    Returns:
        dict with ``rms_error`` [-], ``rms_measured`` [-] (RMS of the held-out
        measurements) and ``relative_rms_error`` [-] (their ratio).
    """
    xs = np.atleast_1d(np.asarray(sensor_x, dtype=float))
    eps = np.asarray(measured_strain, dtype=float)
    idx = np.unique(np.asarray(held_out, dtype=int))
    if idx.size == 0 or idx.min() < 0 or idx.max() >= xs.size:
        raise ValueError("held_out must name at least one valid sensor index")
    keep = np.setdiff1d(np.arange(xs.size), idx)
    fit = reconstruct_strain(
        xs[keep], eps[keep], length, strain_radius, modes, output_x=xs[idx], boundary=boundary
    )
    err = fit.strain - eps[idx]
    rms_err = float(np.sqrt(np.mean(err**2)))
    rms_meas = float(np.sqrt(np.mean(eps[idx] ** 2)))
    return {
        "rms_error": rms_err,
        "rms_measured": rms_meas,
        "relative_rms_error": rms_err / rms_meas if rms_meas > 0.0 else float("inf"),
    }
