"""
ABOUTME: Riser bending strain from measured acceleration (issue #5831): frequency-
domain double integration to displacement, least-squares fit to the riser mode
shapes, then strain along the whole length.

Method
------
1. Displacement at each sensor from its acceleration record:
   ``X(f) = -A(f) / (2 pi f)**2`` for ``f_low <= f <= f_high``, zero elsewhere,
   with ``A`` the discrete Fourier transform of the record. Double integration
   multiplies low-frequency content by ``1 / (2 pi f)**2``. The high-pass edge
   ``f_low`` therefore removes the drift that integrating offset and sensor
   noise would cause. It also removes any real response below ``f_low``.
2. Modal amplitudes ``q_n(t)`` from ``w(x_s, t) = sum_n q_n(t) phi_n(x_s)``, by
   least squares, with ``phi_n = sin(n pi x / L)`` (pinned-pinned or
   tension-controlled riser, as in :mod:`.modal_reconstruction`).
3. Strain ``eps(x, t) = r * sum_n q_n(t) phi_n''(x)``, which can go to
   :func:`.measured_damage.strain_damage_rate`.

The same layout checks as :func:`.modal_reconstruction.reconstruct_strain`
apply: a mode that no sensor sees, a rank-deficient sensor-to-mode matrix and
a condition number above ``max_condition`` are refused.

Limits: uniform sampling. The DFT treats the record as periodic, so a record
that does not hold a whole number of response cycles leaks at its ends; trim
or taper the record, or discard the first and last few seconds of the
output. Uniform section and tension, one plane of motion per call. No
transverse-sensitivity, tilt or gravity correction of the accelerometers.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Optional, Sequence

import numpy as np

from .modal_reconstruction import (
    _MIN_MODE_VISIBILITY,
    _as_modes,
    _as_positions,
    _layout_rank_tolerance,
    _positive_scalar,
    _real_array,
    modal_curvature,
)
from .models import BoundaryCondition


def acceleration_to_displacement(
    acceleration,
    sample_rate_hz,
    f_low_hz,
    f_high_hz=None,
) -> np.ndarray:
    """Displacement [m] from acceleration [m/s^2] by band-limited double integration.

    Args:
        acceleration: Acceleration [m/s^2], shape ``(n_times,)`` or
            ``(n_channels, n_times)``, uniformly sampled. All values must be
            finite.
        sample_rate_hz: Sampling rate [Hz].
        f_low_hz: High-pass edge [Hz], above zero and below ``f_high_hz``.
            Content below this edge is removed; a bin on the edge is kept.
        f_high_hz: Low-pass edge [Hz], inclusive. Default: the Nyquist
            frequency.

    Returns:
        Displacement [m] with the shape of ``acceleration`` and zero mean.
    """
    acc = _real_array("acceleration", acceleration).astype(float)
    if acc.ndim not in (1, 2) or acc.shape[-1] < 4:
        raise ValueError(
            f"acceleration must have shape (n_times,) or (n_channels, n_times) with n_times >= 4, got {acc.shape}"
        )
    if not np.all(np.isfinite(acc)):
        raise ValueError("acceleration must be finite (no NaN or missing channels)")
    fs = _positive_scalar("sample_rate_hz", sample_rate_hz)
    nyquist = fs / 2.0
    f_low = _positive_scalar("f_low_hz", f_low_hz)
    f_high = nyquist if f_high_hz is None else _positive_scalar("f_high_hz", f_high_hz)
    if not f_low < f_high <= nyquist:
        raise ValueError(
            f"need 0 < f_low_hz < f_high_hz <= Nyquist ({nyquist} Hz), got f_low_hz={f_low}, f_high_hz={f_high}"
        )
    n = acc.shape[-1]
    f = np.fft.rfftfreq(n, d=1.0 / fs)
    # Both edges are inclusive. A bin that should sit exactly on an edge can be
    # stored a few ulps off it (bin 3 of 200 samples at 20 Hz is
    # 0.30000000000000004 Hz), so each edge is widened by a millionth of the bin
    # spacing. That is far above roundoff and far below the next bin.
    tol = 1e-6 * fs / n
    keep = (f > 0.0) & (f >= f_low - tol) & (f <= f_high + tol)
    if not np.any(keep):
        raise ValueError(
            f"no frequency bin of the {n}-sample record lies in {f_low}..{f_high} Hz "
            f"(bin spacing {fs / n} Hz); use a longer record or a wider band"
        )
    gain = np.zeros_like(f)
    gain[keep] = -1.0 / (2.0 * np.pi * f[keep]) ** 2
    return np.fft.irfft(np.fft.rfft(acc, axis=-1) * gain, n=n, axis=-1)


def mode_shapes(
    x: Sequence[float],
    length: float,
    modes: Sequence[int],
    boundary: BoundaryCondition = BoundaryCondition.PINNED_PINNED,
) -> np.ndarray:
    """Mode shapes ``phi_n(x) = sin(n pi x / L)``, shape ``(len(x), len(modes))``.

    Same arguments and checks as :func:`.modal_reconstruction.modal_curvature`.
    """
    curvature = modal_curvature(x, length, modes, boundary)
    k = _as_modes(modes) * np.pi / _positive_scalar("length", length)
    return curvature / -(k**2)


@dataclass(frozen=True)
class AccelerationReconstruction:
    """Result of :func:`reconstruct_strain_from_acceleration`.

    Attributes:
        modes: Mode numbers used in the fit.
        modal_amplitudes: ``q_n(t)`` [m], shape ``(n_modes, n_times)``.
        sensor_displacement: Integrated displacement at the sensors [m],
            shape ``(n_sensors, n_times)``.
        x: Output positions [m].
        strain: Reconstructed strain [-] at ``x``, shape ``(n_x, n_times)``.
        sensor_residual_rms_m: RMS of integrated minus fitted displacement at
            the sensors [m].
        condition_number: Condition number of the sensor-to-mode matrix.
    """

    modes: np.ndarray
    modal_amplitudes: np.ndarray
    sensor_displacement: np.ndarray
    x: np.ndarray
    strain: np.ndarray
    sensor_residual_rms_m: float
    condition_number: float


def reconstruct_strain_from_acceleration(
    sensor_x: Sequence[float],
    acceleration,
    sample_rate_hz,
    length: float,
    strain_radius: float,
    modes: Sequence[int],
    f_low_hz,
    f_high_hz=None,
    output_x: Optional[Sequence[float]] = None,
    boundary: BoundaryCondition = BoundaryCondition.PINNED_PINNED,
    max_condition: float = 1.0e8,
) -> AccelerationReconstruction:
    """Fit integrated sensor displacement to the mode shapes; return strain along the length.

    Args:
        sensor_x: Accelerometer positions along the riser [m].
        acceleration: Acceleration [m/s^2] normal to the riser in one plane,
            shape ``(n_sensors, n_times)``.
        sample_rate_hz: Sampling rate [Hz].
        length: Span between the ends [m].
        strain_radius: Radial distance of the strain fibre from the neutral axis [m].
        modes: Mode numbers to fit; at most as many as there are sensors.
        f_low_hz, f_high_hz: Integration band [Hz]; see
            :func:`acceleration_to_displacement`.
        output_x: Positions for the reconstructed strain [m]. Default: 201
            points from 0 to ``length``.
        boundary: ``PINNED_PINNED`` or ``TENSION_CONTROLLED``.
        max_condition: Refuse the fit above this condition number of the
            sensor-to-mode matrix.

    Returns:
        :class:`AccelerationReconstruction`.
    """
    length = _positive_scalar("length", length)
    r = _positive_scalar("strain_radius", strain_radius)
    xs = _as_positions("sensor_x", sensor_x, length)
    ns = _as_modes(modes)
    acc = _real_array("acceleration", acceleration)
    if acc.ndim != 2 or acc.shape[0] != xs.size:
        raise ValueError(
            f"acceleration must have shape (n_sensors, n_times) with n_sensors={xs.size}, got {acc.shape}"
        )
    if ns.size > xs.size:
        raise ValueError(f"{ns.size} modes cannot be fitted to {xs.size} sensors; use at most {xs.size} modes")
    disp = acceleration_to_displacement(acc, sample_rate_hz, f_low_hz, f_high_hz)

    shapes = mode_shapes(xs, length, ns, boundary)
    visibility = np.max(np.abs(shapes), axis=0)
    unseen = ns[visibility < _MIN_MODE_VISIBILITY]
    if unseen.size:
        raise ValueError(
            f"modes {unseen.tolist()} are not seen by any sensor (every sensor on a node); "
            "move sensors off mode nodes or drop those modes"
        )
    args = np.outer(xs, ns * np.pi / length)
    if np.linalg.matrix_rank(shapes, tol=_layout_rank_tolerance(shapes, args)) < ns.size:
        raise ValueError(
            f"sensor layout cannot separate modes {ns.tolist()} (rank-deficient sensor-to-mode matrix); "
            "move sensors off mode nodes or fit fewer modes"
        )
    singular = np.linalg.svd(shapes, compute_uv=False)
    cond = float(singular[0] / singular[-1]) if singular[-1] > 0.0 else float("inf")
    if not cond <= max_condition:
        raise ValueError(
            f"sensor layout cannot separate modes {ns.tolist()} (condition number {cond:.3g}); "
            "move sensors off mode nodes or fit fewer modes"
        )
    q, _, solver_rank, _ = np.linalg.lstsq(shapes, disp, rcond=None)
    if solver_rank < ns.size:
        raise ValueError(
            f"sensor layout cannot separate modes {ns.tolist()} (solver rank {solver_rank} < {ns.size}); "
            "move sensors off mode nodes or fit fewer modes"
        )
    residual = disp - shapes @ q
    out_x = np.linspace(0.0, length, 201) if output_x is None else _as_positions("output_x", output_x, length)
    strain = r * modal_curvature(out_x, length, ns, boundary) @ q
    return AccelerationReconstruction(
        modes=ns,
        modal_amplitudes=q,
        sensor_displacement=disp,
        x=out_x,
        strain=strain,
        sensor_residual_rms_m=float(np.sqrt(np.mean(residual**2))),
        condition_number=cond,
    )
