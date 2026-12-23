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

import numbers
from collections import abc
from dataclasses import dataclass
from typing import Optional, Sequence

import numpy as np

from .models import BoundaryCondition, canonical_boundary_condition

_SINUSOIDAL_MODES = (BoundaryCondition.PINNED_PINNED, BoundaryCondition.TENSION_CONTROLLED)

# A mode counts as seen by the sensors only if some sensor samples at least this
# fraction of its antinode value (|sin(n pi x / L)| = 1). Below it the reading is
# rounding noise around a node (sin(pi) evaluates to about 1.2e-16), not signal.
_MIN_MODE_VISIBILITY = 1.0e-6

# Highest mode number accepted. The phase n pi x / L is at most n pi = 31416 at
# the cap, so its float64 rounding (about 2 eps |arg| = 1.4e-11) is far below
# the 1e-6 node threshold. Higher modes lose the phase (sin(2**52 pi) does not
# evaluate near 0) and are far beyond what a few strain channels can fit.
MAX_MODE = 10_000


def _layout_rank_tolerance(shapes: np.ndarray, args: np.ndarray) -> float:
    """Singular-value cutoff for the antinode-scaled sensor-to-mode matrix.

    Each entry is ``sin(fl(n pi x / L))``. The argument carries about 2 eps
    relative rounding (pi, n pi, / L, x *), so the sine is off by up to about
    ``2 eps |arg|``; the sine itself and the scaling add a few eps more. A
    per-entry bound of ``4 eps (1 + max|arg|)`` covers both. By Weyl's
    inequality a singular value moves by at most the spectral norm of the
    error, which is at most ``sqrt(M N)`` times the entry bound. A true zero
    singular value can therefore show up as anything below that; NumPy's own
    default (``s_max max(M, N) eps``) ignores the argument size and is kept as
    a floor.
    """
    m, n = shapes.shape
    eps = np.finfo(float).eps
    sine_error = np.sqrt(m * n) * 4.0 * eps * (1.0 + float(np.max(np.abs(args))))
    s_max = float(np.linalg.norm(shapes, 2))
    return max(sine_error, s_max * max(m, n) * eps)


def _check_inspectable(name: str, obj: object) -> None:
    """Refuse masks anywhere in ``obj`` and containers that cannot be walked.

    Booleans (Python ``bool``, ``np.bool_``, Boolean arrays) are refused
    anywhere. Accepted: NumPy arrays (a masked array may not have a masked sample),
    scalars, and any ``collections.abc.Sequence`` (list, tuple, deque,
    UserList, ...), walked item by item so a masked row inside one is found
    before ``np.asarray`` drops its mask. Anything else (sets, iterators,
    generators, other array-likes) is refused: pass a list, tuple or array.
    """
    if obj is np.ma.masked:
        raise ValueError(f"{name} has masked (missing) values")
    # bool and np.bool_ are refused before np.asarray could promote them
    # ([np.bool_(False), 0] becomes integer [0, 0]); also Boolean arrays
    # inside a sequence. Boolean masks are not supported.
    if isinstance(obj, (bool, np.bool_)) or (isinstance(obj, np.ndarray) and obj.dtype.kind == "b"):
        raise ValueError(f"{name} must not hold Boolean values")
    if isinstance(obj, np.ma.MaskedArray):
        if np.ma.getmaskarray(obj).any():
            raise ValueError(f"{name} has masked (missing) values")
        return
    if isinstance(obj, (np.ndarray, np.generic, numbers.Number, str, bytes)):
        return  # str/bytes are leaves; the dtype check refuses them
    if isinstance(obj, abc.Sequence):
        for v in obj:
            _check_inspectable(name, v)
        return
    raise ValueError(f"{name} must be a list, tuple, sequence or NumPy array, got {type(obj).__name__}")


def _real_array(name: str, obj: object, kinds: str = "iuf") -> np.ndarray:
    """``obj`` as an array, refusing anything a conversion would silently lose.

    Checked before conversion: masks anywhere (also inside a sequence of masked
    rows) and containers that cannot be walked. Checked after: the dtype must
    be one of ``kinds``, so complex values (any type, NumPy scalars included)
    and object arrays are refused instead of having an imaginary part or a
    mask dropped.
    """
    _check_inspectable(name, obj)
    arr = np.asarray(np.ma.getdata(obj) if isinstance(obj, np.ma.MaskedArray) else obj)
    if arr.dtype.kind not in kinds:
        what = "complex" if arr.dtype.kind == "c" else f"dtype {arr.dtype}"
        need = "integer" if kinds == "iu" else "real"
        raise ValueError(f"{name} must hold {need} numbers, got {what} values")
    return arr


def _positive_scalar(name: str, value: object) -> float:
    """A real, unmasked, finite, positive scalar; complex is refused before ``float``."""
    arr = _real_array(name, value)
    if arr.ndim != 0:
        raise ValueError(f"{name} must be a single number, got shape {arr.shape}")
    v = float(arr)
    if not np.isfinite(v) or v <= 0.0:
        raise ValueError(f"{name} must be positive and finite, got {v!r}")
    return v


def _as_strain(eps: object, n_sensors: int) -> np.ndarray:
    arr = _real_array("measured_strain", eps).astype(float)
    if arr.ndim not in (1, 2) or arr.shape[0] != n_sensors:
        raise ValueError(
            f"measured_strain must have shape (n_sensors,) or (n_sensors, n_times) with n_sensors={n_sensors}, "
            f"got {arr.shape}"
        )
    if arr.ndim == 2 and arr.shape[1] == 0:
        raise ValueError("measured_strain has an empty time axis")
    if not np.all(np.isfinite(arr)):
        raise ValueError("measured_strain must be finite")
    return arr


def _as_indices(held_out: object, n_sensors: int) -> np.ndarray:
    arr = np.atleast_1d(_real_array("held_out", held_out, kinds="iu"))
    if arr.ndim != 1 or arr.size == 0:
        raise ValueError("held_out must name at least one sensor index")
    # Bounds are checked in the given integer type; only then cast to intp
    # (a 32-bit default int on Windows NumPy 1.x would wrap 2**32 + 1 to 1).
    if arr.min() < 0 or arr.max() >= n_sensors:
        raise ValueError(f"held_out indices must lie in 0..{n_sensors - 1}, got {arr.tolist()}")
    return np.unique(arr.astype(np.intp))


def _as_positions(name: str, x: object, length: float) -> np.ndarray:
    arr = np.atleast_1d(_real_array(name, x)).astype(float)
    if arr.ndim != 1 or arr.size == 0:
        raise ValueError(f"{name} must be a non-empty 1-D sequence of positions [m]")
    if not np.all(np.isfinite(arr)):
        raise ValueError(f"{name} must be finite")
    if np.any(arr < 0.0) or np.any(arr > length):
        raise ValueError(f"{name} must lie within 0 and the length {length} m")
    return arr


def _as_modes(modes: Sequence[int]) -> np.ndarray:
    _check_inspectable("mode numbers", modes)
    # dtype=object keeps each given scalar as it is: no common-dtype promotion
    # (uint64 with int64 would become float64 and round 2**53 + 3 up).
    items = np.atleast_1d(np.asarray(modes, dtype=object))
    if items.ndim != 1 or items.size == 0:
        raise ValueError("modes must be a non-empty sequence of mode numbers")
    ints = []
    for v in items.tolist():
        if isinstance(v, np.generic):
            v = v.item()  # NumPy scalar to exact Python int, float or complex
        whole = isinstance(v, int) and not isinstance(v, bool)
        if isinstance(v, float) and np.isfinite(v) and v.is_integer():
            whole, v = True, int(v)
        if not whole or not 1 <= v <= MAX_MODE:
            raise ValueError(f"mode numbers must be whole numbers from 1 to {MAX_MODE}, got {items.tolist()}")
        ints.append(v)
    if len(set(ints)) != len(ints):
        raise ValueError("mode numbers must not repeat")
    return np.array(ints, dtype=np.int64)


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
        modes: Mode numbers (1 = fundamental), at most ``MAX_MODE`` (10000).
        boundary: ``PINNED_PINNED`` or ``TENSION_CONTROLLED`` (both give
            ``phi_n = sin(n pi x / L)``). Other end conditions raise.

    Returns:
        Array of shape ``(len(x), len(modes))``.
    """
    length = _positive_scalar("length", length)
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
            Independently of this limit, the fit is refused when a mode is not
            seen by any sensor (largest sampled ``|phi_n|`` below 1e-6 of its
            antinode value) or when the sensor-to-mode matrix loses rank:
            either its antinode-scaled singular values fall within the sine
            rounding bound of :func:`_layout_rank_tolerance` (sensors at ``x``
            and ``L - x`` with only odd modes give equal rows), or the
            least-squares solver reports a rank below the number of modes.

    Returns:
        :class:`ModalReconstruction`.
    """
    length = _positive_scalar("length", length)
    r = _positive_scalar("strain_radius", strain_radius)
    xs = _as_positions("sensor_x", sensor_x, length)
    ns = _as_modes(modes)
    eps = _as_strain(measured_strain, xs.size)
    if ns.size > xs.size:
        raise ValueError(f"{ns.size} modes cannot be fitted to {xs.size} sensors; use at most {xs.size} modes")

    a = r * modal_curvature(xs, length, ns, boundary)
    # Mode shapes sampled at the sensors, scaled to 1 at the antinode.
    shapes = a / (-r * (ns * np.pi / length) ** 2)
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
    singular = np.linalg.svd(a, compute_uv=False)
    cond = float(singular[0] / singular[-1]) if singular[-1] > 0.0 else float("inf")
    if not cond <= max_condition:
        raise ValueError(
            f"sensor layout cannot separate modes {ns.tolist()} (condition number {cond:.3g}); "
            "move sensors off mode nodes or fit fewer modes"
        )
    q, _, solver_rank, _ = np.linalg.lstsq(a, eps, rcond=None)
    if solver_rank < ns.size:
        raise ValueError(
            f"sensor layout cannot separate modes {ns.tolist()} (solver rank {solver_rank} < {ns.size}); "
            "move sensors off mode nodes or fit fewer modes"
        )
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
    the held-out positions and compares with what they measured. The complete
    ``measured_strain`` array is checked against ``sensor_x`` (shape, non-empty
    time axis, no masked samples, real and finite values) and ``held_out`` must
    hold integer indices within range, checked before any cast, before the split
    (Boolean elements, also mixed with integers, are refused before promotion).
    Masks are looked for before conversion, also inside any sequence of masked
    rows; other containers (sets, iterators) are refused, as are complex and
    object-dtype inputs (strain, positions, indices, length, radius).

    Returns:
        dict with ``rms_error`` [-], ``rms_measured`` [-] (RMS of the held-out
        measurements) and ``relative_rms_error`` [-] (their ratio).
    """
    length = _positive_scalar("length", length)
    xs = _as_positions("sensor_x", sensor_x, length)
    eps = _as_strain(measured_strain, xs.size)
    idx = _as_indices(held_out, xs.size)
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
