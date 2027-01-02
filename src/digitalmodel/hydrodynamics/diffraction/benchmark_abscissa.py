"""Fail-closed abscissa alignment for diffraction benchmarks."""

from dataclasses import dataclass
from numbers import Integral, Real

import numpy as np
from numpy.typing import ArrayLike, NDArray

from digitalmodel.common import validate


DAMPING_RATIO = 0.10
"""Lowest damping ratio the sampling bound must remain valid for.

Representative of vessel heave/pitch with viscous and radiation damping. Roll
can be lighter (0.03-0.05); a comparison targeting roll should pass a stricter
config rather than relax this default.
"""

INTERVALS_ACROSS_HALF_POWER_BAND = 2
"""Minimum sample intervals required across a resonance's half-power band."""

PEAK_SAMPLE_COUNT = 1
"""One sample is required at the resolved response peak."""

SAMPLES_PER_RESONANCE_FLANK = INTERVALS_ACROSS_HALF_POWER_BAND
"""Samples retained on each side of a resolved response peak."""

MIN_SAMPLES = PEAK_SAMPLE_COUNT + 2 * SAMPLES_PER_RESONANCE_FLANK

MAX_RELATIVE_GAP = (
    2.0 * DAMPING_RATIO / INTERVALS_ACROSS_HALF_POWER_BAND
)  # 0.10, dimensionless

DEFAULT_JUSTIFICATION = (
    "Derived from resonance resolution, with no input from any benchmark "
    "dataset. A resonance at omega_n with damping ratio zeta has a half-power "
    "bandwidth of about 2*zeta*omega_n. Resolving it needs at least N sample "
    "intervals across that band, i.e. d(omega) <= 2*zeta*omega_n/N. Near "
    "resonance omega ~ omega_n, so the bound is SCALE-FREE when expressed "
    "relatively: d(omega)/omega <= 2*zeta/N. For zeta=0.10 and N=2 that gives "
    "MAX_RELATIVE_GAP=0.10. Stating it relatively is what makes one threshold "
    "valid across the whole frequency range: an absolute rad/s bound is either "
    "too loose near the low-frequency resonances that matter for vessel "
    "motions, or needlessly strict in the high-frequency tail. "
    "MIN_SAMPLES is computed as one peak sample plus N samples on each flank. "
    "The default overlap rule requires one complete source domain; it uses no "
    "fractional coverage threshold."
)


class AbscissaOrderError(ValueError):
    """Raised when comparison input is not strictly increasing."""


class AbscissaOverlapError(ValueError):
    """Raised when source abscissae do not have adequate interval coverage."""


class AbscissaGapError(ValueError):
    """Raised when a source cannot resolve the shared interval."""


@dataclass(frozen=True)
class AbscissaConfig:
    """Physics-based thresholds for an abscissa comparison.

    ``min_samples`` must be an integer, excluding booleans, of at least two:
    abscissa validation requires two points to define an interval.
    ``min_coverage`` must be None or a finite real in (0, 1]: shared-interval
    coverage is a positive ratio bounded by the smaller source span.
    ``max_relative_gap`` must be a finite, strictly positive real: it bounds
    d(omega)/omega, and a non-finite threshold disables the gap comparison.
    All numeric fields exclude booleans: truth values do not specify a count
    or threshold, even though Python treats bool as a subclass of int.
    See Python 3 Library Reference, Built-in Types, Boolean Type:
    https://docs.python.org/3/library/stdtypes.html#boolean-type-bool
    """

    min_samples: int = MIN_SAMPLES
    min_coverage: float | None = None
    max_relative_gap: float = MAX_RELATIVE_GAP
    justification: str = DEFAULT_JUSTIFICATION

    def __post_init__(self) -> None:
        if (
            isinstance(self.min_samples, bool)
            or not isinstance(self.min_samples, Integral)
            or self.min_samples < 2
        ):
            raise ValueError("min_samples must be an integer of at least 2, not a boolean")
        if self.min_coverage is not None and (
            isinstance(self.min_coverage, bool)
            or not isinstance(self.min_coverage, Real)
            or not 0.0 < self.min_coverage <= 1.0
        ):
            raise ValueError("min_coverage must be None or a finite real in (0, 1]")
        if (
            isinstance(self.max_relative_gap, bool)
            or not isinstance(self.max_relative_gap, Real)
            or not 0.0 < self.max_relative_gap < np.inf
        ):
            raise ValueError("max_relative_gap must be a finite, strictly positive real")
        custom_threshold = (
            self.min_samples != MIN_SAMPLES
            or self.min_coverage is not None
            or self.max_relative_gap != MAX_RELATIVE_GAP
        )
        if custom_threshold and self.justification == DEFAULT_JUSTIFICATION:
            raise ValueError("custom thresholds require custom justification")


@dataclass(frozen=True)
class OrderedSolverData:
    """Frequency-indexed solver values normalized at ingestion."""

    frequencies: NDArray[np.float64]
    raos: NDArray[np.generic]


@dataclass(frozen=True)
class ComplexResponse:
    """Magnitude and phase derived from a complex transfer function."""

    magnitude: NDArray[np.float64]
    phase_degrees: NDArray[np.float64]


@dataclass(frozen=True)
class AlignedResponses:
    """Two responses evaluated on the declared comparison grid."""

    frequencies: NDArray[np.float64]
    first: ComplexResponse
    second: ComplexResponse


@dataclass(frozen=True)
class InsufficientSampling:
    """A comparison refusal with no fabricated correlation."""

    sample_count: int
    correlation: None = None


AlignmentResult = AlignedResponses | InsufficientSampling


def numeric_samples(values: ArrayLike) -> NDArray[np.float64]:
    """Refuse masked, boolean, time, text and complex samples before coercion.

    The check is ``validate.real_values``; NaN is kept for the callers' own
    finiteness rules. A refusal is an ``AbscissaOrderError`` (a ValueError).
    """
    try:
        return validate.real_values("samples", values)
    except ValueError as exc:
        raise AbscissaOrderError(str(exc)) from exc


def _response_samples(magnitude, phase_degrees, count):
    mag = numeric_samples(magnitude)
    phase = numeric_samples(phase_degrees)
    if not mag.ndim or not mag.size or mag.shape != phase.shape or mag.shape[0] != count:
        raise AbscissaOrderError("magnitude and phase must share the frequency leading dimension")
    if not np.isfinite(mag).all() or not np.isfinite(phase).all() or np.any(mag < 0):
        raise AbscissaOrderError("Expected finite phase and finite nonnegative magnitude")
    return mag, phase


def order_solver_data(frequencies: ArrayLike, raos: ArrayLike) -> OrderedSolverData:
    """Sort frequencies and their RAO rows together at ingestion."""
    frequency_array = numeric_samples(frequencies)
    rao_array = np.asarray(raos)
    if frequency_array.ndim != 1:
        raise ValueError("frequencies must be one-dimensional")
    if rao_array.ndim == 0 or rao_array.shape[0] != frequency_array.size:
        raise ValueError("RAO leading dimension must match frequencies")

    sort_index = np.argsort(frequency_array)
    return OrderedSolverData(
        frequencies=frequency_array[sort_index],
        raos=rao_array[sort_index, ...],
    )


def build_evaluation_grid(
    first: ArrayLike,
    second: ArrayLike,
    config: AbscissaConfig | None = None,
) -> NDArray[np.float64]:
    """Return the coarser source grid inside the adequate shared interval."""
    active_config = config or AbscissaConfig()
    first_array = _validated_abscissa(first, "first")
    second_array = _validated_abscissa(second, "second")
    lower = max(first_array[0], second_array[0])
    upper = min(first_array[-1], second_array[-1])
    if upper <= lower:
        raise AbscissaOverlapError("abscissae are disjoint")

    smaller_span = min(np.ptp(first_array), np.ptp(second_array))
    coverage = (upper - lower) / smaller_span
    if active_config.min_coverage is None:
        first_contains_second = (
            first_array[0] <= second_array[0]
            and first_array[-1] >= second_array[-1]
        )
        second_contains_first = (
            second_array[0] <= first_array[0]
            and second_array[-1] >= first_array[-1]
        )
        if not (first_contains_second or second_contains_first):
            raise AbscissaOverlapError(
                "shared interval must contain one complete source domain"
            )
    elif coverage < active_config.min_coverage:
        raise AbscissaOverlapError(
            f"shared-interval coverage {coverage:.6f} is below minimum "
            f"{active_config.min_coverage:.6f}"
        )

    _check_source_gap(first_array, lower, upper, "first", active_config.max_relative_gap)
    _check_source_gap(second_array, lower, upper, "second", active_config.max_relative_gap)
    first_grid = first_array[(first_array >= lower) & (first_array <= upper)]
    second_grid = second_array[(second_array >= lower) & (second_array <= upper)]
    return (
        first_grid.copy() if first_grid.size <= second_grid.size else second_grid.copy()
    )


def interpolate_complex_response(
    frequencies: ArrayLike,
    magnitude: ArrayLike,
    phase_degrees: ArrayLike,
    evaluation_grid: ArrayLike,
) -> ComplexResponse:
    """Interpolate real and imaginary transfer-function components."""
    source = _validated_abscissa(frequencies, "source")
    target = numeric_samples(evaluation_grid)
    magnitude_array, phase_array = _response_samples(magnitude, phase_degrees, source.size)
    if target.ndim != 1 or np.any(target < source[0]) or np.any(target > source[-1]):
        raise ValueError("evaluation grid must remain inside the source abscissa")

    transfer = magnitude_array * np.exp(1j * np.deg2rad(phase_array))
    trailing_shape = transfer.shape[1:]
    flattened = transfer.reshape(source.size, -1)
    interpolated = np.empty((target.size, flattened.shape[1]), dtype=complex)
    for column in range(flattened.shape[1]):
        real = np.interp(target, source, flattened[:, column].real)
        imaginary = np.interp(target, source, flattened[:, column].imag)
        interpolated[:, column] = real + 1j * imaginary
    reshaped = interpolated.reshape((target.size, *trailing_shape))
    return ComplexResponse(np.abs(reshaped), np.rad2deg(np.angle(reshaped)))


def assess_sampling(
    first: ArrayLike,
    second: ArrayLike,
    config: AbscissaConfig | None = None,
) -> InsufficientSampling | None:
    """Refuse correlation when either compared array has too few samples."""
    active_config = config or AbscissaConfig()
    first_array = np.asarray(first)
    second_array = np.asarray(second)
    first_count = first_array.shape[0] if first_array.ndim else 0
    second_count = second_array.shape[0] if second_array.ndim else 0
    sample_count = min(first_count, second_count)
    if sample_count < active_config.min_samples:
        return InsufficientSampling(sample_count=sample_count, correlation=None)
    return None


def align_responses(
    first_frequencies: ArrayLike,
    first_magnitude: ArrayLike,
    first_phase_degrees: ArrayLike,
    second_frequencies: ArrayLike,
    second_magnitude: ArrayLike,
    second_phase_degrees: ArrayLike,
    config: AbscissaConfig | None = None,
) -> AlignmentResult:
    """Align two responses, refusing before and after grid construction.

    Sampling adequacy is checked BEFORE the grid is built as well as after.
    Ordering matters: the evaluation grid can never be longer than the shorter
    source, so a source that is already too short cannot yield an adequate
    comparison no matter how the grid is derived. Checking count first also
    produces the more actionable refusal -- "3 samples, need 5" tells the run
    owner what to change, whereas the gap error that a sparse 3-point array
    would otherwise trigger first sends them to inspect spacing instead.
    """
    active_config = config or AbscissaConfig()
    first_abscissa = _validated_abscissa(first_frequencies, "first")
    second_abscissa = _validated_abscissa(second_frequencies, "second")
    source_sampling = assess_sampling(
        first_abscissa, second_abscissa, active_config
    )
    if source_sampling is not None:
        return source_sampling
    grid = build_evaluation_grid(first_abscissa, second_abscissa, active_config)
    first_response = _response_on_grid(
        first_abscissa, first_magnitude, first_phase_degrees, grid
    )
    second_response = _response_on_grid(
        second_abscissa, second_magnitude, second_phase_degrees, grid
    )
    sampling = assess_sampling(
        first_response.magnitude, second_response.magnitude, active_config
    )
    if sampling is not None:
        return sampling
    return AlignedResponses(grid, first_response, second_response)


def _response_on_grid(
    frequencies: NDArray[np.float64],
    magnitude: ArrayLike,
    phase_degrees: ArrayLike,
    grid: NDArray[np.float64],
) -> ComplexResponse:
    if not np.array_equal(frequencies, grid):
        return interpolate_complex_response(frequencies, magnitude, phase_degrees, grid)

    magnitude_array, phase_array = _response_samples(magnitude, phase_degrees, grid.size)
    return ComplexResponse(magnitude_array.copy(), phase_array.copy())


def _validated_abscissa(values: ArrayLike, label: str) -> NDArray[np.float64]:
    array = numeric_samples(values)
    if array.ndim != 1 or array.size < 2 or not np.all(np.isfinite(array)):
        raise AbscissaOrderError(f"{label} abscissa must be strictly increasing")
    if np.any(np.diff(array) <= 0.0):
        raise AbscissaOrderError(f"{label} abscissa must be strictly increasing")
    if array[0] <= 0.0:
        # A relative gap is d(omega)/omega, undefined at omega = 0. Zero or
        # negative frequency is also meaningless for a diffraction sweep, so
        # reject it here rather than let it become a divide-by-zero later.
        raise AbscissaOrderError(f"{label} abscissa must be strictly positive")
    return array


def _check_source_gap(
    frequencies: NDArray[np.float64],
    lower: float,
    upper: float,
    label: str,
    maximum: float,
) -> None:
    """Reject a source whose sampling cannot resolve a resonance.

    The bound is RELATIVE -- ``d(omega)/omega`` -- because the resolution
    requirement scales with frequency (see ``DEFAULT_JUSTIFICATION``). An
    absolute rad/s bound cannot serve both ends of a diffraction sweep: it is
    either too loose at the low-frequency resonances that dominate vessel
    motions, or needlessly strict in the high-frequency tail.

    The offending interval is named in the message, because "which band is
    undersampled" is the actionable part for whoever set up the run.
    """
    starts = frequencies[:-1]
    relative_gaps = np.diff(frequencies) / starts
    intersects_shared = (starts < upper) & (frequencies[1:] > lower)
    if not np.any(intersects_shared):
        return

    candidates = np.flatnonzero(intersects_shared)
    worst = candidates[int(np.argmax(relative_gaps[candidates]))]
    largest = float(relative_gaps[worst])
    if largest > maximum:
        raise AbscissaGapError(
            f"{label} source relative gap {largest:.6f} over "
            f"[{starts[worst]:.6f}, {frequencies[worst + 1]:.6f}] rad/s "
            f"exceeds maximum {maximum:.6f}"
        )
