#!/usr/bin/env python3
"""
ABOUTME: Coefficient interpolation utilities for RAOs and hydrodynamic coefficients
with 2D interpolation across frequency and direction.
"""

import numpy as np
from typing import Dict, List, Tuple, Optional
from scipy.interpolate import interp1d, interp2d, RegularGridInterpolator

from digitalmodel.common.validate import finite, finite_values, non_negative, non_negative_values

from .models import RAOData, MatrixDOF

# One turn can round either side of 360 degrees on a shifted heading grid.
_HEADING_ATOL_DEG = 1e-12

# Relative tolerance for treating a target as on the tabulated grid edge
# (absorbs rounding of grid-edge queries, e.g. 6-decimal atlas points).
_GRID_RTOL = 1e-6

# Amplitudes at or below this fraction of the series' peak amplitude are
# treated as zero response, whose phase is undefined and carries no weight in
# phase interpolation. A numerical tolerance chosen here, not a standard value.
_ZERO_AMPLITUDE_RTOL = 1e-9


class CoefficientsInterpolator:
    """
    Interpolate RAOs and hydrodynamic coefficients

    Provides 1D (frequency) and 2D (frequency × direction) interpolation
    for Response Amplitude Operators and other frequency/direction-dependent
    coefficients.
    """

    def __init__(self):
        """Initialize interpolator"""
        self.rao_data: Optional[RAOData] = None

    @staticmethod
    def _resolve_interp1d_kind(method: str, n_points: int) -> str:
        """Degrade cubic interpolation when the source grid is too sparse."""
        if method not in ['linear', 'cubic']:
            raise ValueError(f"Method '{method}' not supported. Use 'linear' or 'cubic'.")
        if method == 'cubic' and n_points < 4:
            return 'linear'
        return method

    @staticmethod
    def _check_frequency_coverage(
        source_freqs: np.ndarray, target_freqs: np.ndarray
    ) -> None:
        """Refuse target frequencies outside the tabulated range (HY-03).

        Amplitudes and coefficients are not extrapolated: linear or cubic
        extrapolation of an RAO produces negative or inflated amplitudes.
        """
        source = np.asarray(source_freqs, dtype=float)
        target = np.asarray(target_freqs, dtype=float)
        if not np.all(np.isfinite(target)):
            raise ValueError("target frequencies must be finite")
        if target.size == 0:
            return
        f_min, f_max = float(np.min(source)), float(np.max(source))
        tol = _GRID_RTOL * max(abs(f_min), abs(f_max), 1.0)
        outside = target[(target < f_min - tol) | (target > f_max + tol)]
        if outside.size:
            raise ValueError(
                f"target frequencies {outside.tolist()} are outside the tabulated "
                f"range [{f_min}, {f_max}] rad/s; extrapolation is not supported"
            )

    def _same_kind_peak(self, dof: MatrixDOF) -> float:
        """Largest tabulated amplitude of the motions of the same kind as *dof*.

        Translations (surge, sway, heave) and rotations (roll, pitch, yaw)
        carry different units, so each is compared only with its own kind.
        """
        amplitudes = np.abs(np.asarray(self.rao_data.amplitudes, dtype=float))
        if amplitudes.ndim != 3 or amplitudes.shape[-1] < 6:
            return 0.0
        kind = slice(0, 3) if dof.value < 3 else slice(3, 6)
        values = amplitudes[..., kind]
        return float(np.nanmax(values)) if values.size else 0.0

    @staticmethod
    def _wrap_phase_like_source(
        phase_deg: np.ndarray, source_phases: np.ndarray
    ) -> np.ndarray:
        """Re-wrap phases to the source convention: [0, 360) or (-180, 180]."""
        phase = np.asarray(phase_deg, dtype=float)
        if np.nanmin(source_phases) >= 0.0:
            wrapped = np.mod(phase, 360.0)
            # np.mod of a tiny negative value rounds to 360.0
            return np.where(wrapped >= 360.0, 0.0, wrapped)
        return phase

    @staticmethod
    def _phase_weights(
        amplitudes: np.ndarray, reference_peak: float = 0.0
    ) -> np.ndarray:
        """1.0 where a sample carries a phase, 0.0 where its amplitude is zero.

        A zero-amplitude motion (for example sway in head seas) has no defined
        phase, so its tabulated phase, often 0 or 180 deg, must not take part
        in phase interpolation (review finding 4 on PS-18). An amplitude counts
        as zero relative to the larger of this motion's own peak and
        ``reference_peak``, the largest amplitude of motions of the same kind
        (translation or rotation), so numerical noise of 1e-12 on an otherwise
        zero motion is not treated as a response.
        """
        amp = np.abs(np.asarray(amplitudes, dtype=float))
        own_peak = float(np.max(amp)) if amp.size else 0.0
        peak = max(own_peak, float(reference_peak))
        if peak == 0.0:
            return np.zeros_like(amp)
        return (amp > _ZERO_AMPLITUDE_RTOL * peak).astype(float)

    @staticmethod
    def _phase_from_phasor(
        cos_part: np.ndarray,
        sin_part: np.ndarray,
        weight: Optional[np.ndarray] = None,
    ) -> np.ndarray:
        """Phase (deg) of an interpolated unit phasor (PS-18).

        Interpolating the phasor rather than the wrapped angle keeps a
        170 deg / -170 deg pair at 180 deg instead of 0 deg. ``weight`` is the
        interpolated share of phase-carrying (non-zero amplitude) samples;
        zero-amplitude samples enter the phasor as 0. Where no bracketing
        sample carries a phase the response is zero and its phase is reported
        as 0 deg. A phasor that collapses between non-zero samples with
        opposite phases has no defined phase, and the interpolation is refused.
        """
        cos_part = np.asarray(cos_part, dtype=float)
        sin_part = np.asarray(sin_part, dtype=float)
        if weight is None:
            weight = np.ones_like(cos_part)
        weight = np.asarray(weight, dtype=float)
        carries_phase = weight > 1e-9
        magnitude = np.hypot(cos_part, sin_part)
        normalised = np.where(carries_phase, magnitude / np.where(carries_phase, weight, 1.0), 1.0)
        if np.any(carries_phase & (normalised < 1e-6)):
            raise ValueError(
                "RAO phase is undefined between samples with opposite phases; "
                "the phase grid is too coarse for interpolation"
            )
        phase = np.rad2deg(np.arctan2(sin_part, cos_part))
        return np.where(carries_phase, phase, 0.0)

    @classmethod
    def _interpolate_phase_values(
        cls,
        source_freqs: np.ndarray,
        source_phases_deg: np.ndarray,
        target_freqs: np.ndarray,
        method: str,
        source_amplitudes: Optional[np.ndarray] = None,
        reference_peak: float = 0.0,
    ) -> np.ndarray:
        """Interpolate a phase series (deg) across frequency via its phasor.

        With ``source_amplitudes`` given, zero-amplitude samples carry no
        phase (see ``_phase_weights``).
        """
        radians = np.deg2rad(np.asarray(source_phases_deg, dtype=float))
        if source_amplitudes is None:
            weights = np.ones_like(radians)
        else:
            weights = cls._phase_weights(source_amplitudes, reference_peak)
        cos_part = cls._interpolate_values(
            source_freqs, weights * np.cos(radians), target_freqs, method
        )
        sin_part = cls._interpolate_values(
            source_freqs, weights * np.sin(radians), target_freqs, method
        )
        weight = cls._interpolate_values(source_freqs, weights, target_freqs, method)
        phase = cls._phase_from_phasor(cos_part, sin_part, weight)
        return cls._wrap_phase_like_source(phase, source_phases_deg)

    @classmethod
    def _interpolate_values(
        cls,
        source_freqs: np.ndarray,
        source_values: np.ndarray,
        target_freqs: np.ndarray,
        method: str
    ) -> np.ndarray:
        """Interpolate a 1D value series across frequency (no extrapolation)."""
        if len(source_freqs) == 0:
            raise ValueError("At least one source frequency is required for interpolation.")
        cls._check_frequency_coverage(source_freqs, target_freqs)
        if len(source_freqs) == 1:
            return np.full(np.shape(target_freqs), source_values[0], dtype=float)

        # Targets within the grid-edge tolerance are evaluated at the edge.
        target_freqs = np.clip(
            np.asarray(target_freqs, dtype=float),
            np.min(source_freqs),
            np.max(source_freqs),
        )
        interp_kind = cls._resolve_interp1d_kind(method, len(source_freqs))
        interpolator = interp1d(
            source_freqs,
            source_values,
            kind=interp_kind,
            bounds_error=False,
            fill_value='extrapolate'
        )
        return interpolator(target_freqs)

    def load_raos(self, rao_data: RAOData) -> None:
        """Load a finite six-motion table with nonempty, one-dimensional axes.

        Frequencies (rad/s) and amplitudes are nonnegative. Headings and
        phases are in degrees. Headings span at most one turn, and the two
        ends of a closed grid must describe the same response.
        """
        frequencies = non_negative_values("RAO frequencies", rao_data.frequencies)
        headings = finite_values("RAO directions", rao_data.directions)
        amp = non_negative_values("RAO amplitudes", rao_data.amplitudes)
        phases = finite_values("RAO phases", rao_data.phases)
        if frequencies.ndim != 1 or not frequencies.size:
            raise ValueError("RAO frequencies must be a nonempty vector")
        if headings.ndim != 1 or not headings.size:
            raise ValueError("RAO directions must be a nonempty vector")
        if headings.size > 1:
            first, last = headings.argmin(), headings.argmax()
            span = headings[last] - headings[first]
            if np.isclose(span, 360.0, rtol=0, atol=_HEADING_ATOL_DEG):
                delta = (phases[:, last] - phases[:, first] + 180.0) % 360.0 - 180.0
                if not np.allclose(amp[:, first], amp[:, last], rtol=1e-12, atol=0) or np.any(
                    (amp[:, first] != 0) & (np.abs(delta) > 1e-10)
                ):
                    raise ValueError("conflicting RAOs at equivalent headings")
            elif span > 360.0:
                raise ValueError("RAO headings must span at most one revolution")
        self.rao_data = rao_data

    def interpolate_rao_1d(
        self,
        target_frequencies: np.ndarray,
        direction: float,
        dof: MatrixDOF,
        method: str = 'cubic'
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Interpolate RAO at fixed direction across frequencies

        Args:
            target_frequencies: Target frequencies (rad/s)
            direction: Fixed direction (degrees)
            dof: Degree of freedom
            method: 'linear', 'cubic', or 'spline'

        Returns:
            (amplitudes, phases) at target frequencies
        """
        if self.rao_data is None:
            raise ValueError("No RAO data loaded. Call load_raos() first.")

        # Find nearest direction
        dir_idx = np.argmin(self.rao_data.direction_distances(direction))

        # Extract RAO at this direction
        rao_amp = self.rao_data.amplitudes[:, dir_idx, dof.value]
        rao_phase = self.rao_data.phases[:, dir_idx, dof.value]

        amp_interp = self._interpolate_values(
            self.rao_data.frequencies,
            rao_amp,
            target_frequencies,
            method
        )
        phase_interp = self._interpolate_phase_values(
            self.rao_data.frequencies,
            rao_phase,
            target_frequencies,
            method,
            source_amplitudes=rao_amp,
            reference_peak=self._same_kind_peak(dof),
        )

        return amp_interp, phase_interp

    def interpolate_rao_2d(
        self,
        target_frequencies: np.ndarray,
        target_directions: np.ndarray,
        dof: MatrixDOF,
        method: str = 'linear'
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Interpolate RAO across frequencies and directions

        Args:
            target_frequencies: Target frequencies (rad/s)
            target_directions: Target directions (degrees)
            dof: Degree of freedom
            method: 'linear' or 'nearest'

        Returns:
            (amplitudes, phases) on grid [n_freq × n_dir]
        """
        if self.rao_data is None:
            raise ValueError("No RAO data loaded. Call load_raos() first.")

        # Extract RAO data for this DOF
        rao_amp = self.rao_data.amplitudes[:, :, dof.value]
        rao_phase = self.rao_data.phases[:, :, dof.value]

        target_frequencies = np.asarray(target_frequencies, dtype=float)
        self._check_frequency_coverage(self.rao_data.frequencies, target_frequencies)
        directions, column_index, wrapped_dirs = self._heading_grid(target_directions)
        # Review finding 1: the tabulated frequencies may be in any order;
        # sort them so the grid edges are the true minimum and maximum.
        source_freqs = np.asarray(self.rao_data.frequencies, dtype=float)
        freq_order = np.argsort(source_freqs, kind="stable")
        rao_amp = rao_amp[freq_order][:, column_index]
        rao_phase = rao_phase[freq_order][:, column_index]
        rao_phase_rad = np.deg2rad(rao_phase)
        phase_weights = self._phase_weights(rao_amp, self._same_kind_peak(dof))
        grid = (source_freqs[freq_order], directions)

        def _grid_interpolator(values: np.ndarray) -> RegularGridInterpolator:
            # Coverage is checked above, so out-of-grid points raise.
            return RegularGridInterpolator(grid, values, method=method, bounds_error=True)

        # Create target grid
        freq_grid, dir_grid = np.meshgrid(target_frequencies, wrapped_dirs, indexing='ij')
        f_min, f_max = grid[0][0], grid[0][-1]  # sorted above
        points = np.column_stack([
            np.clip(freq_grid.ravel(), f_min, f_max),
            np.clip(dir_grid.ravel(), directions[0], directions[-1]),
        ])

        # Interpolate amplitude directly; phase through its unit phasor (PS-18)
        amp_interp = _grid_interpolator(rao_amp)(points).reshape(freq_grid.shape)
        cos_part = _grid_interpolator(phase_weights * np.cos(rao_phase_rad))(points)
        sin_part = _grid_interpolator(phase_weights * np.sin(rao_phase_rad))(points)
        weight = _grid_interpolator(phase_weights)(points)
        phase_interp = self._wrap_phase_like_source(
            self._phase_from_phasor(cos_part, sin_part, weight), rao_phase
        ).reshape(freq_grid.shape)

        return amp_interp, phase_interp

    def _heading_grid(
        self, target_directions: np.ndarray
    ) -> Tuple[np.ndarray, np.ndarray, np.ndarray]:
        """Wrap a vector of finite target headings in degrees onto the grid (HY-03).

        The first tabulated heading is repeated at +360 deg when the remaining
        gap is no wider than the largest tabulated heading spacing, so headings
        are periodic. Headings that fall in a wider untabulated sector are
        refused; symmetry is not assumed.

        Returns (grid headings, source column index per grid heading,
        wrapped target headings).
        """
        source = np.asarray(self.rao_data.directions, dtype=float)
        targets = finite_values("target directions", target_directions)
        if targets.ndim != 1:
            raise ValueError("target directions must be a vector")
        order = np.argsort(source)
        directions = source[order]
        column_index = order
        d0 = directions[0]
        if directions.size > 1:
            gap = 360.0 - (directions[-1] - d0)
            if _HEADING_ATOL_DEG < gap <= np.max(np.diff(directions)) + 1e-9:
                directions = np.append(directions, d0 + 360.0)
                column_index = np.append(column_index, order[0])
        # Compare offsets before adding the grid origin, just as in load_raos.
        offset = np.mod(targets - d0, 360.0)
        at_end = np.isclose(offset, 360.0, rtol=0, atol=_HEADING_ATOL_DEG)
        wrapped = d0 + np.where(at_end, 0.0, offset)
        tol = _GRID_RTOL * max(abs(directions[-1]), 1.0)
        outside = targets[wrapped > directions[-1] + tol]
        if outside.size:
            raise ValueError(
                f"target directions {outside.tolist()} deg are outside the tabulated "
                f"heading coverage [{directions[0]}, {directions[-1]}] deg; "
                "extrapolation is not supported"
            )
        return directions, column_index, wrapped

    def interpolate_all_dofs(
        self,
        target_frequencies: np.ndarray,
        target_directions: np.ndarray,
        method: str = 'linear'
    ) -> RAOData:
        """
        Interpolate RAOs for all 6 DOFs

        Args:
            target_frequencies: Target frequencies (rad/s)
            target_directions: Target directions (degrees)
            method: 'linear' or 'nearest'

        Returns:
            New RAOData with interpolated values
        """
        if self.rao_data is None:
            raise ValueError("No RAO data loaded. Call load_raos() first.")

        n_freq = len(target_frequencies)
        n_dir = len(target_directions)

        amplitudes_interp = np.zeros((n_freq, n_dir, 6))
        phases_interp = np.zeros((n_freq, n_dir, 6))

        for dof in MatrixDOF:
            amp, phase = self.interpolate_rao_2d(
                target_frequencies,
                target_directions,
                dof,
                method=method
            )
            amplitudes_interp[:, :, dof.value] = amp
            phases_interp[:, :, dof.value] = phase

        result = RAOData(
            frequencies=target_frequencies,
            directions=target_directions,
            amplitudes=amplitudes_interp,
            phases=phases_interp,
            vessel_name=self.rao_data.vessel_name
        )
        result.rotation_unit = self.rao_data.rotation_unit
        return result

    def frequency_interpolation(
        self,
        source_freqs: np.ndarray,
        source_values: np.ndarray,
        target_freqs: np.ndarray,
        method: str = 'cubic'
    ) -> np.ndarray:
        """
        Generic 1D frequency interpolation

        Args:
            source_freqs: Source frequencies (rad/s)
            source_values: Values at source frequencies
            target_freqs: Target frequencies (rad/s)
            method: 'linear', 'cubic', or 'spline'

        Returns:
            Interpolated values at target frequencies
        """
        return self._interpolate_values(source_freqs, source_values, target_freqs, method)

    def extract_rao_at_frequency(
        self,
        frequency: float,
        tolerance: float = 0.01
    ) -> Dict[str, np.ndarray]:
        """
        Extract RAO data at a specific frequency

        Args:
            frequency: Target frequency (rad/s)
            tolerance: Frequency matching tolerance (rad/s)

        Returns:
            Dictionary with RAO amplitudes and phases vs direction for all DOFs
        """
        if self.rao_data is None:
            raise ValueError("No RAO data loaded")

        frequency = finite("frequency", frequency)
        tolerance = non_negative("tolerance", tolerance)
        # Find closest frequency
        freq_idx = np.argmin(np.abs(self.rao_data.frequencies - frequency))
        actual_freq = self.rao_data.frequencies[freq_idx]

        if abs(actual_freq - frequency) > tolerance:
            raise ValueError(
                f"No frequency within tolerance {tolerance} rad/s. "
                f"Closest is {actual_freq:.4f} rad/s"
            )

        # Extract RAO at this frequency
        amplitudes = self.rao_data.amplitudes[freq_idx, :, :]  # [n_dir × 6]
        phases = self.rao_data.phases[freq_idx, :, :]  # [n_dir × 6]

        return {
            'frequency_rad_s': actual_freq,
            'directions_deg': self.rao_data.directions,
            'amplitudes': amplitudes,
            'phases': phases,
        }

    def extract_rao_at_direction(
        self,
        direction: float,
        tolerance: float = 1.0
    ) -> Dict[str, np.ndarray]:
        """
        Extract RAO data at a specific direction

        Args:
            direction: Target direction (degrees)
            tolerance: Direction matching tolerance (degrees)

        Returns:
            Dictionary with RAO amplitudes and phases vs frequency for all DOFs
        """
        if self.rao_data is None:
            raise ValueError("No RAO data loaded")

        tolerance = non_negative("tolerance", tolerance)
        # Find closest direction
        distances = self.rao_data.direction_distances(direction)
        dir_idx = np.argmin(distances)
        actual_dir = self.rao_data.directions[dir_idx]

        if distances[dir_idx] > tolerance:
            raise ValueError(
                f"No direction within tolerance {tolerance}°. "
                f"Closest is {actual_dir:.1f}°"
            )

        # Extract RAO at this direction
        amplitudes = self.rao_data.amplitudes[:, dir_idx, :]  # [n_freq × 6]
        phases = self.rao_data.phases[:, dir_idx, :]  # [n_freq × 6]

        return {
            'direction_deg': actual_dir,
            'frequencies_rad_s': self.rao_data.frequencies,
            'amplitudes': amplitudes,
            'phases': phases,
        }
