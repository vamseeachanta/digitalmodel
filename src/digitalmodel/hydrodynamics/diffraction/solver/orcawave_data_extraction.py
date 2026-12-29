#!/usr/bin/env python3
"""
OrcaWave Data Extraction Utilities

ABOUTME: Helper functions for extracting diffraction data from OrcaFlex models using OrcFxAPI.

Provides low-level data extraction methods for:
- RAO data (Response Amplitude Operators)
- Added mass matrices
- Damping matrices
- Frequency and heading discretization

Version: 3.0.0 (Phase 3.2)
Status: Data extraction implementation
"""

import math

import numpy as np
from typing import Dict, List, Tuple, Optional

# #5219: routed through the orcaflex_api gate instead of `import OrcFxAPI`, so
# importing this module never loads the binding before
# orcaflex_api.configure() can select the OrcaFlex version.
from digitalmodel.solvers.orcaflex.orcaflex_api import lazy_api as _orcfxapi_lazy_api

# The proxy resolves on first attribute access, so a host without the binding
# imports this module and gets ModuleNotFoundError at the call site instead.

from digitalmodel.common import validate
from digitalmodel.hydrodynamics.diffraction.diffraction_units import complex_phase_degrees

OrcFxAPI = _orcfxapi_lazy_api()

# Largest gap between a requested coordinate and a table coordinate (#9221).
PERIOD_WINDOW_S = 0.001
HEADING_WINDOW_DEG = 0.1


def _nearest(coords, target, window, label):
    """Return the table coordinate closest to ``target``, or None.

    Only finite coordinates within ``window`` (a gap on the window edge
    counts as inside) are candidates, so a requested 0.05 deg heading takes
    the 0.05 deg row and not an earlier 0 deg row. Two distinct
    coordinates equally close to ``target`` are refused as ambiguous.
    """
    gaps = {}
    for c in coords:
        if math.isfinite(c):
            gap = abs(c - target)
            if gap <= window or math.isclose(gap, window, rel_tol=1e-9):
                gaps[c] = gap
    if not gaps:
        return None
    best = min(gaps.values())
    tied = sorted(c for c, g in gaps.items() if math.isclose(g, best, rel_tol=1e-9))
    if len(tied) > 1:
        raise ValueError(
            f"{label} {target!r} is ambiguous: table coordinates {tied} are equally close"
        )
    return tied[0]


class OrcaWaveDataExtractor:
    """Extract diffraction data from OrcaFlex vessel type using OrcFxAPI"""

    def __init__(self, vessel):
        """
        Initialize extractor with vessel object

        Args:
            vessel: OrcFxAPI vessel object whose ``VesselType`` is a vessel
                type object. A vessel type given by name (text) is refused:
                its tables would need Froude scaling to the vessel length
                and exact table coordinates (#9221).
        """
        self.vessel = vessel
        self.vessel_type = vessel.VesselType
        if isinstance(self.vessel_type, str):
            raise ValueError(
                f"Vessel type {self.vessel_type!r} is given by name; named "
                "vessel type extraction is not supported (#9221)")

    def extract_rao_frequencies(self) -> np.ndarray:
        """
        Extract unique RAO frequencies from vessel type

        Returns:
            Array of frequencies in rad/s

        Raises:
            ValueError: If no valid frequencies found
        """
        # Access LoadRAOs data
        load_raos = self.vessel_type.LoadRAOs

        if load_raos.Size == 0:
            raise ValueError("No RAO data found in vessel type")

        # Extract frequency column
        # OrcaFlex stores RAOs in tables with Period/Frequency columns
        frequencies = []

        # Get all unique periods from RAO table
        for i in range(load_raos.Size):
            period = load_raos[i].Period
            if period > 0:  # Valid period
                freq = 2.0 * np.pi / period
                if freq not in frequencies:
                    frequencies.append(freq)

        if not frequencies:
            raise ValueError("No valid frequencies found in RAO data")

        return np.array(sorted(frequencies))

    def extract_rao_headings(self) -> np.ndarray:
        """
        Extract unique RAO heading angles from vessel type

        Returns:
            Array of headings in degrees

        Raises:
            ValueError: If no valid headings found
        """
        load_raos = self.vessel_type.LoadRAOs

        if load_raos.Size == 0:
            raise ValueError("No RAO data found in vessel type")

        headings = []

        # Get all unique directions from RAO table
        for i in range(load_raos.Size):
            direction = load_raos[i].Direction
            if direction not in headings:
                headings.append(direction)

        if not headings:
            raise ValueError("No valid headings found in RAO data")

        return np.array(sorted(headings))

    def extract_rao_for_dof(
        self,
        dof: str,
        frequencies: np.ndarray,
        headings: np.ndarray
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Extract RAO magnitude and phase for specific DOF

        Args:
            dof: DOF name ('Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw')
            frequencies: 1-D finite, positive frequencies (rad/s)
            headings: 1-D finite headings (deg)

        Each cell takes the closest table period within 0.001 s, then the
        closest heading at that period within 0.1 deg; a gap equal to the
        window counts as inside, and an equally close pair is refused.
        Booleans, NaN, None, complex, masked, time and text values are refused.

        Returns:
            (magnitude, phase) arrays of shape (nfreq, nheading)
        """
        frequencies = validate.finite_values("frequencies", frequencies)
        headings = validate.finite_values("headings", headings)
        if frequencies.ndim != 1 or headings.ndim != 1:
            raise ValueError("frequencies and headings must be one-dimensional")
        if (frequencies <= 0).any():
            raise ValueError("frequencies must be positive (rad/s)")
        load_raos = self.vessel_type.LoadRAOs

        nfreq = len(frequencies)
        nhead = len(headings)

        # NaN marks cells with no matching table entry (D2-13).
        magnitude = np.full((nfreq, nhead), np.nan)
        phase = np.full((nfreq, nhead), np.nan)

        # Map to OrcaFlex variable names
        dof_map = {
            'Surge': 'LoadRAOSurge',
            'Sway': 'LoadRAOSway',
            'Heave': 'LoadRAOHeave',
            'Roll': 'LoadRAORoll',
            'Pitch': 'LoadRAOPitch',
            'Yaw': 'LoadRAOYaw'
        }

        if not isinstance(dof, str) or dof not in dof_map:
            raise ValueError(f"Invalid DOF: {dof!r}")

        orcaflex_var = dof_map[dof]

        # Each cell takes the closest unique table period, then the closest
        # unique heading at that period, never the first row in a window (#9221).
        rows = {}
        for k in range(load_raos.Size):
            entry = load_raos[k]
            key = (float(entry.Period), float(entry.Direction))
            rows.setdefault(key, entry)
        periods = {p for p, _ in rows}

        for i, freq in enumerate(frequencies):
            period = _nearest(periods, 2.0 * np.pi / freq, PERIOD_WINDOW_S, "period (s)")
            if period is None:
                continue
            row_headings = [h for p, h in rows if p == period]
            for j, heading in enumerate(headings):
                direction = _nearest(row_headings, heading, HEADING_WINDOW_DEG, "heading (deg)")
                if direction is None:
                    continue
                rao_value = getattr(rows[(period, direction)], orcaflex_var)
                magnitude[i, j] = abs(rao_value)
                phase[i, j] = complex_phase_degrees(rao_value)

        missing = np.argwhere(np.isnan(magnitude))
        if missing.size:
            cells = [
                (round(float(2.0 * np.pi / frequencies[i]), 6), float(headings[j]))
                for i, j in missing[:6]
            ]
            raise ValueError(
                f"{dof} load RAO table has no entry for {len(missing)} of "
                f"{nfreq * nhead} (period s, heading deg) cells, e.g. {cells}; "
                "the grid is incomplete and is not zero-filled"
            )

        return magnitude, phase

    def extract_added_mass_frequencies(self) -> np.ndarray:
        """
        Extract frequencies for added mass/damping data

        Returns:
            Array of frequencies in rad/s

        Raises:
            ValueError: If no valid frequencies found
        """
        # Access added mass and damping data
        am_damp = self.vessel_type.AddedMassAndDamping

        if am_damp.Size == 0:
            raise ValueError("No added mass/damping data found in vessel type")

        frequencies = []

        for i in range(am_damp.Size):
            period = am_damp[i].Period
            if period > 0:
                freq = 2.0 * np.pi / period
                if freq not in frequencies:
                    frequencies.append(freq)

        if not frequencies:
            raise ValueError("No valid frequencies found in added mass/damping data")

        return np.array(sorted(frequencies))

    def _radiation_entry(self, frequency):
        """Return (entry, period) for the closest unique table period (#9221)."""
        frequency = validate.positive("frequency", frequency)
        am_damp = self.vessel_type.AddedMassAndDamping
        period = 2.0 * np.pi / frequency
        entries = [am_damp[i] for i in range(am_damp.Size)]
        match = _nearest(
            [float(e.Period) for e in entries], period, PERIOD_WINDOW_S, "period (s)"
        )
        for entry in entries:
            if match is not None and float(entry.Period) == match:
                return entry, period
        return None, period

    def extract_added_mass_at_frequency(self, frequency: float) -> np.ndarray:
        """
        Extract 6×6 added mass matrix at specific frequency

        Args:
            frequency: Finite, positive frequency in rad/s (bool, NaN, None,
                complex, time and text refused); the closest table period
                within 0.001 s is used

        Returns:
            6×6 added mass matrix
        """
        entry, period = self._radiation_entry(frequency)
        if entry is not None:

                # Extract 6×6 matrix
                # OrcaFlex stores as 21 independent values (symmetric matrix)
                matrix = np.zeros((6, 6))

                # Diagonal terms
                matrix[0, 0] = entry.AddedMassX
                matrix[1, 1] = entry.AddedMassY
                matrix[2, 2] = entry.AddedMassZ
                matrix[3, 3] = entry.AddedMassRx
                matrix[4, 4] = entry.AddedMassRy
                matrix[5, 5] = entry.AddedMassRz

                # Off-diagonal terms (symmetric)
                matrix[0, 1] = matrix[1, 0] = entry.AddedMassXY
                matrix[0, 2] = matrix[2, 0] = entry.AddedMassXZ
                matrix[0, 3] = matrix[3, 0] = entry.AddedMassXRx
                matrix[0, 4] = matrix[4, 0] = entry.AddedMassXRy
                matrix[0, 5] = matrix[5, 0] = entry.AddedMassXRz

                matrix[1, 2] = matrix[2, 1] = entry.AddedMassYZ
                matrix[1, 3] = matrix[3, 1] = entry.AddedMassYRx
                matrix[1, 4] = matrix[4, 1] = entry.AddedMassYRy
                matrix[1, 5] = matrix[5, 1] = entry.AddedMassYRz

                matrix[2, 3] = matrix[3, 2] = entry.AddedMassZRx
                matrix[2, 4] = matrix[4, 2] = entry.AddedMassZRy
                matrix[2, 5] = matrix[5, 2] = entry.AddedMassZRz

                matrix[3, 4] = matrix[4, 3] = entry.AddedMassRxRy
                matrix[3, 5] = matrix[5, 3] = entry.AddedMassRxRz

                matrix[4, 5] = matrix[5, 4] = entry.AddedMassRyRz

                return matrix

        # D2-13: a missing period is not a zero matrix.
        raise ValueError(
            f"No added mass data found for frequency {frequency:.4f} rad/s "
            f"(period {period:.4f} s); a zero matrix is not substituted."
        )

    def extract_damping_at_frequency(self, frequency: float) -> np.ndarray:
        """
        Extract 6×6 damping matrix at specific frequency

        Args:
            frequency: Finite, positive frequency in rad/s (bool, NaN, None,
                complex, time and text refused); the closest table period
                within 0.001 s is used

        Returns:
            6×6 damping matrix
        """
        entry, period = self._radiation_entry(frequency)
        if entry is not None:

                # Extract 6×6 damping matrix (same structure as added mass)
                matrix = np.zeros((6, 6))

                # Diagonal terms
                matrix[0, 0] = entry.DampingX
                matrix[1, 1] = entry.DampingY
                matrix[2, 2] = entry.DampingZ
                matrix[3, 3] = entry.DampingRx
                matrix[4, 4] = entry.DampingRy
                matrix[5, 5] = entry.DampingRz

                # Off-diagonal terms (symmetric)
                matrix[0, 1] = matrix[1, 0] = entry.DampingXY
                matrix[0, 2] = matrix[2, 0] = entry.DampingXZ
                matrix[0, 3] = matrix[3, 0] = entry.DampingXRx
                matrix[0, 4] = matrix[4, 0] = entry.DampingXRy
                matrix[0, 5] = matrix[5, 0] = entry.DampingXRz

                matrix[1, 2] = matrix[2, 1] = entry.DampingYZ
                matrix[1, 3] = matrix[3, 1] = entry.DampingYRx
                matrix[1, 4] = matrix[4, 1] = entry.DampingYRy
                matrix[1, 5] = matrix[5, 1] = entry.DampingYRz

                matrix[2, 3] = matrix[3, 2] = entry.DampingZRx
                matrix[2, 4] = matrix[4, 2] = entry.DampingZRy
                matrix[2, 5] = matrix[5, 2] = entry.DampingZRz

                matrix[3, 4] = matrix[4, 3] = entry.DampingRxRy
                matrix[3, 5] = matrix[5, 3] = entry.DampingRxRz

                matrix[4, 5] = matrix[5, 4] = entry.DampingRyRz

                return matrix

        # D2-13: a missing period is not a zero matrix.
        raise ValueError(
            f"No damping data found for frequency {frequency:.4f} rad/s "
            f"(period {period:.4f} s); a zero matrix is not substituted."
        )

    def validate_data_consistency(self) -> Dict[str, any]:
        """
        Validate consistency of extracted data

        Returns:
            Dictionary with validation results
        """
        results = {
            'has_rao_data': False,
            'has_added_mass': False,
            'has_damping': False,
            'rao_freq_count': 0,
            'rao_heading_count': 0,
            'am_freq_count': 0,
            'issues': []
        }

        try:
            # Check RAO data
            load_raos = self.vessel_type.LoadRAOs
            if load_raos.Size > 0:
                results['has_rao_data'] = True
                results['rao_freq_count'] = len(self.extract_rao_frequencies())
                results['rao_heading_count'] = len(self.extract_rao_headings())

            # Check added mass/damping
            am_damp = self.vessel_type.AddedMassAndDamping
            if am_damp.Size > 0:
                results['has_added_mass'] = True
                results['has_damping'] = True
                results['am_freq_count'] = len(self.extract_added_mass_frequencies())

            # Consistency checks
            if results['rao_freq_count'] != results['am_freq_count']:
                results['issues'].append(
                    f"Frequency mismatch: RAOs={results['rao_freq_count']}, "
                    f"AddedMass={results['am_freq_count']}"
                )

        except Exception as e:
            results['issues'].append(f"Validation error: {str(e)}")

        return results


# Convenience functions

def extract_all_rao_data(vessel) -> Dict:
    """
    Extract complete RAO dataset from vessel

    Args:
        vessel: OrcFxAPI vessel object

    Returns:
        Dictionary with RAO data for all DOFs
    """
    extractor = OrcaWaveDataExtractor(vessel)

    frequencies = extractor.extract_rao_frequencies()
    headings = extractor.extract_rao_headings()

    rao_data = {
        'frequencies': frequencies,
        'headings': headings
    }

    # Extract each DOF
    for dof in ['Surge', 'Sway', 'Heave', 'Roll', 'Pitch', 'Yaw']:
        magnitude, phase = extractor.extract_rao_for_dof(dof, frequencies, headings)
        rao_data[dof.lower()] = {
            'magnitude': magnitude,
            'phase': phase
        }

    return rao_data


def extract_all_added_mass(vessel) -> Dict:
    """
    Extract complete added mass dataset from vessel

    Args:
        vessel: OrcFxAPI vessel object

    Returns:
        Dictionary with added mass matrices
    """
    extractor = OrcaWaveDataExtractor(vessel)

    frequencies = extractor.extract_added_mass_frequencies()

    matrices = []
    for freq in frequencies:
        matrix = extractor.extract_added_mass_at_frequency(freq)
        matrices.append(matrix)

    return {
        'frequencies': frequencies,
        'matrices': matrices
    }


def extract_all_damping(vessel) -> Dict:
    """
    Extract complete damping dataset from vessel

    Args:
        vessel: OrcFxAPI vessel object

    Returns:
        Dictionary with damping matrices
    """
    extractor = OrcaWaveDataExtractor(vessel)

    frequencies = extractor.extract_added_mass_frequencies()  # Same frequencies

    matrices = []
    for freq in frequencies:
        matrix = extractor.extract_damping_at_frequency(freq)
        matrices.append(matrix)

    return {
        'frequencies': frequencies,
        'matrices': matrices
    }
