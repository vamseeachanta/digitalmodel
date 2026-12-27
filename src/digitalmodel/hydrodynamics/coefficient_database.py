#!/usr/bin/env python3
"""
ABOUTME: Hydrodynamic coefficient database for storing and retrieving frequency-dependent
6×6 added mass and damping matrices from diffraction analysis.
"""

import numpy as np
import json
from pathlib import Path
from tempfile import NamedTemporaryFile

from digitalmodel.common.validate import finite_values
from typing import Dict, List, Tuple, Optional
from .models import HydrodynamicMatrix


class CoefficientDatabase:
    """
    Storage and retrieval system for frequency-dependent hydrodynamic coefficients

    Manages 6×6 added mass and damping matrices from diffraction analysis
    (AQWA, WAMIT, OrcaWave, etc.) with JSON serialization.

    Reference: DNV-RP-H103 Modelling and Analysis of Marine Operations
    """

    def __init__(self):
        """Initialize empty coefficient database"""
        self.data: Dict[str, Dict[str, any]] = {}

    def store_matrix(
        self,
        vessel_name: str,
        frequency: float,
        matrix: np.ndarray,
        matrix_type: str
    ) -> None:
        """
        Store hydrodynamic coefficient matrix

        Args:
            vessel_name: Vessel identifier
            frequency: Frequency in rad/s
            matrix: 6×6 coefficient matrix
            matrix_type: "added_mass" or "damping"

        Raises:
            ValueError: If matrix dimensions incorrect or type invalid
        """
        if matrix_type not in ['added_mass', 'damping']:
            raise ValueError(
                f"matrix_type must be 'added_mass' or 'damping', got '{matrix_type}'"
            )

        # Create HydrodynamicMatrix for validation
        hydro_matrix = HydrodynamicMatrix(
            frequency=frequency,
            matrix=matrix,
            matrix_type=matrix_type
        )

        # Initialize vessel if not exists
        if vessel_name not in self.data:
            self.data[vessel_name] = {
                'added_mass': {},
                'damping': {},
                'frequencies': []
            }

        # Store matrix
        freq_key = f"{frequency:.6f}"
        self.data[vessel_name][matrix_type][freq_key] = matrix.tolist()

        # Update frequency list
        if frequency not in self.data[vessel_name]['frequencies']:
            self.data[vessel_name]['frequencies'].append(frequency)
            self.data[vessel_name]['frequencies'].sort()

    def store(
        self,
        vessel_name: str,
        frequency: float,
        added_mass: Optional[np.ndarray] = None,
        damping: Optional[np.ndarray] = None
    ) -> None:
        """
        Store both added mass and damping at a frequency

        Args:
            vessel_name: Vessel identifier
            frequency: Frequency in rad/s
            added_mass: 6×6 added mass matrix (optional)
            damping: 6×6 damping matrix (optional)
        """
        if added_mass is not None:
            self.store_matrix(vessel_name, frequency, added_mass, 'added_mass')

        if damping is not None:
            self.store_matrix(vessel_name, frequency, damping, 'damping')

    def get_matrix(
        self,
        vessel_name: str,
        frequency: float,
        matrix_type: str,
        interpolate: bool = True
    ) -> np.ndarray:
        """
        Retrieve hydrodynamic coefficient matrix

        Args:
            vessel_name: Vessel identifier
            frequency: Frequency in rad/s
            matrix_type: "added_mass" or "damping"
            interpolate: If True, interpolate between frequencies

        Returns:
            6×6 coefficient matrix

        Raises:
            KeyError: If vessel not in database
            ValueError: If no data for interpolation, or the frequency is
                negative, not finite or outside the stored range (HY-15)
        """
        if vessel_name not in self.data:
            raise KeyError(f"Vessel '{vessel_name}' not in database")

        vessel_data = self.data[vessel_name]
        available_freqs = self._matrix_frequencies(vessel_name, matrix_type)

        if not available_freqs:
            raise ValueError(f"No frequency data for vessel '{vessel_name}'")

        if not np.isfinite(frequency) or frequency < 0:
            raise ValueError(f"frequency must be finite and not negative, got {frequency}")

        # Exact match
        freq_key = f"{frequency:.6f}"
        if freq_key in vessel_data[matrix_type]:
            return np.array(vessel_data[matrix_type][freq_key])

        if not interpolate:
            raise ValueError(f"No exact match for frequency {frequency} rad/s")

        # Interpolate
        return self._interpolate_matrix(
            vessel_name, frequency, matrix_type, available_freqs
        )

    def _matrix_frequencies(self, vessel_name: str, matrix_type: str) -> List[float]:
        data = self.data[vessel_name]
        return sorted(f for f in data['frequencies'] if f"{f:.6f}" in data[matrix_type])

    def _interpolate_matrix(
        self,
        vessel_name: str,
        frequency: float,
        matrix_type: str,
        available_freqs: List[float]
    ) -> np.ndarray:
        """
        Interpolate matrix at target frequency

        Uses linear interpolation between nearest frequencies.

        Args:
            vessel_name: Vessel identifier
            frequency: Target frequency (rad/s)
            matrix_type: "added_mass" or "damping"
            available_freqs: Available frequencies

        Returns:
            Interpolated 6×6 matrix
        """
        vessel_data = self.data[vessel_name]

        # Find bounding frequencies
        available_freqs = np.array(available_freqs)

        if not available_freqs[0] <= frequency <= available_freqs[-1]:
            # The edge matrix would be read as a stored coefficient (HY-15)
            raise ValueError(
                f"frequency {frequency} rad/s is outside the stored range "
                f"{available_freqs[0]} to {available_freqs[-1]} rad/s for '{vessel_name}'"
            )

        # Linear interpolation between two nearest frequencies
        idx_upper = np.searchsorted(available_freqs, frequency)
        idx_lower = idx_upper - 1

        freq_lower = available_freqs[idx_lower]
        freq_upper = available_freqs[idx_upper]

        # Get matrices
        key_lower = f"{freq_lower:.6f}"
        key_upper = f"{freq_upper:.6f}"

        matrix_lower = np.array(vessel_data[matrix_type][key_lower])
        matrix_upper = np.array(vessel_data[matrix_type][key_upper])

        # Linear interpolation factor
        alpha = (frequency - freq_lower) / (freq_upper - freq_lower)

        # Interpolate
        matrix_interp = (1 - alpha) * matrix_lower + alpha * matrix_upper

        return matrix_interp

    def get_matrices(
        self,
        vessel_name: str,
        frequency: float,
        interpolate: bool = True
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Get both added mass and damping matrices

        Args:
            vessel_name: Vessel identifier
            frequency: Frequency in rad/s
            interpolate: If True, interpolate between frequencies

        Returns:
            (added_mass, damping) as 6×6 matrices
        """
        added_mass = self.get_matrix(
            vessel_name, frequency, 'added_mass', interpolate
        )
        damping = self.get_matrix(
            vessel_name, frequency, 'damping', interpolate
        )

        return added_mass, damping

    def get_frequencies(self, vessel_name: str) -> np.ndarray:
        """
        Get all available frequencies for a vessel

        Args:
            vessel_name: Vessel identifier

        Returns:
            Array of frequencies (rad/s)
        """
        if vessel_name not in self.data:
            raise KeyError(f"Vessel '{vessel_name}' not in database")

        return np.array(self.data[vessel_name]['frequencies'])

    def get_infinite_frequency_added_mass(
        self,
        vessel_name: str
    ) -> np.ndarray:
        """
        Get the added mass at the highest stored frequency

        This stands in for A_inf only if the stored range reaches the frequency
        where the added mass is constant; that is not checked here (HY-15).

        Args:
            vessel_name: Vessel identifier

        Returns:
            6×6 added mass matrix at the highest stored frequency
        """
        freqs = self._matrix_frequencies(vessel_name, 'added_mass')

        if len(freqs) == 0:
            raise ValueError(f"No frequency data for '{vessel_name}'")

        # Use highest frequency
        freq_max = freqs[-1]
        return self.get_matrix(vessel_name, freq_max, 'added_mass', interpolate=False)

    def save_to_file(self, filepath: str) -> None:
        """
        Save database to JSON file

        Args:
            filepath: Output JSON file path
        """
        output = {}

        for vessel_name, vessel_data in self.data.items():
            output[vessel_name] = {
                'frequencies_rad_s': [float(f) for f in vessel_data['frequencies']],
                'added_mass': vessel_data['added_mass'],
                'damping': vessel_data['damping'],
            }

        target = Path(filepath)
        stream = NamedTemporaryFile(dir=target.parent, mode="w", delete=False)
        temporary = Path(stream.name)
        try:
            with stream:
                json.dump(output, stream, indent=2, allow_nan=False)
            temporary.replace(target)
        finally:
            temporary.unlink(missing_ok=True)

    def load_from_file(self, filepath: str) -> None:
        """
        Load database from JSON file

        Args:
            filepath: Input JSON file path
        """
        with open(filepath, 'r') as f:
            input_data = json.load(f)

        data = {}
        for vessel_name, vessel_data in input_data.items():
            for kind in ("added_mass", "damping"):
                for key, values in vessel_data[kind].items():
                    HydrodynamicMatrix(float(key), finite_values(kind, values), kind)
            data[vessel_name] = {
                'frequencies': vessel_data['frequencies_rad_s'],
                'added_mass': vessel_data['added_mass'],
                'damping': vessel_data['damping'],
            }

        self.data = data

    def list_vessels(self) -> List[str]:
        """Get list of all vessels in database"""
        return list(self.data.keys())

    def check_symmetry(self, vessel_name: str, frequency: float) -> Dict[str, bool]:
        """
        Check matrix symmetry at a frequency

        Args:
            vessel_name: Vessel identifier
            frequency: Frequency in rad/s

        Returns:
            Dictionary with symmetry check results
        """
        added_mass, damping = self.get_matrices(vessel_name, frequency)

        am_symmetric = np.allclose(added_mass, added_mass.T, rtol=1e-5)
        damp_symmetric = np.allclose(damping, damping.T, rtol=1e-5)

        return {
            'added_mass_symmetric': am_symmetric,
            'damping_symmetric': damp_symmetric,
        }

    def check_positive_definite(
        self,
        vessel_name: str,
        frequency: float
    ) -> Dict[str, bool]:
        """
        Check if matrices are positive definite

        Args:
            vessel_name: Vessel identifier
            frequency: Frequency in rad/s

        Returns:
            Dictionary with positive definite check results
        """
        added_mass, damping = self.get_matrices(vessel_name, frequency)

        return {
            f"{kind}_positive_definite": HydrodynamicMatrix(
                frequency, matrix, kind
            ).is_positive_definite
            for kind, matrix in (("added_mass", added_mass), ("damping", damping))
        }

    def summary(self, vessel_name: str) -> Dict:
        """
        Get summary statistics for vessel coefficients

        Args:
            vessel_name: Vessel identifier

        Returns:
            Summary dictionary
        """
        if vessel_name not in self.data:
            raise KeyError(f"Vessel '{vessel_name}' not in database")

        freqs = self.get_frequencies(vessel_name)

        return {
            'vessel_name': vessel_name,
            'n_frequencies': len(freqs),
            'frequency_range_rad_s': {
                'min': float(freqs[0]) if len(freqs) > 0 else None,
                'max': float(freqs[-1]) if len(freqs) > 0 else None,
            },
            'period_range_s': {
                'min': float(2*np.pi/freqs[-1]) if len(freqs) > 0 else None,
                'max': float(2*np.pi/freqs[0]) if len(freqs) > 0 else None,
            },
        }
