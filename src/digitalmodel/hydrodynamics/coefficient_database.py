#!/usr/bin/env python3
"""
ABOUTME: Hydrodynamic coefficient database for storing and retrieving frequency-dependent
6×6 added mass and damping matrices from diffraction analysis.
"""

import math

import numpy as np
import json
from pathlib import Path
from tempfile import NamedTemporaryFile
from typing import Dict, List, Tuple, Optional

from digitalmodel.common import validate
from .models import HydrodynamicMatrix


def _freq_key(frequency: float) -> str:
    """Storage key of a frequency: six decimals, so 1e-6 rad/s is one key step."""
    return f"{frequency:.6f}"


def _stored_frequency(stored: List[float], frequency: float) -> Optional[float]:
    """Match by frequency before formatting the storage key, on both reads and writes."""
    return next((f for f in stored if math.isclose(f, frequency, rel_tol=1e-9)), None)


def _match_frequency(stored: List[float], frequency: float) -> Optional[float]:
    """Return the stored frequency that ``frequency`` stands for, or None if new.

    A value within rel_tol=1e-9 of a stored one (for example 0.1 * 3 against
    0.3) is that frequency. A different value with the same six-decimal key
    would overwrite its matrices while both stayed in the frequency list, so
    it is refused (#9112).
    """
    match = _stored_frequency(stored, frequency)
    if match is not None:
        return match
    key = _freq_key(frequency)
    for value in stored:
        if _freq_key(value) == key:
            raise ValueError(
                f"frequency {frequency!r} rad/s collides with stored {value!r} rad/s: "
                f"both round to the key {key}; frequencies must differ by about 1e-6 rad/s"
            )
    return None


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
            vessel_name: Non-empty text
            frequency: Frequency in rad/s, a finite real scalar >= 0 (not bool)
            matrix: 6×6 finite real matrix (no bool, complex, masked or text)
            matrix_type: "added_mass" or "damping"

        A frequency within rel_tol=1e-9 of a stored one replaces that entry;
        one that differs but shares its six-decimal key is refused (#9112).

        Raises:
            TypeError: If the name, frequency or matrix has the wrong type
            ValueError: If matrix dimensions incorrect, type invalid, a value
                is out of domain or the frequency key collides
        """
        if not isinstance(vessel_name, str) or not vessel_name.strip():
            raise TypeError(f"vessel_name must be non-empty text, got {vessel_name!r}")
        hydro_matrix = HydrodynamicMatrix(frequency, matrix, matrix_type)
        frequency = hydro_matrix.frequency
        matrix = hydro_matrix.matrix

        stored = self.data.get(vessel_name, {}).get('frequencies', [])
        match = _match_frequency(stored, frequency)

        # Initialize vessel if not exists
        if vessel_name not in self.data:
            self.data[vessel_name] = {
                'added_mass': {},
                'damping': {},
                'frequencies': []
            }

        # Store matrix
        if match is not None:
            frequency = match
        self.data[vessel_name][matrix_type][_freq_key(frequency)] = matrix.tolist()

        # Update frequency list
        if match is None:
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
            vessel_name: Nonempty vessel name
            frequency: Finite nonnegative real frequency in rad/s
            matrix_type: "added_mass" or "damping"
            interpolate: Boolean enabling interpolation between frequencies

        Returns:
            6×6 coefficient matrix

        Raises:
            KeyError: If vessel not in database
            ValueError: If no data for interpolation, or the frequency is
                negative, not finite or outside the stored range (HY-15)
        """
        if not isinstance(vessel_name, str) or not vessel_name.strip():
            raise TypeError("vessel_name must be non-empty text")
        if not isinstance(matrix_type, str) or matrix_type not in ("added_mass", "damping"):
            raise ValueError("matrix_type must be added_mass or damping")
        if not isinstance(interpolate, bool):
            raise TypeError("interpolate must be boolean")
        frequency = validate.finite("frequency", frequency)
        if frequency < 0:
            raise ValueError(f"frequency must be finite and not negative, got {frequency}")
        if vessel_name not in self.data:
            raise KeyError(f"Vessel '{vessel_name}' not in database")

        vessel_data = self.data[vessel_name]
        available_freqs = self._matrix_frequencies(vessel_name, matrix_type)

        if not available_freqs:
            raise ValueError(f"No frequency data for vessel '{vessel_name}'")

        match = _stored_frequency(available_freqs, frequency)
        if match is not None:
            return np.array(vessel_data[matrix_type][_freq_key(match)])

        if not interpolate:
            raise ValueError(f"No exact match for frequency {frequency} rad/s")

        # Interpolate
        return self._interpolate_matrix(
            vessel_name, frequency, matrix_type, available_freqs
        )

    def _matrix_frequencies(self, vessel_name: str, matrix_type: str) -> List[float]:
        """Return the stored grid for one known vessel and coefficient kind."""
        data = self.data[vessel_name]
        return sorted(f for f in data['frequencies'] if _freq_key(f) in data[matrix_type])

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
        stream = NamedTemporaryFile(dir=target.parent, mode="w", encoding="utf-8", delete=False)
        temporary = Path(stream.name)
        try:
            with stream:
                json.dump(output, stream, indent=2, allow_nan=False)
            temporary.replace(target)
        finally:
            temporary.unlink(missing_ok=True)

    def load_from_file(self, filepath: str) -> None:
        """
        Load a UTF-8 database of named vessels with finite real 6×6 matrices.

        Each kind may cover a subset of the finite nonnegative frequency list.
        Its keys must be the six-decimal strings emitted by the writer.

        Args:
            filepath: Input JSON file path

        Raises:
            ValueError: If a vessel lists two frequencies that share a key
                (#9112) or a frequency is negative or not finite; the
                database is then left unchanged
        """
        with Path(filepath).open(encoding="utf-8") as f:
            input_data = json.load(f)

        if not isinstance(input_data, dict):
            raise ValueError("database must map vessel names to records")
        data = {}

        for vessel_name, vessel_data in input_data.items():
            if not vessel_name.strip() or not isinstance(vessel_data, dict):
                raise ValueError("expected a nonempty vessel name and a record")
            if not isinstance(vessel_data.get("frequencies_rad_s"), list):
                raise ValueError("frequencies_rad_s must be a list")
            frequencies: List[float] = []
            for value in vessel_data['frequencies_rad_s']:
                value = validate.non_negative("frequency", value)
                if _match_frequency(frequencies, value) is not None:
                    raise ValueError(f"frequency {value!r} rad/s is listed twice")
                frequencies.append(value)
            by_key = {_freq_key(f): f for f in frequencies}
            for kind in ("added_mass", "damping"):
                if not isinstance(vessel_data.get(kind), dict):
                    raise ValueError(f"{kind} must map frequency keys to matrices")
                for key, values in vessel_data[kind].items():
                    if key not in by_key:
                        raise ValueError(f"{kind} key {key!r} must match a listed six-decimal frequency")
                    HydrodynamicMatrix(by_key[key], values, kind)
            if by_key.keys() != vessel_data["added_mass"].keys() | vessel_data["damping"].keys():
                raise ValueError("each listed frequency needs at least one matrix key")
            data[vessel_name] = {
                'frequencies': sorted(frequencies),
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
