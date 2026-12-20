"""
Natural Period Calculator for Mooring Analysis

This module calculates the natural periods of a moored vessel system
considering the mooring stiffness matrix and vessel mass properties.

``natural_period`` is the single definition of a single-degree-of-freedom
natural period used by this module, ``mooring.py`` and
``comprehensive_analysis/stiffness.py`` (#4952):

    T = 2 pi sqrt((m + ma) / k)

with m and ma in kg (or kg m^2), k in N/m (or N m/rad) and T in s.
"""

import math

import numpy as np
from typing import Dict, Optional, Sequence, Tuple, List
from dataclasses import dataclass
from loguru import logger
from scipy.linalg import eigh


TONNE_TO_KG = 1000.0
KN_TO_N = 1000.0

# Stiffness unit systems accepted by NaturalPeriodAnalyzer.set_stiffness_matrix:
# factor converting each to SI (N/m, N/rad, N m/rad).
STIFFNESS_UNITS = {
    "SI": 1.0,  # N/m, N/rad, N m/rad
    "kN": KN_TO_N,  # kN/m, kN/rad, kN m/rad (mooring.py and stiffness.py output)
}


def natural_period(mass_kg: float, added_mass_kg: float, stiffness_n_per_m: float) -> float:
    """
    Undamped single-degree-of-freedom natural period, T = 2 pi sqrt((m + ma) / k).

    Args:
        mass_kg: Structural mass, kg (or inertia, kg m^2), positive
        added_mass_kg: Hydrodynamic added mass, kg (or kg m^2), non-negative
        stiffness_n_per_m: Restoring stiffness, N/m (or N m/rad)

    Returns:
        Period in s. ``inf`` for zero stiffness (no restoring force), NaN for
        negative stiffness (unstable, no oscillation) or unknown stiffness.

    Raises:
        ValueError: Non-positive mass or negative added mass
    """
    if not (mass_kg > 0 and math.isfinite(mass_kg)):
        raise ValueError(f"mass_kg must be positive and finite, got {mass_kg}")
    if not (added_mass_kg >= 0 and math.isfinite(added_mass_kg)):
        raise ValueError(f"added_mass_kg must be non-negative and finite, got {added_mass_kg}")
    if stiffness_n_per_m is None or math.isnan(stiffness_n_per_m):
        return float("nan")
    if stiffness_n_per_m < 0:
        return float("nan")
    if stiffness_n_per_m == 0:
        return float("inf")
    return 2 * math.pi * math.sqrt((mass_kg + added_mass_kg) / stiffness_n_per_m)


@dataclass
class VesselMassProperties:
    """
    Vessel mass and inertia properties.

    Added mass shall be stated: either ``added_mass`` per DOF
    (surge, sway, heave in tonnes; roll, pitch, yaw in tonne m^2) or a
    multiplier ``added_mass_factor`` on the structural terms. There is no
    default: the previous 1.1 factor had no source.
    """
    mass: float  # tonnes
    inertia_xx: float  # tonne.m^2 (roll)
    inertia_yy: float  # tonne.m^2 (pitch)
    inertia_zz: float  # tonne.m^2 (yaw)
    cog_x: float = 0.0  # m
    cog_y: float = 0.0  # m
    cog_z: float = 0.0  # m
    added_mass_factor: Optional[float] = None  # total / structural, applied to all DOF
    added_mass: Optional[Sequence[float]] = None  # 6 terms: t, t, t, t m^2, t m^2, t m^2

    def structural_si(self) -> np.ndarray:
        """Structural mass and inertia per DOF in kg and kg m^2."""
        return TONNE_TO_KG * np.array([
            self.mass, self.mass, self.mass,
            self.inertia_xx, self.inertia_yy, self.inertia_zz,
        ], dtype=float)

    def added_si(self) -> np.ndarray:
        """Added mass and inertia per DOF in kg and kg m^2."""
        if (self.added_mass is None) == (self.added_mass_factor is None):
            raise ValueError(
                "State the added mass: give exactly one of added_mass (6 terms) "
                "or added_mass_factor"
            )
        if self.added_mass is not None:
            added = np.asarray(self.added_mass, dtype=float)
            if added.shape != (6,):
                raise ValueError(f"added_mass needs 6 terms, got shape {added.shape}")
            return TONNE_TO_KG * added
        if not self.added_mass_factor >= 1.0:
            raise ValueError(
                f"added_mass_factor is total / structural mass and must be >= 1, "
                f"got {self.added_mass_factor}"
            )
        return self.structural_si() * (self.added_mass_factor - 1.0)


@dataclass
class NaturalPeriods:
    """Periods in seconds, with NaN for a DOF assigned an unstable mode."""
    surge: float  # seconds
    sway: float  # seconds
    heave: float  # seconds
    roll: float  # seconds
    pitch: float  # seconds
    yaw: float  # seconds
    unstable_eigenvalues: Tuple[float, ...] = ()  # negative squared frequencies (s^-2)
    
    def to_dict(self) -> Dict[str, float]:
        """Return the six DOF periods. Signed instabilities are in unstable_eigenvalues."""
        return {
            'surge': self.surge,
            'sway': self.sway,
            'heave': self.heave,
            'roll': self.roll,
            'pitch': self.pitch,
            'yaw': self.yaw
        }
    
    def validate_ranges(self, vessel_type: str = 'FPSO') -> Dict[str, bool]:
        """
        Validate natural periods against typical ranges.
        
        Args:
            vessel_type: Type of vessel ('FPSO', 'LNGC', 'FSO')
            
        Returns:
            Dictionary of validation results for each DOF
        """
        # Typical ranges for different vessel types (seconds)
        typical_ranges = {
            'FPSO': {
                'surge': (100, 300),
                'sway': (100, 300),
                'heave': (8, 20),
                'roll': (10, 30),
                'pitch': (8, 20),
                'yaw': (50, 150)
            },
            'LNGC': {
                'surge': (80, 250),
                'sway': (80, 250),
                'heave': (6, 15),
                'roll': (8, 25),
                'pitch': (6, 15),
                'yaw': (40, 120)
            },
            'FSO': {
                'surge': (120, 350),
                'sway': (120, 350),
                'heave': (10, 25),
                'roll': (12, 35),
                'pitch': (10, 25),
                'yaw': (60, 180)
            }
        }
        
        ranges = typical_ranges.get(vessel_type, typical_ranges['FPSO'])
        validation = {}
        
        for dof, (min_val, max_val) in ranges.items():
            period = getattr(self, dof)
            validation[dof] = min_val <= period <= max_val
            
        return validation


class NaturalPeriodAnalyzer:
    """
    Analyzer for calculating natural periods of moored vessel systems.
    
    This class calculates the natural periods considering:
    - Mooring stiffness matrix (6x6)
    - Vessel mass and inertia properties
    - Added mass effects
    - Cross-coupling terms
    """
    
    def __init__(self):
        """Initialize the natural period analyzer."""
        self.vessel_properties: Optional[VesselMassProperties] = None
        self.stiffness_matrix: Optional[np.ndarray] = None
        self.mass_matrix: Optional[np.ndarray] = None
        
    def set_vessel_properties(self, properties: VesselMassProperties) -> None:
        """
        Set vessel mass and inertia properties.
        
        Args:
            properties: Vessel mass properties
        """
        self.vessel_properties = properties
        try:
            self._build_mass_matrix()
        except ValueError:
            self.vessel_properties = None
            self.mass_matrix = None
            raise
        logger.info(f"Set vessel properties: mass={properties.mass:.1f} tonnes")
        
    def set_stiffness_matrix(self, stiffness: np.ndarray, units: str = "SI") -> None:
        """
        Set the mooring stiffness matrix.
        
        Args:
            stiffness: 6x6 stiffness matrix about the reference point
            units: "SI" for N/m, N/rad and N m/rad; "kN" for kN/m, kN/rad and
                kN m/rad (the units ``mooring.py`` and ``stiffness.py`` write).
                The matrix is stored in SI.
        """
        if units not in STIFFNESS_UNITS:
            raise ValueError(
                f"Unknown stiffness units {units!r}; expected one of {sorted(STIFFNESS_UNITS)}"
            )
        stiffness = np.asarray(stiffness)
        if stiffness.shape != (6, 6):
            raise ValueError(f"Stiffness matrix must be 6x6, got {stiffness.shape}")
        
        self.stiffness_matrix = stiffness * STIFFNESS_UNITS[units]
        logger.info(f"Set 6x6 stiffness matrix ({units} input, stored in SI)")
        
    def _build_mass_matrix(self) -> None:
        """Build the diagonal 6x6 mass matrix m + ma in kg and kg m^2."""
        if not self.vessel_properties:
            raise ValueError("Vessel properties not set")
        
        props = self.vessel_properties
        self._structural_mass = props.structural_si()
        self._added_mass = props.added_si()
        self.mass_matrix = np.diag(self._structural_mass + self._added_mass)
        
    def calculate_natural_periods(self, 
                                 include_coupling: bool = True,
                                 frequency_range: Optional[Tuple[float, float]] = None) -> NaturalPeriods:
        """
        Calculate natural periods for all 6 DOF.
        
        Args:
            include_coupling: Include cross-coupling terms in calculation
            frequency_range: Optional frequency range for filtering (Hz)
            
        Returns:
            Natural periods for all DOF
        """
        if self.stiffness_matrix is None:
            raise ValueError("Stiffness matrix not set")
        if self.mass_matrix is None:
            raise ValueError("Mass matrix not set")
        
        if include_coupling:
            return self._calculate_coupled_periods(frequency_range)
        return self._calculate_uncoupled_periods()
    
    def _calculate_uncoupled_periods(self) -> NaturalPeriods:
        """Calculate natural periods assuming no coupling between DOF."""
        periods = {}
        unstable_eigenvalues = []
        dof_names = ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']
        
        for i, dof in enumerate(dof_names):
            k = float(self.stiffness_matrix[i, i])  # N/m or N m/rad
            periods[dof] = natural_period(
                self._structural_mass[i], self._added_mass[i], k
            )
            if k < 0:
                unstable_eigenvalues.append(k / self.mass_matrix[i, i])
                
        return NaturalPeriods(**periods, unstable_eigenvalues=tuple(unstable_eigenvalues))
    
    def _calculate_coupled_periods(self, 
                                  frequency_range: Optional[Tuple[float, float]] = None) -> NaturalPeriods:
        """
        Calculate natural periods considering coupling between DOF.
        
        Uses eigenvalue analysis of the coupled mass-stiffness system.
        """
        # Solve generalized eigenvalue problem: K*x = omega^2*M*x
        try:
            stiffness, mass = self.stiffness_matrix, self.mass_matrix
            # Symmetrise rounding-level skew before a repeated eigenvalue can
            # split into a complex pair. Material asymmetry keeps the general
            # solve below.
            asymmetry = np.abs(stiffness - stiffness.T.conj()).max()
            if 0 < asymmetry <= np.sqrt(np.finfo(float).eps) * np.abs(stiffness).max():
                stiffness = (stiffness + stiffness.T.conj()) / 2
            if (
                np.array_equal(stiffness, stiffness.T.conj())
                and np.isfinite(stiffness).all()
                and np.isfinite(mass).all()
                and np.all(mass.diagonal() > 0)
            ):
                eigenvalues, eigenvectors = eigh(stiffness, mass)
                # Zero a mode only when its own residual cannot exclude zero.
                # For M-normalised v, some true eigenvalue lies within
                # ||K v - lambda M v||_(M^-1) of lambda; the second term bounds
                # the rounding of that residual. A global ||K|| tolerance
                # would erase a small exact mode beside a much stiffer one.
                eps = eigenvalues.size * np.finfo(eigenvalues.dtype).eps
                bound = np.abs(stiffness @ eigenvectors - mass @ eigenvectors * eigenvalues)
                bound += eps * (np.abs(stiffness) @ np.abs(eigenvectors)
                                + np.abs(mass) @ np.abs(eigenvectors) * np.abs(eigenvalues))
                tol = np.sqrt(np.einsum('ij,ij->j', bound, np.linalg.solve(mass, bound)))
                eigenvalues[abs(eigenvalues) <= tol] = 0.0
                # Compare physical mode shapes at the same Euclidean norm.
                eigenvectors /= np.linalg.norm(eigenvectors, axis=0)
            else:
                # Preserve the general solve for inputs outside the symmetric
                # stiffness, positive mass case.
                eigenvalues, eigenvectors = np.linalg.eig(np.linalg.inv(mass) @ stiffness)
                if np.any(np.iscomplex(eigenvalues)):
                    raise ValueError("Complex eigenvalues have no real squared frequency")
                eigenvalues = eigenvalues.real
            unstable = eigenvalues < 0
            unstable_eigenvalues = tuple(eigenvalues[unstable])
            natural_frequencies = np.full_like(eigenvalues, np.nan)
            np.sqrt(eigenvalues, out=natural_frequencies, where=~unstable)

            # Sort by frequency
            idx = np.argsort(natural_frequencies)
            natural_frequencies = natural_frequencies[idx]
            eigenvectors = eigenvectors[:, idx]

            # Keep all mode shapes for DOF assignment. An out-of-band mode
            # reports an infinite period, while an instability retains its NaN.
            if frequency_range:
                min_omega, max_omega = 2 * np.pi * np.asarray(frequency_range)
                in_band = (natural_frequencies >= min_omega) & (natural_frequencies <= max_omega)
                natural_frequencies[~in_band & ~np.isnan(natural_frequencies)] = 0.0
            
            # Map modes to DOF based on eigenvector dominance
            periods = self._map_modes_to_dof(natural_frequencies, eigenvectors)
            return NaturalPeriods(**periods, unstable_eigenvalues=unstable_eigenvalues)
            
        except np.linalg.LinAlgError:
            logger.warning("Eigenvalue calculation failed, using uncoupled approximation")
            return self._calculate_uncoupled_periods()
    
    def _map_modes_to_dof(self, 
                         frequencies: np.ndarray, 
                         eigenvectors: np.ndarray) -> Dict[str, float]:
        """
        Map vibration modes to DOF based on eigenvector analysis.
        
        Args:
            frequencies: Natural frequencies (rad/s)
            eigenvectors: Mode shapes
            
        Returns:
            Dictionary mapping DOF names to periods
        """
        dof_names = ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']
        periods = {}
        assigned_modes = set()
        
        for i, dof in enumerate(dof_names):
            # Find the mode with maximum participation for this DOF
            max_participation = 0
            selected_mode = None
            
            for j in range(min(len(frequencies), 6)):
                if j not in assigned_modes:
                    participation = abs(eigenvectors[i, j])
                    if participation > max_participation:
                        max_participation = participation
                        selected_mode = j
            
            if selected_mode is None:
                periods[dof] = float('inf')
                continue

            assigned_modes.add(selected_mode)
            if np.isnan(frequencies[selected_mode]):
                periods[dof] = float('nan')
            elif frequencies[selected_mode] > 0:
                period = 2 * np.pi / frequencies[selected_mode]
                periods[dof] = period
            else:
                periods[dof] = float('inf')
                
        return periods
    
    def calculate_frequency_response(self, 
                                    frequency_range: Tuple[float, float] = (0.01, 2.0),
                                    num_points: int = 100) -> Tuple[np.ndarray, Dict[str, np.ndarray]]:
        """
        Calculate frequency response for all DOF.
        
        Args:
            frequency_range: Frequency range in Hz (min, max)
            num_points: Number of frequency points
            
        Returns:
            Tuple of (frequencies in Hz, response_amplitudes). Each amplitude
            is |[K - omega^2 M]^-1_jj| for a unit force in DOF j, in m/N
            (rad/(N m) for rotations); ``inf`` where K - omega^2 M is singular.
        """
        if self.stiffness_matrix is None or self.mass_matrix is None:
            raise ValueError("Stiffness and mass matrices must be set")
        
        frequencies = np.linspace(frequency_range[0], frequency_range[1], num_points)
        omega = 2 * np.pi * frequencies
        
        response = {
            'surge': np.zeros(num_points),
            'sway': np.zeros(num_points),
            'heave': np.zeros(num_points),
            'roll': np.zeros(num_points),
            'pitch': np.zeros(num_points),
            'yaw': np.zeros(num_points)
        }
        
        dof_names = list(response.keys())
        
        for i, w in enumerate(omega):
            # Dynamic stiffness matrix: K - omega^2*M
            dynamic_stiffness = self.stiffness_matrix - w**2 * self.mass_matrix
            
            try:
                # Calculate response (simplified - unit force excitation)
                inv_dynamic = np.linalg.inv(dynamic_stiffness)
                
                for j, dof in enumerate(dof_names):
                    response[dof][i] = abs(inv_dynamic[j, j])
                    
            except np.linalg.LinAlgError:
                # Singular K - omega^2 M: undamped resonance, the receptance
                # is unbounded. The previous 1e6 was an invented finite
                # amplitude (#4966).
                for dof in dof_names:
                    response[dof][i] = np.inf
                    
        return frequencies, response


def calculate_natural_periods_from_stiffness(
    stiffness_matrix: np.ndarray,
    properties: VesselMassProperties,
    units: str = "kN",
    include_coupling: bool = True,
) -> NaturalPeriods:
    """
    Convenience function to calculate natural periods from stiffness matrix.

    The vessel inertias and added mass shall be supplied. The previous
    version estimated inertias from a vessel-type table and a length
    formula with no source; that route now refuses (#4952).
    
    Args:
        stiffness_matrix: 6x6 mooring stiffness matrix
        properties: Vessel mass, inertias (t, t m^2) and added mass
        units: Stiffness units, "kN" (kN/m, kN m/rad) or "SI" (N/m, N m/rad)
        include_coupling: Solve the coupled eigenproblem
        
    Returns:
        Natural periods for all DOF, s
    """
    if not isinstance(properties, VesselMassProperties):
        raise TypeError(
            "properties must be VesselMassProperties with inertias and added mass; "
            "the built-in inertia estimate was removed because it had no source"
        )
    analyzer = NaturalPeriodAnalyzer()
    analyzer.set_vessel_properties(properties)
    analyzer.set_stiffness_matrix(stiffness_matrix, units=units)
    
    return analyzer.calculate_natural_periods(include_coupling=include_coupling)
