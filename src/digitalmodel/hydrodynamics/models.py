#!/usr/bin/env python3
"""
ABOUTME: Data models for hydrodynamic analysis including coefficient matrices,
vessel properties, wave parameters, and environmental conditions.
"""

import math
import numpy as np
from dataclasses import dataclass, field
from typing import Optional, List, Dict, Tuple
from enum import Enum

from digitalmodel.common import validate


def _check_number(label: str, value: float, *, positive: bool = False) -> None:
    """Refuse NaN, infinite and out-of-domain values (HY-14).

    ``value <= 0`` is False for NaN, so a plain comparison lets NaN through.
    """
    if math.isfinite(value) and (value > 0 if positive else value >= 0):
        return
    domain = "positive" if positive else "non-negative"
    raise ValueError(f"{label} must be {domain} and finite, got {value!r}")


def _check_finite(label: str, value: float) -> None:
    if not math.isfinite(value):
        raise ValueError(f"{label} must be finite, got {value!r}")


class WaveSpectrumType(Enum):
    """Wave spectrum types for offshore analysis"""
    JONSWAP = "jonswap"
    PIERSON_MOSKOWITZ = "pierson_moskowitz"
    BRETSCHNEIDER = "bretschneider"
    ISSC = "issc"
    OCHI_HUBBLE = "ochi_hubble"
    CUSTOM = "custom"


class MatrixDOF(Enum):
    """Degrees of freedom for 6×6 hydrodynamic matrices"""
    SURGE = 0    # X-translation
    SWAY = 1     # Y-translation
    HEAVE = 2    # Z-translation
    ROLL = 3     # Rotation about X
    PITCH = 4    # Rotation about Y
    YAW = 5      # Rotation about Z


@dataclass
class HydrodynamicMatrix:
    """
    6×6 frequency-dependent hydrodynamic coefficient matrix

    Represents added mass or damping matrices at a specific frequency.
    Follows DNV-RP-C205 convention.
    """
    frequency: float  # rad/s
    matrix: np.ndarray  # 6×6 array
    matrix_type: str  # "added_mass" or "damping"

    def __post_init__(self):
        """Require nonnegative finite rad/s and finite real 6×6 mass or damping."""
        self.frequency = validate.non_negative("Frequency", self.frequency)
        self.matrix = validate.finite_values("Matrix entries", self.matrix)
        if self.matrix.shape != (6, 6):
            raise ValueError(f"Matrix must be 6×6, got {self.matrix.shape}")
        if not isinstance(self.matrix_type, str) or self.matrix_type not in ("added_mass", "damping"):
            raise ValueError("matrix_type must be added_mass or damping")

    @property
    def is_symmetric(self) -> bool:
        """Check if matrix is symmetric (should be for physical consistency)"""
        return np.allclose(self.matrix, self.matrix.T, rtol=1e-5)

    @property
    def is_positive_definite(self) -> bool:
        """Test the quadratic form of a numerically symmetric real matrix."""
        if not self.is_symmetric:
            return False
        try:
            # Cholesky reads one triangle. Only the symmetric part contributes
            # to x.T @ A @ x, even for coupling errors within the tolerance.
            np.linalg.cholesky(0.5 * self.matrix + 0.5 * self.matrix.T)
            return True
        except np.linalg.LinAlgError:
            return False

    def get_component(self, dof_i: MatrixDOF, dof_j: MatrixDOF) -> float:
        """Get matrix component for specific DOF coupling"""
        return self.matrix[dof_i.value, dof_j.value]

    def to_dict(self) -> dict:
        """Convert to dictionary for JSON serialization"""
        return {
            'frequency_rad_s': float(self.frequency),
            'frequency_hz': float(self.frequency / (2 * np.pi)),
            'period_s': float(2 * np.pi / self.frequency) if self.frequency > 0 else np.inf,
            'matrix_type': self.matrix_type,
            'matrix': self.matrix.tolist(),
            'is_symmetric': self.is_symmetric,
            'is_positive_definite': self.is_positive_definite,
        }


@dataclass
class VesselProperties:
    """
    Vessel geometric and mass properties for environmental loading

    Used for OCIMF wind/current load calculations and general
    hydrodynamic analysis.
    """
    name: str
    length_overall: float  # m
    beam: float  # m
    draft: float  # m
    displacement: float  # tonnes

    # Optional additional properties
    freeboard: Optional[float] = None  # m
    depth: Optional[float] = None  # m
    block_coefficient: Optional[float] = None
    waterplane_area: Optional[float] = None  # m²

    # Wind area projections
    frontal_wind_area: Optional[float] = None  # m²
    lateral_wind_area: Optional[float] = None  # m²

    def __post_init__(self):
        """Validate vessel properties"""
        _check_number("Length", self.length_overall, positive=True)
        _check_number("Beam", self.beam, positive=True)
        _check_number("Draft", self.draft, positive=True)
        _check_number("Displacement", self.displacement, positive=True)
        for name in ("freeboard", "depth", "block_coefficient", "waterplane_area",
                     "frontal_wind_area", "lateral_wind_area"):
            value = getattr(self, name)
            if value is not None:
                _check_number(name, value)

    @property
    def length_to_beam_ratio(self) -> float:
        """L/B ratio"""
        return self.length_overall / self.beam

    @property
    def beam_to_draft_ratio(self) -> float:
        """B/T ratio"""
        return self.beam / self.draft

    @property
    def estimated_wetted_surface(self) -> float:
        """Estimated wetted surface area (m²)"""
        length, beam, draft = map(float, (self.length_overall, self.beam, self.draft))
        if self.block_coefficient == 1:
            # Rectangular prism, excluding the waterplane.
            return length * beam + 2 * (length + beam) * draft
        if self.block_coefficient is not None and not 0 < self.block_coefficient < 1:
            raise ValueError("block_coefficient must be in (0, 1]")
        return 1.7 * length * (2 * draft + beam)

    def to_dict(self) -> dict:
        """Convert to dictionary"""
        return {
            'name': self.name,
            'length_overall_m': self.length_overall,
            'beam_m': self.beam,
            'draft_m': self.draft,
            'displacement_tonnes': self.displacement,
            'freeboard_m': self.freeboard,
            'L_B_ratio': self.length_to_beam_ratio,
            'B_T_ratio': self.beam_to_draft_ratio,
        }


@dataclass
class WaveParameters:
    """
    Wave spectrum parameters for sea state definition

    Supports multiple spectrum types with their characteristic parameters.
    Frequency defaults are resolved once at construction; changing peak_period
    later does not re-resolve freq_max or n_frequencies.
    """
    spectrum_type: WaveSpectrumType
    significant_height: float  # Hs (m)
    peak_period: float  # Tp (s)

    # JONSWAP-specific
    gamma: float = 3.3  # Peakedness parameter

    # Frequency range for spectrum generation
    freq_min: float = 0.02  # rad/s
    freq_max: Optional[float] = None  # rad/s; default 15 x peak frequency
    n_frequencies: Optional[int] = None  # 200, or 100 with explicit freq_max

    # Ochi-Hubble bimodal parameters
    hs_swell: Optional[float] = None
    tp_swell: Optional[float] = None

    def __post_init__(self):
        """Validate wave parameters"""
        from .wave_spectra import default_frequency_grid, _require_jonswap_gamma

        _check_number("Significant height", self.significant_height, positive=True)
        _check_number("Peak period", self.peak_period, positive=True)
        if self.spectrum_type == WaveSpectrumType.JONSWAP:
            _require_jonswap_gamma(self.gamma)
        else:  # gamma is not used by the other shapes
            _check_number("Gamma", self.gamma, positive=True)
        _check_number("freq_min", self.freq_min)
        for name in ("freq_max", "hs_swell", "tp_swell"):
            value = getattr(self, name)
            if value is not None:
                _check_number(name, value, positive=True)
        self.freq_max, self.n_frequencies = default_frequency_grid(
            self.peak_period, self.freq_max, self.n_frequencies
        )
        if self.freq_min >= self.freq_max:
            raise ValueError("freq_min must be less than freq_max")

    @property
    def peak_frequency(self) -> float:
        """Peak frequency (rad/s)"""
        return 2 * np.pi / self.peak_period

    @property
    def zero_crossing_period(self) -> float:
        """Zero-crossing period Tz = 2*pi*sqrt(m0/m2) of the selected shape (s).

        JONSWAP integrates its full shape (digitalmodel._jonswap); PM and
        Bretschneider use the closed form Tp*(5*pi/4)**(-1/4). ISSC follows
        WaveSpectra.issc, S(f) ~ f**-5*exp(-0.44*(T1*f)**-4) with T1 = 0.772*Tp,
        giving Tz = T1*(0.44*pi)**(-1/4). Ochi-Hubble and custom spectra are
        not determined by Tp and gamma, so they raise ``ValueError``.
        """
        from digitalmodel._jonswap import PM_TZ_TO_TP, zero_crossing_to_peak_period

        kind = self.spectrum_type
        if kind == WaveSpectrumType.JONSWAP:
            return self.peak_period * zero_crossing_to_peak_period(self.gamma)
        if kind in (WaveSpectrumType.PIERSON_MOSKOWITZ, WaveSpectrumType.BRETSCHNEIDER):
            return self.peak_period * PM_TZ_TO_TP
        if kind == WaveSpectrumType.ISSC:
            return 0.772 * self.peak_period * (0.44 * np.pi) ** -0.25
        raise ValueError(
            f"The zero-crossing period of a {kind.value} spectrum is not "
            "determined by the peak period and gamma"
        )

    def frequency_array(self) -> np.ndarray:
        """Generate frequency array for spectrum"""
        return np.linspace(self.freq_min, self.freq_max, self.n_frequencies)

    def to_dict(self) -> dict:
        """Convert to dictionary"""
        return {
            'spectrum_type': self.spectrum_type.value,
            'Hs_m': self.significant_height,
            'Tp_s': self.peak_period,
            'Tz_s': (self.zero_crossing_period if self.spectrum_type not in
                     (WaveSpectrumType.OCHI_HUBBLE, WaveSpectrumType.CUSTOM) else None),
            'gamma': self.gamma,
            'peak_frequency_rad_s': self.peak_frequency,
            'frequency_range': {
                'min_rad_s': self.freq_min,
                'max_rad_s': self.freq_max,
                'n_points': self.n_frequencies,
            }
        }


@dataclass
class EnvironmentalConditions:
    """
    Complete environmental conditions for vessel loading analysis

    Includes wave, wind, and current parameters for OCIMF calculations
    and general response analysis.
    """
    # Wave conditions
    wave_params: Optional[WaveParameters] = None
    wave_direction: float = 0.0  # degrees, 0=head seas

    # Wind conditions
    wind_speed: float = 0.0  # m/s (1-hour mean at 10m height)
    wind_direction: float = 0.0  # degrees from bow

    # Current conditions
    current_speed: float = 0.0  # m/s
    current_direction: float = 0.0  # degrees from bow

    # Environmental parameters
    water_density: float = 1025.0  # kg/m³
    air_density: float = 1.225  # kg/m³

    def __post_init__(self):
        """Validate environmental conditions"""
        _check_number("Wind speed", self.wind_speed)
        _check_number("Current speed", self.current_speed)
        _check_number("Water density", self.water_density, positive=True)
        _check_number("Air density", self.air_density, positive=True)
        _check_finite("Wave direction", self.wave_direction)
        _check_finite("Wind direction", self.wind_direction)
        _check_finite("Current direction", self.current_direction)

    def to_dict(self) -> dict:
        """Convert to dictionary"""
        result = {
            'wave_direction_deg': self.wave_direction,
            'wind_speed_m_s': self.wind_speed,
            'wind_direction_deg': self.wind_direction,
            'current_speed_m_s': self.current_speed,
            'current_direction_deg': self.current_direction,
            'water_density_kg_m3': self.water_density,
            'air_density_kg_m3': self.air_density,
        }

        if self.wave_params:
            result['wave_parameters'] = self.wave_params.to_dict()

        return result


@dataclass
class RAOData:
    """
    Response Amplitude Operator data

    RAOs define vessel motion response per unit wave amplitude
    as function of frequency and direction.
    """
    frequencies: np.ndarray  # rad/s
    directions: np.ndarray   # degrees

    # RAO amplitudes for each DOF [n_freq × n_dir × 6]
    amplitudes: np.ndarray

    # RAO phases for each DOF [n_freq × n_dir × 6]
    phases: np.ndarray

    vessel_name: str = "Vessel"

    # Absent for legacy inputs. Only a declared deg/m basis requires conversion.
    rotation_unit: Optional[str] = field(default=None, init=False)

    def __post_init__(self):
        """Validate RAO data structure"""
        n_freq = len(self.frequencies)
        n_dir = len(self.directions)
        if not np.isfinite(self.directions).all():
            raise ValueError("RAO directions must be finite")

        expected_shape = (n_freq, n_dir, 6)

        if self.amplitudes.shape != expected_shape:
            raise ValueError(
                f"Amplitude shape {self.amplitudes.shape} doesn't match "
                f"expected {expected_shape}"
            )

        if self.phases.shape != expected_shape:
            raise ValueError(
                f"Phase shape {self.phases.shape} doesn't match "
                f"expected {expected_shape}"
            )

    def direction_distances(self, direction: float) -> np.ndarray:
        """Return the shortest angular distance in degrees to each RAO heading."""
        _check_finite("Direction", direction)
        delta = np.asarray(self.directions, dtype=float) - direction
        return np.abs((delta + 180.0) % 360.0 - 180.0)

    def get_rao(self, frequency: float, direction: float, dof: MatrixDOF) -> Tuple[float, float]:
        """
        Get RAO amplitude and phase at the nearest tabulated frequency and heading

        Returns:
            (amplitude, phase_deg)

        Raises:
            ValueError: If the frequency is outside the tabulated range. The
                edge value is not a substitute for the response there (HY-14).
        """
        low, high = float(np.min(self.frequencies)), float(np.max(self.frequencies))
        slack = 1e-9 * max(abs(low), abs(high))  # float round-off only
        if not low - slack <= frequency <= high + slack:
            raise ValueError(
                f"Frequency {frequency!r} rad/s is outside the tabulated RAO range "
                f"[{low:g}, {high:g}] rad/s"
            )

        # Find nearest frequency
        freq_idx = np.argmin(np.abs(self.frequencies - frequency))

        # Find nearest direction
        dir_idx = np.argmin(self.direction_distances(direction))

        amplitude = self.amplitudes[freq_idx, dir_idx, dof.value]
        phase = self.phases[freq_idx, dir_idx, dof.value]

        return amplitude, phase


# Standard vessel type definitions for quick reference
VESSEL_TYPES = {
    'fpso': VesselProperties(
        name="Standard FPSO",
        length_overall=300.0,
        beam=50.0,
        draft=20.0,
        displacement=200000.0,
        freeboard=15.0,
    ),
    'semisubmersible': VesselProperties(
        name="Standard Semi-submersible",
        length_overall=100.0,
        beam=80.0,
        draft=25.0,
        displacement=40000.0,
        freeboard=20.0,
    ),
    'tanker': VesselProperties(
        name="Standard Tanker",
        length_overall=250.0,
        beam=45.0,
        draft=16.0,
        displacement=150000.0,
        freeboard=12.0,
    ),
}


def get_vessel_type(vessel_type: str) -> VesselProperties:
    """
    Get standard vessel properties by type

    Args:
        vessel_type: One of 'fpso', 'semisubmersible', 'tanker'

    Returns:
        VesselProperties object

    Raises:
        KeyError: If vessel type not recognized
    """
    if vessel_type.lower() not in VESSEL_TYPES:
        raise KeyError(
            f"Unknown vessel type '{vessel_type}'. "
            f"Available: {list(VESSEL_TYPES.keys())}"
        )

    return VESSEL_TYPES[vessel_type.lower()]
