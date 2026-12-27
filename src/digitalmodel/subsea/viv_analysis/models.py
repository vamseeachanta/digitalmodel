#!/usr/bin/env python3
"""
ABOUTME: Data models for VIV analysis including tubular member properties,
current profiles, natural frequencies, and VIV susceptibility results.
"""

from dataclasses import dataclass, field
from typing import List, Dict, Optional, Tuple
from enum import Enum
import numpy as np

from digitalmodel.viv_lock_in_bands import (
    CF_LOCK_IN_VR_HIGH_MASS_RATIO,
    CF_LOCK_IN_VR_LOW_MASS_RATIO,
    IL_LOCK_IN_VR,
)


class BoundaryCondition(Enum):
    """Boundary conditions for beam vibration."""
    PINNED_PINNED = "pinned-pinned"
    FIXED_FIXED = "fixed-fixed"
    FIXED_PINNED = "fixed-pinned"
    FREE_FREE = "free-free"
    CANTILEVER = "cantilever"
    TENSION_CONTROLLED = "tension-controlled"  # For risers with tension


def canonical_boundary_condition(condition: object) -> Optional[BoundaryCondition]:
    """Resolve a VIV boundary enum by its exact value across model imports."""
    try:
        return BoundaryCondition(getattr(condition, "value", None))
    except ValueError:
        return None


class CurrentProfileType(Enum):
    """Types of current velocity profiles."""
    UNIFORM = "uniform"
    POWER_LAW = "power_law"
    LINEAR = "linear"
    CUSTOM = "custom"


class DesignCode(Enum):
    """Design codes for VIV assessment."""
    DNV_RP_C205 = "DNV-RP-C205"
    DNV_RP_F105 = "DNV-RP-F105"
    API_RP_2A = "API-RP-2A"
    ISO_13819_2 = "ISO-13819-2"


@dataclass
class MaterialProperties:
    """Material properties for VIV analysis."""
    youngs_modulus: float    # MPa
    density: float           # kg/m³
    poissons_ratio: float = 0.3
    name: str = "Steel"

    @property
    def youngs_modulus_pa(self) -> float:
        """Young's modulus in Pa for SI calculations."""
        if self.youngs_modulus > 1e8:
            return self.youngs_modulus
        return self.youngs_modulus * 1e6


class _DefaultEffectiveLengthFactor(float):
    """Keep a computed factor distinguishable from an explicit numeric override."""

    # A value marker also survives copying between the two model import paths.
    _viv_default_length_factor = True


@dataclass
class TubularMember:
    """Tubular member geometry and properties."""
    name: str
    length: float                    # meters
    outer_diameter: float            # meters
    wall_thickness: float            # meters
    material: MaterialProperties
    boundary_condition: BoundaryCondition = BoundaryCondition.PINNED_PINNED
    effective_length_factor: Optional[float] = None
    top_tension: Optional[float] = None  # N (for tension-controlled members like risers)

    def __post_init__(self) -> None:
        default_factor = (
            self.effective_length_factor is None
            or getattr(self.effective_length_factor, "_viv_default_length_factor", False) is True
        )
        if default_factor:
            self.effective_length_factor = _DefaultEffectiveLengthFactor(
                2.0 if canonical_boundary_condition(self.boundary_condition) == BoundaryCondition.CANTILEVER else 1.0
            )

    @property
    def inner_diameter(self) -> float:
        """Inner diameter (m)."""
        return self.outer_diameter - 2 * self.wall_thickness

    @property
    def cross_sectional_area(self) -> float:
        """Cross-sectional area (m²)."""
        return np.pi / 4 * (self.outer_diameter**2 - self.inner_diameter**2)

    @property
    def second_moment_of_area(self) -> float:
        """Second moment of area I (m⁴)."""
        return np.pi / 64 * (self.outer_diameter**4 - self.inner_diameter**4)

    @property
    def mass_per_length(self) -> float:
        """Mass per unit length (kg/m)."""
        return self.cross_sectional_area * self.material.density


@dataclass
class FluidProperties:
    """Fluid properties for added mass calculation."""
    density: float = 1025.0           # kg/m³ (seawater)
    kinematic_viscosity: float = 1.19e-6  # m²/s
    added_mass_coefficient: float = 1.0   # Ca (typically 1.0 for circular cylinder)
    name: str = "Seawater"


def _require_valid_speeds(values) -> None:
    values = np.asarray(values, dtype=float)
    if not np.all(np.isfinite(values)) or np.any(values < 0):
        raise ValueError("Current profile velocities must be finite and nonnegative")


@dataclass
class CurrentProfile:
    """Current velocity profile with depth."""
    profile_type: CurrentProfileType
    surface_velocity: float          # m/s
    reference_depth: float = 0.0     # m (surface)

    # For power law: V(z) = V_surface * (z / z_ref)^exponent for z > 0 and
    # V(0) = V_surface; z_ref = reference_depth, or 1 m when it is 0.
    power_exponent: float = 0.143    # Typical 1/7th power law

    # For linear: V(z) = V_surface + gradient * z
    velocity_gradient: float = 0.0   # (m/s) / m

    # For custom profile
    depths: Optional[List[float]] = None       # m (positive down)
    velocities: Optional[List[float]] = None   # m/s

    def power_law_reference_depth(self) -> float:
        """Depth z_ref at which the power law returns ``surface_velocity`` (m).

        A positive ``reference_depth`` is used as given, so V(z_ref) = V_surface
        (#4274 item 20). The default 0.0 keeps the earlier convention z_ref = 1 m.
        """
        z_ref = self.reference_depth
        if not np.isfinite(z_ref) or z_ref < 0:
            raise ValueError("reference_depth must be finite and nonnegative")
        return float(z_ref) if z_ref > 0 else 1.0

    def custom_points(self) -> Tuple[np.ndarray, np.ndarray]:
        """Return validated knots before interpolation can hide missing data."""
        if np.ma.is_masked(self.depths) or np.ma.is_masked(self.velocities):
            raise ValueError("Custom profile depths and velocities cannot be masked")
        if self.depths is None or self.velocities is None:
            raise ValueError("Custom profile requires depths and velocities")
        depths = np.asarray(self.depths, dtype=float)
        speeds = np.asarray(self.velocities, dtype=float)
        if depths.ndim != 1 or depths.shape != speeds.shape or depths.size == 0:
            raise ValueError("Custom profile depths and velocities must be equal-length 1-D lists")
        if not np.all(np.isfinite(depths)) or np.any(np.diff(depths) <= 0):
            raise ValueError("Custom profile depths must be finite and strictly increasing")
        _require_valid_speeds(speeds)
        return depths, speeds

    def velocity_at_depth(self, depth: float) -> float:
        """
        Calculate current velocity at given depth.

        Args:
            depth: Depth below surface (m, positive down)

        Returns:
            Current velocity (m/s)
        """
        if self.profile_type == CurrentProfileType.UNIFORM:
            return self.surface_velocity

        elif self.profile_type == CurrentProfileType.POWER_LAW:
            if depth <= 0:
                return self.surface_velocity
            return self.surface_velocity * (depth / self.power_law_reference_depth()) ** self.power_exponent

        elif self.profile_type == CurrentProfileType.LINEAR:
            return self.surface_velocity + self.velocity_gradient * depth

        elif self.profile_type == CurrentProfileType.CUSTOM:
            return np.interp(depth, *self.custom_points())

        else:
            raise ValueError(f"Unknown profile type: {self.profile_type}")


@dataclass
class NaturalFrequencyResult:
    """Results from natural frequency calculation."""
    member_name: str
    mode_number: int
    frequency: float             # Hz
    period: float                # seconds
    angular_frequency: float     # rad/s
    wavelength: float            # meters
    boundary_condition: str
    includes_added_mass: bool
    effective_mass_ratio: float  # (m + m_added) / m


@dataclass
class VortexSheddingResult:
    """Results from vortex shedding analysis."""
    diameter: float                   # m
    current_velocity: float           # m/s
    strouhal_number: float
    shedding_frequency: float         # Hz
    reynolds_number: float
    depth: Optional[float] = None     # m (if depth-specific)
    # A custom-profile knot off the uniform grid: it counts for the maximum
    # but not for the RMS, which keeps the uniform grid's spatial weighting.
    peak_only: bool = False


@dataclass
class ReducedVelocityResult:
    """Reduced velocity calculation results."""
    current_velocity: float           # m/s
    natural_frequency: float          # Hz
    diameter: float                   # m
    reduced_velocity: float           # V_r = V / (f_n * D)
    is_lock_in: bool                  # True if in lock-in range
    lock_in_margin: float             # Distance from lock-in range


@dataclass
class VIVScreeningResult:
    """VIV susceptibility screening results."""
    member_name: str
    natural_frequency: float          # Hz
    shedding_frequency: float         # Hz
    reduced_velocity: float
    is_susceptible: bool
    lock_in_status: str               # "safe", "marginal", "lock-in"
    safety_factor: float
    recommendation: str
    details: Dict = field(default_factory=dict)


@dataclass
class VIVFatigueResult:
    """VIV-induced fatigue damage results."""
    stress_range: float               # MPa
    frequency: float                  # Hz (VIV frequency)
    duration: float                   # seconds
    num_cycles: float
    fatigue_damage: float             # Miner's sum
    fatigue_life_years: float
    sn_curve: str
    citations: List[Dict] = field(default_factory=list)


# Pre-defined materials
STEEL_CARBON = MaterialProperties(
    youngs_modulus=207_000,
    density=7850.0,
    poissons_ratio=0.3,
    name="Carbon Steel"
)

STEEL_STAINLESS = MaterialProperties(
    youngs_modulus=193_000,
    density=8000.0,
    poissons_ratio=0.3,
    name="Stainless Steel"
)

TITANIUM = MaterialProperties(
    youngs_modulus=110_000,
    density=4500.0,
    poissons_ratio=0.34,
    name="Titanium"
)

# Material library
VIV_MATERIALS = {
    'steel': STEEL_CARBON,
    'steel_carbon': STEEL_CARBON,
    'steel_stainless': STEEL_STAINLESS,
    'stainless': STEEL_STAINLESS,
    'titanium': TITANIUM,
    'ti': TITANIUM,
}


def get_material(material_name: str) -> MaterialProperties:
    """
    Get material by name from library.

    Args:
        material_name: Material identifier

    Returns:
        MaterialProperties instance

    Raises:
        ValueError: If material not found
    """
    try:
        return VIV_MATERIALS[material_name.lower()]
    except KeyError as exc:
        raise ValueError(f"Unknown material: {material_name}") from exc


# VIV parameters from design codes

# Strouhal numbers for different cylinder types
STROUHAL_NUMBERS = {
    'smooth': 0.20,
    'rough': 0.21,
    'straked': 0.17,  # Average for straked cylinders
    'helical_strake': 0.16,
}

# Reduced velocity ranges for lock-in. The cross-flow and in-line bands are the shared
# definitions in ``digitalmodel.viv_lock_in_bands`` (#5287): cross-flow is the DNV-RP-C205
# (October 2010) Sec. 9.1.7 low mass ratio band, 3 to 16, for submerged members. The
# wind exposed band, 4 to 8, is ``cross_flow_high_mass_ratio``.
# The in-line band is the steady-current band of Sec. 9.6.3.2 (#5718). This module
# screens reduced velocity only: the clause's K_S <= 1.8 cutoff is not applied, and the
# Skop-Griffin Ks of ``riser.py`` is a different parameter, not comparable with 1.8.
LOCK_IN_RANGES = {
    'cross_flow': CF_LOCK_IN_VR_LOW_MASS_RATIO,                 # Cross-flow VIV, submerged
    'cross_flow_high_mass_ratio': CF_LOCK_IN_VR_HIGH_MASS_RATIO,  # Cross-flow VIV, wind exposed
    'in_line': IL_LOCK_IN_VR,                                    # In-line VIV
    'critical': (5.0, 7.0),         # Most critical range
}

# Added mass coefficients
ADDED_MASS_COEFFICIENTS = {
    'infinite_fluid': 1.0,
    'near_seabed_0.5D': 1.2,  # Gap/D = 0.5
    'near_seabed_0.1D': 2.0,  # Gap/D = 0.1
}
