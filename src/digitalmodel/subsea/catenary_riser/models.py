#!/usr/bin/env python3
# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""
ABOUTME: Data models for catenary riser analysis including simple catenary,
lazy wave configurations, buoyancy modules, and results per DNV-OS-F201 and API RP 1111.
"""

from copy import copy
from dataclasses import dataclass, field
from typing import Optional, List, Dict
from enum import Enum
from numbers import Real
import numpy as np


def _range(name, value, *, positive=False):
    """Validate finite geometric/property inputs; bounds are definitions."""
    if (isinstance(value, (bool, np.bool_)) or not isinstance(value, Real)
            or not np.isfinite(value) or (value <= 0 if positive else value < 0)):
        bound = "positive" if positive else "nonnegative"
        raise ValueError(f"{name} must be finite and {bound}")


def _coating(thickness, density, prefix="coating"):
    if thickness is not None:
        _range(f"{prefix}_thickness", thickness)
    if density is not None:
        _range(f"{prefix}_density", density)
    if thickness and density is None:
        raise ValueError(f"{prefix}_density is required with positive thickness")
    if density and not thickness:
        raise ValueError(f"{prefix}_thickness is required with positive density")


class RiserType(Enum):
    """Riser configuration types"""
    SIMPLE_CATENARY = "simple_catenary"
    LAZY_WAVE = "lazy_wave"
    STEEP_WAVE = "steep_wave"
    STEEP_S = "steep_s"
    PLIANT_WAVE = "pliant_wave"


class FluidType(Enum):
    """Internal fluid types"""
    EMPTY = "empty"
    AIR = "air"
    GAS = "gas"
    OIL = "oil"
    WATER = "water"
    MUD = "mud"


# ============================================================================
# Material and Fluid Properties
# ============================================================================

@dataclass
class MaterialProperties:
    """Material properties for riser pipe"""
    name: str
    youngs_modulus: float  # MPa
    poissons_ratio: float
    density: float  # kg/m³
    yield_strength: Optional[float] = None  # MPa
    ultimate_strength: Optional[float] = None  # MPa

    def __post_init__(self):
        _range("youngs_modulus", self.youngs_modulus, positive=True)
        _range("density", self.density, positive=True)
        # Isotropic elastic stability: positive shear and bulk moduli.
        if not np.isfinite(self.poissons_ratio) or not -1 < self.poissons_ratio < .5:
            raise ValueError("poissons_ratio must satisfy -1 < nu < 0.5")
        for name in ("yield_strength", "ultimate_strength"):
            if getattr(self, name) is not None:
                _range(name, getattr(self, name), positive=True)


@dataclass
class FluidProperties:
    """Fluid properties (internal or external)"""
    name: str
    density: float  # kg/m³
    kinematic_viscosity: Optional[float] = None  # m²/s
    bulk_modulus: Optional[float] = None  # MPa

    def __post_init__(self):
        _range("density", self.density)
        for name in ("kinematic_viscosity", "bulk_modulus"):
            if getattr(self, name) is not None:
                _range(name, getattr(self, name), positive=True)


# Standard materials
STEEL_API_5L_X65 = MaterialProperties(
    name="API 5L X65",
    youngs_modulus=207_000,
    poissons_ratio=0.3,
    density=7850,
    yield_strength=448,
    ultimate_strength=531
)

STEEL_API_5L_X70 = MaterialProperties(
    name="API 5L X70",
    youngs_modulus=207_000,
    poissons_ratio=0.3,
    density=7850,
    yield_strength=483,
    ultimate_strength=565
)

# Standard fluids
SEAWATER = FluidProperties(
    name="Seawater",
    density=1025,
    kinematic_viscosity=1.35e-6
)

PRODUCTION_OIL = FluidProperties(
    name="Production Oil",
    density=850,
    kinematic_viscosity=5e-6
)

DRILLING_MUD = FluidProperties(
    name="Drilling Mud",
    density=1200,
    kinematic_viscosity=3e-5
)

AIR = FluidProperties(
    name="Air",
    density=1.225,
    kinematic_viscosity=1.5e-5
)


# ============================================================================
# Riser Configuration
# ============================================================================

@dataclass
class RiserConfiguration:
    """Complete riser configuration including geometry and materials"""
    name: str
    outer_diameter: float  # m
    wall_thickness: float  # m
    length: float  # m
    material: MaterialProperties
    internal_fluid: FluidProperties
    external_fluid: FluidProperties = field(default_factory=lambda: SEAWATER)

    # Optional coating
    coating_thickness: Optional[float] = None  # m
    coating_density: Optional[float] = None  # kg/m³

    # Top connection
    top_tension_applied: Optional[float] = None  # N
    top_angle: Optional[float] = None  # degrees from vertical

    # Touchdown point
    water_depth: Optional[float] = None  # m
    horizontal_offset: Optional[float] = None  # m

    # Compatibility input from engineering-basis.md E4, assumed rather than a
    # site acceleration. Supply the acceleration appropriate to the calculation.
    gravity: float = 9.81  # m/s²

    def __post_init__(self):
        # Presets are mutable. Keep edits local to this configuration.
        self.material = copy(self.material)
        self.internal_fluid = copy(self.internal_fluid)
        self.external_fluid = copy(self.external_fluid)
        for name in ("outer_diameter", "wall_thickness", "length", "gravity"):
            _range(name, getattr(self, name), positive=True)
        if 2 * self.wall_thickness >= self.outer_diameter:
            raise ValueError("wall_thickness must be less than outer_diameter/2")
        _coating(self.coating_thickness, self.coating_density)
        for name in ("water_depth", "horizontal_offset", "top_tension_applied"):
            if getattr(self, name) is not None:
                _range(name, getattr(self, name), positive=True)
        if self.top_angle is not None and (
            not np.isfinite(self.top_angle) or not 0 < self.top_angle < 90
        ):
            raise ValueError("top_angle must be between 0 and 90 degrees from vertical")

    @property
    def inner_diameter(self) -> float:
        """Inner diameter of pipe (m)"""
        return self.outer_diameter - 2 * self.wall_thickness

    @property
    def pipe_cross_section(self) -> float:
        """Pipe wall cross-sectional area (m²)"""
        return np.pi / 4 * (self.outer_diameter**2 - self.inner_diameter**2)

    @property
    def internal_area(self) -> float:
        """Internal flow area (m²)"""
        return np.pi / 4 * self.inner_diameter**2

    @property
    def external_area(self) -> float:
        """External area including coating (m²)"""
        if self.coating_thickness:
            D_coat = self.outer_diameter + 2 * self.coating_thickness
            return np.pi / 4 * D_coat**2
        return np.pi / 4 * self.outer_diameter**2

    @property
    def displaced_volume_per_length(self) -> float:
        """Volume displaced per unit length (m³/m)"""
        return self.external_area

    @property
    def steel_weight_per_length(self) -> float:
        """Steel weight per unit length in air (N/m)"""
        return self.pipe_cross_section * self.material.density * self.gravity

    @property
    def coating_weight_per_length(self) -> float:
        """Coating weight per unit length in air (N/m)"""
        if self.coating_thickness and self.coating_density:
            D_outer = self.outer_diameter
            D_coat = self.outer_diameter + 2 * self.coating_thickness
            A_coat = np.pi / 4 * (D_coat**2 - D_outer**2)
            return A_coat * self.coating_density * self.gravity
        return 0.0

    @property
    def contents_weight_per_length(self) -> float:
        """Contents weight per unit length (N/m)"""
        return self.internal_area * self.internal_fluid.density * self.gravity

    @property
    def buoyancy_per_length(self) -> float:
        """Buoyancy force per unit length (N/m)"""
        return self.displaced_volume_per_length * self.external_fluid.density * self.gravity

    @property
    def effective_weight_per_length(self) -> float:
        """
        Effective weight per unit length in water (N/m)

        w_eff = w_steel + w_coating + w_contents - w_buoyancy

        Positive = sink, Negative = float
        """
        return (
            self.steel_weight_per_length +
            self.coating_weight_per_length +
            self.contents_weight_per_length -
            self.buoyancy_per_length
        )


# ============================================================================
# Buoyancy Modules
# ============================================================================

@dataclass
class BuoyancyModule:
    """Buoyancy module configuration for lazy wave risers"""
    name: str
    length: float  # m
    outer_diameter: float  # m
    buoyancy_material_density: float  # kg/m³ (syntactic foam, air-filled, etc.)

    # Location on riser
    start_length: float  # m from bottom

    # Optional coating over buoyancy
    outer_coating_thickness: Optional[float] = None  # m
    outer_coating_density: Optional[float] = None  # kg/m³

    def __post_init__(self):
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("module name must be a nonempty string")
        for name in ("length", "outer_diameter"):
            _range(name, getattr(self, name), positive=True)
        for name in ("buoyancy_material_density", "start_length"):
            _range(name, getattr(self, name))
        _coating(self.outer_coating_thickness, self.outer_coating_density, "outer_coating")

    def buoyancy_force_per_length(
        self, external_fluid: FluidProperties, riser_outer_diameter: float,
        gravity: float = 9.81,
    ) -> float:
        """
        Net buoyancy force per unit length (N/m).

        Returns a negative value for upward (buoyant) force.
        When added to riser weight, this reduces the effective weight.

        Sign convention:
        - Negative = upward force (buoyancy exceeds module weight)
        - Positive = downward force (module weight exceeds buoyancy)
        """
        # Governing annular Archimedes balance: engineering-basis.md E4.
        # Default acceleration is the compatibility assumption documented there.
        _range("gravity", gravity, positive=True)
        # The required inner diameter includes the riser coating; its displaced
        # area is already included in the bare riser effective weight.
        _range("riser_outer_diameter", riser_outer_diameter, positive=True)
        if not (np.isfinite(self.outer_diameter) and riser_outer_diameter < self.outer_diameter):
            raise ValueError("module diameter must exceed the positive coated riser diameter")
        # Volume displaced
        if self.outer_coating_thickness:
            D_outer = self.outer_diameter + 2 * self.outer_coating_thickness
        else:
            D_outer = self.outer_diameter

        V_displaced = np.pi / 4 * (D_outer**2 - riser_outer_diameter**2)

        # Weight of buoyancy material
        V_buoy = np.pi / 4 * (self.outer_diameter**2 - riser_outer_diameter**2)
        w_buoy = V_buoy * self.buoyancy_material_density * gravity

        # Weight of outer coating
        if self.outer_coating_thickness and self.outer_coating_density:
            V_coat = np.pi / 4 * (D_outer**2 - self.outer_diameter**2)
            w_coat = V_coat * self.outer_coating_density * gravity
        else:
            w_coat = 0.0

        # Buoyancy force (upward)
        w_displaced = V_displaced * external_fluid.density * gravity

        # Net force: module weight minus buoyancy
        # Negative when buoyancy exceeds weight (upward force)
        return w_buoy + w_coat - w_displaced


# ============================================================================
# Lazy Wave Configuration
# ============================================================================

@dataclass
class LazyWaveConfiguration:
    """Complete lazy wave riser configuration"""
    riser: RiserConfiguration
    buoyancy_modules: List[BuoyancyModule]

    # Target geometry
    target_sag_bend_depth: Optional[float] = None  # m below surface
    target_hog_bend_depth: Optional[float] = None  # m below surface
    target_arch_height: Optional[float] = None  # m

    # Constraints
    max_top_tension: Optional[float] = None  # N
    min_touchdown_tension: Optional[float] = None  # N
    max_angle_at_hang_off: Optional[float] = None  # degrees from vertical

    def __post_init__(self):
        names = [m.name for m in self.buoyancy_modules]
        if len(names) != len(set(names)):
            raise ValueError("duplicate buoyancy module names")
        if "bare_riser" in names:
            raise ValueError("bare_riser is a reserved module name")
        end = 0.0
        for module in sorted(self.buoyancy_modules, key=lambda m: m.start_length):
            if module.start_length < end:
                raise ValueError("buoyancy module intervals overlap")
            end = module.start_length + module.length
            if end > self.riser.length:
                raise ValueError("buoyancy module exceeds riser length")
            coated = self.riser.outer_diameter + 2 * (self.riser.coating_thickness or 0)
            if module.outer_diameter <= coated:
                raise ValueError("module outer_diameter must exceed coated riser diameter")

    def total_buoyancy_length(self) -> float:
        """Total length of buoyancy modules (m)"""
        return sum(m.length for m in self.buoyancy_modules)

    def get_effective_weight_profile(self) -> Dict[str, float]:
        """Get effective weight at different riser sections (N/m)"""
        profile = {}

        # Bare riser sections
        bare_weight = self.riser.effective_weight_per_length

        # For each buoyancy module, calculate net effect
        for module in self.buoyancy_modules:
            # Buoyancy adds upward force
            buoy_force = module.buoyancy_force_per_length(
                self.riser.external_fluid,
                self.riser.outer_diameter + 2 * (self.riser.coating_thickness or 0.0),
                gravity=self.riser.gravity,
            )
            # Net weight in buoyancy section
            section_weight = bare_weight + buoy_force  # buoy_force is negative (upward)

            profile[module.name] = section_weight

        profile['bare_riser'] = bare_weight

        return profile


# ============================================================================
# Results
# ============================================================================

@dataclass
class CatenaryRiserResult:
    """Results from simple catenary riser analysis"""
    # Configuration
    riser_name: str
    water_depth: float  # m
    horizontal_offset: float  # m

    # Catenary parameters
    horizontal_tension: float  # N
    catenary_parameter: float  # m
    effective_weight: float  # N/m

    # Geometry
    arc_length: float  # m (suspended length)
    grounded_length: float  # m (on seabed)

    # Forces
    top_tension: float  # N
    touchdown_tension: float  # N

    # Angles
    top_angle: float  # degrees from vertical
    touchdown_angle: float  # degrees from horizontal

    # Maximum values
    max_tension: float  # N
    max_curvature: Optional[float] = None  # 1/m

    # True only for a solved span that fits the available length.
    converged: bool = False

    # Utilization
    tension_utilization: Optional[float] = None  # fraction of capacity


@dataclass
class LazyWaveResult:
    """At the hog bend V=0, so tension is a local minimum for constant H."""
    # Configuration
    configuration_name: str

    # Geometry
    total_length: float  # m
    suspended_length: float  # m
    grounded_length: float  # m

    # Lazy wave geometry
    sag_bend_depth: float  # m below surface
    hog_bend_depth: float  # m below surface
    arch_height: float  # m (vertical distance sag to hog)

    # Forces
    top_tension: float  # N
    tension_at_sag_bend: float  # N (minimum tension point)
    tension_at_hog_bend: float  # N (local minimum)
    touchdown_tension: float  # N

    # Angles
    top_angle: float  # degrees from vertical
    angle_at_sag_bend: float  # degrees
    angle_at_hog_bend: float  # degrees

    # Buoyancy effectiveness
    buoyancy_utilization: float  # fraction
    effective_arch_stiffness: Optional[float] = None

    # Safety margins
    top_tension_margin: Optional[float] = None  # vs. capacity
    compression_margin: Optional[float] = None  # vs. buckling

    # Optimization metrics
    is_optimized: bool = False
    optimization_iterations: Optional[int] = None


@dataclass
class EffectiveWeightResult:
    """Detailed effective weight calculation results"""
    # Component weights (N/m)
    steel_weight: float
    coating_weight: float
    contents_weight: float
    buoyancy: float

    # Net effective weight
    effective_weight: float  # Positive = sink, Negative = float

    # Breakdown (for reporting)
    total_dry_weight: float
    total_submerged_weight: float

    # With buoyancy modules (if applicable)
    buoyancy_module_force: Optional[float] = None  # N/m in buoyancy section
    effective_weight_with_buoyancy: Optional[float] = None

    def to_dict(self) -> Dict[str, float]:
        """Export to dictionary"""
        data = {
            'steel_weight_N_per_m': self.steel_weight,
            'coating_weight_N_per_m': self.coating_weight,
            'contents_weight_N_per_m': self.contents_weight,
            'buoyancy_N_per_m': self.buoyancy,
            'effective_weight_N_per_m': self.effective_weight,
            'total_dry_weight_N_per_m': self.total_dry_weight,
            'total_submerged_weight_N_per_m': self.total_submerged_weight,
        }
        if self.buoyancy_module_force is not None:
            data['buoyancy_module_force_N_per_m'] = self.buoyancy_module_force
        if self.effective_weight_with_buoyancy is not None:
            data['effective_weight_with_buoyancy_N_per_m'] = self.effective_weight_with_buoyancy
        return data


# ============================================================================
# Helper Functions
# ============================================================================

def get_material(name: str) -> MaterialProperties:
    """Get material by name"""
    materials = {
        'x65': STEEL_API_5L_X65,
        'api5l_x65': STEEL_API_5L_X65,
        'x70': STEEL_API_5L_X70,
        'api5l_x70': STEEL_API_5L_X70,
    }

    key = name.lower().replace(' ', '_').replace('-', '_')
    if key not in materials:
        raise ValueError(f"Unknown material: {name}. Available: {list(materials.keys())}")

    return materials[key]


def get_fluid(name: str) -> FluidProperties:
    """Get fluid by name"""
    fluids = {
        'seawater': SEAWATER,
        'water': SEAWATER,
        'oil': PRODUCTION_OIL,
        'mud': DRILLING_MUD,
        'air': AIR,
        'empty': AIR,
    }

    key = name.lower().replace(' ', '_').replace('-', '_')
    if key not in fluids:
        raise ValueError(f"Unknown fluid: {name}. Available: {list(fluids.keys())}")

    return fluids[key]


# Material library
RISER_MATERIALS = {
    'API 5L X65': STEEL_API_5L_X65,
    'API 5L X70': STEEL_API_5L_X70,
}

# Fluid library
FLUIDS = {
    'Seawater': SEAWATER,
    'Production Oil': PRODUCTION_OIL,
    'Drilling Mud': DRILLING_MUD,
    'Air': AIR,
}
