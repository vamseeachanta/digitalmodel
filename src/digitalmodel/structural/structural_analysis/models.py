"""
Data Models for Structural Analysis

Defines data structures for stress states, material properties,
geometry, and analysis results.

Material grades follow IACS UR W11 (marine hull steels: Grade A / AH36 / EH40)
and EN 10025-2 (structural steels: S275 / S355) and EN 10025-3 (S420N, up to 16 mm).
"""

import math
from dataclasses import dataclass
from typing import Dict, Tuple
import numpy as np

from digitalmodel.common import validate as _v


@dataclass
class StressState:
    """Complete stress state at a point."""
    sigma_x: float = 0.0    # Normal stress in x direction (MPa)
    sigma_y: float = 0.0    # Normal stress in y direction (MPa)
    sigma_z: float = 0.0    # Normal stress in z direction (MPa)
    tau_xy: float = 0.0     # Shear stress xy (MPa)
    tau_xz: float = 0.0     # Shear stress xz (MPa)
    tau_yz: float = 0.0     # Shear stress yz (MPa)

    def __post_init__(self):
        for name in ("sigma_x", "sigma_y", "sigma_z", "tau_xy", "tau_xz", "tau_yz"):
            setattr(self, name, _v.finite(name, getattr(self, name)))

    def von_mises(self) -> float:
        """Calculate Von Mises equivalent stress."""
        return np.sqrt(
            0.5 * (
                (self.sigma_x - self.sigma_y)**2 +
                (self.sigma_y - self.sigma_z)**2 +
                (self.sigma_z - self.sigma_x)**2 +
                6 * (self.tau_xy**2 + self.tau_xz**2 + self.tau_yz**2)
            )
        )

    def principal_stresses(self) -> Tuple[float, float, float]:
        """Calculate principal stresses."""
        # Build stress tensor
        tensor = np.array([
            [self.sigma_x, self.tau_xy, self.tau_xz],
            [self.tau_xy, self.sigma_y, self.tau_yz],
            [self.tau_xz, self.tau_yz, self.sigma_z]
        ])

        # Eigenvalues are principal stresses
        eigenvalues = np.linalg.eigvalsh(tensor)
        return tuple(sorted(eigenvalues, reverse=True))

    def max_shear(self) -> float:
        """Calculate maximum shear stress."""
        s1, s2, s3 = self.principal_stresses()
        return (s1 - s3) / 2


@dataclass
class MaterialProperties:
    """Material properties for structural analysis."""
    yield_strength: float     # MPa
    ultimate_strength: float  # MPa
    youngs_modulus: float     # MPa
    poissons_ratio: float
    density: float            # kg/m³
    name: str = "Steel"

    def __post_init__(self) -> None:
        # #5364: a NaN or negative property gave a buckling result.
        for field_name in ("yield_strength", "ultimate_strength", "youngs_modulus", "density"):
            value = getattr(self, field_name)
            if not math.isfinite(value) or value <= 0:
                raise ValueError(f"{field_name} must be finite and > 0, got {value}")
        if not math.isfinite(self.poissons_ratio) or not -1.0 < self.poissons_ratio <= 0.5:
            raise ValueError(f"poissons_ratio must be in (-1, 0.5], got {self.poissons_ratio}")


# Common structural steels
STEEL_S275 = MaterialProperties(
    yield_strength=275,
    ultimate_strength=430,
    youngs_modulus=210000,
    poissons_ratio=0.3,
    density=7850,
    name="S275"
)

STEEL_S355 = MaterialProperties(
    yield_strength=355,
    ultimate_strength=510,
    youngs_modulus=210000,
    poissons_ratio=0.3,
    density=7850,
    name="S355"
)

STEEL_S420 = MaterialProperties(
    yield_strength=420,
    ultimate_strength=520,
    youngs_modulus=210000,
    poissons_ratio=0.3,
    density=7850,
    name="S420N (EN 10025-3, t <= 16 mm)"
)


# ---------------------------------------------------------------------------
# Marine / shipbuilding hull-plate steels (IACS UR W11 unified grades).
#
# These are the "standard sheet materials used for ships". The trailing number
# is the strength level; the leading letter (A/D/E/F) denotes notch-toughness
# (Charpy) test temperature, not strength, so toughness grade does not change
# the buckling properties used here. Young's modulus for classification-society
# work is 206 GPa (slightly below the 210 GPa used for structural S-grades).
#   - Grade A : normal-strength hull steel (235 MPa min yield)
#   - AH36    : higher-strength hull steel (355 MPa min yield) — most common
#   - EH40    : higher-strength hull steel (390 MPa min yield), -40 degC toughness
# Ultimate strengths are the lower bounds of the IACS tensile bands.
# ---------------------------------------------------------------------------
STEEL_GRADE_A = MaterialProperties(
    yield_strength=235,
    ultimate_strength=400,
    youngs_modulus=206000,
    poissons_ratio=0.3,
    density=7850,
    name="Grade A (NV-NS)",
)

STEEL_AH36 = MaterialProperties(
    yield_strength=355,
    ultimate_strength=490,
    youngs_modulus=206000,
    poissons_ratio=0.3,
    density=7850,
    name="AH36 (NV-A36)",
)

STEEL_EH40 = MaterialProperties(
    yield_strength=390,
    ultimate_strength=510,
    youngs_modulus=206000,
    poissons_ratio=0.3,
    density=7850,
    name="EH40 (NV-E40)",
)

# Lookup for parametric studies: classification-society grade name -> properties.
MARINE_GRADES: Dict[str, MaterialProperties] = {
    "Grade A": STEEL_GRADE_A,
    "AH36": STEEL_AH36,
    "EH40": STEEL_EH40,
}


@dataclass
class PlateGeometry:
    """Plate geometry for buckling analysis."""
    length: float       # a (mm)
    width: float        # b (mm)
    thickness: float    # t (mm)

    def __post_init__(self) -> None:
        # Real, finite and > 0 mm; bool, None, text and complex are refused (#6739).
        for field_name in ("length", "width", "thickness"):
            value = _v.positive(f"plate {field_name} (mm)", getattr(self, field_name))
            setattr(self, field_name, value)


@dataclass
class BucklingResult:
    """Results from buckling analysis."""
    critical_stress: float    # MPa
    applied_stress: float     # MPa
    utilization: float
    safety_factor: float
    mode: str
    passes: bool
    code_reference: str = ""   # governing code (set per buckling mode)
    # Applied inputs the check accepted but did not evaluate, e.g. ("sigma_y",);
    # utilization and passes then cover only the evaluated inputs (#6739).
    not_evaluated: Tuple[str, ...] = ()


@dataclass
class CapacityResult:
    """Results from capacity check."""
    capacity: float
    demand: float
    utilization: float
    governing_mode: str
    passes: bool
    details: Dict
    code_reference: str = ""   # governing code, e.g. "EN 1993-1-1 (2005)"
