"""Data models for subsea structure installation analysis.

Defines the core data structures for installation engineering:
structures, vessels, crane configurations, installation cases, and results.

References:
    DNV-RP-H103 (2011) -- Modelling and Analysis of Marine Operations
    DNV-ST-N001 (2021) -- Marine Operations and Marine Warranty
"""
from __future__ import annotations

import math

import numpy as np
from dataclasses import dataclass, field
from enum import Enum
from typing import NamedTuple

from digitalmodel.common.validate import non_negative, positive


class InstallationPhase(Enum):
    """Phases of a subsea structure installation."""

    LIFT_OFF = "lift_off"
    IN_AIR = "in_air"
    SPLASH_ZONE = "splash_zone"
    LOWERING = "lowering"
    LANDING = "landing"


class GoNoGoState(Enum):
    """Decision state for installation operations."""

    GO = "go"
    NO_GO = "no_go"
    MARGINAL = "marginal"


@dataclass
class Structure:
    """Subsea structure being installed.

    Attributes
    ----------
    name : str
        Structure identifier.
    length_m : float
        Overall length [m].
    width_m : float
        Overall width [m].
    height_m : float
        Overall height [m].
    mass_air_kg : float
        Mass in air [kg].
    cog_m : tuple[float, float, float]
        Centre of gravity (x, y, z) in structure local frame [m].
    C_s : float
        Slamming coefficient per DNV-RP-H103 §4.3.4. Default 5.0 for flat bottom.
    C_D : float
        Drag coefficient for lowering. Default 2.0 (bluff body).
    C_a : float
        Added mass coefficient for submerged phase. Default 1.0 (box-like).
    A_projected_m2 : float | None
        Projected area for slamming [m2]. Defaults to length * width.
    displaced_volume_m3 : float | None
        Displaced (steel and buoyancy) volume for buoyancy [m3]. Give it for an
        open or flooded frame, whose bounding box overstates buoyancy. When
        None, ``submerged_weight_N`` uses length * width * height.
    """

    name: str
    length_m: float
    width_m: float
    height_m: float
    mass_air_kg: float
    cog_m: tuple[float, float, float] = (0.0, 0.0, 0.0)
    C_s: float = 5.0
    C_D: float = 2.0
    C_a: float = 1.0
    A_projected_m2: float | None = None
    displaced_volume_m3: float | None = None

    def __post_init__(self):
        """Compute projected area if not explicitly provided."""
        if self.A_projected_m2 is None:
            self.A_projected_m2 = self.length_m * self.width_m

    @property
    def weight_air_N(self) -> float:
        """Weight in air [N]."""
        return self.mass_air_kg * 9.80665

    def submerged_weight_N(self, rho_w: float = 1025.0) -> float:
        """Net submerged weight [N]: weight in air minus rho_w * g * volume.

        The volume is ``displaced_volume_m3`` when given, else the bounding
        box length * width * height. Accepted domain: ``rho_w``,
        ``mass_air_kg``, ``length_m``, ``width_m``, ``height_m`` and a given
        ``displaced_volume_m3`` are finite real scalars greater than zero
        (Python or NumPy). Booleans, NaN, infinity, None, text, complex,
        datetime, timedelta and masked values raise TypeError or ValueError.
        """
        rho = positive("rho_w", rho_w)
        mass = positive("mass_air_kg", self.mass_air_kg)
        return mass * 9.80665 - rho * 9.80665 * self.checked_volume_m3()

    def checked_volume_m3(self) -> float:
        """Displaced volume [m3]: ``displaced_volume_m3``, else the bounding box.

        Accepted domain: ``length_m``, ``width_m``, ``height_m`` and a given
        ``displaced_volume_m3`` are finite real scalars greater than zero
        (Python or NumPy), and the volume is not above length * width *
        height. Booleans, NaN, infinity, None, text, complex, datetime,
        timedelta and masked values raise TypeError or ValueError.
        """
        box = (
            positive("length_m", self.length_m)
            * positive("width_m", self.width_m)
            * positive("height_m", self.height_m)
        )
        volume = (
            box
            if self.displaced_volume_m3 is None
            else positive("displaced_volume_m3", self.displaced_volume_m3)
        )
        if volume > box and not math.isclose(volume, box, rel_tol=1e-14):
            raise ValueError("displaced_volume_m3 exceeds the bounding box")
        return volume


@dataclass
class CraneTipConfig:
    """Crane tip position relative to vessel CoG.

    The geometric transfer function uses this position vector to convert
    vessel RAOs at CoG to crane tip motions.

    Attributes
    ----------
    x_m : float
        Longitudinal offset from vessel CoG [m]. Positive forward.
    y_m : float
        Transverse offset from vessel CoG [m]. Positive port.
    z_m : float
        Vertical offset from vessel CoG [m]. Positive up.
    """

    x_m: float
    y_m: float
    z_m: float

    @property
    def position_vector(self) -> np.ndarray:
        """Return the 3D position vector as a NumPy array [x, y, z]."""
        return np.array([self.x_m, self.y_m, self.z_m])


@dataclass
class CraneCurve:
    """Crane load-radius curve.

    Attributes
    ----------
    radii_m : np.ndarray
        Operating radii [m].
    capacities_te : np.ndarray
        Corresponding lift capacities [te] at each radius.
    max_hook_load_te : float
        Maximum allowable hook load [te] for the operating radius.
    """

    radii_m: np.ndarray
    capacities_te: np.ndarray
    max_hook_load_te: float

    def capacity_at_radius(self, radius_m: float) -> float:
        """Interpolated crane capacity [te] at a given radius."""
        radius = non_negative("radius_m", radius_m)
        hook = positive("max_hook_load_te", self.max_hook_load_te)
        points = sorted(
            (non_negative("radius", r), non_negative("capacity", c))
            for r, c in zip(self.radii_m, self.capacities_te, strict=True)
        )
        if not points:
            raise ValueError("empty crane chart")
        radii, capacities = zip(*points)
        if len(set(radii)) != len(radii):
            raise ValueError("duplicate crane radii")
        # A lone zero-radius record carries only the headline load.
        if radii != (0.0,) and not radii[0] <= radius <= radii[-1]:
            raise ValueError("radius_m outside crane chart")
        return min(hook, float(np.interp(radius, radii, capacities)))


@dataclass
class Vessel:
    """Installation vessel with RAO library and crane data.

    Attributes
    ----------
    name : str
        Vessel identifier.
    rao_frequencies : np.ndarray
        RAO frequencies [rad/s], shape (n_freq,).
    rao_headings : np.ndarray
        RAO headings [deg], shape (n_hdg,).
    rao_data : dict[str, dict[str, np.ndarray]]
        RAO amplitudes and phases per DOF. Keys: surge, sway, heave, roll, pitch, yaw.
        Each value: {'amplitude': (n_freq, n_hdg), 'phase': (n_freq, n_hdg)}.
    crane_tip : CraneTipConfig
        Crane tip position relative to vessel CoG.
    crane_curve : CraneCurve | None
        Crane capacity curve.
    displacement_te : float
        Vessel displacement [te].
    """

    name: str
    rao_frequencies: np.ndarray
    rao_headings: np.ndarray
    rao_data: dict[str, dict[str, np.ndarray]]
    crane_tip: CraneTipConfig
    crane_curve: CraneCurve | None = None
    displacement_te: float = 0.0

    def has_complete_raos(self) -> bool:
        """Check whether all six DOF RAOs are present.

        Returns:
            True if surge, sway, heave, roll, pitch, and yaw keys
            are all present in ``rao_data``.
        """
        required = {"surge", "sway", "heave", "roll", "pitch", "yaw"}
        return required.issubset(self.rao_data.keys())


@dataclass
class InstallationCriteria:
    """Allowable limits for installation operations per DNV-ST-N001.

    Attributes
    ----------
    max_crane_tip_heave_m : float
        Maximum allowable single-amplitude crane tip heave [m].
    max_crane_tip_velocity_m_s : float
        Maximum allowable crane tip velocity [m/s].
    max_hook_load_factor : float
        Maximum dynamic amplification factor on hook load.
    max_tilt_deg : float
        Maximum allowable structure tilt during lowering [deg].
    alpha_operational : float
        DNV-ST-N001 alpha factor, in (0, 1]. The forecast Hs limit is
        alpha x the operational Hs limit, so alpha never raises the limit.
        A value above 1 or at most 0 raises ``ValueError``.
    """

    max_crane_tip_heave_m: float = 2.0
    max_crane_tip_velocity_m_s: float = 0.5
    max_hook_load_factor: float = 1.3
    max_tilt_deg: float = 3.0
    alpha_operational: float = 1.0

    def __post_init__(self) -> None:
        # Values of 1.0-1.5 were once documented here, and 1.5 raised a
        # 1.70 m Hs limit to 2.55 m. The DNV-ST-N001 alpha factor is at most
        # 1 and reduces the limit, as in marine_ops.batch_envelope (#6249).
        alpha = self.alpha_operational
        if not (math.isfinite(alpha) and 0.0 < alpha <= 1.0):
            raise ValueError(
                f"alpha_operational must be in (0, 1], got {alpha!r}"
            )


class OperabilityResult(NamedTuple):
    """Result of operability assessment for a vessel/structure pair.

    Attributes
    ----------
    hs_limit_m : float
        Maximum allowable significant wave height [m].
    tp_limits_s : np.ndarray
        Combined Hs limit [m] at each Tp in ``details['tp_range_s']``,
        after ``alpha_operational`` is applied (the name is historical).
    governing_criterion : str
        Which criterion governs: 'crane_tip_heave' or 'crane_tip_velocity'.
    operability_pct : float
        Percentage operability from scatter diagram (0–100).
    details : dict
        Intermediate calculation results for audit trail.
    """

    hs_limit_m: float
    tp_limits_s: np.ndarray
    governing_criterion: str
    operability_pct: float
    details: dict


@dataclass
class SplashZoneResult:
    """Results from splash zone assessment per DNV-RP-H103 §4.

    Attributes
    ----------
    slamming_force_N : float
        Slamming force at water entry [N].
    varying_buoyancy_N : float
        Peak varying buoyancy force in splash zone [N].
    total_hydrodynamic_force_N : float
        Combined slamming + varying buoyancy [N].
    min_crane_load_N : float
        Minimum hook load in splash zone (snap risk) [N].
    max_crane_load_N : float
        Maximum hook load in splash zone [N].
    daf : float
        Dynamic Amplification Factor.
    details : dict
        Intermediate values for audit trail.
    """

    slamming_force_N: float
    varying_buoyancy_N: float
    total_hydrodynamic_force_N: float
    min_crane_load_N: float
    max_crane_load_N: float
    daf: float
    details: dict


@dataclass
class InstallationCase:
    """Complete installation analysis case.

    Bundles a structure, vessel, criteria, and environmental conditions
    for a single assessment run.
    """

    structure: Structure
    vessel: Vessel
    criteria: InstallationCriteria
    wave_hs_m: float
    wave_tp_s: float
    wave_heading_deg: float = 0.0
    current_m_s: float = 0.0
    water_depth_m: float = 100.0
    rho_w_kg_m3: float = 1025.0
