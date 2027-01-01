#!/usr/bin/env python3
"""
Diffraction Report Data Models

ABOUTME: Pydantic data models and constants for diffraction report data.
Extracted from report_generator.py as part of WRK-591 God Object split.

No imports from other report_* modules — this is the leaf dependency.
The models inherit the shared ``ReportDataModel`` marker base from the
reusable ``digitalmodel.reporting`` block library (#1018); this is a marker
only and does not change validation or serialization behaviour.
"""

from __future__ import annotations

import math
from datetime import datetime
from functools import partial
from typing import Annotated, Any, Dict, List, Optional

from pydantic import BeforeValidator, Field, StrictFloat, model_validator

from digitalmodel.common.validate import finite, positive
from digitalmodel.reporting import ReportDataModel

DOF_NAMES = ["surge", "sway", "heave", "roll", "pitch", "yaw"]
DOF_UNITS = ["m/m", "m/m", "m/m", "deg/m", "deg/m", "deg/m"]
LOAD_RAO_UNITS = ["N/m", "N/m", "N/m", "N.m/m", "N.m/m", "N.m/m"]


class HydrostaticData(ReportDataModel):
    """Hydrostatic properties extracted from OrcaWave."""

    volume: float = Field(description="Displaced volume (m^3)")
    mass: float = Field(description="Vessel mass (kg or te depending on units)")
    centre_of_buoyancy: List[float] = Field(description="CoB [x, y, z]")
    centre_of_mass: List[float] = Field(description="CoM [x, y, z]")
    waterplane_area: float = Field(description="Waterplane area Awp (m^2)")
    Lxx: Optional[float] = Field(None, description="Waterplane moment of inertia Ixx")
    Lyy: Optional[float] = Field(None, description="Waterplane moment of inertia Iyy")
    Lxy: Optional[float] = Field(None, description="Waterplane product of inertia Ixy")
    centre_of_floatation: Optional[List[float]] = Field(None, description="CoF [x, y]")
    restoring_matrix: List[List[float]] = Field(
        description="6x6 hydrostatic stiffness matrix C"
    )
    inertia_matrix: Optional[List[List[float]]] = Field(
        None, description="6x6 inertia matrix, unavailable in numeric bundles"
    )

    class Config:
        arbitrary_types_allowed = True


def validate_roll_sample(value: object, *, damping: bool = False) -> Optional[float]:
    """Keep finite real percentages or positive seconds and rad/s at their row."""
    try:
        if damping:
            return finite("roll damping percent", value)
        return positive("roll period or angular frequency", value)
    except (TypeError, ValueError):
        # A supplied invalid percentage must not look like an omitted peak.
        return math.nan if damping else None


# Validate each sample before float coercion, preserving its damping index.
_RollCoordinate = Annotated[Optional[float], BeforeValidator(validate_roll_sample)]
_RollPercent = Annotated[
    float, BeforeValidator(partial(validate_roll_sample, damping=True))
]


class RollDampingData(ReportDataModel):
    """Roll critical damping analysis data."""

    frequencies_rad_s: List[_RollCoordinate]
    periods_s: List[_RollCoordinate]
    roll_damping_percent_critical: List[_RollPercent] = Field(
        description="B_44 as % of critical damping vs frequency"
    )
    B_44: List[float] = Field(description="Roll radiation damping vs frequency")
    A_44: List[float] = Field(description="Roll added mass vs frequency")
    C_44: float = Field(description="Hydrostatic restoring C(4,4)")
    I_44: float = Field(description="Roll moment of inertia I(4,4)")
    peak_roll_rao_period: _RollCoordinate = Field(
        None, description="Period of peak roll RAO (s)"
    )
    zeta_at_peak: Optional[_RollPercent] = Field(
        None, description="Critical damping ratio at peak roll RAO period"
    )

    @property
    def peak_index(self) -> Optional[int]:
        """Require one positive, finite peak pair with omega * T = 2*pi."""
        # model_copy(update=...) can bypass the field validators.
        peak = validate_roll_sample(self.peak_roll_rao_period)
        if peak is None or len(self.periods_s) != len(self.frequencies_rad_s):
            return None
        match = None
        for index, (sample, omega) in enumerate(zip(self.periods_s, self.frequencies_rad_s)):
            period = validate_roll_sample(sample)
            frequency = validate_roll_sample(omega)
            if period is not None and frequency is not None:
                if not math.isclose(period * frequency, math.tau):
                    return None
            at_period = period is not None and math.isclose(period, peak)
            at_frequency = frequency is not None and math.isclose(frequency * peak, math.tau)
            if at_period != at_frequency or (at_period and match is not None):
                return None
            if at_period:
                match = index
        return match

    @property
    def peak_damping(self) -> Optional[float]:
        """Use a finite supplied percentage or a uniquely aligned finite sample."""
        value = self.zeta_at_peak
        if value is None:
            index = self.peak_index
            samples = self.roll_damping_percent_critical
            if index is None or len(samples) != len(self.periods_s):
                return None
            value = samples[index]
        try:
            return finite("peak roll damping percent", value)
        except (TypeError, ValueError):
            return None

    class Config:
        arbitrary_types_allowed = True


class LoadRAOData(ReportDataModel):
    """Wave excitation force/moment (load RAOs) from diffraction."""

    method: str = Field(description="Calculation method: diffraction or haskind")
    frequencies_rad_s: List[float]
    periods_s: List[float]
    headings_deg: List[float]
    amplitude: Dict[str, List[List[float]]] = Field(
        description="Per-DOF amplitude [nfreq x nheading]"
    )
    phase_deg: Dict[str, List[List[float]]] = Field(
        description="Per-DOF phase in degrees [nfreq x nheading]"
    )

    class Config:
        arbitrary_types_allowed = True


class MeshQualityData(ReportDataModel):
    """Panel mesh quality summary."""

    panel_count: int = Field(gt=0)
    mean_area: StrictFloat = Field(gt=0, allow_inf_nan=False)
    min_area: StrictFloat = Field(gt=0, allow_inf_nan=False)
    max_area: StrictFloat = Field(gt=0, allow_inf_nan=False)
    area_ratio: float = Field(description="max_area / min_area")
    vertex_count: Optional[int] = None

    @model_validator(mode="after")
    def derive_area_ratio(self) -> "MeshQualityData":
        if self.min_area > self.max_area:
            raise ValueError("min_area exceeds max_area")
        self.area_ratio = self.max_area / self.min_area
        return self

    class Config:
        arbitrary_types_allowed = True


class DiffractionReportData(ReportDataModel):
    """Complete data model for a standardized diffraction report."""

    schema_version: str = "1.0"
    vessel_name: str
    report_date: str = Field(
        default_factory=lambda: datetime.now().strftime("%Y-%m-%d %H:%M:%S")
    )
    report_title: Optional[str] = None
    report_subtitle: Optional[str] = None

    # Hydrostatics
    hydrostatics: Optional[HydrostaticData] = None

    # Roll critical damping
    roll_damping: Optional[RollDampingData] = None

    # Load RAOs (wave excitation)
    load_raos: Optional[LoadRAOData] = None

    # Mesh quality
    mesh_quality: Optional[MeshQualityData] = None

    # Solver comparison metadata
    solver_names: List[str] = Field(default_factory=list)
    source_file: Optional[str] = None

    # Raw frequency/heading grids
    frequencies_rad_s: List[float] = Field(default_factory=list)
    periods_s: List[float] = Field(default_factory=list)
    headings_deg: List[float] = Field(default_factory=list)

    # Infinite frequency added mass
    infinite_freq_added_mass: Optional[List[List[float]]] = None

    # Stability (computed from hydrostatics)
    gm_transverse: Optional[StrictFloat] = None       # metres
    gm_longitudinal: Optional[StrictFloat] = None     # metres
    bm_transverse: Optional[float] = None       # metres
    bm_longitudinal: Optional[float] = None     # metres
    kb: Optional[float] = None                  # metres
    # r_xx, r_yy, r_zz; None = not evaluated (invalid mass or inertia)
    radii_of_gyration: Optional[Dict[str, Optional[float]]] = None

    # Natural periods (computed from restoring + inertia + added mass)
    natural_periods: Optional[Dict[str, Optional[StrictFloat]]] = None

    # Peak responses (from RAO scan)
    peak_responses: Optional[Dict[str, Dict[str, Any]]] = None

    # Coupling significance (off-diagonal check)
    coupling_significance: Optional[Dict[str, float]] = None

    # Executive summary warnings
    executive_warnings: List[str] = Field(default_factory=list)

    # Hull type for interpretation
    hull_type: Optional[str] = None

    # Full added mass / damping diagonals for coefficient plots
    added_mass_diagonal: Optional[Dict[str, List[float]]] = None
    damping_diagonal: Optional[Dict[str, List[float]]] = None

    # Mode control
    mode: str = "full"  # "full" or "compact"

    # Multi-solver benchmark sections (pre-built HTML from BenchmarkPlotter)
    benchmark_html_sections: Optional[Dict[str, str]] = None

    # Notes (from benchmark or standalone analysis)
    notes: List[str] = Field(default_factory=list)

    class Config:
        arbitrary_types_allowed = True
