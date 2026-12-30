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
from typing import Annotated, Any, Dict, List, Optional

from pydantic import BeforeValidator, Field, StrictFloat, model_validator

from digitalmodel.common.validate import positive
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


def validate_peak_period(value: object) -> Optional[float]:
    """Accept finite positive real seconds. An unusable period leaves a gap."""
    try:
        return positive("roll period", value)
    except (TypeError, ValueError):
        return None


# Validate each sample before float coercion, preserving its damping index.
_RollPeriod = Annotated[Optional[float], BeforeValidator(validate_peak_period)]


class RollDampingData(ReportDataModel):
    """Roll critical damping analysis data."""

    frequencies_rad_s: List[float]
    periods_s: List[_RollPeriod]
    roll_damping_percent_critical: List[float] = Field(
        description="B_44 as % of critical damping vs frequency"
    )
    B_44: List[float] = Field(description="Roll radiation damping vs frequency")
    A_44: List[float] = Field(description="Roll added mass vs frequency")
    C_44: float = Field(description="Hydrostatic restoring C(4,4)")
    I_44: float = Field(description="Roll moment of inertia I(4,4)")
    peak_roll_rao_period: _RollPeriod = Field(
        None, description="Period of peak roll RAO (s)"
    )
    zeta_at_peak: Optional[float] = Field(
        None, description="Critical damping ratio at peak roll RAO period"
    )

    @property
    def peak_index(self) -> Optional[int]:
        """Return the matching sample index for a validated peak, if available."""
        # model_copy(update=...) can bypass the field validator.
        peak = validate_peak_period(self.peak_roll_rao_period)
        if peak is None:
            return None
        for index, sample in enumerate(self.periods_s):
            period = validate_peak_period(sample)
            if period is not None and math.isclose(period, peak):
                return index
        return None

    @property
    def peak_damping(self) -> Optional[float]:
        """Percent critical at the peak, using only a matching sample."""
        if self.zeta_at_peak is not None:
            return self.zeta_at_peak
        index = self.peak_index
        if index is not None and index < len(self.roll_damping_percent_critical):
            return self.roll_damping_percent_critical[index]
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
