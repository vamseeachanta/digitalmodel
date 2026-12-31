"""RAO Data Validation Suite.

ABOUTME: Comprehensive RAO data validation including displacement RAO quality checks.
ABOUTME: Validates frequency range, heading coverage, phase angles, and peak periods.

This module provides comprehensive validation for RAO data quality and physical reasonableness,
including frequency range checking, heading coverage validation, and physical limit verification.

Extended with displacement RAO quality checks for:
- Long period phase angle validation (Orcina convention: phase lag from wave crest)
- Peak period detection and natural frequency validation
- Vessel type auto-detection from RAO characteristics
- Active DOF determination by heading direction
"""

from typing import List, Optional, Dict, Any, Tuple
from enum import Enum
from fractions import Fraction
import numpy as np
from dataclasses import dataclass, field, replace
from pathlib import Path
from datetime import datetime

from digitalmodel.common import validate
from digitalmodel.common.units import length_in_metres

# Standard gravity, m/s2 (NIST SP 811, Appendix B).
_G_N = 9.80665
_METRES_PER_UNIT = {"SI": 1.0, "US": length_in_metres(1.0, "ft")}
_MOTIONS = ("surge", "sway", "heave", "roll", "pitch", "yaw")
_RAO_COLUMNS = ["RAOPeriodOrFrequency"] + [
    f"RAO{motion.title()}{part}" for motion in _MOTIONS for part in ("Amp", "Phase")
]


@dataclass
class ValidationReport:
    """Container for validation results and suggestions."""
    is_valid: bool = True
    errors: List[str] = field(default_factory=list)
    warnings: List[str] = field(default_factory=list)
    suggestions: List[str] = field(default_factory=list)
    
    def add_error(self, message: str) -> None:
        """Add an error and mark report as invalid."""
        self.errors.append(message)
        self.is_valid = False
    
    def add_warning(self, message: str) -> None:
        """Add a warning without affecting validity."""
        self.warnings.append(message)
    
    def add_suggestion(self, message: str) -> None:
        """Add a suggestion for improvement."""
        self.suggestions.append(message)

    def merge(self, other: 'ValidationReport') -> None:
        """Merge another validation report into this one."""
        self.errors.extend(other.errors)
        self.warnings.extend(other.warnings)
        self.suggestions.extend(other.suggestions)
        if not other.is_valid:
            self.is_valid = False


class PhaseConvention(Enum):
    """Phase convention used in RAO data."""
    ORCINA = "orcina"          # Phase lag from wave crest (OrcaFlex, OrcaWave)
    ISO_6954 = "iso_6954"      # Phase lead over wave elevation (AQWA, WAMIT)
    UNKNOWN = "unknown"


class VesselType(Enum):
    """Vessel type classification for RAO quality checks."""
    SHIP = "ship"
    FPSO = "fpso"
    SEMI_SUBMERSIBLE = "semi_submersible"
    SPAR = "spar"
    BARGE = "barge"
    UNKNOWN = "unknown"


@dataclass
class VesselTypeCharacteristics:
    """Natural period ranges and thresholds for vessel types."""
    vessel_type: VesselType
    heave_tn_range: Tuple[float, float]  # seconds
    pitch_tn_range: Tuple[float, float]  # seconds
    roll_tn_range: Tuple[float, float]   # seconds
    long_period_threshold: float         # seconds - periods beyond this are "long"
    description: str


# Vessel type characteristics database
VESSEL_CHARACTERISTICS: Dict[VesselType, VesselTypeCharacteristics] = {
    VesselType.SHIP: VesselTypeCharacteristics(
        vessel_type=VesselType.SHIP,
        heave_tn_range=(8.0, 12.0),
        pitch_tn_range=(5.0, 8.0),
        roll_tn_range=(10.0, 25.0),
        long_period_threshold=20.0,
        description="Conventional ship hull form"
    ),
    VesselType.FPSO: VesselTypeCharacteristics(
        vessel_type=VesselType.FPSO,
        heave_tn_range=(9.0, 12.0),
        pitch_tn_range=(6.0, 8.0),
        roll_tn_range=(10.0, 20.0),
        long_period_threshold=20.0,
        description="Floating Production Storage and Offloading"
    ),
    VesselType.SEMI_SUBMERSIBLE: VesselTypeCharacteristics(
        vessel_type=VesselType.SEMI_SUBMERSIBLE,
        heave_tn_range=(17.0, 25.0),
        pitch_tn_range=(17.0, 20.0),
        roll_tn_range=(17.0, 24.0),
        long_period_threshold=30.0,
        description="Semi-submersible platform"
    ),
    VesselType.SPAR: VesselTypeCharacteristics(
        vessel_type=VesselType.SPAR,
        heave_tn_range=(20.0, 30.0),
        pitch_tn_range=(45.0, 60.0),
        roll_tn_range=(45.0, 60.0),
        long_period_threshold=35.0,
        description="SPAR platform with deep draft"
    ),
    VesselType.BARGE: VesselTypeCharacteristics(
        vessel_type=VesselType.BARGE,
        heave_tn_range=(8.0, 12.0),
        pitch_tn_range=(5.0, 10.0),
        roll_tn_range=(8.0, 15.0),
        long_period_threshold=20.0,
        description="Flat-bottomed barge"
    ),
}


@dataclass
class LongPeriodExpectation:
    """Expected RAO values at long period for a specific DOF and heading."""
    dof: str
    heading: float  # degrees
    expected_amplitude: float  # dimensionless, rotations relative to maximum wave slope
    expected_phase: float  # degrees (Orcina convention: phase lag from wave crest)
    is_active: bool  # Whether this DOF should be active at this heading
    tolerance_amplitude: float = 0.05  # 5% tolerance
    tolerance_phase: float = 10.0  # +/-10 degrees


# Orcina, Vessel theory, RAO quality checks (very long waves in deep water).
# Crest-relative lags for forward, port, up, starboard down, bow down, bow to port.
# Wave travel direction is measured from the bow towards port.
LONG_PERIOD_EXPECTATIONS_ORCINA: Dict[str, Dict[float, LongPeriodExpectation]] = {
    # 0° = Following seas: waves from astern, Surge/Heave/Pitch active
    # 90° = Beam seas: waves from starboard, Sway/Heave/Roll active
    # 180° = Head seas: waves from ahead, Surge/Heave/Pitch active
    # 270° = Beam seas: waves from port, Sway/Heave/Roll active
    'surge': {
        0.0: LongPeriodExpectation('surge', 0.0, 1.0, 90.0, True),
        180.0: LongPeriodExpectation('surge', 180.0, 1.0, -90.0, True),
        90.0: LongPeriodExpectation('surge', 90.0, 0.0, 0.0, False),   # Beam: no surge
        270.0: LongPeriodExpectation('surge', 270.0, 0.0, 0.0, False), # Beam: no surge
    },
    'sway': {
        0.0: LongPeriodExpectation('sway', 0.0, 0.0, 0.0, False),
        180.0: LongPeriodExpectation('sway', 180.0, 0.0, 0.0, False),
        90.0: LongPeriodExpectation('sway', 90.0, 1.0, 90.0, True),
        270.0: LongPeriodExpectation('sway', 270.0, 1.0, -90.0, True),
    },
    'heave': {
        0.0: LongPeriodExpectation('heave', 0.0, 1.0, 0.0, True),      # Heave in phase with wave
        180.0: LongPeriodExpectation('heave', 180.0, 1.0, 0.0, True),
        90.0: LongPeriodExpectation('heave', 90.0, 1.0, 0.0, True),
        270.0: LongPeriodExpectation('heave', 270.0, 1.0, 0.0, True),
    },
    'roll': {
        0.0: LongPeriodExpectation('roll', 0.0, 0.0, 0.0, False),
        180.0: LongPeriodExpectation('roll', 180.0, 0.0, 0.0, False),
        90.0: LongPeriodExpectation('roll', 90.0, 1.0, 90.0, True),
        270.0: LongPeriodExpectation('roll', 270.0, 1.0, -90.0, True),
    },
    'pitch': {
        0.0: LongPeriodExpectation('pitch', 0.0, 1.0, -90.0, True),
        180.0: LongPeriodExpectation('pitch', 180.0, 1.0, 90.0, True),
        90.0: LongPeriodExpectation('pitch', 90.0, 0.0, 0.0, False),   # Beam: no pitch
        270.0: LongPeriodExpectation('pitch', 270.0, 0.0, 0.0, False), # Beam: no pitch
    },
    'yaw': {
        0.0: LongPeriodExpectation('yaw', 0.0, 0.0, 0.0, False),       # Yaw negligible at long periods
        180.0: LongPeriodExpectation('yaw', 180.0, 0.0, 0.0, False),
        90.0: LongPeriodExpectation('yaw', 90.0, 0.0, 0.0, False),
        270.0: LongPeriodExpectation('yaw', 270.0, 0.0, 0.0, False),
    },
}

# A lead has the opposite sign to a lag for the same axes and wave heading.
LONG_PERIOD_EXPECTATIONS_ISO = {
    dof: {
        heading: replace(check, expected_phase=-check.expected_phase)
        for heading, check in by_heading.items()
    }
    for dof, by_heading in LONG_PERIOD_EXPECTATIONS_ORCINA.items()
}

# Very long waves: the hull follows the water surface. With wave travel direction
# beta from the bow towards port, horizontal motion projects on the hull axes as
# (cos beta, sin beta) of the unit amplitude, and the surface slope as
# (cos beta, sin beta) of k a. At the cardinal headings these reduce to the table
# above. Crest-relative lag when the projection is positive; a negative projection
# reverses the phase by 180 degrees.
_OBLIQUE_PROJECTION = {
    'surge': (np.cos, 90.0),
    'sway': (np.sin, 90.0),
    'roll': (np.sin, 90.0),
    'pitch': (np.cos, -90.0),
}


def _oblique_expectation(
    dof: str, heading: float, convention: PhaseConvention = PhaseConvention.ORCINA
) -> LongPeriodExpectation:
    """Project surge, sway, roll or pitch at a finite real oblique heading in degrees.

    Accept Orcina lags or ISO_6954 leads. The caller uses the cardinal table
    for exact multiples of 90 degrees. Every oblique projection is active.
    """
    if not isinstance(dof, str) or dof not in _OBLIQUE_PROJECTION:
        raise ValueError(f"No long-wave projection for {dof!r}")
    if convention is not PhaseConvention.ORCINA and convention is not PhaseConvention.ISO_6954:
        raise ValueError(f"Unsupported phase convention {convention!r}")
    heading = validate.finite("heading", heading)
    project, lag = _OBLIQUE_PROJECTION[dof]
    projection = float(project(np.deg2rad(heading)))
    phase = lag if projection > 0 else -lag
    if convention is PhaseConvention.ISO_6954:
        phase = -phase
    return LongPeriodExpectation(dof, heading, abs(projection), phase, is_active=True)


# Default for backward compatibility (Orcina/OrcaFlex)
LONG_PERIOD_EXPECTATIONS = LONG_PERIOD_EXPECTATIONS_ORCINA


def get_long_period_expectations(
    convention: 'PhaseConvention' = None
) -> Dict[str, Dict[float, LongPeriodExpectation]]:
    """Get long period expectations for a given phase convention.

    Args:
        convention: Phase convention (ORCINA or ISO_6954). Defaults to ORCINA.

    Returns:
        Dictionary of long period expectations by DOF and heading.
    """
    if convention == PhaseConvention.ISO_6954:
        return LONG_PERIOD_EXPECTATIONS_ISO
    return LONG_PERIOD_EXPECTATIONS_ORCINA


@dataclass
class PhaseCheckResult:
    """Result of a phase angle check."""
    dof: str
    heading: float
    period: float
    actual_amplitude: float
    actual_phase: float
    expected_amplitude: float
    expected_phase: float
    amplitude_error: float  # percentage
    phase_error: float  # degrees
    status: str  # 'PASS', 'WARNING', 'FAIL'
    message: str


@dataclass
class PeakDetectionResult:
    """Result of peak period detection for a DOF."""
    dof: str
    heading: float
    peak_period: float  # seconds
    peak_amplitude: float
    peak_frequency: float  # rad/s
    is_within_expected_range: bool
    expected_range: Tuple[float, float]
    amplification_factor: float  # peak amplitude / long period amplitude
    status: str  # 'PASS', 'WARNING', 'FAIL'
    message: str


@dataclass
class DisplacementRAOQualityReport:
    """Comprehensive quality report for displacement RAOs."""
    timestamp: datetime = field(default_factory=datetime.now)
    source_file: str = ""
    vessel_type: VesselType = VesselType.UNKNOWN
    vessel_type_confidence: float = 0.0
    long_period_threshold: float = 20.0
    phase_convention: 'PhaseConvention' = field(default_factory=lambda: PhaseConvention.ORCINA)

    # Check results
    phase_checks: List[PhaseCheckResult] = field(default_factory=list)
    peak_checks: List[PeakDetectionResult] = field(default_factory=list)

    # Summary statistics
    total_checks: int = 0
    passed_checks: int = 0
    warning_checks: int = 0
    failed_checks: int = 0

    # Validation report (for errors/warnings/suggestions)
    validation: ValidationReport = field(default_factory=ValidationReport)

    @property
    def overall_status(self) -> str:
        """Get overall quality status."""
        if self.failed_checks > 0:
            return "FAIL"
        elif self.warning_checks > 0:
            return "WARNING"
        elif self.passed_checks == self.total_checks and self.total_checks > 0:
            return "PASS"
        return "UNKNOWN"

    @property
    def pass_rate(self) -> float:
        """Calculate pass rate percentage."""
        if self.total_checks == 0:
            return 0.0
        return (self.passed_checks / self.total_checks) * 100


class RAODataValidators:
    """Validation suite for RAO data quality and physical reasonableness."""
    
    def __init__(self, config: Optional[dict] = None):
        """Initialize validators with configuration."""
        self.config = config or {}
        
        # Default validation limits
        self.frequency_limits = {
            'min_required': 0.1,    # rad/s
            'max_required': 2.0,    # rad/s
            'resolution_warning': 0.1  # rad/s
        }
        
        self.heading_limits = {
            'min_required': 0,      # degrees
            'max_required': 360,    # degrees (exclusive)
            'increment_warning': 30   # degrees
        }
        
        self.physical_limits = {
            'surge': {'max': 5.0, 'unit': 'm/m'},
            'sway': {'max': 5.0, 'unit': 'm/m'},
            'heave': {'max': 2.0, 'unit': 'm/m'},
            'roll': {'max': 10.0, 'unit': 'deg/m'},
            'pitch': {'max': 10.0, 'unit': 'deg/m'},
            'yaw': {'max': 10.0, 'unit': 'deg/m'}
        }
        
        # Update with user config if provided
        if 'validation' in self.config:
            val_config = self.config['validation']
            if 'frequency_range' in val_config:
                self.frequency_limits.update(val_config['frequency_range'])
            if 'heading_coverage' in val_config:
                self.heading_limits.update(val_config['heading_coverage'])
            if 'physical_limits' in val_config:
                for dof, limit in val_config['physical_limits'].items():
                    if dof in self.physical_limits:
                        self.physical_limits[dof]['max'] = limit
    
    def validate_rao_data(self, rao_data) -> ValidationReport:
        """Comprehensive RAO data validation."""
        report = ValidationReport()
        
        # Check data structure
        if not hasattr(rao_data, 'frequencies') or not hasattr(rao_data, 'headings'):
            report.add_error("RAO data missing required attributes (frequencies, headings)")
            return report
        
        # Check frequency range and resolution
        self._validate_frequency_range(rao_data.frequencies, report)
        
        # Check heading coverage
        self._validate_heading_coverage(rao_data.headings, report)
        
        # Check physical reasonableness
        self._validate_rao_magnitudes(rao_data, report)
        
        # Check data completeness
        self._validate_data_completeness(rao_data, report)
        
        # Add general suggestions if there were issues
        if report.errors or report.warnings:
            report.add_suggestion("Review the data import settings and source file")
            if report.errors:
                report.add_suggestion("Check that the RAO data file is complete and uncorrupted")
        
        return report
    
    def validate_experimental_data(self, experimental_data) -> ValidationReport:
        """Validate experimental RAO data with specific checks."""
        # First do general validation
        report = self.validate_rao_data(experimental_data)
        
        # Add experimental-specific checks
        self._validate_experimental_specifics(experimental_data, report)
        
        return report
    
    def _validate_frequency_range(self, frequencies: np.ndarray, report: ValidationReport) -> None:
        """Validate frequency range covers typical wave conditions."""
        if len(frequencies) == 0:
            report.add_error("No frequency data found")
            return
        
        min_freq, max_freq = frequencies.min(), frequencies.max()
        
        # Check minimum frequency
        if min_freq > self.frequency_limits['min_required']:
            report.add_warning(
                f"Minimum frequency {min_freq:.3f} rad/s may miss low-frequency waves. "
                f"Recommended minimum: {self.frequency_limits['min_required']} rad/s"
            )
            report.add_suggestion("Consider extending frequency range to lower values for complete analysis")
        
        # Check maximum frequency
        if max_freq < self.frequency_limits['max_required']:
            report.add_warning(
                f"Maximum frequency {max_freq:.3f} rad/s may miss high-frequency waves. "
                f"Recommended maximum: {self.frequency_limits['max_required']} rad/s"
            )
            report.add_suggestion("Consider extending frequency range to higher values")
        
        # Check resolution
        if len(frequencies) > 1:
            freq_resolution = np.mean(np.diff(frequencies))
            if freq_resolution > self.frequency_limits['resolution_warning']:
                report.add_warning(
                    f"Frequency resolution {freq_resolution:.3f} rad/s may be too coarse. "
                    f"Recommended maximum spacing: {self.frequency_limits['resolution_warning']} rad/s"
                )
                report.add_suggestion("Consider using finer frequency resolution for better accuracy")
            
            # Check for non-uniform spacing
            freq_diffs = np.diff(frequencies)
            if np.std(freq_diffs) > 0.01 * np.mean(freq_diffs):
                report.add_warning("Non-uniform frequency spacing detected")
    
    def _validate_heading_coverage(self, headings: np.ndarray, report: ValidationReport) -> None:
        """Validate heading coverage for complete directional analysis."""
        if len(headings) == 0:
            report.add_error("No heading data found")
            return
        
        min_heading, max_heading = headings.min(), headings.max()
        
        # Check coverage
        if min_heading > self.heading_limits['min_required'] + 1:  # Allow small tolerance
            report.add_error(f"Heading coverage should start at {self.heading_limits['min_required']}°")
        
        # Check if we have full circle coverage
        if max_heading < self.heading_limits['max_required'] - 15:  # Allow for 345° as max
            report.add_warning(
                f"Heading coverage up to {max_heading:.1f}° may be incomplete. "
                f"Full coverage to {self.heading_limits['max_required'] - 15}° recommended"
            )
        
        # Check resolution
        if len(headings) > 1:
            heading_increment = np.mean(np.diff(headings))
            if heading_increment > self.heading_limits['increment_warning']:
                report.add_warning(
                    f"Heading increment {heading_increment:.1f}° may be too coarse. "
                    f"Recommended maximum: {self.heading_limits['increment_warning']}°"
                )
                report.add_suggestion("Consider using finer heading resolution")
            
            # Check for common heading set (0, 15, 30, ..., 345)
            expected_headings = np.arange(0, 360, 15)
            if len(headings) == len(expected_headings):
                if not np.allclose(headings, expected_headings, atol=0.1):
                    report.add_warning("Non-standard heading values detected")
    
    def _validate_rao_magnitudes(self, rao_data, report: ValidationReport) -> None:
        """Check physical reasonableness of RAO magnitudes."""
        required_dofs = ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']
        
        for dof in required_dofs:
            if dof not in rao_data.raos:
                report.add_error(f"Missing RAO data for {dof}")
                continue
            
            # Check amplitude values
            amplitude = rao_data.raos[dof].get('amplitude', None)
            if amplitude is None:
                report.add_error(f"Missing amplitude data for {dof}")
                continue
            
            # Check for NaN or infinite values
            if np.any(np.isnan(amplitude)) or np.any(np.isinf(amplitude)):
                report.add_error(f"Invalid values (NaN or Inf) found in {dof} amplitude data")
                continue
            
            # Check physical limits
            max_amplitude = np.max(amplitude)
            if max_amplitude > self.physical_limits[dof]['max']:
                report.add_warning(
                    f"Maximum {dof} RAO amplitude {max_amplitude:.3f} {self.physical_limits[dof]['unit']} "
                    f"exceeds typical limit of {self.physical_limits[dof]['max']} {self.physical_limits[dof]['unit']}"
                )
                report.add_suggestion(f"Verify {dof} RAO values are reasonable for the vessel type")
            
            # Check for negative amplitudes and auto-fix them
            negative_count = np.sum(amplitude < 0)
            if negative_count > 0:
                # Auto-fix by taking absolute value (amplitudes should always be positive)
                rao_data.raos[dof]['amplitude'] = np.abs(amplitude)
                report.add_warning(
                    f"Fixed {negative_count} negative amplitude values in {dof} RAO data "
                    f"by taking absolute value (amplitudes must be non-negative)"
                )
                report.add_suggestion(
                    f"Review the source data parsing for {dof} - negative amplitudes "
                    "may indicate parsing errors in the input file"
                )
            
            # Check for extremely large amplitude values that suggest parsing errors
            amplitude = rao_data.raos[dof]['amplitude']  # Get updated amplitude after abs fix
            extreme_threshold = 1000.0  # Any amplitude > 1000 is likely a parsing error
            extreme_count = np.sum(amplitude > extreme_threshold)
            if extreme_count > 0:
                max_extreme = np.max(amplitude)
                # Cap extreme values at physical limits
                max_allowed = self.physical_limits[dof]['max'] * 10  # Allow 10x physical limit
                amplitude_capped = np.where(amplitude > max_allowed, max_allowed, amplitude)
                rao_data.raos[dof]['amplitude'] = amplitude_capped
                report.add_warning(
                    f"Fixed {extreme_count} extremely large amplitude values in {dof} RAO data "
                    f"(max was {max_extreme:.2e}, capped at {max_allowed:.1f})"
                )
                report.add_suggestion(
                    f"Review the source data parsing for {dof} - extremely large amplitudes "
                    "strongly indicate parsing errors in the input file"
                )
            
            # Check phase values
            phase = rao_data.raos[dof].get('phase', None)
            if phase is None:
                report.add_error(f"Missing phase data for {dof}")
                continue
            
            # Phase should be in degrees, typically -180 to 180 or 0 to 360
            if np.any(phase < -360) or np.any(phase > 360):
                report.add_warning(f"Phase values for {dof} outside expected range [-360, 360] degrees")
    
    def _validate_data_completeness(self, rao_data, report: ValidationReport) -> None:
        """Check data completeness across all frequencies and headings."""
        n_freq = len(rao_data.frequencies)
        n_head = len(rao_data.headings)
        
        required_dofs = ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']
        
        for dof in required_dofs:
            if dof in rao_data.raos:
                amplitude = rao_data.raos[dof].get('amplitude', None)
                phase = rao_data.raos[dof].get('phase', None)
                
                if amplitude is not None:
                    # Check shape
                    if amplitude.shape != (n_freq, n_head):
                        report.add_error(
                            f"{dof} amplitude array shape {amplitude.shape} doesn't match "
                            f"expected ({n_freq}, {n_head})"
                        )
                    
                    # Check for missing data (zeros might indicate missing)
                    zero_count = np.sum(amplitude == 0)
                    if zero_count > 0.1 * amplitude.size:  # More than 10% zeros
                        report.add_warning(
                            f"{dof} has {zero_count} zero values ({100*zero_count/amplitude.size:.1f}%), "
                            "which may indicate missing data"
                        )
                
                if phase is not None:
                    # Check shape
                    if phase.shape != (n_freq, n_head):
                        report.add_error(
                            f"{dof} phase array shape {phase.shape} doesn't match "
                            f"expected ({n_freq}, {n_head})"
                        )
    
    def _validate_experimental_specifics(self, experimental_data, report: ValidationReport) -> None:
        """Additional validation specific to experimental data."""
        # Check for measurement uncertainty info
        if not hasattr(experimental_data, 'metadata') or 'uncertainty' not in experimental_data.metadata:
            report.add_warning("Experimental data missing uncertainty information")
            report.add_suggestion("Consider adding measurement uncertainty estimates")
        
        # Check for test conditions
        if hasattr(experimental_data, 'metadata'):
            metadata = experimental_data.metadata
            recommended_metadata = ['test_date', 'facility', 'model_scale', 'water_depth']
            missing_metadata = [key for key in recommended_metadata if key not in metadata]
            
            if missing_metadata:
                report.add_warning(
                    f"Experimental data missing metadata: {', '.join(missing_metadata)}"
                )
                report.add_suggestion("Complete metadata for full traceability")
        
        # Check for repeatability data
        # Could add more experimental-specific checks here

    # =========================================================================
    # Displacement RAO Quality Check Methods
    # =========================================================================

    def validate_displacement_rao_quality(
        self,
        rao_data: Dict[str, Any],
        source_file: str = "",
        vessel_type: Optional[VesselType] = None,
        phase_convention: Optional[PhaseConvention] = None,
        amplitude_tolerance: float = 0.05,
        phase_tolerance: float = 10.0
    ) -> DisplacementRAOQualityReport:
        """Validate displacement RAO quality including phase angles and peak periods.

        Args:
            rao_data: RAO data dictionary with periods, headings, and RAO values.
                      Expected structure (OrcaFlex format):
                      {
                          'VesselTypes': [{
                              'Draughts': [{
                                  'DisplacementRAOs': {
                                      'RAOs': [{'Period': [...], 'Amplitude': [...], 'Phase': [...], 'Direction': float}, ...]
                                  }
                              }]
                          }]
                      }
            source_file: Path to source file for reporting.
            vessel_type: Optional vessel type override. If None, auto-detect.
            phase_convention: Phase convention (ORCINA or ISO_6954). If None, auto-detect from file.
            amplitude_tolerance: Tolerance for amplitude checks (fraction, default 5%).
            phase_tolerance: Tolerance for phase checks (degrees, default 10°).

        Returns:
            DisplacementRAOQualityReport with all check results.
        """
        report = DisplacementRAOQualityReport(
            source_file=source_file,
            timestamp=datetime.now()
        )

        # Extract RAO data from OrcaFlex structure
        try:
            # Auto-detect phase convention from data or source file if not
            # specified. An explicit but unreadable declaration is refused.
            if phase_convention is None:
                phase_convention = self._detect_phase_convention(source_file, rao_data)
            report.phase_convention = phase_convention

            extracted = self._extract_orcaflex_raos(rao_data)
            if extracted is None:
                report.validation.add_error("Could not extract RAO data from input structure")
                return report

            periods, headings, rao_arrays = extracted
        except Exception as e:
            report.validation.add_error(f"Error extracting RAO data: {str(e)}")
            return report

        # Auto-detect vessel type if not specified
        if vessel_type is None:
            vessel_type, confidence = self._detect_vessel_type(periods, rao_arrays)
            report.vessel_type = vessel_type
            report.vessel_type_confidence = confidence
        else:
            report.vessel_type = vessel_type
            report.vessel_type_confidence = 1.0

        # Get vessel characteristics
        characteristics = VESSEL_CHARACTERISTICS.get(
            vessel_type,
            VESSEL_CHARACTERISTICS[VesselType.SHIP]
        )
        report.long_period_threshold = characteristics.long_period_threshold

        # Validate long period phase angles using appropriate expectations
        phase_results = self._validate_long_period_phases(
            periods, headings, rao_arrays, characteristics,
            amplitude_tolerance, phase_tolerance, phase_convention
        )
        report.phase_checks.extend(phase_results)

        # Detect and validate peak periods
        peak_results = self._detect_and_validate_peaks(
            periods, headings, rao_arrays, characteristics
        )
        report.peak_checks.extend(peak_results)

        # Calculate summary statistics
        all_results = phase_results + peak_results
        report.total_checks = len(all_results)
        report.passed_checks = sum(1 for r in all_results if r.status == 'PASS')
        report.warning_checks = sum(1 for r in all_results if r.status == 'WARNING')
        report.failed_checks = sum(1 for r in all_results if r.status == 'FAIL')

        return report

    def _detect_phase_convention(
        self,
        source_file: str,
        rao_data: Optional[Dict[str, Any]] = None
    ) -> PhaseConvention:
        """Auto-detect phase convention from RAO data or source file.

        Priority:
        1. Explicit RAOPhaseConvention field in data (if present). It must be
           a string naming leads or lags (lead, leading, lag, lagging; case
           and surrounding spaces ignored). Any other value, including null,
           raises ValueError rather than falling back to a default.
        2. File extension heuristics
        3. Default to Orcina

        Args:
            source_file: Source path as text, or an empty string.
            rao_data: Optional OrcaFlex dictionary with one vessel type.
                Only that vessel's own declaration sets its phase sense.

        Returns:
            Detected phase convention.
        """
        if not isinstance(source_file, str):
            raise TypeError("Expected a source path string")
        if rao_data is not None:
            vessels = rao_data["VesselTypes"]
            if not isinstance(vessels, list) or len(vessels) != 1:
                raise ValueError("Expected exactly one vessel type")
            vessel = vessels[0]
            if not isinstance(vessel, dict):
                raise ValueError("Expected a vessel type mapping")
            if "RAOPhaseConvention" in vessel:
                declared = vessel["RAOPhaseConvention"]
                # Orcina, Vessel types: Conventions. The phase sense reverses
                # the reading, so an unreadable declaration is not a default.
                sense = declared.lower().strip() if isinstance(declared, str) else None
                if sense in ('leads', 'lead', 'leading'):
                    return PhaseConvention.ISO_6954
                if sense in ('lags', 'lag', 'lagging'):
                    return PhaseConvention.ORCINA
                raise ValueError(
                    f"RAOPhaseConvention={declared!r} is not converted; expected leads or lags")

        # Priority 2: File extension heuristics
        if not source_file:
            return PhaseConvention.ORCINA  # Default to Orcina

        source_lower = source_file.lower()

        # AQWA .lis files use ISO 6954 convention
        if source_lower.endswith('.lis'):
            return PhaseConvention.ISO_6954

        # WAMIT output files use ISO 6954 convention
        if source_lower.endswith(('.out', '.1', '.2', '.3', '.4')):
            return PhaseConvention.ISO_6954

        # OrcaFlex/OrcaWave files typically use Orcina convention
        # But may have explicit override in data (checked above)
        if source_lower.endswith(('.yml', '.yaml', '.dat', '.sim')):
            return PhaseConvention.ORCINA

        # Check for OrcaWave in path (uses Orcina)
        if 'orcawave' in source_lower or 'orcaflex' in source_lower:
            return PhaseConvention.ORCINA

        # Check for AQWA or WAMIT in path
        if 'aqwa' in source_lower or 'wamit' in source_lower:
            return PhaseConvention.ISO_6954

        # Default to Orcina for unknown sources
        return PhaseConvention.ORCINA

    def _extract_orcaflex_raos(
        self,
        rao_data: Dict[str, Any]
    ) -> Optional[Tuple[np.ndarray, np.ndarray, Dict[str, Dict[float, Tuple[np.ndarray, np.ndarray]]]]]:
        """Extract RAO arrays from OrcaFlex YAML structure.

        Accept a dictionary with exactly one vessel type and one draught.
        Combined rows must name RAOPeriodOrFrequency (or RAOPeriodOrFreq)
        and all six RAO motion Amp and Phase pairs exactly once, in any
        order. The alternate layout uses Period, Amplitude and Phase.

        Each table must give RAODirection or Direction. Accept finite real
        headings in degrees, unique modulo 360, and
        matching grids of unique positive periods (s) or nonnegative
        frequencies (Hz or rad/s). Zero frequency means infinite period.
        Require finite nonnegative amplitudes and finite phases for all six
        motions, or flat heave vectors. Numeric fields reject booleans, nulls,
        masks, time values, complex values and text via common.validate.

        General.UnitsSystem supports SI (metres, default) and US (feet).
        RAOOrigin and PhaseOrigin are finite real (x, y, z) vectors in
        model length units. An omitted RAOOrigin defaults to (0, 0, 0)
        and an omitted PhaseOrigin to RAOOrigin. Horizontal coordinates
        must match because the phase checks assume no wave travel time.
        Only an absent RAOWaveUnit assumes rotations per unit maximum slope.
        "amplitude" requires finite periods and uses the deep-water slope
        k = omega^2 / g per metre. Rotation and phase angles accept degrees
        (default) or radians. RAOPhaseRelativeToConvention can be "crest"
        (default) or "trough". A trough or a reversed Orcina positive axis
        adds 180 degrees to the corresponding phase.

        Returns:
            Tuple of (periods, headings, rao_arrays) where rao_arrays is:
            {dof: {heading: (amplitude_array, phase_array)}}
        """
        try:
            # Conventions belong to a vessel type and RAOs to one draught.
            # A single report cannot describe a choice between several sets.
            vessel_types = rao_data["VesselTypes"]
            if not isinstance(vessel_types, list) or len(vessel_types) != 1:
                raise ValueError("Expected exactly one vessel type")
            vessel = vessel_types[0]
            draughts = vessel["Draughts"]
            if not isinstance(draughts, list) or len(draughts) != 1:
                raise ValueError("Expected exactly one draught")
            disp_raos = draughts[0]["DisplacementRAOs"]
            raos_list = disp_raos["RAOs"]
            if not isinstance(raos_list, list) or not raos_list:
                raise ValueError("Expected displacement RAO tables")

            # Orcina, Vessel types: RAOs, RAO phase origin. The crest reaches
            # horizontally displaced origins at different times in general.
            origin = validate.finite_values("RAOOrigin", disp_raos.get("RAOOrigin", (0, 0, 0)))
            phase_origin = validate.finite_values("PhaseOrigin", disp_raos.get("PhaseOrigin", origin))
            if origin.shape != (3,) or phase_origin.shape != (3,):
                raise ValueError("RAOOrigin and PhaseOrigin must each have three coordinates")
            if not np.array_equal(origin[:2], phase_origin[:2]):
                raise ValueError("Horizontal offsets between RAOOrigin and PhaseOrigin are unsupported")

            # Build RAO arrays by DOF and heading
            rao_arrays: Dict[str, Dict[float, Tuple[np.ndarray, np.ndarray]]] = {
                dof: {} for dof in _MOTIONS
            }

            # OrcaFlex vessel conventions apply to both table layouts. An absent
            # key keeps the earlier reading: rotations per unit maximum wave
            # slope, degrees, phases relative to the crest, Orcina positive axes.
            def convention(key, default, allowed):
                value = vessel.get(key, default)
                if not isinstance(value, str) or value.strip() not in allowed:
                    raise ValueError(f"{key}={value!r} is not converted; expected one of {allowed}")
                return value.strip()

            axis = convention("WavesReferredToBy", "period (s)",
                              ("period (s)", "frequency (Hz)", "frequency (rad/s)"))
            angles = convention("RAOPhaseUnitsConvention", "degrees", ("degrees", "radians"))
            # Orcina vessel type conventions: rotations per unit wave amplitude
            # are dimensional. The long-period limits are per unit maximum slope
            # k a, with the deep-water wavelength (omega^2 = g k).
            per_amplitude = "RAOWaveUnit" in vessel
            if per_amplitude:
                convention("RAOWaveUnit", None, ("amplitude",))
            system = rao_data.get("General", {}).get("UnitsSystem", "SI")
            if not isinstance(system, str) or system not in _METRES_PER_UNIT:
                raise ValueError(f"Unsupported General.UnitsSystem {system!r}")
            rotation_units = convention("RAOResponseUnits", "degrees", ("degrees", "radians"))
            # A trough reference or a reversed positive direction shifts the
            # phase by 180 degrees; zero-crossing references are not converted.
            shift = {dof: 0.0 for dof in _MOTIONS}
            if convention("RAOPhaseRelativeToConvention", "crest", ("crest", "trough")) == "trough":
                shift = {dof: 180.0 for dof in _MOTIONS}
            for key, dof, used, opposite in (
                ("SurgePositive", "surge", "forward", "aft"),
                ("SwayPositive", "sway", "port", "starboard"),
                ("HeavePositive", "heave", "up", "down"),
                ("RollPositiveStarboard", "roll", "down", "up"),
                ("PitchPositiveBow", "pitch", "down", "up"),
                ("YawPositiveBow", "yaw", "port", "starboard"),
            ):
                if convention(key, used, (used, opposite)) == opposite:
                    shift[dof] += 180.0

            periods = None
            headings = set()
            for entry in raos_list:
                if not isinstance(entry, dict):
                    raise ValueError("Expected a displacement RAO table mapping")
                # Orcina, RAO quality checks: the long-wave limits depend on
                # the wave direction, so a table without one is not checked.
                if "RAODirection" in entry:
                    direction = entry["RAODirection"]
                elif "Direction" in entry:
                    direction = entry["Direction"]
                else:
                    raise ValueError("Each displacement RAO table needs RAODirection or Direction")
                degrees = validate.finite("RAODirection", direction)
                # Reduce the decimal input before rounding the remainder to float.
                # Binary 360.1 % 360 would otherwise differ from 0.1.
                heading = float(Fraction(str(degrees)) % 360)
                if heading in headings:
                    raise ValueError(f"Direction {heading:g} given twice")
                headings.add(heading)
                fields = entry.keys() - {"RAODirection", "Direction"}
                if len(fields) == 1:
                    # Orcina text data files assign columns in header order.
                    (header,) = fields
                    if not isinstance(header, str):
                        raise ValueError("Expected a text displacement RAO header")
                    columns = [name.strip() for name in header.split(",")]
                    if "RAOPeriodOrFreq" in columns:
                        columns[columns.index("RAOPeriodOrFreq")] = "RAOPeriodOrFrequency"
                    if sorted(columns) != sorted(_RAO_COLUMNS):
                        raise ValueError("Expected one wave coordinate and six RAO amplitude/phase pairs")
                    rows = validate.finite_values("displacement RAO rows", entry[header])
                    if rows.ndim != 2 or rows.shape[1] != len(columns):
                        raise ValueError("Displacement RAO row does not match its header")
                    rows = rows[:, [columns.index(name) for name in _RAO_COLUMNS]]
                    grid = rows[:, 0]
                    amplitudes = validate.non_negative_values("RAO amplitudes", rows[:, 1::2].T)
                    phases = rows[:, 2::2].T
                    names = _MOTIONS
                elif fields == {"Period", "Amplitude", "Phase"}:
                    grid = validate.finite_values("Period", entry["Period"])
                    amplitudes = validate.non_negative_values("Amplitude", entry["Amplitude"])
                    names = ["heave"] if amplitudes.ndim == 1 else _MOTIONS
                    amplitudes = np.atleast_2d(amplitudes)
                    phases = np.atleast_2d(validate.finite_values("Phase", entry["Phase"]))
                else:
                    raise ValueError("Expected a single displacement RAO table per direction")

                if (grid.ndim != 1 or not grid.size or amplitudes.shape != phases.shape
                        or amplitudes.shape != (len(names), grid.size)):
                    raise ValueError("Expected matching samples with finite amplitudes and phases")
                if angles == "radians":
                    phases = np.rad2deg(phases)
                if axis != "period (s)":
                    validate.non_negative_values("wave frequencies", grid)
                    scale = 1 if axis == "frequency (Hz)" else 2 * np.pi
                    grid = np.divide(scale, grid, out=np.full_like(grid, np.inf), where=grid != 0)
                if not (grid > 0).all():
                    raise ValueError("Expected positive wave periods")
                # Repeated coordinates make peak detection depend on sort order.
                if np.unique(grid).size != grid.size:
                    raise ValueError("Repeated wave period or frequency in one direction")
                if per_amplitude:
                    if not np.isfinite(grid).all():
                        raise ValueError(
                            "Rotations per unit amplitude at an infinite period have no slope value")
                    # k is in rad/m. Use one model length unit of wave amplitude.
                    slope = (2 * np.pi / grid) ** 2 / _G_N * _METRES_PER_UNIT[system]
                    if rotation_units == "degrees":
                        slope = np.rad2deg(slope)
                    amplitudes = amplitudes.copy()
                    for row, dof in enumerate(names):
                        if dof in ("roll", "pitch", "yaw"):
                            amplitudes[row] = amplitudes[row] / slope
                phases = phases + np.array([shift[dof] for dof in names])[:, None]

                # All checks index a shared period axis. Sort each heading's
                # observations with its own coordinates before comparing grids.
                order = np.argsort(grid)
                if periods is not None and not np.array_equal(periods, grid[order]):
                    raise ValueError("Inconsistent period grids across headings")
                periods = grid[order]
                for dof, amp, phase in zip(names, amplitudes, phases):
                    rao_arrays[dof][heading] = amp[order], phase[order]

            return periods, np.array(sorted(headings)), rao_arrays

        except (KeyError, ValueError, TypeError) as exc:
            raise ValueError(f"Invalid displacement RAOs: {exc}") from exc

    def _detect_vessel_type(
        self,
        periods: np.ndarray,
        rao_arrays: Dict[str, Dict[float, Tuple[np.ndarray, np.ndarray]]]
    ) -> Tuple[VesselType, float]:
        """Auto-detect vessel type from RAO peak characteristics.

        Returns:
            Tuple of (VesselType, confidence) where confidence is 0-1.
        """
        # Find heave peak period (most distinctive characteristic)
        heave_data = rao_arrays.get('heave', {})
        if not heave_data:
            return VesselType.UNKNOWN, 0.0

        # Find peak across all headings
        max_amplitude = 0.0
        peak_period = 0.0

        for heading, (amp, phs) in heave_data.items():
            if len(amp) > 0:
                idx = np.argmax(amp)
                if amp[idx] > max_amplitude:
                    max_amplitude = amp[idx]
                    peak_period = periods[idx] if idx < len(periods) else 0.0

        if peak_period == 0.0:
            return VesselType.UNKNOWN, 0.0

        # Match to vessel type based on heave natural period
        best_match = VesselType.UNKNOWN
        best_confidence = 0.0

        for vessel_type, chars in VESSEL_CHARACTERISTICS.items():
            tn_min, tn_max = chars.heave_tn_range
            if tn_min <= peak_period <= tn_max:
                # Perfect match
                confidence = 1.0
                if confidence > best_confidence:
                    best_confidence = confidence
                    best_match = vessel_type
            elif peak_period < tn_min:
                # Below range - calculate proximity
                confidence = max(0, 1 - (tn_min - peak_period) / tn_min)
                if confidence > best_confidence:
                    best_confidence = confidence
                    best_match = vessel_type
            elif peak_period > tn_max:
                # Above range - calculate proximity
                confidence = max(0, 1 - (peak_period - tn_max) / tn_max)
                if confidence > best_confidence:
                    best_confidence = confidence
                    best_match = vessel_type

        return best_match, best_confidence

    def _validate_long_period_phases(
        self,
        periods: np.ndarray,
        headings: np.ndarray,
        rao_arrays: Dict[str, Dict[float, Tuple[np.ndarray, np.ndarray]]],
        characteristics: VesselTypeCharacteristics,
        amplitude_tolerance: float,
        phase_tolerance: float,
        phase_convention: PhaseConvention = PhaseConvention.ORCINA
    ) -> List[PhaseCheckResult]:
        """Validate phase angles at long periods against expected values.

        Args:
            periods: Array of wave periods.
            headings: Array of wave headings.
            rao_arrays: Dictionary of RAO data by DOF and heading.
            characteristics: Vessel type characteristics.
            amplitude_tolerance: Tolerance for amplitude checks (fraction).
            phase_tolerance: Tolerance for phase checks (degrees).
            phase_convention: Phase convention used in the data (ORCINA or ISO_6954).

        Returns:
            List of PhaseCheckResult for each DOF/heading combination.
        """
        results = []
        long_period_threshold = characteristics.long_period_threshold

        # Get expectations for the appropriate phase convention
        expectations_dict = get_long_period_expectations(phase_convention)

        # Find indices of long period data
        long_period_mask = periods >= long_period_threshold
        if not np.any(long_period_mask):
            # No long period data available - use longest available period
            longest_idx = np.argmax(periods)
            long_period_mask = np.zeros_like(periods, dtype=bool)
            long_period_mask[longest_idx] = True

        long_period_indices = np.where(long_period_mask)[0]

        for dof, dof_data in rao_arrays.items():
            if dof not in expectations_dict:
                continue

            dof_expectations = expectations_dict[dof]

            for heading in headings:
                if heading not in dof_data:
                    continue

                amp_array, phase_array = dof_data[heading]

                # Find nearest cardinal heading for expectations
                nearest_cardinal = self._find_nearest_heading(heading, list(dof_expectations.keys()))
                if nearest_cardinal is None:
                    continue

                expectation = dof_expectations[nearest_cardinal]
                if dof in _OBLIQUE_PROJECTION and heading % 90:
                    expectation = _oblique_expectation(dof, heading, phase_convention)
                if dof == "yaw" and heading % 90:
                    # Orcina RAO quality checks, slender hulls with rotations
                    # normalized by wave slope. Other hulls have no such limit.
                    if characteristics.vessel_type not in (VesselType.SHIP, VesselType.FPSO):
                        continue
                    projection = np.sin(2 * np.deg2rad(heading)) / 2
                    expectation = LongPeriodExpectation(
                        dof, heading, abs(projection), 180.0 if projection > 0 else 0.0, True
                    )

                # Get values at longest available period
                idx = long_period_indices[-1]  # Use longest period
                if idx >= len(amp_array):
                    continue

                actual_amplitude = amp_array[idx]
                actual_phase = self._normalize_phase(phase_array[idx])

                expected_amplitude = expectation.expected_amplitude
                expected_phase = expectation.expected_phase

                # Calculate errors
                if expected_amplitude > 0:
                    amplitude_error = abs(actual_amplitude - expected_amplitude) / expected_amplitude * 100
                else:
                    amplitude_error = actual_amplitude * 100  # Error relative to expected 0

                phase_error = abs(self._normalize_phase(actual_phase - expected_phase))

                # Determine status
                if expectation.is_active:
                    if amplitude_error <= amplitude_tolerance * 100 and phase_error <= phase_tolerance:
                        status = 'PASS'
                        message = f"Long period {dof} at {heading}° within tolerance"
                    elif amplitude_error <= amplitude_tolerance * 200 and phase_error <= phase_tolerance * 2:
                        status = 'WARNING'
                        message = f"Long period {dof} at {heading}° marginal (amp err: {amplitude_error:.1f}%, phase err: {phase_error:.1f}°)"
                    else:
                        status = 'FAIL'
                        message = f"Long period {dof} at {heading}° out of tolerance (amp err: {amplitude_error:.1f}%, phase err: {phase_error:.1f}°)"
                else:
                    # Inactive DOF - should have zero amplitude
                    if actual_amplitude < 0.1:
                        status = 'PASS'
                        message = f"Inactive {dof} at {heading}° correctly near zero"
                    elif actual_amplitude < 0.3:
                        status = 'WARNING'
                        message = f"Inactive {dof} at {heading}° has small residual amplitude {actual_amplitude:.3f}"
                    else:
                        status = 'FAIL'
                        message = f"Inactive {dof} at {heading}° has unexpected amplitude {actual_amplitude:.3f}"

                results.append(PhaseCheckResult(
                    dof=dof,
                    heading=heading,
                    period=periods[idx],
                    actual_amplitude=actual_amplitude,
                    actual_phase=actual_phase,
                    expected_amplitude=expected_amplitude,
                    expected_phase=expected_phase,
                    amplitude_error=amplitude_error,
                    phase_error=phase_error,
                    status=status,
                    message=message
                ))

        return results

    def _detect_and_validate_peaks(
        self,
        periods: np.ndarray,
        headings: np.ndarray,
        rao_arrays: Dict[str, Dict[float, Tuple[np.ndarray, np.ndarray]]],
        characteristics: VesselTypeCharacteristics
    ) -> List[PeakDetectionResult]:
        """Detect RAO peaks and validate against expected natural period ranges.

        Returns:
            List of PeakDetectionResult for each DOF/heading with detectable peaks.
        """
        results = []

        # Map DOF to expected range attribute
        dof_range_map = {
            'heave': characteristics.heave_tn_range,
            'pitch': characteristics.pitch_tn_range,
            'roll': characteristics.roll_tn_range,
        }

        for dof, dof_data in rao_arrays.items():
            expected_range = dof_range_map.get(dof)
            if expected_range is None:
                # Skip DOFs without defined natural period ranges (surge, sway, yaw)
                continue

            for heading in headings:
                if heading not in dof_data:
                    continue

                amp_array, phase_array = dof_data[heading]

                if len(amp_array) < 3:
                    continue

                # Find peaks using simple local maximum detection
                peak_indices = self._find_peaks(amp_array)

                if not peak_indices:
                    continue

                # Get the dominant peak (highest amplitude)
                dominant_idx = max(peak_indices, key=lambda i: amp_array[i])
                peak_period = periods[dominant_idx]
                peak_amplitude = amp_array[dominant_idx]

                # Calculate frequency
                peak_frequency = 2 * np.pi / peak_period if peak_period > 0 else 0.0

                # Get long period amplitude for amplification factor
                long_period_amp = amp_array[-1] if len(amp_array) > 0 else 1.0
                amplification_factor = peak_amplitude / long_period_amp if long_period_amp > 0 else float('inf')

                # Check if within expected range
                is_within = expected_range[0] <= peak_period <= expected_range[1]

                # Determine status
                if is_within:
                    status = 'PASS'
                    message = f"{dof.capitalize()} peak at {peak_period:.1f}s within expected range [{expected_range[0]:.1f}-{expected_range[1]:.1f}]s"
                else:
                    distance = min(
                        abs(peak_period - expected_range[0]),
                        abs(peak_period - expected_range[1])
                    )
                    if distance < 2.0:  # Within 2s of expected range
                        status = 'WARNING'
                        message = f"{dof.capitalize()} peak at {peak_period:.1f}s near expected range [{expected_range[0]:.1f}-{expected_range[1]:.1f}]s"
                    else:
                        status = 'FAIL'
                        message = f"{dof.capitalize()} peak at {peak_period:.1f}s outside expected range [{expected_range[0]:.1f}-{expected_range[1]:.1f}]s"

                results.append(PeakDetectionResult(
                    dof=dof,
                    heading=heading,
                    peak_period=peak_period,
                    peak_amplitude=peak_amplitude,
                    peak_frequency=peak_frequency,
                    is_within_expected_range=is_within,
                    expected_range=expected_range,
                    amplification_factor=amplification_factor,
                    status=status,
                    message=message
                ))

        return results

    @staticmethod
    def get_active_dofs_for_heading(heading: float) -> List[str]:
        """Determine which DOFs should be active for a given wave heading.

        Args:
            heading: Wave heading in degrees (0 = following, 90 = beam, 180 = head).

        Returns:
            List of DOF names that should be active at this heading.
        """
        # Normalize heading to 0-360
        heading = heading % 360

        # Define active DOFs by heading sector
        if heading < 22.5 or heading >= 337.5:
            # Following seas (0°): Surge, Heave, Pitch
            return ['surge', 'heave', 'pitch']
        elif 22.5 <= heading < 67.5 or 292.5 <= heading < 337.5:
            # Quartering following: All DOFs potentially active
            return ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']
        elif 67.5 <= heading < 112.5 or 247.5 <= heading < 292.5:
            # Beam seas (90°, 270°): Sway, Heave, Roll
            return ['sway', 'heave', 'roll']
        elif 112.5 <= heading < 157.5 or 202.5 <= heading < 247.5:
            # Quartering head: All DOFs potentially active
            return ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']
        elif 157.5 <= heading < 202.5:
            # Head seas (180°): Surge, Heave, Pitch
            return ['surge', 'heave', 'pitch']
        else:
            return ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']

    def _find_nearest_heading(
        self,
        heading: float,
        cardinal_headings: List[float]
    ) -> Optional[float]:
        """Find the nearest cardinal heading for expectations lookup."""
        if not cardinal_headings:
            return None

        # Normalize input heading
        heading = heading % 360

        min_diff = float('inf')
        nearest = None

        for cardinal in cardinal_headings:
            diff = abs(heading - cardinal)
            # Handle wraparound
            diff = min(diff, 360 - diff)
            if diff < min_diff:
                min_diff = diff
                nearest = cardinal

        return nearest

    @staticmethod
    def _normalize_phase(phase: float) -> float:
        """Normalize phase angle to -180 to 180 degrees."""
        phase = phase % 360
        if phase > 180:
            phase -= 360
        return phase

    @staticmethod
    def _find_peaks(arr: np.ndarray) -> List[int]:
        """Simple peak detection for 1D array.

        Returns indices of local maxima.
        """
        peaks = []
        for i in range(1, len(arr) - 1):
            if arr[i] > arr[i-1] and arr[i] > arr[i+1]:
                peaks.append(i)
        return peaks