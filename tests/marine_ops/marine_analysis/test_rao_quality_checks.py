"""Unit tests for Displacement RAO Quality Checks.

ABOUTME: Tests for long period phase angle validation and peak period detection.
ABOUTME: Validates vessel type auto-detection and quality report generation.
"""

import pytest
import numpy as np
from pathlib import Path
import tempfile
import yaml

from digitalmodel.marine_ops.marine_analysis.rao_validators import (
    RAODataValidators,
    ValidationReport,
    VesselType,
    VesselTypeCharacteristics,
    VESSEL_CHARACTERISTICS,
    LongPeriodExpectation,
    LONG_PERIOD_EXPECTATIONS,
    PhaseCheckResult,
    PeakDetectionResult,
    DisplacementRAOQualityReport,
    PhaseConvention,
    _oblique_expectation,
)
from digitalmodel.marine_ops.marine_analysis.rao_quality_report import RAOQualityReportGenerator


_HEADER = (
    "RAOPeriodOrFrequency, RAOSurgeAmp, RAOSurgePhase, RAOSwayAmp, RAOSwayPhase, "
    "RAOHeaveAmp, RAOHeavePhase, RAORollAmp, RAORollPhase, RAOPitchAmp, RAOPitchPhase, "
    "RAOYawAmp, RAOYawPhase"
)


def create_synthetic_orcaflex_rao_data(
    vessel_type: str = "ship",
    n_periods: int = 20,
    headings: list = None
) -> dict:
    """Create synthetic OrcaFlex-format RAO data for testing.

    Args:
        vessel_type: Type of vessel to simulate ('ship', 'semi', 'spar', 'barge')
        n_periods: Number of period points
        headings: List of headings (default: [0, 90, 180, 270])

    Returns:
        Dictionary in OrcaFlex YAML format
    """
    if headings is None:
        headings = [0.0, 90.0, 180.0, 270.0]

    # Set vessel-specific natural periods
    if vessel_type == "ship":
        heave_tn, pitch_tn, roll_tn = 10.0, 6.0, 15.0
    elif vessel_type == "semi":
        heave_tn, pitch_tn, roll_tn = 20.0, 18.0, 20.0
    elif vessel_type == "spar":
        heave_tn, pitch_tn, roll_tn = 25.0, 50.0, 50.0
    elif vessel_type == "barge":
        heave_tn, pitch_tn, roll_tn = 10.0, 7.0, 12.0
    else:
        heave_tn, pitch_tn, roll_tn = 10.0, 6.0, 15.0

    # Create periods from 3s to 40s
    periods = np.linspace(3, 40, n_periods)

    raos_list = []

    for heading in headings:
        # Determine active DOFs
        is_head_following = heading < 45 or heading > 315 or (135 < heading < 225)
        is_beam = (45 <= heading <= 135) or (225 <= heading <= 315)

        data_rows = []
        for period in periods:
            row = [period]  # First element is period

            # Generate RAO values for each DOF (amp, phase pairs)
            # SURGE
            if is_head_following:
                surge_amp = 1.0 + 0.5 * np.exp(-((period - pitch_tn) / 3) ** 2)
                surge_phase = -90.0 if heading > 90 else 90.0
                if period > 25:
                    surge_amp = 1.0
            else:
                surge_amp = 0.05
                surge_phase = 0.0
            row.extend([surge_amp, surge_phase])

            # SWAY
            if is_beam:
                sway_amp = 1.0 + 0.3 * np.exp(-((period - roll_tn) / 3) ** 2)
                sway_phase = 90.0 if heading < 180 else -90.0
                if period > 25:
                    sway_amp = 1.0
            else:
                sway_amp = 0.05
                sway_phase = 0.0
            row.extend([sway_amp, sway_phase])

            # HEAVE (always active)
            heave_amp = 1.0 + 0.7 * np.exp(-((period - heave_tn) / 2) ** 2)
            heave_phase = 0.0
            if period > 25:
                heave_amp = 1.0
            row.extend([heave_amp, heave_phase])

            # ROLL
            if is_beam:
                roll_amp = 1.0 + 3.0 * np.exp(-((period - roll_tn) / 2) ** 2)
                roll_phase = 90.0 if heading < 180 else -90.0
                if period > 25:
                    roll_amp = 1.0
            else:
                roll_amp = 0.02
                roll_phase = 0.0
            row.extend([roll_amp, roll_phase])

            # PITCH
            if is_head_following:
                pitch_amp = 1.0 + 1.0 * np.exp(-((period - pitch_tn) / 2) ** 2)
                pitch_phase = 90.0 if heading > 90 else -90.0
                if period > 25:
                    pitch_amp = 1.0
            else:
                pitch_amp = 0.02
                pitch_phase = 0.0
            row.extend([pitch_amp, pitch_phase])

            # YAW (typically small)
            row.extend([0.01, 0.0])

            data_rows.append(row)

        raos_list.append({
            'RAODirection': heading,
            _HEADER: data_rows
        })

    return {
        'VesselTypes': [{
            'Name': f'Test {vessel_type.title()}',
            'Draughts': [{
                'Name': 'Draught1',
                'DisplacementRAOs': {
                    'RAOOrigin': [0, 0, 0],
                    'PhaseOrigin': [0, 0, 0],
                    'RAOs': raos_list
                }
            }]
        }]
    }


class TestVesselTypeDetection:
    """Tests for vessel type auto-detection."""

    def test_detect_ship_type(self):
        """Test detection of ship vessel type."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(
            rao_data, source_file="test_ship.yml"
        )

        assert report.vessel_type in [VesselType.SHIP, VesselType.FPSO, VesselType.BARGE]
        assert report.vessel_type_confidence > 0.3

    def test_detect_semi_type(self):
        """Test detection of semi-submersible vessel type."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="semi")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(
            rao_data, source_file="test_semi.yml"
        )

        assert report.vessel_type == VesselType.SEMI_SUBMERSIBLE
        assert report.vessel_type_confidence > 0.5

    def test_detect_spar_type(self):
        """Test detection of SPAR vessel type."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="spar")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(
            rao_data, source_file="test_spar.yml"
        )

        assert report.vessel_type in [VesselType.SPAR, VesselType.SEMI_SUBMERSIBLE]
        assert report.vessel_type_confidence > 0.3


class TestLongPeriodPhaseChecks:
    """Tests for long period phase angle validation."""

    def test_phase_checks_generated(self):
        """Test that phase checks are generated for all DOFs and headings."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(rao_data)

        assert len(report.phase_checks) > 0
        # Should have checks for multiple headings
        headings = set(c.heading for c in report.phase_checks)
        assert len(headings) >= 4

    def test_heave_phase_at_long_period(self):
        """Test heave phase approaches 0 degrees at long periods."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(rao_data)

        # Find heave checks
        heave_checks = [c for c in report.phase_checks if c.dof == 'heave']
        assert len(heave_checks) > 0

        # Heave at long periods should be near 0 degrees phase
        for check in heave_checks:
            if check.status == 'PASS':
                assert abs(check.actual_phase) < 30


class TestPeakDetection:
    """Tests for RAO peak period detection."""

    def test_peak_detection_generated(self):
        """Test that peak detection results are generated."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(rao_data)

        assert len(report.peak_checks) > 0

    def test_peak_period_positive(self):
        """Test that detected peak periods are positive."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(rao_data)

        for check in report.peak_checks:
            assert check.peak_period > 0
            assert check.peak_amplitude > 0


class TestComprehensiveQualityCheck:
    """Tests for comprehensive displacement RAO quality check."""

    def test_full_quality_check_ship(self):
        """Test full quality check for ship RAO data."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(
            rao_data, source_file="test_ship.yml"
        )

        assert isinstance(report, DisplacementRAOQualityReport)
        assert report.vessel_type in [VesselType.SHIP, VesselType.FPSO, VesselType.BARGE]
        assert report.total_checks > 0
        assert report.overall_status in ['PASS', 'WARNING', 'FAIL', 'UNKNOWN']
        assert 0 <= report.pass_rate <= 100

    def test_full_quality_check_semi(self):
        """Test full quality check for semi-submersible RAO data."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="semi")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(
            rao_data, source_file="test_semi.yml"
        )

        assert report.vessel_type == VesselType.SEMI_SUBMERSIBLE
        assert report.long_period_threshold == 30.0  # Semi threshold

    def test_quality_report_summary_statistics(self):
        """Test that summary statistics are calculated correctly."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(rao_data)

        # Check statistics consistency
        total = report.passed_checks + report.warning_checks + report.failed_checks
        assert total == report.total_checks

        # Check pass rate calculation
        if report.total_checks > 0:
            expected_rate = (report.passed_checks / report.total_checks) * 100
            assert report.pass_rate == pytest.approx(expected_rate, abs=0.1)


class TestActiveDOFDetermination:
    """Tests for active DOF determination by heading."""

    def test_head_seas_active_dofs(self):
        """Test active DOFs at head seas."""
        active = RAODataValidators.get_active_dofs_for_heading(180.0)

        assert 'surge' in active
        assert 'sway' not in active
        assert 'heave' in active
        assert 'roll' not in active
        assert 'pitch' in active
        assert 'yaw' not in active

    def test_beam_seas_active_dofs(self):
        """Test active DOFs at beam seas."""
        active = RAODataValidators.get_active_dofs_for_heading(90.0)

        assert 'surge' not in active
        assert 'sway' in active
        assert 'heave' in active
        assert 'roll' in active
        assert 'pitch' not in active
        assert 'yaw' not in active

    def test_quartering_seas_active_dofs(self):
        """Test all DOFs active at quartering seas."""
        active = RAODataValidators.get_active_dofs_for_heading(45.0)

        # All DOFs should be active at quartering seas
        assert len(active) == 6


class TestRAOQualityReportGenerator:
    """Tests for HTML report generation."""

    def test_html_report_generation(self):
        """Test that HTML report is generated correctly."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()
        report = validators.validate_displacement_rao_quality(rao_data)

        with tempfile.TemporaryDirectory() as tmpdir:
            generator = RAOQualityReportGenerator(output_dir=tmpdir)
            report_path = generator.generate_html_report(report, report_name="test_report")

            assert report_path.exists()
            assert report_path.suffix == '.html'

            # Check HTML content
            content = report_path.read_text()
            assert 'Displacement RAO Quality Report' in content
            assert 'Plotly' in content or 'plotly' in content

    def test_csv_export(self):
        """Test CSV export functionality."""
        rao_data = create_synthetic_orcaflex_rao_data(vessel_type="ship")
        validators = RAODataValidators()
        report = validators.validate_displacement_rao_quality(rao_data)

        with tempfile.TemporaryDirectory() as tmpdir:
            generator = RAOQualityReportGenerator(output_dir=tmpdir)
            csv_path = generator.export_csv_summary(report, report_name="test_summary")

            assert csv_path.exists()
            assert csv_path.suffix == '.csv'

            # Check CSV content
            content = csv_path.read_text()
            assert 'PHASE ANGLE CHECKS' in content
            assert 'PEAK PERIOD CHECKS' in content


class TestVesselCharacteristics:
    """Tests for vessel characteristics database."""

    def test_all_vessel_types_have_characteristics(self):
        """Test that all vessel types have defined characteristics."""
        for vessel_type in [VesselType.SHIP, VesselType.FPSO, VesselType.SEMI_SUBMERSIBLE,
                          VesselType.SPAR, VesselType.BARGE]:
            assert vessel_type in VESSEL_CHARACTERISTICS
            chars = VESSEL_CHARACTERISTICS[vessel_type]
            assert isinstance(chars, VesselTypeCharacteristics)
            assert chars.heave_tn_range[0] < chars.heave_tn_range[1]
            assert chars.pitch_tn_range[0] < chars.pitch_tn_range[1]
            assert chars.roll_tn_range[0] < chars.roll_tn_range[1]
            assert chars.long_period_threshold > 0

    def test_long_period_expectations_complete(self):
        """Test that long period expectations are defined for all DOFs."""
        dofs = ['surge', 'sway', 'heave', 'roll', 'pitch', 'yaw']
        key_headings = [0.0, 90.0, 180.0, 270.0]

        for dof in dofs:
            assert dof in LONG_PERIOD_EXPECTATIONS
            for heading in key_headings:
                assert heading in LONG_PERIOD_EXPECTATIONS[dof]
                exp = LONG_PERIOD_EXPECTATIONS[dof][heading]
                assert isinstance(exp, LongPeriodExpectation)


class TestEdgeCases:
    """Tests for edge cases and error handling."""

    def test_empty_rao_data(self):
        """Test handling of empty RAO data."""
        rao_data = {}
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(rao_data)

        # Should return report with error
        assert report.total_checks == 0
        assert len(report.validation.errors) > 0

    def test_missing_vessel_types(self):
        """Test handling of missing VesselTypes."""
        rao_data = {'VesselTypes': []}
        validators = RAODataValidators()

        report = validators.validate_displacement_rao_quality(rao_data)

        assert report.total_checks == 0
        assert len(report.validation.errors) > 0

    def test_phase_normalization(self):
        """Test phase normalization utility."""
        assert RAODataValidators._normalize_phase(0.0) == 0.0
        assert RAODataValidators._normalize_phase(180.0) == 180.0
        assert RAODataValidators._normalize_phase(270.0) == -90.0
        # Note: -180 normalizes to 180 (equivalent angles)
        assert RAODataValidators._normalize_phase(-180.0) == 180.0
        assert RAODataValidators._normalize_phase(360.0) == 0.0
        assert RAODataValidators._normalize_phase(450.0) == 90.0


class TestIntegrationWithRealData:
    """Integration tests using real RAO data files from the repository."""

    @pytest.fixture
    def real_semi_rao_path(self):
        """Path to real semi-submersible RAO file."""
        path = Path(__file__).parent.parent.parent.parent / \
               "docs/domains/orcawave/examples/L02 OC4 Semi-sub/L02 OC4 Semi-sub_orcaflex.yml"
        if path.exists():
            return path
        pytest.skip("Real RAO data file not found")

    @pytest.fixture
    def real_ship_rao_path(self):
        """Path to real ship RAO file."""
        path = Path(__file__).parent.parent.parent.parent / \
               "docs/domains/orcawave/L01_aqwa_benchmark/orcawave_001_ship_raos_rev2_matched.yml"
        if path.exists():
            return path
        pytest.skip("Real ship RAO data file not found")

    def test_real_semi_rao_quality_check(self, real_semi_rao_path):
        """Test quality check on real semi-submersible RAO data."""
        with open(real_semi_rao_path, 'r', encoding='utf-8') as f:
            rao_data = yaml.safe_load(f)

        validators = RAODataValidators()
        report = validators.validate_displacement_rao_quality(
            rao_data, source_file=str(real_semi_rao_path)
        )

        # Should detect as semi-submersible or similar
        assert report.vessel_type in [VesselType.SEMI_SUBMERSIBLE, VesselType.SPAR]
        assert report.total_checks > 0

        # Generate HTML report
        with tempfile.TemporaryDirectory() as tmpdir:
            generator = RAOQualityReportGenerator(output_dir=tmpdir)
            report_path = generator.generate_html_report(
                report, report_name="OC4_semi_quality"
            )
            assert report_path.exists()

    def test_real_data_report_structure(self, real_semi_rao_path):
        """Test that quality report has correct structure with real data."""
        with open(real_semi_rao_path, 'r', encoding='utf-8') as f:
            rao_data = yaml.safe_load(f)

        validators = RAODataValidators()
        report = validators.validate_displacement_rao_quality(
            rao_data, source_file=str(real_semi_rao_path)
        )

        # Verify report structure
        assert isinstance(report.phase_checks, list)
        assert isinstance(report.peak_checks, list)
        assert report.timestamp is not None
        assert report.source_file == str(real_semi_rao_path)

        # All phase checks should have valid structure
        for check in report.phase_checks:
            assert isinstance(check, PhaseCheckResult)
            assert check.status in ['PASS', 'WARNING', 'FAIL']

        # All peak checks should have valid structure
        for check in report.peak_checks:
            assert isinstance(check, PeakDetectionResult)
            assert check.status in ['PASS', 'WARNING', 'FAIL']


if __name__ == '__main__':
    pytest.main([__file__, '-v'])


def _ship_quality(entry, **units):
    vessel = dict(units, Draughts=[{"DisplacementRAOs": {"RAOs": [entry]}}])
    return RAODataValidators().validate_displacement_rao_quality(
        {"VesselTypes": [vessel]}, vessel_type=VesselType.SHIP
    )


@pytest.mark.parametrize("angle,lag", [(45, 180), (135, 0)])
def test_oblique_ship_yaw(angle, lag):
    # Orcina RAO quality checks, slender ship limit |sin(2 beta)| / 2.
    for amplitude, status in [(0, "FAIL"), (0.5, "PASS")]:
        row = [60] + [0, 0] * 5 + [amplitude, lag]
        report = _ship_quality({"RAODirection": angle, _HEADER: [row]})
        yaw = next(c for c in report.phase_checks if c.dof == "yaw")
        assert yaw.expected_amplitude == pytest.approx(0.5)
        assert yaw.expected_phase == lag
        assert yaw.status == status


@pytest.mark.parametrize("missing", [None, np.nan, np.inf])
def test_missing_resonance_sample_invalidates_quality(missing):
    report = _ship_quality(dict(Direction=0, Period=[5, 25, 16], Amplitude=[.2, 1, missing], Phase=[0]*3))
    assert not report.validation.is_valid
    assert report.overall_status != "PASS"
    assert not report.peak_checks


@pytest.mark.parametrize("axis,scale", [("frequency (Hz)", 1), ("frequency (rad/s)", 2*np.pi)])
def test_frequency_peak_in_seconds(axis, scale):
    # T = 1/f = 2 pi / omega. Keep the heave observation paired with its coordinate.
    report = _ship_quality(
        dict(Direction=0, Period=[scale*f for f in [.04, .10, .20]], Amplitude=[1, 1.6, .2], Phase=[0]*3),
        WavesReferredToBy=axis,
    )
    assert report.peak_checks[0].peak_period == pytest.approx(10)
    assert report.overall_status == "PASS"


def test_radian_phase_in_degrees():
    row = [25] + [0, 0]*2 + [1, np.pi/2] + [0, 0]*3
    report = _ship_quality({"RAODirection": 0, _HEADER: [row]},
                           RAOPhaseUnitsConvention="radians")
    heave = next(c for c in report.phase_checks if c.dof == "heave")
    assert heave.actual_phase == pytest.approx(90)
    assert heave.status == "FAIL"


def _yaw_at_60s(lag, **units):
    # Ship at 45 deg, one 60 s row; only yaw nonzero besides heave.
    row = [60, 1, -90, 0, 0, 1, 0, 0, 0, 1, 90, 0.5, lag]
    report = _ship_quality({"RAODirection": 45, _HEADER: [row]}, **units)
    return report, next((c for c in report.phase_checks if c.dof == "yaw"), None)


def test_dimensional_yaw_is_normalised_by_wave_slope():
    # Per unit amplitude: slope k a with k = omega^2 / g (deep water). At 60 s the
    # slope limit 0.5 is 0.5 * (2 pi / 60)^2 / 9.80665 * 180 / pi = 0.0320353 deg/m, so
    # 0.5 deg/m reads as 0.5 / 0.0640707 = 7.80388 per unit slope, 15.6 times the limit.
    report, yaw = _yaw_at_60s(180, RAOWaveUnit="amplitude", RAOResponseUnits="degrees")
    assert yaw.status == "FAIL"
    assert yaw.actual_amplitude == pytest.approx(7.803884, rel=1e-6)
    limit = 0.5 * (2 * np.pi / 60) ** 2 / 9.80665
    for units, value in [("degrees", np.rad2deg(limit)), ("radians", limit)]:
        row = [60, 1, -90, 0, 0, 1, 0, 0, 0, 1, 90, value, 180]
        report = _ship_quality({"RAODirection": 45, _HEADER: [row]},
                               RAOWaveUnit="amplitude", RAOResponseUnits=units)
        yaw = next(c for c in report.phase_checks if c.dof == "yaw")
        assert yaw.actual_amplitude == pytest.approx(0.5)
        assert yaw.status == "PASS"


@pytest.mark.parametrize("units", [
    dict(RAOWaveUnit="steepness"), dict(RAOWaveUnit=1), dict(RAOResponseUnits="grad"),
    dict(RAOWaveUnit="amplitude", RAOResponseUnits=None),
    dict(RAOPhaseRelativeToConvention="zero up-crossing"), dict(YawPositiveBow="up"),
    dict(SwayPositive=True),
])
def test_unconverted_conventions_are_refused(units):
    report, yaw = _yaw_at_60s(180, **units)
    assert not report.validation.is_valid and yaw is None


@pytest.mark.parametrize("units", [
    dict(YawPositiveBow="starboard"), dict(RAOPhaseRelativeToConvention="trough"),
])
def test_reversed_yaw_sign_or_phase_reference(units):
    # Either declaration reverses the phase by 180 deg: the expected lag at 45 deg is 0.
    assert _yaw_at_60s(180, **units)[1].status == "FAIL"
    assert _yaw_at_60s(0, **units)[1].status == "PASS"
    both = dict(YawPositiveBow="starboard", RAOPhaseRelativeToConvention="trough")
    assert _yaw_at_60s(180, **both)[1].status == "PASS"


def test_infinite_period_cannot_be_slope_normalised():
    row = [0, 1, -90, 0, 0, 1, 0, 0, 0, 1, 90, 0, 180]
    report = _ship_quality({"RAODirection": 45, _HEADER: [row]},
                           WavesReferredToBy="frequency (rad/s)", RAOWaveUnit="amplitude")
    assert not report.validation.is_valid


def test_duplicate_periods_are_refused():
    report = _ship_quality(dict(Direction=0, Period=[5, 16, 25, 16],
                                Amplitude=[.2, 1.6, 1, 1.6], Phase=[0] * 4))
    assert not report.validation.is_valid
    assert report.overall_status != "PASS"
    # Without the repeat the 16 s peak fails the 8-12 s ship band.
    report = _ship_quality(dict(Direction=0, Period=[5, 16, 25], Amplitude=[.2, 1.6, 1], Phase=[0] * 3))
    assert report.peak_checks[0].status == "FAIL"


@pytest.mark.parametrize("bad", [
    dict(Period=[5, True, 25]), dict(Period=["5", 16, 25]), dict(Period=[5, np.timedelta64(16, "s"), 25]),
    dict(Period=[5, 16j, 25]), dict(Amplitude=[.2, -1.6, 1]), dict(Amplitude=[.2, np.bool_(1), 1]),
    dict(Phase=[0, None, 0]), dict(Phase=[0, np.nan, 0]), dict(Direction=True), dict(Direction="0"),
    dict(Direction=np.nan), dict(Direction=None), dict(Period=np.ma.masked_array([5, 16, 25], [0, 1, 0])),
    dict(Period=[5, np.inf, 25]),
])
def test_invalid_samples_are_refused(bad):
    entry = dict(Direction=0, Period=[5, 16, 25], Amplitude=[.2, 1.6, 1], Phase=[0] * 3)
    entry.update(bad)
    assert not _ship_quality(entry).validation.is_valid


def test_numpy_integer_samples_are_accepted():
    entry = dict(Direction=np.int32(0), Period=np.array([5, 10, 25], dtype=np.int32),
                 Amplitude=[.2, 1.6, 1], Phase=np.zeros(3, dtype=np.int64))
    report = _ship_quality(entry)
    assert report.validation.is_valid and report.peak_checks[0].peak_period == 10


def test_repeated_direction_is_refused():
    entry = dict(Direction=0, Period=[5, 10, 25], Amplitude=[.2, 1.6, 1], Phase=[0] * 3)
    vessel = dict(Draughts=[{"DisplacementRAOs": {"RAOs": [entry, dict(entry, Amplitude=[.2, 1, 1])]}}])
    report = RAODataValidators().validate_displacement_rao_quality(
        {"VesselTypes": [vessel]}, vessel_type=VesselType.SHIP)
    assert not report.validation.is_valid


@pytest.mark.parametrize("angle_unit, pitch, yaw", [
    ("degrees", 0.0640706593, 0.0320353296),
    ("radians", 0.001118243958, 0.000559121979),
])
def test_us_rotations_use_slope_per_foot(angle_unit, pitch, yaw):
    # NIST SP 811 B.9 and the international foot. At T = 60 s, k = pi²/(900 g)
    # gives 0.00034084075845 rad/ft or 0.019528736945 deg/ft.
    # At 45 deg the long-wave surge, sway, roll and pitch are cos 45 = sin 45 = 0.70711.
    c = np.sqrt(0.5)
    row = [60, c, 90, c, 90, 1, 0, c * pitch, 90, c * pitch, -90, yaw, 180]
    entry = {"RAODirection": 45, _HEADER: [row]}
    vessel = dict(RAOWaveUnit="amplitude", RAOResponseUnits=angle_unit,
                  Draughts=[{"DisplacementRAOs": {"RAOs": [entry]}}])
    data = {"General": {"UnitsSystem": "US"}, "VesselTypes": [vessel]}
    validator = RAODataValidators()
    report = validator.validate_displacement_rao_quality(data, vessel_type=VesselType.SHIP)
    checks = {check.dof: check for check in report.phase_checks}
    assert checks["pitch"].actual_amplitude == pytest.approx(c * 3.28083990)
    assert checks["yaw"].actual_amplitude == pytest.approx(1.64041995)
    assert checks["yaw"].status == checks["pitch"].status == report.overall_status == "FAIL"

    # Expressing the same physical response per metre or per foot must agree.
    for index in (7, 9, 11):
        row[index] *= 0.3048
    converted = validator.validate_displacement_rao_quality(data, vessel_type=VesselType.SHIP)
    assert converted.overall_status == "PASS"


@pytest.mark.parametrize("system", ["User", "unknown", None, True, np.bool_(False), np.nan,
                                    np.ma.masked, np.timedelta64(1), np.datetime64("2026-01-01"), 1j])
def test_unsupported_length_units_are_refused(system):
    row = [60, 1, 90, 0, 0, 1, 0, 0, 0, 0.0640706593, -90, 0, 0]
    entry = {"RAODirection": 0, _HEADER: [row]}
    vessel = dict(RAOWaveUnit="amplitude", Draughts=[{"DisplacementRAOs": {"RAOs": [entry]}}])
    report = RAODataValidators().validate_displacement_rao_quality(
        {"General": {"UnitsSystem": system}, "VesselTypes": [vessel]}, vessel_type=VesselType.SHIP)
    assert not report.validation.is_valid and not report.phase_checks


def test_explicit_null_wave_unit_is_not_a_default():
    report, yaw = _yaw_at_60s(0, RAOWaveUnit=None, YawPositiveBow="starboard")
    assert not report.validation.is_valid and yaw is None
    assert _yaw_at_60s(0, YawPositiveBow="starboard")[1].status == "PASS"


@pytest.mark.parametrize("heading, surge, sway, roll, pitch", [
    (0, 90, 0, 0, -90), (180, -90, 0, 0, 90),
    (90, 0, 90, 90, 0), (270, 0, -90, -90, 0),
])
@pytest.mark.parametrize("sense, sign", [("lags", 1), ("leads", -1)])
def test_cardinal_phases_relative_to_trough(heading, surge, sway, roll, pitch, sense, sign):
    # Orcina, RAO quality checks, long waves. Active crest lags are +/-90°.
    # Changing to a trough reference adds half a cycle, reversing those signs.
    along = int(heading in (0, 180))
    beam = 1 - along
    row = [60, along, sign * surge, beam, sign * sway, 1, 180,
           beam, sign * roll, along, sign * pitch, 0, 0]
    entry = {"RAODirection": heading, _HEADER: [row]}
    units = dict(RAOPhaseConvention=sense, RAOPhaseRelativeToConvention="trough")
    assert _ship_quality(entry, **units).overall_status == "FAIL"
    for index in (2, 4, 8, 10):
        row[index] *= -1
    assert _ship_quality(entry, **units).overall_status == "PASS"


@pytest.mark.parametrize("first, second", [(0, 360), (np.int32(90), np.int32(-270)), (0.1, 360.1)])
def test_equivalent_directions_cannot_report_conflicting_peaks(first, second):
    entry = dict(Direction=first, Period=[5, 10, 25], Amplitude=[.2, 1.6, 1], Phase=[0] * 3)
    other = dict(entry, Direction=second, Amplitude=[.2, 3.2, 1])
    vessel = dict(Draughts=[{"DisplacementRAOs": {"RAOs": [entry, other]}}])
    report = RAODataValidators().validate_displacement_rao_quality(
        {"VesselTypes": [vessel]}, vessel_type=VesselType.SHIP)
    assert not report.validation.is_valid and not report.peak_checks


def test_incomplete_nested_table_cannot_pass_as_surge_only():
    # A nested table needs all six DOFs. A flat vector denotes heave.
    entry = dict(Direction=0, Period=[60], Amplitude=[[1]], Phase=[[90]])
    assert not _ship_quality(entry).validation.is_valid
    entry.update(Amplitude=[1], Phase=[0])
    assert _ship_quality(entry).overall_status == "PASS"


# Long-wave lags at oblique headings, crest reference (heading: surge, sway, roll,
# pitch, yaw). A negative axis projection reverses the lag by 180 deg.
_OBLIQUE_LAGS = {45: (90, 90, 90, -90, 180), 135: (-90, 90, 90, 90, 0),
                 225: (-90, -90, -90, 90, 180), 315: (90, -90, -90, -90, 0)}


def _oblique_row(heading, amplitude=np.sqrt(0.5), sign=1):
    surge, sway, roll, pitch, yaw = (sign * lag for lag in _OBLIQUE_LAGS[heading])
    return [60, amplitude, surge, amplitude, sway, 1, 0, amplitude, roll, amplitude, pitch, 0.5, yaw]


@pytest.mark.parametrize("heading", [45, 135, 225, 315])
def test_oblique_heading_projects_long_wave_motions(heading):
    entry = {"RAODirection": heading, _HEADER: [_oblique_row(heading)]}
    report = _ship_quality(entry)
    checks = {check.dof: check for check in report.phase_checks}
    for dof in ("surge", "sway", "roll", "pitch"):
        assert checks[dof].expected_amplitude == pytest.approx(0.70710678)
    assert report.overall_status == "PASS"
    # Cardinal (0 deg) values at 45 deg are 41.4 % or 100 % off the projection.
    entry[_HEADER] = [_oblique_row(heading, 1)]
    assert _ship_quality(entry).overall_status == "FAIL"
    entry[_HEADER] = [_oblique_row(heading, sign=-1)]
    assert _ship_quality(entry).overall_status == "FAIL"


def test_review_us_unit_example_at_45_degrees_fails():
    row = [60, 1, 90, 0, 0, 1, 0, 0, 0, 0.019528736945, -90, 0.009764368473, 180]
    entry = {"RAODirection": 45, _HEADER: [row]}
    vessel = dict(RAOWaveUnit="amplitude", RAOResponseUnits="degrees",
                  Draughts=[{"DisplacementRAOs": {"RAOs": [entry]}}])
    report = RAODataValidators().validate_displacement_rao_quality(
        {"General": {"UnitsSystem": "US"}, "VesselTypes": [vessel]}, vessel_type=VesselType.SHIP)
    errors = {c.dof: c.amplitude_error for c in report.phase_checks}
    # |1 - 0.707107| / 0.707107 = 41.42 %; an amplitude of 0 against 0.707107 is 100 % off.
    for dof, error in [("surge", 41.421356), ("pitch", 41.421356), ("sway", 100), ("roll", 100)]:
        assert errors[dof] == pytest.approx(error)
    assert report.overall_status == "FAIL"


def test_oblique_iso_leads_are_negated_lags():
    report = RAODataValidators().validate_displacement_rao_quality(
        {"VesselTypes": [dict(Draughts=[{"DisplacementRAOs": {"RAOs": [
            {"RAODirection": 45, _HEADER: [_oblique_row(45, sign=-1)]}]}}])]},
        vessel_type=VesselType.SHIP, phase_convention=PhaseConvention.ISO_6954)
    assert report.overall_status == "PASS"


@pytest.mark.parametrize("amplitude, lag, status, error_pct, phase_error", [
    (0.099, -90, "FAIL", 13.589761, 180),
    (0.08715574274765817, 90, "PASS", 0, 0),
    (0.08715574274765817, -90, "FAIL", 0, 180),
])
def test_near_cardinal_sway_and_roll(amplitude, lag, status, error_pct, phase_error):
    # Orcina, RAO quality checks, very long waves. At 5° sway and roll have
    # amplitude sin(5°) and lag +90°. Yaw has amplitude sin(10°) / 2.
    row = [60, 0.9961946981, 90, amplitude, lag, 1, 0,
           amplitude, lag, 0.9961946981, -90, 0.0868240888, 180]
    report = _ship_quality({"RAODirection": np.int32(5), _HEADER: [row]})
    checks = {check.dof: check for check in report.phase_checks}
    assert report.overall_status == status
    for dof in ("sway", "roll"):
        check = checks[dof]
        assert check.status == status
        assert check.expected_amplitude == pytest.approx(0.08715574274765817)
        assert check.expected_phase == 90
        assert check.amplitude_error == pytest.approx(error_pct)
        assert check.phase_error == phase_error


def test_near_beam_negative_projection_reverses_surge_and_pitch():
    # cos(95°) = -sin(5°), so the crest lags reverse.
    for dof, lag in [("surge", -90), ("pitch", 90)]:
        check = _oblique_expectation(dof, 95)
        assert check.is_active
        assert check.expected_amplitude == pytest.approx(0.08715574274765817)
        assert check.expected_phase == lag


@pytest.mark.parametrize("invalid", [True, np.bool_(True), np.nan, None, "45", 45j,
                                     np.timedelta64(45), np.datetime64("2026-01-01"), np.ma.masked])
def test_oblique_expectation_refuses_invalid_arguments(invalid):
    with pytest.raises((TypeError, ValueError)):
        _oblique_expectation("surge", invalid)
    with pytest.raises((TypeError, ValueError)):
        _oblique_expectation(invalid, 45)
    with pytest.raises((TypeError, ValueError)):
        _oblique_expectation("surge", 45, invalid)


def test_oblique_expectation_accepts_numpy_integer_heading():
    assert _oblique_expectation("pitch", np.int32(-45)).expected_phase == -90
    with pytest.raises(ValueError):
        _oblique_expectation("heave", 45)


def _rao_file(path, periods, amplitudes, extra=None):
    vessel = {"Draughts": [{"DisplacementRAOs": {"RAOs": [{
        "Direction": 0, "Period": periods, "Amplitude": amplitudes,
        "Phase": [0] * len(periods)}]}}]}
    vessel.update(extra or {})
    path.write_text(yaml.safe_dump({"VesselTypes": [vessel]}), encoding="utf-8")
    return path


@pytest.mark.parametrize("bad_periods, bad_amplitudes, extra", [
    ([5, 16, 25, 25], [0.2, 1.6, 1, 1], None),
    ([5, 16, 25], [0.2, 1.6, 1], {"RAOWaveUnit": None}),
    ([5, 16, 25], [0.2, -1.6, 1], None),
])
def test_cli_fails_a_file_whose_extraction_is_rejected(
        tmp_path, bad_periods, bad_amplitudes, extra):
    """Review round 5: a rejected file must not count as passed in the CLI."""
    import subprocess
    import sys

    script = Path(__file__).resolve().parents[3] / "scripts" / "rao_quality_check.py"
    bad = _rao_file(tmp_path / "bad.yml", bad_periods, bad_amplitudes, extra)
    ok = _rao_file(tmp_path / "ok.yml", [5, 10, 25], [0.2, 1.6, 1])
    report = RAODataValidators().validate_displacement_rao_quality(
        yaml.safe_load(bad.read_text()), vessel_type=VesselType.SHIP)
    assert report.overall_status == "UNKNOWN"

    run = subprocess.run(
        [sys.executable, str(script), str(bad), str(ok), "--vessel-type", "ship",
         "--fail-on-warning", "--no-report"],
        capture_output=True, text=True, cwd=tmp_path, timeout=120)
    assert "BATCH SUMMARY: 1/2 files passed" in run.stdout, run.stdout + run.stderr
    assert run.returncode == 1
    ok_only = subprocess.run(
        [sys.executable, str(script), str(ok), "--vessel-type", "ship",
         "--fail-on-warning", "--no-report", "-q"],
        capture_output=True, text=True, cwd=tmp_path, timeout=120)
    assert ok_only.returncode == 0, ok_only.stdout + ok_only.stderr


def test_displaced_phase_origin_cannot_pass_as_coincident():
    # Orcina, Vessel types: RAOs, RAO phase origin. At 30 s, k = (2*pi/30)^2/g
    # gives 0.256282637075 degrees/m, so 100 m changes the lead by -25.628264°.
    row = [0.20943951023931953, 1, -90, 0, 0, 1, 0, 0, 0, 0.2562826370750292, 90, 0, 0]
    disp = dict(RAOOrigin=np.zeros(3, dtype=np.int32), PhaseOrigin=[-100, 0, 0],
                RAOs=[{"RAODirection": 0, _HEADER: [row]}])
    vessel = dict(RAOWaveUnit="amplitude", RAOResponseUnits="degrees",
                  WavesReferredToBy="frequency (rad/s)", RAOPhaseConvention="leads",
                  Draughts=[{"DisplacementRAOs": disp}])
    data = {"General": {"UnitsSystem": "SI"}, "VesselTypes": [vessel]}
    check = RAODataValidators().validate_displacement_rao_quality
    report = check(data, vessel_type=VesselType.SHIP)
    assert report.overall_status == "UNKNOWN"
    assert not report.validation.is_valid and not report.phase_checks
    assert "PhaseOrigin" in report.validation.errors[0]

    disp["RAOOrigin"] = np.array([-100, 0, 0], dtype=np.int32)
    assert check(data, vessel_type=VesselType.SHIP).overall_status == "PASS"


@pytest.mark.parametrize("key", ["RAOOrigin", "PhaseOrigin"])
@pytest.mark.parametrize("origin", [
    None, [0, 0], [[0, 0, 0]], [0, 1, 0], [0, 0, None], [0, 0, np.nan], [0, 0, np.inf],
    [0, 0, False], [0, 0, np.bool_(False)], [0, 0, np.timedelta64(0, "s")],
    [0, 0, np.datetime64("2000-01-01")], [0, 0, 0j], [0, 0, "bad"],
    np.ma.array([0, 0, 0], mask=[False, False, True]),
])
def test_invalid_displacement_origin_is_refused(key, origin):
    entry = dict(Direction=90, Period=[30], Amplitude=[1], Phase=[0])
    disp = {"RAOOrigin": [0, 0, 0], "PhaseOrigin": [0, 0, 0], "RAOs": [entry]}
    disp[key] = origin
    vessel = {"Draughts": [{"DisplacementRAOs": disp}]}
    with pytest.raises(ValueError, match=key):
        RAODataValidators()._extract_orcaflex_raos({"VesselTypes": [vessel]})


# The second reader's round 7 row: ship, SI, per unit amplitude, 0 deg heading.
# At 60 s the slope is (2 pi / 60)^2 / 9.80665 rad/m = 0.064070659269 deg/m, so
# pitch 0.06407065926875728 deg/m is 1 per unit slope; surge +90, pitch -90 are lags.
_R7_ROW = [60, 1, 90, 0, 0, 1, 0, 0, 0, 0.06407065926875728, -90, 0, 0]


def _r7_quality(entry_keys, **units):
    entry = {**entry_keys, _HEADER: [list(_R7_ROW)]}
    return _ship_quality(entry, RAOWaveUnit="amplitude", **units)


@pytest.mark.parametrize("sense", [None, "unknown", "", " ", True, np.bool_(True), 1, np.int32(1),
                                   np.nan, 1j, np.timedelta64(1, "s"),
                                   np.datetime64("2026-01-01"), ["lags"]])
def test_invalid_phase_sense_is_refused(sense):
    # Orcina, Vessel types: Conventions. The phase sense decides lead or lag;
    # an explicit unreadable declaration is not the documented lags default.
    report = _r7_quality({"RAODirection": 0}, RAOPhaseConvention=sense)
    assert report.overall_status == "UNKNOWN"
    assert not report.validation.is_valid and not report.phase_checks
    assert "RAOPhaseConvention" in report.validation.errors[0]


@pytest.mark.parametrize("sense, status", [(None, "PASS"), ("lags", "PASS"), (" Lagging ", "PASS"),
                                           ("leads", "FAIL")])
def test_absent_or_valid_phase_sense(sense, status):
    units = {} if sense is None else dict(RAOPhaseConvention=sense)
    assert _r7_quality({"RAODirection": 0}, **units).overall_status == status


def test_missing_direction_is_refused():
    # Orcina, Vessel theory: RAO quality checks. Long-wave limits depend on the
    # wave direction, so a table without one cannot be checked.
    report = _r7_quality({}, RAOPhaseConvention="lags")
    assert report.overall_status == "UNKNOWN"
    assert not report.validation.is_valid and not report.phase_checks
    assert "direction" in report.validation.errors[0].lower()
    nested = dict(Period=[5, 10, 25], Amplitude=[.2, 1.6, 1], Phase=[0] * 3)
    assert not _ship_quality(nested).validation.is_valid


@pytest.mark.parametrize("heading, status", [(0, "PASS"), (90, "FAIL"), (180, "FAIL")])
def test_direction_decides_r7_row(heading, status):
    report = _r7_quality({"RAODirection": heading}, RAOPhaseConvention="lags")
    assert report.overall_status == status
    assert _r7_quality({"Direction": heading}).overall_status == status


def test_cli_fails_round7_invalid_files(tmp_path):
    import subprocess
    import sys

    script = Path(__file__).resolve().parents[3] / "scripts" / "rao_quality_check.py"
    files = []
    for name, entry, sense in [("null", {"RAODirection": 0}, None),
                               ("unknown", {"RAODirection": 0}, "unknown"),
                               ("nodir", {}, "lags")]:
        entry = {**entry, _HEADER: [list(_R7_ROW)]}
        vessel = dict(RAOWaveUnit="amplitude", RAOPhaseConvention=sense,
                      Draughts=[{"DisplacementRAOs": {"RAOs": [entry]}}])
        path = tmp_path / f"{name}.yml"
        path.write_text(yaml.safe_dump({"VesselTypes": [vessel]}))
        files.append(str(path))
    result = subprocess.run(
        [sys.executable, str(script), *files, "--vessel-type", "ship",
         "--fail-on-warning", "--no-report"],
        capture_output=True, text=True, cwd=tmp_path, timeout=120)
    assert result.returncode == 1, result.stdout + result.stderr
    assert "0/3 files passed" in result.stdout


_PITCH_FIRST = _HEADER.replace(
    "RAORollAmp, RAORollPhase, RAOPitchAmp, RAOPitchPhase",
    "RAOPitchAmp, RAOPitchPhase, RAORollAmp, RAORollPhase",
)
_LEADS_ROW = [60, 1, -90, 0, 0, 1, 0, 0, 0, _R7_ROW[9], 90, 0, 0]


def test_combined_table_uses_declared_motion_columns():
    # Orcina, Text data files. The header assigns the slope to roll, not pitch.
    entry = {"RAODirection": np.int32(0), _PITCH_FIRST: [_R7_ROW]}
    report = _ship_quality(entry, RAOWaveUnit="amplitude")
    checks = {c.dof: c for c in report.phase_checks}
    assert report.overall_status == "FAIL"
    assert checks["roll"].status == checks["pitch"].status == "FAIL"
    assert checks["roll"].actual_amplitude == pytest.approx(1)
    assert checks["pitch"].actual_amplitude == 0

    # Moving the observations with their names preserves the original PASS.
    entry[_PITCH_FIRST] = [_R7_ROW[:7] + _R7_ROW[9:11] + _R7_ROW[7:9] + _R7_ROW[11:]]
    assert _ship_quality(entry, RAOWaveUnit="amplitude").overall_status == "PASS"


@pytest.mark.parametrize("header", [
    "RAOPeriodOrFrequency, RAOSurgeAmp",
    _HEADER.replace(", RAOYawPhase", ""),
    _HEADER.replace("RAOYawPhase", "RAOPitchPhase"),
    _HEADER.replace("RAOYawPhase", "unknown"),
    _HEADER + ", extra",
], ids=["abbreviated", "missing", "duplicate", "unknown", "extra"])
def test_invalid_combined_header_cannot_pass_with_full_row(header):
    report = _ship_quality({"Direction": 0, header: [_R7_ROW]}, RAOWaveUnit="amplitude")
    assert report.overall_status == "UNKNOWN"
    assert not report.validation.is_valid and not report.phase_checks


def test_combined_table_moves_coordinate_and_pairs_by_name():
    # The short coordinate name occurs in FPSORAOs.yml.
    columns = _HEADER.replace("RAOPeriodOrFrequency", "RAOPeriodOrFreq").split(", ")
    entry = {"Direction": np.int32(0), ", ".join(reversed(columns)): [list(reversed(_R7_ROW))]}
    assert _ship_quality(entry, RAOWaveUnit="amplitude").overall_status == "PASS"


def test_combined_rows_cannot_hide_an_extra_column_or_table():
    entry = {"Direction": 0, _HEADER: [_R7_ROW + [0]]}
    assert _ship_quality(entry, RAOWaveUnit="amplitude").overall_status == "UNKNOWN"
    entry[_HEADER] = [_R7_ROW]
    entry[_PITCH_FIRST] = [_R7_ROW]
    assert _ship_quality(entry, RAOWaveUnit="amplitude").overall_status == "UNKNOWN"


def _draught(name, row, header=_HEADER):
    entry = {"RAODirection": 0, header: [row]}
    return {"Name": name, "DisplacementRAOs": {"RAOs": [entry]}}


def test_second_vessel_cannot_supply_phase_sense():
    first = dict(Name="A", RAOWaveUnit="amplitude", Draughts=[_draught("Low", _LEADS_ROW)])
    second = dict(first, Name="B", RAOPhaseConvention="leads")
    validate = RAODataValidators().validate_displacement_rao_quality
    assert validate({"VesselTypes": [first]}, vessel_type=VesselType.SHIP).overall_status == "FAIL"
    assert validate({"VesselTypes": [second]}, vessel_type=VesselType.SHIP).overall_status == "PASS"
    for vessels in ([first, second], [second, first]):
        report = validate({"VesselTypes": vessels}, vessel_type=VesselType.SHIP)
        assert report.overall_status == "UNKNOWN"
        assert not report.validation.is_valid and report.total_checks == 0
        assert "vessel" in report.validation.errors[0].lower()


def test_phase_sense_is_scoped_to_the_vessel():
    vessel = dict(RAOWaveUnit="amplitude", Draughts=[_draught("Low", _LEADS_ROW)])
    data = {"VesselTypes": [vessel], "Other": {"RAOPhaseConvention": "leads"}}
    report = RAODataValidators().validate_displacement_rao_quality(data, vessel_type=VesselType.SHIP)
    assert report.phase_convention == PhaseConvention.ORCINA
    assert report.overall_status == "FAIL"


def test_one_draught_cannot_pass_for_another():
    low, high = _draught("Low", _R7_ROW), _draught("High", _LEADS_ROW)
    for draughts, status in [([low], "PASS"), ([high], "FAIL"),
                             ([low, high], "UNKNOWN"), ([high, low], "UNKNOWN")]:
        vessel = dict(RAOWaveUnit="amplitude", RAOPhaseConvention="lags", Draughts=draughts)
        report = RAODataValidators().validate_displacement_rao_quality(
            {"VesselTypes": [vessel]}, vessel_type=VesselType.SHIP)
        assert report.overall_status == status
        if status == "UNKNOWN":
            assert not report.validation.is_valid and report.total_checks == 0
            assert "draught" in report.validation.errors[0].lower()


def test_cli_fails_round8_files(tmp_path):
    import subprocess
    import sys

    script = Path(__file__).resolve().parents[3] / "scripts" / "rao_quality_check.py"
    ship = dict(RAOWaveUnit="amplitude", RAOPhaseConvention="lags")
    first = dict(Name="A", RAOWaveUnit="amplitude", Draughts=[_draught("Low", _LEADS_ROW)])
    cases = {
        "columns": [dict(ship, Draughts=[_draught("Low", _R7_ROW, _PITCH_FIRST)])],
        "vessels": [first, dict(first, Name="B", RAOPhaseConvention="leads")],
        "draughts": [dict(ship, Draughts=[_draught("Low", _R7_ROW), _draught("High", _LEADS_ROW)])],
    }
    files = []
    for name, vessels in cases.items():
        path = tmp_path / f"{name}.yml"
        path.write_text(yaml.safe_dump({"VesselTypes": vessels}))
        files.append(str(path))
    result = subprocess.run(
        [sys.executable, str(script), *files, "--vessel-type", "ship",
         "--fail-on-warning", "--no-report"],
        capture_output=True, text=True, cwd=tmp_path, timeout=120)
    assert result.returncode == 1, result.stdout + result.stderr
    assert "0/3 files passed" in result.stdout
    assert result.stdout.count("NOT EVALUATED") == 2
