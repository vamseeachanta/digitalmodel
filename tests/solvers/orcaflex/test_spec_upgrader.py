"""Tests for spec_upgrader model type detection."""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.common import fast_yaml
from digitalmodel.solvers.orcaflex.spec_upgrader import (
    DetectedModelType,
    DetectionResult,
    detect_model_type,
    upgrade_spec,
)

REPO_ROOT = Path(__file__).resolve().parents[3]
LIBRARY = REPO_ROOT / "docs" / "domains" / "orcaflex" / "library" / "model_library"


# ---------------------------------------------------------------------------
# Real spec file tests
# ---------------------------------------------------------------------------

@pytest.fixture(scope="module")
def riser_spec():
    path = LIBRARY / "a01_catenary_riser" / "spec.yml"
    if not path.exists():
        pytest.skip(f"Spec file not found: {path}")
    with open(path) as f:
        return fast_yaml.safe_load(f)


@pytest.fixture(scope="module")
def mooring_spec():
    path = LIBRARY / "c03_turret_moored_fpso" / "spec.yml"
    if not path.exists():
        pytest.skip(f"Spec file not found: {path}")
    with open(path) as f:
        return fast_yaml.safe_load(f)


@pytest.fixture(scope="module")
def pipeline_spec():
    path = LIBRARY / "m01_pipeline_lateral_buckling" / "spec.yml"
    if not path.exists():
        pytest.skip(f"Spec file not found: {path}")
    with open(path) as f:
        return fast_yaml.safe_load(f)


class TestRiserDetection:
    def test_detects_riser_type(self, riser_spec):
        result = detect_model_type(riser_spec)
        assert result.model_type == DetectedModelType.RISER

    def test_riser_confidence_above_threshold(self, riser_spec):
        result = detect_model_type(riser_spec)
        assert result.confidence >= 0.3

    def test_riser_has_evidence(self, riser_spec):
        result = detect_model_type(riser_spec)
        assert len(result.evidence) > 0


class TestMooringDetection:
    def test_detects_mooring_type(self, mooring_spec):
        result = detect_model_type(mooring_spec)
        assert result.model_type == DetectedModelType.MOORING

    def test_mooring_confidence_above_threshold(self, mooring_spec):
        result = detect_model_type(mooring_spec)
        assert result.confidence >= 0.3

    def test_mooring_has_evidence(self, mooring_spec):
        result = detect_model_type(mooring_spec)
        assert len(result.evidence) > 0


class TestPipelineDetection:
    def test_detects_pipeline_type(self, pipeline_spec):
        result = detect_model_type(pipeline_spec)
        assert result.model_type == DetectedModelType.PIPELINE

    def test_pipeline_confidence_above_threshold(self, pipeline_spec):
        result = detect_model_type(pipeline_spec)
        assert result.confidence >= 0.3

    def test_pipeline_has_evidence(self, pipeline_spec):
        result = detect_model_type(pipeline_spec)
        assert len(result.evidence) > 0


class TestGenericDetection:
    def test_empty_spec_returns_generic(self):
        result = detect_model_type({})
        assert result.model_type == DetectedModelType.GENERIC
        assert result.confidence == 0.0

    def test_empty_generic_returns_generic(self):
        result = detect_model_type({"generic": {}})
        assert result.model_type == DetectedModelType.GENERIC

    def test_ambiguous_spec_returns_generic(self):
        """A spec with no distinguishing features should return generic."""
        spec = {
            "generic": {
                "lines": [],
                "line_types": [],
                "vessels": [],
            }
        }
        result = detect_model_type(spec)
        assert result.model_type == DetectedModelType.GENERIC

    def test_no_generic_section(self):
        spec = {"metadata": {"name": "test"}, "environment": {}}
        result = detect_model_type(spec)
        assert result.model_type == DetectedModelType.GENERIC
        assert "No 'generic' section" in result.evidence[0]


class TestDetectionResult:
    def test_result_fields(self):
        result = DetectionResult(
            model_type=DetectedModelType.RISER,
            confidence=0.8,
            evidence=["has flex joint"],
        )
        assert result.model_type == DetectedModelType.RISER
        assert result.confidence == 0.8
        assert result.evidence == ["has flex joint"]

    def test_enum_values(self):
        assert DetectedModelType.RISER.value == "riser"
        assert DetectedModelType.MOORING.value == "mooring"
        assert DetectedModelType.PIPELINE.value == "pipeline"
        assert DetectedModelType.GENERIC.value == "generic"


class TestUpgradeSpec:
    def test_upgrade_without_generic_riser_is_invalid(self):
        with pytest.raises(ValueError, match="requires a generic section"):
            upgrade_spec({}, DetectedModelType.RISER)


class TestSyntheticSpecs:
    """Test with minimal synthetic specs to validate heuristic logic."""

    def test_synthetic_riser(self):
        spec = {
            "generic": {
                "vessels": [{"name": "FPSO", "vessel_type": "Tanker"}],
                "lines": [
                    {
                        "name": "Production Riser",
                        "properties": {
                            "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo": [
                                ["FPSO", 0, 0, -10.0, 0, 90, 0, None],
                                ["Anchored", 100, 0, 0.15, 0, 90, 0, None],
                            ],
                            "LineType, Length, TargetSegmentLength": [
                                ["Flex Riser", 120, 2],
                            ],
                        },
                    }
                ],
                "line_types": [
                    {"name": "Flex Riser", "category": "General"},
                ],
                "flex_joints": [{"name": "FJ1"}],
            }
        }
        result = detect_model_type(spec)
        assert result.model_type == DetectedModelType.RISER
        assert result.confidence >= 0.6

    def test_synthetic_mooring(self):
        spec = {
            "generic": {
                "vessels": [{"name": "Vessel1"}],
                "lines": [
                    {
                        "name": f"Leg{i}",
                        "properties": {
                            "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo": [
                                ["Vessel1", 0, 0, -5, 0, 90, 0, None],
                                ["Anchored", 500, 0, 0, 0, 90, 0, None],
                            ],
                        },
                    }
                    for i in range(1, 7)
                ],
                "line_types": [
                    {"name": "12in Chain", "category": "Chain"},
                    {"name": "Wire Rope", "category": "General"},
                ],
            }
        }
        result = detect_model_type(spec)
        assert result.model_type == DetectedModelType.MOORING
        assert result.confidence >= 0.5

    def test_synthetic_pipeline(self):
        spec = {
            "generic": {
                "vessels": [],
                "lines": [
                    {
                        "name": "Pipeline",
                        "properties": {
                            "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo": [
                                ["Anchored", 0, 0, 0.1, 0, 90, 0, None],
                                ["Anchored", 1000, 0, 0.1, 0, 90, 0, None],
                            ],
                            "LineType, Length, TargetSegmentLength": [
                                ["Pipeline type", 1000, 2.5],
                            ],
                        },
                    }
                ],
                "line_types": [
                    {
                        "name": "Pipeline type",
                        "properties": {"CoatingThickness": 0.03},
                    },
                ],
                "support_types": [{"name": "Sleeper"}],
            }
        }
        result = detect_model_type(spec)
        assert result.model_type == DetectedModelType.PIPELINE
        assert result.confidence >= 0.6


def test_riser_evidence_uses_global_elevations():
    # Orcina object connections. Vessel z + local z = -10, bed + offset = -100.
    key = "Connection, ConnectionX, ConnectionY, ConnectionZ"
    line = {"name": "L", "properties": {key: [["V", 0, 0, -10], ["Anchored", 0, 0, 0]]}}
    generic = {"vessels": [{"name": "V", "initial_position": [0, 0, 0]}], "lines": [line]}
    result = detect_model_type({"generic": generic, "environment": {"water": {"depth": 100}}})
    assert any("90.0m" in item for item in result.evidence)


def test_us_length_scored_in_metres():
    # International foot. 200 ft = 60.96 m, below the 100 m signal.
    line = {"name": "L", "properties": {"LineType, Length": [["T", 200]]}}
    result = detect_model_type({"generic": {"general_properties": {"UnitsSystem": "US"}, "lines": [line]}})
    assert result.model_type == DetectedModelType.GENERIC
    assert result.confidence == pytest.approx(0.15)


def test_length_uses_named_column():
    key = "LineType, NumberOfSegments, TargetSegmentLength, Length"
    line = {"name": "L", "properties": {key: [["T", 120, 2, 240], ["T", 60, 2, 120]]}}
    result = detect_model_type({"generic": {"lines": [line]}})
    assert any("360m" in item for item in result.evidence)  # 240 + 120


@pytest.mark.parametrize("bad", [None, "TBD", True, -100, float("inf"), 0])
def test_invalid_section_prevents_total(bad):
    line = {"name": "L", "properties": {"LineType, Length": [["T", 250], ["T", bad]]}}
    with pytest.raises(ValueError, match="Length"):
        detect_model_type({"generic": {"lines": [line]}})


def test_riser_span_with_offset_origins():
    # Top +3 - 10 = -7 m. Anchor +5 - 100 + 1 = -94 m.
    key = "Connection, ConnectionX, ConnectionY, ConnectionZ"
    line = {"properties": {key: [["Anchored", 0, 0, 1], ["V", 0, 0, -10]]}}
    generic = {"vessels": [{"name": "V", "initial_position": [0, 0, 3]}], "lines": [line]}
    env = {"water": {"depth": 100}, "raw_properties": {"WaterSurfaceZ": 5}}
    result = detect_model_type({"generic": generic, "environment": env})
    assert any("87.0m" in item for item in result.evidence)


def _riser_spec(key, rows, environment=None):
    line = {"name": "L", "properties": {key: rows}}
    generic = {"vessels": [{"name": "V", "initial_position": [0, 0, 0]}], "lines": [line]}
    env = {"water": {"depth": 100}} if environment is None else environment
    return detect_model_type({"generic": generic, "environment": env})


@pytest.mark.parametrize("key, rows", [
    ("Connection, ConnectionX, ConnectionY, ConnectionZ", [["V", 0, 0, -10], ["Anchored", 0, 0, 0]]),
    ("Connection, ConnectionX, ConnectionZ, ConnectionY", [["V", 0, -10, 0], ["Anchored", 0, 0, 0]]),
    ("ConnectionZ, Connection, ConnectionX, ConnectionY", [[-10, "V", 0, 0], [0, "Anchored", 0, 0]]),
])
def test_riser_span_reads_connection_z_by_header(key, rows):
    """Review round 2, point 5: vessel -10 m, anchor at the 100 m flat bed: 100 - 10 = 90 m."""
    assert any("spans 90.0m" in item for item in _riser_spec(key, rows).evidence)


def test_riser_span_absent_without_connection_z():
    result = _riser_spec("Connection, ConnectionX, ConnectionY", [["V", 0, 0], ["Anchored", 100, 0]])
    assert not any("spans" in item for item in result.evidence)


@pytest.mark.parametrize("raw", [{"SeabedType": "Profile"}, {"SeabedType": "flat"}])
def test_profile_seabed_supplies_no_span(raw):
    """Review round 2, point 6: a profile bed's elevation at the anchor is not resolved."""
    env = {"water": {"depth": 100}, "seabed": {"slope": 0}, "raw_properties": raw}
    result = _riser_spec("Connection, ConnectionX, ConnectionY, ConnectionZ",
                         [["V", 0, 0, 0], ["Anchored", 100, 0, 0]], env)
    assert not any("spans" in item for item in result.evidence)


def test_flat_seabed_still_supplies_span():
    env = {"water": {"depth": 100}, "seabed": {"slope": 0}, "raw_properties": {"SeabedType": "Flat"}}
    result = _riser_spec("Connection, ConnectionX, ConnectionY, ConnectionZ",
                         [["V", 0, 0, 0], ["Anchored", 100, 0, 0]], env)
    assert any("spans 100.0m" in item for item in result.evidence)


@pytest.mark.parametrize("z", [float("nan"), None, True, "~", np.timedelta64(1, "s"), 1 + 0j])
def test_invalid_connection_z_is_refused(z):
    with pytest.raises((ValueError, TypeError)):
        _riser_spec("Connection, ConnectionX, ConnectionY, ConnectionZ", [["V", 0, 0, z], ["Anchored", 0, 0, 0]])


@pytest.mark.parametrize("z", [np.int32(-10), np.float64(-10.0)])
def test_numpy_connection_z_is_accepted(z):
    result = _riser_spec("Connection, ConnectionX, ConnectionY, ConnectionZ", [["V", 0, 0, z], ["Anchored", 0, 0, 0]])
    assert any("spans 90.0m" in item for item in result.evidence)


def test_reviewer_reordered_header_gives_100_m():
    # Z column holds 0 for the vessel (Y holds -10): 0 - (0 - 100 + 0) = 100 m.
    result = _riser_spec("Connection, ConnectionX, ConnectionZ, ConnectionY",
                         [["V", 0, 0, -10], ["Anchored", 0, 0, 0]])
    assert any("spans 100.0m" in item for item in result.evidence)
