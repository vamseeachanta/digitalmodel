"""Tests for OrcaFlex YAML format validator.

Validates that the validator correctly identifies format issues
documented in CRITICAL_YAML_FORMAT_FINDINGS.md.
"""

from __future__ import annotations

import textwrap
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.yaml_validator import (
    OrcaFlexYAMLValidator,
    Severity,
    ValidationResult,
    _source_unit_selectors,
    validate_orcaflex_yaml,
)


@pytest.fixture
def validator() -> OrcaFlexYAMLValidator:
    return OrcaFlexYAMLValidator()


@pytest.fixture
def tmp_yaml(tmp_path):
    """Helper to write YAML content to a temp file and return its path."""
    def _write(content: str, name: str = "test.yml") -> Path:
        p = tmp_path / name
        p.write_text(textwrap.dedent(content))
        return p
    return _write


# -----------------------------------------------------------------------
# Flat YAML
# -----------------------------------------------------------------------


# Inputs that repeat a key with identical spelling. The strict profile
# refuses them before parsing; the default profile reads the last value.
_EXACT_REPEATS = {
    "General: {UnitsSystem: SI, unitsSystem: US, UnitsSystem: SI}",
    "General: {UnitsSystem: US}\ngeneral: {UnitsSystem: US}\nGeneral: {UnitsSystem: SI}",
    "General: {UnitsSystem: SI, UnitsSystem: User}",
}


def _exact_repeat(text):
    return text in _EXACT_REPEATS


@pytest.mark.parametrize("raw", [
    b"General: {UnitsSystem: SI}", True, np.bool_(True), np.int32(1),
    np.ma.masked, float("nan"), None, np.timedelta64(1, "s"),
    np.datetime64("2026-12-30"), 1j,
])
def test_unit_source_requires_yaml_text(raw):
    with pytest.raises(TypeError, match="raw_text"):
        _source_unit_selectors(raw)


@pytest.mark.parametrize("strict", [False, True])
class TestMixedCaseSections:
    def test_repeated_unit_merges_stop_before_geometry(self, tmp_yaml, strict):
        general = "<<: {General: {UnitsSystem: US}}\n<<: {general: {UnitsSystem: SI}}"
        # SafeLoader gives the later selector priority, but both profiles
        # reject duplicate merge keys before using those units for geometry.
        assert _source_unit_selectors(general) == ["US", "SI"]
        result = validate_orcaflex_yaml(tmp_yaml(general + "\n" + self.LINE), strict_profile=strict)
        assert not result.valid and not result.starting_shapes
        assert [(issue.property, issue.line) for issue in result.errors] == [("<<", 2)]

    @pytest.mark.parametrize("general", [
        "General: {UnitsSystem: SI}\ngeneral: {StageDuration: [10]}",
        "general: {UnitsSystem: SI}\nGeneral: {StageDuration: [10]}",
        "General: {UnitsSystem: US, unitsSystem: SI}",
        # Only the inherited lowercase block is replaced. SI still applies.
        "<<: {General: {UnitsSystem: SI}, general: {UnitsSystem: US}}\n"
        "general: {StageDuration: [10]}",
        # Within a merge list the earlier mapping wins, also for keys that
        # differ only in letter case (https://yaml.org/type/merge.html).
        "<<: [{General: {UnitsSystem: SI}}, {general: {UnitsSystem: US}}]",
        "<<: [{General: {UnitsSystem: SI}}, {General: {UnitsSystem: US}}]",
        "General: {<<: [{UnitsSystem: SI}, {unitssystem: US}]}",
        "General: {<<: [{UnitsSystem: SI}, {UnitsSystem: US}]}",
        "a: &a {General: {UnitsSystem: SI}}\nb: &b {general: {UnitsSystem: US}}\n<<: [*a, *b]",
        # A replaced key keeps its first dict position; the source order wins.
        "General: {<<: {UnitsSystem: US}, unitsSystem: US, UnitsSystem: SI}",
        "General: {UnitsSystem: SI, unitsSystem: US, UnitsSystem: SI}",
        "General: {UnitsSystem: US}\ngeneral: {UnitsSystem: US}\nGeneral: {UnitsSystem: SI}",
        # OrcaFlex compares names case-insensitively.
        "General: {UnitsSystem: SI, unitsSystem: si}",
        "General: {UnitsSystem: sI}",
    ])
    def test_effective_units_for_geometry(self, tmp_yaml, strict, general):
        # G0.6: (110 - 100) / 100 = 10%, exceeding the 0.1% limit.
        path = tmp_yaml(general + "\n" + self.LINE)
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        if strict and _exact_repeat(general):
            # The strict profile refuses a repeated exact key before parsing.
            assert not result.valid and not result.starting_shapes
            return
        arc, = (f for f in result.starting_shapes if f.check == "arc_length")
        assert not result.valid and arc.status == "FAIL"
        assert arc.actual == pytest.approx(0.10)
        assert arc.limit == pytest.approx(0.001)

    LINE = textwrap.dedent("""\
        Lines:
        - Name: L
          StaticsStep1: User specified
          StartingShapeX, StartingShapeY, StartingShapeZ:
          - [0, 0, 0]
          - [110, 0, 0]
          LineType, Length, NumberOfSegments:
          - [Chain, 100, 1]
    """)

    @pytest.mark.parametrize("general", [
        "<<: {General: {UnitsSystem: SI}}\nGeneral: {StageDuration: [10]}",
        "General: {StageDuration: [10]}\n<<: {General: {UnitsSystem: SI}}",
        "<<: {<<: {General: {UnitsSystem: SI}}, General: {StageDuration: [10]}}",
        "<<: [{General: {StageDuration: [10]}}, {General: {UnitsSystem: SI}}]",
        "Defaults: &d {General: {UnitsSystem: .nan}}\n<<: *d\nGeneral: {}",
    ])
    def test_replaced_general_supplies_no_units(self, tmp_yaml, strict, general):
        # An exact 100 m match still needs an effective SI selector.
        path = tmp_yaml(general + "\n" + self.LINE.replace("110", "100"))
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        checks = {f.check: f.status for f in result.starting_shapes}
        assert result.valid and "units" not in checks
        assert checks["arc_length"] == "NOT_EVALUATED"
        assert checks["sections"] == "NOT_EVALUATED"

    @pytest.mark.parametrize("value", [
        "Metric", "S I", "'SI '", "~", "1", "true", ".nan", "[SI]", "{SI: 1}", "2026-12-30",
    ])
    def test_unsupported_units_rejected(self, tmp_yaml, strict, value):
        path = tmp_yaml(f"General: {{UnitsSystem: SI, unitsSystem: {value}}}\n" + self.LINE)
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        units, = (f for f in result.starting_shapes if f.check == "units")
        arc, = (f for f in result.starting_shapes if f.check == "arc_length")
        assert not result.valid and units.status == "FAIL"
        assert arc.status == "NOT_EVALUATED"

    @pytest.mark.parametrize("general", [
        "General: {UnitsSystem: SI, unitsSystem: us}",
        "General: {UnitsSystem: SI, UnitsSystem: User}",
        "General: {StageDuration: [10]}",
        # The earlier merge entry (US) wins over a case variant (SI).
        "<<: [{General: {UnitsSystem: US}}, {general: {UnitsSystem: SI}}]",
        "General: {<<: [{UnitsSystem: US}, {unitssystem: SI}]}",
    ])
    def test_non_si_units_not_evaluated(self, tmp_yaml, strict, general):
        path = tmp_yaml(general + "\n" + self.LINE)
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        if strict and _exact_repeat(general):
            assert not result.valid and not result.starting_shapes
            return
        checks = {f.check: f.status for f in result.starting_shapes}
        assert "units" not in checks
        assert checks["arc_length"] == "NOT_EVALUATED"

    @pytest.mark.parametrize(("singular", "plural", "bad"), [
        ("Line", "lines", "StaticsStep1: User specified"),
        ("VesselType", "vesseltypes", "ReferenceOrigin: [0, 0, 0]"),
        ("LineType", "linetypes", "OD: 0.1"),
        ("Vessel", "vessels", "VesselType: T"),
    ])
    def test_singular_section_kept_beside_lowercase_plural(
            self, tmp_yaml, strict, singular, plural, bad):
        path = tmp_yaml(f"{singular}: [{{Name: A, {bad}}}]\n{plural}: [{{Name: B}}]")
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        assert not result.valid
        assert any(i.property == singular for i in result.errors)

    def test_singular_with_exact_plural_unchanged(self, tmp_yaml, strict):
        path = tmp_yaml("Line: [{Name: A}]\nLines: [{Name: B}]")
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        assert not any(i.property == "Line" for i in result.errors)

    @pytest.mark.parametrize(("section", "bad", "prop"), [
        ("Lines", "StaticsStep1: User specified", "StartingShape"),
        ("VesselTypes", "ReferenceOrigin: [0, 0, 0]", "ReferenceOrigin"),
    ])
    @pytest.mark.parametrize("lower_first", [True, False])
    def test_earlier_object_checked(self, tmp_yaml, strict, section, bad, prop, lower_first):
        first, second = (section.lower(), section) if lower_first else (section, section.lower())
        path = tmp_yaml(f"{first}: [{{Name: A, {bad}}}]\n{second}: [{{Name: B}}]")
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        assert not result.valid
        assert any(issue.property == prop for issue in result.errors)

    @pytest.mark.parametrize("objects", ["", "Lines: [{Name: L}]"])
    def test_top_level_wave_errors(self, tmp_yaml, strict, objects):
        path = tmp_yaml("general: {UnitsSystem: SI}\nWaveHs: 2.5\nWaterDepth: -2\n" + objects)
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        assert not result.valid
        assert {i.property for i in result.errors} == {"WaveHs", "WaterDepth"}

    @pytest.mark.parametrize("kind", ["Line", "Vessel"])
    @pytest.mark.parametrize("lower", [True, False])
    def test_collection_type_name(self, tmp_yaml, strict, kind, lower):
        section = kind.lower() if lower else kind
        path = tmp_yaml(f"{kind}Types: [{{Name: [T]}}]\n{section}s: [{{Name: A, {kind}Type: T}}]")
        result = validate_orcaflex_yaml(path, strict_profile=strict)
        assert not result.valid
        assert any(f"{kind}Types[0]" in i.message and "Name" in i.message for i in result.errors)


class TestValidFlatYAML:
    def test_minimal_valid_flat(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            General:
              UnitsSystem: SI
            Environment:
              WaterDepth: 300
        """)
        result = validator.validate_file(path)
        assert result.valid
        assert result.format_detected == "flat"
        assert len(result.errors) == 0

    def test_complete_flat_model(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            General:
              UnitsSystem: SI
              StageDuration:
                - 10
                - 100
            Environment:
              WaterDepth: 300
              WaveTrains:
                - Name: Wave 1
                  WaveType: JONSWAP
                  WaveDirection: 0
                  WaveHs: 2.5
                  WaveTz: 5.3
            VesselTypes:
              - Name: Simple_Buoy
                Length: 10
            LineTypes:
              - Name: Chain
                OD: 0.12
                EA: 407000e3
            Vessels:
              - Name: CALM_Buoy
                VesselType: Simple_Buoy
                Connection: Free
                InitialPosition: [0, 0, 0]
            Lines:
              - Name: Mooring1
                Connection: [CALM_Buoy, Anchored]
                LineType: [Chain]
                Length: [350]
        """)
        result = validator.validate_file(path)
        assert result.valid
        assert result.format_detected == "flat"
        assert len(result.errors) == 0


# -----------------------------------------------------------------------
# Valid include-based YAML
# -----------------------------------------------------------------------


class TestValidIncludeYAML:
    def test_include_based_format_detected(self, validator, tmp_yaml, tmp_path):
        # Create the referenced include files
        (tmp_path / "01_general.yml").write_text("StageDuration:\n  - 10\n  - 100\n")
        (tmp_path / "02_environment.yml").write_text("Environment:\n  WaterDepth: 300\n")

        path = tmp_yaml("""\
            - includefile: 01_general.yml
            - includefile: 02_environment.yml
        """)
        result = validator.validate_file(path)
        assert result.valid
        assert result.format_detected == "include-based"
        assert len(result.errors) == 0

    def test_missing_include_file_error(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            - includefile: nonexistent_file.yml
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("not found" in i.message for i in result.errors)


# -----------------------------------------------------------------------
# Hybrid format detection (ERROR case)
# -----------------------------------------------------------------------


class TestHybridFormatDetection:
    def test_hybrid_format_is_error(self, validator, tmp_yaml):
        """Mixed flat + includes must be flagged as error."""
        path = tmp_yaml("""\
            - includefile: 01_general.yml
            - General:
                UnitsSystem: SI
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert result.format_detected == "hybrid"
        assert any("Hybrid format" in i.message for i in result.errors)

    def test_list_with_non_include_items(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            - includefile: 01_general.yml
            - some_other_key: value
        """)
        result = validator.validate_file(path)
        assert not result.valid


# -----------------------------------------------------------------------
# Invalid properties
# -----------------------------------------------------------------------


class TestInvalidProperties:
    def test_implicit_variable_max_time_step(self, validator, tmp_yaml):
        """A null maximum is invalid; the conditional property itself exists."""
        path = tmp_yaml("""\
            General:
              StageDuration:
                - 10
                - 100
              ImplicitVariableMaxTimeStep: ~
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("ImplicitVariableMaxTimeStep" in i.message for i in result.errors)
        assert not any("does not exist" in i.message for i in result.errors)

    def test_category_type_invalid(self, validator, tmp_yaml):
        """CategoryType is not a valid LineType property."""
        path = tmp_yaml("""\
            LineTypes:
              - Name: MooringChain
                CategoryType: General
                OD: 0.084
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("CategoryType" in i.message for i in result.errors)

    def test_num_mooring_lines_invalid(self, validator, tmp_yaml):
        """NumMooringLines is not a valid OrcaFlex variable."""
        path = tmp_yaml("""\
            General:
              NumMooringLines: 6
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("NumMooringLines" in i.message for i in result.errors)


# -----------------------------------------------------------------------
# Wave properties at wrong level
# -----------------------------------------------------------------------


class TestWavePropertyPlacement:
    def test_wave_type_at_environment_level(self, validator, tmp_yaml):
        """WaveType must be inside WaveTrains, not at Environment level."""
        path = tmp_yaml("""\
            Environment:
              WaterDepth: 300
              WaveType: JONSWAP
              WaveHs: 2.5
        """)
        result = validator.validate_file(path)
        assert not result.valid
        errs = [i for i in result.errors if i.property in ("WaveType", "WaveHs")]
        assert len(errs) >= 2

    def test_wave_direction_at_environment_level(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            Environment:
              WaterDepth: 300
              WaveDirection: 0
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("WaveDirection" in i.message for i in result.errors)

    def test_correct_wave_trains_passes(self, validator, tmp_yaml):
        """Properly structured WaveTrains should pass."""
        path = tmp_yaml("""\
            Environment:
              WaterDepth: 300
              WaveTrains:
                - Name: Wave 1
                  WaveType: JONSWAP
                  WaveDirection: 0
                  WaveHs: 2.5
                  WaveTz: 5.3
                  WaveGamma: 3.3
        """)
        result = validator.validate_file(path)
        assert result.valid


# -----------------------------------------------------------------------
# VesselTypes / Vessels structure validation
# -----------------------------------------------------------------------


class TestVesselStructure:
    def test_inline_vessel_type_in_vessel(self, validator, tmp_yaml):
        """Vessel with inline VesselType dict is invalid."""
        path = tmp_yaml("""\
            Vessels:
              - Name: Vessel1
                VesselType:
                  Name: crowley650_atb
                  Length: 195.0
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("inline dict" in i.message.lower() or "string reference" in i.message.lower()
                    for i in result.errors)

    def test_vessel_type_as_string_passes(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            VesselTypes:
              - Name: Simple_Buoy
                Length: 10
            Vessels:
              - Name: CALM_Buoy
                VesselType: Simple_Buoy
        """)
        result = validator.validate_file(path)
        assert result.valid

    def test_singular_vessel_key_flagged(self, validator, tmp_yaml):
        """'Vessel:' (singular) should be flagged — OrcaFlex expects 'Vessels:'."""
        path = tmp_yaml("""\
            Vessel:
              - Name: Vessel1
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("Vessels" in i.message and "plural" in i.message for i in result.errors)

    def test_singular_line_type_key_flagged(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            LineType:
              - Name: Chain
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("LineTypes" in i.message for i in result.errors)

    def test_vessel_types_must_be_list(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            VesselTypes:
              Name: Single
              Length: 10
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("list" in i.message.lower() for i in result.errors)


# -----------------------------------------------------------------------
# Lines validation
# -----------------------------------------------------------------------


class TestLinesValidation:
    def test_lines_must_be_list(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            Lines:
              Name: Line1
        """)
        result = validator.validate_file(path)
        assert not result.valid

    def test_line_type_cross_reference_warning(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            LineTypes:
              - Name: Chain
                OD: 0.1
            Lines:
              - Name: Mooring1
                LineType: [WrongType]
        """)
        result = validator.validate_file(path)
        # Should warn (not error) since the type might be in an include
        assert any("WrongType" in i.message for i in result.warnings)


# -----------------------------------------------------------------------
# WaveTrains structure validation
# -----------------------------------------------------------------------


class TestWaveTrainsStructure:
    def test_wave_trains_not_list(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            Environment:
              WaterDepth: 300
              WaveTrains:
                WaveType: JONSWAP
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("WaveTrains must be a list" in i.message for i in result.errors)

    def test_wave_train_missing_name_warns(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            Environment:
              WaterDepth: 300
              WaveTrains:
                - WaveType: JONSWAP
                  WaveHs: 2.5
        """)
        result = validator.validate_file(path)
        assert result.valid  # Missing name is a warning, not an error
        assert any("Name" in i.message for i in result.warnings)


# -----------------------------------------------------------------------
# Edge cases
# -----------------------------------------------------------------------


class TestEdgeCases:
    def test_empty_file(self, validator, tmp_yaml):
        path = tmp_yaml("")
        result = validator.validate_file(path)
        assert not result.valid

    def test_nonexistent_file(self, validator, tmp_path):
        result = validator.validate_file(tmp_path / "does_not_exist.yml")
        assert not result.valid

    def test_invalid_yaml_syntax(self, validator, tmp_yaml):
        path = tmp_yaml("foo: [unclosed bracket")
        result = validator.validate_file(path)
        assert not result.valid
        assert any("parse error" in i.message.lower() for i in result.errors)

    def test_basefile_key_accepted(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            General:
              UnitsSystem: SI
            BaseFile: ../base_files/calm_buoy_simple_base.yml
        """)
        result = validator.validate_file(path)
        assert result.valid

    def test_negative_stage_duration_is_invalid(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            General:
              StageDuration:
                - -10
                - 100
        """)
        result = validator.validate_file(path)
        assert any("StageDuration[0]" in i.message for i in result.errors)

    def test_water_depth_non_numeric(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            Environment:
              WaterDepth: deep
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("numeric" in i.message.lower() for i in result.errors)


# -----------------------------------------------------------------------
# Directory validation
# -----------------------------------------------------------------------


class TestDirectoryValidation:
    def test_validate_directory(self, validator, tmp_path):
        (tmp_path / "good.yml").write_text(
            "General:\n  UnitsSystem: SI\nEnvironment:\n  WaterDepth: 300\n"
        )
        (tmp_path / "bad.yml").write_text(
            "Environment:\n  WaveType: JONSWAP\n"
        )
        result = validator.validate_directory(tmp_path)
        assert not result.valid
        assert any("WaveType" in i.message for i in result.errors)

    def test_validate_empty_directory(self, validator, tmp_path):
        result = validator.validate_directory(tmp_path)
        assert not result.valid
        assert any("No YAML files" in i.message for i in result.errors)


# -----------------------------------------------------------------------
# Convenience function
# -----------------------------------------------------------------------


class TestConvenienceFunction:
    def test_validate_file(self, tmp_yaml):
        path = tmp_yaml("""\
            General:
              UnitsSystem: SI
            Environment:
              WaterDepth: 100
        """)
        result = validate_orcaflex_yaml(path)
        assert result.valid

    def test_validate_directory(self, tmp_path):
        (tmp_path / "model.yml").write_text(
            "General:\n  UnitsSystem: SI\n"
        )
        result = validate_orcaflex_yaml(tmp_path)
        assert result.valid


# -----------------------------------------------------------------------
# Fragment validation
# -----------------------------------------------------------------------


class TestFragmentValidation:
    def test_bare_wave_properties_at_top_level(self, validator, tmp_yaml):
        """Fragment files with bare wave properties should error."""
        path = tmp_yaml("""\
            WaveType: JONSWAP
            WaveDirection: 0
            WaveHs: 3.5
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("WaveType" in i.message for i in result.errors)

    def test_valid_fragment(self, validator, tmp_yaml):
        """A valid stages fragment should pass."""
        path = tmp_yaml("""\
            StageDuration:
              - 10
              - 100
            StaticsMinDamping: 5
            DynamicsSolutionMethod: Implicit time domain
        """)
        result = validator.validate_file(path)
        assert result.valid
        assert result.format_detected == "fragment"

    def test_fragment_with_invalid_property(self, validator, tmp_yaml):
        path = tmp_yaml("""\
            StageDuration:
              - 10
              - 100
            ImplicitVariableMaxTimeStep: ~
        """)
        result = validator.validate_file(path)
        assert not result.valid
        assert any("ImplicitVariableMaxTimeStep" in i.message for i in result.errors)
        assert not any("does not exist" in i.message for i in result.errors)

    def test_fragment_unknown_property_flagged(self, validator, tmp_yaml):
        """Typo'd / invented fragment properties are flagged via whitelists.

        Regression: VALID_FRAGMENT_TOP_LEVEL / KNOWN_GENERAL_PROPS /
        KNOWN_ENVIRONMENT_PROPS were defined but never referenced, so a
        fragment with 'StageDurations' (typo) or 'ImplicitTimeStep'
        (invented) validated clean with zero issues.
        """
        path = tmp_yaml("""\
            StageDurations:
              - 8
              - 16
            ImplicitTimeStep: 0.1
        """)
        result = validator.validate_file(path)
        assert result.format_detected == "fragment"
        flagged = [i.property for i in result.warnings]
        assert "StageDurations" in flagged
        assert "ImplicitTimeStep" in flagged

    def test_fragment_known_props_not_flagged(self, validator, tmp_yaml):
        """Whitelisted General/Environment fragment props raise no issues."""
        path = tmp_yaml("""\
            StageDuration:
              - 10
              - 100
            UnitsSystem: SI
            WaterDepth: 300
            RefCurrentSpeed: 0.5
        """)
        result = validator.validate_file(path)
        assert result.valid
        assert result.issues == []


# -----------------------------------------------------------------------
# ValidationResult properties
# -----------------------------------------------------------------------


class TestValidationResultAPI:
    def test_errors_property(self):
        result = ValidationResult(valid=False)
        result.add(Severity.ERROR, "err1")
        result.add(Severity.WARNING, "warn1")
        result.add(Severity.INFO, "info1")
        assert len(result.errors) == 1
        assert len(result.warnings) == 1

    def test_str_representation(self):
        from digitalmodel.solvers.orcaflex.yaml_validator import ValidationIssue
        issue = ValidationIssue(
            Severity.ERROR, "Bad property", file="test.yml", property="Foo"
        )
        s = str(issue)
        assert "[ERROR]" in s
        assert "test.yml" in s
        assert "Foo" in s


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("text, prop", [
    ("General: {ImplicitConstantTimeStep: 0}", "ImplicitConstantTimeStep"),
    ("General: {ImplicitConstantTimeStep: .inf}", "ImplicitConstantTimeStep"),
    ("General: {ImplicitConstantTimeStep: true}", "ImplicitConstantTimeStep"),
    *[(f"General: {{StageDuration: [10, {value}]}}", "StageDuration")
      for value in (".nan", "bad", "true", "0", "-20")],
    ("StageDuration: [10, 0]", "StageDuration"),
    ("General: {InnerTimeStep: 0.01, DynamicsSolutionMethod: Explicit}", "InnerTimeStep"),
    ("General: {DynamicsSolutionMethod: Explicit, ImplicitUseVariableTimeStep: No}",
     "ImplicitUseVariableTimeStep"),
    ("General: {ImplicitUseVariableTimeStep: Yes, ImplicitConstantTimeStep: 0.1}",
     "ImplicitConstantTimeStep"),
    ("General: {DynamicsSolutionMethod: Explicit time domain, ImplicitConstantTimeStep: 0.1}",
     "ImplicitConstantTimeStep"),
    ("Lines: [{Name: L, LineType: [Chain], Length: [100]}]\nLineTypes: [{Name: Chain}]",
     "LineType"),
    # Second-reader round 2, point 1: native combined tables, any column order,
    # and numeric names all need a preceding LineTypes definition.
    ("Lines:\n  - Name: L\n    LineType, Length, TargetSegmentLength:\n"
     "      - [Chain, 100, 5]\nLineTypes:\n  - Name: Chain", "LineType"),
    ("Lines:\n  - Name: L\n    Length, TargetSegmentLength, LineType:\n"
     "      - [100, 5, Chain]\n      - [50, 2, Rope]\nLineTypes: [{Name: Rope}]", "LineType"),
    ("Lines: [{Name: L, LineType: [7], Length: [100]}]\nLineTypes: [{Name: 7}]", "LineType"),
    ("Lines: [{Name: L, 'LineType,Length': [[7, 100]]}]\nLineTypes: [{Name: 7}]", "LineType"),
    ("VesselTypes: [{Name: Hull, IncludeFile: missing.yml}]", "IncludeFile"),
    ('- includefile: ""', "includefile"),
    ("- includefile: .", "includefile"),
    ("LineTypes: [{Name: [chain]}]\nLines: [{Name: L, LineType: [chain]}]", "Name"),
    ("VesselTypes: [{Name: {}}]\nVessels: [{Name: V}]", "Name"),
    ("6DBuoys: [{Name: []}]\nLines: []", "Name"),
    ("Turbines: true", "Turbines"),
])
def test_invalid_model_has_property_error(tmp_yaml, strict, text, prop):
    result = validate_orcaflex_yaml(
        tmp_yaml(text), strict_profile=strict, target_orcaflex_version="12.0"
    )
    assert not result.valid
    assert any(issue.property == prop for issue in result.errors)


def test_active_method_local_type_and_nested_file(tmp_path, tmp_yaml):
    (tmp_path / "hull.yml").write_text("Draughts: []\n", encoding="utf-8")
    path = tmp_yaml("""\
        General: {DynamicsSolutionMethod: Explicit, InnerTimeStep: 0.01}
        VesselTypes: [{Name: Hull, IncludeFile: hull.yml}]
        LineTypes: [{Name: Chain}]
        Lines: [{Name: L, LineType: [Chain], Length: [100]}]
    """)
    assert validate_orcaflex_yaml(path, strict_profile=True).valid


@pytest.mark.parametrize("strict", [False, True])
def test_combined_line_table_after_definition_is_valid(tmp_yaml, strict):
    path = tmp_yaml("""\
        LineTypes: [{Name: Chain}, {Name: 7}]
        Lines:
          - Name: L
            Length, LineType, TargetSegmentLength:
              - [100, Chain, 5]
              - [50, 7, 2]
    """)
    result = validate_orcaflex_yaml(path, strict_profile=strict)
    assert result.valid, result.errors
    assert not any(issue.property == "LineType" for issue in result.issues)


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("directive", ["BaseFile: hull.yml", "IncludeFile: hull.yml"])
def test_later_base_file_cannot_change_earlier_active_method(tmp_path, tmp_yaml, strict, directive):
    """Second-reader round 2, point 2. The 0.01 s inner step is read while the
    default implicit method is active; a later base file cannot change that."""
    (tmp_path / "hull.yml").write_text("Draughts: []\n", encoding="utf-8")
    later = tmp_yaml(
        "General: {InnerTimeStep: 0.01, DynamicsSolutionMethod: Explicit}\n" + directive
    )
    result = validate_orcaflex_yaml(later, strict_profile=strict)
    assert any(issue.property == "InnerTimeStep" for issue in result.errors)
    earlier = tmp_yaml(
        directive + "\nGeneral: {InnerTimeStep: 0.01, DynamicsSolutionMethod: Explicit}"
    )
    result = validate_orcaflex_yaml(earlier, strict_profile=strict)
    assert not any(issue.property == "InnerTimeStep" for issue in result.errors)


# Second-reader round 3 ------------------------------------------------------

@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("text", [
    # Point 1: an indexed LineType assignment needs a preceding definition.
    "Lines:\n  - Name: L\n    NumberOfSections: 1\n    LineType[1]: Chain\n"
    "    Length[1]: 100\nLineTypes:\n  - Name: Chain",
    "Lines: [{Name: L, 'LineType[ 2 ]': 7}]\nLineTypes: [{Name: 7}]",
])
def test_indexed_line_type_before_definition_is_invalid(tmp_yaml, strict, text):
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert not result.valid
    assert any(i.property == "LineType" and "before its definition" in i.message
               for i in result.errors)


@pytest.mark.parametrize("strict", [False, True])
def test_indexed_line_type_after_definition_is_valid(tmp_yaml, strict):
    path = tmp_yaml("LineTypes: [{Name: Chain}]\n"
                    "Lines: [{Name: L, NumberOfSections: 1, 'LineType[1]': Chain, "
                    "'Length[1]': 100}]\n")
    result = validate_orcaflex_yaml(path, strict_profile=strict)
    assert result.valid, result.errors


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("text", [
    # Point 2: each indexed stage duration must be finite and positive.
    *[f"General:\n  StageCount: 3\n  StageDuration[3]: {value}"
      for value in ("-20", ".nan", ".inf", "0", "true", "bad", "~", "2026-01-01", "[1]")],
    "StageDuration[1]: 0",
    "StageDuration[1]: .nan",
])
def test_indexed_stage_duration_must_be_finite_positive(tmp_yaml, strict, text):
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert not result.valid
    assert any(i.property == "StageDuration" for i in result.errors)


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("text", [
    "General:\n  StageCount: 3\n  StageDuration[1]: 10\n  StageDuration[3]: 0.5",
    "StageDuration[2]: 20",
])
def test_positive_indexed_stage_duration_is_valid(tmp_yaml, strict, text):
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert result.valid, result.errors
    assert not any(i.property.startswith("StageDuration") for i in result.issues)


@pytest.mark.parametrize("text", [
    # Point 3: the earlier assignment is read under the method active then.
    "General: {InnerTimeStep: 0.01}\nGeneral: {DynamicsSolutionMethod: Explicit}",
    "General: {DynamicsSolutionMethod: Implicit}\nGeneral: {InnerTimeStep: 0.01}",
    "General: {DynamicsSolutionMethod: Explicit}\nGeneral: {ImplicitConstantTimeStep: 0.1}",
])
def test_repeated_general_keeps_source_order_context(tmp_yaml, text):
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert not result.valid
    assert any("conflicts with the active solution method" in i.message
               for i in result.errors)


@pytest.mark.parametrize("text", [
    "General: {DynamicsSolutionMethod: Explicit}\nGeneral: {InnerTimeStep: 0.01}",
    "General: {DynamicsSolutionMethod: Implicit}\nBaseFile: hull.yml\n"
    "General: {InnerTimeStep: 0.01}",
])
def test_repeated_general_with_consistent_context_has_no_conflict(tmp_path, tmp_yaml, text):
    (tmp_path / "hull.yml").write_text("Draughts: []\n", encoding="utf-8")
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert not any("conflicts" in i.message for i in result.issues), result.issues


@pytest.mark.parametrize("text", [
    # Point 4: every source occurrence of an include directive is checked.
    "includefile: missing.yml\nincludefile: hull.yml",
    "VesselTypes:\n  - Name: Hull\n    IncludeFile: missing.yml\n    IncludeFile: hull.yml",
    "- includefile: missing.yml\n  includefile: hull.yml",
])
def test_later_include_cannot_hide_missing_earlier_file(tmp_path, tmp_yaml, text):
    (tmp_path / "hull.yml").write_text("Draughts: []\n", encoding="utf-8")
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert not result.valid
    assert any("missing.yml" in i.message for i in result.errors)


def test_repeated_existing_includes_remain_valid(tmp_path, tmp_yaml):
    (tmp_path / "hull.yml").write_text("Draughts: []\n", encoding="utf-8")
    (tmp_path / "rao.yml").write_text("Draughts: []\n", encoding="utf-8")
    path = tmp_yaml("VesselTypes:\n  - Name: Hull\n    IncludeFile: hull.yml\n"
                    "    IncludeFile: rao.yml\n")
    assert validate_orcaflex_yaml(path).valid


# Second-reader round 4 ------------------------------------------------------

@pytest.mark.parametrize("text", [
    # Point 1: a repeated General section or key cannot hide an earlier duration.
    "General: {StageDuration: [-20, 50]}\nGeneral: {ImplicitConstantTimeStep: 0.1}",
    "General:\n  StageDuration[1]: .nan\n  StageDuration[1]: 10",
    "General: {StageDuration: [10, 50]}\nGeneral: {StageDuration: [10, .nan]}",
])
def test_repeated_general_checks_every_stage_duration(tmp_yaml, text):
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert not result.valid
    assert any(i.property == "StageDuration" for i in result.errors)


def test_repeated_lines_reference_checked_at_each_occurrence(tmp_yaml):
    # Point 2: the first Lines section precedes the LineTypes definition.
    text = ("Lines: [{Name: L, LineType: [Chain]}]\nLineTypes: [{Name: Chain}]\n"
            "Lines: [{Name: Later}]")
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert not result.valid
    assert any(i.property == "LineType" and "before its definition" in i.message
               for i in result.errors)


def test_repeated_lines_after_definition_is_valid(tmp_yaml):
    text = ("LineTypes: [{Name: Chain}]\nLines: [{Name: A, LineType: [Chain]}]\n"
            "Lines: [{Name: B, LineType: [Chain]}]")
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert not any(i.property == "LineType" for i in result.issues), result.issues


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("text, prop", [
    # Point 3: table indices are one-based and bounded by a known row count.
    ("General: {StageCount: 2, 'StageDuration[0]': 10}", "StageDuration"),
    ("General: {StageCount: 2, 'StageDuration[3]': 10}", "StageDuration"),
    ("General: {StageDuration: [10, 20], 'StageDuration[3]': 10}", "StageDuration"),
    ("StageDuration[0]: 10", "StageDuration"),
    ("LineTypes: [{Name: Chain}]\n"
     "Lines: [{Name: L, NumberOfSections: 1, 'LineType[0]': Chain}]", "LineType"),
    ("LineTypes: [{Name: Chain}]\n"
     "Lines: [{Name: L, NumberOfSections: 1, 'LineType[2]': Chain}]", "LineType"),
])
def test_out_of_range_table_index_is_invalid(tmp_yaml, strict, text, prop):
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert not result.valid
    assert any(i.property == prop and "index" in i.message for i in result.errors)


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("text", [
    "General: {StageCount: 2, 'StageDuration[2]': 10}",
    "General: {StageDuration: [10, 20], 'StageDuration[2]': 30}",
    "LineTypes: [{Name: Chain}]\n"
    "Lines: [{Name: L, NumberOfSections: 2, 'LineType[2]': Chain}]",
])
def test_in_range_table_index_is_valid(tmp_yaml, strict, text):
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert result.valid, result.errors


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("durations", ["StageDuration: [10, 100]", "StageDuration[1]: 10"])
def test_frequency_domain_rejects_stage_durations(tmp_yaml, strict, durations):
    # Point 4: stage durations are unavailable in a frequency-domain analysis.
    text = f"General:\n  DynamicsSolutionMethod: Frequency domain\n  {durations}"
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert not result.valid
    assert any(i.property == "StageDuration" and "Frequency domain" in i.message
               for i in result.errors)


def test_stage_durations_before_frequency_domain_are_read_earlier(tmp_yaml):
    text = "General:\n  StageDuration: [10, 100]\n  DynamicsSolutionMethod: Frequency domain"
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert not any("Frequency domain" in i.message for i in result.issues), result.issues


@pytest.mark.parametrize("first", [
    "{DynamicsSolutionMethod: Explicit}", "{ImplicitUseVariableTimeStep: No}",
])
def test_repeated_general_reports_known_maximum_conflict(tmp_yaml, first):
    # Point 5: an established conflict is an error before any ambiguity warning.
    text = f"General: {first}\nGeneral: {{ImplicitVariableMaxTimeStep: 0.1}}"
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert not result.valid
    assert any(i.property == "ImplicitVariableMaxTimeStep" and "conflicts" in i.message
               for i in result.errors)


@pytest.mark.parametrize("assignments", [
    "LineType: [Chain]\n    LineType: [Rope]",
    "LineType[1]: Chain\n    LineType[1]: Rope",
    "<<: {Length: [100]}\n    LineType: [Chain]\n    LineType: [Rope]",
])
def test_repeated_line_assignment_keeps_forward_reference(tmp_yaml, assignments):
    text = ("LineTypes: [{Name: Rope}]\nLines:\n  - Name: L\n    "
            f"{assignments}\nLineTypes: [{{Name: Chain}}]")
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert any("'Chain' before its definition" in i.message for i in result.errors)


def test_line_types_sequence_replaces_previous_names(tmp_yaml):
    text = ("LineTypes: [{Name: Chain}]\nLineTypes: [{Name: Rope}]\n"
            "Lines: [{Name: L, LineType: [Chain]}]\nLineTypes: [{Name: Chain}]")
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert any(i.property == "LineType" and "Chain" in i.message for i in result.errors)


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("assignments", [
    "LineType, Length, TargetSegmentLength: [[Chain, 100, 5]]\n    LineType[2]: Chain",
    "NumberOfSections: 2\n    Length, LineType: [[100, Chain]]\n    LineType[2]: Chain",
    "LineType[2]: Chain\n    NumberOfSections: 2",
    "LineType[-1]: Chain",
    "LineType[bad]: Chain",
    "LineType: [.nan]",
    "Length, LineType: [[100], [50]]",
    "NumberOfSections: true\n    LineType[2]: Chain",
])
def test_line_section_assignments_use_current_table(tmp_yaml, strict, assignments):
    text = f"LineTypes: [{{Name: Chain}}]\nLines:\n  - Name: L\n    {assignments}"
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert any(i.property == "LineType" for i in result.errors), result.issues


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("text, prop, detail", [
    ("General:\n  StageCount: 2\n  StageDuration[-1]: -20", "StageDuration", "index"),
    ("StageDuration[-1]: -20", "StageDuration", "positive"),
    ("StageDuration[1.5]: 10", "StageDuration", "index"),
    ("<<: {General: {StageDuration: [-20, 100]}}", "StageDuration", "positive"),
    ("<<: [{General: {StageDuration: [.nan]}}, {General: {StageDuration: [1]}}]",
     "StageDuration", "finite"),
    ("DynamicsSolutionMethod: Explicit\nImplicitConstantTimeStep: 0.1",
     "ImplicitConstantTimeStep", "conflicts"),
    ("DynamicsSolutionMethod: Implicit\nInnerTimeStep: 0.1", "InnerTimeStep", "conflicts"),
])
def test_stage_and_fragment_assignments(tmp_yaml, strict, text, prop, detail):
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert any(i.property == prop and detail in i.message for i in result.errors), result.issues


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("table, index, available", [
    ("Length, TargetSegmentLength: [[60, 5]]", 2, False),
    ("Length, TargetSegmentLength: [[60, 5], [40, 2], [120, 10]]", 3, True),
    ("NumberOfSegments, Length: [[12, 60]]", 2, False),
    ("Length: [60, 40, 120]", 3, True),
    ("TargetSegmentLength: [5]", 2, False),
])
def test_section_table_without_type_sets_row_count(tmp_yaml, strict, table, index, available):
    # Orcina's Text data files example creates three sections using two columns.
    text = ("LineTypes: [{Name: Chain}]\nLines:\n  - Name: L\n    NumberOfSections: 2\n"
            f"    {table}\n    LineType[{index}]: Chain")
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert result.valid is available, result.issues
    if not available:
        assert any(i.property == "LineType" and "exceeds" in i.message for i in result.errors)


@pytest.mark.parametrize("line", [
    "LineType: [Chain]\n    Length: [100]",
    "NumberOfSections: 2\n    LineType[2]: Chain",
    "Length, LineType: [[100, Rope], [50, Chain]]",
    "<<: {LineType: [Chain]}",
])
def test_replacing_referenced_type_requires_releasing_lines(tmp_yaml, line):
    prefix = f"LineTypes: [{{Name: Chain}}, {{Name: Rope}}]\nLines:\n  - Name: L\n    {line}\n"
    replace = "LineTypes: [{Name: Rope}]"
    result = validate_orcaflex_yaml(tmp_yaml(prefix + replace))
    assert any(i.property == "LineType" and "Chain" in i.message for i in result.errors)
    assert validate_orcaflex_yaml(tmp_yaml(prefix + "Lines: []\n" + replace)).valid


def test_only_surviving_section_references_block_replacement(tmp_yaml):
    prefix = ("LineTypes: [{Name: Chain}, {Name: Rope}]\nLines:\n  - Name: L\n"
              "    LineType: [Rope, Chain]\n")
    replace = "LineTypes: [{Name: Fibre}]"
    for edit in ("LineType[2]: Rope", "NumberOfSections: 1", "LineType: [Rope]"):
        result = validate_orcaflex_yaml(tmp_yaml(prefix + f"    {edit}\n" + replace))
        messages = [i.message for i in result.errors if i.property == "LineType"]
        assert len(messages) == 1 and "Rope" in messages[0] and "Chain" not in messages[0]


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("text, prop", [
    ("General:\n  DynamicsSolutionMethod: Explicit\n  <<: {StageCount: 2}\n"
     "  ImplicitConstantTimeStep: 0.1", "ImplicitConstantTimeStep"),
    ("General:\n  ImplicitUseVariableTimeStep: Yes\n  <<: {StageCount: 2}\n"
     "  ImplicitConstantTimeStep: 0.1", "ImplicitConstantTimeStep"),
    ("General:\n  <<: {DynamicsSolutionMethod: Explicit}\n  ImplicitConstantTimeStep: 0.1",
     "ImplicitConstantTimeStep"),
    ("<<: {General: {DynamicsSolutionMethod: Explicit, ImplicitConstantTimeStep: 0.1}}",
     "ImplicitConstantTimeStep"),
    ("General: {<<: [{DynamicsSolutionMethod: Implicit}, {DynamicsSolutionMethod: Explicit}], "
     "InnerTimeStep: 0.1}", "InnerTimeStep"),
    ("General: {<<: {StageCount: 2}, InnerTimeStep: 0.1}", "InnerTimeStep"),
    ("<<: {DynamicsSolutionMethod: Explicit}\nImplicitConstantTimeStep: 0.1",
     "ImplicitConstantTimeStep"),
])
def test_solver_conflicts_survive_merges(tmp_yaml, strict, text, prop):
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert any(i.property == prop and "conflicts" in i.message and i.line == len(text.splitlines())
               for i in result.errors), result.issues


@pytest.mark.parametrize("strict", [False, True])
def test_merged_maximum_uses_effective_general_only(tmp_yaml, strict):
    text = ("General:\n  <<: [{ImplicitUseVariableTimeStep: Yes}, "
            "{ImplicitUseVariableTimeStep: No, ImplicitVariableMaxTimeStep: 0.1}]\n"
            "  DynamicsSolutionMethod: Implicit")
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert result.valid, result.issues
    override = ("General:\n  <<: {DynamicsSolutionMethod: Explicit, ImplicitConstantTimeStep: -1}\n"
                "  DynamicsSolutionMethod: Implicit\n  ImplicitConstantTimeStep: 0.1")
    assert validate_orcaflex_yaml(tmp_yaml(override), strict_profile=strict).valid


@pytest.mark.parametrize("root", [False, True])
def test_repeated_merge_directives_are_not_a_merge_sequence(tmp_yaml, root):
    first, second = "{StageDuration: [10, 20]}", "{StageDuration: [-20, 100]}"
    if root:
        first, second = f"{{General: {first}}}", f"{{General: {second}}}"
    prefix = "" if root else "General:\n  "
    repeated = prefix + f"<<: {first}\n" + ("" if root else "  ") + f"<<: {second}"
    result = validate_orcaflex_yaml(tmp_yaml(repeated))
    assert any(i.property == "<<" and i.line == len(repeated.splitlines()) for i in result.errors)
    for strict in (False, True):
        sequence = prefix + f"<<: [{first}, {second}]"
        assert validate_orcaflex_yaml(tmp_yaml(sequence), strict_profile=strict).valid


def test_overwriting_last_local_reference_leaves_only_external_warning(tmp_yaml):
    text = ("LineTypes: [{Name: Chain}]\nLines:\n  - Name: L\n    LineType: [Chain]\n"
            "    LineType[1]: External\nLineTypes: [{Name: Rope}]")
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert result.valid, result.issues
    assert any("External" in issue.message for issue in result.warnings)


@pytest.mark.parametrize("strict", [False, True])
@pytest.mark.parametrize("columns", ["LineType, Length", "Length", "LineType"])
def test_empty_section_table_is_invalid(tmp_yaml, strict, columns):
    text = f"Lines:\n  - Name: L\n    {columns}: []"
    result = validate_orcaflex_yaml(tmp_yaml(text), strict_profile=strict)
    assert any(i.property == "LineType" and "positive" in i.message for i in result.errors)


def test_empty_section_table_preserves_live_references(tmp_yaml):
    text = ("LineTypes: [{Name: Chain}]\nLines:\n  - Name: L\n"
            "    LineType: [Chain]\n    Length: []\nLineTypes: []")
    result = validate_orcaflex_yaml(tmp_yaml(text))
    assert any("still reference 'Chain'" in i.message for i in result.errors)


@pytest.mark.parametrize("key", ["IncludeFile", "includefile"])
def test_winning_include_source_keeps_all_paths(tmp_yaml, tmp_path, key):
    (tmp_path / "good.yml").write_text("Draughts: []\n", encoding="utf-8")
    prefix = "VesselTypes:\n  - Name: Hull\n    <<: "
    repeated = f"{{{key}: missing.yml, {key}: good.yml}}"
    good = f"{{{key}: good.yml}}"
    for source in (repeated, f"[{{<<: {repeated}}}, {good}]"):
        result = validate_orcaflex_yaml(tmp_yaml(prefix + source))
        assert any(i.line == 3 and "missing.yml" in i.message for i in result.errors)
    for source in (f"{repeated}\n    {key}: good.yml", f"[{good}, {repeated}]"):
        result = validate_orcaflex_yaml(tmp_yaml(prefix + source))
        assert result.valid, result.issues


@pytest.mark.parametrize("section, invalid", [
    ("Lines", "[{Name: null}]"),
    ("LineTypes", "[{Name: []}]"),
    ("VesselTypes", "[{Name: .nan}]"),
    ("Vessels", "[{Name: false}]"),
    ("3DBuoys", "[{Name: 2026-01-01}]"),
    ("6DBuoys", "[{Name: ' '}]"),
    ("Turbines", "true"),
    ("Turbines", "[null]"),
])
def test_repeated_section_records_are_checked_in_order(tmp_yaml, section, invalid):
    assignments = f"{section}: {invalid}, {section}: []"
    prop = "Turbines" if section == "Turbines" else "Name"
    for text in (f"{{{assignments}}}", f"<<: {{{assignments}}}"):
        result = validate_orcaflex_yaml(tmp_yaml(text))
        assert any(i.property == prop for i in result.errors), result.issues
    override = f"<<: {{{assignments}}}\n{section}: []"
    assert validate_orcaflex_yaml(tmp_yaml(override)).valid
