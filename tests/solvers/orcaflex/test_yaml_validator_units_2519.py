"""UnitsSystem value check and unit record for issue #2519.

OrcaFlex text files write ``UnitsSystem`` as ``SI``, ``US`` or ``User``;
with ``User`` the file also names ``LengthUnits``, ``MassUnits``,
``ForceUnits`` and ``TemperatureUnits`` (see the OrcaFlex-written files in
docs/domains/orcaflex/examples). The validator records what each file
states. SafeLoader resolves YAML tags before constructing Python values.
The source pairs retain repeated keys and distinguish a blank from a default.
"""

import pytest

from digitalmodel.solvers.orcaflex.yaml_validator import (
    OrcaFlexYAMLValidator,
    validate_orcaflex_yaml,
)

REFUSED = ["true", "false", ".nan", ".inf", "0", "1", "2026-01-01", "[SI]",
           "{a: 1}", "''", "' SI'", "si", "Metric", "SI units", "'12:00'"]


def _run(tmp_path, text, strict_profile=False):
    path = tmp_path / "model.yml"
    path.write_text(text, encoding="utf-8")
    result = validate_orcaflex_yaml(path, strict_profile=strict_profile)
    unit_errors = [i for i in result.errors if i.property.endswith(("UnitsSystem", "Units"))]
    return result, unit_errors


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize("value", REFUSED)
def test_general_units_system_outside_set_is_an_error(tmp_path, value, strict_profile):
    result, errors = _run(tmp_path, f"General:\n  UnitsSystem: {value}\n", strict_profile)
    assert not result.valid
    assert len(errors) == 1
    assert "UnitsSystem" in errors[0].message
    assert result.units == {}


@pytest.mark.parametrize("value", REFUSED)
def test_fragment_units_system_outside_set_is_an_error(tmp_path, value):
    result, errors = _run(tmp_path, f"UnitsSystem: {value}\n")
    assert not result.valid
    assert len(errors) == 1


@pytest.mark.parametrize("value", ["SI", "US"])
@pytest.mark.parametrize("template", ["General:\n  UnitsSystem: {}\n", "UnitsSystem: {}\n"])
def test_stated_units_system_is_accepted_and_recorded(tmp_path, value, template):
    result, errors = _run(tmp_path, template.format(value))
    assert errors == []
    assert result.valid
    assert result.units == {"model.yml": {"UnitsSystem": value}}


def test_user_units_are_recorded(tmp_path):
    text = ("General:\n  UnitsSystem: User\n  LengthUnits: ft\n  MassUnits: lb\n"
            "  ForceUnits: kpf\n  TemperatureUnits: °C\n")
    result, errors = _run(tmp_path, text, strict_profile=True)
    assert errors == []
    assert result.valid
    assert result.units == {"model.yml": {
        "UnitsSystem": "User", "LengthUnits": "ft", "MassUnits": "lb",
        "ForceUnits": "kpf", "TemperatureUnits": "°C"}}


@pytest.mark.parametrize("key", ["LengthUnits", "MassUnits", "ForceUnits", "TemperatureUnits"])
@pytest.mark.parametrize("value", ["true", ".nan", "0", "''", "' '", "[ft]", "~", "2026-01-01"])
@pytest.mark.parametrize("system", ["  UnitsSystem: User\n", "", "  UnitsSystem: ~\n"])
def test_user_unit_names_must_be_text(tmp_path, key, value, system):
    text = f"General:\n{system}  {key}: {value}\n"
    result, errors = _run(tmp_path, text)
    assert not result.valid
    assert [e.property for e in errors] == [key]
    assert result.units == {}


@pytest.mark.parametrize("system", ["SI", "US"])
def test_unit_names_under_si_or_us_are_an_error(tmp_path, system):
    """The validator rejects inactive unit names under fixed systems."""
    result, errors = _run(tmp_path, f"General:\n  UnitsSystem: {system}\n  LengthUnits: ft\n")
    assert not result.valid
    assert [e.property for e in errors] == ["LengthUnits"]


def test_unit_names_without_stated_system_are_recorded(tmp_path):
    """Another include can state UnitsSystem, so the names are kept, not refused."""
    result, errors = _run(tmp_path, "General:\n  LengthUnits: ft\n")
    assert errors == []
    assert result.units == {"model.yml": {"LengthUnits": "ft"}}


def test_absent_or_default_units_system_records_nothing(tmp_path):
    """No unit system is inferred: ``~`` and an absent key record nothing."""
    for text in ("General:\n  StageDuration: [10, 100]\n", "General:\n  UnitsSystem: ~\n"):
        result, errors = _run(tmp_path, text)
        assert errors == []
        assert result.valid
        assert result.units == {}


def test_directory_keeps_each_file_record(tmp_path):
    (tmp_path / "a.yml").write_text("General:\n  UnitsSystem: SI\n", encoding="utf-8")
    (tmp_path / "b.yml").write_text("UnitsSystem: US\n", encoding="utf-8")
    result = OrcaFlexYAMLValidator().validate_directory(tmp_path)
    assert result.units == {"a.yml": {"UnitsSystem": "SI"}, "b.yml": {"UnitsSystem": "US"}}


def test_include_example_with_user_units_is_recorded():
    """An OrcaFlex-written General include from the repository examples."""
    from pathlib import Path

    path = (Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/examples/modular"
            / "A05/A05 Catenary with semisub/includes/01_general.yml")
    result = validate_orcaflex_yaml(path)
    assert result.units["01_general.yml"]["UnitsSystem"] == "User"
    assert result.units["01_general.yml"]["LengthUnits"] == "ft"


@pytest.mark.parametrize(("text", "key", "line"), [
    ("General:\n  UnitsSystem: Metric\n  UnitsSystem: SI\n", "UnitsSystem", 2),
    ("UnitsSystem: .nan\n'UnitsSystem': US\n", "UnitsSystem", 1),
    ("General: {UnitsSystem: Metric}\nGeneral: {UnitsSystem: User}\n", "UnitsSystem", 1),
    ("General: {UnitsSystem: US, LengthUnits: ft, UnitsSystem: User}\n", "LengthUnits", 1),
    ("General: {UnitsSystem: SI}\nGeneral: {MassUnits: lb}\n", "MassUnits", 2),
    ("General:\n  ForceUnits: ~\n  ForceUnits: kpf\n", "ForceUnits", 2),
    ("TemperatureUnits: []\nTemperatureUnits: °C\n", "TemperatureUnits", 1),
    ("General:\n  <<: {LengthUnits: false}\n  LengthUnits: ft\n", "LengthUnits", 2),
])
def test_reassignment_cannot_hide_a_unit_error(tmp_path, text, key, line):
    result, errors = _run(tmp_path, text)
    assert not result.valid
    assert [(e.property, e.line) for e in errors] == [(key, line)]
    assert result.units == {}


@pytest.mark.parametrize(("later", "expected"), [
    ("StageDuration: [1]", {"UnitsSystem": "User", "LengthUnits": "ft"}),
    ("MassUnits: lb", {"UnitsSystem": "User", "LengthUnits": "ft", "MassUnits": "lb"}),
    ("LengthUnits: m", {"UnitsSystem": "User", "LengthUnits": "m"}),
])
def test_repeated_general_retains_unmodified_units(tmp_path, later, expected):
    text = f"General: {{UnitsSystem: User, LengthUnits: ft}}\nGeneral: {{{later}}}\n"
    result, errors = _run(tmp_path, text)
    assert result.valid and not errors
    assert result.units == {"model.yml": expected}


def test_switch_to_fixed_system_clears_earlier_user_names(tmp_path):
    result, errors = _run(tmp_path, "UnitsSystem: User\nLengthUnits: ft\nUnitsSystem: SI\n")
    assert result.valid and not errors
    assert result.units == {"model.yml": {"UnitsSystem": "SI"}}


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize("template", ["General:\n  UnitsSystem:{}\n", "UnitsSystem:{}\n"])
@pytest.mark.parametrize("suffix", ["", "  # blank", " !!null wrong", " !!int bad", " 2026-02-30"])
def test_blank_or_malformed_selector_is_no_default(tmp_path, strict_profile, template, suffix):
    result, errors = _run(tmp_path, template.format(suffix), strict_profile)
    assert not result.valid
    assert [e.property for e in errors] == ["UnitsSystem"]
    assert result.units == {}


def test_directory_excludes_file_with_hidden_unit_error(tmp_path):
    (tmp_path / "a.yml").write_text("UnitsSystem: SI\n", encoding="utf-8")
    (tmp_path / "b.yml").write_text("UnitsSystem:\nUnitsSystem: User\n", encoding="utf-8")
    (tmp_path / "c.yml").write_text("UnitsSystem: US\n", encoding="utf-8")
    result = OrcaFlexYAMLValidator().validate_directory(tmp_path)
    assert not result.valid
    assert [(e.file, e.line) for e in result.errors] == [("b.yml", 1)]
    assert result.units == {"a.yml": {"UnitsSystem": "SI"}, "c.yml": {"UnitsSystem": "US"}}


def test_unit_error_preserves_other_diagnostics(tmp_path):
    result, _ = _run(tmp_path, "UnitsSystem: Metric\nWaterDepth: -1\n")
    assert {e.property for e in result.errors} == {"UnitsSystem", "WaterDepth"}
    assert result.format_detected == "fragment"


def test_unconstructable_file_has_no_unit_record(tmp_path):
    result, _ = _run(tmp_path, "General: {UnitsSystem: SI}\nOther: !unknown value\n")
    assert not result.valid
    assert result.units == {}


def test_fragment_name_before_default_remains_explicit(tmp_path):
    result, _ = _run(tmp_path, "LengthUnits: ft\nUnitsSystem: ~\n")
    assert result.issues == []
    assert result.units == {"model.yml": {"LengthUnits": "ft"}}


@pytest.mark.parametrize("fixed", ["SI", "US"])
def test_name_before_only_fixed_selector_is_still_invalid(tmp_path, fixed):
    result, errors = _run(tmp_path, f"LengthUnits: ft\nUnitsSystem: {fixed}\n")
    assert not result.valid
    assert [(e.property, e.line) for e in errors] == [("LengthUnits", 1)]
    assert result.units == {}


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("text", "format_name", "expected"), [
    ("General:\n  UnitsSystem: SI\n  unitsSystem: US\n", "flat", {"UnitsSystem": "US"}),
    ("gEnErAl: {UnitsSystem: SI}\n", "flat", {"UnitsSystem": "SI"}),
    ("GENERAL: {unitssystem: User, lengthunits: m, MASSUNITS: lb}\n"
     "General: {LengthUnits: ft, forceUNITS: kpf, temperatureUnits: °C}\n", "flat",
     {"UnitsSystem": "User", "LengthUnits": "ft", "MassUnits": "lb",
      "ForceUnits": "kpf", "TemperatureUnits": "°C"}),
    ("UnitsSystem: User\nLengthUnits: ft\nUNITSsystem: US\n", "fragment", {"UnitsSystem": "US"}),
    ("lengthUnits: ft\n'lengthUNITS': m\n", "fragment", {"LengthUnits": "m"}),
])
def test_mixed_case_unit_assignments_keep_canonical_names(
    tmp_path, strict_profile, text, format_name, expected,
):
    result, _ = _run(tmp_path, text, strict_profile)
    assert result.valid and not result.issues
    assert result.format_detected == format_name
    assert result.units == {"model.yml": expected}


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("text", "key", "line"), [
    ("General:\n  unitsSystem: Metric\n  UnitsSystem: SI\n", "UnitsSystem", 2),
    ("general: {UnitsSystem: si}\nEnvironment: {}\n", "UnitsSystem", 1),
    ("General: {UnitsSystem: US}\nGENERAL: {lengthunits: ft}\n", "LengthUnits", 2),
    ("MASSunits: lb\nUnitsSystem: SI\n", "MassUnits", 1),
    ("General:\n  <<: {FORCEUNITS: .nan}\n  ForceUnits: kpf\n", "ForceUnits", 2),
    ("temperatureUNITS: [null, null]\n", "TemperatureUnits", 1),
    ("unitssystem: # blank\nUnitsSystem: User\n", "UnitsSystem", 1),
])
def test_mixed_case_unit_errors_keep_canonical_name_and_source_line(
    tmp_path, strict_profile, text, key, line,
):
    result, errors = _run(tmp_path, text, strict_profile)
    assert not result.valid
    assert [(e.property, e.line) for e in errors] == [(key, line)]
    assert result.units == {}


def test_strict_profile_checks_mixed_case_general_before_recording_units(tmp_path):
    text = "General: {UnitsSystem: SI}\ngeneral: [{unitsSystem: US}]\n"
    result, _ = _run(tmp_path, text, strict_profile=True)
    assert not result.valid
    assert [(e.property, e.line) for e in result.errors] == [("General", 2)]
    assert result.units == {}


@pytest.mark.parametrize("strict_profile", [False, True])
def test_mixed_case_section_prevents_bare_fragment_evidence(tmp_path, strict_profile):
    text = "eNvironment: {}\nUnitsSystem: US\n"
    result, _ = _run(tmp_path, text, strict_profile)
    assert result.units == {}
    assert result.format_detected == "flat"
    assert [w.property for w in result.warnings] == ["UnitsSystem"]


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("general", "system", "status"), [
    ("General: {UnitsSystem: SI}\ngeneral: {StageDuration: [10]}", "SI", "FAIL"),
    ("General: {UnitsSystem: US, unitsSystem: SI}", "SI", "FAIL"),
    ("General: {UnitsSystem: SI, unitsSystem: US}", "US", "NOT_EVALUATED"),
    ("General: {UnitsSystem: SI, unitsSystem: ~}", None, "NOT_EVALUATED"),
])
def test_geometry_uses_recorded_selector(tmp_path, strict_profile, general, system, status):
    """G0.6 compares the 110 m chord to 100 m only with explicit SI evidence."""
    text = general + """
Lines:
- Name: L
  StaticsStep1: User specified
  StartingShapeX, StartingShapeY, StartingShapeZ:
  - [0, 0, 0]
  - [110, 0, 0]
  LineType, Length, NumberOfSegments:
  - [Chain, 100, 1]
"""
    result, _ = _run(tmp_path, text, strict_profile)
    assert result.units.get("model.yml", {}).get("UnitsSystem") == system
    arc, = [f for f in result.starting_shapes if f.check == "arc_length"]
    assert arc.status == status
    assert result.valid == (system != "SI")
    if system == "SI":
        assert arc.actual == (110 - 100) / 100
        assert arc.limit == 0.1 / 100


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("sections", "prop"), [
    ("Lines: [{Name: A, StaticsStep1: User specified}]\nlines: [{Name: B}]", "StartingShape"),
    ("VesselTypes: [{Name: Main, ReferenceOrigin: [0,0,0]}]\n"
     "vesseltypes: [{Name: Other}]", "ReferenceOrigin"),
    ("Vessels: [{Name: A, VesselType: {}}]\nvessels: [{Name: B}]", "VesselType"),
    ("LineTypes: {}\nlinetypes: [{Name: Chain}]", "LineTypes"),
    ("lines: [{Name: A, StaticsStep1: User specified, StartingShapeX: [0, 1], "
     "StartingShapeY: [0, 0]}]\nLines: []", "StartingShape"),
])
def test_every_object_section_is_checked(tmp_path, strict_profile, sections, prop):
    result, _ = _run(tmp_path, sections, strict_profile)
    assert not result.valid
    assert [e.property for e in result.errors] == [prop]
    if prop == "StartingShape":
        assert [(f.line, f.status) for f in result.starting_shapes] == [("A", "FAIL")]


def test_compatibility_checks_identical_section_keys_before_collapse(tmp_path):
    result, _ = _run(tmp_path, "Lines: [{Name: A, StaticsStep1: User specified}]\nLines: []")
    assert [e.property for e in result.errors] == ["StartingShape"]


@pytest.mark.parametrize("strict_profile", [False, True])
def test_repeated_types_all_supply_references(tmp_path, strict_profile):
    result, _ = _run(tmp_path, """\
Lines: [{Name: A, LineType: Chain}]
LineTypes: [{Name: Chain}]
linetypes: [{Name: Rope}]
Vessels: [{Name: B, VesselType: Main}]
VesselTypes: [{Name: Main}]
vesseltypes: [{Name: Other}]
""", strict_profile)
    assert result.issues == []


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize("depth", ["-2", ".nan"])
def test_flat_section_keeps_bare_property_errors(tmp_path, strict_profile, depth):
    text = f"general: {{UnitsSystem: SI}}\nWaveHs: 2.5\nWaterDepth: {depth}\n"
    result, _ = _run(tmp_path, text, strict_profile)
    assert result.format_detected == "flat"
    assert not result.valid
    assert {e.property for e in result.errors} == {"WaveHs", "WaterDepth"}
    assert result.warnings == []


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("types", "objects", "ref"), [
    ("LineTypes", "lines", "LineType"),
    ("VesselTypes", "vessels", "VesselType"),
])
@pytest.mark.parametrize("name", ["[Chain]", "{}", ".nan", "true", "~", "2026-01-01", "0", "' '"])
def test_invalid_type_name_is_a_diagnostic(tmp_path, strict_profile, types, objects, ref, name):
    text = f"{types}: [{{Name: {name}}}]\n{objects}: [{{Name: A, {ref}: Chain}}]\n"
    result, _ = _run(tmp_path, text, strict_profile)
    assert not result.valid
    error, = result.errors
    assert error.property == "Name"
    assert types in error.message


@pytest.mark.parametrize("strict_profile", [False, True])
def test_earlier_include_still_defers_geometry(tmp_path, strict_profile):
    result, _ = _run(tmp_path, """\
General: [{includefile: defaults.yml}]
general: {UnitsSystem: SI}
Lines: [{Name: L, StaticsStep1: User specified}]
""", strict_profile)
    assert result.valid
    finding, = result.starting_shapes
    assert finding.status == "NOT_EVALUATED"
    assert "dependencies" in finding.message


@pytest.mark.parametrize("section", ["Vessels", "Lines"])
def test_malformed_object_name_is_a_diagnostic(tmp_path, section):
    result, _ = _run(tmp_path, f"{section}: [{{Name: [bad]}}]\nlines: []")
    assert [e.property for e in result.errors] == ["Name"]


_SHAPE_MODEL = """\
General: {UnitsSystem: US, unitsSystem: SI}
LineTypes: [{Name: Chain}]
Lines:
- Name: L
  StaticsStep1: User specified
  StartingShapeX: [0, 100]
  StartingShapeY: [0, 0]
  StartingShapeZ: [0, 0]
  LineType: [Chain]
  Length: [100]
  NumberOfSegments: [1]
"""


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("assignment", "deferred"), [
    ("length: [110]", {"arc_length", "sections"}),
    ("STARTINGSHAPEX: [0, 110]", {"table"}),
    ("numberOfSegments: [2]", {"sections"}),
    ("lineType, LENGTH, NumberOfSegments: [[Chain, 110, 1]]", {"arc_length", "sections"}),
    ("targetSegmentLength: [25]", {"sections"}),
    ("Length[1]: 110", {"arc_length", "sections"}),
    ("StartingShapeX[2]: 110", {"table"}),
    ("NumberOfSegments[1]: 4", {"sections"}),
])
def test_only_dependent_checks_defer(tmp_path, strict_profile, assignment, deferred):
    result, _ = _run(tmp_path, _SHAPE_MODEL + f"  {assignment}\n", strict_profile)
    assert result.units == {"model.yml": {"UnitsSystem": "SI"}}
    statuses = {f.check: f.status for f in result.starting_shapes}
    for check in ("table", "arc_length", "sections"):
        assert statuses[check] == ("NOT_EVALUATED" if check in deferred else "PASS")
        if check == "table" and check in deferred:
            assert "StartingShapeX" in result.starting_shapes[0].message
            break

    # With one spelling the same 100 m chord differs from 110 m by 10/110.
    resolved = _SHAPE_MODEL.replace("Length: [100]", "Length: [110]")
    result, _ = _run(tmp_path, resolved, strict_profile)
    assert not result.valid
    failures = {f.check: f.actual for f in result.starting_shapes if f.status == "FAIL"}
    assert failures == {"arc_length": 10 / 110, "sections": 10 / 110}


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize("dependency", [
    "  IncludeFile: more.yml", "  INCLUDEFILE: more.yml",
    "basefile: more.yml", "Environment: {bAsEfIlE: more.yml}",
])
def test_mixed_case_dependencies_defer_geometry(tmp_path, strict_profile, dependency):
    result, _ = _run(tmp_path, _SHAPE_MODEL + dependency + "\n", strict_profile)
    assert [(f.check, f.status) for f in result.starting_shapes] == [("table", "NOT_EVALUATED")]
    assert "dependencies" in result.starting_shapes[0].message


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize("singular", ["Line", "Vessel", "LineType", "VesselType"])
def test_mixed_case_plural_preserves_singular_error(tmp_path, strict_profile, singular):
    text = (f"{singular}: [{{Name: L, StaticsStep1: User specified}}]\n"
            f"{singular.lower()}s: [{{Name: M}}]\n")
    result, _ = _run(tmp_path, text, strict_profile)
    assert not result.valid
    assert [e.property for e in result.errors] == [singular]


@pytest.mark.parametrize("strict_profile", [False, True])
def test_unrelated_spellings_cannot_hide_geometry_error(tmp_path, strict_profile):
    text = _SHAPE_MODEL.replace("Length: [100]", "Length: [110]")
    result, _ = _run(tmp_path, text + "  Note: first\n  note: second\n", strict_profile)
    assert not result.valid
    assert {f.check for f in result.starting_shapes if f.status == "FAIL"} == {
        "arc_length", "sections",
    }

_COMBINED = """\
General: {UnitsSystem: US, unitsSystem: SI}
LineTypes: [{Name: Chain}]
Lines:
- Name: L
  StaticsStep1: User specified
  StartingShapeX, StartingShapeY, StartingShapeZ:
  - [0, 0, 0]
  - [100, 0, 0]
  LineType, Length, NumberOfSegments:
  - [Chain, 100, 1]
  Connection, ConnectionX, ConnectionY, ConnectionZ:
  - [Fixed, 0, 0, 0]
  - [Fixed, 100, 0, 0]
"""


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("assignment", "arc"), [
    ("Length[1]: 110", "NOT_EVALUATED"),
    ("TargetSegmentLength: [25]", "PASS"),
    ("targetSegmentLength[1]: 25", "PASS"),
    ("NumberOfSegments: [4]", "PASS"),
    ("numberOfSegments: [4]", "PASS"),
    ("NumberOfSegments, targetSegmentLength: [[1, 25]]", "PASS"),
])
def test_combined_table_updates_keep_end_checks(tmp_path, strict_profile, assignment, arc):
    result, _ = _run(tmp_path, _COMBINED + f"  {assignment}\n", strict_profile)
    checks = {f.check: f.status for f in result.starting_shapes}
    assert checks["arc_length"] == arc
    assert checks["sections"] == "NOT_EVALUATED"
    assert checks["end_a"] == checks["end_b"] == "PASS"


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("assignment", "sections"), [
    ("numberOfSegments: [1]", "FAIL"),
    ("numberOfSegments: [4]", "NOT_EVALUATED"),
    ("targetSegmentLength: [25]", "NOT_EVALUATED"),
])
def test_segment_assignments_cannot_hide_length_failure(tmp_path, strict_profile, assignment, sections):
    text = _COMBINED.replace("[100, 0, 0]", "[110, 0, 0]").replace("Fixed, 100", "Fixed, 110")
    result, _ = _run(tmp_path, text + f"  {assignment}\n", strict_profile)
    assert not result.valid
    checks = {f.check: f for f in result.starting_shapes}
    assert checks["arc_length"].status == "FAIL"
    assert checks["arc_length"].actual == (110 - 100) / 100
    assert checks["sections"].status == sections
    if sections == "FAIL":
        assert checks["sections"].actual == (110 - 100) / 100


@pytest.mark.parametrize("strict_profile", [False, True])
def test_competing_lengths_cannot_hide_missing_table(tmp_path, strict_profile):
    text = _SHAPE_MODEL.split("  StartingShapeX:")[0] + "  Length: [100]\n  length: [110]\n"
    result, _ = _run(tmp_path, text, strict_profile)
    assert not result.valid
    finding, = result.starting_shapes
    assert finding.check == "table" and finding.status == "FAIL"
    assert "Missing" in finding.message


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("edit", "deferred"), [
    ("Length, TargetSegmentLength: [[110, 25]]", {"arc_length", "sections"}),
    ("Length, NumberOfSegments: [[110, 1]]", {"arc_length", "sections"}),
    ("StartingShapeX, StartingShapeY: [[0, 0], [110, 0]]",
     {"table", "arc_length", "sections", "end_a", "end_b"}),
    ("ConnectionX, ConnectionY: [[0, 0], [110, 0]]", {"end_a", "end_b"}),
    ("EndBX: 110", {"end_b"}),
    ("endaY: 10", {"end_a"}),
    ("NumberOfSections: 1", {"arc_length", "sections"}),
])
def test_generated_line_edits_never_certify_stale_rows(tmp_path, strict_profile, edit, deferred):
    import yaml

    from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
    from digitalmodel.solvers.orcaflex.modular_generator.builders.generic_builder import GenericModelBuilder
    from digitalmodel.solvers.orcaflex.modular_generator.schema import GenericModel, ProjectInputSpec

    model = yaml.safe_load(_COMBINED)
    line = model["Lines"][0]
    if edit.startswith("NumberOfSections"):
        # Removing the second 50 m section leaves 100 m of shape and one segment.
        line["StartingShapeX, StartingShapeY, StartingShapeZ"].insert(1, [50, 0, 0])
        line["LineType, Length, NumberOfSegments"] = [["Chain", 50, 1], ["Chain", 50, 1]]
    line.update(yaml.safe_load(edit))
    spec = ProjectInputSpec(
        metadata={"name": "fixture", "description": "fixture", "structure": "generic",
                  "operation": "generic", "project": "fixture"},
        environment={"water": {"depth": 100, "density": 1.025},
                     "seabed": {"stiffness": {"normal": 100, "shear": 100}}},
        generic=GenericModel(general_properties=model["General"], line_types=[{"name": "Chain"}],
                             lines=[{"name": line.pop("Name"), "properties": line}]),
    )
    output = GenericModelBuilder(spec, BuilderContext()).build()
    result, _ = _run(tmp_path, yaml.safe_dump(output, sort_keys=False), strict_profile)
    checks = {f.check: f for f in result.starting_shapes}
    for key in ("table", "arc_length", "sections", "end_a", "end_b"):
        assert checks[key].status == ("NOT_EVALUATED" if key in deferred else "PASS")
        if key in deferred:
            assert checks[key].actual is None


@pytest.mark.parametrize("strict_profile", [False, True])
@pytest.mark.parametrize(("edit", "changed", "other"), [
    ("ConnectionX[1]: 0", "end_a", "end_b"),
    ("StartingShapeX[1]: 0", "end_a", "end_b"),
    ("connectionZ[2]: 0", "end_b", "end_a"),
    ("startingShapeY[2]: 0", "end_b", "end_a"),
])
def test_indexed_row_keeps_opposite_failure(tmp_path, strict_profile, edit, changed, other):
    text = (_COMBINED.replace("Fixed, 100", "Fixed, 110") if other == "end_b"
            else _COMBINED.replace("Fixed, 0,", "Fixed, 10,"))
    result, _ = _run(tmp_path, text + f"  {edit}\n", strict_profile)
    checks = {f.check: f for f in result.starting_shapes}
    assert not result.valid
    assert checks[changed].status == "NOT_EVALUATED"
    assert checks[other].status == "FAIL"
    assert checks[other].actual == 110 - 100


@pytest.mark.parametrize("strict_profile", [False, True])
def test_indexed_type_keeps_arc_failure(tmp_path, strict_profile):
    text = _COMBINED.replace("Chain, 100", "Chain, 110")
    result, _ = _run(tmp_path, text + "  LineType[1]: Chain\n", strict_profile)
    assert not result.valid
    checks = {f.check: f for f in result.starting_shapes}
    assert checks["arc_length"].status == "FAIL"
    assert checks["arc_length"].actual == (110 - 100) / 110


@pytest.mark.parametrize("strict_profile", [False, True])
def test_indexed_shape_cell_cannot_supply_missing_table(tmp_path, strict_profile):
    text = _COMBINED.split("  StartingShapeX,")[0] + "  StartingShapeX[1]: 0\n"
    result, _ = _run(tmp_path, text, strict_profile)
    assert not result.valid
    finding, = result.starting_shapes
    assert finding.check == "table" and finding.status == "FAIL"
    assert "Missing" in finding.message
