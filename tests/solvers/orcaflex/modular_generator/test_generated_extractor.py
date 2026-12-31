"""Offline reverse proof for generated OrcaFlex YAML (#1791).

Expected values come from the three source specs. Smaller hand-authored
YAML examples use synthetic values solely to distinguish parser behavior.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.extractor import (
    GeneratedModelExtractor,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

DOMAIN = Path(__file__).resolve().parents[4] / "docs/domains/orcaflex"
LIBRARY = DOMAIN / "library/model_library"


@pytest.fixture
def master(tmp_path: Path) -> Path:
    """Synthetic SI values distinct from the schema defaults, in master order."""
    includes = tmp_path / "includes"
    includes.mkdir()
    (includes / "base.yml").write_text(
        "General:\n"
        "  UnitsSystem: SI\n"
        "  StageDuration: [2, 12]\n"
        "  ImplicitConstantTimeStep: 0.125\n"
        "  ImplicitUseVariableTimeStep: No\n"
        "Environment: {WaterDepth: 42, Density: 1.02}\n",
        encoding="utf-8",
    )
    (includes / "adjust.yml").write_text(
        "General: {ImplicitUseVariableTimeStep: Yes, ImplicitVariableMaxTimeStep: 0.25}\n",
        encoding="utf-8",
    )
    (includes / "unused.yml").write_text("Environment: {WaterDepth: 99}\n", encoding="utf-8")
    path = tmp_path / "master.yml"
    path.write_text(
        "- includefile: includes/base.yml\n- includefile: includes/adjust.yml\n",
        encoding="utf-8",
    )
    return path


def test_reads_only_native_includes_in_master_order(master):
    spec = ProjectInputSpec.model_validate(GeneratedModelExtractor(master).extract())
    assert spec.environment.water.depth == 42
    assert spec.environment.water.density == 1.02
    assert spec.simulation.stages == [2, 12]
    assert spec.simulation.time_step == 0.125
    assert spec.generic.general_properties["ImplicitUseVariableTimeStep"] is True
    assert spec.generic.general_properties["ImplicitVariableMaxTimeStep"] == 0.25


@pytest.mark.parametrize("field", [
    "StageDuration", "ImplicitConstantTimeStep", "WaterDepth", "Density",
])
def test_missing_core_values_cannot_be_supplied_by_defaults(master, field):
    path = master.parent / "includes/base.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    for section in data.values():
        section.pop(field, None)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match=field):
        GeneratedModelExtractor(master).extract()


def test_missing_include_cannot_silently_fall_back_to_schema_defaults(master):
    (master.parent / "includes/base.yml").unlink()
    with pytest.raises(FileNotFoundError, match="base.yml"):
        GeneratedModelExtractor(master).extract()


@pytest.mark.parametrize("suffix", [".sim", ".dat"])
def test_binary_paths_are_rejected_before_reading(master, suffix):
    with pytest.raises(ValueError, match="YAML"):
        GeneratedModelExtractor(master.with_suffix(suffix))
    master.write_text(f"- includefile: includes/model{suffix}\n", encoding="utf-8")
    with pytest.raises(ValueError, match="YAML"):
        GeneratedModelExtractor(master)


@pytest.mark.parametrize("content", [
    "BaseFile: inputs/parameters.yml",
    "[]",
    "- includefile: inputs/parameters.yml",
    "- includefile: includes/../../other.yml",
    "- includefile: includes/base.yml\n  Environment: {}",
])
def test_only_flat_generated_masters_are_supported(master, content):
    master.write_text(content, encoding="utf-8")
    with pytest.raises(ValueError, match="includefile"):
        GeneratedModelExtractor(master)


@pytest.mark.parametrize("content", [
    "Environment: {WaterDepth: 2}",
    "includefile: nested.yml",
    "BaseFile: other.yml",
    "[]",
])
def test_includes_must_define_unique_sections_except_general(master, content):
    (master.parent / "includes/adjust.yml").write_text(content, encoding="utf-8")
    with pytest.raises(ValueError, match="adjust.yml"):
        GeneratedModelExtractor(master)


@pytest.mark.parametrize("content", [
    "Lines: {pipe: {}}",
    "Lines: [null]",
    "LineTypes: [{Name: pipe}, {Name: pipe}]",
])
def test_invalid_line_collections_cannot_be_silently_dropped(master, content):
    (master.parent / "includes/adjust.yml").write_text(content, encoding="utf-8")
    with pytest.raises(ValueError, match="Lines|LineTypes"):
        GeneratedModelExtractor(master).extract()


@pytest.mark.parametrize(("table", "reason"), [
    ("LineType, Length, TargetSegmentLength: [[missing, 3, 1]]", "missing"),
    ("Sections: [{LineType: missing, NumberOfSegments: 2}]", "missing"),
    ("Sections: []", "Sections"),
    ("Sections: [{Length: 1}]", "LineType"),
    ("Sections: [{LineType: pipe}]\n  LineType, Length: [[pipe, 2]]", "Ambiguous"),
    ("LineType, Length: [[pipe]]", "Missing required cell"),
])
def test_unresolved_or_invalid_sections_identify_the_line(master, table, reason):
    (master.parent / "includes/adjust.yml").write_text(
        f"LineTypes: [{{Name: pipe}}]\nLines:\n- Name: test-line\n  {table}\n",
        encoding="utf-8",
    )
    with pytest.raises(ValueError, match=f"test-line.*{reason}"):
        GeneratedModelExtractor(master).extract()


@pytest.fixture(scope="module", params=[
    DOMAIN / "jumper/plet_to_plem",
    LIBRARY / "a01_lazy_wave_riser",
    LIBRARY / "a01_steep_wave_riser",
], ids=lambda folder: folder.name)
def roundtrip(request, tmp_path_factory):
    source = (request.param / "spec.yml").read_text(encoding="utf-8")
    original = ProjectInputSpec.model_validate(yaml.safe_load(source))
    assert original.is_generic()
    out = tmp_path_factory.mktemp(request.param.name)
    # plet_to_plem rigging lines are statics starting guesses, as
    # rigid_jumper.starting_guess_lines names them (#6616); JumperLine and
    # the riser lines stay under the starting-shape screen.
    guesses = set()
    if request.param.name == "plet_to_plem":
        guesses = {line.name for line in original.generic.lines
                   if line.properties.get("StaticsStep1") == "User specified"
                   and line.name != "JumperLine"}
    ModularModelGenerator.from_spec(original.model_copy(deep=True)).generate(
        out, starting_guess_lines=guesses)
    extracted = GeneratedModelExtractor(out / "master.yml").extract()
    return original, ProjectInputSpec.model_validate(extracted)


def test_recovers_ordered_line_type_references(roundtrip):
    original, parsed = roundtrip
    expected = {line.name: line.properties for line in original.generic.lines}
    assert expected
    assert sorted(line.name for line in parsed.generic.lines) == sorted(expected)
    for line in parsed.generic.lines:
        props = expected[line.name]
        if "Sections" in props:  # The two steep-wave bend stiffeners.
            refs = [row["LineType"] for row in props["Sections"]]
        else:
            table = next(key for key in props if key.startswith("LineType,"))
            refs = [row[0] for row in props[table]]
        assert refs
        assert line.line_type_refs == refs, line.name


def _by_name(objects):
    indexed = {obj.name: obj for obj in objects}
    assert len(indexed) == len(objects), "Duplicate object name"
    return indexed


def test_recovers_line_properties_and_supporting_objects(roundtrip):
    original, parsed = roundtrip
    source, restored = original.generic, parsed.generic
    # Includes coating and drag references, connector mass, floats and BSRs.
    assert source.line_types
    assert _by_name(restored.line_types) == _by_name(source.line_types)
    assert restored.variable_data_sources == source.variable_data_sources
    assert _by_name(restored.constraints) == _by_name(source.constraints)
    assert _by_name(restored.stiffener_types) == _by_name(source.stiffener_types)
    assert _by_name(restored.clump_types) == _by_name(source.clump_types)
    assert restored.line_contact_data == source.line_contact_data

    lines = _by_name(restored.lines)
    if restored.line_contact_data:
        for contact in restored.line_contact_data.data["Relationships"]:
            assert contact["PenetratingLine"] in lines
            assert contact["SplinedLine"] in lines
    for line in source.lines:
        expected = line.properties.copy()
        # GenericModelBuilder drops this dormant flag on three lines.
        assert expected.pop("ApplySeabedContactLoadsAtCentreline", False) is False
        # Includes both ends and every ordered section cell, including pre-bend.
        assert lines[line.name].properties == expected, line.name


def test_recovers_water_waves_and_current_profile(roundtrip):
    original, parsed = roundtrip
    source, restored = original.environment, parsed.environment
    assert restored.water == source.water
    # Require explicit values even when a schema default would compare equal.
    assert {
        "SeabedSlope", "SeabedNormalStiffness", "SeabedShearStiffness",
        "RefCurrentSpeed", "RefCurrentDirection", "WindSpeed", "WindDirection",
    } <= restored.raw_properties.keys()
    assert restored.seabed.slope == source.seabed.slope
    assert restored.seabed.stiffness == source.seabed.stiffness
    assert restored.current == source.current
    # The typed profile has no rotation column. All three fixtures use zero.
    profile = "CurrentDepth, CurrentFactor, CurrentRotation"
    assert restored.raw_properties[profile] == [
        [depth, factor, 0] for depth, factor in source.current.profile
    ]
    assert restored.wind.speed == source.wind.speed
    assert restored.wind.direction == source.wind.direction

    # A raw train name (Wave1 on the jumper) takes precedence over the
    # schema's display name. Compare the ordered physical inputs separately.
    for before, after in zip(source.waves.trains, restored.waves.trains, strict=True):
        assert {"type", "height", "period", "direction"} <= after.model_fields_set
        assert after.type == before.type
        assert after.height == before.height
        assert after.period == before.period
        assert after.direction == before.direction


def test_recovers_simulation_and_active_controls(roundtrip):
    original, parsed = roundtrip
    assert parsed.simulation.stages == original.simulation.stages
    assert parsed.simulation.time_step == original.simulation.time_step
    # The later generic include activates the variable maximum on the jumper.
    # Preserve every source General property except the omitted display keys.
    display = {
        "DefaultViewMode", "DefaultShadedFillMode", "DefaultShadedProjectionMode",
        "DefaultViewSize", "DefaultViewCentre", "DefaultViewAzimuth",
        "DefaultViewElevation",
    }
    assert parsed.generic.general_properties == {
        key: value for key, value in original.generic.general_properties.items()
        if key not in display
    }
