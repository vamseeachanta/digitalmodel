"""Conversion must preserve complete input and leave earlier output intact."""

import pytest
import yaml

from digitalmodel.solvers.orcaflex.format_converter.cli import main
from digitalmodel.solvers.orcaflex.format_converter.modular_to_single import ModularToSingleConverter
from digitalmodel.solvers.orcaflex.format_converter.modular_to_spec import ModularToSpecConverter
from digitalmodel.solvers.orcaflex.format_converter.spec_to_modular import SpecToModularConverter
from digitalmodel.solvers.orcaflex.format_converter.spec_to_single import SpecToSingleConverter


@pytest.fixture
def paths(tmp_path):
    master, output = tmp_path / "master.yml", tmp_path / "previous.yml"
    master.write_text("Environment: {WaterDepth: 100}")
    output.write_text("Environment: {WaterDepth: 250}")
    return master, output


def test_non_si_extraction_refused(paths):
    master, output = paths
    master.write_text("General: {UnitsSystem: US}\nEnvironment: {WaterDepth: 100, RefCurrentSpeed: 2}")
    report = ModularToSpecConverter().convert(master, output)
    assert not report.success and "SI" in str(report.warnings)
    assert "250" in output.read_text()


@pytest.mark.parametrize("depth", [True, float("inf")])
@pytest.mark.parametrize("converter", [SpecToModularConverter, SpecToSingleConverter])
def test_invalid_depth_is_not_a_model(tmp_path, depth, converter):
    source = tmp_path / "spec.yml"
    data = {
        "metadata": {"name": "test", "description": "test", "structure": "pipe", "operation": "test"},
        "environment": {"water": {"depth": depth}, "seabed": {"stiffness": {}}},
        "generic": {"line_types": [{"name": "Pipe"}]},
    }
    source.write_text(yaml.safe_dump(data))
    output = tmp_path / "output.yml"
    report = converter().convert(source, output)
    assert not report.success and "depth" in str(report.warnings)
    assert not output.exists()


def test_dry_run_keeps_previous_model(paths):
    master, output = paths
    assert main(["modular2single", str(master), "-o", str(output), "--dry-run"]) == 0
    assert "250" in output.read_text()


def test_failed_extraction_keeps_previous_spec(paths):
    master, output = paths
    master.write_text("Environment: {WaterDepth: 100}\nincludefile: missing.yml")
    assert not ModularToSpecConverter().convert(master, output).success
    assert "250" in output.read_text()


def test_object_includes_follow_containing_file(paths):
    master, output = paths
    master.write_text("VesselTypes: [{Name: Hull, IncludeFile: types/hull.yml}]")
    folder = master.parent / "types"
    folder.mkdir()
    (folder / "hull.yml").write_text("includefile: dimensions.yml")
    (folder / "dimensions.yml").write_text("Length: 240")
    assert ModularToSingleConverter().convert(master, output).success
    assert yaml.safe_load(output.read_text()) == {"VesselTypes": [{"Name": "Hull", "Length": 240}]}


@pytest.mark.parametrize("child", ["missing.yml", "master.yml"])
def test_nested_missing_or_cyclic_include_fails(paths, child):
    master, output = paths
    master.write_text(f"VesselTypes: [{{Name: Hull, includefile: {child}}}]")
    assert not ModularToSingleConverter().convert(master, output).success
    assert "250" in output.read_text()


def test_auto_checks_section_includes(paths):
    master, output = paths
    master.write_text("Environment: {includefile: missing.yml, WaterDepth: 150}")
    assert main(["auto", str(master), "--to", "spec", "-o", str(output)]) == 1
    assert "250" in output.read_text()


@pytest.mark.parametrize("target", ["single", "spec"])
@pytest.mark.parametrize("nested", [False, True])
def test_repeated_includes_preserve_previous_output(paths, target, nested, capsys):
    master, output = paths
    previous = output.read_bytes()
    (master.parent / "first.yml").write_text("WaterDepth: 100")
    (master.parent / "second.yml").write_text("RefCurrentSpeed: 2")
    source = master.parent / "child.yml" if nested else master
    if nested:
        master.write_text("IncludeFile: child.yml")
    source.write_text("Environment:\n  IncludeFile: first.yml\n  IncludeFile: second.yml")

    assert main(["auto", str(master), "--to", target, "-o", str(output)]) == 1
    assert output.read_bytes() == previous
    assert "Repeated IncludeFile" in capsys.readouterr().out
    with pytest.raises(ValueError, match="Repeated IncludeFile"):
        ModularToSingleConverter().merge_to_dict(master)


@pytest.mark.parametrize("target", ["single", "spec"])
@pytest.mark.parametrize("source,fragment,key", [
    pytest.param(
        "Environment: {WaterDepth: 100, IncludeFile: inc.yml, WaterDepth: 200}",
        "WaterDepth: 50", "WaterDepth", id="depth",
    ),
    pytest.param(
        "LineTypes: {IncludeFile: inc.yml, New: B, B: {OD: 0.45}}",
        "New: A\nA: {OD: 0.30}", "New", id="create",
    ),
    pytest.param(
        "Environment: {WaveTrains: [Wave1, Wave2], IncludeFile: inc.yml, "
        "SelectedWave: Wave1, WaveDirection: 180}",
        "SelectedWave: Wave2\nWaveDirection: 100", "SelectedWave", id="waves",
    ),
    pytest.param(
        "Environment: {SelectedWave: Wave1, WaveDirection: 180, IncludeFile: inc.yml}",
        "Environment: {SelectedWave: Wave2, WaveDirection: 100}",
        "SelectedWave", id="wrapped-last",
    ),
    pytest.param(
        "IncludeFile: inc.yml\nEnvironment: {SelectedWaveIndex: 1, WaveDirection: 180}",
        "Environment: {SelectedWave: Wave2, WaveDirection: 100}",
        "SelectedWave", id="select-by-index",
    ),
    pytest.param(
        "Environment: {IncludeFile: inc.yml}",
        "<<: {WaterDepth: 50}\nWaterDepth: 200", "WaterDepth", id="yaml-merge",
    ),
])
def test_ambiguous_assignments_preserve_output(paths, target, source, fragment, key, capsys):
    """Orcina's ordered commands cannot be collapsed into one dictionary."""
    master, output = paths
    master.write_text(source)
    (master.parent / "inc.yml").write_text(fragment)
    previous = output.read_bytes()

    assert main(["auto", str(master), "--to", target, "-o", str(output)]) == 1
    assert output.read_bytes() == previous
    assert key in capsys.readouterr().out
    with pytest.raises(ValueError, match=key):
        ModularToSingleConverter().merge_to_dict(master)


@pytest.mark.parametrize("include_last", [False, True])
def test_depth_override_keeps_last_assignment_position(paths, include_last):
    master, output = paths
    (master.parent / "inc.yml").write_text("RefCurrentSpeed: 2\nWaterDepth: 50")
    entries = ["  IncludeFile: inc.yml", "  Density: 1.025\n  WaterDepth: 200"]
    master.write_text("Environment:\n" + "\n".join(reversed(entries) if include_last else entries))

    assert main(["auto", str(master), "--to", "single", "-o", str(output)]) == 0
    env = yaml.safe_load(output.read_text())["Environment"]
    assert list(env.items())[-1] == ("WaterDepth", 50 if include_last else 200)


@pytest.mark.parametrize("include_last", [False, True])
def test_native_object_sequences_replace_in_order(paths, include_last):
    """Orcina, Text data files, Examples of setting data, object lists."""
    master, output = paths
    first = {"LineTypes": [{"Name": "A", "OD": 0.30}],
             "Environment": {"WaveTrains": [{"Name": "High", "WaveHeight": 6}]}}
    second = {"LineTypes": [{"Name": "B", "OD": 0.45}],
              "Environment": {"WaveTrains": [{"Name": "Low", "WaveHeight": 1}]}}
    (master.parent / "first.yml").write_text(yaml.safe_dump(first))
    entries = ["IncludeFile: first.yml", yaml.safe_dump(second)]
    master.write_text("\n".join(reversed(entries) if include_last else entries))

    assert main(["auto", str(master), "--to", "single", "-o", str(output)]) == 0
    assert yaml.safe_load(output.read_text()) == (first if include_last else second)


def test_fragment_master_replaces_nested_wave_train_sequence(paths):
    master, output = paths
    (master.parent / "first.yml").write_text("Environment: {WaveTrains: [{Name: High, WaveHeight: 6}]}")
    master.write_text("- IncludeFile: first.yml\n- Environment: {WaveTrains: [{Name: Low, WaveHeight: 1}]}")
    assert main(["auto", str(master), "--to", "single", "-o", str(output)]) == 0
    assert yaml.safe_load(output.read_text())["Environment"]["WaveTrains"] == [
        {"Name": "Low", "WaveHeight": 1}
    ]


@pytest.mark.parametrize("text", ["", "pending", "- includefile: env.yml\n- missing.yml", "[]"])
def test_invalid_master_fails(paths, text):
    master, output = paths
    (master.parent / "env.yml").write_text(master.read_text())
    master.write_text(text)
    assert not ModularToSingleConverter().convert(master, output).success
    assert "250" in output.read_text()


def test_no_partial_dictionary(paths):
    master, _ = paths
    master.write_text("Environment: {WaterDepth: 100}\nincludefile: missing.yml")
    with pytest.raises(ValueError, match="missing.yml"):
        ModularToSingleConverter().merge_to_dict(master)


@pytest.mark.parametrize("text,success", [
    ("General:\nEnvironment: {WaterDepth: 100}", True),
    ("General: {NorthDirection: 90}\nEnvironment: {WaterDepth: 100, "
     "WaveTrains: [{WaveType: Airy, WaveDirection: ~}]}", True),
    ("General: {NorthDirection: 90}\nEnvironment: {WaterDepth: 100, RefCurrentDirection: east}", False),
    ("General: {NorthDirection: .nan}\nEnvironment: {WaterDepth: 100, RefCurrentDirection: 10}", False),
    ("General: [1]\nEnvironment: {WaterDepth: 100}", False),
])
def test_missing_or_malformed_values_give_a_report(paths, text, success):
    master, output = paths
    master.write_text(text)
    report = ModularToSpecConverter().convert(master, output)
    assert report.success is success
    if not success:
        assert "250" in output.read_text()


def test_spec_with_native_include_is_detected_as_spec(paths):
    """A spec whose generic object names a native IncludeFile stays a spec."""
    from digitalmodel.solvers.orcaflex.format_converter.format_detector import (
        FormatType,
        detect_format,
    )

    master, output = paths
    (master.parent / "hull.yml").write_text("Breadth: 24")
    master.write_text(yaml.safe_dump({
        "metadata": {"name": "riser", "description": "d", "structure": "riser",
                     "operation": "in-place"},
        "environment": {"water": {"depth": 100}},
        "generic": {"vessel_types": [{"name": "T", "properties": {"IncludeFile": "hull.yml"}}]},
    }))
    assert detect_format(master) == FormatType.SPEC
    main(["auto", str(master), "--to", "single", "-o", str(output)])
    assert yaml.safe_load(output.read_text()) == {"Environment": {"WaterDepth": 250}}


def test_auto_replaces_included_profile(paths):
    """An assignment after the include replaces the whole current table."""
    master, output = paths
    profile = "CurrentDepth, CurrentFactor, CurrentRotation"
    (master.parent / "profile.yml").write_text(
        f"WaterDepth: 100\nRefCurrentSpeed: 2\n{profile}: [[0, 1, 0], [100, 1, 0]]"
    )
    master.write_text(
        f"Environment:\n  IncludeFile: profile.yml\n  {profile}: [[0, 1, 0], [100, 0.25, 90]]"
    )
    assert main(["auto", str(master), "--to", "single", "-o", str(output)]) == 0
    env = yaml.safe_load(output.read_text())["Environment"]
    assert env["WaterDepth"] == 100
    assert env[profile] == [[0, 1, 0], [100, 0.25, 90]]
    assert env["RefCurrentSpeed"] * env[profile][-1][1] == 0.5


def test_auto_adds_objects_but_replaces_position(paths):
    master, output = paths
    (master.parent / "ship.yml").write_text("InitialPosition: [1, 2, 3]")
    (master.parent / "first.yml").write_text("Vessels: [{Name: First}]")
    master.write_text(
        "- IncludeFile: first.yml\n"
        "- Vessels: [{Name: Second, IncludeFile: ship.yml, InitialPosition: [10, 20, 30]}]"
    )
    assert main(["auto", str(master), "--to", "single", "-o", str(output)]) == 0
    assert yaml.safe_load(output.read_text())["Vessels"] == [
        {"Name": "First"}, {"Name": "Second", "InitialPosition": [10, 20, 30]},
    ]


@pytest.mark.parametrize("include_last", [False, True])
def test_auto_last_stage_duration_wins(paths, include_last):
    master, output = paths
    (master.parent / "stages.yml").write_text("StageDuration: [8, 60]")
    entries = ["  IncludeFile: stages.yml", "  StageDuration: [8, 16]"]
    master.write_text("General:\n" + "\n".join(reversed(entries) if include_last else entries))
    assert main(["auto", str(master), "--to", "single", "-o", str(output)]) == 0
    stages = yaml.safe_load(output.read_text())["General"]["StageDuration"]
    assert stages == ([8, 60] if include_last else [8, 16])
