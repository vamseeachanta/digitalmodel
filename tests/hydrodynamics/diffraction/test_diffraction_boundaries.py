"""Public input and CLI boundaries for diffraction models."""
import json
from pathlib import Path
from unittest.mock import Mock

from click.testing import CliRunner
import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction import cli as commands
from digitalmodel.hydrodynamics.diffraction import input_schemas as schema
from digitalmodel.hydrodynamics.diffraction import long_wave_limits as limits
from digitalmodel.hydrodynamics.diffraction.gmsh_mesh_builder import GmshMeshSpec


@pytest.fixture
def box(tmp_path):
    sample = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf"
    vertices = np.loadtxt(sample, skiprows=4).reshape(5, 4, 3) * [10, 4, 2]
    path = tmp_path / "box.gdf"
    np.savetxt(path, vertices.reshape(-1, 3), header="Box\n1 9.81\n0 0\n5", comments="")
    return path


@pytest.fixture
def half(box):
    lines = box.read_text().splitlines()
    lines[2:4] = ["0 1", "4"]
    del lines[8:12]  # No wall on the y=0 symmetry cut.
    box.write_text("\n".join(lines) + "\n")
    return box


def resolve(mesh, *args, output=None):
    return CliRunner().invoke(commands.cli, [
        "resolve", "--mesh", str(mesh), "--estimate-inertia", "--inertia-mode", "explicit",
        "--outcome", "ship_raos", "--water-depth", "50",
        "--out", str(output or mesh.with_suffix(".yml")), *args,
    ])


@pytest.mark.parametrize("mass", ["82", "-1", "nan"])
def test_displacement(box, mass):
    result = resolve(box, "--displacement", mass)
    if mass == "82":
        assert result.exit_code == 0, result.output
        assert schema.DiffractionSpec.from_yaml(box.with_suffix(".yml")).vessel.inertia.mass == 82000
    else:
        assert result.exit_code == 1 and "displacement" in result.output


@pytest.mark.parametrize("suffix", [".stl", ".dat"])
def test_symmetry_conversion(half, suffix):
    target = half.with_suffix(suffix)
    result = CliRunner().invoke(commands.cli, ["mesh-convert", str(half), str(target)])
    assert result.exit_code == 1 and "symmetry" in result.output
    assert not target.exists()


def test_sector_mass(half):
    result = resolve(half)
    assert result.exit_code == 0, result.output
    spec = schema.DiffractionSpec.from_yaml(half.with_suffix(".yml"))
    assert spec.vessel.geometry.symmetry == "xz"
    assert spec.vessel.inertia.mass == 0.65 * 1025 * 10 * 8 * 2
    template = half.with_suffix(".yaml")
    template.write_text("vessel: {geometry: {symmetry: none}}")
    conflict = resolve(half, "--template", str(template))
    assert conflict.exit_code == 1 and "symmetry" in conflict.output


@pytest.mark.parametrize("destination", ["mesh", "template", "hardlink"])
def test_input_preserved(box, destination):
    template = box.with_suffix(".yaml")
    template.write_text("{}")
    out = box if destination == "mesh" else template
    if destination == "hardlink":
        out = box.with_suffix(".link")
        out.hardlink_to(box)
    original = out.read_bytes()
    result = resolve(box, "--template", str(template), output=out)
    assert out.read_bytes() == original
    assert result.exit_code == 1


@pytest.mark.parametrize("depth, z, pitch", [(1, 0, 0), (3, -1, 0), (5, 0, 90)])
def test_seabed(box, depth, z, pitch):
    assert resolve(box).exit_code == 0
    path = box.with_suffix(".yml")
    data = yaml.safe_load(path.read_text())
    data["environment"]["water_depth"] = depth
    data["bodies"] = [dict(vessel=data.pop("vessel"), position=[0, 0, z], attitude=[0, pitch, 0])]
    path.write_text(yaml.safe_dump(data))
    result = CliRunner().invoke(commands.cli, ["validate-spec", str(path)])
    assert result.exit_code == 1 and "clearance" in result.output, result.output


def test_failed_aqwa_validation(tmp_path, monkeypatch, fail_diffraction_results):
    converter = Mock()
    converter.return_value.convert_to_unified_schema.return_value = fail_diffraction_results
    converter.return_value.deck_check = None
    monkeypatch.setattr(commands, "AQWAConverter", converter)
    exporter = Mock()
    monkeypatch.setattr(commands, "OrcaFlexExporter", exporter)
    result = CliRunner().invoke(commands.cli, [
        "convert-aqwa", str(tmp_path), "RUN", "-d", "50", "-o", str(tmp_path), "-f", "vessel_type",
    ])
    assert "Validation: FAIL" in result.output, result.output
    exporter.assert_not_called()
    assert result.exit_code == 1


@pytest.mark.parametrize("command", ["batch", "batch-aqwa", "batch-orcawave"])
def test_batch_failure(tmp_path, command):
    report = tmp_path / "batch_report.json"
    config = tmp_path / "config.yml"
    if command == "batch":
        cfg = dict(configurations=[dict(vessel_name="box", source_type="aqwa",
                   source_path=str(tmp_path), output_dir=str(tmp_path), water_depth=-2)],
                   report_output=str(report))
        args = []
    else:
        cfg = dict(jobs=[dict(spec_path=str(tmp_path / "absent.yml"))])
        args = ["--dry-run", "-o", str(tmp_path)]
    config.write_text(json.dumps(cfg))
    result = CliRunner().invoke(commands.cli, [command, str(config), *args])
    assert report.exists() and "Failed" in result.output, result.output
    assert result.exit_code == 1


@pytest.mark.parametrize("draft", [True, np.inf])
def test_draft(draft):
    with pytest.raises(ValueError, match="draft"):
        GmshMeshSpec.from_dict(dict(geometry_type="box_barge", length=20, beam=6,
                                    draft=draft)).validate_for_geometry()


@pytest.fixture
def vessel():
    data = yaml.safe_load((Path(__file__).parent / "fixtures/spec_ship_raos.yml").read_text())
    return data["vessel"]


def test_boolean_mass(vessel):
    vessel["inertia"]["mass"] = True
    with pytest.raises(ValueError, match="mass"):
        schema.VesselSpec(**vessel)


def test_boolean_depth():
    with pytest.raises(ValueError, match="water_depth"):
        schema.EnvironmentSpec(water_depth=True)


def test_buoyancy_boolean():
    with pytest.raises(ValueError, match="buoyancy"):
        schema.VesselGeometry(mesh_file="box.gdf", buoyancy_relative_tolerance=True)


def test_fixed_heave(vessel):
    vessel["fixed_dofs"] = ["Heave"]
    assert schema.VesselSpec(**vessel).fixed_dofs == ["heave"]
    vessel["fixed_dofs"] = ["heev"]
    with pytest.raises(ValueError, match="fixed_dofs"):
        schema.VesselSpec(**vessel)


def test_origin(vessel):
    vessel["inertia"]["inertia_tensor_origin"] = "center_of_mass"
    with pytest.raises(ValueError, match="inertia_tensor_origin"):
        schema.VesselSpec(**vessel)


@pytest.mark.parametrize("values", [[True, 10], [-5, 10], [np.nan, 10], [], [0]])
def test_periods(values):
    with pytest.raises(ValueError, match="values"):
        schema.FrequencySpec(input_type="period", values=values)
    assert schema.FrequencySpec(input_type="period", values=[10]).to_frequencies_rad_s() == pytest.approx([0.62831853])


@pytest.mark.parametrize("field, vector", [("position", [1, 2]), ("attitude", [0, 0, np.nan])])
def test_body_vectors(vessel, field, vector):
    with pytest.raises(ValueError, match=field):
        schema.BodySpec(vessel=vessel, **{field: vector})


def test_boolean_plausibility():
    with pytest.raises(ValueError):
        limits.judge(0.1, 1, True, body_length=50, omega=0.2, depth=np.inf)


@pytest.mark.parametrize("heading", [True, np.nan])
def test_heading(heading):
    with pytest.raises(ValueError):
        limits.expected_rao("heave", 0.2, heading, np.inf)


def test_natural_frequency():
    with pytest.raises(ValueError):
        limits.dynamic_amplification(0.5, True)
