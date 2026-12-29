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


def _resolve_api(box, **inputs):
    from digitalmodel.hydrodynamics.diffraction import resolver
    spec, _ = resolver.resolve("ship_raos", {
        "mesh_file": str(box), "water_depth": 50, "inertia_mode": "explicit",
        "estimate_inertia": True, **inputs,
    })
    return spec.vessel.inertia.mass


@pytest.mark.parametrize("where", ["top", "dimensions", "both"])
def test_displacement_with_dimensions(box, where):
    dims = {"loa": 10, "beam": 4, "draft": 2}
    if where != "top":
        dims["displacement_t"] = 82
    extra = {} if where == "dimensions" else {"displacement_t": 82}
    # 82 t is 82,000 kg; the block estimate 0.65 x 1025 x 10 x 4 x 2 is 53,300 kg.
    assert _resolve_api(box, dimensions=dims, **extra) == 82000


def test_displacement_conflict(box):
    dims = {"loa": 10, "beam": 4, "draft": 2, "displacement_t": 80}
    with pytest.raises(ValueError, match="conflicts"):
        _resolve_api(box, dimensions=dims, displacement_t=82)


@pytest.mark.parametrize("value", [True, np.True_, np.nan, np.inf, 0, -1, "82",
                                   np.timedelta64(82, "s"), 82 + 0j])
def test_displacement_domain(box, value):
    with pytest.raises(ValueError):
        _resolve_api(box, dimensions={"loa": 10, "beam": 4, "draft": 2}, displacement_t=value)


@pytest.mark.parametrize("value", [np.int32(82), np.float64(82.0)])
def test_displacement_numpy(box, value):
    assert _resolve_api(box, dimensions={"loa": 10, "beam": 4, "draft": 2}, displacement_t=value) == 82000


def test_mesh_nan_vertex(box):
    lines = box.read_text().splitlines()
    lines[4] = "nan 0 0"
    box.write_text("\n".join(lines) + "\n")
    with pytest.raises(ValueError):
        _resolve_api(box, displacement_t=82)


def test_separated_sector_beam(half):
    # Move the stored half from y = 0-4 m to y = 2-4 m, clear of the xz plane.
    lines = half.read_text().splitlines()
    for i in range(4, len(lines)):
        x, y, z = map(float, lines[i].split())
        lines[i] = f"{x} {2 + y / 2} {z}"
    half.write_text("\n".join(lines) + "\n")
    result = resolve(half, "--displacement", "82")
    assert result.exit_code == 0, result.output
    spec = schema.DiffractionSpec.from_yaml(half.with_suffix(".yml"))
    # Reflection about y = 0 spans y = -4 to 4 m, so the beam is 8 m and
    # Ixx = 82,000 kg x (0.34 x 8 m)^2 = 606,668.8 kg m2.
    assert spec.vessel.inertia.inertia_tensor["Ixx"] == pytest.approx(606668.8)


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


@pytest.mark.parametrize("slot, alias", [
    ("control_surface", "direct"), ("damping_lid", "symlink"),
    ("free_surface_zone", "hardlink"), ("control_surface", "relative_target"),
])
def test_auxiliary_input_preserved(box, slot, alias):
    directory = box.parent / "specs"
    directory.mkdir()
    mesh = directory / "aux.gdf"
    original = box.read_bytes()
    mesh.write_bytes(original)
    options = {"mesh_file": mesh.name}
    if slot == "damping_lid":
        options["damping_factor"] = 0.02
    else:
        options["type"] = "mesh"
    data = {slot: options}
    template = box.parent / "template.yml"
    template.write_text(yaml.safe_dump({"vessel": data} if slot == "control_surface" else data))
    out = mesh if alias == "direct" else directory / "alias.yml"
    if alias == "hardlink":
        out.hardlink_to(mesh)
    elif alias == "symlink":
        out.symlink_to(mesh.name)
    elif alias == "relative_target":
        out = box.parent / "alias.yml"
        out.symlink_to(mesh)
    result = resolve(box, "--template", str(template), output=out)
    assert mesh.read_bytes() == original
    assert result.exit_code == 1 and "--out" in result.output, result.output


@pytest.mark.parametrize("destination", [
    "meshes/control.gdf", "absolute", "meshes/x/../control.gdf",
    "meshes/../meshes/control.gdf", "hardlink",
])
def test_nested_mesh_preserved(box, monkeypatch, destination):
    monkeypatch.chdir(box.parent)
    mesh = box.parent / "meshes/control.gdf"
    mesh.parent.mkdir()
    original = box.read_bytes()
    mesh.write_bytes(original)
    template = box.parent / "template.yml"
    template.write_text("vessel: {control_surface: {type: mesh, mesh_file: meshes/control.gdf}}")
    out = mesh if destination == "absolute" else Path(destination)
    if destination == "hardlink":
        out = mesh.parent / "alias.yml"
        out.hardlink_to(mesh)
        # Only the template directory identifies the source from this cwd.
        monkeypatch.chdir(mesh.parent)
    result = resolve(box, "--template", str(template), output=out)
    assert mesh.read_bytes() == original
    assert result.exit_code == 1 and "--out" in result.output, result.output
    assert not (mesh.parent / "x").exists()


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


@pytest.mark.parametrize("waterline, ok", [(-0.5, False), (0.0, True)])
def test_seabed_waterline(box, waterline, ok):
    assert resolve(box).exit_code == 0
    path = box.with_suffix(".yml")
    data = yaml.safe_load(path.read_text())
    # The box reaches z = -2 m. OrcaWave exports it unshifted, so in 1.8 m of
    # water its clearance is 1.8 - 2 = -0.2 m whatever waterline_z says;
    # in 2.2 m it is +0.2 m and the AQWA placement 2.2 - 2 - 0 = +0.2 m.
    data["environment"]["water_depth"] = 1.8 if not ok else 2.2
    data["vessel"]["geometry"]["waterline_z"] = waterline
    path.write_text(yaml.safe_dump(data))
    result = CliRunner().invoke(commands.cli, ["validate-spec", str(path)])
    if ok:
        assert result.exit_code == 0, result.output
    else:
        assert result.exit_code == 1, result.output
        assert "clearance -0.2 m under the OrcaWave placement" in result.output


@pytest.mark.parametrize("depth, waterline, clearance", [
    (1.8, -0.5, 0.3),
    (1.5, -0.5, 0.0),
    (1.4, -0.5, -0.1),
    (2.2, 0.5, -0.3),
    (1.78, -0.24, 0.02),
])
def test_aqwa_seabed_placement(box, depth, waterline, clearance):
    """Aqwa Reference Manual 2025 R1 §§6.11–6.12, 11.4.1. Only OrcaWave gets +1 m."""
    from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend
    from digitalmodel.hydrodynamics.diffraction.aqwa_deck_basis import read_aqwa_basis

    assert resolve(box).exit_code == 0
    path = box.with_suffix(".yml")
    data = yaml.safe_load(path.read_text())
    data["environment"]["water_depth"] = depth
    data["vessel"]["geometry"]["waterline_z"] = waterline
    data["bodies"] = [dict(vessel=data.pop("vessel"), position=[0, 0, 1])]
    path.write_text(yaml.safe_dump(data))

    spec = schema.DiffractionSpec.from_yaml(path)
    deck = AQWABackend().generate_single(spec, box.parent / "aqwa")
    basis = read_aqwa_basis(deck)
    assert basis.waterline_z == waterline
    # In node axes the bed is at ZLWL - DPTH. The bottom remains at z = -2 m.
    nodes = deck.read_text().split("NOD5", 1)[1].split(" END", 1)[0].splitlines()
    bottom = min(float(line[40:50]) for line in nodes if line[6:11].strip().isdigit())
    assert bottom == -2
    assert bottom - (basis.waterline_z - basis.water_depth) == pytest.approx(clearance)
    result = CliRunner().invoke(commands.cli, ["validate-spec", str(path)])
    if clearance > 0:
        assert result.exit_code == 0, result.output
    else:
        assert result.exit_code == 1, result.output
        assert f"clearance {clearance:g} m under the AQWA placement" in result.output


@pytest.mark.parametrize("invalid", [
    True, np.True_, np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "s"),
    np.datetime64("2024-01-01"), 1 + 0j, "bad",
])
def test_aqwa_waterline_domain(box, invalid):
    from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend

    assert resolve(box).exit_code == 0
    spec = schema.DiffractionSpec.from_yaml(box.with_suffix(".yml"))
    spec.vessel.geometry.waterline_z = invalid  # Exercise the writer after schema validation.
    with pytest.raises((TypeError, ValueError), match="waterline_z"):
        AQWABackend().build_deck2(spec)


def test_aqwa_foot_mesh_clearance(box):
    from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend
    from digitalmodel.hydrodynamics.diffraction.aqwa_deck_basis import read_aqwa_basis

    # A 30 x 12 x 6 ft hull. The SI depth and waterline stay in metres.
    # WAMIT v7.4 §6.1 specifies GRAV in ft/s² for a GDF in feet.
    np.savetxt(box, 3 * np.loadtxt(box, skiprows=4), header="Box\n1 32.174\n0 0\n5", comments="")
    template = box.with_suffix(".yaml")
    template.write_text("vessel: {geometry: {length_units: ft}}")
    assert resolve(box, "--template", str(template)).exit_code == 0
    path = box.with_suffix(".yml")
    spec = schema.DiffractionSpec.from_yaml(path)
    spec.environment.water_depth = 3
    spec.to_yaml(path)
    result = CliRunner().invoke(commands.cli, ["validate-spec", str(path)])
    assert result.exit_code == 0, result.output
    deck = AQWABackend().generate_single(spec, box.parent / "aqwa")
    basis = read_aqwa_basis(deck)
    cards = deck.read_text().split("NOD5", 1)[1].split(" END", 1)[0].splitlines()
    nodes = np.array([[float(line[i:i + 10]) for i in (20, 30, 40)]
                      for line in cards if line[6:11].strip().isdigit() and int(line[6:11]) != 98000])
    # 6 ft x 0.3048 m/ft = 1.8288 m. Clearance = 3 - 1.8288 = 1.1712 m.
    assert basis.water_depth + nodes[:, 2].min() - basis.waterline_z == pytest.approx(1.1712)
    np.testing.assert_allclose(np.ptp(nodes, axis=0), [9.144, 3.6576, 1.8288])
    assert basis.centre_of_gravity == pytest.approx(spec.vessel.inertia.centre_of_gravity)


def test_resolver_waterline_stays_in_metres(box):
    from digitalmodel.hydrodynamics.diffraction import resolver

    # A 2 ft bottom below the mesh origin and waterline 0.1 m below it.
    _, ledger = resolver.resolve("ship_raos", {
        "mesh_file": str(box), "water_depth": 3, "estimate_inertia": True,
        "partial_spec": {"vessel": {"geometry": {"length_units": "ft", "waterline_z": -0.1}}},
    })
    dims = next(row.value for row in ledger if row.field == "vessel.principal_dimensions")
    assert dims["draft"] == pytest.approx(0.5096)  # 2 × 0.3048 - 0.1 m


@pytest.mark.parametrize("field", ["waterline_z", "position", "attitude"])
@pytest.mark.parametrize("invalid", [np.timedelta64(1, "ns"), np.array(True)])
def test_placement_before_float_conversion(vessel, field, invalid):
    # Either input would become 1.0 if converted before checking its type.
    with pytest.raises(ValueError, match=field):
        if field == "waterline_z":
            schema.VesselGeometry(mesh_file="box.gdf", waterline_z=invalid)
        else:
            schema.BodySpec(vessel=vessel, **{field: [0, 0, invalid]})


def test_orcawave_seabed_attitude(box):
    """OrcaWave Theory, Coordinate systems, and Data, Bodies. Check the native field order."""
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend

    # Native exports of Orcina validation report R1429 §2.3 and example L04.
    # Heel is first, heading last, leaving trim in the middle.
    root = Path(__file__).parents[3] / "docs/domains/orcawave"
    cylinder = root / "L00_validation_wamit/2.3/benchmark/test01a_input.yml"
    platform = root / "examples/L04 Sectional bodies/L04 Sectional bodies.yml"
    heeled = yaml.safe_load(cylinder.read_text(encoding="utf-8-sig"))["Bodies"][0]
    bodies = yaml.safe_load(platform.read_text(encoding="utf-8-sig"))["Bodies"]
    port = next(b for b in bodies if b["BodyName"] == "Port pontoon")
    assert heeled["BodyMeshAttitude"] == [15, 0, 0]
    assert port["BodyMeshAttitude"] == [0, 0, 120]

    assert resolve(box).exit_code == 0
    path = box.with_suffix(".yml")
    data = yaml.safe_load(path.read_text())
    data["environment"]["water_depth"] = 3
    data["bodies"] = [dict(vessel=data.pop("vessel"), attitude=[-15, 10, 120])]
    path.write_text(yaml.safe_dump(data))
    spec = schema.DiffractionSpec.from_yaml(path)
    deck = OrcaWaveBackend().generate_single(spec, box.parent / "orcawave")
    assert yaml.safe_load(deck.read_text())["Bodies"][0]["BodyMeshAttitude"] == [-15, 10, 120]

    # The lowest corner is (10, 4, -2). Right-handed heel lowers +y here,
    # positive trim lowers +x and heading leaves z alone. In degrees,
    # 3 - 10 sin(10) - (4 sin(15) + 2 cos(15)) cos(10) = -1.65853227 m.
    result = CliRunner().invoke(commands.cli, ["validate-spec", str(path)])
    assert result.exit_code == 1, result.output
    assert "clearance -1.65853 m under the OrcaWave placement" in result.output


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
