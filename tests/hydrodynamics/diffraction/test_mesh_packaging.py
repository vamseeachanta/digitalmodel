"""Tests for shared mesh packaging (#605/#606/#609 review sweep).

Covers:
- WAMIT .csf control-surface passthrough (native OrcaWave control-surface
  format; L00_validation_wamit 2.7/2.8 golden specs reference .csf files)
- .csf stays invalid for body panel meshes
- mesh_format recorded on packaged control surfaces (ControlSurfaceSpec's
  optional format previously skipped the rewrite entirely)
- destination basename collisions fail loud instead of silently overwriting
"""

from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction import mesh_packaging
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.mesh_packaging import (
    package_spec_meshes,
)
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import OrcaWaveRunner, RunConfig
from digitalmodel.hydrodynamics.diffraction.quality_gates import MeshQualityError


def _spec_data(mesh_file: str = "hull.gdf") -> dict:
    return {
        "vessel": {
            "name": "TestVessel",
            "geometry": {"mesh_file": mesh_file},
            "inertia": {
                "mass": 1000.0,
                "centre_of_gravity": [0.0, 0.0, 0.0],
                "radii_of_gyration": [1.0, 2.0, 3.0],
            },
        },
        "environment": {"water_depth": 100.0},
        "frequencies": {"input_type": "frequency", "values": [0.5, 1.0]},
        "wave_headings": {"values": [0.0, 90.0]},
    }


@pytest.mark.parametrize("omitted", [0, 2, 3])
def test_runner_blocks_crossed_panel_without_buoyancy_check(tmp_path, omitted):
    """Reverse the open box after crossing the side at y=0."""
    fixture = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf"
    panels = np.loadtxt(fixture, skiprows=4).reshape(-1, 4, 3)
    x, y, z = panels.transpose(2, 0, 1)
    edge = (y == 0) & (z == 0)
    x[edge] = 0.75 * (1 - x[edge])
    remaining = np.delete(panels, omitted, axis=0)[:, [0, 3, 2, 1]]
    np.savetxt(
        tmp_path / "hull.gdf", remaining.reshape(-1, 3), fmt="%f",
        header=f"Open box\n1 9.81\n0 0\n{len(remaining)}", comments="",
    )
    spec = DiffractionSpec.model_validate(_spec_data())
    assert spec.vessel.geometry.buoyancy_relative_tolerance is None
    out = tmp_path / "out"
    runner = OrcaWaveRunner(RunConfig(output_dir=out, dry_run=True))
    reason = f"crossed edges in wetted panel {0 if omitted == 0 else 1}"
    with pytest.raises(MeshQualityError, match=reason):
        runner.prepare(spec, spec_path=tmp_path / "spec.yml")

    report, = json.loads((out / "mesh_quality_report.json").read_text())
    assert report["status"] == "FAIL"
    assert any(reason in issue for issue in report["blocking"])
    assert not (out / "TestVessel.yml").exists()


def _multibody_spec_data(mesh_a: str, mesh_b: str) -> dict:
    def body(name: str, mesh: str) -> dict:
        return {
            "vessel": {
                "name": name,
                "geometry": {"mesh_file": mesh},
                "inertia": {
                    "mass": 1000.0,
                    "centre_of_gravity": [0.0, 0.0, 0.0],
                    "radii_of_gyration": [1.0, 2.0, 3.0],
                },
            }
        }

    return {
        "bodies": [body("HullA", mesh_a), body("HullB", mesh_b)],
        "environment": {"water_depth": 100.0},
        "frequencies": {"input_type": "frequency", "values": [0.5, 1.0]},
        "wave_headings": {"values": [0.0, 90.0]},
    }



@pytest.mark.parametrize("route", ["runner", "implicit_runner", "converter", "programmatic", "loaded"])
@pytest.mark.parametrize("partial", [False, True])
def test_symmetric_packaged_mesh_resolves_from_caller_folder(tmp_path, route, partial):
    """A decoy beside the spec must never replace the packaged mesh check."""
    import yaml
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend
    from digitalmodel.hydrodynamics.diffraction.orcawave_runner import OrcaWaveRunner, RunConfig
    from digitalmodel.hydrodynamics.diffraction.spec_converter import SpecConverter

    case = tmp_path / "case"
    meshes = case / "meshes"
    meshes.mkdir(parents=True)
    source = Path(__file__).resolve().parents[3] / "examples/hydrodynamics/diffraction/unit_box_rao/unit_box.gdf"
    lines = source.read_text(encoding="utf-8").splitlines()
    for index in range(4, len(lines)):
        x, y, z = map(float, lines[index].split())
        lines[index] = f"{x:.6f} {y - 0.5:.6f} {z:.6f}"
    assert {float(line.split()[1]) for line in lines[4:]} == {-0.5, 0.5}
    if partial:
        # Omit the panel on x = 0 so reflection does not duplicate an interior wall.
        lines = lines[:-4]
        lines[3] = "4"
    lines[2] = "1 0" if partial else "0 0"
    (meshes / "hull.gdf").write_text("\n".join(lines) + "\n", encoding="utf-8")
    lines[2] = "0 0" if partial else "1 1"
    (case / "hull.gdf").write_text("\n".join(lines) + "\n", encoding="utf-8")
    data = _spec_data("meshes/hull.gdf")
    data["vessel"]["geometry"]["symmetry"] = "yz" if partial else "none"
    spec_path = case / "spec.yml"
    spec_path.write_text(yaml.safe_dump(data), encoding="utf-8")
    output = tmp_path / "out"

    def generate():
        if route == "converter":
            return SpecConverter(spec_path).convert(solver="orcawave", output_dir=output)
        if route in {"runner", "implicit_runner"}:
            runner = OrcaWaveRunner(RunConfig(output_dir=output, generate_modular=True))
            result = runner.prepare(
                DiffractionSpec.from_yaml(spec_path),
                spec_path=spec_path if route == "runner" else None,
            )
            assert result.modular_files
            return result.input_file
        if route == "loaded":
            spec = DiffractionSpec.from_yaml(spec_path)
            packaged, _, _ = package_spec_meshes(spec, output)
            return OrcaWaveBackend().generate_single(packaged, output)
        spec = DiffractionSpec.model_validate(data)
        assert spec._source_dir is None
        packaged, _, _ = package_spec_meshes(spec, output, spec_dir=case)
        assert spec._source_dir is None
        return OrcaWaveBackend().generate_single(packaged, output)

    emitted = yaml.safe_load(generate().read_text(encoding="utf-8"))
    assert emitted["Bodies"][0]["BodyMeshSymmetry"] == ("yz plane" if partial else "None")
    assert emitted["Bodies"][0]["BodyMeshFileName"] == "hull.gdf"


class TestCsfControlSurfacePassthrough:
    def test_csf_control_surface_packages_unchanged(self, tmp_path: Path):
        """A .csf control surface is a valid native OrcaWave input and must
        package (previously hard-rejected with 'Unsupported mesh format')."""
        source = Path(__file__).parent.parent / "bemrosetta/fixtures/sample_box.gdf"
        (tmp_path / "hull.gdf").write_bytes(source.read_bytes())
        (tmp_path / "cs.csf").write_text("csf data")
        data = _spec_data()
        data["vessel"]["control_surface"] = {
            "type": "mesh",
            "mesh_file": "cs.csf",
        }
        spec = DiffractionSpec.model_validate(data)
        out = tmp_path / "out"

        packaged_spec, packaged, _ = package_spec_meshes(
            spec, out, spec_dir=tmp_path, solver="orcawave", quality_gates=False
        )

        names = {p.name for p in packaged}
        assert "cs.csf" in names
        assert (out / "cs.csf").read_text() == "csf data"
        cs = packaged_spec.vessel.control_surface
        assert cs.mesh_file == "cs.csf"
        # The packaged format is recorded so the backend emits 'Wamit csf'.
        assert cs.mesh_format == "csf"

    def test_csf_body_mesh_still_rejected(self, tmp_path: Path):
        """.csf is control-surface-only: a .csf BODY panel mesh has no valid
        OrcaWave interpretation and must keep failing loud."""
        (tmp_path / "hull.csf").write_text("csf")
        spec = DiffractionSpec.model_validate(_spec_data(mesh_file="hull.csf"))
        with pytest.raises(ValueError, match="Unsupported mesh format"):
            package_spec_meshes(
                spec,
                tmp_path / "out",
                spec_dir=tmp_path,
                solver="orcawave",
                quality_gates=False,
            )


class TestControlSurfaceFormatRewrite:
    def test_gdf_control_surface_format_recorded(self, tmp_path: Path):
        """Packaging a .gdf control surface must record mesh_format='gdf' on
        the packaged spec (previously left None, so the backend emitted
        'Wamit csf' for GDF content)."""
        source = Path(__file__).parent.parent / "bemrosetta/fixtures/sample_box.gdf"
        (tmp_path / "hull.gdf").write_bytes(source.read_bytes())
        (tmp_path / "cs.gdf").write_text("cs")
        data = _spec_data()
        data["vessel"]["control_surface"] = {
            "type": "mesh",
            "mesh_file": "cs.gdf",
        }
        spec = DiffractionSpec.model_validate(data)

        packaged_spec, _, _ = package_spec_meshes(
            spec,
            tmp_path / "out",
            spec_dir=tmp_path,
            solver="orcawave",
            quality_gates=False,
        )

        assert packaged_spec.vessel.control_surface.mesh_format == "gdf"

    def test_packaged_yaml_declares_wamit_gdf(self, tmp_path: Path):
        """End-to-end: packaged .gdf control surface generates
        BodyControlSurfaceMeshFormat 'Wamit gdf' (native pairing in the L03
        Semi-sub multibody example), not 'Wamit csf'."""
        import yaml

        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        source = Path(__file__).parent.parent / "bemrosetta/fixtures/sample_box.gdf"
        (tmp_path / "hull.gdf").write_bytes(source.read_bytes())
        (tmp_path / "cs.gdf").write_text("cs")
        data = _spec_data()
        data["vessel"]["control_surface"] = {
            "type": "mesh",
            "mesh_file": "cs.gdf",
        }
        spec = DiffractionSpec.model_validate(data)
        out = tmp_path / "out"
        packaged_spec, _, _ = package_spec_meshes(
            spec, out, spec_dir=tmp_path, solver="orcawave", quality_gates=False
        )
        generated = OrcaWaveBackend().generate_single(packaged_spec, out)
        body = yaml.safe_load(generated.read_text())["Bodies"][0]
        assert body["BodyControlSurfaceMeshFormat"] == "Wamit gdf"


class TestDestinationCollisions:
    def test_same_basename_different_dirs_disambiguated(self, tmp_path: Path):
        """Two distinct meshes sharing a basename must not silently overwrite
        each other: each body keeps its own (renamed) mesh."""
        (tmp_path / "hull_a").mkdir()
        (tmp_path / "hull_b").mkdir()
        (tmp_path / "hull_a" / "mesh.gdf").write_text("A")
        (tmp_path / "hull_b" / "mesh.gdf").write_text("B")
        spec = DiffractionSpec.model_validate(
            _multibody_spec_data("hull_a/mesh.gdf", "hull_b/mesh.gdf")
        )
        out = tmp_path / "out"

        packaged_spec, packaged, _ = package_spec_meshes(
            spec, out, spec_dir=tmp_path, solver="orcawave", quality_gates=False
        )

        # Both meshes survive with distinct names and correct contents.
        assert (out / "mesh.gdf").read_text() == "A"
        assert (out / "mesh_2.gdf").read_text() == "B"
        # Each spec slot points at its own body's mesh.
        assert packaged_spec.bodies[0].vessel.geometry.mesh_file == "mesh.gdf"
        assert packaged_spec.bodies[1].vessel.geometry.mesh_file == "mesh_2.gdf"
        assert {p.name for p in packaged} == {"mesh.gdf", "mesh_2.gdf"}

    def test_hard_link_and_occupied_suffix_preserved(self, tmp_path):
        # Same-name hulls need two slots. The 2 m draft hull already in slot 2
        # belongs to neither input and must survive the copy.
        fixture = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf"
        shallow = fixture.read_bytes()
        deep = shallow.replace(b"-1.000000", b"-2.000000")
        assert shallow != deep
        source = tmp_path / "a.gdf"
        source.write_bytes(shallow)
        other = tmp_path / "other" / source.name
        other.parent.mkdir()
        other.write_bytes(shallow.replace(b"-1.000000", b"-3.000000"))
        out = tmp_path / "out"
        out.mkdir()
        (out / source.name).hardlink_to(source)
        preserved = out / "a_2.gdf"
        preserved.write_bytes(deep)
        spec = DiffractionSpec.model_validate(_multibody_spec_data("a.gdf", "other/a.gdf"))

        _, paths, _ = package_spec_meshes(spec, out, tmp_path, quality_gates=False)

        assert preserved.read_bytes() == deep
        assert paths == [out / "a.gdf", out / "a_3.gdf"]
        assert paths[0].samefile(source)
        assert paths[1].read_bytes() == other.read_bytes()

    @pytest.mark.parametrize("quality_gates", [True, False])
    @pytest.mark.parametrize("third_name", ["a_2.gdf", "A_3.gdf"])
    @pytest.mark.parametrize("linked", [True, False])
    def test_suffix_then_basename_keeps_each_hull(
        self, tmp_path, quality_gates, third_name, linked
    ):
        """A later basename cannot take a skipped or assigned suffix."""
        box = (Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf").read_bytes()
        inputs = ["one/a.gdf", "two/a.gdf", f"three/{third_name}"]
        hulls = [box.replace(b"-1.000000", f"-{d}.000000".encode()) for d in (1, 2, 3)]
        for name, hull in zip(inputs, hulls):
            path = tmp_path / name
            path.parent.mkdir()
            path.write_bytes(hull)
        out = tmp_path / "out"
        out.mkdir()
        occupied = out / "a_2.gdf"
        if linked:
            occupied.hardlink_to(tmp_path / inputs[1])
        else:
            occupied.write_bytes(box)
        original = occupied.read_bytes()
        data = _multibody_spec_data(*inputs[:2])
        data["bodies"].append({"vessel": _spec_data(inputs[2])["vessel"]})
        spec = DiffractionSpec.model_validate(data)

        packaged, paths, _ = package_spec_meshes(
            spec, out, tmp_path, quality_gates=quality_gates
        )

        assert [(tmp_path / name).read_bytes() for name in inputs] == hulls
        assert occupied.read_bytes() == original
        assert paths[1] == (occupied if linked else out / "a_3.gdf")
        if linked:
            assert paths[1].samefile(tmp_path / inputs[1])
        # The package must still resolve to three files on a case-insensitive volume.
        assert len({path.name.casefold() for path in paths}) == 3
        assert [out / b.vessel.geometry.mesh_file for b in packaged.bodies] == paths
        assert [path.read_bytes() for path in paths] == hulls

    @pytest.mark.parametrize("quality_gates", [True, False])
    def test_uppercase_copy_keeps_name_and_uses_gdf_format(self, tmp_path, quality_gates):
        box = (Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf").read_bytes()
        (tmp_path / "a.gdf").write_bytes(box)
        spec = DiffractionSpec.model_validate(_spec_data("a.gdf"))
        out = tmp_path / "out"
        out.mkdir()
        (out / "A.GDF").write_bytes(box)

        packaged, paths, _ = package_spec_meshes(
            spec, out, tmp_path, quality_gates=quality_gates
        )

        assert [path.name for path in paths] == ["A.GDF"]
        assert packaged.vessel.geometry.mesh_file == "A.GDF"
        assert packaged.vessel.geometry.mesh_format.value == "gdf"
        assert paths[0].read_bytes() == box

    def test_repeated_conversion_reuses_only_identical_output(self, tmp_path):
        fixture = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.dat"
        source = tmp_path / fixture.name
        source.write_bytes(fixture.read_bytes())
        spec = DiffractionSpec.model_validate(_spec_data(source.name))
        out = tmp_path / "out"
        _, first, _ = package_spec_meshes(spec, out, tmp_path)
        original = first[0].read_bytes()

        _, repeat, _ = package_spec_meshes(spec, out, tmp_path)
        assert repeat == first == [out / "sample_box.gdf"]
        source.write_bytes(source.read_bytes().replace(b"-1.000000", b"-2.000000"))
        _, changed, _ = package_spec_meshes(spec, out, tmp_path)
        assert changed == [out / "sample_box_2.gdf"]
        assert changed[0].read_bytes() != original
        assert first[0].read_bytes() == original

    def test_repeat_packaging_reuses_unchanged_copies_only(self, tmp_path):
        """Preparing an approved launch again must keep the same inputs."""
        spec = DiffractionSpec.model_validate(_multibody_spec_data("a.gdf", "two/a.gdf"))
        (tmp_path / "a.gdf").write_bytes(b"one")
        (tmp_path / "two").mkdir()
        other = tmp_path / "two/a.gdf"
        other.write_bytes(b"two")
        out = tmp_path / "out"
        _, first, _ = package_spec_meshes(spec, out, tmp_path, quality_gates=False)
        _, repeat, _ = package_spec_meshes(spec, out, tmp_path, quality_gates=False)
        assert repeat == first == [out / "a.gdf", out / "a_2.gdf"]
        other.write_bytes(b"new")
        _, changed, _ = package_spec_meshes(spec, out, tmp_path, quality_gates=False)
        assert changed == [first[0], out / "a_3.gdf"]
        assert first[1].read_bytes() == b"two"
        assert changed[1].read_bytes() == b"new"

    def test_same_file_referenced_twice_is_fine(self, tmp_path: Path):
        """Two references to the SAME file are not a collision."""
        (tmp_path / "mesh.gdf").write_text("shared")
        spec = DiffractionSpec.model_validate(
            _multibody_spec_data("mesh.gdf", "mesh.gdf")
        )
        _, packaged, _ = package_spec_meshes(
            spec,
            tmp_path / "out",
            spec_dir=tmp_path,
            solver="orcawave",
            quality_gates=False,
        )
        assert (tmp_path / "out" / "mesh.gdf").read_text() == "shared"

    def test_legacy_copy_spec_meshes_removed(self):
        """#4642: the legacy basename-copy helper ``copy_spec_meshes`` is removed.

        Collision behaviour of the surviving path is covered by
        ``test_same_basename_different_dirs_disambiguated``.
        """
        assert not hasattr(mesh_packaging, "copy_spec_meshes")

    def test_legacy_orcawave_copy_mesh_files_removed(self):
        """#4642: ``OrcaWaveRunner._copy_mesh_files`` (no call site) is removed."""
        assert not hasattr(OrcaWaveRunner, "_copy_mesh_files")


def test_auxiliary_mesh_roles_with_same_basename_keep_distinct_bytes(tmp_path: Path):
    """Issue #609: distinct sources keep their bytes across all mesh roles."""
    # Synthetic ASCII sentinels are the byte-copy oracle, independent of mesh
    # parsing. All panel roles deliberately claim the same ready-format basename.
    expected_payloads = {
        "body_a": b"body a panels\n",
        "body_b": b"body b panels\n",
        "control_a": b"body a control surface\n",
        "control_b": b"body b control surface\n",
        "lid": b"damping lid panels\n",
        "zone": b"free surface zone panels\n",
    }
    sources = {}
    for role, payload in expected_payloads.items():
        source = tmp_path / role / ("mesh.fdf" if role == "zone" else "mesh.gdf")
        source.parent.mkdir()
        source.write_bytes(payload)
        sources[role] = source.relative_to(tmp_path).as_posix()

    data = _multibody_spec_data(sources["body_a"], sources["body_b"])
    body_a, body_b = data["bodies"]
    body_a["control_surface"] = {"type": "mesh", "mesh_file": sources["control_a"]}
    body_b["vessel"]["control_surface"] = {
        "type": "mesh", "mesh_file": sources["control_b"]
    }
    data["damping_lid"] = {
        "mesh_file": sources["lid"],
        # Schema-only input: DampingLidSpec requires a positive damping factor;
        # unity is the multiplicative identity, not a physical calibration.
        "damping_factor": 1.0,
    }
    data["free_surface_zone"] = {"mesh_file": sources["zone"]}
    spec = DiffractionSpec.model_validate(data)
    out = tmp_path / "out"

    packaged_spec, packaged, _ = package_spec_meshes(
        spec, out, spec_dir=tmp_path, solver="orcawave", quality_gates=False
    )

    packaged_a, packaged_b = packaged_spec.bodies
    destinations = {
        "body_a": packaged_a.vessel.geometry.mesh_file,
        "body_b": packaged_b.vessel.geometry.mesh_file,
        "control_a": packaged_a.control_surface.mesh_file,
        "control_b": packaged_b.vessel.control_surface.mesh_file,
        "lid": packaged_spec.damping_lid.mesh_file,
        "zone": packaged_spec.free_surface_zone.mesh_file,
    }
    assert len(set(destinations.values())) == len(expected_payloads)
    assert set(packaged) == {out / name for name in destinations.values()}
    assert {
        role: (out / name).read_bytes() for role, name in destinations.items()
    } == expected_payloads


def test_shared_auxiliary_mesh_resolves_to_one_destination(tmp_path: Path):
    """Issue #609: a source shared across roles reuses its collision-safe name."""
    # Literal ASCII payloads distinguish the separate body from the shared file.
    body_payload = b"separate body panels\n"
    shared_payload = b"shared auxiliary panels\n"
    for folder, payload in (("body", body_payload), ("shared", shared_payload)):
        source = tmp_path / folder / "mesh.gdf"
        source.parent.mkdir()
        source.write_bytes(payload)

    data = _multibody_spec_data("body/mesh.gdf", "shared/mesh.gdf")
    body_a, body_b = data["bodies"]
    body_a["control_surface"] = {
        "type": "mesh", "mesh_file": "shared/./mesh.gdf"
    }
    body_b["vessel"]["control_surface"] = {
        "type": "mesh", "mesh_file": str(tmp_path / "shared" / "mesh.gdf")
    }
    data["damping_lid"] = {
        "mesh_file": "shared/mesh.gdf",
        # Same schema-only unit coefficient as the distinct-source case above.
        "damping_factor": 1.0,
    }
    data["free_surface_zone"] = {"mesh_file": "shared/./mesh.gdf"}
    spec = DiffractionSpec.model_validate(data)
    out = tmp_path / "out"

    packaged_spec, packaged, _ = package_spec_meshes(
        spec, out, spec_dir=tmp_path, solver="orcawave", quality_gates=False
    )

    packaged_a, packaged_b = packaged_spec.bodies
    separate_name = packaged_a.vessel.geometry.mesh_file
    shared_name = packaged_b.vessel.geometry.mesh_file
    assert separate_name != shared_name
    assert {
        packaged_a.control_surface.mesh_file,
        packaged_b.vessel.control_surface.mesh_file,
        packaged_spec.damping_lid.mesh_file,
        packaged_spec.free_surface_zone.mesh_file,
    } == {shared_name}
    assert (out / separate_name).read_bytes() == body_payload
    assert (out / shared_name).read_bytes() == shared_payload
    expected_destinations = {out / separate_name, out / shared_name}
    assert set(packaged) == expected_destinations
    assert set(out.iterdir()) == expected_destinations


class TestConversionFailureKeepsEvidence:
    """#2124: a failed conversion must not delete its staging evidence."""

    @staticmethod
    def _stl_spec(tmp_path: Path) -> DiffractionSpec:
        (tmp_path / "hull.stl").write_text("solid hull\nendsolid hull\n")
        return DiffractionSpec.model_validate(_spec_data("hull.stl"))

    def test_failed_conversion_keeps_staging_and_original_exception(
        self, tmp_path: Path, monkeypatch
    ):
        from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline

        boom = RuntimeError("converter crashed mid-write")

        def crash(self, source, solver, convert_dir):
            (Path(convert_dir) / "hull.gdf").write_text("partial")
            raise boom

        monkeypatch.setattr(MeshPipeline, "prepare_for_solver", crash)
        out = tmp_path / "out"
        with pytest.raises(RuntimeError) as caught:
            package_spec_meshes(
                self._stl_spec(tmp_path), out, spec_dir=tmp_path,
                solver="orcawave", quality_gates=False,
            )

        assert caught.value is boom
        staging, = out.glob("_mesh_convert_tmp_*")
        assert (staging / "hull.gdf").read_text() == "partial"
        marker = json.loads((staging / mesh_packaging.FAILED_MARKER).read_text())
        assert marker["status"] == "failed"
        assert marker["exception_type"] == "RuntimeError"
        assert marker["message"] == "converter crashed mid-write"
        assert not (out / mesh_packaging.PROVENANCE_FILENAME).exists()

    def test_marker_write_error_does_not_mask_original(
        self, tmp_path: Path, monkeypatch
    ):
        from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline

        boom = ValueError("bad facet")

        def crash(self, source, solver, convert_dir):
            # Occupy the marker name with a directory so writing it fails.
            (Path(convert_dir) / mesh_packaging.FAILED_MARKER).mkdir()
            raise boom

        monkeypatch.setattr(MeshPipeline, "prepare_for_solver", crash)
        with pytest.raises(ValueError) as caught:
            package_spec_meshes(
                self._stl_spec(tmp_path), tmp_path / "out", spec_dir=tmp_path,
                solver="orcawave", quality_gates=False,
            )
        assert caught.value is boom

    def test_successful_conversion_still_removes_staging(
        self, tmp_path: Path, monkeypatch
    ):
        from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline

        def convert(self, source, solver, convert_dir):
            target = Path(convert_dir) / "hull.gdf"
            target.write_text("converted")
            return target

        monkeypatch.setattr(MeshPipeline, "prepare_for_solver", convert)
        out = tmp_path / "out"
        _, packaged, _ = package_spec_meshes(
            self._stl_spec(tmp_path), out, spec_dir=tmp_path,
            solver="orcawave", quality_gates=False,
        )
        assert [p.name for p in packaged] == ["hull.gdf"]
        assert (out / "hull.gdf").read_text() == "converted"
        assert not list(out.glob("_mesh_convert_tmp*"))


@pytest.mark.parametrize("first,second", [
    ("a/hull.gdf", "out/hull.gdf"),
    ("a/Hull.gdf", "b/hull.gdf"),
    ("out/_mesh_convert_tmp/source.gdf", "b/hull.gdf"),
])
def test_package_preserves_sources(tmp_path, first, second):
    sources = [tmp_path / first, tmp_path / second]
    for index, path in enumerate(sources, 1):
        path.parent.mkdir(parents=True)
        path.write_text(str(index))
    spec = DiffractionSpec.model_validate(_multibody_spec_data(first, second))
    _, paths, _ = package_spec_meshes(spec, tmp_path / "out", tmp_path, quality_gates=False)
    assert [p.read_text() for p in sources] == ["1", "2"]
    assert [p.read_text() for p in paths] == ["1", "2"]
    assert len({p.name.casefold() for p in paths}) == 2


def test_package_reserves_hardlinked_sources(tmp_path):
    out = tmp_path / "out"
    out.mkdir()
    a, b = tmp_path / "a.gdf", tmp_path / "b.gdf"
    a.write_text("1")
    b.write_text("2")
    (out / a.name).hardlink_to(b)
    spec = DiffractionSpec.model_validate(_multibody_spec_data(a.name, b.name))
    packaged, paths, _ = package_spec_meshes(spec, out, tmp_path, quality_gates=False)
    assert [p.read_text() for p in (a, b)] == ["1", "2"]
    assert [p.read_text() for p in paths] == ["1", "2"]
    assert [ref.mesh_file for ref in mesh_packaging.iter_mesh_references(packaged)] == ["a_2.gdf", "b.gdf"]


@pytest.mark.parametrize("quality_gates", [True, False])
def test_linked_destinations_keep_distinct_hulls(tmp_path, quality_gates):
    fixture = Path(__file__).resolve().parents[3] / "examples/hydrodynamics/diffraction/unit_box_rao/unit_box.gdf"
    shallow = fixture.read_bytes()
    deep = shallow.replace(b"-1.000000", b"-2.000000")
    assert shallow != deep
    a, b = tmp_path / "a.gdf", tmp_path / "b.gdf"
    a.write_bytes(shallow)
    b.write_bytes(deep)
    out = tmp_path / "out"
    out.mkdir()
    (out / a.name).hardlink_to(a)
    (out / "a_2.gdf").write_bytes(b"old mesh")
    (out / b.name).hardlink_to(out / "a_2.gdf")

    spec = DiffractionSpec.model_validate(_multibody_spec_data(a.name, b.name))
    packaged, paths, _ = package_spec_meshes(spec, out, tmp_path, quality_gates=quality_gates)

    assert [out / ref.mesh_file for ref in mesh_packaging.iter_mesh_references(packaged)] == paths
    assert [p.read_bytes() for p in paths] == [shallow, deep]
    assert not paths[0].samefile(paths[1])
    assert [a.read_bytes(), b.read_bytes()] == [shallow, deep]


def test_quality_report_cannot_truncate_mesh_input(tmp_path):
    source = tmp_path / "hull.gdf"
    original = (Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf").read_bytes()
    source.write_bytes(original)
    out = tmp_path / "out"
    out.mkdir()
    (out / "mesh_quality_report.json").hardlink_to(source)
    spec = DiffractionSpec.model_validate(_spec_data())
    with pytest.raises(ValueError, match="mesh input"):
        package_spec_meshes(spec, out, tmp_path)
    assert source.read_bytes() == original
    assert not (out / source.name).exists()
