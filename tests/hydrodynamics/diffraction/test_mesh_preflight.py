"""Offline GDF controls; expected values are independent box arithmetic.

WAMIT User Manual v7.4, section 6.1: ISX/ISY are binary x/y-cut flags.
The synthetic box has length 4, beam 2, draft 1 in metres, hence V=8 m3.
Its positive-y half has V=4 m3, and positive-x/y quarter V=2 m3.
At the chosen test density 1000 kg/m3, floating mass is 8000 kg.
These are manufactured inputs, not physical acceptance recommendations.
"""

from pathlib import Path

import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.aqwa_backend import AQWABackend
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend


def box_spec(tmp_path, symmetry="none", flags="0 0", partial=False):
    from tests.hydrodynamics.diffraction.test_aqwa_half_deck import _box_panels

    panels = _box_panels()
    if partial:
        if flags.split()[0] == "1":
            panels = panels[(panels[:, :, 0] >= 0).all(axis=1)]
        if flags.split()[1] == "1":
            panels = panels[(panels[:, :, 1] >= 0).all(axis=1)]
    mesh = tmp_path / "box.gdf"
    mesh.write_text(
        "\n".join(
            ["Synthetic box", "1 1", flags, str(len(panels))]
            + [" ".join(map(str, point)) for panel in panels for point in panel]
        )
        + "\n",
        encoding="utf-8",
        newline="\n",
    )
    return DiffractionSpec.model_validate(
        {
            "vessel": {
                "name": "synthetic",
                "type": "barge",
                "geometry": {"mesh_file": mesh.name, "symmetry": symmetry},
                "inertia": {
                    "mass": 8000,
                    "centre_of_gravity": [0, 0, -0.5],
                    "radii_of_gyration": [1, 1, 1],
                },
            },
            "environment": {"water_depth": 50, "water_density": 1000},
            "frequencies": {"values": [1]},
            "wave_headings": {"values": [0]},
        }
    )


def generate(backend, spec, tmp_path, mode="single"):
    spec._source_dir = tmp_path
    kwargs = {"spec_dir": tmp_path} if isinstance(backend, AQWABackend) else {}
    return getattr(backend, f"generate_{mode}")(spec, tmp_path / "output", **kwargs)


@pytest.mark.parametrize("top_x", [1.0, 0.75])
def test_crossed_side_blocks_deck(tmp_path, top_x):
    """WAMIT v7.4 §6.1. Cross the unit box side at y=0, keeping shared nodes."""
    spec = box_spec(tmp_path)
    fixture = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf"
    lines = fixture.read_text().splitlines()
    for i in range(4, len(lines)):
        x, y, z = map(float, lines[i].split())
        if y == z == 0:
            lines[i] = f"{top_x * (1 - x)} 0 0"
    (tmp_path / "box.gdf").write_text("\n".join(lines) + "\n")
    spec.vessel.geometry.buoyancy_relative_tolerance = 0.01
    spec.environment.water_density = 1025
    # Match the spurious fan integral (0.5 or 7/12 m³) so mass alone cannot reject it.
    spec.vessel.inertia.mass = 1025 * (0.5 if top_x == 1 else 7 / 12)
    with pytest.raises(ValueError, match="crossed"):
        generate(OrcaWaveBackend(), spec, tmp_path)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize(
    "symmetry,flags", [("none", "0 1"), ("xz", "0 0"), ("xz", "1 0"), ("yz", "1 1")]
)
def test_mismatch_refuses_before_any_deck(
    tmp_path, backend_type, mode, symmetry, flags
):
    spec = box_spec(tmp_path, symmetry, flags, partial=True)
    with pytest.raises(ValueError, match=rf"ISX=.*ISY=.*spec symmetry.*{symmetry}"):
        generate(backend_type(), spec, tmp_path, mode)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize(
    "symmetry,flags", [("none", "0 0"), ("xz", "0 1"), ("yz", "1 0"), ("xz+yz", "1 1")]
)
def test_matching_pairs_pass(tmp_path, backend_type, symmetry, flags):
    spec = box_spec(tmp_path, symmetry, flags, partial=True)
    backend = backend_type()
    result = generate(backend, spec, tmp_path)
    assert result.exists()
    if backend_type is OrcaWaveBackend:
        expected = {
            "none": "None",
            "xz": "xz plane",
            "yz": "yz plane",
            "xz+yz": "xz and yz planes",
        }[symmetry]
        assert (
            yaml.safe_load(result.read_text(encoding="utf-8"))["Bodies"][0]["BodyMeshSymmetry"]
            == expected
        )


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("symmetry", ["none", "xz", "yz", "xz+yz"])
@pytest.mark.parametrize("filename,mesh_format", [
    ("absent.gdf", "gdf"), ("absent.mesh", "gdf"),
    ("absent", "gdf"), ("absent.gdf", "auto"),
])
def test_missing_gdf_refuses_before_any_deck(
    tmp_path, backend_type, mode, symmetry, filename, mesh_format
):
    spec = box_spec(tmp_path, symmetry=symmetry)
    spec.vessel.geometry.mesh_file = filename
    spec.vessel.geometry.mesh_format = type(spec.vessel.geometry.mesh_format)(mesh_format)
    with pytest.raises(ValueError, match="symmetry.*GDF|GDF symmetry"):
        generate(backend_type(), spec, tmp_path, mode)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("flags", ["2 0", "0 -1", "0.5 0", "0", "x y"])
def test_invalid_flags_fail_closed(tmp_path, backend_type, flags):
    spec = box_spec(tmp_path, flags=flags)
    with pytest.raises(ValueError, match="GDF symmetry"):
        generate(backend_type(), spec, tmp_path)


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
def test_full_coordinates_with_partial_header_refuse(tmp_path, backend_type):
    spec = box_spec(tmp_path, "xz", "0 1", partial=False)
    with pytest.raises(ValueError, match="both sides"):
        generate(backend_type(), spec, tmp_path)


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize(
    "symmetry,flags", [("none", "0 0"), ("xz", "0 1"), ("xz+yz", "1 1")]
)
def test_buoyancy_from_whole_body_volume(tmp_path, backend_type, symmetry, flags):
    """4*2*1=8 m3, rho*V=1000*8=8000 kg; residual is exactly zero."""
    spec = box_spec(tmp_path, symmetry, flags, partial=True)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0
    backend = backend_type()
    generate(backend, spec, tmp_path)
    report = backend.preflight_reports[0]
    assert report["status"] == "PASS"
    assert report["volume_m3"] == pytest.approx(8)


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize(
    "symmetry,flags", [("none", "0 0"), ("xz", "0 1"), ("xz+yz", "1 1")]
)
@pytest.mark.parametrize(
    "width,annotated", [(12, False), (24, False), (5, False), (1, False), (12, True)]
)
def test_packed_and_unpacked_df2_are_equivalent(
    tmp_path, backend_type, mode, symmetry, flags, width, annotated
):
    """4*2*1=8 m3 and 1000*8=8000 kg, independent of coordinate wrapping."""
    spec = box_spec(tmp_path, symmetry, flags, partial=True)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0
    backend = backend_type()
    generate(backend, spec, tmp_path, mode)
    unpacked_report = backend.preflight_reports[0].copy()
    mesh = tmp_path / "box.gdf"
    unpacked_mesh = AQWABackend()._parse_gdf(mesh)
    lines = mesh.read_text(encoding="utf-8").splitlines()
    tokens = " ".join(lines[4:]).split()
    records = [" ".join(tokens[i:i + width]) for i in range(0, len(tokens), width)]
    if annotated:
        records = [f"{record} end of panel {i}" for i, record in enumerate(records, 1)]
    mesh.write_text("\n".join(lines[:4] + records) + "\n", encoding="utf-8", newline="\n")

    generate(backend, spec, tmp_path, mode)
    packed_mesh = AQWABackend()._parse_gdf(mesh)
    assert packed_mesh.vertices == pytest.approx(unpacked_mesh.vertices)
    assert packed_mesh.panels.tolist() == unpacked_mesh.panels.tolist()
    report = backend.preflight_reports[0]
    assert report["status"] == unpacked_report["status"] == "PASS"
    assert report["volume_m3"] == pytest.approx(8)
    assert report["volume_m3"] == pytest.approx(unpacked_report["volume_m3"])
    assert report["relative_tolerance"] == unpacked_report["relative_tolerance"] == 0


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("title", ["123", "123 synthetic", "123 456"])
def test_numeric_gdf_title_does_not_shift_coordinates(tmp_path, backend_type, mode, title):
    spec = box_spec(tmp_path, "xz", "0 1", partial=True)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0
    mesh = tmp_path / "box.gdf"
    lines = mesh.read_text(encoding="utf-8").splitlines()
    lines[0] = title
    mesh.write_text("\n".join(lines) + "\n", encoding="utf-8", newline="\n")
    backend = backend_type()
    generate(backend, spec, tmp_path, mode)
    assert backend.preflight_reports[0]["status"] == "PASS"
    # The numeric title does not change 4*2*1=8 m3 of displaced volume.
    assert backend.preflight_reports[0]["volume_m3"] == pytest.approx(8)


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
def test_buoyancy_failure_writes_no_deck(tmp_path, backend_type, mode):
    """4000 kg versus 8000 kg displaced mass gives residual 0.5 > 0."""
    spec = box_spec(tmp_path, "xz", "0 1", partial=True)
    spec.vessel.inertia.mass = 4000
    spec.vessel.geometry.buoyancy_relative_tolerance = 0
    with pytest.raises(ValueError, match="DF2.*Mass"):
        generate(backend_type(), spec, tmp_path, mode)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
def test_missing_tolerance_is_not_evaluated(tmp_path, backend_type):
    backend = backend_type()
    generate(backend, box_spec(tmp_path), tmp_path)
    assert backend.preflight_reports[0]["status"] == "NOT_EVALUATED"
    assert "tolerance" in backend.preflight_reports[0]["reason"]


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mass,accepted", [(8080, True), (8081, False)])
def test_caller_supplied_buoyancy_boundary(tmp_path, backend_type, mass, accepted):
    """At supplied 0.01, 8000*0.01=80 kg: 8080 passes, 8081 refuses.

    The inclusive displaced-mass denominator is defined by the repository's
    equilibrium_checks.check_mass_displacement, not an inferred criterion.
    """
    spec = box_spec(tmp_path)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0.01
    spec.vessel.inertia.mass = mass
    if accepted:
        generate(backend_type(), spec, tmp_path)
    else:
        with pytest.raises(ValueError, match="DF2"):
            generate(backend_type(), spec, tmp_path)


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
def test_unreliable_geometry_cannot_pass_df2(tmp_path, backend_type):
    spec = box_spec(tmp_path)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0
    mesh = tmp_path / "box.gdf"
    # Delete one wetted quad and adjust the count: an open box has no valid V.
    lines = mesh.read_text(encoding="utf-8").splitlines()
    lines[3] = str(int(lines[3]) - 1)
    mesh.write_text("\n".join(lines[:-4]) + "\n", encoding="utf-8", newline="\n")
    with pytest.raises(ValueError, match="DF2 requires a closed"):
        generate(backend_type(), spec, tmp_path)


def test_worked_example(tmp_path):
    """4*2*1=8 m3 for both native inputs; no solver execution is needed."""
    import runpy

    path = (
        Path(__file__).resolve().parents[3]
        / "examples/hydrodynamics/diffraction_symmetry.py"
    )
    example = runpy.run_path(str(path))
    reports = example["build_example"](tmp_path)
    assert set(reports) == {"aqwa", "orcawave"}
    assert (tmp_path / "orcawave/box.gdf").read_bytes() == (tmp_path / "box.gdf").read_bytes()
    assert all(value[0]["status"] == "PASS" for value in reports.values())
    assert all(value[0]["volume_m3"] == pytest.approx(8) for value in reports.values())


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
def test_solver_derived_mass_is_not_independent_buoyancy_evidence(
    tmp_path, backend_type
):
    spec = box_spec(tmp_path)
    spec.vessel.inertia.mode = "free_floating"
    spec.vessel.geometry.buoyancy_relative_tolerance = 0
    with pytest.raises(ValueError, match="DF2 requires an explicit mass"):
        generate(backend_type(), spec, tmp_path)


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
def test_later_body_mismatch_writes_no_deck(tmp_path, backend_type):
    spec = box_spec(tmp_path)
    data = spec.model_dump(mode="json", exclude_none=True)
    vessel = data.pop("vessel")
    data["bodies"] = [{"vessel": vessel}, {"vessel": vessel}]
    multi = DiffractionSpec.model_validate(data)
    multi.bodies[1].vessel.geometry.symmetry = "xz"
    if backend_type is AQWABackend:
        # Card-level checks still inspect later meshes. Full decks need one body.
        with pytest.raises(ValueError, match="GDF symmetry.*spec symmetry"):
            backend = AQWABackend()
            backend._spec_dir = tmp_path
            backend.build_deck1(multi)
        with pytest.raises(ValueError, match="single body"):
            generate(backend_type(), multi, tmp_path, "modular")
    else:
        with pytest.raises(ValueError, match="GDF symmetry.*spec symmetry"):
            generate(backend_type(), multi, tmp_path, "modular")
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("tolerance", [-1, float("inf"), float("nan")])
def test_buoyancy_criterion_must_be_finite_and_nonnegative(tmp_path, tolerance):
    """A tolerance is a nonnegative finite fraction, not an engineering default."""
    spec = box_spec(tmp_path)
    data = spec.model_dump(mode="json", exclude_none=True)
    data["vessel"]["geometry"]["buoyancy_relative_tolerance"] = tolerance
    with pytest.raises(ValueError, match="buoyancy_relative_tolerance"):
        DiffractionSpec.model_validate(data)


def packed_diamond_spec(tmp_path, partial=False, width=12):
    """Every panel starts on y=0; later vertices reveal the stored sector."""
    spec = box_spec(tmp_path, "xz", "0 1")
    corners = [(2, 0), (0, 1), (-2, 0), (0, -1)]
    panels = []
    for first, second in zip(corners, corners[1:] + corners[:1]):
        if partial and (first[1] < 0 or second[1] < 0):
            continue
        if first[1] != 0:
            first, second = second, first
        panels.append([
            (*first, -1), (*second, -1), (*second, 0), (*first, 0)
        ])
    coordinates = [str(value) for panel in panels for point in panel for value in point]
    mesh = tmp_path / "box.gdf"
    mesh.write_text("\n".join(
        ["Synthetic diamond", "1 1", "0 1", str(len(panels))]
        + [" ".join(coordinates[i:i + width]) for i in range(0, len(coordinates), width)]
    ) + "\n", encoding="utf-8", newline="\n")
    return spec


@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("width", [12, 24, 5, 1])
def test_packed_full_body_refuses_reflection(tmp_path, mode, backend_type, width):
    spec = packed_diamond_spec(tmp_path, width=width)
    assert spec.vessel.geometry.buoyancy_relative_tolerance is None
    with pytest.raises(ValueError, match="both sides"):
        generate(backend_type(), spec, tmp_path, mode)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("width", [12, 24, 5, 1])
def test_packed_matching_sector_passes(tmp_path, mode, backend_type, width):
    spec = packed_diamond_spec(tmp_path, partial=True, width=width)
    result = generate(backend_type(), spec, tmp_path, mode)
    assert result.exists()
    if backend_type is OrcaWaveBackend:
        assert yaml.safe_load(result.read_text(encoding="utf-8"))["Bodies"][0]["BodyMeshSymmetry"] == "xz plane"


@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("symmetry,flags", [("none", "0 0"), ("xz", "0 1")])
@pytest.mark.parametrize("defect", [
    "zero_count", "negative_count", "fractional_count", "invalid_count",
    "missing_count", "too_few", "too_many", "nan", "inf", "invalid_coordinate",
])
def test_gdf_coordinate_stream_must_be_complete_and_finite(
    tmp_path, mode, backend_type, symmetry, flags, defect
):
    spec = box_spec(tmp_path, symmetry, flags, partial=True)
    mesh = tmp_path / "box.gdf"
    header = mesh.read_text(encoding="utf-8").splitlines()[:4]
    coordinates = mesh.read_text(encoding="utf-8").splitlines()[4:]
    tokens = " ".join(coordinates).split()
    counts = {"zero_count": "0", "negative_count": "-1", "fractional_count": "1.5",
              "invalid_count": "bad", "missing_count": ""}
    if defect in counts:
        header[3] = counts[defect]
    elif defect == "too_few":
        tokens.pop()
    elif defect == "too_many":
        tokens.append("0")
    else:
        # A later coordinate in a packed panel must not be discarded.
        tokens[5] = {"nan": "nan", "inf": "inf", "invalid_coordinate": "bad"}[defect]
    mesh.write_text("\n".join(header + [" ".join(tokens)]) + "\n", encoding="utf-8", newline="\n")
    with pytest.raises(ValueError, match="GDF.*(panel count|coordinates)"):
        generate(backend_type(), spec, tmp_path, mode)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("annotation", ["end of panel 1", "end of panel 9"])
def test_panel_annotation_cannot_hide_missing_coordinates(tmp_path, mode, backend_type, annotation):
    spec = packed_diamond_spec(tmp_path, partial=True)
    mesh = tmp_path / "box.gdf"
    lines = mesh.read_text(encoding="utf-8").splitlines()
    lines[4] = "0 0 -1 " + annotation
    mesh.write_text("\n".join(lines) + "\n", encoding="utf-8", newline="\n")
    with pytest.raises(ValueError, match="Invalid GDF coordinates"):
        generate(backend_type(), spec, tmp_path, mode)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("readable", [False, True])
@pytest.mark.parametrize("extension", ["obj", "msh", "dat"])
@pytest.mark.parametrize("symmetry", ["xz", "yz", "xz+yz"])
def test_non_gdf_symmetry_refuses(
    tmp_path, backend_type, mode, readable, extension, symmetry
):
    spec = box_spec(tmp_path)
    spec.vessel.geometry.mesh_file = f"box.{extension}"
    if readable:
        (tmp_path / spec.vessel.geometry.mesh_file).write_text(
            "Synthetic non-GDF control\n", encoding="utf-8", newline="\n"
        )
    spec.vessel.geometry.mesh_format = type(spec.vessel.geometry.mesh_format)(
        "aqwa_dat" if extension == "dat" else extension
    )
    spec.vessel.geometry.symmetry = symmetry
    with pytest.raises(ValueError, match="symmetry.*GDF") as error:
        generate(backend_type(), spec, tmp_path, mode)
    assert ".gdf" not in str(error.value)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("filename", ["box.gdf", "box.mesh", "box"])
@pytest.mark.parametrize(
    "symmetry,flags", [("none", "0 0"), ("xz", "0 1"), ("yz", "1 0"), ("xz+yz", "1 1")]
)
def test_readable_gdf_suffix_contract(
    tmp_path, backend_type, mode, filename, symmetry, flags
):
    spec = box_spec(tmp_path, symmetry, flags, partial=True)
    mesh = tmp_path / filename
    mesh.write_bytes((tmp_path / "box.gdf").read_bytes())
    spec.vessel.geometry.mesh_file = filename
    spec.vessel.geometry.mesh_format = type(spec.vessel.geometry.mesh_format)("gdf")
    backend = backend_type()
    if backend_type is AQWABackend and mesh.suffix != ".gdf":
        with pytest.raises(ValueError, match=r"requires.*[.]gdf.*suffix") as error:
            generate(backend, spec, tmp_path, mode)
        assert repr(filename) in str(error.value)
        assert "GDF symmetry" not in str(error.value)
        expected_suffix = "found '.mesh'" if mesh.suffix else "found no suffix"
        assert expected_suffix in str(error.value)
        assert not list((tmp_path / "output").glob("*"))
        return

    result = generate(backend, spec, tmp_path, mode)
    assert result.exists()
    if backend_type is OrcaWaveBackend:
        body = yaml.safe_load(result.read_text(encoding="utf-8"))["Bodies"][0]
        assert body["BodyMeshFormat"] == "Wamit gdf"
        assert body["BodyMeshSymmetry"] == {
            "none": "None", "xz": "xz plane", "yz": "yz plane", "xz+yz": "xz and yz planes"
        }[symmetry]
    else:
        from tests.hydrodynamics.diffraction.test_aqwa_half_deck import _elements, _nodes

        # Twelve box panels become six for the emitted xz half.
        assert _nodes(backend.build_deck1(spec))
        cards = backend.build_deck2(spec)
        assert len(_elements(cards)) == (6 if symmetry == "xz" else 12)
        assert any("SYMX" in line for line in cards) == (symmetry == "xz")


@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("filename", ["box.mesh", "box"])
def test_non_gdf_suffix_directory_keeps_missing_mesh_diagnostic(tmp_path, mode, filename):
    spec = box_spec(tmp_path)
    (tmp_path / filename).mkdir()
    spec.vessel.geometry.mesh_file = filename
    spec.vessel.geometry.mesh_format = type(spec.vessel.geometry.mesh_format)("gdf")
    with pytest.raises(ValueError, match="requires a loaded and verified GDF mesh") as error:
        generate(AQWABackend(), spec, tmp_path, mode)
    assert "suffix" not in str(error.value)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("symmetry,flags,axis", [("xz", "0 1", 1), ("yz", "1 0", 0), ("xz+yz", "1 1", 0), ("xz+yz", "1 1", 1)])
def test_cut_plane_panels_refuse(tmp_path, backend_type, mode, symmetry, flags, axis):
    spec = box_spec(tmp_path, symmetry, flags, partial=True)
    mesh = tmp_path / "box.gdf"
    lines = mesh.read_text(encoding="utf-8").splitlines()
    points = [[0, 0, -1], [1, 1, -1], [1, 1, 0], [0, 0, 0]]
    for point in points:
        point[axis] = 0
    lines[3] = str(int(lines[3]) + 1)
    lines += [" ".join(map(str, point)) for point in points]
    mesh.write_text("\n".join(lines) + "\n", encoding="utf-8", newline="\n")
    with pytest.raises(ValueError, match="cut plane"):
        generate(backend_type(), spec, tmp_path, mode)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("symmetry,flags", [("xz", "0 1"), ("yz", "1 0"), ("xz+yz", "1 1")])
@pytest.mark.parametrize("offset", [-1e-12, 5e-9, -5e-9])
def test_cut_rounding_snaps_before_df2(tmp_path, backend_type, symmetry, flags, offset):
    spec = box_spec(tmp_path, symmetry, flags, partial=True)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0
    mesh = tmp_path / "box.gdf"
    lines = mesh.read_text(encoding="utf-8").splitlines()
    for i in range(4, len(lines)):
        point = list(map(float, lines[i].split()))
        for axis, flag in enumerate(map(int, flags.split())):
            if flag and point[axis] == 0:
                point[axis] = offset
        lines[i] = " ".join(map(str, point))
    mesh.write_text("\n".join(lines) + "\n", encoding="utf-8", newline="\n")
    backend = backend_type()
    generate(backend, spec, tmp_path)
    report = backend.preflight_reports[0]
    assert report["volume_m3"] == pytest.approx(8)
    assert report["mass_kg"] == report["displaced_mass_kg"] == 8000
    assert report["residual_kg"] == 0


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
def test_preflight_reports_initialised(backend_type):
    assert backend_type().preflight_reports == []


@pytest.mark.parametrize("header,value", [(2, "2 0"), (3, "bad"), (3, "0")])
def test_bad_gdf_header_names_mesh(tmp_path, header, value):
    spec = box_spec(tmp_path)
    mesh = tmp_path / "box.gdf"
    lines = mesh.read_text(encoding="utf-8").splitlines()
    lines[header] = value
    mesh.write_text("\n".join(lines) + "\n", encoding="utf-8", newline="\n")
    with pytest.raises(ValueError, match="box[.]gdf"):
        generate(OrcaWaveBackend(), spec, tmp_path)


@pytest.mark.parametrize("solver", ["aqwa", "orcawave"])
@pytest.mark.parametrize("evaluated", [False, True])
def test_preflight_visible_in_converter_and_runner(tmp_path, solver, evaluated):
    import json
    from digitalmodel.hydrodynamics.diffraction.spec_converter import SpecConverter
    from digitalmodel.hydrodynamics.diffraction.aqwa_runner import AQWARunner, AQWARunConfig
    from digitalmodel.hydrodynamics.diffraction.orcawave_runner import OrcaWaveRunner, RunConfig

    spec = box_spec(tmp_path)
    if evaluated:
        spec.vessel.geometry.buoyancy_relative_tolerance = 0
    spec_path = tmp_path / "spec.yml"
    spec.to_yaml(spec_path)
    converter = SpecConverter(spec_path)
    converter.convert(solver, output_dir=tmp_path / "converted")
    status = "PASS" if evaluated else "NOT_EVALUATED"
    assert converter.preflight_reports[solver][0]["status"] == status
    saved = json.loads((tmp_path / "converted" / "preflight_reports.json").read_text(encoding="utf-8"))
    assert saved == converter.preflight_reports[solver]
    config_type, runner_type = (AQWARunConfig, AQWARunner) if solver == "aqwa" else (RunConfig, OrcaWaveRunner)
    runner = runner_type(config_type(output_dir=tmp_path / "run", dry_run=True))
    result = runner.prepare(spec, spec_path=spec_path)
    assert result.preflight_reports[0]["status"] == status
    saved = json.loads((tmp_path / "run" / "preflight_reports.json").read_text(encoding="utf-8"))
    assert saved == result.preflight_reports


def test_aqwa_modular_uses_native_crlf(tmp_path):
    spec = box_spec(tmp_path)
    result = generate(AQWABackend(), spec, tmp_path, "modular")
    for deck in result.glob("*.dat"):
        content = deck.read_bytes()
        assert b"\r\n" in content
        assert b"\n" not in content.replace(b"\r\n", b"")


def test_reflection_preserves_fan_volume():
    from types import SimpleNamespace
    import numpy as np
    from digitalmodel.hydrodynamics.diffraction.mesh_preflight import expand_sector
    from digitalmodel.hydrodynamics.diffraction.mesh_orientation import _triangle_terms

    mesh = expand_sector(SimpleNamespace(
        vertices=np.array([[0, 0, -1], [0, 1, -1], [1, 1, -1.6], [1, 0, -1]]),
        panels=np.array([[0, 1, 2, 3]]), symmetry_flags=(1, 0),
    ))
    areas, centres, _ = _triangle_terms(mesh.vertices, mesh.panels)
    # Two square metres at mean fan depth (1 + 1 + 1.6)/3.
    assert areas[:, 2] @ centres[:, 2] == pytest.approx(2.4)


@pytest.mark.parametrize("symmetry,flags", [("yz", "1 0"), ("xz", "0 1"), ("xz+yz", "1 1")])
def test_dat_preserves_symmetry_volume(tmp_path, symmetry, flags):
    from digitalmodel.hydrodynamics.diffraction.mesh_orientation import orientation_report
    from digitalmodel.hydrodynamics.diffraction.mesh_pipeline import MeshPipeline
    box_spec(tmp_path, symmetry, flags, partial=True)
    pipeline = MeshPipeline()
    path = pipeline.prepare_for_solver(tmp_path / "box.gdf", "aqwa", tmp_path)
    full = pipeline.load(path)
    report = orientation_report(full)
    assert full.symmetry_plane is None and report.ok
    assert report.volume == pytest.approx(8)  # 4 x 2 x 1 m


def test_negative_sector_refused():
    import numpy as np
    from digitalmodel.hydrodynamics.diffraction.mesh_preflight import validate_symmetry
    with pytest.raises(ValueError, match="positive"):
        validate_symmetry((1, 0), "yz", np.array([[-1., 0., -1.], [0., 0., 0.]]))


def test_no_copy_df2_checks_deck_basename(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.orcawave_runner import OrcaWaveRunner, RunConfig

    spec = box_spec(tmp_path, "xz", "0 1", partial=True)
    source = tmp_path / "box.gdf"
    spec.vessel.geometry.mesh_file = str(source)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0.01
    out = tmp_path / "run"
    out.mkdir()
    staged = out / source.name
    lines = source.read_text().splitlines()
    for index in range(4, len(lines)):
        x, y, z = lines[index].split()
        lines[index] = f"{x} {float(y) / 2} {z}"
    staged.write_text("\n".join(lines) + "\n")
    runner = OrcaWaveRunner(RunConfig(output_dir=out, dry_run=True, copy_mesh_files=False))
    with pytest.raises(ValueError, match="4000 kg"):
        runner.prepare(spec)
    assert not list(out.glob("*.yml"))
    assert not (out / "preflight_reports.json").exists()
    staged.unlink()
    with pytest.raises(FileNotFoundError, match="box.gdf"):
        runner.prepare(spec)
    staged.write_bytes(source.read_bytes())
    assert runner.prepare(spec).preflight_reports[0]["volume_m3"] == 8
    assert spec.vessel.geometry.mesh_file == str(source)


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("mode", ["single", "modular"])
@pytest.mark.parametrize("field", ["position", "attitude"])
@pytest.mark.parametrize("vector", [[], [0, 0], [0] * 4, [float("nan"), 0, 0], [0, float("inf"), 0]])
def test_df2_requires_finite_triples(tmp_path, backend_type, mode, field, vector):
    spec = box_spec(tmp_path)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0.01
    data = spec.model_dump()
    data["bodies"] = [{"vessel": data.pop("vessel"), field: vector}]
    with pytest.raises(ValueError, match=field):
        generate(backend_type(), DiffractionSpec.model_validate(data), tmp_path, mode)
    assert not list((tmp_path / "output").glob("*"))


@pytest.mark.parametrize("backend_type", [AQWABackend, OrcaWaveBackend])
@pytest.mark.parametrize("record", ["0 9.81", "1e-5 9.81", "nan 9.81", "xyz", "1 inf"])
def test_df2_rejects_bad_gdf_scale(tmp_path, backend_type, record):
    spec = box_spec(tmp_path)
    spec.vessel.geometry.buoyancy_relative_tolerance = 0.01
    mesh = tmp_path / "box.gdf"
    lines = mesh.read_text().splitlines()
    lines[1] = record
    mesh.write_text("\n".join(lines) + "\n")
    with pytest.raises(ValueError, match="ULEN"):
        generate(backend_type(), spec, tmp_path)


def test_orcawave_collapsed_panel_without_df2(tmp_path):
    spec = box_spec(tmp_path)
    mesh = tmp_path / "box.gdf"
    lines = mesh.read_text().splitlines()
    lines[4:8] = [lines[4]] * 4
    mesh.write_text("\n".join(lines) + "\n")
    with pytest.raises(ValueError, match="panel 1"):
        generate(OrcaWaveBackend(), spec, tmp_path)
