"""Published input examples, serialization checks and deliberate deck drift."""

import json
import math
import shutil
import warnings
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh
from digitalmodel.hydrodynamics.hull_library import MoonpoolFootprint, cut_moonpool
from digitalmodel.hydrodynamics.hull_library.line_generator.exporter import export_gdf
from digitalmodel.hydrodynamics.diffraction.aqwa_deck_basis import read_aqwa_basis
from digitalmodel.hydrodynamics.diffraction.input_consistency import compare_models
from digitalmodel.hydrodynamics.diffraction.mesh_orientation import orientation_report
from digitalmodel.hydrodynamics.diffraction.paired_inputs import (
    DEFAULT_BUOYANCY_RELATIVE_TOLERANCE,
    BenchmarkInput,
    BuoyancyMismatchWarning,
    buoyancy_check,
    write_pair,
)


@pytest.fixture
def row(tmp_path):
    """Ansys Workbench Verification Manual 2024 R2, VM-AQWA-MECH-004.

    The 'Principal Dimensions of the Model' table gives displacement 73752 m³,
    KG 5 m, draft 7 m and the three radii. Assume seawater at 1025 kg/m³.
    The transfer tests use a small box. The worked example replaces it
    with a coarse model of the published hull before writing the pair.
    """
    mesh = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf"
    (tmp_path / "meshes").mkdir()
    shutil.copyfile(mesh, tmp_path / "meshes/hull.gdf")
    return {
        "name": "barge",
        "mesh_file": "meshes/hull.gdf",
        "mass_kg": 73752 * 1025,
        "centre_of_gravity_m": [0, 0, 5 - 7],
        "radii_of_gyration_m": [20.4, 48.6, 48.6],
        "water_depth_m": 120.5,
        "headings_deg": [0, 45, 90, 180, 270],
        "periods_s": [12, 2 * math.pi / 0.836, 5],
    }


def generate(tmp_path, row):
    path = tmp_path / "row.yml"
    path.write_text(yaml.safe_dump(row), encoding="utf-8")
    return write_pair(path, tmp_path / "out")


def test_published_barge_inputs(row, tmp_path):
    """VM-AQWA-MECH-004, principal dimensions and piston-frequency tables."""
    # The published 2 m grid on the flat bottom, with a single 7 m layer on the walls.
    bottom = np.array(
        [[x, y, -7.0] for y in range(-30, 31, 2) for x in range(-90, 91, 2)]
    )
    grid = np.arange(len(bottom)).reshape(31, 91)
    faces = [[i, i + 91, i + 92, i + 1] for i in grid[:-1, :-1].flat]
    perimeter = np.concatenate(
        [grid[0, :-1], grid[:-1, -1], grid[-1, :0:-1], grid[:0:-1, 0]]
    )
    for a, b in zip(perimeter, np.roll(perimeter, -1)):
        faces.append([a, b, b + len(bottom), a + len(bottom)])
    box = PanelMesh(
        vertices=np.vstack([bottom, bottom + [0, 0, 7]]),
        panels=np.array(faces),
        name="barge",
    )
    pool = MoonpoolFootprint.circle(center=(0, 0), radius=9.1667, segments=32)
    barge = cut_moonpool(box, pool, wall_layers=4).mesh
    # The reference displacement is tabulated to the nearest cubic metre.
    assert round(orientation_report(barge).volume) == 73752
    export_gdf(barge, tmp_path / row["mesh_file"])
    with warnings.catch_warnings():
        warnings.simplefilter("error", BuoyancyMismatchWarning)
        paths = generate(tmp_path, row)
    report = json.loads(paths["report"].read_text())
    assert report["consistent"], report
    assert not report["differences"]
    # Mass is 73752 m3 x 1025 kg/m3, so the barge floats at its published draft.
    buoyancy = report["buoyancy"]
    assert buoyancy["status"] == "PASS"
    assert round(buoyancy["volume_m3"]) == 73752
    assert abs(buoyancy["relative_residual"]) < 1e-4
    basis = read_aqwa_basis(paths["aqwa"])
    assert basis.displaced_volume_if_balanced == pytest.approx(73752)
    assert basis.frequencies_rad_s[1] == pytest.approx(0.836, rel=5e-6)
    assert basis.inertia == pytest.approx(
        [31459948128, 0, 0, 178554255768, 0, 178554255768],
        rel=5e-5,
    )
    native = yaml.safe_load(paths["orcawave"].read_text())
    assert native["Bodies"][0]["BodyMass"] == pytest.approx(75595.8)
    assert native["WaterDensity"] == pytest.approx(1.025)
    for solver in ("aqwa", "orcawave"):
        settings = report[solver]
        assert settings["inertia_origin"] == "Centre of mass"
        assert settings["centre_of_gravity_m"] == [0, 0, -2]
        assert settings["radii_of_gyration_m"] == pytest.approx(
            [20.4, 48.6, 48.6], rel=5e-5
        )
        assert settings["water_depth_m"] == 120.5
        assert settings["headings_deg"] == [0, 45, 90, 180, 270, 315]
        assert settings["periods_s"] == pytest.approx(
            sorted(row["periods_s"]), rel=5e-6
        )
        assert settings["hull"]["panels"] == barge.n_panels
        assert not settings["damping_lid"]


@pytest.fixture
def with_lid(row, tmp_path):
    """Aqwa Reference Manual 2025 R1 section 6.9, worked record on p. 79."""
    (tmp_path / "lid.gdf").write_text(
        "External lid\n1 9.81\n0 0\n1\n2 0 0\n12 0 0\n12 10 0\n2 10 0\n"
    )
    row["damping_lid"] = {
        "mesh_file": "lid.gdf",
        "damping_factor": 0.02,
        "aqwa_gap_m": 10,
    }
    return row


def test_vlid_worked_card_and_readback(with_lid, tmp_path):
    paths = generate(tmp_path, with_lid)
    deck = paths["aqwa"].read_text()
    assert "     1VLID       135(DAMP=0.02,GAP=10.0)" in deck
    assert "QPPL DIFF  135(1)(    9)(   10)(   11)(   12)" in deck
    assert (paths["orcawave"].parent / "lid.gdf").is_file()
    report = json.loads(paths["report"].read_text())
    assert report["consistent"], report
    assert report["aqwa_gap_m"] == 10
    assert report["aqwa"]["interior_panels"]
    assert report["orcawave"]["lid_mesh"]["panels"] == 1
    assert report["orcawave"]["damping_factor"] == 0.02
    paths["aqwa"].write_text(deck.replace("DAMP=0.02", "DAMP=0.03"))
    assert compare_models(paths["aqwa"], paths["orcawave"])["differences"] == [
        "damping_factor"
    ]


def test_report_reads_both_files_and_packaged_mesh(row, tmp_path):
    paths = generate(tmp_path, row)
    aq, ow = paths["aqwa"], paths["orcawave"]
    aq.write_text(aq.read_text().replace("120.5", "121.5"))
    model = yaml.safe_load(ow.read_text())
    model["WaveHeading"].pop()
    model["PeriodOrFrequency"][0] += 1
    model["Bodies"][0]["BodyAddInteriorSurfacePanels"] = False
    model["Bodies"][0]["BodyMass"] *= 2
    model["Bodies"][0]["BodyInertiaTensorOriginType"] = "Body origin"
    ow.write_text(yaml.safe_dump(model))
    mesh = ow.parent / "hull.gdf"
    mesh.write_text(mesh.read_text().replace("-1.000000", "-1.200000"))
    report = compare_models(aq, ow)
    assert not report["consistent"]
    assert set(report["differences"]) == {
        "mass_kg",
        "radii_of_gyration_m",
        "inertia_origin",
        "water_depth_m",
        "periods_s",
        "headings_deg",
        "hull",
        "interior_panels",
    }


@pytest.mark.parametrize(
    ("key", "bad"),
    [
        ("mass_kg", -1),
        ("mass_kg", True),
        ("radii_of_gyration_m", [1, 0, 1]),
        ("centre_of_gravity_m", [1, 2]),
        ("water_depth_m", float("inf")),
        ("periods_s", list(range(1, 102))),
        ("periods_s", [0]),
        ("periods_s", [1, 1]),
        ("headings_deg", []),
        ("headings_deg", list(range(25))),
        ("mesh_file", "boat.stl"),
        ("damping_lid", {"mesh_file": "lid.gdf", "damping_factor": 0.02}),
        ("buoyancy_relative_tolerance", -0.01),
        ("buoyancy_relative_tolerance", 1),
        ("buoyancy_relative_tolerance", float("nan")),
    ],
)
def test_invalid_inputs(row, key, bad):
    with pytest.raises(ValueError):
        BenchmarkInput.model_validate({**row, key: bad})


def test_lid_must_be_at_waterline(with_lid, tmp_path):
    with_lid["damping_lid"]["mesh_file"] = "meshes/hull.gdf"
    with pytest.raises(ValueError, match="upwards at z=0"):
        generate(tmp_path, with_lid)


def test_same_basename_and_close_periods(with_lid, tmp_path):
    """Mesh packaging and period formatting must preserve distinct inputs."""
    shutil.copyfile(tmp_path / "lid.gdf", tmp_path / "hull.gdf")
    with_lid["damping_lid"]["mesh_file"] = "hull.gdf"
    with_lid["periods_s"] = [5.00001, 5.00004]
    paths = generate(tmp_path, with_lid)
    report = json.loads(paths["report"].read_text())
    assert report["consistent"], report
    assert report["orcawave"]["periods_s"] == [5.00001, 5.00004]
    assert report["orcawave"]["lid_mesh"] != report["orcawave"]["hull"]


def test_lid_rejects_downward_normal(with_lid, tmp_path):
    lid = tmp_path / "lid.gdf"
    lines = lid.read_text().splitlines()
    lid.write_text("\n".join(lines[:4] + lines[4:][::-1]) + "\n")
    with pytest.raises(ValueError, match="upwards at z=0"):
        generate(tmp_path, with_lid)


def test_missing_lid_fails_before_writing_either_model(with_lid, tmp_path):
    with_lid["damping_lid"]["mesh_file"] = "absent.gdf"
    with pytest.raises(FileNotFoundError, match="absent.gdf"):
        generate(tmp_path, with_lid)
    assert not (tmp_path / "out").exists()


@pytest.fixture
def unit_box(row):
    """sample_box.gdf: 1 m x 1 m x 1 m, open at z=0, so V = 1 m3.

    In seawater at 1025 kg/m3 the displaced mass is 1 x 1025 = 1025 kg.
    """
    return {**row, "mass_kg": 1025.0, "centre_of_gravity_m": [0.5, 0.5, -0.5],
            "radii_of_gyration_m": [0.4, 0.4, 0.4]}


@pytest.mark.parametrize("include_45", [False, True])
def test_labelled_dirn_compares_every_heading(unit_box, tmp_path, include_45):
    unit_box.update(periods_s=[10], headings_deg=[0, 90, 180, 270])
    paths = generate(tmp_path, unit_box)
    aq, ow = paths["aqwa"], paths["orcawave"]
    before, grid = aq.read_text().split("          FDR1\n")
    _, after = grid.split(" END\n", 1)
    aq.write_text(before + "          FDR1\n"
                  "      HRTZ    1    1       0.1\n"
                  "    06DIRN    1    1      -180\n"
                  "    06DIRN    2    2       -90\n"
                  "    06DIRN    3    4         0        45\n"
                  "    06DIRN    5    5        90\n"
                  " END06DIRN    6    6       180\n" + after)
    if include_45:
        model = yaml.safe_load(ow.read_text())
        model["WaveHeading"] = [0, 45, 90, 180, 270]
        ow.write_text(yaml.safe_dump(model))

    report = compare_models(aq, ow)
    assert report["consistent"] is include_45
    assert report["differences"] == ([] if include_45 else ["headings_deg"])
    assert report["aqwa"]["headings_deg"] == [0, 45, 90, 180, 270]


def test_buoyancy_passes_when_mass_equals_displacement(unit_box, tmp_path):
    with warnings.catch_warnings():
        warnings.simplefilter("error", BuoyancyMismatchWarning)
        paths = generate(tmp_path, unit_box)
    buoyancy = json.loads(paths["report"].read_text())["buoyancy"]
    assert buoyancy["status"] == "PASS"
    assert buoyancy["volume_m3"] == pytest.approx(1.0, rel=1e-12)
    assert buoyancy["displaced_mass_kg"] == pytest.approx(1025.0, rel=1e-12)
    assert buoyancy["residual_kg"] == pytest.approx(0.0, abs=1e-9)
    assert buoyancy["relative_tolerance"] == DEFAULT_BUOYANCY_RELATIVE_TOLERANCE == 0.01


def test_buoyancy_warns_beyond_tolerance_and_still_writes(unit_box, tmp_path):
    """2 % heavy: 1045.5 kg against 1025 kg, residual 20.5 kg > 0.01 x 1025 = 10.25 kg."""
    unit_box["mass_kg"] = 1045.5
    with pytest.warns(BuoyancyMismatchWarning, match="1045.5 kg differs from displaced mass 1025 kg"):
        paths = generate(tmp_path, unit_box)
    assert paths["aqwa"].is_file() and paths["orcawave"].is_file()
    report = json.loads(paths["report"].read_text())
    assert report["consistent"], report
    buoyancy = report["buoyancy"]
    assert buoyancy["status"] == "WARN"
    assert buoyancy["residual_kg"] == pytest.approx(20.5, rel=1e-9)
    assert buoyancy["relative_residual"] == pytest.approx(0.02, rel=1e-9)


def test_buoyancy_tolerance_is_an_input(unit_box, tmp_path):
    """The same 2 % residual passes a 3 % tolerance: 20.5 kg <= 30.75 kg."""
    unit_box["mass_kg"] = 1045.5
    unit_box["buoyancy_relative_tolerance"] = 0.03
    with warnings.catch_warnings():
        warnings.simplefilter("error", BuoyancyMismatchWarning)
        paths = generate(tmp_path, unit_box)
    buoyancy = json.loads(paths["report"].read_text())["buoyancy"]
    assert buoyancy["status"] == "PASS"
    assert buoyancy["relative_tolerance"] == 0.03


def test_buoyancy_light_body_warns_too(unit_box, tmp_path):
    """The limit is relative to displaced mass, so 2 % light also fails 1 %."""
    unit_box["mass_kg"] = 1004.5
    with pytest.warns(BuoyancyMismatchWarning):
        paths = generate(tmp_path, unit_box)
    buoyancy = json.loads(paths["report"].read_text())["buoyancy"]
    assert buoyancy["status"] == "WARN"
    assert buoyancy["residual_kg"] == pytest.approx(-20.5, rel=1e-9)


def test_buoyancy_not_evaluated_for_an_open_hull(unit_box, tmp_path):
    """A missing side panel leaves a hole, so integral(z n_z dA) is not V."""
    mesh = tmp_path / unit_box["mesh_file"]
    lines = mesh.read_text().splitlines()
    mesh.write_text("\n".join(lines[:3] + ["4"] + lines[4:-4]) + "\n")
    with pytest.warns(BuoyancyMismatchWarning, match="NOT_EVALUATED"):
        paths = generate(tmp_path, unit_box)
    buoyancy = json.loads(paths["report"].read_text())["buoyancy"]
    assert buoyancy["status"] == "NOT_EVALUATED"
    assert "volume_m3" not in buoyancy


def test_principal_moments_must_form_triangle(row):
    # 1025 * 0.4² = 164 kg m² exceeds 2 * 1025 * 0.2² = 82 kg m².
    row.update(mass_kg=1025, radii_of_gyration_m=[0.2, 0.2, 0.4])
    with pytest.raises(ValueError, match="triangle"):
        BenchmarkInput.model_validate(row)


@pytest.fixture
def crossed_box(unit_box, tmp_path):
    """Cross the y=0 side, keeping the adjoining sides attached at the top."""
    mesh = tmp_path / unit_box["mesh_file"]
    lines = mesh.read_text().splitlines()
    for i in range(4, len(lines)):
        x, y, z = map(float, lines[i].split())
        if y == z == 0:
            lines[i] = f"{0.75 * (1 - x)} 0 0"
    mesh.write_text("\n".join(lines) + "\n")
    # The invalid triangle fan gives 7/12 m³, a false match at this mass.
    return dict(unit_box, mass_kg=round(1025 * 7 / 12, 6), water_density_kg_m3=1025,
                periods_s=[5], headings_deg=[0], water_depth_m=50)


def test_crossed_buoyancy_has_no_displacement(crossed_box, tmp_path):
    row = BenchmarkInput.model_validate(crossed_box)
    result = buoyancy_check(row, tmp_path / row.mesh_file)
    assert result["status"] == "NOT_EVALUATED"
    assert "crossed edges in wetted panel 1" in result["reason"]
    assert "volume_m3" not in result and "displaced_mass_kg" not in result


def test_crossed_pair_writes_only_the_report(crossed_box, tmp_path):
    with pytest.warns(BuoyancyMismatchWarning, match="NOT_EVALUATED.*crossed"):
        paths = generate(tmp_path, crossed_box)
    assert paths == {"report": tmp_path / "out/consistency.json"}
    assert list((tmp_path / "out").iterdir()) == [paths["report"]]
    report = json.loads(paths["report"].read_text())
    assert report["consistent"] is False
    assert report["buoyancy"]["status"] == "NOT_EVALUATED"
    assert "crossed edges" in report["buoyancy"]["reason"]


def test_benchmark_rejects_lossy_numeric_coercion(with_lid, tmp_path):
    with_lid.update(mass_kg=np.int32(1025), periods_s=np.array([5], dtype=np.int32))
    row = BenchmarkInput.model_validate(with_lid)
    assert buoyancy_check(row, tmp_path / row.mesh_file)["status"] == "PASS"
    for bad in (np.bool_(True), True, np.timedelta64(5, "ns"), np.datetime64("NaT"),
                np.ma.masked, np.nan, None, np.complex128(1 + 2j), "invalid"):
        for field in ("mass_kg", "water_density_kg_m3", "water_depth_m",
                      "buoyancy_relative_tolerance"):
            with pytest.raises(ValueError, match=field):
                BenchmarkInput.model_validate({**with_lid, field: bad})
        for field in ("periods_s", "headings_deg", "centre_of_gravity_m",
                      "radii_of_gyration_m"):
            values = [bad, *with_lid[field][1:]]
            with pytest.raises(ValueError, match=field):
                BenchmarkInput.model_validate({**with_lid, field: values})
        for field in ("damping_factor", "aqwa_gap_m"):
            lid = {**with_lid["damping_lid"], field: bad}
            with pytest.raises(ValueError, match=field):
                BenchmarkInput.model_validate({**with_lid, "damping_lid": lid})
    row.mass_kg = np.bool_(True)
    with pytest.raises(ValueError, match="mass_kg"):
        buoyancy_check(row, tmp_path / row.mesh_file)


@pytest.fixture
def grid_pair(unit_box, tmp_path):
    unit_box.update(periods_s=[10], headings_deg=[0, 90, 180, 270])
    paths = generate(tmp_path, unit_box)
    aq, ow = paths["aqwa"], paths["orcawave"]
    before, grid = aq.read_text().split("          FDR1\n")
    _, after = grid.split(" END\n", 1)
    return aq, ow, before + "          FDR1\n", "\n" + after


@pytest.mark.parametrize("invalid", [
    "      DIRN    0    3      -180         0\n END  DIRN    0    6         0       180",
    " END  DIRN    0    5       180      -180",
    " END  DIRN    1    6      -180       -90         0         0        90       180",
], ids=["repeated-boundary", "descending", "explicit-repeat"])
def test_comparison_requires_increasing_dirn(grid_pair, invalid):
    """AQWA 2025 R1 §10.4(c,e). All cases have the same circular heading set."""
    aq, ow, before, after = grid_pair
    prefix = before + "      HRTZ    1    1       0.1\n"
    aq.write_text(prefix + " END  DIRN    0    5      -180       180" + after)
    assert compare_models(aq, ow)["consistent"]
    aq.write_text(prefix + invalid + after)
    with pytest.raises(ValueError, match="DIRN.*strictly increasing"):
        compare_models(aq, ow)


@pytest.mark.parametrize("count", [42, 73])
def test_comparison_counts_dirn_before_circular_wrap(grid_pair, count):
    """AQWA 2025 R1 §10.4(f). Both signed ends count towards the 41 slots."""
    aq, ow, before, after = grid_pair
    model = yaml.safe_load(ow.read_text())
    for n in (41, count):
        aq.write_text(before + "      PERD    1    1        10\n"
                      f" END  DIRN    0{n:5}      -180       180" + after)
        model["WaveHeading"] = [(-180 + 360 * i / (n - 1)) % 360 for i in range(n - 1)]
        ow.write_text(yaml.safe_dump(model))
        if n == 41:
            assert compare_models(aq, ow)["consistent"]
        else:
            with pytest.raises(ValueError, match="DIRN.*41"):
                compare_models(aq, ow)


@pytest.mark.parametrize("card,start,end", [
    ("FREQ", 0.3, 1.3), ("HRTZ", 0.3, 1.3), ("PERD", 20, 10),
])
def test_comparison_counts_all_frequencies(grid_pair, card, start, end):
    """AQWA 2025 R1 §10.3(d) applies across all three frequency units."""
    aq, ow, before, after = grid_pair
    model = yaml.safe_load(ow.read_text())
    for n in (100, 101):
        values = [start + (end - start) * i / (n - 1) for i in range(n)]
        if card == "PERD":
            periods = values
        else:
            periods = [(math.tau if card == "FREQ" else 1) / x for x in values]
        model["PeriodOrFrequency"] = periods
        ow.write_text(yaml.safe_dump(model))
        aq.write_text(before + f"      {card}    0{n:5}{start:10}{end:10}\n"
                      " END  DIRN    0    5      -180       180" + after)
        if n == 100:
            assert compare_models(aq, ow)["consistent"]
        else:
            with pytest.raises(ValueError, match=f"{card}.*100"):
                compare_models(aq, ow)
