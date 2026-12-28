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


def test_exponent_card(tmp_path, unit_box):
    unit_box.update(mass_kg=1000, water_density_kg_m3=1000, radii_of_gyration_m=[1]*3)
    paths = generate(tmp_path, unit_box)
    aq = paths["aqwa"]
    aq.write_text(aq.read_text().replace("1000", "1.e3"))
    report = compare_models(aq, paths["orcawave"])
    assert report["aqwa"]["radii_of_gyration_m"] == pytest.approx([1]*3)
    assert report["consistent"], report["differences"]


@pytest.mark.parametrize("card, key", [
    ("QPPL", "hull"), ("ILID", "interior_panels"), ("ACCG", "gravity_m_s2"),
])
def test_native_cards(tmp_path, unit_box, card, key):
    paths = generate(tmp_path, unit_box)
    aq = paths["aqwa"]
    lines = aq.read_text().splitlines()
    for i, line in enumerate(lines):
        if line[6:10] == card:
            lines[i] = line[:10] + "         9" if card == "ACCG" else "*" + line[1:]
    aq.write_text("\n".join(lines) + "\n")
    report = compare_models(aq, paths["orcawave"])
    assert key in report["differences"]


@pytest.mark.parametrize("change", ["fixed", "stiffness", "damping"])
def test_restraints(tmp_path, unit_box, change):
    paths = generate(tmp_path, unit_box)
    ow = paths["orcawave"]
    data = yaml.safe_load(ow.read_text())
    body = data["Bodies"][0]
    if change == "fixed":
        body["BodyFixedDOFz"] = True
    else:
        key = next(k for k in body if k.startswith("BodyExternal" + change.title() + "Matrixx"))
        body[key][2][2] = 100
        body["BodyExternal" + change.title() + "MatrixOriginType"] = "Centre of mass"
    ow.write_text(yaml.safe_dump(data))
    report = compare_models(paths["aqwa"], ow)
    assert not report["consistent"]
    if change != "fixed":
        assert report["orcawave"]["external_" + change][2][2] == 100000


def test_orcawave_gravity_assumed(tmp_path, unit_box):
    paths = generate(tmp_path, unit_box)
    report = compare_models(paths["aqwa"], paths["orcawave"])
    assert report["orcawave"]["gravity_m_s2"] == 9.80665
    assert "assumed" in report["assumed"]["orcawave.gravity_m_s2"]


@pytest.mark.parametrize("active", [True, False])
def test_aqwa_fixed_structure(tmp_path, unit_box, active):
    paths = generate(tmp_path, unit_box)
    aq = paths["aqwa"]
    lines = aq.read_text().splitlines()
    i = next(i for i, line in enumerate(lines) if line[6:10] == "ZLWL")
    lines.insert(i, ("      " if active else "*     ") + "FIXD")
    aq.write_text("\n".join(lines) + "\n")
    report = compare_models(aq, paths["orcawave"])
    assert report["aqwa"]["fixed_dofs"] == [active] * 6
    assert report["consistent"] is (not active)
    if active:
        assert "fixed_dofs" in report["differences"]


@pytest.mark.parametrize("record, fixed", [
    ("      fixd", True), ("JOB AQWA  LINE  fIxD", True),
    ("JOB FIXD  LINE", False), ("JOB AQWA  LINE        FIXD", False),
    ("   !  FIXD", False), ("/     FIXD", False),
])
def test_aqwa_fixd_columns(tmp_path, unit_box, record, fixed):
    paths = generate(tmp_path, unit_box)
    aq = paths["aqwa"]
    lines = aq.read_text().splitlines()
    if record.startswith("JOB"):
        lines[lines.index("JOB AQWA  LINE")] = record
    else:
        lines.insert(next(i for i, line in enumerate(lines) if line[6:10] == "ZLWL"), record)
    aq.write_text("\n".join(lines) + "\n")
    report = compare_models(aq, paths["orcawave"])
    assert report["aqwa"]["fixed_dofs"] == [fixed] * 6
    assert report["consistent"] is (not fixed)


@pytest.mark.parametrize("marker", ["!", "/"])
def test_aqwa_lid_comments(tmp_path, unit_box, marker):
    paths = generate(tmp_path, unit_box)
    aq = paths["aqwa"]
    lines = aq.read_text().splitlines()
    i = next(i for i, line in enumerate(lines) if line[6:10] == "ILID")
    lines[i] = marker + lines[i][1:]
    aq.write_text("\n".join(lines) + "\n")
    report = compare_models(aq, paths["orcawave"])
    assert report["differences"] == ["interior_panels"]
    assert not report["consistent"]


def test_aqwa_lowercase_deck(tmp_path, unit_box):
    paths = generate(tmp_path, unit_box)
    aq = paths["aqwa"]
    aq.write_text(aq.read_text().lower())
    report = compare_models(aq, paths["orcawave"])
    assert report["consistent"], report["differences"]


def test_aqwa_structure_number(tmp_path, unit_box):
    aq = generate(tmp_path, unit_box)["aqwa"]
    assert read_aqwa_basis(aq, structure=np.int32(1)).structure == 1
    for invalid in (True, np.True_, np.timedelta64(1, "s"), 1 + 0j, np.ma.masked, 1.5):
        with pytest.raises((TypeError, ValueError), match="structure"):
            read_aqwa_basis(aq, structure=invalid)


@pytest.mark.parametrize("mass", [True, 0, None, np.inf])
def test_readback_mass(tmp_path, unit_box, mass):
    paths = generate(tmp_path, unit_box)
    ow = paths["orcawave"]
    data = yaml.safe_load(ow.read_text())
    data["Bodies"][0]["BodyMass"] = mass
    ow.write_text(yaml.safe_dump(data))
    with pytest.raises(ValueError, match="BodyMass"):
        compare_models(paths["aqwa"], ow)


@pytest.mark.parametrize("second", ["0", "1"])
def test_sstf_structure_and_row(tmp_path, unit_box, second):
    paths = generate(tmp_path, unit_box)
    aq = paths["aqwa"]
    # AQWA §11.7.1. Row 3, column 3 adds 100 kN/m in heave.
    card = f"      SSTF{second:>5}{3:5}" + "".join(
        f"{v:10}" for v in (0, 0, 100_000, 0, 0, 0)
    )
    deck = aq.read_text(encoding="utf-8")
    aq.write_text(deck.replace("WFS1", "WFS1\n" + card), encoding="utf-8")
    report = compare_models(aq, paths["orcawave"])
    assert report["aqwa"]["external_stiffness"][2][2] == 100_000
    assert "external_stiffness" in report["differences"]
    assert not report["consistent"]


@pytest.mark.parametrize("mode, value", [
    ("3", "NaN"), ("3", "bad"), ("3", ""), ("7", "1"), ("3.5", "1"),
])
def test_unreadable_sstf(tmp_path, unit_box, mode, value):
    paths = generate(tmp_path, unit_box)
    aq = paths["aqwa"]
    card = f"      SSTF     {mode:>5}{0:10}{0:10}{value:>10}" + f"{0:10}" * 3
    deck = aq.read_text(encoding="utf-8")
    aq.write_text(deck.replace("WFS1", "WFS1\n" + card), encoding="utf-8")
    with pytest.raises(ValueError, match="SSTF"):
        compare_models(aq, paths["orcawave"])


def test_nasf_disables_stiffness(tmp_path, unit_box):
    paths = generate(tmp_path, unit_box)
    aq, ow = paths["aqwa"], paths["orcawave"]
    data = yaml.safe_load(ow.read_text())
    body = data["Bodies"][0]
    key = next(k for k in body if k.startswith("BodyExternalStiffnessMatrixx"))
    body[key][2][2] = 100  # kN/m
    body["BodyExternalStiffnessMatrixOriginType"] = "Centre of mass"
    ow.write_text(yaml.safe_dump(data))
    card = "      SSTF         3" + "".join(f"{v:10}" for v in (0, 0, 100_000, 0, 0, 0))
    deck = aq.read_text().replace("WFS1", "WFS1\n" + card)
    aq.write_text(deck)
    assert compare_models(aq, ow)["consistent"]
    aq.write_text(deck.replace("OPTIONS GOON", "OPTIONS GOON nasf"))
    report = compare_models(aq, ow)
    assert not report["consistent"]
    assert report["aqwa"]["external_stiffness"][2][2] == 0
    assert report["orcawave"]["external_stiffness"][2][2] == 100_000


@pytest.mark.parametrize("keyword", ["FIDD", "AIDD", "AIDP"])
def test_unsupported_damping(tmp_path, unit_box, keyword):
    paths = generate(tmp_path, unit_box)
    aq, ow = paths["aqwa"], paths["orcawave"]
    row = "3" if keyword == "AIDP" else ""
    card = f"      {keyword.lower()}{row:>10}" + "".join(
        f"{v:10}" for v in (0, 0, 100_000, 0, 0, 0)
    )
    deck = aq.read_text()
    aq.write_text(deck.replace("WFS1", "WFS1\n*" + card))
    assert compare_models(aq, ow)["consistent"]
    aq.write_text(deck.replace("WFS1", "WFS1\n" + card))
    with pytest.raises(ValueError, match=keyword):
        compare_models(aq, ow)


@pytest.mark.parametrize("mode, fields", [
    ("3", ("", "", 100_000, "", "", "")),
    ("3", (0, 0, "NaN", 0, 0, 0)),
    ("3", (0, 0, "1e999", 0, 0, 0)),
    ("3", (0, 0, "bad", 0, 0, 0)),
    ("3", (0, 0, "QPPL", 0, 0, 0)),
    ("3", (0, 0, 100_000)),
    ("3.5", (0,) * 6),
    ("7", (0,) * 6),
    ("", ()),
])
def test_unreadable_fidp(tmp_path, unit_box, mode, fields):
    paths = generate(tmp_path, unit_box)
    aq, ow = paths["aqwa"], paths["orcawave"]
    deck = aq.read_text()
    card = f"      FIDP{mode:>10}" + "".join(f"{v:>10}" for v in fields)
    aq.write_text(deck.replace("WFS1", "WFS1\n*" + card))
    assert compare_models(aq, ow)["consistent"]
    aq.write_text(deck.replace("WFS1", "WFS1\n" + card))
    with pytest.raises(ValueError, match="FIDP"):
        compare_models(aq, ow)


def test_fidp_explicit_zero_fields(tmp_path, unit_box):
    paths = generate(tmp_path, unit_box)
    aq, ow = paths["aqwa"], paths["orcawave"]
    card = "      fidp         3" + "".join(
        f"{v:>10}" for v in (0, 0, "1.d5", 0, 0, 0)
    )
    deck = aq.read_text().replace("WFS1", "WFS1\n" + card)
    aq.write_text(deck)
    report = compare_models(aq, ow)
    assert report["aqwa"]["external_damping"][2][2] == 100_000
    assert report["differences"] == ["external_damping"]
    # A readable row cannot rescue another row with a missing coefficient.
    aq.write_text(deck.replace("WFS1", "WFS1\n      FIDP         4" + f"{0:10}" * 5))
    with pytest.raises(ValueError, match="FIDP"):
        compare_models(aq, ow)


@pytest.mark.parametrize("kind, card", [("Stiffness", "SSTF"), ("Damping", "FIDP")])
@pytest.mark.parametrize("origin", ["User specified", "unknown", None])
def test_external_matrix_origin(tmp_path, unit_box, kind, card, origin):
    unit_box["centre_of_gravity_m"] = [0, 0, 0]
    paths = generate(tmp_path, unit_box)
    aq, ow = paths["aqwa"], paths["orcawave"]
    # 100 kN/m (or kN s/m) at x = 2 m also couples heave to pitch.
    row = f"      {card}         3" + "".join(f"{v:10}" for v in (0, 0, 100_000, 0, 0, 0))
    aq.write_text(aq.read_text().replace("WFS1", "WFS1\n" + row))
    data = yaml.safe_load(ow.read_text())
    body = data["Bodies"][0]
    prefix = f"BodyExternal{kind}Matrix"
    key = next(k for k in body if k.startswith(prefix + "x"))
    body[key][2][2] = 100
    for common in ("Centre of mass", "Body origin"):
        body[prefix + "OriginType"] = common
        ow.write_text(yaml.safe_dump(data))
        assert compare_models(aq, ow)["consistent"]
    body["BodyCentreOfMass"] = [2, 0, 0]
    ow.write_text(yaml.safe_dump(data))
    with pytest.raises(ValueError, match=prefix + "OriginType"):
        compare_models(aq, ow)
    body["BodyCentreOfMass"] = [0, 0, 0]
    body[prefix + "Origin"] = [2, 0, 0]
    if origin is None:
        del body[prefix + "OriginType"]
    else:
        body[prefix + "OriginType"] = origin
    ow.write_text(yaml.safe_dump(data))
    with pytest.raises(ValueError, match=prefix + "OriginType"):
        compare_models(aq, ow)


@pytest.mark.parametrize("kind", ["Stiffness", "Damping"])
def test_external_matrix_numeric_inputs(tmp_path, unit_box, monkeypatch, kind):
    unit_box["centre_of_gravity_m"] = [0, 0, 0]
    paths = generate(tmp_path, unit_box)
    aq, ow = paths["aqwa"], paths["orcawave"]
    data = yaml.safe_load(ow.read_text())
    body = data["Bodies"][0]
    prefix = f"BodyExternal{kind}Matrix"
    key = next(k for k in body if k.startswith(prefix + "x"))
    # Exercise scalar types that the YAML serializer cannot represent.
    monkeypatch.setattr(yaml, "safe_load", lambda text: data)
    for field, shape in ((key, (6, 6)), ("BodyCentreOfMass", (3,))):
        body[field] = np.zeros(shape, dtype=np.int32)
        assert compare_models(aq, ow)["consistent"]
        body[field] = body[field].tolist()
        cells = body[field][0] if field == key else body[field]
        for bad in (False, np.bool_(False), np.ma.masked, np.nan, None, 0j,
                    np.timedelta64(0, "s"), np.datetime64("NaT"), "0", "bad"):
            cells[0] = bad
            with pytest.raises(ValueError, match=prefix if field == key else field):
                compare_models(aq, ow)
        cells[0] = 0
    for missing in ([[0] * 5 for _ in range(6)], [[0] * 5 + [None] for _ in range(6)]):
        body[key] = missing
        with pytest.raises(ValueError, match=prefix):
            compare_models(aq, ow)
