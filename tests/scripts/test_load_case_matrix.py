"""Native input readback only. No solver installation or solve is needed."""

import hashlib
import json
import re
import shlex
from pathlib import Path

import pytest
import yaml

from scripts.reusable import load_case_matrix as matrix

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/load_case_matrix"
RISER = (
    ROOT / "tests/solvers/orcaflex/modular_generator/goldens/typed/riser_top_tensioned"
)
CYLINDER = ROOT / "examples/hydrodynamics/diffraction/full_qtf_cylinder"


def read(path):
    return path.read_text(encoding="utf-8")


def test_example_and_second_run(tmp_path, monkeypatch, capsys):
    monkeypatch.chdir(ROOT)
    metadata = json.loads(read(Path(matrix.__file__).with_suffix(".json")))
    args = shlex.split(metadata["example"])[2:-1] + [str(tmp_path / "out")]
    assert matrix.main(args) == 0
    out = tmp_path / "out"
    manifest = json.loads(read(out / "manifest.json"))
    assert json.loads(capsys.readouterr().out) == manifest
    assert manifest["count_ok"] and not manifest["refused"]
    assert manifest["generated_decks"] == manifest["expected_decks"] == 8
    for case, period in zip(manifest["cases"], (8, 10), strict=True):
        folder = out / case["case_id"]
        assert set(case["decks"]) == {"orcaflex", "orcawave", "openfoam", "calculix"}
        for solver, deck in case["decks"].items():
            assert deck["entry"] in deck["files"]
            for name, digest in deck["files"].items():
                assert (
                    hashlib.sha256((folder / solver / name).read_bytes()).hexdigest()
                    == digest
                )
        flex = yaml.safe_load(read(folder / "orcaflex/model.yml"))
        assert (
            flex["Lines"] == yaml.safe_load(read(RISER / "07_riser_lines.yml"))["Lines"]
        )
        train = flex["Environment"]["WaveTrains"][0]
        assert (train["WaveHeight"], train["WavePeriod"], train["WaveDirection"]) == (
            0.05,
            period,
            0,
        )
        wave = yaml.safe_load(read(folder / "orcawave/QTFCylinder.yml"))
        assert wave["WaveHeading"] == [0] and wave["PeriodOrFrequency"] == [period]
        mesh = folder / "orcawave" / wave["Bodies"][0]["BodyMeshFileName"]
        assert mesh.read_bytes() == (CYLINDER / "cylinder.gdf").read_bytes()
        properties = read(folder / "openfoam/constant/waveProperties")
        assert re.search(r"waveHeight\s+0\.05;", properties)
        assert re.search(rf"wavePeriod\s+{period};", properties)
        # Sum the actual *CLOADs across the emitted node sets. The reference
        # _patch in test_deck_patch_6788.py specifies 100000 N downwards.
        inp = read(folder / "calculix/patch.inp")
        groups = dict(re.findall(r"\*NSET, NSET=(LOAD\d+)\n([^*]+)", inp))
        total = sum(
            len(groups[group].split()) * float(force)
            for group, force in re.findall(r"\*CLOAD\n(LOAD\d+), 3, (.+)", inp)
        )
        assert total == pytest.approx(-100000)
    before = {p: p.stat().st_mtime_ns for p in out.rglob("*")}
    assert matrix.main(args) == 0
    assert json.loads(capsys.readouterr().out) == manifest
    assert before == {p: p.stat().st_mtime_ns for p in out.rglob("*")}
    (out / "short/calculix/patch.inp").write_text("edited", encoding="utf-8")
    with pytest.raises(SystemExit, match="2"):
        matrix.main(args)
    assert read(out / "short/calculix/patch.inp") == "edited"


def test_yaml_dry_and_refused_rows(tmp_path, capsys):
    cases = tmp_path / "cases.yml"
    rows = [
        {
            "case_id": key,
            "wave_period_s": period,
            "wave_height_m": 0.05,
            "wave_heading_deg": 0,
        }
        for key, period in [
            ("ok", 8),
            ("../escape", 8),
            ("a", 8),
            ("A", 8),
            ("bad", False),
            ("deep", 3),
        ]
    ]
    cases.write_text(yaml.safe_dump(rows), encoding="utf-8")
    out = tmp_path / "out"
    args = [
        str(cases),
        "--orcaflex",
        str(RISER),
        "--openfoam",
        str(EXAMPLE / "tank.yml"),
        "--out",
        str(out),
    ]
    assert matrix.main([*args, "--dry"]) == 1
    dry = json.loads(capsys.readouterr().out)
    assert not out.exists()
    assert matrix.main(args) == 1
    assert dry == json.loads(read(out / "manifest.json"))
    assert dry["expected_decks"] == 12 and dry["generated_decks"] == 2
    assert not dry["count_ok"]
    assert [r["row"] for r in dry["refused"]] == [2, 3, 4, 5, 6]
    # Historical tank period fails the repository shallow-water absorption check.
    assert "kh" in dry["refused"][-1]["reason"]
    assert {p.name for p in out.iterdir()} == {"ok", "manifest.json"}
    assert not (tmp_path / "escape").exists()


@pytest.mark.parametrize(
    "column,value",
    [
        ("load_kn", "1"),
        ("load_n", "NaN"),
        ("load_n", "inf"),
        ("load_n", "-1"),
        ("load_n", ""),
        ("load_n", "1,2"),
    ],
)
def test_invalid_units_or_load(tmp_path, column, value):
    cases = tmp_path / "cases.csv"
    cases.write_text(f"case_id,{column}\nx,{value}\n", encoding="utf-8")
    out = tmp_path / "out"
    assert (
        matrix.main(
            [str(cases), "--calculix", str(EXAMPLE / "patch.yml"), "--out", str(out)]
        )
        == 1
    )
    assert json.loads(read(out / "manifest.json"))["refused"][0]["case_id"] == "x"
    assert not (out / "x").exists()


@pytest.mark.parametrize(
    "suffix,content",
    [
        ("csv", None),
        ("csv", "case_id,load_n\nx,10\n"),
        ("csv", "case_id,load_n,load_n\nx,10,20\n"),
        ("yaml", "- {case_id: x, load_n: 10, load_n: 20}"),
        ("yaml", "[]"),
    ],
)
def test_missing_ambiguous_or_wrong_count(tmp_path, suffix, content):
    cases = tmp_path / f"matrix.{suffix}"
    if content is not None:
        cases.write_text(content, encoding="utf-8")
    out = tmp_path / "out"
    with pytest.raises(SystemExit, match="2"):
        matrix.main(
            [
                str(cases),
                "--calculix",
                str(EXAMPLE / "patch.yml"),
                "--out",
                str(out),
                "--expect",
                "2",
            ]
        )
    assert not out.exists()


def test_unsafe_mesh_reference(tmp_path):
    spec = tmp_path / "spec.yml"
    spec.write_text(
        read(CYLINDER / "spec.yml").replace("cylinder.gdf", "../outside.gdf"),
        encoding="utf-8",
    )
    cases = tmp_path / "cases.csv"
    cases.write_text(
        "case_id,wave_period_s,wave_heading_deg\nbeam,8,90\n", encoding="utf-8"
    )
    out = tmp_path / "out"
    assert matrix.main([str(cases), "--orcawave", str(spec), "--out", str(out)]) == 1
    assert "adjacent GDF" in read(out / "manifest.json")
    assert not (out / "beam").exists()


def test_external_orcaflex_dependency_is_refused(tmp_path):
    base = tmp_path / "model.yml"
    base.write_text(
        "General: {UnitsSystem: SI}\n"
        "Environment: {WaterDepth: 100, WaveType: Airy}\n"
        "Vessels: [{Name: Hull, DraughtFileName: missing.dat}]\n",
        encoding="utf-8",
    )
    cases = tmp_path / "cases.csv"
    cases.write_text(
        "case_id,wave_height_m,wave_period_s,wave_heading_deg\nbeam,2,8,90\n",
        encoding="utf-8",
    )
    out = tmp_path / "out"
    assert matrix.main([str(cases), "--orcaflex", str(base), "--out", str(out)]) == 1
    assert "standalone" in read(out / "manifest.json")
    assert not (out / "beam").exists()


def test_unrelated_destination_never_scanned(tmp_path, monkeypatch):
    monkeypatch.setattr(
        matrix, "inventory", lambda root: pytest.fail("read unrelated files")
    )
    (tmp_path / "keep.txt").write_text("keep", encoding="utf-8")
    with pytest.raises(SystemExit, match="2"):
        matrix.main(
            [
                str(EXAMPLE / "cases.csv"),
                "--calculix",
                str(EXAMPLE / "patch.yml"),
                "--out",
                str(tmp_path),
            ]
        )
    assert read(tmp_path / "keep.txt") == "keep"
