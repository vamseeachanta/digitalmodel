"""Native input readback only. No solver installation or solve is needed."""

import datetime
import hashlib
import json
import re
import shlex
from pathlib import Path

import numpy as np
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
    waves = ((0.05, 8), (0.04, 10))
    for case, (height, period) in zip(manifest["cases"], waves, strict=True):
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
            height,
            period,
            0,
        )
        wave = yaml.safe_load(read(folder / "orcawave/QTFCylinder.yml"))
        assert wave["WaveHeading"] == [0] and wave["PeriodOrFrequency"] == [period]
        mesh = folder / "orcawave" / wave["Bodies"][0]["BodyMeshFileName"]
        assert mesh.read_bytes() == (CYLINDER / "cylinder.gdf").read_bytes()
        properties = read(folder / "openfoam/constant/waveProperties")
        assert re.search(rf"waveHeight\s+{re.escape(str(height))};", properties)
        assert re.search(rf"wavePeriod\s+{period};", properties)
        for patch in ("inlet", "outlet"):
            block = properties.split(patch, 1)[1].split("}", 1)[0]
            assert re.search(r"waterDepthRef\s+0\.4;", block)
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


def run_matrix(path, solvers, out):
    code = matrix.main([str(path), *solvers, "--out", str(out)])
    return code, json.loads(read(out / "manifest.json"))


def test_openfoam_refuses_stokes_ii_overflow(tmp_path):
    # OpenFOAM v2412 StokesI::waveLength and StokesII::setLevel, h = 0.4 m.
    # Iterating kh = (2*pi/T)^2*h / (g*tanh(kh)) 100 times from deep water
    # gives k = 0.2261776138794 /m. The second term is 57.5824217065 H^2.
    cases = tmp_path / "waves.csv"
    cases.write_text(
        "case_id,wave_height_m,wave_period_s\ncrest,0.1,10\nold,0.05,10\n",
        encoding="utf-8",
    )
    out = tmp_path / "out"
    code, manifest = run_matrix(cases, ["--openfoam", str(EXAMPLE / "tank.yml")], out)
    assert code == 1
    assert not manifest["count_ok"] and manifest["generated_decks"] == 0
    assert [r["case_id"] for r in manifest["refused"]] == ["crest", "old"]
    for row, crest in zip(manifest["refused"], (1.025824217, 0.568956054), strict=True):
        assert "StokesII" in row["reason"]
        reported = re.search(r"crest=([\d.]+)", row["reason"])
        assert reported and float(reported[1]) == pytest.approx(crest, abs=1e-9)
        assert not (out / row["case_id"]).exists()


def test_openfoam_trough_between_phase_endpoints(tmp_path):
    # At T = 10 s the trough is h - B - (H/2)^2/(8B), B = 57.5824217065 H^2.
    # A 1 m tank clears both crests. The minima straddle the bed at
    # +0.000000891286 m and -0.000000067916 m, respectively.
    tank = tmp_path / "tank.yml"
    data = yaml.safe_load(read(EXAMPLE / "tank.yml"))
    data["tank_height_m"] = 1
    tank.write_text(yaml.safe_dump(data), encoding="utf-8")
    cases = tmp_path / "waves.csv"
    cases.write_text(
        "case_id,wave_height_m,wave_period_s\nfits,0.0832894,10\nbed,0.0832895,10\n",
        encoding="utf-8",
    )
    out = tmp_path / "out"
    code, manifest = run_matrix(cases, ["--openfoam", str(tank)], out)
    assert code == 1
    assert [case["case_id"] for case in manifest["cases"]] == ["fits"]
    assert [r["case_id"] for r in manifest["refused"]] == ["bed"]
    assert not (out / "bed").exists()


def test_openfoam_checks_direct_loads_before_writing(tmp_path):
    loads = {
        "wave_height_m": 0.04,
        "wave_period_s": 10,
        "wave_heading_deg": 0,
        "load_n": 100000,
    }
    for key in loads:
        for bad in (
            False,
            np.bool_(False),
            np.ma.masked,
            np.ma.array(0.04, mask=True),
            None,
            float("nan"),
            np.int32(10),
            np.timedelta64(0, "s"),
            np.datetime64("2026-01-01"),
            datetime.timedelta(),
            datetime.datetime(2026, 1, 1),
            0j,
            "bad",
        ):
            with pytest.raises(ValueError, match=key):
                matrix.openfoam(EXAMPLE / "tank.yml", {**loads, key: bad}, tmp_path)
    assert not list(tmp_path.iterdir())


def test_yaml_numbers_read_back_like_csv(tmp_path):
    # YAML 1.1 reads 0100000 as octal 32768, 010 as 8, 045 as 37 and 12:30:00
    # as sexagesimal 45000; YAML 1.2 and CSV read them as decimals or text.
    rows = [
        ("padded", "0100000", "010", "045"),
        ("clock", "12:30:00", "8", "0"),
        ("hex", "0x10", "8", "0"),
        ("under", "1_000", "8", "0"),
        ("plain", "+1.5e+3", "10.0", "90"),
    ]
    head = "case_id,load_n,wave_height_m,wave_period_s,wave_heading_deg"
    csv_path = tmp_path / "cases.csv"
    csv_path.write_text(
        head + "\n" + "".join(f"{k},{n},2,{t},{h}\n" for k, n, t, h in rows),
        encoding="utf-8",
    )
    yaml_path = tmp_path / "cases.yml"
    yaml_path.write_text(
        "%YAML 1.2\n---\n"
        + "".join(
            f"- {{case_id: {k}, load_n: {n}, wave_height_m: 2,"
            f" wave_period_s: {t}, wave_heading_deg: {h}}}\n"
            for k, n, t, h in rows
        ),
        encoding="utf-8",
    )
    solvers = [
        "--calculix",
        str(EXAMPLE / "patch.yml"),
        "--orcaflex",
        str(RISER),
        "--orcawave",
        str(CYLINDER / "spec.yml"),
    ]
    csv_code, by_csv = run_matrix(csv_path, solvers, tmp_path / "csv")
    yaml_code, by_yaml = run_matrix(yaml_path, solvers, tmp_path / "yaml")
    assert csv_code == yaml_code == 1
    assert by_csv["cases"] == by_yaml["cases"]
    assert by_csv["refused"] == by_yaml["refused"]
    assert [r["case_id"] for r in by_yaml["refused"]] == ["clock", "hex", "under"]
    loads = {c["case_id"]: c["loads"] for c in by_yaml["cases"]}
    assert loads["padded"] == {
        "load_n": 100000.0,
        "wave_height_m": 2.0,
        "wave_period_s": 10.0,
        "wave_heading_deg": 45.0,
    }
    assert loads["plain"]["load_n"] == 1500.0
    folder = tmp_path / "yaml/padded"
    train = yaml.safe_load(read(folder / "orcaflex/model.yml"))["Environment"][
        "WaveTrains"
    ][0]
    assert (train["WavePeriod"], train["WaveDirection"]) == (10, 45)
    wave = yaml.safe_load(read(folder / "orcawave/QTFCylinder.yml"))
    assert wave["WaveHeading"] == [45] and wave["PeriodOrFrequency"] == [10]
    inp = read(folder / "calculix/patch.inp")
    groups = dict(re.findall(r"\*NSET, NSET=(LOAD\d+)\n([^*]+)", inp))
    total = sum(
        len(groups[group].split()) * float(force)
        for group, force in re.findall(r"\*CLOAD\n(LOAD\d+), 3, (.+)", inp)
    )
    assert abs(total) == pytest.approx(100000)


@pytest.mark.parametrize(
    "name,old,new",
    [
        ("tank.yml", "nx: 250", "nx: 0372"),
        ("tank.yml", "end_time_s: 16.0", "end_time_s: 0:16.0"),
        ("patch.yml", "per_bay: 4", "per_bay: 010"),
        ("patch.yml", "n_bays: 2", "n_bays: 0x2"),
    ],
)
def test_ambiguous_model_numbers_refused(tmp_path, name, old, new):
    text = read(EXAMPLE / name)
    assert old in text
    base = tmp_path / name
    base.write_text(text.replace(old, new), encoding="utf-8")
    flag = "--openfoam" if name == "tank.yml" else "--calculix"
    cases = tmp_path / "cases.csv"
    cases.write_text(
        "case_id,wave_height_m,wave_period_s\nx,0.05,8\n"
        if name == "tank.yml"
        else "case_id,load_n\nx,100000\n",
        encoding="utf-8",
    )
    code, manifest = run_matrix(cases, [flag, str(base)], tmp_path / "out")
    assert code == 1
    assert "ambiguous YAML number" in manifest["refused"][0]["reason"]


@pytest.mark.parametrize(
    "value",
    [
        True,
        np.bool_(True),
        None,
        float("nan"),
        np.int32(5),
        np.float64(5.0),
        np.timedelta64(5, "s"),
        datetime.timedelta(seconds=5),
        datetime.datetime(2026, 1, 1),
        complex(5, 0),
        "5 s",
        "0x5",
        "",
    ],
)
def test_number_refuses_non_decimal(value):
    with pytest.raises(ValueError):
        matrix.number(value, "load_n")


def test_number_domain():
    assert matrix.number("0100000", "load_n") == 100000.0
    assert matrix.number(7, "load_n") == 7.0
    assert matrix.number("0", "wave_heading_deg") == 0.0
    for value, key in (("360", "wave_heading_deg"), ("-1", "wave_heading_deg"), ("0", "load_n")):
        with pytest.raises(ValueError):
            matrix.number(value, key)
