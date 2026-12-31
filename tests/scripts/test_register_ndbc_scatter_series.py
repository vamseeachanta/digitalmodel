"""Exercise the generator against archived rows and a synthetic partial-MWD series."""

import runpy
from datetime import datetime, timedelta, timezone
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.wave_scatter import load_wave_scatter
from scripts.data import ndbc_stdmet_wave_hourly as extractor
from scripts.reusable import register_ndbc_scatter_series as register

EXAMPLE = register.ROOT / "examples/data_systems/ndbc/buoy_series.yml"


def test_archive_and_generated_checks(tmp_path, capsys):
    out = tmp_path / "catalogue"
    args = [str(EXAMPLE), "--out", str(out)]
    assert register.main([*args, "--dry"]) == 0
    assert not out.exists()
    assert "would create" in capsys.readouterr().out
    assert register.main(args) == 0
    early, later = load_wave_scatter(out)
    archive = {row["id"]: row for row in load_wave_scatter()}
    assert early == archive["ndbc-44008-1996-1998"]
    assert early["record"]["valid_hours"] == 17633
    assert early["wave_direction"] is None
    assert "wave_direction_tp" not in early
    assert later == archive["ndbc-44008-2008-2013"]
    assert later["record"]["valid_hours"] == 40452
    assert later["wave_direction"]["valid_hours"] == 40452
    assert later["wave_direction_tp"]["missing_direction_hours"] == 0
    run_checks(out)


def run_checks(out: Path):
    tests = runpy.run_path(str(out / "test_scatter.py"))
    tests["test_registered_builders"]()
    for spec, row in zip(tests["SERIES"], tests["ROWS"], strict=True):
        tests["test_histograms_and_coverage"](spec, row)
    return tests


@pytest.fixture
def synthetic(tmp_path, monkeypatch):
    # Use the actual extractor, including its empty hour and missing MWD fields.
    monkeypatch.setattr(register, "ROOT", tmp_path)
    start = datetime(2020, 1, 1, tzinfo=timezone.utc)
    end = start + timedelta(hours=3)
    table = extractor.hourly(
        [
            (start, 1.0, 6.0, 345),
            (start + timedelta(hours=2), 0.5, 4.0, None),
            (end, 1.5, 6.0, 15),
        ]
    )
    extractor.write_csv(tmp_path / "wave.csv", table, start, end)
    extractor.write_csv(tmp_path / "mwd.csv", table, start, end, with_mwd=True)
    return {
        "id": "ndbc-example",
        "station": {
            "publisher_id": "example",
            "latitude_deg": 0,
            "longitude_deg": 0,
            "water_depth_m": 10,
        },
        "start_utc": start.strftime(extractor.FORMAT),
        "end_utc": end.strftime(extractor.FORMAT),
        "hourly_csv": "wave.csv",
        "direction_csv": "mwd.csv",
        "hs_edges_m": [0, 1, 2],
        "tp_edges_s": [2, 6, 8],
        "not_established": ["Partial direction coverage.", "No seasonal inference."],
        "citation_id": "synthetic",
        "citation": {
            "title": "Synthetic hourly data",
            "publisher": "Test fixture",
            "url": None,
            "catalogue_number": "synthetic",
            "revision": "initial",
            "date": "2020-01-01",
            "page": None,
            "table": "hourly",
            "source_class": "synthetic_fixture",
            "reuse_terms": "Test fixture",
        },
    }


def arguments(tmp_path, *series):
    path = tmp_path / "buoy_series.yml"
    path.write_text(yaml.safe_dump({"series": list(series)}), encoding="utf-8")
    return [str(path), "--out", str(tmp_path / "out")]


def test_partial_direction_custom_edges_and_second_run(tmp_path, synthetic):
    args = arguments(tmp_path, synthetic)
    out = tmp_path / "out"
    assert register.main(args) == 0
    files = {p: (p.read_bytes(), p.stat().st_mtime_ns) for p in out.iterdir()}
    assert register.main(args) == 0
    assert files == {p: (p.read_bytes(), p.stat().st_mtime_ns) for p in out.iterdir()}
    tests = run_checks(out)
    (row,) = tests["ROWS"]
    assert row["not_established"] == synthetic["not_established"]
    assert row["counts"] == [[1, 0], [0, 2]]
    for key in ("wave_direction", "wave_direction_tp"):
        assert row[key]["valid_hours"] == 2
        assert row[key]["missing_direction_hours"] == 1
        assert row[key]["counts"][1][:2] == [1, 1]
    # A displaced count conserves hours. The independent histogram still catches it.
    row["counts"] = [[0, 1], [0, 2]]
    with pytest.raises(AssertionError):
        tests["test_histograms_and_coverage"](synthetic, row)


@pytest.mark.parametrize(
    ("key", "value", "error"),
    [
        ("hourly_csv", "../outside.csv", "within the repository"),
        ("direction_csv", "absent.csv", "missing direction_csv"),
        ("start_utc", "2020-01-01T01:00:00Z", "line 2"),
        ("end_utc", "2020-01-01T04:00:00Z", "observation period"),
        ("tp_edges_s", [1, 6], "outside the bin edges"),
        ("hs_edges_m", [0, 2, 1], "strictly increasing"),
        ("hs_edges_m", [0, float("inf")], "finite"),
        ("citation", {}, "required property"),
        ("directions_csv", "mwd.csv", "unexpected"),
    ],
)
def test_bad_series_writes_nothing(tmp_path, synthetic, key, value, error, capsys):
    bad = {**synthetic, "id": "bad", key: value}
    with pytest.raises(SystemExit) as exc:
        register.main(arguments(tmp_path, synthetic, bad))
    assert exc.value.code != 0
    assert error in capsys.readouterr().err
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize(
    ("filename", "old", "new", "error"),
    [
        ("wave.csv", ",1,6", ",1,", "unpaired"),
        ("wave.csv", ",1,6", ",nan,6", "invalid observation"),
        ("mwd.csv", "01:00:00Z,", "01:00:00Z,0", "MWD without"),
        ("mwd.csv", "01:00:00Z,", "02:00:00Z,", "line 3"),
        ("mwd.csv", ",345", ",999", "invalid observation"),
    ],
)
def test_invalid_csv(tmp_path, synthetic, filename, old, new, error, capsys):
    path = tmp_path / filename
    path.write_text(
        path.read_text(encoding="utf-8").replace(old, new), encoding="utf-8"
    )
    with pytest.raises(SystemExit):
        register.main(arguments(tmp_path, synthetic))
    assert error in capsys.readouterr().err
    assert not (tmp_path / "out").exists()


def test_refuse_duplicate_or_modified_output(tmp_path, synthetic, capsys):
    with pytest.raises(SystemExit):
        register.main(arguments(tmp_path, synthetic, synthetic))
    assert "duplicate row id" in capsys.readouterr().err
    out = tmp_path / "out"
    out.mkdir()
    target = out / "sources.yml"
    target.write_text("held", encoding="utf-8")
    with pytest.raises(SystemExit):
        register.main(arguments(tmp_path, synthetic))
    assert "refusing to overwrite" in capsys.readouterr().err
    assert list(out.iterdir()) == [target]
    assert target.read_text(encoding="utf-8") == "held"


def test_duplicate_key_and_missing_bins(tmp_path, synthetic, capsys):
    del synthetic["tp_edges_s"]
    args = arguments(tmp_path, synthetic)
    with pytest.raises(SystemExit):
        register.main(args)
    assert "tp_edges_s" in capsys.readouterr().err
    with Path(args[0]).open("a", encoding="utf-8") as handle:
        handle.write("series: []\n")
    with pytest.raises(SystemExit):
        register.main(args)
    assert "duplicate mapping key" in capsys.readouterr().err
    assert not (tmp_path / "out").exists()


def test_zero_tp_hour_is_refused_not_counted(tmp_path, synthetic, capsys):
    # Review round 2 point 2: (Hs 1, Tp 0) then (Hs 1, Tp 6) with Tp edges from 0
    # counted two valid hours. The extractor drops DPD <= 0, so the CSV is refused.
    start = datetime(2020, 1, 1, tzinfo=timezone.utc)
    end = start + timedelta(hours=1)
    table = {start: (1.0, 0.0), end: (1.0, 6.0)}
    extractor.write_csv(tmp_path / "wave.csv", table, start, end)
    spec = {**synthetic, "end_utc": end.strftime(extractor.FORMAT), "tp_edges_s": [0, 6, 8]}
    del spec["direction_csv"]
    with pytest.raises(ValueError, match="positive"):
        register.build_record(spec)
    # The CLI schema refuses a Tp edge of 0; with edges from 2 s the zero hour is
    # still refused as an observation, before any binning.
    with pytest.raises(SystemExit):
        register.main(arguments(tmp_path, {**spec, "tp_edges_s": [2, 6, 8]}))
    assert "line 2: invalid observation" in capsys.readouterr().err
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize(
    ("filename", "old", "new"),
    [
        ("wave.csv", ",1,6", ",1,-6"),
        ("wave.csv", ",1,6", ",-1,6"),
        ("wave.csv", ",1,6", ",1,inf"),
        ("wave.csv", ",1,6", ",1,6j"),
        ("wave.csv", ",1,6", ",1,True"),
        ("wave.csv", ",1,6", ",1,1_0"),
        ("wave.csv", ",1,6", ",1, 6"),
        ("wave.csv", ",1,6", ",1,\u0666"),
        ("wave.csv", ",1,6", ",1,None"),
        ("mwd.csv", ",345", ",-1"),
        ("mwd.csv", ",345", ",361"),
        ("mwd.csv", ",345", ",nan"),
        ("mwd.csv", ",345", ",3_45"),
    ],
)
def test_out_of_domain_or_malformed_values(tmp_path, synthetic, filename, old, new):
    path = tmp_path / filename
    text = path.read_text(encoding="utf-8")
    assert old in text
    path.write_text(text.replace(old, new, 1), encoding="utf-8")
    with pytest.raises(ValueError, match="line 2"):
        register.build_record(synthetic)


def test_boundary_values_are_counted(tmp_path, synthetic):
    # Hs 0 m, MWD 0 and 360 degrees lie inside the accepted domain.
    for name, old, new in (("wave.csv", ",1,6", ",0,6"), ("mwd.csv", ",345", ",360"),
                           ("mwd.csv", ",15", ",0")):
        path = tmp_path / name
        path.write_text(path.read_text(encoding="utf-8").replace(old, new, 1), encoding="utf-8")
    row = register.build_record(synthetic)
    assert row["record"]["valid_hours"] == 3
    assert row["counts"] == [[1, 1], [0, 1]]
    assert row["wave_direction"]["counts"][0][0] == 1
    assert row["wave_direction"]["counts"][1][0] == 1
