# ABOUTME: TDD tests for preliminary turning-circle and tactical-diameter estimation.
# ABOUTME: Locks Nomoto input workflow, packaged YAML, artifacts, charts, and caveats for issue #2568.

import csv
import json
import math
import os
import stat
import zipfile
from importlib import resources
from pathlib import Path

import pytest
import yaml


# Reuse the same isolated build when xdist groups these modules.
pytestmark = pytest.mark.xdist_group(name="wheel_build")


BASE_CASE = {
    "water_depth_m": 50.0,
    "draft_m": 10.0,
    "speed_m_s": 7.5,
    "rudder_angle_deg": 20.0,
    "K_per_s": 0.12,
    "T_s": 20.0,
    "duration_s": 240.0,
    "dt_s": 1.0,
}


def test_nomoto_response_zero_rudder_stays_straight():
    from digitalmodel.naval_architecture.turning_circle import simulate_nomoto_turning_circle

    result = simulate_nomoto_turning_circle(
        **{**BASE_CASE, "rudder_angle_deg": 0.0},
    )

    assert result["metrics"]["advance_m"] is None
    assert result["metrics"]["transfer_m"] is None
    assert max(abs(row["heading_deg"]) for row in result["time_history"]) < 1e-9
    assert max(abs(row["y_m"]) for row in result["time_history"]) < 1e-9


def test_nomoto_response_sign_symmetry():
    from digitalmodel.naval_architecture.turning_circle import simulate_nomoto_turning_circle

    port = simulate_nomoto_turning_circle(**BASE_CASE)
    starboard = simulate_nomoto_turning_circle(
        **{**BASE_CASE, "rudder_angle_deg": -BASE_CASE["rudder_angle_deg"]}
    )

    assert port["metrics"]["advance_m"] == pytest.approx(
        starboard["metrics"]["advance_m"], rel=1e-3
    )
    assert port["metrics"]["transfer_m"] == pytest.approx(
        -starboard["metrics"]["transfer_m"], rel=1e-3
    )
    assert port["metrics"]["tactical_diameter_m"] == pytest.approx(
        -starboard["metrics"]["tactical_diameter_m"], rel=1e-3
    )
    assert port["time_history"][-1]["heading_deg"] == pytest.approx(
        -starboard["time_history"][-1]["heading_deg"], rel=1e-3
    )


def test_nomoto_time_step_reduction_stability():
    from digitalmodel.naval_architecture.turning_circle import simulate_nomoto_turning_circle

    coarse = simulate_nomoto_turning_circle(**BASE_CASE)
    fine = simulate_nomoto_turning_circle(**{**BASE_CASE, "dt_s": 0.5})

    assert coarse["metrics"]["tactical_diameter_m"] == pytest.approx(
        fine["metrics"]["tactical_diameter_m"], rel=0.03
    )
    assert coarse["metrics"]["advance_m"] == pytest.approx(
        fine["metrics"]["advance_m"], rel=0.03
    )


def test_metrics_warn_when_heading_target_not_reached():
    from digitalmodel.naval_architecture.turning_circle import simulate_nomoto_turning_circle

    result = simulate_nomoto_turning_circle(
        **{**BASE_CASE, "duration_s": 20.0, "dt_s": 0.5}
    )

    assert result["metrics"]["advance_m"] is None
    assert result["metrics"]["transfer_m"] is None
    assert result["metrics"]["tactical_diameter_m"] is None
    assert any("heading target" in warning.lower() for warning in result["warnings"])
    assert result["metrics"]["metric_status"] == "warning"


def test_packaged_turning_circle_yaml():
    from digitalmodel.naval_architecture.turning_circle import load_packaged_turning_circle_yaml

    resource = resources.files("digitalmodel.naval_architecture.data").joinpath(
        "turning_circle_typical_ship.yml"
    )
    with resource.open("r", encoding="utf-8") as stream:
        payload = yaml.safe_load(stream)

    assert payload["case"]["id"] == "typical_single_screw_turning_circle"
    assert payload["outputs"]["charts"]["required"] == [
        "trajectory_by_case",
        "yaw_rate_vs_time",
        "heading_vs_time",
        "turning_metrics_vs_rudder_angle",
    ]

    config = load_packaged_turning_circle_yaml()
    assert config.case_id == payload["case"]["id"]
    assert len(config.speeds_m_s) == 2
    assert len(config.rudder_angles_deg) == 3


def test_packaged_yaml_in_built_distribution(naval_wheel):
    with zipfile.ZipFile(naval_wheel) as archive:
        assert (
            "digitalmodel/naval_architecture/data/turning_circle_typical_ship.yml"
            in archive.namelist()
        )
        assert (
            "digitalmodel/naval_architecture/data/yaw_moment_typical_ship.yml"
            in archive.namelist()
        )


def test_output_artifacts_and_charts(tmp_path):
    from digitalmodel.naval_architecture.turning_circle import (
        METRICS_HEADERS,
        TIME_HISTORY_HEADERS,
        load_packaged_turning_circle_yaml,
        run_turning_circle_sweep,
        write_turning_circle_results,
    )

    result = run_turning_circle_sweep(load_packaged_turning_circle_yaml())
    manifest = write_turning_circle_results(
        result,
        tmp_path,
        table_formats=("csv", "json"),
        chart_formats=("png", "html"),
    )

    with open(manifest["tables"]["time_history_csv"], newline="", encoding="utf-8") as stream:
        assert next(csv.reader(stream)) == TIME_HISTORY_HEADERS
    with open(manifest["tables"]["metrics_csv"], newline="", encoding="utf-8") as stream:
        assert next(csv.reader(stream)) == METRICS_HEADERS
    with open(manifest["tables"]["json"], encoding="utf-8") as stream:
        payload = json.load(stream)

    assert any("applicability is unverified" in w for w in payload["warnings"])
    assert set(payload) == {"metadata", "provenance", "cases", "metrics", "time_history", "artifacts", "warnings"}
    assert set(manifest["charts"]) == {
        "trajectory_by_case",
        "yaw_rate_vs_time",
        "heading_vs_time",
        "turning_metrics_vs_rudder_angle",
    }
    assert Path(manifest["sidecars"]["provenance"]).exists()
    assert Path(manifest["sidecars"]["artifact_manifest"]).exists()

    for chart_name, files in manifest["charts"].items():
        assert files["png"].read_bytes().startswith(b"\x89PNG")
        html_text = files["html"].read_text(encoding="utf-8")
        assert chart_name.replace("_", " ").title() in html_text
        assert "Plotly.newPlot" in html_text


def test_no_compliance_overclaim(tmp_path):
    from digitalmodel.naval_architecture.turning_circle import (
        load_packaged_turning_circle_yaml,
        run_turning_circle_sweep,
        write_turning_circle_results,
    )

    result = run_turning_circle_sweep(load_packaged_turning_circle_yaml())
    manifest = write_turning_circle_results(result, tmp_path, chart_formats=())
    provenance = json.loads(
        Path(manifest["sidecars"]["provenance"]).read_text(encoding="utf-8")
    )
    docs_path = Path(__file__).parents[2] / "docs/domains/marine-engineering/turning-circle-estimator.md"
    docs_text = docs_path.read_text(encoding="utf-8")

    limitation_text = json.dumps(provenance).lower()
    assert "preliminary" in limitation_text
    assert "not mmg" in limitation_text or "not a full mmg" in limitation_text
    assert "not" in limitation_text and "compliance" in limitation_text
    assert "preliminary" in docs_text.lower()
    assert "not mmg" in docs_text.lower() or "not a full mmg" in docs_text.lower()
    assert "imo" in docs_text.lower()
    assert "abs" in docs_text.lower()
    assert "not" in docs_text.lower() and "compliance" in docs_text.lower()


def test_public_import_surface():
    from digitalmodel.naval_architecture import (
        load_packaged_turning_circle_yaml,
        run_turning_circle_sweep,
        simulate_nomoto_turning_circle,
        write_turning_circle_results,
    )

    assert load_packaged_turning_circle_yaml
    assert run_turning_circle_sweep
    assert simulate_nomoto_turning_circle
    assert write_turning_circle_results


@pytest.mark.parametrize(
    "field,value",
    [
        ("speed_m_s", 0.0),
        ("T_s", 0.0),
        ("dt_s", 0.0),
        ("duration_s", 1.0),
    ],
)
def test_invalid_direct_nomoto_inputs_raise(field, value):
    from digitalmodel.naval_architecture.turning_circle import simulate_nomoto_turning_circle

    kwargs = dict(BASE_CASE)
    kwargs[field] = value
    if field == "duration_s":
        kwargs["dt_s"] = 2.0
    with pytest.raises(ValueError):
        simulate_nomoto_turning_circle(**kwargs)


def test_heading_crossing_metrics_use_interpolation():
    from digitalmodel.naval_architecture.turning_circle import simulate_nomoto_turning_circle

    result = simulate_nomoto_turning_circle(
        speed_m_s=6.0,
        rudder_angle_deg=25.0,
        K_per_s=0.2,
        T_s=15.0,
        duration_s=180.0,
        dt_s=2.0,
    )

    metric_time = result["metrics"]["advance_transfer_time_s"]
    sampled_times = {row["time_s"] for row in result["time_history"]}
    assert metric_time not in sampled_times
    assert 0.0 < metric_time < 180.0
    assert math.isfinite(result["metrics"]["advance_m"])
    assert math.isfinite(result["metrics"]["transfer_m"])


def test_fractional_duration_terminates(monkeypatch):
    from digitalmodel.naval_architecture import turning_circle as tc

    original = tc._history_row
    previous = -1

    def check_progress(*args):
        nonlocal previous
        row = original(*args)
        assert row["time_s"] > previous
        previous = row["time_s"]
        return row

    monkeypatch.setattr(tc, "_history_row", check_progress)
    r = tc.simulate_nomoto_turning_circle(**dict(BASE_CASE, duration_s=1000/3))
    assert len(r["time_history"]) == 335
    assert r["time_history"][-1]["time_s"] == 1000/3


def test_coarse_turning_output_resolves_crossings():
    from digitalmodel.naval_architecture.turning_circle import simulate_nomoto_turning_circle

    r = simulate_nomoto_turning_circle(**dict(BASE_CASE, speed_m_s=5, rudder_angle_deg=30, dt_s=10))
    assert len(r["time_history"]) == 25
    # Simpson integration at psi = pi/50 * (t - 20 * (1 - exp(-t/20))).
    for key, expected in zip(("advance_m", "transfer_m", "tactical_diameter_m"),
                             (156.833, 105.915, 192.078)):
        assert r["metrics"][key] == pytest.approx(expected, abs=.002)


@pytest.mark.parametrize("field", ["speeds", "rudder_angles_deg"])
def test_scalar_turning_sweep(field):
    from digitalmodel.naval_architecture import turning_circle as tc

    raw = tc.load_packaged_turning_circle_yaml().raw
    if field == "speeds":
        raw["sweep"][field]["values"] = "12"
    else:
        raw["sweep"][field] = "30"
    with pytest.raises(ValueError, match=field):
        tc.validate_turning_circle_input(raw)


def test_turning_sidecar_collision_preserves_files(tmp_path):
    from digitalmodel.naval_architecture import turning_circle as tc

    r = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    name = "turning_circle_results.json"
    (tmp_path / name).write_text("prior")
    r["metadata"]["sidecars"]["artifact_manifest"] = name
    with pytest.raises(ValueError, match="collid"):
        tc.write_turning_circle_results(r, tmp_path, ("json",), ())
    assert (tmp_path / name).read_text() == "prior"
    assert list(tmp_path.iterdir()) == [tmp_path / name]


def test_read_only_metrics_preserves_both_turning_csvs(tmp_path):
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    history = tmp_path / "turning_circle_time_history.csv"
    metrics = tmp_path / "turning_circle_metrics.csv"
    for path in (history, metrics):
        path.write_bytes(b"prior")
    mode = metrics.stat().st_mode
    try:
        metrics.chmod(stat.S_IREAD)
        with pytest.raises(PermissionError):
            tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    finally:
        metrics.chmod(mode)
    assert history.read_bytes() == metrics.read_bytes() == b"prior"
    assert set(tmp_path.iterdir()) == {history, metrics}


@pytest.mark.parametrize("blocked", ["turning_circle_metrics.csv", "artifact_manifest.json"])
def test_failed_turning_replacement_restores_previous_export(tmp_path, monkeypatch, blocked):
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    prior = {
        "turning_circle_time_history.csv": b"prior history",
        "turning_circle_metrics.csv": b"prior metrics",
        "artifact_manifest.json": b"prior manifest",
    }
    for name, content in prior.items():
        (tmp_path / name).write_bytes(content)
    replace = os.replace

    def block_destination(src, dst):
        if Path(dst) == tmp_path / blocked:
            raise PermissionError("destination locked after preflight")
        return replace(src, dst)

    monkeypatch.setattr(os, "replace", block_destination)
    with pytest.raises(PermissionError, match="locked"):
        tc.write_turning_circle_results(result, tmp_path, ("csv", "json"), ())
    assert {p.name: p.read_bytes() for p in tmp_path.iterdir()} == prior


def test_turning_hard_link_collision_preserves_all_files(tmp_path):
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    metrics = tmp_path / "turning_circle_metrics.csv"
    manifest = tmp_path / "artifact_manifest.json"
    metrics.write_text("prior")
    manifest.hardlink_to(metrics)
    assert metrics.samefile(manifest) and metrics.resolve() != manifest.resolve()
    with pytest.raises(ValueError, match="collid"):
        tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    assert metrics.read_text() == manifest.read_text() == "prior"
    assert set(tmp_path.iterdir()) == {metrics, manifest}


@pytest.mark.parametrize("name", [
    "turning_circle_metrics.csv/manifest.json",
    "reports/manifest.json",
    r"reports\manifest.json",
])
def test_turning_sidecar_in_a_subdirectory_preserves_files(tmp_path, name):
    from digitalmodel.naval_architecture import turning_circle as tc

    raw = tc.load_packaged_turning_circle_yaml().raw
    raw["outputs"]["sidecars"]["artifact_manifest"] = name
    result = tc.run_turning_circle_sweep(tc.validate_turning_circle_input(raw))
    prior = [tmp_path / f"turning_circle_{key}.csv" for key in ("time_history", "metrics")]
    for path in prior:
        path.write_bytes(b"prior")
    with pytest.raises(ValueError, match="file name"):
        tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    assert [path.read_bytes() for path in prior] == [b"prior", b"prior"]
    assert set(tmp_path.iterdir()) == set(prior)


@pytest.mark.parametrize("name", [
    "turning_circle_metrics.csv.",
    "turning_circle_metrics.csv ",
    "TURNING_CIRCLE_METRICS.CSV",
    "turning_circle_metrics.csv::$DATA",
    ".",
    "nested./manifest.json",
    "nested /manifest.json",
    r"nested.\manifest.json",
])
def test_turning_windows_alias_refused_in_empty_directory(tmp_path, name):
    from digitalmodel.naval_architecture import turning_circle as tc

    raw = tc.load_packaged_turning_circle_yaml().raw
    raw["outputs"]["sidecars"]["artifact_manifest"] = name
    result = tc.run_turning_circle_sweep(tc.validate_turning_circle_input(raw))
    with pytest.raises(ValueError):
        tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize(("table", "field", "formats"), [
    ("time_history", "case_id", ("csv",)),
    ("metrics", "case_id", ("csv",)),
    ("metrics", "metric_status", ("csv",)),
    (None, "provenance", ("csv",)),
    (None, "provenance", ("csv", "json")),
    (None, "metadata", ("csv", "json")),
    (None, "cases", ("csv", "json")),
])
def test_incomplete_turning_sweep_preserves_files(tmp_path, table, field, formats):
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    if table:
        for row in result[table]:
            row.pop(field)
    else:
        result.pop(field)
    prior = {
        "turning_circle_time_history.csv": b"prior history",
        "turning_circle_metrics.csv": b"prior metrics",
    }
    for name, content in prior.items():
        (tmp_path / name).write_bytes(content)
    with pytest.raises(ValueError, match=field):
        tc.write_turning_circle_results(result, tmp_path, formats, ())
    assert {path.name: path.read_bytes() for path in tmp_path.iterdir()} == prior


@pytest.mark.parametrize(("table", "field"), [
    ("time_history", "case_id"), ("metrics", "case_id"), ("metrics", "metric_status"),
])
def test_turning_text_fields_checked_through_last_row(tmp_path, table, field):
    import numpy as np
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    invalid = ["  ", None, True, np.bool_(True), np.ma.masked, np.nan, 1j,
               np.datetime64("2020-01-01"), np.timedelta64(1, "s"), np.int32(1)]
    if field == "metric_status":
        invalid.append("unknown")
    for value in invalid:
        result[table][-1][field] = value
        with pytest.raises(ValueError, match=field):
            tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    assert not list(tmp_path.iterdir())


def test_turning_invalid_json_preserves_csv(tmp_path):
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    result["cases"][-1]["duration_s"] = math.nan
    metrics = tmp_path / "turning_circle_metrics.csv"
    metrics.write_bytes(b"prior")
    with pytest.raises(ValueError):
        tc.write_turning_circle_results(result, tmp_path, ("csv", "json"), ())
    assert list(tmp_path.iterdir()) == [metrics]
    assert metrics.read_bytes() == b"prior"


def test_invalid_turning_case_measurements_preserve_csv(tmp_path):
    import numpy as np
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    metrics = tmp_path / "turning_circle_metrics.csv"
    metrics.write_bytes(b"prior")
    case = result["cases"][-1]
    for record, field in ((case, "duration_s"), (case["nomoto"], "T_s")):
        original = record[field]
        for value in (True, np.bool_(False), None, np.nan, np.ma.masked, 1j,
                      np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "bad"):
            record[field] = value
            with pytest.raises((TypeError, ValueError), match=field):
                tc.write_turning_circle_results(result, tmp_path, ("csv", "json"), ())
        record[field] = original
    assert list(tmp_path.iterdir()) == [metrics]
    assert metrics.read_bytes() == b"prior"


def test_turning_json_accepts_numpy_measurements_and_csv_needs_no_json_keys(tmp_path):
    import numpy as np
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    result["metrics"][0]["speed_kn"] = np.int32(10)
    manifest = tc.write_turning_circle_results(result, tmp_path, ("csv", "json"), ())
    payload = json.loads(manifest["tables"]["json"].read_text())
    assert payload["metrics"][0]["speed_kn"] == 10
    assert payload["artifacts"] == json.loads(manifest["sidecars"]["artifact_manifest"].read_text())
    result.pop("cases")
    result.pop("metadata")
    csv_only = tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    assert csv_only["tables"]["metrics_csv"].is_file()


@pytest.mark.parametrize(("table", "field"), [("time_history", "x_m"), ("metrics", "speed_kn")])
def test_invalid_turning_column_is_refused_before_writing(tmp_path, table, field):
    import numpy as np
    from digitalmodel.naval_architecture import turning_circle as tc

    result = tc.run_turning_circle_sweep(tc.load_packaged_turning_circle_yaml())
    for value in (np.nan, np.inf, np.ma.masked, True, np.bool_(False), None, 1j,
                  np.datetime64("2020-01-01"), np.timedelta64(1, "s"), "bad"):
        result[table][0][field] = value
        with pytest.raises(ValueError, match=field):
            tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    for row in result[table]:
        row.pop(field)
    with pytest.raises(ValueError, match=field):
        tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    assert not list(tmp_path.iterdir())


def test_turning_writer_accepts_only_complete_missing_crossings(tmp_path):
    from digitalmodel.naval_architecture import turning_circle as tc

    raw = tc.load_packaged_turning_circle_yaml().raw
    raw["simulation"]["duration_s"] = 5
    result = tc.run_turning_circle_sweep(tc.validate_turning_circle_input(raw))
    assert result["metrics"][0]["advance_m"] is None
    result["metrics"][0]["advance_m"] = 1
    with pytest.raises(ValueError, match="advance_transfer_time_s"):
        tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    assert not list(tmp_path.iterdir())
    result["metrics"][0]["advance_m"] = None
    tc.write_turning_circle_results(result, tmp_path, ("csv",), ())
    assert (tmp_path / "turning_circle_metrics.csv").is_file()
