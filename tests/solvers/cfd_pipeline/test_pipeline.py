"""CFD pipeline config and staged orchestrator, no solvers (#6966)."""

import copy
import datetime as _dt

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.cfd_pipeline import load_config, run_pipeline

CONFIG = {
    "name": "demo",
    "stages": [
        {"name": "geometry", "inputs": {"length_m": 1.0}, "outputs": ["geom/body.step"],
         "checks": {"min_bytes": 1}},
        {"name": "mesh", "inputs": {"cell_size_m": 0.1}, "outputs": ["mesh/body.msh"],
         "checks": {"min_bytes": 1}},
        {"name": "solve", "inputs": {}, "outputs": ["case/forces.dat"],
         "checks": {"min_bytes": 1}},
        {"name": "post", "inputs": {}, "outputs": ["post/summary.yml"],
         "checks": {"min_bytes": 1}},
    ],
}


def _write(cfg, tmp_path, data=None):
    path = tmp_path / "pipeline.yml"
    path.write_text(yaml.safe_dump(data if data is not None else cfg))
    return path


def _fake(calls, empty=()):
    def make(name):
        def stage(spec, work_dir, upstream):
            calls.append(name)
            for rel in spec["outputs"]:
                out = work_dir / rel
                out.parent.mkdir(parents=True, exist_ok=True)
                out.write_text("" if name in empty else f"{name} output\n")
        return stage
    return {n: make(n) for n in ("geometry", "mesh", "solve", "post")}


def test_four_stage_chain_returns_artifacts_in_order(tmp_path):
    calls = []
    work = tmp_path / "work"
    result = run_pipeline(load_config(_write(CONFIG, tmp_path)), _fake(calls), work_dir=work)
    assert result.status == "completed"
    assert calls == ["geometry", "mesh", "solve", "post"]
    assert [(a.stage, a.path) for a in result.artifacts] == [
        ("geometry", work / "geom/body.step"),
        ("mesh", work / "mesh/body.msh"),
        ("solve", work / "case/forces.dat"),
        ("post", work / "post/summary.yml"),
    ]
    assert result.failed_stage is None


def test_empty_mesh_output_stops_the_run(tmp_path):
    calls = []
    work = tmp_path / "work"
    result = run_pipeline(
        load_config(_write(CONFIG, tmp_path)), _fake(calls, empty={"mesh"}), work_dir=work
    )
    assert result.status == "failed"
    assert calls == ["geometry", "mesh"]  # solve is never called
    assert result.failed_stage == "mesh"
    assert "mesh/body.msh" in result.reason and "bytes" in result.reason
    assert [a.stage for a in result.artifacts] == ["geometry"]
    assert result.to_record()["failed_stage"] == "mesh"


def test_stage_exception_stops_the_run_with_reason(tmp_path):
    calls = []
    stages = _fake(calls)

    def boom(spec, work_dir, upstream):
        calls.append("solve")
        raise RuntimeError("solver not found")

    stages["solve"] = boom
    result = run_pipeline(load_config(_write(CONFIG, tmp_path)), stages, work_dir=tmp_path / "w")
    assert result.status == "failed" and result.failed_stage == "solve"
    assert "solver not found" in result.reason
    assert calls == ["geometry", "mesh", "solve"]


def _mutated(fn):
    data = copy.deepcopy(CONFIG)
    fn(data)
    return data


@pytest.mark.parametrize(
    "data",
    [
        _mutated(lambda d: d.update(extra=1)),
        _mutated(lambda d: d["stages"][1].update(solver="gmsh")),
        _mutated(lambda d: d["stages"].pop(2)),
        _mutated(lambda d: d["stages"].reverse()),
        _mutated(lambda d: d["stages"][0].update(outputs=[])),
        _mutated(lambda d: d["stages"][0].update(outputs=["../escape.step"])),
        _mutated(lambda d: d["stages"][0].update(checks={"min_bytes": 0})),
    ],
    ids=["unknown-top-key", "unknown-stage-key", "missing-stage", "out-of-order",
         "no-outputs", "path-escape", "min-bytes-zero"],
)
def test_bad_config_is_refused_at_load(tmp_path, data):
    with pytest.raises(ValueError):
        load_config(_write(CONFIG, tmp_path, data))


def test_missing_stage_callable_is_refused_before_running(tmp_path):
    calls = []
    stages = _fake(calls)
    del stages["post"]
    with pytest.raises(ValueError):
        run_pipeline(load_config(_write(CONFIG, tmp_path)), stages, work_dir=tmp_path / "w")
    assert calls == []


# --- Follow-up to #6977 (after-merge read) ---------------------------------


def test_rerun_in_same_work_dir_fails_when_stage_writes_nothing(tmp_path):
    """A stale output from an earlier run must not pass as this run's output."""
    work = tmp_path / "work"
    cfg = load_config(_write(CONFIG, tmp_path))
    first = run_pipeline(cfg, _fake([]), work_dir=work)
    assert first.status == "completed"
    calls = []
    stages = _fake(calls)

    def silent_mesh(spec, work_dir, upstream):
        calls.append("mesh")  # returns without writing, as a skipping wrapper would

    stages["mesh"] = silent_mesh
    second = run_pipeline(cfg, stages, work_dir=work)
    assert second.status == "failed"
    assert second.failed_stage == "mesh"
    assert "mesh/body.msh" in second.reason and "not written" in second.reason
    assert calls == ["geometry", "mesh"]  # solve never runs on the old mesh
    assert [a.stage for a in second.artifacts] == ["geometry"]


def test_rerun_in_same_work_dir_passes_when_every_stage_rewrites(tmp_path):
    work = tmp_path / "work"
    cfg = load_config(_write(CONFIG, tmp_path))
    assert run_pipeline(cfg, _fake([]), work_dir=work).status == "completed"
    calls = []
    again = run_pipeline(cfg, _fake(calls), work_dir=work)
    assert again.status == "completed"
    assert calls == ["geometry", "mesh", "solve", "post"]
    assert len(again.artifacts) == 4


def test_rerun_passes_when_stage_replaces_output_with_same_bytes(tmp_path):
    """Writing a new file and renaming it over the old one counts as written."""
    work = tmp_path / "work"
    cfg = load_config(_write(CONFIG, tmp_path))
    assert run_pipeline(cfg, _fake([]), work_dir=work).status == "completed"
    stages = _fake([])

    def atomic_mesh(spec, work_dir, upstream):
        target = work_dir / spec["outputs"][0]
        tmp = target.with_suffix(".tmp")
        tmp.write_text("mesh output\n")  # same bytes as the first run
        tmp.replace(target)

    stages["mesh"] = atomic_mesh
    assert run_pipeline(cfg, stages, work_dir=work).status == "completed"


@pytest.mark.parametrize("rel", ["..\\x.step", "C:x.step", "C:\\x.step", "a\\..\\..\\x"])
def test_windows_escaping_output_path_is_refused(tmp_path, rel):
    data = _mutated(lambda d: d["stages"][0].update(outputs=[rel]))
    with pytest.raises(ValueError, match="inside work_dir"):
        load_config(_write(CONFIG, tmp_path, data))


def test_output_through_symlink_out_of_work_dir_fails(tmp_path):
    outside = tmp_path / "outside"
    outside.mkdir()
    stages = _fake([])

    def linking_geometry(spec, work_dir, upstream):
        (work_dir / "geom").symlink_to(outside, target_is_directory=True)
        (outside / "body.step").write_text("geometry\n")

    stages["geometry"] = linking_geometry
    result = run_pipeline(CONFIG, stages, work_dir=tmp_path / "work")
    assert result.status == "failed" and result.failed_stage == "geometry"
    assert "outside work_dir" in result.reason


_BAD_NAMES = [None, float("nan"), _dt.date(2026, 12, 25), 1, True, "", "  ", np.bool_(True)]


@pytest.mark.parametrize("name", _BAD_NAMES, ids=repr)
def test_bad_pipeline_name_is_refused(tmp_path, name):
    data = _mutated(lambda d: d.update(name=name))
    with pytest.raises(ValueError, match="name"):
        run_pipeline(data, _fake([]), work_dir=tmp_path / "w")


_BAD_MIN_BYTES = [
    float("nan"), float("inf"), None, 1.0, 1.5, True, np.bool_(True), np.float64(1.0),
    np.timedelta64(1, "s"), np.datetime64("2026-12-25"), _dt.timedelta(seconds=1),
    _dt.date(2026, 12, 25), 1 + 0j, np.complex128(1), "1", "1 byte",
    np.ma.masked, np.ma.array([1], mask=[True])[0], np.array(1), 0, -1, np.int64(0),
]


@pytest.mark.parametrize("value", _BAD_MIN_BYTES, ids=repr)
def test_bad_min_bytes_is_refused(tmp_path, value):
    data = _mutated(lambda d: d["stages"][1]["checks"].update(min_bytes=value))
    with pytest.raises(ValueError, match="min_bytes"):
        run_pipeline(data, _fake([]), work_dir=tmp_path / "w")


@pytest.mark.parametrize("value", [np.int64(5), np.int32(5), np.uint8(5), 5])
def test_numpy_integer_min_bytes_is_accepted(tmp_path, value):
    data = _mutated(lambda d: d["stages"][1]["checks"].update(min_bytes=value))
    cfg = run_pipeline(data, _fake([]), work_dir=tmp_path / "w")
    assert cfg.status == "completed"  # "mesh output\n" is 12 bytes >= 5


def test_min_bytes_boundary_uses_integer_value(tmp_path):
    # "mesh output\n" is 12 bytes: min_bytes 12 passes, 13 fails.
    ok = _mutated(lambda d: d["stages"][1]["checks"].update(min_bytes=np.int64(12)))
    assert run_pipeline(ok, _fake([]), work_dir=tmp_path / "a").status == "completed"
    bad = _mutated(lambda d: d["stages"][1]["checks"].update(min_bytes=np.int64(13)))
    res = run_pipeline(bad, _fake([]), work_dir=tmp_path / "b")
    assert res.failed_stage == "mesh" and "12 bytes, below min_bytes 13" in res.reason


@pytest.mark.parametrize("stages", [None, [], "geometry"], ids=repr)
def test_stages_not_a_mapping_is_refused(tmp_path, stages):
    with pytest.raises(ValueError, match="stages"):
        run_pipeline(CONFIG, stages, work_dir=tmp_path / "w")


_BAD_WORK_DIRS = [None, "", "   ", float("nan"), 1, True, _dt.date(2026, 12, 25), b"w"]


@pytest.mark.parametrize("work_dir", _BAD_WORK_DIRS, ids=repr)
def test_bad_work_dir_is_refused(tmp_path, monkeypatch, work_dir):
    monkeypatch.chdir(tmp_path)  # a blank work_dir must not run in the cwd
    with pytest.raises(ValueError, match="work_dir"):
        run_pipeline(CONFIG, _fake([]), work_dir=work_dir)
    assert list(tmp_path.iterdir()) == []


def test_missing_checks_column_is_refused(tmp_path):
    data = _mutated(lambda d: [s.pop("checks") for s in d["stages"]])
    with pytest.raises(ValueError, match="checks"):
        load_config(_write(CONFIG, tmp_path, data))
