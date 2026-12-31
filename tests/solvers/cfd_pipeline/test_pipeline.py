"""CFD pipeline config and staged orchestrator, no solvers (#6966)."""

import copy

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
