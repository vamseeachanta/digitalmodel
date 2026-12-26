"""Dynamics run evidence in the native worker record (#2520).

A synthetic model advances a fake wall clock by 20 s during RunSimulation and
reports simulation times -8 s to 32 s, so 40 s are simulated and the expected
ratio is 20 / 40 = 0.5 wall seconds per simulated second. No engineering value
or native qualification is asserted.
"""

from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex import parallel_runner as runner
from tests.solvers.orcaflex.qa_fixtures import control_fingerprint, make_qa

WALL_S = 20.0


def _run(tmp_path, monkeypatch, *, start=-8.0, current=32.0, stop=32.0):
    monkeypatch.setattr(runner.os, "cpu_count", lambda: 4)
    clock = [100.0]
    monkeypatch.setattr(runner.time, "perf_counter", lambda: clock[0])
    case = {"case_id": "dyn", "analysis": "dynamics"}

    class Adapter:
        def build(self, case, directory):
            directory.mkdir(parents=True)
            master = directory / "master.yml"
            master.write_text("synthetic: dynamics\n", encoding="utf-8")
            return master

        def extract(self, model, case):
            return {"synthetic": "read back"}

    class Model:
        def __init__(self, path, *, threadCount):
            self.threadCount = threadCount
            reopened = Path(path).suffix == ".sim"
            self.state = "stopped" if reopened else "reset"
            self.simulationTimeStatus = SimpleNamespace(StartTime=start, StopTime=stop, CurrentTime=current)

        def CalculateStatics(self):  # noqa: N802
            self.state = "static"

        def RunSimulation(self):  # noqa: N802
            clock[0] += WALL_S
            self.state = "stopped"

        def SaveSimulation(self, path):  # noqa: N802
            Path(path).write_bytes(b"synthetic end image")

    master = Adapter().build(case, tmp_path / "independent")
    fingerprint = control_fingerprint(master, case)
    qa = make_qa([case], tmp_path / "qa", {case["case_id"]: fingerprint})
    evidence = qa.validate(case, "test-version").qa_evidence_sha256
    api = SimpleNamespace(Model=Model, ModelState=SimpleNamespace(
        InStaticState="static", SimulationStopped="stopped", SimulationStoppedUnstable="unstable"))
    monkeypatch.setattr(runner, "_api", lambda *_: (api, "test-version"))
    monkeypatch.setattr(runner, "_adapter", lambda _: Adapter())
    return runner.run_one(case, adapter="unused:adapter", out_dir=str(tmp_path / "worker"), pin="test-pin",
                          expected_dll="test-version", admitted_input_sha256=fingerprint,
                          qa_evidence_sha256=evidence)


def test_dynamics_record_has_simulated_duration_ratio_and_end_image(tmp_path, monkeypatch):
    record = _run(tmp_path, monkeypatch)
    assert record["status"] == "ok", record["message"]
    assert record["pin"] == "test-pin" and record["orcaflex_dll"] == "test-version"
    assert record["simulated_s"] == 40.0
    assert record["wall_s_per_simulated_s"] == 0.5
    assert record["sim_sha256"]  # end-image digest of the saved simulation


def test_numpy_integer_times_are_accepted(tmp_path, monkeypatch):
    record = _run(tmp_path, monkeypatch, start=np.int32(-8), current=np.int32(32), stop=np.int32(32))
    assert record["status"] == "ok", record["message"]
    assert record["simulated_s"] == 40.0 and record["wall_s_per_simulated_s"] == 0.5


@pytest.mark.parametrize("field", ("start", "current"))
@pytest.mark.parametrize("value", (float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j, "32"))
def test_malformed_simulation_time_fails_the_case(tmp_path, monkeypatch, field, value):
    kwargs = {field: value}
    if field == "current":
        kwargs["stop"] = 0.0  # keep readback out of the way; the dynamics phase must refuse first
    record = _run(tmp_path, monkeypatch, **kwargs)
    assert record["status"] == "dynamics_failed" and record["retry"] is False
    assert record["phase"] == "dynamics"
    assert "simulated_s" not in record


def test_zero_simulated_duration_fails_the_case(tmp_path, monkeypatch):
    record = _run(tmp_path, monkeypatch, start=32.0, current=32.0)
    assert record["status"] == "dynamics_failed" and record["phase"] == "dynamics"
