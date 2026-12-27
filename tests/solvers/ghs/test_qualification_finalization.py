# Regression checks for completion ordering and effective kill deadlines.
from types import SimpleNamespace
import ctypes as c
import pytest
from digitalmodel.solvers.ghs import qualification as q
from digitalmodel.solvers.ghs import _qualification_scenarios as s


def test_failed_marker_finalization_never_publishes_success(monkeypatch, tmp_path):
    class Attempt:
        def reserve(self): pass
        def stage(self, *args, **kwargs): pass
        def finish(self, *args, **kwargs): raise OSError("finalization failed")
    monkeypatch.setattr(q, "os", SimpleNamespace(name="nt"))
    monkeypatch.setattr(q.w, "kernel_api", lambda: SimpleNamespace(GetCurrentProcess=lambda: 1))
    monkeypatch.setattr(q.w, "member", lambda *args: False)
    monkeypatch.setattr(q, "runtime_identity", lambda: {})
    monkeypatch.setattr(q.storage, "Attempt", Attempt)
    monkeypatch.setattr(q, "run_scenario", lambda name, *args: {
        "name": name, "passed": True, "cleanup_confirmed": True})
    root = tmp_path / "observation"
    with pytest.raises(OSError, match="finalization failed"):
        q.qualify(root)
    assert (root / "private-observations.json").exists()
    assert not (root / "public-summary.json").exists()


def test_second_handle_rechecks_budget_before_effective_kill(monkeypatch):
    def duplicate(*args):
        c.cast(args[3], c.POINTER(s.w.HANDLE)).contents.value = 7
        return 1
    closed = []
    kernel = SimpleNamespace(GetCurrentProcess=lambda: 1, DuplicateHandle=duplicate)
    resources = SimpleNamespace(kernel=kernel, jobs=[])
    item = SimpleNamespace(job=5, started=100, close_job=lambda: None)
    monkeypatch.setattr(s, "terminated", lambda *args: (_ for _ in ()).throw(ValueError()))
    monkeypatch.setattr(s, "alive", lambda *args: None)
    monkeypatch.setattr(s.time, "monotonic", lambda: 111)
    monkeypatch.setattr(s.w, "close", lambda *args: closed.append(args[1]))
    with pytest.raises(ValueError, match="watchdog margin"):
        s.second_handle(resources, item, [2], [{"pid": 2}])
    assert resources.jobs == [7]
    assert closed == []


def test_pause_during_final_census(monkeypatch, tmp_path):
    clock = [1]
    closed = []
    item = SimpleNamespace(started=0, job=1, close_job=lambda: closed.append(True))
    resources = SimpleNamespace(kernel=None, start=lambda *_: item)

    def census(*args):
        clock[0] = 31
        return {1}

    monkeypatch.setattr(s, "time", SimpleNamespace(monotonic=lambda: clock[0]))
    monkeypatch.setattr(s, "parent_members", lambda *_: ({}, [1], [{"pid": 1}]))
    monkeypatch.setattr(s, "alive", lambda *_: None)
    monkeypatch.setattr(s, "observe_timeout", lambda *_: {})
    monkeypatch.setattr(s.w, "census", census)
    monkeypatch.setattr(s.w, "wait", lambda *_: True)
    with pytest.raises(ValueError, match="watchdog"):
        s.ordinary("timeout", tmp_path, resources)
    assert not closed


def test_signaled_after_deadline(monkeypatch):
    clock = [1]

    def delayed_wait(*args):
        clock[0] = 3.5
        return True

    monkeypatch.setattr(s, "time", SimpleNamespace(monotonic=lambda: clock[0]))
    monkeypatch.setattr(s.w, "wait", delayed_wait)
    with pytest.raises(ValueError, match="deadline"):
        s.terminated(None, [1])


def test_unarchived_log_survives(tmp_path):
    directory = tmp_path / "scenario"
    directory.mkdir()
    (directory / "child.json").write_text('{"role":"child"}')
    log = directory / "observations.log"
    log.write_text("evidence")
    q.preserve_failed_records(directory)
    assert log.read_text() == "evidence"


def test_waits_must_match_observations():
    observations = [dict(name=name, passed=True, cleanup_confirmed=True,
                         identities=[dict(pid=1, creation_time=2)], wait_signaled_count=1)
                    for name in s.SCENARIOS]
    private = dict(state="sentinel_containment_passed", scenarios=observations)
    assert q.public_summary(private)["state"] == "sentinel_containment_passed"
    for count, ids in [(0, []), (2, [dict(pid=1, creation_time=2)])]:
        observations[0].update(identities=ids, wait_signaled_count=count)
        assert q.public_summary(private)["state"] == "sentinel_containment_failed"


@pytest.mark.parametrize("invalid", [None, False])
def test_malformed_collection(invalid):
    summary = q.public_summary({"scenarios": invalid})
    assert summary["state"] == "sentinel_containment_failed"
    assert summary["scenarios"] == []
