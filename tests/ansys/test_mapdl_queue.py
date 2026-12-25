"""Batch MAPDL queue with a seat check and run receipts (digitalmodel #6786).

Offline: synthetic decks, a fake solver script and synthetic ``lmstat`` text.
"""
import json
import math
import os
import subprocess
import sys
import threading
import time
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.ansys.mapdl_queue import MapdlQueue, parse_free_seats
from digitalmodel.ansys.runner import ANSYSRunResult, ANSYSRunStatus
from tests.ansys.mapdl_log_fixture import NORMAL_END


def lmstat(free, issued=4):
    """Synthetic text in the FlexNet ``lmstat -f`` "Users of" layout (assumed)."""
    return lambda feature: (f"Users of {feature}:  (Total of {issued} licenses issued;"
                            f"  Total of {issued - free} licenses in use)\n")


def decks(tmp_path, n=3):
    out = []
    for i in range(n):
        deck = tmp_path / f"deck{i}.inp"
        deck.write_text(f"/PREP7\n! synthetic deck {i}\nFINISH\n", encoding="utf-8")
        out.append(deck)
    return out


class Tracker:
    def __init__(self, hold=0.05):
        self.lock, self.now, self.peak, self.calls, self.hold = threading.Lock(), 0, 0, [], hold

    def __call__(self, deck, job_dir, cores, wall_time_s):
        with self.lock:
            self.now += 1
            self.peak = max(self.peak, self.now)
            self.calls.append((deck.name, cores, wall_time_s))
        time.sleep(self.hold)
        with self.lock:
            self.now -= 1
        return ANSYSRunResult(status=ANSYSRunStatus.COMPLETED, output_dir=job_dir,
                              return_code=0, release="261")


def queue(tmp_path, ds, **kw):
    kw.setdefault("feature", "ansys")
    kw.setdefault("machine_role", "licensed-solve")
    kw.setdefault("poll_seconds", 0.01)
    return MapdlQueue(ds, output_dir=tmp_path / "out", **kw)


@pytest.mark.parametrize("free, peak", [(1, 1), (2, 2)])
def test_concurrency_never_exceeds_free_seats(tmp_path, free, peak):
    run = Tracker()
    result = queue(tmp_path, decks(tmp_path), lmstat=lmstat(free), run_job=run,
                   max_jobs=4).run()
    assert run.peak == peak
    assert [r["status"] for r in result.receipts] == ["completed"] * 3
    assert all(c == 4 for _, c, _ in run.calls)  # -np 4 per job


@pytest.mark.parametrize("text", [lmstat(0), lambda f: "garbled", lambda f: "",
                                  lambda f: "Users of ansys:  (Total of 1 license issued;"
                                            "  Total of 3 licenses in use)\n"])
def test_no_seat_or_unreadable_lmstat_never_launches(tmp_path, text):
    run = Tracker()
    result = queue(tmp_path, decks(tmp_path, 1), lmstat=text, run_job=run,
                   max_idle_checks=3).run()
    assert run.calls == [] and result.receipts == []
    assert result.queued == [str(decks(tmp_path, 1)[0])]
    assert result.seat_checks == 3


def test_lmstat_exception_is_unreadable(tmp_path):
    def boom(feature):
        raise OSError("lmutil missing")
    result = queue(tmp_path, decks(tmp_path, 1), lmstat=boom, run_job=Tracker(),
                   max_idle_checks=2).run()
    assert len(result.queued) == 1


def test_parse_free_seats():
    text = lmstat(3)("ansys")
    assert parse_free_seats(text, "ansys") == 3
    assert type(parse_free_seats(text, "ansys")) is int
    assert parse_free_seats(text, "other") is None
    assert parse_free_seats(text + text, "ansys") is None  # ambiguous
    assert parse_free_seats("Users of ansys:  (Uncounted, node-locked)", "ansys") is None
    for bad in (None, b"x", 1, True, np.float64(1.0)):
        with pytest.raises(TypeError):
            parse_free_seats(bad, "ansys")


@pytest.mark.parametrize("kw", [dict(wall_time_seconds=math.nan), dict(wall_time_seconds=None),
                                dict(wall_time_seconds=True), dict(wall_time_seconds=0),
                                dict(wall_time_seconds=np.float64("inf")), dict(cores=True),
                                dict(cores=0), dict(cores=2.0), dict(max_idle_checks=None),
                                dict(machine_role=""), dict(feature=None), dict(feature="a b")])
def test_boundary_refuses_bad_inputs(tmp_path, kw):
    with pytest.raises((TypeError, ValueError)):
        queue(tmp_path, decks(tmp_path, 1), lmstat=lmstat(1), run_job=Tracker(), **kw)


def test_numpy_scalars_accepted(tmp_path):
    q = queue(tmp_path, decks(tmp_path, 1), lmstat=lmstat(1), run_job=Tracker(),
              wall_time_seconds=np.float64(60.0), cores=np.int64(4))
    assert q.run().receipts[0]["cores"] == 4


def test_missing_deck_refused(tmp_path):
    with pytest.raises(FileNotFoundError):
        queue(tmp_path, [tmp_path / "absent.inp"], lmstat=lmstat(1), run_job=Tracker())


FAKE = r'''#!{py}
import sys, time
from pathlib import Path
args = sys.argv[1:]
out = Path(args[args.index("-o") + 1])
mode = Path(args[args.index("-i") + 1]).read_text(encoding="utf-8")
if "SLEEP" in mode:
    time.sleep(30)
out.write_text("synthetic log\n" + ("" if "NOEND" in mode else {end!r}), encoding="utf-8")
'''


@pytest.fixture
def solver(tmp_path):
    if os.name == "nt":
        pytest.skip("the shebang fake solver cannot be launched on Windows")
    exe = tmp_path / "bin" / "ansys261"
    exe.parent.mkdir()
    exe.write_text(FAKE.format(py=sys.executable, end=NORMAL_END), encoding="utf-8")
    exe.chmod(0o755)
    return exe


def _one(tmp_path, solver, body, **kw):
    deck = tmp_path / "job.inp"
    deck.write_text(body, encoding="utf-8")
    result = queue(tmp_path, [deck], lmstat=lmstat(1), executable_path=solver, **kw).run()
    return deck, result.receipts[0]


def test_wall_time_exceeded_fails_and_writes_receipt(tmp_path, solver):
    _, receipt = _one(tmp_path, solver, "SLEEP\n", wall_time_seconds=1)
    assert receipt["status"] == "failed" and receipt["failure_kind"] == "timeout"
    assert Path(receipt["receipt_path"]).is_file()


def test_zero_exit_without_completion_evidence_fails(tmp_path, solver):
    _, receipt = _one(tmp_path, solver, "NOEND\n")
    assert receipt["status"] == "failed"
    assert receipt["failure_kind"] == "no_normal_termination"


def test_receipt_fields_and_deck_hash(tmp_path, solver):
    import hashlib
    deck, receipt = _one(tmp_path, solver, "/PREP7\nFINISH\n")
    assert receipt["status"] == "completed"
    assert receipt["deck_sha256"] == hashlib.sha256(deck.read_bytes()).hexdigest()
    on_disk = json.loads(Path(receipt["receipt_path"]).read_text(encoding="utf-8"))
    assert set(on_disk) >= {"deck", "deck_sha256", "solver_version", "licence_feature",
                            "seat_check", "started_at", "ended_at", "wall_time_seconds",
                            "machine_role", "status", "cores"}
    assert on_disk["solver_version"] == "261" and on_disk["licence_feature"] == "ansys"
    assert on_disk["seat_check"]["free_seats"] == 1
    assert on_disk["wall_time_seconds"] >= 0
    text = json.dumps(on_disk)
    assert str(solver.parent) not in text and str(tmp_path) not in text  # no host paths


def test_deck_changed_during_run_fails(tmp_path):
    def mutate(deck, job_dir, cores, wall):
        deck.write_text("edited\n", encoding="utf-8")
        return ANSYSRunResult(status=ANSYSRunStatus.COMPLETED, output_dir=job_dir)
    result = queue(tmp_path, decks(tmp_path, 1), lmstat=lmstat(1), run_job=mutate).run()
    assert result.receipts[0]["status"] == "failed"
    assert result.receipts[0]["failure_kind"] == "deck_changed"


def test_max_jobs_defaults_to_one_seat(tmp_path):
    """Two free seats, default cap: one job at a time (one seat stays for people)."""
    run = Tracker()
    result = queue(tmp_path, decks(tmp_path), lmstat=lmstat(2), run_job=run).run()
    assert run.peak == 1
    assert [r["status"] for r in result.receipts] == ["completed"] * 3


@pytest.mark.parametrize("bad", [0, -1, True, 2.0, None, math.nan])
def test_max_jobs_refuses_bad_values(tmp_path, bad):
    with pytest.raises((TypeError, ValueError)):
        queue(tmp_path, decks(tmp_path, 1), lmstat=lmstat(1), run_job=Tracker(), max_jobs=bad)


def test_max_jobs_accepts_numpy_integer(tmp_path):
    run = Tracker()
    queue(tmp_path, decks(tmp_path), lmstat=lmstat(4), run_job=run,
          max_jobs=np.int64(2)).run()
    assert run.peak == 2


def test_deck_gone_at_launch_is_a_failed_receipt_and_the_queue_goes_on(tmp_path):
    """Review point 1: deck1 is deleted while deck0 runs, before deck1 gets its seat."""
    ds = decks(tmp_path)

    def solve(deck, job_dir, cores, wall):
        if deck.name == "deck0.inp":
            ds[1].unlink()
        return ANSYSRunResult(status=ANSYSRunStatus.COMPLETED, output_dir=job_dir)

    result = queue(tmp_path, ds, lmstat=lmstat(1), run_job=solve).run()
    by_deck = {r["deck"]: r for r in result.receipts}
    assert sorted(by_deck) == ["deck0.inp", "deck1.inp", "deck2.inp"]
    assert by_deck["deck0.inp"]["status"] == "completed"
    assert by_deck["deck2.inp"]["status"] == "completed"
    gone = by_deck["deck1.inp"]
    assert gone["status"] == "failed" and gone["failure_kind"] == "deck_unreadable"
    assert gone["deck_sha256"] is None and gone["wall_time_seconds"] is None
    on_disk = json.loads(Path(gone["receipt_path"]).read_text(encoding="utf-8"))
    assert on_disk["failure_kind"] == "deck_unreadable"
    assert result.queued == []


def test_unreadable_deck_at_launch_is_refused(tmp_path, monkeypatch):
    """A locked deck (PermissionError on open) is refused the same way."""
    import digitalmodel.ansys.mapdl_queue as mq
    real = mq._sha256

    def locked(path):
        if path.name == "deck0.inp":
            raise PermissionError("locked")
        return real(path)
    monkeypatch.setattr(mq, "_sha256", locked)
    result = queue(tmp_path, decks(tmp_path, 2), lmstat=lmstat(1), run_job=Tracker()).run()
    assert [(r["deck"], r["failure_kind"]) for r in result.receipts] == [
        ("deck0.inp", "deck_unreadable"), ("deck1.inp", None)]


def test_exception_leaving_the_loop_still_writes_running_jobs_receipts(tmp_path):
    """Review point 1: anything that escapes the loop must not drop a launched job."""
    class Stop(BaseException):
        pass
    calls = []

    def seats(feature):
        calls.append(feature)
        if len(calls) == 2:
            raise Stop()
        return lmstat(2)(feature)

    q = queue(tmp_path, decks(tmp_path), lmstat=seats, run_job=Tracker(hold=0.2))
    with pytest.raises(Stop):
        q.run()
    receipt = json.loads((tmp_path / "out" / "000-deck0" / "receipt.json").read_text("utf-8"))
    assert receipt["status"] == "completed"
    assert not (tmp_path / "out" / "001-deck1").exists()  # never launched


def test_custom_lmstat_error_reads_as_no_seat(tmp_path):
    def broken(feature):
        raise RuntimeError("licence tool crashed")
    result = queue(tmp_path, decks(tmp_path, 1), lmstat=broken, run_job=Tracker(),
                   max_idle_checks=2).run()
    assert result.receipts == [] and len(result.queued) == 1 and result.seat_checks == 2


def test_receipt_write_failure_does_not_abort_the_queue(tmp_path):
    """An OSError writing one receipt leaves it unrecorded (path None); the rest run."""
    def blocks_receipt(deck, job_dir, cores, wall):
        if deck.name == "deck0.inp":
            (job_dir / "receipt.json").unlink(missing_ok=True)
            (job_dir / "receipt.json").mkdir()  # os.replace onto a folder fails
        return ANSYSRunResult(status=ANSYSRunStatus.COMPLETED, output_dir=job_dir)
    result = queue(tmp_path, decks(tmp_path), lmstat=lmstat(1), run_job=blocks_receipt).run()
    assert [r["receipt_path"] is None for r in result.receipts] == [True, False, False]
    assert [r["status"] for r in result.receipts] == ["completed"] * 3


def test_rerun_replaces_old_completed_receipt_before_launch(tmp_path):
    """Review point 2: while the second run is solving, the folder must not say completed."""
    ds = decks(tmp_path, 1)
    first = queue(tmp_path, ds, lmstat=lmstat(1), run_job=Tracker()).run()
    assert first.receipts[0]["status"] == "completed"
    seen = []

    def look(deck, job_dir, cores, wall):
        seen.append(json.loads((job_dir / "receipt.json").read_text(encoding="utf-8")))
        return ANSYSRunResult(status=ANSYSRunStatus.COMPLETED, output_dir=job_dir)
    second = queue(tmp_path, ds, lmstat=lmstat(1), run_job=look).run()
    assert seen[0]["status"] == "running" and seen[0]["ended_at"] is None
    assert seen[0]["deck_sha256"] == first.receipts[0]["deck_sha256"]  # unchanged deck
    assert second.receipts[0]["status"] == "completed"


CHILD = r"""
import os, sys
from pathlib import Path
from digitalmodel.ansys.mapdl_queue import MapdlQueue
from digitalmodel.ansys.runner import ANSYSRunResult, ANSYSRunStatus
deck, out, mode = Path(sys.argv[1]), Path(sys.argv[2]), sys.argv[3]
def solve(deck, job_dir, cores, wall):
    (job_dir / "file.out").write_text(f"{mode} log\n", encoding="utf-8")
    if mode == "second":
        os._exit(9)  # the queue process dies mid-solve (time limit, sign-out)
    return ANSYSRunResult(status=ANSYSRunStatus.COMPLETED, output_dir=job_dir)
lm = lambda f: f"Users of {f}:  (Total of 1 license issued;  Total of 0 licenses in use)\n"
MapdlQueue([deck], output_dir=out, feature="ansys", machine_role="t", lmstat=lm,
           run_job=solve, poll_seconds=0.01).run()
"""


def test_killed_rerun_never_leaves_a_completed_receipt(tmp_path):
    """Review point 2, end to end: run 1 completes, run 2 is killed partway."""
    script = tmp_path / "child.py"
    script.write_text(CHILD, encoding="utf-8")
    deck = decks(tmp_path, 1)[0]
    out = tmp_path / "out"
    env = {**os.environ, "PYTHONPATH": os.pathsep.join(p for p in sys.path if p)}
    codes = [subprocess.run([sys.executable, str(script), str(deck), str(out), mode],
                            env=env, timeout=120).returncode for mode in ("first", "second")]
    assert codes == [0, 9]
    job_dir = out / "000-deck0"
    assert (job_dir / "file.out").read_text(encoding="utf-8") == "second log\n"
    receipt = json.loads((job_dir / "receipt.json").read_text(encoding="utf-8"))
    assert receipt["status"] == "running"  # not the first run's "completed"


def test_bare_string_decks_refused(tmp_path):
    deck = decks(tmp_path, 1)[0]
    with pytest.raises(TypeError, match="list of deck paths"):
        queue(tmp_path, str(deck), lmstat=lmstat(1), run_job=Tracker())


def test_parse_free_seats_input_nits():
    arabic = "Users of ansys:  (Total of \u0662 licenses issued;  Total of \u0660 licenses in use)"
    assert parse_free_seats(arabic, "ansys") is None  # ASCII digits only
    crlf = "Users of ansys:  (Total of 2 licenses issued;  Total of 0 licenses in use)\r\n"
    assert parse_free_seats(crlf, "ansys") == 2
    for bad in (math.nan, np.nan):
        with pytest.raises(TypeError):
            parse_free_seats(bad, "ansys")


def test_feature_with_leading_dash_refused(tmp_path):
    with pytest.raises(ValueError):
        queue(tmp_path, decks(tmp_path, 1), lmstat=lmstat(1), run_job=Tracker(), feature="-a")


def test_wall_time_stamped_in_worker_not_by_slow_seat_check(tmp_path):
    """A 0.05 s job must not read as the 0.5 s a slow lmstat call takes after it."""
    slow = {"n": 0}

    def seats(feature):
        slow["n"] += 1
        if slow["n"] > 1:
            time.sleep(0.5)
        return lmstat(4)(feature)
    result = queue(tmp_path, decks(tmp_path, 2), lmstat=seats,
                   run_job=Tracker(hold=0.05)).run()
    assert result.receipts[0]["wall_time_seconds"] < 0.4
