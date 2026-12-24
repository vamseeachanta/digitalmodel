"""Batch MAPDL queue with a seat check and run receipts (digitalmodel #6786).

Offline: synthetic decks, a fake solver script and synthetic ``lmstat`` text.
"""
import json
import math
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
    result = queue(tmp_path, decks(tmp_path), lmstat=lmstat(free), run_job=run).run()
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
