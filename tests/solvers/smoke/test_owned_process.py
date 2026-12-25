"""run_owned kills the whole process group on timeout (slice 4 of #2096)."""

import datetime
import os
import subprocess
import sys
import time
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers import owned_process
from digitalmodel.solvers.owned_process import run_owned

posix = pytest.mark.skipif(os.name != "posix", reason="POSIX process groups")

# The child starts a grandchild that sleeps and holds the shared stdout pipe.
PARENT = (
    "import subprocess, sys, time\n"
    "g = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(30)'])\n"
    "print(g.pid, flush=True)\n"
    "time.sleep(30)\n"
)


def _gone(pid: int, wait: float = 5.0) -> bool:
    end = time.monotonic() + wait
    while time.monotonic() < end:
        stat = Path(f"/proc/{pid}/stat")
        try:
            if not stat.exists() or stat.read_text(encoding="utf-8").split(")")[-1].split()[0] == "Z":
                return True
        except OSError:
            return True
        time.sleep(0.05)
    return False


@posix
def test_timeout_kills_child_and_grandchild():
    start = time.monotonic()
    with pytest.raises(subprocess.TimeoutExpired) as caught:
        run_owned([sys.executable, "-c", PARENT], 0.1 + 0.1 + 0.1 + 0.7)
    assert time.monotonic() - start < 10, "run_owned waited on the pipe the grandchild holds"
    printed = caught.value.output.split()
    assert printed, "the child printed no grandchild pid within the timeout"
    grandchild = int(printed[0])
    assert _gone(grandchild), "grandchild survived the timeout"


@posix
@pytest.mark.parametrize("timeout", [5, np.int32(5), np.float64(5.0)])
def test_completed_run_returns_merged_output(tmp_path, timeout):
    code = "import os, sys; print(os.getcwd(), flush=True); print(os.environ['OWNED'], file=sys.stderr)"
    result = run_owned([sys.executable, "-c", code], timeout, cwd=tmp_path,
                       env={**os.environ, "OWNED": "yes"})
    assert result.returncode == 0
    assert result.stdout.split() == [str(tmp_path), "yes"]


@posix
def test_non_zero_exit_is_returned_not_raised():
    assert run_owned([sys.executable, "-c", "raise SystemExit(3)"], 5).returncode == 3


@pytest.mark.parametrize("timeout", [0, -1, float("nan"), float("inf"), None, True, np.bool_(True),
                                     1 + 0j, "5", datetime.timedelta(seconds=5)])
@pytest.mark.parametrize("os_name", ["posix", "nt"])
def test_bad_timeout_refused(timeout, os_name, monkeypatch):
    monkeypatch.setattr(owned_process.os, "name", os_name)
    with pytest.raises((TypeError, ValueError)):
        run_owned([sys.executable, "-c", "pass"], timeout)


@pytest.mark.parametrize("argv", ["ccx -i vessel", [], ["ccx", 1], ["ccx", True], ["ccx", None],
                                  [""], ["ccx", "a\0b"], [b"ccx"], ("ccx", float("nan"))])
@pytest.mark.parametrize("os_name", ["posix", "nt"])
def test_bad_argv_refused(argv, os_name, monkeypatch):
    monkeypatch.setattr(owned_process.os, "name", os_name)
    with pytest.raises((TypeError, ValueError)):
        run_owned(argv, 5)


@pytest.mark.parametrize("env", [["OWNED=yes"], "OWNED=yes"])
@pytest.mark.parametrize("os_name", ["posix", "nt"])
def test_bad_env_refused(env, os_name, monkeypatch):
    monkeypatch.setattr(owned_process.os, "name", os_name)
    with pytest.raises(TypeError):
        run_owned([sys.executable, "-c", "pass"], 5, env=env)


def test_valid_inputs_off_posix_are_refused_before_launch(monkeypatch):
    monkeypatch.setattr(owned_process.os, "name", "nt")
    monkeypatch.setattr(owned_process.subprocess, "Popen", lambda *a, **k: pytest.fail("launched"))
    with pytest.raises(NotImplementedError):
        run_owned([sys.executable, "-c", "pass"], 5)


@posix
def test_calculix_nozzle_launch_is_owned(tmp_path, monkeypatch):
    from digitalmodel.solvers.calculix import nozzle

    calls = []

    def owned(argv, timeout, *, cwd=None, env=None):
        calls.append((argv, timeout, cwd, env["OMP_NUM_THREADS"]))
        raise subprocess.TimeoutExpired(argv, timeout, output="")

    monkeypatch.setattr(nozzle, "run_owned", owned, raising=False)
    monkeypatch.setattr(nozzle.subprocess, "run", lambda *a, **k: pytest.fail("unowned launch"))
    with pytest.raises(subprocess.TimeoutExpired):
        nozzle.run_deck(tmp_path / "case", ["*NODE"])
    assert calls == [(["ccx", "-i", "vessel"], 180, tmp_path / "case", "1")]
