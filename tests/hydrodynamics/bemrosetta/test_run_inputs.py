"""BEMRosettaRunner.run refuses malformed inputs before launch (issue 3040).

``subprocess.run`` is replaced, so no BEMRosetta process starts.
"""

import datetime
import math
import subprocess
from pathlib import Path
from unittest.mock import patch

import numpy as np
import pytest

from digitalmodel.hydrodynamics.bemrosetta.core.runner import BEMRosettaRunner


def _runner() -> BEMRosettaRunner:
    runner = BEMRosettaRunner.__new__(BEMRosettaRunner)
    runner._executable_path = Path("/valid/BEMRosetta_cl")
    runner._version = None
    runner._searched_paths = []
    return runner


def _call(args=("--version",), **kwargs):
    done = subprocess.CompletedProcess(args=[], returncode=0, stdout="", stderr="")
    with patch.object(Path, "exists", return_value=True), patch(
        "subprocess.run", return_value=done
    ) as launch:
        _runner().run(list(args) if isinstance(args, tuple) else args, **kwargs)
    return launch


BAD_TIMEOUTS = [
    True, np.bool_(True), None, "300", math.nan, math.inf, -math.inf, 0, -1,
    0.0, -0.0, 1 + 0j, np.ma.masked, datetime.timedelta(seconds=300),
    datetime.datetime(2026, 1, 1), np.float64("nan"), np.int32(0),
]


@pytest.mark.parametrize("timeout", BAD_TIMEOUTS, ids=repr)
def test_bad_timeout_launches_nothing(timeout):
    with pytest.raises((TypeError, ValueError), match=r"BEMRosettaRunner\.run"):
        with patch("subprocess.run") as launch, patch.object(
            Path, "exists", return_value=True
        ):
            _runner().run(["--version"], timeout=timeout)
    launch.assert_not_called()


@pytest.mark.parametrize(
    "timeout, expected",
    [(300, 300.0), (np.int32(7), 7.0), (np.float64(0.5), 0.5),
     (0.1 + 0.2, 0.30000000000000004), (5e-324, 5e-324)],
    ids=repr,
)
def test_good_timeout_passed_as_float(timeout, expected):
    launch = _call(timeout=timeout)
    passed = launch.call_args.kwargs["timeout"]
    assert type(passed) is float and passed == expected


BAD_ARGS = [
    None, "--version", b"--version", ("--version",), ["--a\0b"], [True],
    [1], [None], [Path("input.lis")], [b"x"], [math.nan],
    [np.str_("x"), 2], np.array(["--version"]),
]


@pytest.mark.parametrize("args", BAD_ARGS, ids=repr)
def test_bad_args_launch_nothing(args):
    with pytest.raises((TypeError, ValueError), match=r"BEMRosettaRunner\.run"):
        with patch("subprocess.run") as launch, patch.object(
            Path, "exists", return_value=True
        ):
            _runner().run(args)
    launch.assert_not_called()


def test_args_first_last_and_empty_list_kept_in_order():
    # The runner launches str(Path), which uses the host separator ("\\" on Windows).
    exe = str(Path("/valid/BEMRosetta_cl"))
    launch = _call(args=["-i", "", "out.yml"])
    assert launch.call_args.args[0] == [exe, "-i", "", "out.yml"]
    launch = _call(args=[])
    assert launch.call_args.args[0] == [exe]


BAD_CWD = [True, np.bool_(False), 0, 1.5, math.nan, "", "a\0b", b"dir",
           datetime.timedelta(0), 1j, np.ma.masked]


@pytest.mark.parametrize("cwd", BAD_CWD, ids=repr)
def test_bad_cwd_launches_nothing(cwd):
    with pytest.raises((TypeError, ValueError), match=r"BEMRosettaRunner\.run"):
        with patch("subprocess.run") as launch, patch.object(
            Path, "exists", return_value=True
        ):
            _runner().run(["--version"], cwd=cwd)
    launch.assert_not_called()


@pytest.mark.parametrize("cwd", [None, "work", Path("work")], ids=repr)
def test_good_cwd_passed_through(cwd):
    launch = _call(cwd=cwd)
    assert launch.call_args.kwargs["cwd"] == cwd
