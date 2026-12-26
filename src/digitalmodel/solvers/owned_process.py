"""Run a native solver as an owned POSIX process group (slice 4 of #2096).

``subprocess.run(..., timeout=)`` kills only the direct child on expiry, so a
grandchild survives and keeps running. On POSIX ``run`` then only waits for the
child (CPython 3.7.5 and later, bpo-37424); only on Windows does its follow-up
``communicate()`` wait on a pipe that the grandchild holds open. ``run_owned``
starts the child in a new session and, on timeout or any other interruption,
sends SIGKILL to the whole process group before the leader is reaped, so the group
id cannot have been reused. A descendant that leaves the group (``setsid``) is not
contained. Windows needs a job object instead and is refused here.
"""

import os
import signal
import subprocess
from collections.abc import Mapping, Sequence

from digitalmodel.common.validate import positive


def _argv(argv: object) -> list[str]:
    if isinstance(argv, (str, bytes)) or not isinstance(argv, Sequence):
        raise TypeError(f"argv must be a list of strings, got {argv!r}")
    args = []
    for item in argv:
        if isinstance(item, os.PathLike):
            item = os.fspath(item)
        if not isinstance(item, str):
            raise TypeError(f"argv items must be strings, got {item!r}")
        if "\0" in item:
            raise ValueError(f"argv item contains a NUL character: {item!r}")
        args.append(item)
    if not args or not args[0]:
        raise ValueError("argv must name a program")
    return args


def _kill_group(pid: int) -> None:
    try:
        os.killpg(pid, signal.SIGKILL)
    except ProcessLookupError:
        pass


def run_owned(argv, timeout, *, cwd=None, env=None) -> subprocess.CompletedProcess:
    """Run ``argv`` with stdout and stderr merged as text; kill its group on timeout.

    ``argv``: non-empty sequence of ``str`` or path-like items, no NUL characters.
    ``timeout``: seconds, a finite real scalar greater than zero (``positive``).
    ``env``: a mapping or None. Inputs are refused (TypeError or ValueError) on
    every platform; valid inputs off POSIX raise NotImplementedError. Returns the CompletedProcess for any exit code;
    raises ``subprocess.TimeoutExpired`` (with the captured output) on timeout.
    """
    args = _argv(argv)
    seconds = positive("timeout", timeout)
    if env is not None and not isinstance(env, Mapping):
        raise TypeError(f"env must be a mapping or None, got {env!r}")
    if os.name != "posix":  # inputs are checked first, on every platform
        raise NotImplementedError("run_owned needs POSIX process groups")
    proc = subprocess.Popen(args, cwd=cwd, env=env, stdin=subprocess.DEVNULL,
                            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                            text=True, start_new_session=True)
    try:
        output, _ = proc.communicate(timeout=seconds)
    except subprocess.TimeoutExpired:
        _kill_group(proc.pid)  # leader not yet reaped
        output, _ = proc.communicate()
        raise subprocess.TimeoutExpired(args, seconds, output=output) from None
    except BaseException:
        _kill_group(proc.pid)
        proc.communicate()
        raise
    return subprocess.CompletedProcess(args, proc.returncode, output)
