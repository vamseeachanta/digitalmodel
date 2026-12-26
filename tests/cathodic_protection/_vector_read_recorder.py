"""Pytest plugin: record which example ids a runner's tests read from ``VECTORS`` (#5896).

Loaded with ``-p _vector_read_recorder`` in a child pytest run by
``test_test_vectors._assert_runner_covers``. After collection it checks that the
runner module's ``VECTORS`` holds the YAML examples keyed by id (each value equal
to the YAML record of that id, and every enabled id present), then replaces it
with a mapping that logs keyed reads (``VECTORS[id]`` and ``VECTORS.get(id)``)
while the collected tests run. A read counts only when it succeeds and returns
the very object loaded at collection, still equal to an independent load of the
YAML record (#5896 review round 3). A read is also tied to the test that made it
(round 4): only reads made while a test function itself runs are held, and they
are kept only if that test's call phase passes (not skipped, failed or xfailed).
The credit window is the collected test function object itself, which the
plugin wraps for the length of the call (round 5), and any pytest hook call
suspends it, so reads made by
hook implementations (such as a conftest ``pytest_pyfunc_call``) or by fixtures
set up during the call (``request.getfixturevalue``) earn nothing. The window is
kept per thread, so only the thread running the test function earns credit, and a
read is credited to the id of the record it returned, not to the caller's key
(round 6). The window is also kept in the execution context, so an asyncio
task created outside the test function (in a fixture or hook) earns nothing even
when the test runs its loop (round 7). Credit also needs the thread's hook depth
to equal its depth on entry to the test function, so a fixture set up during the
call earns nothing even when it runs its read in a copy of the test's context,
such as an ``asyncio.Runner`` the test entered (round 8, #6252); the context check
still covers tasks that run after setup returns. Only the installed mapping itself earns
credit, so reads from a copy of it (``copy.copy``, ``copy.deepcopy``) earn
nothing (round 8). Reads in skip
conditions, fixtures, hooks and other code outside the test function are
ignored. Misses, writes, replacements, iteration and code that never runs are
not reads either. At session end the plugin writes
``{"error": ..., "reads": [...]}`` as JSON.

Environment: ``VECTOR_RECORDER_YAML`` (vector file), ``VECTOR_RECORDER_RUNNER``
(runner file), ``VECTOR_RECORDER_OUT`` (JSON output path).
"""

from __future__ import annotations

import contextvars
import functools
import json
import os
import threading
from collections.abc import Mapping
from pathlib import Path

import pytest
import yaml

_READS: set = set()  # ids read by test calls that passed
_PENDING: dict = {}  # nodeid -> ids read by that test's call, awaiting its report
_STATE: dict = {"error": None, "recorder": None}  # recorder: the installed mapping


class _Window(threading.local):
    """The credit window, kept per thread (round 6): only the thread running the test
    function earns credit, so a thread started by a fixture earns none."""

    def __init__(self):
        self.nodeid = None  # the test function now running on this thread
        self.depth = 0  # len(suspended) when that test function was entered
        self.suspended = []  # _CALLER tokens saved while a hook call runs on this thread


_WINDOW = _Window()
# The same nodeid, kept in the execution context (round 7). An asyncio task copies the
# context it was created in, so a task a fixture created during setup keeps None even
# when the test drives its loop. Hook calls set it to None, which suspends credit and
# also covers tasks created inside a hook (fixture setup during the call).
_CALLER: contextvars.ContextVar = contextvars.ContextVar("vector_read_caller", default=None)


_MISSING = object()


class _RecordingVectors(dict):
    """A dict that logs keys whose original YAML record is read by subscript or ``get``.

    ``originals`` maps each id to the object the runner loaded (checked at
    collection); ``reference`` is a separate load of the YAML. A lookup is credited
    only if it returns that same object and it still equals the reference record,
    so a miss, a replacement or an edited record earns no credit.
    """

    def __init__(self, vectors, reference):
        super().__init__(vectors)
        self._originals = dict(vectors)
        self._reference = reference

    def _credit(self, key, value) -> None:
        if self is not _STATE["recorder"]:
            return  # a copy of the mapping (copy.copy, copy.deepcopy) earns nothing (round 8)
        original = self._originals.get(key, _MISSING)
        nodeid = _WINDOW.nodeid
        # A hook call running inside the test (fixture setup) raises the depth (round 8).
        in_window = (nodeid is not None and len(_WINDOW.suspended) == _WINDOW.depth
                     and _CALLER.get() == nodeid)
        if in_window and value is original and value == self._reference.get(key, _MISSING):
            # Credit the id of the record found, not the caller's key: 1.0 finds the
            # record of id 1, and np.int32(1) that of 1 (round 6).
            _PENDING.setdefault(nodeid, set()).add(self._reference[key]["id"])

    def __getitem__(self, key):
        value = super().__getitem__(key)  # a KeyError leaves the key unrecorded
        self._credit(key, value)
        return value

    def get(self, key, default=None):
        value = super().get(key, _MISSING)
        if value is _MISSING:
            return default
        self._credit(key, value)
        return value


def _yaml_by_id() -> dict:
    data = yaml.safe_load(Path(os.environ["VECTOR_RECORDER_YAML"]).read_text(encoding="utf-8"))
    return {ex["id"]: ex for ex in data["worked_examples"]}


def pytest_collection_finish(session) -> None:
    runner = Path(os.environ["VECTOR_RECORDER_RUNNER"]).resolve()
    modules = {id(item.module): item.module for item in session.items
               if getattr(item, "module", None) is not None
               and Path(item.module.__file__).resolve() == runner}
    if not modules:
        return  # nothing collected; the caller reports that
    module = next(iter(modules.values()))
    vectors = getattr(module, "VECTORS", None)
    by_id = _yaml_by_id()
    if not isinstance(vectors, Mapping) or any(
            key not in by_id or vectors[key] != by_id[key] for key in vectors):
        _STATE["error"] = (f"{runner.name}: VECTORS is not the YAML-backed mapping "
                           "(each key an example id, each value that example's record)")
        return
    enabled = {k for k, ex in by_id.items() if ex.get("use_as_test", False)}
    absent = sorted(map(str, enabled - set(vectors)))
    if absent:
        _STATE["error"] = f"{runner.name}: VECTORS lacks enabled ids: {absent}"
        return
    _STATE["recorder"] = module.VECTORS = _RecordingVectors(vectors, _yaml_by_id())
    session.config.pluginmanager.add_hookcall_monitoring(_suspend, _resume)


@pytest.hookimpl(wrapper=True, tryfirst=True)
def pytest_pyfunc_call(pyfuncitem):
    """Hand the test call a wrapped test function; the wrapper is the credit window.

    The swap lasts only for this hook call, so skip conditions (evaluated in the
    function's own globals) and tracebacks still see the original function.
    """
    original = pyfuncitem.obj
    pyfuncitem.obj = _credit_window(pyfuncitem.nodeid, original)
    try:
        return (yield)
    finally:
        pyfuncitem.obj = original


def _credit_window(nodeid: str, function):
    """Wrap a test function so reads are held for ``nodeid`` only while it runs."""
    @functools.wraps(function)
    def run(*args, **kwargs):
        saved = _WINDOW.nodeid, _WINDOW.depth
        _WINDOW.nodeid, _WINDOW.depth = nodeid, len(_WINDOW.suspended)
        token = _CALLER.set(nodeid)
        try:
            return function(*args, **kwargs)
        finally:
            _CALLER.reset(token)
            _WINDOW.nodeid, _WINDOW.depth = saved
    return run


def _suspend(hook_name, hook_impls, kwargs) -> None:
    """Before any hook call: no credit inside it (hook implementations, fixture setup)."""
    _WINDOW.suspended.append(_CALLER.set(None))


def _resume(outcome, hook_name, hook_impls, kwargs) -> None:
    _CALLER.reset(_WINDOW.suspended.pop())


def pytest_runtest_logreport(report) -> None:
    """Keep a test's reads only if its call phase passed; an xpass does not count."""
    if report.when != "call":
        return
    reads = _PENDING.pop(report.nodeid, set())
    if report.passed and not hasattr(report, "wasxfail"):
        _READS.update(reads)


def pytest_sessionfinish(session, exitstatus) -> None:
    out = {"error": _STATE["error"], "reads": sorted(map(str, _READS))}
    Path(os.environ["VECTOR_RECORDER_OUT"]).write_text(json.dumps(out), encoding="utf-8")
