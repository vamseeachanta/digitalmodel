"""Pytest plugin: record which example ids a runner's tests read from ``VECTORS`` (#5896).

Loaded with ``-p _vector_read_recorder`` in a child pytest run by
``test_test_vectors._assert_runner_covers``. After collection it checks that the
runner module's ``VECTORS`` holds the YAML examples keyed by id (each value equal
to the YAML record of that id), then replaces it with a mapping that logs keyed
reads (``VECTORS[id]`` and ``VECTORS.get(id)``) while the collected tests run.
Writes, iteration and code that never runs are not reads. At session end the
plugin writes ``{"error": ..., "reads": [...]}`` as JSON.

Environment: ``VECTOR_RECORDER_YAML`` (vector file), ``VECTOR_RECORDER_RUNNER``
(runner file), ``VECTOR_RECORDER_OUT`` (JSON output path).
"""

from __future__ import annotations

import json
import os
from collections.abc import Mapping
from pathlib import Path

import yaml

_READS: set = set()
_STATE: dict = {"error": None}


class _RecordingVectors(dict):
    """A dict that logs every key read by subscript or ``get``."""

    def __getitem__(self, key):
        _READS.add(key)
        return super().__getitem__(key)

    def get(self, key, default=None):
        _READS.add(key)
        return super().get(key, default)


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
    module.VECTORS = _RecordingVectors(vectors)


def pytest_sessionfinish(session, exitstatus) -> None:
    out = {"error": _STATE["error"], "reads": sorted(map(str, _READS))}
    Path(os.environ["VECTOR_RECORDER_OUT"]).write_text(json.dumps(out), encoding="utf-8")
