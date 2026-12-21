"""pytest plugin used by ``scripts/ci/full_suite.py``: collect one share of the files.

``FULL_SUITE_SHARD`` names a JSON file with two lists: ``files``, the test files
this process collects, and ``nightly_only``, the tests that get the ``slow``
marker. Without the variable the plugin does nothing.
"""

from __future__ import annotations

import json
import os
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]


def is_listed(nodeid: str, entries: frozenset[str]) -> bool:
    """True when the list names this test, its function, its class or its file."""
    name = nodeid.split("[", 1)[0]
    while True:
        if name in entries:
            return True
        if "::" not in name:
            return False
        name = name.rsplit("::", 1)[0]


class Shard:
    def __init__(self, files: list[str], nightly_only: list[str]) -> None:
        self.files = frozenset(files)
        self.nightly_only = frozenset(nightly_only)

    def pytest_ignore_collect(self, collection_path: Path, config: pytest.Config) -> bool | None:
        if collection_path.suffix != ".py":
            return None
        try:
            name = collection_path.relative_to(ROOT).as_posix()
        except ValueError:
            return None
        return None if name in self.files else True

    def pytest_itemcollected(self, item: pytest.Item) -> None:
        if is_listed(item.nodeid, self.nightly_only):
            item.add_marker(pytest.mark.slow)


def pytest_configure(config: pytest.Config) -> None:
    path = os.environ.get("FULL_SUITE_SHARD")
    if path:
        share = json.loads(Path(path).read_text(encoding="utf-8"))
        config.pluginmanager.register(Shard(share["files"], share["nightly_only"]), "full-suite-shard")
