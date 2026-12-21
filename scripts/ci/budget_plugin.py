"""Deselect exact IDs in ordinary PR groups only. Nightly pytest never loads this plugin."""
from pathlib import Path

import pytest


def pytest_addoption(parser):
    parser.addoption("--budget-marker", type=Path)
    parser.addoption("--budget-note", type=Path)


@pytest.hookimpl(trylast=True)
def pytest_collection_modifyitems(config, items):
    marker = config.getoption("budget_marker")
    if marker is None:
        return
    reasons = {}
    reason = ""
    for line in marker.read_text(encoding="utf-8").splitlines():
        if line.startswith("# "):
            reason = line[2:]
        elif line:
            reasons[line] = reason
            reason = ""
    # Run after the existing solver and slow filters. A prefix match would also
    # discard unlisted parameters or similarly named tests in the same file.
    kept, moved = [], []
    for item in items:
        defer = item.nodeid in reasons and item.get_closest_marker("security") is None
        (moved if defer else kept).append(item)
    if moved:
        config.hook.pytest_deselected(items=moved)
        items[:] = kept
        # Every xdist worker collects the same IDs. Only one writes the note.
        if getattr(config, "workerinput", {}).get("workerid", "gw0") == "gw0":
            config.getoption("budget_note").write_text(
                "".join(f"    {item.nodeid} ({reasons[item.nodeid]})\n" for item in moved),
                encoding="utf-8",
            )
