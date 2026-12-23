"""Independent check of the group C Deckhand MCP tools (benchmarks/mcp_independent_check/group_c).

Two channels per case. ``direct`` calls the digitalmodel (or worldenergydata) function the
tool is ported from; it is skipped when that package does not import. ``mcp`` replays the
captured live reply in ``group_c/capture``; no network call is made. A case with a confirmed
finding names its issue in ``known_gap`` for that channel and runs as a strict xfail, so a
fix turns it into a failure that asks for the mark to be removed.
"""

from __future__ import annotations

import importlib.util
import json
import sys
from pathlib import Path

import pytest

GROUP_C = Path(__file__).resolve().parents[2] / "benchmarks" / "mcp_independent_check" / "group_c"


def _load_runner():
    spec = importlib.util.spec_from_file_location("mcp_group_c_check", GROUP_C / "check_c.py")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


RUNNER = _load_runner()
MODULES = {tool: RUNNER.load(tool) for tool in RUNNER.TOOLS}


def _params(channel):
    for tool, module in MODULES.items():
        for case in module.CASES:
            if channel not in case.get("channels", ("mcp", "direct")):
                continue
            marks = []
            gap = case.get("known_gap", {}).get(channel)
            if gap:
                marks.append(pytest.mark.xfail(strict=True, reason=f"known gap {gap}"))
            yield pytest.param(tool, case, id=f"{tool}-{case['id']}", marks=marks)


def test_every_tool_has_six_cases_of_each_required_kind():
    for tool, module in MODULES.items():
        kinds = {c["kind"] for c in module.CASES}
        assert len(module.CASES) >= 6, tool
        assert {"typical", "limit", "unusual"} <= kinds, tool
        assert module.UNITS_AND_DEFAULTS, tool


@pytest.mark.parametrize(("tool", "case"), list(_params("mcp")))
def test_mcp_reply_matches_independent_value(tool, case):
    capture = json.loads((GROUP_C / "capture" / f"{tool}.json").read_text(encoding="utf-8"))
    item = capture["replies"][case["id"]]
    assert item["args"] == case["args"], "inputs changed: refresh the capture with --live"
    rows = RUNNER.mcp_rows(case, item)
    bad = [r for r in rows if r[-1] not in RUNNER.PASSING]
    assert not bad, bad


@pytest.mark.parametrize(("tool", "case"), list(_params("direct")))
def test_ported_function_matches_independent_value(tool, case):
    rows = RUNNER.direct_rows(MODULES[tool], case)
    if rows[0][0] == "import":
        pytest.skip(rows[0][2])
    bad = [r for r in rows if r[-1] not in RUNNER.PASSING]
    assert not bad, bad
