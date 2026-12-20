# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Offline smoke test for the FOWT watch-circle vs dynamic-cable workflow.

Dispatches the committed ``examples/workflows/fowt-mooring/input.yml`` through
the digitalmodel engine (basename ``fowt_mooring``) and asserts a sane result.
Closed-form / solver-free: no OrcaFlex licence required.
"""

import json
import logging
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.engine import engine

REPO_ROOT = Path(__file__).resolve().parents[2]
INPUT_YML = REPO_ROOT / "examples" / "workflows" / "fowt-mooring" / "input.yml"
SUMMARY_JSON = (
    Path("examples")
    / "workflows"
    / "fowt-mooring"
    / "results"
    / "fowt_mooring_summary.json"
)


def test_fowt_mooring_workflow_offline(tmp_path, monkeypatch):
    assert INPUT_YML.exists(), f"missing example input: {INPUT_YML}"

    page = tmp_path / "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n",
        encoding="utf-8",
    )
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))
    # Detach and close file streams before the engine replaces its handlers.
    for handler in list(logging.root.handlers):
        if isinstance(handler, logging.FileHandler):
            logging.root.removeHandler(handler)
            handler.close()
    # Run on a copy: the engine writes logs and results, and the registry tests
    # check in parallel that the committed examples do not change.
    input_path = tmp_path / INPUT_YML.relative_to(REPO_ROOT)
    input_path.parent.mkdir(parents=True)
    shutil.copy(INPUT_YML, input_path)
    monkeypatch.chdir(tmp_path)
    cfg = engine(inputfile=str(input_path))

    assert isinstance(cfg, dict)
    assert cfg["basename"] == "fowt_mooring"

    result = cfg["fowt_mooring"]["result"]
    assert len(result["citations"]) == 1
    assert result["citations"][0]["code_id"] == "DNV-ST-0359"
    # The cable rests on the bed at the 25 m offset. Hand check with a = H / w:
    # x = (L - s) + a acosh(1 + h / a), s = sqrt(h^2 + 2 a h), L = 320, h = 90.
    radius = result["governing_bend_radius_m"]
    suspended = math.sqrt(90.0**2 + 2.0 * radius * 90.0)
    span = (320.0 - suspended) + radius * math.acosh(1.0 + 90.0 / radius)
    assert span == pytest.approx(260.0 - 25.0, abs=5e-3)
    # 1.254 m is below the 4.5 m limit: the screen fails. The arc radius of
    # 136.554 m, which passed it before #4278 item 56, is reference only.
    assert result["passes"] is False
    assert radius == pytest.approx(1.254, abs=1e-3)
    assert result["arc_bend_radius_m"] == pytest.approx(136.554, abs=1e-2)
    assert result["mbr_limit_m"] == pytest.approx(4.5)
    assert result["margin_m"] == pytest.approx(-3.246, abs=1e-3)
    assert result["governing_offset_m"] == pytest.approx(25.0)
    # Watch-circle drift toward touchdown shrinks the chord below the still-water span.
    assert (
        result["governing_chord_m"]
        < cfg["fowt_mooring"]["cable"]["nominal_horizontal_span"]
    )
    assert result["mooring_type"] == "hybrid"
    assert result["floater_type"] == "semi"

    # Summary JSON written under the copied example.
    written = json.loads((tmp_path / SUMMARY_JSON).read_text())
    assert written["result"]["passes"] is False
