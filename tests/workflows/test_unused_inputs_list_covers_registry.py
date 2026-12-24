"""Every offline registry workflow has rows in the unused-inputs list (#6532).

The nightly sweep (``test_unused_inputs_sweep_nightly.py``) is marked ``slow``,
so the PR fast gate leaves it out. ``ship-design-seasam`` (#5913) merged with no
rows in the list, and its silent inputs turned main red only after the merge.
This fast check fails in the PR instead: a new offline workflow must be swept
with ``scripts/audits/unused_inputs.py --workflow <id>`` and its rows recorded.
"""

from __future__ import annotations

import csv
from pathlib import Path

from digitalmodel.workflow_registry import load_registry

ROOT = Path(__file__).resolve().parents[2]
CSV = ROOT / "docs/audits/unused-inputs-2026-12-20.csv"


def _listed() -> dict[str, list[dict]]:
    with CSV.open(encoding="utf-8", newline="") as file:
        rows: dict[str, list[dict]] = {}
        for row in csv.DictReader(file):
            rows.setdefault(row["workflow"], []).append(row)
        return rows


def test_every_offline_registry_workflow_is_listed():
    listed = _listed()
    missing = [
        row["id"] for row in load_registry()["workflows"]
        if row.get("runtime", "offline") == "offline" and "invocation" not in row
        and row["id"] not in listed
    ]
    assert not missing, (
        f"offline registry workflows with no row in {CSV.relative_to(ROOT)}: {missing}. "
        "Run scripts/audits/unused_inputs.py --workflow <id> and record each row with its status."
    )


def test_silent_seasam_inputs_have_a_reason():
    """Each silent seasam row names why it is silent; a bare ``open`` is not enough."""
    rows = _listed()["ship-design-seasam"]
    silent = {r["input"]: r["status"] for r in rows
              if r["effect"] in {"accepted silently", "no effect"}}
    assert set(silent) == {
        "inputs.zz_misspelled_key", "fatigue_data.zz_misspelled_key", "Analysis.zz_misspelled_key",
        "inputs.files.locations.coordinate.flag", "inputs.files.locations.element.flag",
        "inputs.files.locations.element.settings.thickness",
        "inputs.files.locations.element.settings.wave_damage", "default.config.cfg_sensitivities",
    }
    for name, status in silent.items():
        assert status != "used" and ":" in status, (name, status)
