"""Workflow inputs without effect, third part, group C (#5415, job PRO-107).

The open rows of docs/audits/unused-inputs-2026-12-20.csv for rudder-stock-torque,
hull-resistance and platform-stability are inputs the method does not read; each
is now named beside the result in ``inputs_not_used``. The other rows of the group
(yaw-moment and rudder-stock-torque chart flags, pile wall thickness, CAPEX water
depth, lifting-lug sling count, FFS row spacing of PIPE-02) are read and are
harmless in the example. Every test below fails on origin/main: there the result
carries no ``inputs_not_used`` key.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.engine import engine

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/workflows"


def _example(name: str) -> dict:
    return yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))


def _run(cfg: dict, tmp_path: Path) -> dict:
    return engine(cfg=copy.deepcopy(cfg), embed=True, root_folder=str(tmp_path),
                  log_to_file=False)


def _get(result: dict, path: tuple):
    for key in path:
        result = result[key]
    return result


# example folder, path to inputs_not_used in the result, inputs it must name
NOT_USED = [
    ("rudder-stock-torque",
     ("naval_arch", "rudder_stock_torque", "result", "metadata", "inputs_not_used"),
     {"vessel.length_between_perpendiculars_m", "vessel.beam_m", "vessel.draft_m",
      "vessel.design_speed_kn"}),
    ("hull-resistance",
     ("naval_arch", "hull_resistance", "result", "inputs_not_used"), {"hull.cm"}),
    ("platform-stability",
     ("naval_arch", "platform_stability", "result", "inputs_not_used"),
     {"vessel.waterplane_area_m2"}),
]


@pytest.mark.parametrize("name, path, expected", NOT_USED, ids=[row[0] for row in NOT_USED])
def test_inputs_without_effect_are_named_beside_the_result(name, path, expected, tmp_path):
    entries = _get(_run(_example(name), tmp_path), path)
    assert {entry["input"] for entry in entries} == expected
    assert all(entry["reason"].startswith("not used: ") for entry in entries)


def test_rudder_stock_torque_json_names_the_unused_vessel_inputs(tmp_path):
    _run(_example("rudder-stock-torque"), tmp_path)
    written = yaml.safe_load(
        (tmp_path / "results/rudder_stock_torque/rudder_stock_torque_sweep.json")
        .read_text(encoding="utf-8")
    )
    named = {entry["input"] for entry in written["metadata"]["inputs_not_used"]}
    assert "vessel.length_between_perpendiculars_m" in named


def test_hull_cm_without_supplied_cm_is_not_named(tmp_path):
    cfg = _example("hull-resistance")
    del cfg["naval_arch"]["hull_resistance"]["hull"]["cm"]
    result = _run(cfg, tmp_path)["naval_arch"]["hull_resistance"]["result"]
    assert result["inputs_not_used"] == []
