"""ffs-metal-loss and api579-part9-crack-fad refuse a key they do not read (#5415).

Each accepted a misspelled key in its block (rows ``open`` in
docs/audits/unused-inputs-2026-12-20.csv). In ffs-metal-loss a misspelled
``row_spacing_in`` fell back to no stated pitch, and a misspelled
``repair_context.active_leak`` kept an ACCEPT verdict for a leaking line.
In the Part 9 intake a misspelled optional field (``flaw.ligament_mm``,
``geometry.inside_radius_mm``) was dropped without a message.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.asset_integrity.part9_inspection import FIELD_SPECS
from digitalmodel.common.block_keys import BLOCK_KEYS
from digitalmodel.engine import engine

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/workflows"

CASES = [("ffs-metal-loss", "ffs_assessment", "ffs"),
         ("api579-part9-crack-fad", "part9_inspection", "api579_part9_crack_fad"),
         ("api579-part9-crack-fad", "part9_report", "api579_part9_crack_fad")]


def _example(name: str) -> dict:
    return yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))


def _run(cfg: dict, tmp_path: Path) -> dict:
    cfg = copy.deepcopy(cfg)
    cfg.get("ffs_assessment", {}).pop("output_dir", None)
    cfg.get("ffs_assessment", {}).pop("report_date", None)
    cfg.get("part9_report", {}).pop("output_dir", None)
    return engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)


@pytest.mark.parametrize("name, block, basename", CASES)
def test_misspelled_key_is_refused_with_its_name(name, block, basename, tmp_path):
    cfg = _example(name)
    cfg[block]["zz_misspelled_key"] = 1.0
    with pytest.raises(ValueError, match=rf"{block}: unknown key\(s\) \['zz_misspelled_key'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("name, block, basename", CASES)
def test_example_still_runs(name, block, basename, tmp_path):
    assert _run(_example(name), tmp_path)[basename]["verdict"]


def test_misspelled_row_spacing_is_refused(tmp_path):
    cfg = _example("ffs-metal-loss")
    cfg["ffs_assessment"]["row_spacing"] = cfg["ffs_assessment"].pop("row_spacing_in")
    with pytest.raises(ValueError, match=r"ffs_assessment: unknown key\(s\) \['row_spacing'\]"):
        _run(cfg, tmp_path)


def test_declared_active_leak_turns_accept_into_repair(tmp_path):
    cfg = _example("ffs-metal-loss")
    cfg["ffs_assessment"]["grid"] = [[0.5] * 6] * 6  # no wall loss: ACCEPT
    assert _run(cfg, tmp_path)["ffs"]["verdict"] == "ACCEPT"
    cfg["ffs_assessment"]["repair_context"] = {"active_leak": True}
    assert _run(cfg, tmp_path)["ffs"]["verdict"] == "REPAIR"


def test_misspelled_active_leak_is_refused(tmp_path):
    # ``active_leek: true`` used to keep the ACCEPT verdict of a leaking line.
    cfg = _example("ffs-metal-loss")
    cfg["ffs_assessment"]["grid"] = [[0.5] * 6] * 6
    cfg["ffs_assessment"]["repair_context"] = {"active_leek": True}
    with pytest.raises(ValueError,
                       match=r"ffs_assessment\.repair_context: unknown key\(s\) \['active_leek'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("path", ["flaw.ligament_mm", "geometry.inside_radius_mm"])
def test_misspelled_nested_part9_field_is_refused(path, tmp_path):
    cfg = _example("api579-part9-crack-fad")
    group, field = path.split(".")
    cfg["part9_inspection"][group][field[:-3]] = 5.0  # drop the ``_mm`` unit suffix
    with pytest.raises(ValueError,
                       match=rf"part9_inspection\.{group}: unknown key\(s\) \['{field[:-3]}'\]"):
        _run(cfg, tmp_path)


def test_every_part9_intake_field_is_declared():
    spec = BLOCK_KEYS["api579_part9_crack_fad"]
    for path in FIELD_SPECS:
        node = spec
        for key in path.split("."):
            assert key in node, path
            node = node[key]


def test_growth_parameter_values_stay_free(tmp_path):
    # Named growth values are the caller's own names, not schema keys.
    cfg = _example("api579-part9-crack-fad")
    cfg["part9_inspection"]["growth"]["parameters"] = {
        "model": "synthetic", "basis": "synthetic", "units": "mm/cycle",
        "values": {"any_name": 1.0}}
    assert _run(cfg, tmp_path)["api579_part9_crack_fad"]["verdict"] == "NOT_EVALUATED"


@pytest.mark.parametrize("key", [1, True, None])
@pytest.mark.parametrize("name, block, basename", CASES)
def test_non_text_key_is_refused(name, block, basename, key, tmp_path):
    cfg = _example(name)
    cfg[block][key] = 1.0
    with pytest.raises(ValueError, match=rf"{block}: unknown key"):
        _run(cfg, tmp_path)
