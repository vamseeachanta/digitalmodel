"""api579-pitting-screen and api579-dent-screen refuse a key they do not read (#5415).

Each accepted a misspelled key in its block (rows ``open`` in
docs/audits/unused-inputs-2026-12-20.csv). A misspelled optional input fell
back to its default silently: ``fca_in`` to 0.0 (no future corrosion
allowance) and ``rsf_a`` to 0.9 in the pitting screen, and a tighter
``plain_dent_depth_limit`` to the engine limit in the dent screen.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.engine import engine

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/workflows"

CASES = [("api579-pitting-screen", "pitting_assessment"),
         ("api579-dent-screen", "dent_assessment")]


def _example(name: str) -> dict:
    return yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))


def _run(cfg: dict, tmp_path: Path) -> dict:
    cfg = copy.deepcopy(cfg)
    for block in ("pitting_assessment", "dent_assessment"):
        if block in cfg:
            cfg[block].pop("output_dir", None)
    return engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)


@pytest.mark.parametrize("name, block", CASES)
def test_misspelled_key_is_refused_with_its_name(name, block, tmp_path):
    cfg = _example(name)
    cfg[block]["zz_misspelled_key"] = 1.0
    with pytest.raises(ValueError, match=rf"{block}: unknown key\(s\) \['zz_misspelled_key'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("name, block", CASES)
def test_example_still_runs(name, block, tmp_path):
    assert _run(_example(name), tmp_path)[name.replace("-", "_")]["decision"]["verdict"]


def test_misspelled_fca_no_longer_falls_back_to_zero(tmp_path):
    # ``fca_in`` misspelled as ``fca`` used to run with no corrosion allowance.
    cfg = _example("api579-pitting-screen")
    cfg["pitting_assessment"].pop("fca_in")
    cfg["pitting_assessment"]["fca"] = 0.05
    with pytest.raises(ValueError, match=r"pitting_assessment: unknown key\(s\) \['fca'\]"):
        _run(cfg, tmp_path)


def test_misspelled_rsfa_no_longer_falls_back_to_default(tmp_path):
    cfg = _example("api579-pitting-screen")
    cfg["pitting_assessment"]["rsfa"] = 0.95
    with pytest.raises(ValueError, match=r"pitting_assessment: unknown key\(s\) \['rsfa'\]"):
        _run(cfg, tmp_path)


def test_misspelled_dent_limit_is_not_dropped(tmp_path):
    cfg = _example("api579-dent-screen")
    cfg["dent_assessment"]["plain_dent_depth_limt"] = 0.02
    with pytest.raises(ValueError, match=r"dent_assessment: unknown key\(s\) \['plain_dent_depth_limt'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("key", [1, True, None])
@pytest.mark.parametrize("name, block", CASES)
def test_non_text_key_is_refused(name, block, key, tmp_path):
    cfg = _example(name)
    cfg[block][key] = 1.0
    with pytest.raises(ValueError, match=rf"{block}: unknown key"):
        _run(cfg, tmp_path)


def test_declared_rsf_a_is_still_read(tmp_path):
    # A declared key passes the key check and reaches the result.
    cfg = _example("api579-pitting-screen")
    cfg["pitting_assessment"]["rsf_a"] = 0.95
    out = _run(cfg, tmp_path)["api579_pitting_screen"]
    assert "RSFa=0.95" in out["decision"]["governing_criterion"]


def test_declared_fca_in_is_still_read(tmp_path):
    cfg = _example("api579-pitting-screen")
    base = _run(cfg, tmp_path)["api579_pitting_screen"]["decision"]["governing_criterion"]
    cfg["pitting_assessment"]["fca_in"] = 0.05
    with_fca = _run(cfg, tmp_path)["api579_pitting_screen"]["decision"]["governing_criterion"]
    assert with_fca != base


@pytest.mark.parametrize("key", ["rt_min", "pit_threshold_fraction"])
def test_declared_pitting_keys_reach_the_router_checks(key, tmp_path):
    cfg = _example("api579-pitting-screen")
    cfg["pitting_assessment"][key] = 1.5  # above 1: the router refuses it
    with pytest.raises(ValueError, match=r"must be in \(0, 1\]|fixed at the existing default"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("key", ["plain_dent_depth_limit", "weld_dent_depth_limit",
                                 "strain_limit"])
def test_declared_dent_limits_are_still_read(key, tmp_path):
    cfg = _example("api579-dent-screen")
    cfg["dent_assessment"][key] = 1e9  # above the engine limit: the router refuses it
    with pytest.raises(ValueError, match=rf"{key} cannot relax"):
        _run(cfg, tmp_path)
