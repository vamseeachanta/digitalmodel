"""An engine run does not borrow omitted rope model values from the base config (#2744 item 2)."""

from __future__ import annotations

import copy
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
MODULE = "synthetic_rope_mooring_fatigue"
BASE = ROOT / f"src/digitalmodel/base_configs/modules/{MODULE}/{MODULE}.yml"
EXAMPLE = ROOT / "examples/workflows/synthetic-rope-mooring-fatigue/input.yml"


def _example():
    return yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))


def _run(cfg, tmp_path):
    # The input-file path is the one that merges the base config (engine -> configure).
    from digitalmodel.engine import engine

    cfg = copy.deepcopy(cfg)
    cfg[MODULE]["output_dir"] = str(tmp_path / "results")
    input_path = tmp_path / "input.yml"
    input_path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return engine(inputfile=str(input_path))


@pytest.mark.parametrize(
    ("path", "field"),
    [
        (("dff",), "dff"),
        (("design_life_years",), "design_life_years"),
        (("creep_safety_factor",), "creep_safety_factor"),
        (("creep",), "creep.reference_life_years"),
        (("creep", "load_ratio_ref"), "creep.load_ratio_ref"),
        (("tn_curve", "slope"), "tn_curve.slope"),
        (("tn_curve", "mean_load_knockdown"), "tn_curve.mean_load_knockdown"),
        (("min_tension",), "min_tension.min_ratio_allow"),
    ],
)
def test_omitted_model_input_is_refused_on_the_engine_path(tmp_path, path, field):
    cfg = _example()
    parent = cfg[MODULE]
    for key in path[:-1]:
        parent = parent[key]
    del parent[path[-1]]
    with pytest.raises(ValueError, match=re.escape(f"{MODULE} {field} is required")):
        _run(cfg, tmp_path)


def test_base_config_holds_no_model_values():
    block = yaml.safe_load(BASE.read_text(encoding="utf-8"))[MODULE]
    assert set(block) <= {"output_dir", "lines"}
    assert block.get("lines", []) == []


def test_complete_example_still_runs_with_its_own_values(tmp_path):
    # Hand values from the example input (polyester-02): creep life
    # 100 x 10**((0.30 - 9900/18000) x 6.0) = 100 x 10**-1.5 = 3.1623 yr;
    # creep margin 3.1623 / (25 x 3.0) = 0.042164, so the run fails on creep.
    result = _run(_example(), tmp_path)[MODULE]
    line = {item["line_id"]: item for item in result["lines"]}["polyester-02"]
    assert line["creep_margin"] == pytest.approx(100 * 10**-1.5 / 75, rel=1e-12)
    assert result["screening_status"] == "fail"


def test_example_line_one_matches_the_hand_calculation(tmp_path):
    """#2744 items 7 and 8 (gate G2): polyester-01 damage and margins, relative error <= 1e-12.

    N = aD * R**-m with aD 0.259, m 13.46 (example input; DNV-OS-E301 Ch.2 Sec.2
    Table F3), R = range / MBL, MBL 18,000 kN, knockdown 0:
    D = 6e5 x 0.05**13.46 / 0.259 + 2.5e5 x 0.10**13.46 / 0.259 + 6e4 x 0.15**13.46 / 0.259
      = 1.9173e-6; life = 25 / D = 1.3039e7 yr; fatigue margin = life / (25 x 60) = 8,692.8.
    Creep: 100 x 10**((0.30 - 3600/18000) x 6.0) = 398.11 yr; margin 398.11 / 75 = 5.3081.
    Compression: (1500/18000) / 0.05 = 1.6667.
    """
    bins = [(900.0, 600000), (1800.0, 250000), (2700.0, 60000)]
    damage = sum(n * (rng / 18000.0) ** 13.46 / 0.259 for rng, n in bins)
    result = _run(_example(), tmp_path)[MODULE]
    line = {item["line_id"]: item for item in result["lines"]}["polyester-01"]
    assert damage == pytest.approx(1.9173e-6, rel=1e-4)
    assert line["total_damage"] == pytest.approx(damage, rel=1e-12, abs=0.0)
    assert line["fatigue_life_years"] == pytest.approx(25.0 / damage, rel=1e-12, abs=0.0)
    assert line["fatigue_margin"] == pytest.approx(25.0 / damage / 1500.0, rel=1e-12, abs=0.0)
    assert line["creep_margin"] == pytest.approx(100.0 * 10**0.6 / 75.0, rel=1e-12, abs=0.0)
    assert line["compression_margin"] == pytest.approx(1500.0 / 18000.0 / 0.05, rel=1e-12, abs=0.0)
    assert line["passes"] is True
