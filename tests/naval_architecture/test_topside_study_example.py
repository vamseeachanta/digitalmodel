"""The topside study example (#4704, PRO-64): optional weight, GZ at 30 deg from the curve."""

import importlib.util
from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture.damage_stability import interpolate_gz
from digitalmodel.naval_architecture.topside_gz import topside_study

EXAMPLE = Path(__file__).resolve().parents[2] / "examples/naval_architecture/topside_study.py"
STUDY = EXAMPLE.with_suffix(".yml")


@pytest.fixture(scope="module")
def example():
    spec = importlib.util.spec_from_file_location("topside_study_example", EXAMPLE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _config(**changes):
    config = yaml.safe_load(STUDY.read_text(encoding="utf-8"))
    config.update(changes)
    return config


def _rows(text, heading):
    block = text.split(f"### {heading}")[1].split("###")[0]
    return [line for line in block.splitlines() if line.startswith("| +") or line.startswith("| -")]


def test_committed_study_writes_both_families(example, tmp_path):
    example.main(STUDY, tmp_path)
    text = (tmp_path / "topside-study-tables.md").read_text(encoding="utf-8")
    assert len(_rows(text, "Equal KG")) == 7
    assert len(_rows(text, "KG adjusted for topside steel")) == 7
    assert (tmp_path / "topside-gz-family.png").stat().st_size > 0


def test_study_without_topside_weight_writes_equal_kg_only(example, tmp_path):
    # Main: KeyError 'adjusted_kg'.
    config = _config()
    del config["topside_weight"]
    study = tmp_path / "study.yml"
    study.write_text(yaml.safe_dump(config), encoding="utf-8")
    example.main(study, tmp_path)
    text = (tmp_path / "topside-study-tables.md").read_text(encoding="utf-8")
    assert len(_rows(text, "Equal KG")) == 7
    assert "KG adjusted" not in text


def test_gz_at_30_is_read_from_the_curve_when_below_the_criterion(example):
    # KG 9 m, vertical topside: GZ at 30 deg is 0.158 m, below 0.20 m, so the
    # IS Code row reports the larger lever at 35 deg instead. Main: KeyError 'GZ at 30°'.
    case = topside_study(_config(kg_m=9.0, topside_deg=[0]))["equal_kg"][0]
    gz_30 = interpolate_gz(case["angles_deg"], case["gz_m"], 30.0)
    names = [row["name"] for row in case["imo_part_a_2_2"]["criteria"]]
    assert gz_30 == pytest.approx(0.158, abs=5e-4)
    assert names[3] == "GZ at 35°"
    row = example.table([case]).splitlines()[-1]
    assert row.rstrip(" |").endswith(f"{gz_30:.3f}")
