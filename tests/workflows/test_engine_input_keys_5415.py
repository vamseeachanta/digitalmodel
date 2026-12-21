"""The engine refuses an unknown top-level or default key before the merge (#5415, PRO-107)."""

from __future__ import annotations

import copy
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

from digitalmodel.common.input_keys import check_input_keys, known_top_level_keys

ROOT = Path(__file__).resolve().parents[2]


def _example(name):
    return yaml.safe_load((ROOT / f"examples/workflows/{name}/input.yml").read_text(encoding="utf-8"))


def _run(cfg, tmp_path):
    from digitalmodel.engine import engine

    return engine(cfg=copy.deepcopy(cfg), embed=True, root_folder=str(tmp_path), log_to_file=False)


def test_misspelled_top_level_key_is_refused_with_the_nearest_key(tmp_path):
    cfg = _example("pile-capacity")
    cfg["pile_capacty"] = cfg.pop("pile_capacity")
    with pytest.raises(ValueError, match=r"'pile_capacty' \(nearest known key: 'pile_capacity'\)"):
        _run(cfg, tmp_path)


def test_misspelled_default_key_is_refused(tmp_path):
    cfg = _example("pile-capacity")
    cfg.setdefault("default", {})["log_levl"] = "DEBUG"
    with pytest.raises(ValueError, match=r"default\.'log_levl' \(nearest known key: 'log_level'\)"):
        _run(cfg, tmp_path)


def test_example_and_free_fields_are_accepted(tmp_path):
    cfg = _example("pile-capacity")
    cfg["notes"] = "a note no calculation reads"
    result = _run(cfg, tmp_path)
    assert result["pile_capacity"]


def test_keys_that_checked_in_inputs_use_beyond_the_base_configuration_are_known():
    assert {"well", "synthetic_card", "report"} <= known_top_level_keys("artificial_lift")


def test_keys_that_the_code_reads_by_name_are_known():
    # cathodic_protection reads citation_repo_root programmatically (review note on #5437).
    assert "citation_repo_root" in known_top_level_keys("cathodic_protection")
    check_input_keys({"basename": "cathodic_protection", "citation_repo_root": "."}, "cathodic_protection")


def test_nodal_summary_file_carries_inputs_not_used(tmp_path):
    cfg = _example("nodal-analysis")
    result = _run(cfg, tmp_path)
    summary = yaml.safe_load(Path(result["outputs"]["summary_json"]).read_text(encoding="utf-8"))
    assert any(item["input"].endswith("bubble_point_psi") for item in summary["inputs_not_used"])


def test_a_basename_without_a_base_configuration_is_not_checked():
    assert known_top_level_keys("no_such_basename") is None
    check_input_keys({"basename": "no_such_basename", "anything": 1}, "no_such_basename")


def test_parametric_label_columns_are_left_out_of_the_run():
    from digitalmodel.workflows.parametric_run import _without_labels

    case_cfg = {"basename": "riser_stackup", "riser_stackup": {"od_mm": 533.4}, "mud_weight_pcf": 64, "water_depth_ft": 5000}
    case = {"mud_weight_pcf": 64, "water_depth_ft": 5000, "od_mm": 533.4}
    run_cfg = _without_labels(case_cfg, case, {"od_mm": "riser_stackup.od_mm"}, "riser_stackup")
    assert "mud_weight_pcf" not in run_cfg and "water_depth_ft" not in run_cfg
    assert run_cfg["riser_stackup"] == {"od_mm": 533.4}
    check_input_keys(run_cfg, "riser_stackup")


def test_key_table_is_current():
    result = subprocess.run(
        [sys.executable, str(ROOT / "scripts/audits/workflow_keys.py"), "--check"],
        cwd=ROOT, capture_output=True, text=True, check=False,
    )
    assert result.returncode == 0, result.stderr
