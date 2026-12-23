"""Anchor capacity workflow overall status (#2141).

An empty set of anchor checks reported PASS, and a check without a demand
(no status) made the overall result FAIL.
"""

from __future__ import annotations

import pytest

from digitalmodel.geotechnical.cfg_workflows import AnchorCapacityWorkflow

DRAG = {"anchor_type": "stevpris_mk3", "soil_type": "soft_clay", "weight_kn": 120.0}
SUCTION = {
    "caisson": {"diameter_m": 5.0, "length_m": 15.0, "wall_thickness_m": 0.04},
    "soil": {"Su_kpa": 30.0, "alpha": 0.65, "Nc": 9.0},
}


def _run(tmp_path, block):
    cfg = {"_config_dir_path": str(tmp_path), "anchor_capacity": block}
    return AnchorCapacityWorkflow().router(cfg)["anchor_capacity"]["design"]


def test_no_anchor_input_is_refused_not_passed(tmp_path):
    with pytest.raises(ValueError, match="drag_anchor or suction_anchor"):
        _run(tmp_path, {})


def test_check_without_demand_is_not_evaluated(tmp_path):
    design = _run(tmp_path, {"drag_anchor": dict(DRAG)})
    assert "status" not in design["drag_anchor"]
    assert design["status"] == "NOT_EVALUATED"


def test_failure_governs_an_unevaluated_check(tmp_path):
    # Hand: allowable = 2092.8 / 1.5 = 1395.2 kN < 2000 kN demand -> FAIL.
    drag = {**DRAG, "design": {"factor_of_safety": 1.5, "required_holding_kn": 2000.0}}
    design = _run(tmp_path, {"drag_anchor": drag, "suction_anchor": dict(SUCTION)})
    assert design["drag_anchor"]["status"] == "FAIL"
    assert design["status"] == "FAIL"


def test_all_evaluated_checks_passing_is_pass(tmp_path):
    # Hand: 1395.2 kN allowable against a 1000 kN demand -> PASS.
    drag = {**DRAG, "design": {"factor_of_safety": 1.5, "required_holding_kn": 1000.0}}
    design = _run(tmp_path, {"drag_anchor": drag})
    assert design["drag_anchor"]["allowable_capacity_kn"] == pytest.approx(1395.2, rel=1e-3)
    assert design["status"] == "PASS"
