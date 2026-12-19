"""Smoke test for the confidence-weighted capability-score demo."""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import pytest

# The demo takes its lift dynamic factor from DNVGL-ST-N001 (2016) Table 16-1 and
# its command line defaults to an offshore lift; the tests state the same location.
LIFT_LOCATION = "offshore"


def _load_demo():
    path = (
        Path(__file__).resolve().parents[3]
        / "examples"
        / "demos"
        / "installation"
        / "vessel_capability_score.py"
    )
    spec = importlib.util.spec_from_file_location("vessel_capability_score", path)
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    return mod


def test_score_fleet_ranks_and_flags():
    demo = _load_demo()
    rows = demo.score_fleet(lift_te=3000.0, radius_m=35.0, lift_location=LIFT_LOCATION)
    assert rows, "no vessels scored"
    # sorted by score descending
    scores = [r.score for r in rows]
    assert scores == sorted(scores, reverse=True)
    # a vessel that comfortably meets the lift with cited data should be defensible
    assert any(r.defensible for r in rows)
    # an under-capacity vessel should be flagged non-defensible
    assert any((not r.defensible) for r in rows)


def test_undercapacity_is_not_defensible():
    demo = _load_demo()
    # absurd lift -> nobody is defensible
    rows = demo.score_fleet(lift_te=50000.0, radius_m=30.0, lift_location=LIFT_LOCATION)
    assert all(not r.defensible for r in rows)


def test_offshore_factor_from_n001_table_16_1():
    """3000 t offshore is above the table's last break: DNVGL-ST-N001 (2016) Table 16-1 gives 1.10."""
    demo = _load_demo()
    rows = demo.score_fleet(lift_te=3000.0, radius_m=35.0, lift_location=LIFT_LOCATION)
    req = demo.LiftRequirement(weight_te=3000.0, radius_m=35.0, lift_location=LIFT_LOCATION)
    assert req.daf == pytest.approx(1.10)
    assert "Table 16-1" in req.daf_basis
    assert rows


def test_no_lift_factor_is_assumed():
    demo = _load_demo()
    with pytest.raises(ValueError, match="Table 16-1"):
        demo.score_fleet(lift_te=3000.0, radius_m=35.0)
