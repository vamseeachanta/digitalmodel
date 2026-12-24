# ABOUTME: Checks the rod-string table in the Collide dynacard data request.
# ABOUTME: Recomputes each row from API rod weights so the doc cannot drift.
"""Issue #1860: the data request must show G1 (rod string) as reopened.

The operator's "4,200 ft of 3/4 in" does not fit the measured card; 7/8 in is
the only single-diameter size meeting both load limits. Every number in the
doc table is recomputed here from ``API_ROD_SIZES`` and the analysis inputs.
"""

import math
import re
from pathlib import Path

import pytest

from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump import (
    load_datum_check,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_pump.constants import (
    API_ROD_SIZES,
    BUOYANCY_COEFFICIENT,
    WATER_GRADIENT_PSI_PER_FT,
)

DOC = (
    Path(__file__).resolve().parents[2]
    / "docs/collide_pe/dynacard-undulations/DATA-REQUEST.md"
)

# Inputs as used in docs/collide_pe/dynacard-undulations/analyze2.py.
ROD_LENGTH_FT = 4200.0
PUMP_DEPTH_FT = 4300.0
PLUNGER_IN = 1.25
SG_OIL = 0.85
WELLHEAD_DP_PSI = 150.0 - 25.0
PPRL_LB, MPRL_LB = 12_438.0, 9_274.0

ROW = re.compile(
    r"^\|\s*\**(3/4|7/8|1) in\**\s*\|\s*([\d,]+)\s*\|\s*([+−-][\d,]+)\s*\|"
    r"\s*([\d,]+)\s*\|\s*([+−-][\d,]+)\s*\|",
    re.MULTILINE,
)


def _num(text: str) -> float:
    return float(text.replace(",", "").replace("−", "-"))


def _fluid_load_lb() -> float:
    area = math.pi / 4.0 * PLUNGER_IN**2
    gradient = WATER_GRADIENT_PSI_PER_FT * SG_OIL
    return (gradient * PUMP_DEPTH_FT + WELLHEAD_DP_PSI) * area


def _expected(size: str):
    wr = ROD_LENGTH_FT * API_ROD_SIZES[size].weight_lb_per_ft
    static = wr * (1.0 - BUOYANCY_COEFFICIENT * SG_OIL) + _fluid_load_lb()
    return wr, MPRL_LB - wr, static, PPRL_LB - static


def _doc_rows():
    return {m.group(1): tuple(_num(g) for g in m.groups()[1:])
            for m in ROW.finditer(DOC.read_text(encoding="utf-8"))}


def test_g1_is_reopened_not_answered():
    text = DOC.read_text(encoding="utf-8")
    assert "### 1. Rod string, as actually run — reopened" in text
    assert "only one\nsurvives" not in text and "ANSWERED" not in text


@pytest.mark.parametrize("size", ["3/4", "7/8", "1"])
def test_table_row_matches_recomputation(size):
    rows = _doc_rows()
    assert size in rows, f"no table row for {size} in"
    for shown, worked in zip(rows[size], _expected(size)):
        assert shown == pytest.approx(worked, abs=0.6)


def test_only_seven_eighths_meets_both_limits():
    passing = []
    for size in ("3/4", "7/8", "1"):
        wr, _, static, _ = _expected(size)
        mprl_ok = not load_datum_check(MPRL_LB, wr)
        pprl_ok = PPRL_LB >= static
        if mprl_ok and pprl_ok:
            passing.append(size)
    assert passing == ["7/8"]
    assert "**7/8 in**" in DOC.read_text(encoding="utf-8")
