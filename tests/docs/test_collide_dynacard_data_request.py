# ABOUTME: Checks the rod-string table in the Collide dynacard data request.
# ABOUTME: Recomputes each row from API rod weights so the doc cannot drift.
"""Issue #1860: the data request must show G1 (rod string) as reopened.

The operator's "4,200 ft of 3/4 in" does not fit the measured card. With the
fluid level at the pump, 7/8 in is the only single-diameter size meeting both
load limits; 1 in also meets them when the fluid level is above about
3,130 ft (the #7079 after-merge read). Every number in the doc table is
recomputed here from ``API_ROD_SIZES`` and the analysis inputs.
"""

import math
import re
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.common import validate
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
# Fluid-level range the doc calls reasonable (item 7 note; build_report.py).
FLUID_LEVEL_RANGE_FT = (3000.0, 4300.0)

ROW = re.compile(
    r"^\|\s*\**(3/4|7/8|1) in\**\s*\|\s*([\d,]+)\s*\|\s*([+−-][\d,]+)\s*\|"
    r"\s*([\d,]+)\s*\|\s*([+−-][\d,]+)\s*\|",
    re.MULTILINE,
)


def _num(text: str) -> float:
    return float(text.replace(",", "").replace("−", "-"))


def _fluid_load_lb(fluid_level_ft=PUMP_DEPTH_FT) -> float:
    """Fluid load Fo (lb) for a fluid level ``fluid_level_ft`` below surface.

    Domain: a finite real scalar in [0, PUMP_DEPTH_FT] ft (the level cannot sit
    below the pump). NumPy integers and floats are accepted; bool, NaN, None,
    complex, masked, timedelta, datetime and text are refused.
    """
    level = validate.in_range("fluid_level_ft", fluid_level_ft, 0.0, PUMP_DEPTH_FT)
    area = math.pi / 4.0 * PLUNGER_IN**2
    gradient = WATER_GRADIENT_PSI_PER_FT * SG_OIL
    return (gradient * level + WELLHEAD_DP_PSI) * area


def _expected(size, fluid_level_ft=PUMP_DEPTH_FT):
    """(Wr, MPRL - Wr, Wrf + Fo, PPRL - (Wrf + Fo)) in lb for one rod size.

    Domain: ``size`` is a key of ``API_ROD_SIZES`` (text such as "7/8"); any
    other value is refused. ``fluid_level_ft`` as in ``_fluid_load_lb``.
    """
    if not isinstance(size, str) or size not in API_ROD_SIZES:
        raise ValueError(f"size must be an API_ROD_SIZES key, got {size!r}")
    wr = ROD_LENGTH_FT * API_ROD_SIZES[size].weight_lb_per_ft
    static = wr * (1.0 - BUOYANCY_COEFFICIENT * SG_OIL) + _fluid_load_lb(fluid_level_ft)
    return wr, MPRL_LB - wr, static, PPRL_LB - static


def _meets_both_limits(size, fluid_level_ft) -> bool:
    wr, _, static, _ = _expected(size, fluid_level_ft)
    return not load_datum_check(MPRL_LB, wr) and PPRL_LB >= static


def _one_inch_pprl_threshold_ft() -> float:
    """Fluid level (ft below surface) at which 1 in just meets the PPRL limit."""
    wrf = (ROD_LENGTH_FT * API_ROD_SIZES["1"].weight_lb_per_ft
           * (1.0 - BUOYANCY_COEFFICIENT * SG_OIL))
    area = math.pi / 4.0 * PLUNGER_IN**2
    return (((PPRL_LB - wrf) / area - WELLHEAD_DP_PSI)
            / (WATER_GRADIENT_PSI_PER_FT * SG_OIL))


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


def test_only_seven_eighths_meets_both_limits_with_fluid_at_pump():
    passing = [size for size in ("3/4", "7/8", "1")
               if _meets_both_limits(size, PUMP_DEPTH_FT)]
    assert passing == ["7/8"]
    assert "**7/8 in**" in DOC.read_text(encoding="utf-8")


def test_one_inch_threshold_is_about_3130_ft():
    # Hand check: Wrf = 12,196.8 x 0.8912 = 10,869.79 lb; Fo allowed =
    # 12,438 - 10,869.79 = 1,568.21 lb; /1.22718 in2 = 1,277.89 psi;
    # -125 psi = 1,152.89; /0.36805 psi/ft = 3,132.4 ft.
    assert _one_inch_pprl_threshold_ft() == pytest.approx(3132.4, abs=0.1)
    assert round(_one_inch_pprl_threshold_ft(), -1) == 3130.0


def test_verdicts_across_fluid_level_range():
    low, high = FLUID_LEVEL_RANGE_FT
    threshold = _one_inch_pprl_threshold_ft()
    levels = list(np.linspace(low, high, 27)) + [threshold - 0.01, threshold + 0.01]
    for level in levels:
        assert not _meets_both_limits("3/4", level), level
        assert _meets_both_limits("7/8", level), level
        assert _meets_both_limits("1", level) == (level <= threshold), level
    # The reviewer's probe points.
    assert _expected("1", 3000)[3] == pytest.approx(59.82, abs=0.01)
    assert _expected("1", 3500)[3] == pytest.approx(-166.01, abs=0.01)
    assert _expected("1", 4300)[3] == pytest.approx(-527.35, abs=0.01)


def test_doc_states_verdicts_at_their_assumption():
    text = DOC.read_text(encoding="utf-8")
    one_in_row = next(line for line in text.splitlines()
                      if line.startswith("| 1 in |"))
    assert "if the fluid level is at the pump" in one_in_row
    assert "about 3,130 ft" in one_in_row
    assert "7/8 in is the only size that meets both limits." not in text
    assert "only size that meets both limits with the fluid level at the pump" in text


@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), None, True, np.bool_(True), 3000 + 0j,
    np.complex128(3000), "3000", np.timedelta64(3000), np.datetime64("2026-01-01"),
    np.ma.masked, np.ma.array(3000.0, mask=True), -1.0, 4300.5,
])
def test_fluid_level_domain_refuses(bad):
    with pytest.raises((TypeError, ValueError)):
        _fluid_load_lb(bad)
    with pytest.raises((TypeError, ValueError)):
        _expected("1", bad)


@pytest.mark.parametrize("good", [np.int64(3000), np.int32(4300), np.float32(3500.0), 0])
def test_fluid_level_domain_accepts_numpy_reals(good):
    assert _fluid_load_lb(good) == pytest.approx(_fluid_load_lb(float(good)))


@pytest.mark.parametrize("bad", ["1-1/8", "", " 7/8", None, 1, True, np.str_("x")])
def test_rod_size_domain_refuses(bad):
    with pytest.raises(ValueError):
        _expected(bad)


def test_gap_matrix_tracks_each_request_with_evidence_and_purpose():
    text = DOC.read_text(encoding="utf-8")
    items = re.findall(r"^### (\d+)\. ", text, re.MULTILINE)
    rows = [line for line in text.splitlines() if re.match(r"^\| G\d+ ", line)]
    assert len(rows) == len(items) == 13
    assert "| Gap | Evidence needed | Have | Value | What it establishes |" in text
    for number, row in zip(items, rows, strict=True):
        gap, request, have, value, purpose = (
            cell.strip() for cell in row.strip("|").split("|")
        )
        assert gap == f"G{number}"
        assert request and purpose
        assert (have, value) == ("[ ]", ""), f"{gap} needs confirmed public evidence"
    assert "reopened" in rows[0].lower()


def test_g4_requests_bottom_section_inclination_for_buckling():
    text = DOC.read_text(encoding="utf-8").lower()
    row = next(line for line in text.splitlines() if line.startswith("| g4 |"))
    evidence = row.split("|")[2]
    assert "tubing inside diameter" in evidence
    assert "bottom-section inclination" in evidence
    request = text.split("### 4. ")[1].split("### 5. ")[0]
    assert "degrees from vertical" in request
    assert "directional survey" in request
    assert "bottom rod section" in request


def test_stage_c_withholds_buckling_verdicts_for_unknown_or_vertical_sections():
    text = DOC.read_text(encoding="utf-8").lower()
    stage = next(line for line in text.splitlines() if line.startswith("| c |"))
    assert "inclination is unknown" in stage
    assert "vertical" in stage
    assert "sinusoidal and helical buckling" in stage
    assert "undetermined" in stage


def test_roadmap_assigns_each_gap_to_its_first_stage():
    text = DOC.read_text(encoding="utf-8")
    stages = re.findall(r"^\| ([A-D]) \| ([^|]+) \| (.+) \|$", text, re.MULTILINE)
    assert [(stage, gaps) for stage, gaps, _ in stages] == [
        ("A", "G1–G3"),
        ("B", "G4–G7"),
        ("C", "G8–G10"),
        ("D", "G11–G13"),
    ]
    trend = stages[-1][2].lower()
    assert "controller" in trend and "strokes" in trend and "dates" in trend
