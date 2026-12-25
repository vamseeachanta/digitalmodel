"""W5 combined report on the synthetic sample panel.

Expected values worked by hand (ABS 2014 3-2-9; buckling values as pinned in
test_abs_buckling_workflow.py for the same panel):
  plate, s = 720, l = 3000 (alpha > 2, k = 1), Y = 235, h = 9:
    720 x 3 / 290 + 1.5 = 8.948276 mm; 8.948276 / 10 = 0.895
  stiffener, c = 0.56 (clips), s = 0.72, l = 3.0, h = 9:
    7.8 x 0.56 x 9 x 0.72 x 9 = 254.74176 cm3; 254.74176 / 261 = 0.976
  as-built 261 cm3: tee 180x9 + 80x12 with 720x10 plating, I = 42.457e6 mm4,
    neutral axis 39.485 mm from the plate, flange-side modulus 261.25 cm3.
"""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.abs_buckling_workflow import abs_panel_check
from digitalmodel.structural.structural_analysis.abs_scantlings import abs_bulkhead_scantlings
from digitalmodel.structural.structural_analysis.abs_w5_report import (
    SAMPLE_BULKHEAD,
    SAMPLE_LOADS,
    SAMPLE_PANEL,
    render_w5_report,
    sample_report,
)
from digitalmodel.structural.structural_analysis.models import STEEL_GRADE_A

SAMPLE = (Path(__file__).parents[3] / "docs/domains/structural/structural_analysis"
          / "w5-abs-sample-report.md")


def _report(loads=None, **bulkhead):
    check = abs_panel_check(SAMPLE_PANEL, STEEL_GRADE_A, **{**SAMPLE_LOADS, **(loads or {})})
    rows = abs_bulkhead_scantlings(**{**SAMPLE_BULKHEAD, **bulkhead})
    return render_w5_report(check, rows, title="t")


def test_committed_sample_matches_generator():
    assert SAMPLE.read_text(encoding="utf-8") == sample_report()


def test_sample_values_match_hand_calculation():
    text = sample_report()
    assert text.split("\n")[2].startswith("**PASS**")
    assert "| plate thickness | 3-2-9/5.1 | 10.000 | 8.948 | mm | 0.895 | PASS |" in text
    assert "| stiffener section modulus | 3-2-9/5.3 | 261.0 | 254.7 | cm3 | 0.976 | PASS |" in text
    assert "| plate compression | 3-2-A4/3.1.1, 5.1 | 100.0 | 161.5 | 0.619 | PASS |" in text
    assert text.endswith("Screening result. Verify with a qualified engineer before use.\n")


def test_any_failing_check_fails_the_report():
    # 254.74176 / 200 = 1.274 > 1: scantling fails while buckling passes
    text = _report(actual_modulus_cm3=200)
    assert text.split("\n")[2].startswith("**FAIL**")
    assert "| 1.274 | FAIL |" in text
    # 170 / 161.468793 > 1: buckling fails while scantlings pass
    assert _report({"compression_mpa": 170}).split("\n")[2].startswith("**FAIL**")


def test_numpy_integer_inputs():
    text = _report({"compression_mpa": np.int32(100)}, actual_modulus_cm3=np.int32(261))
    assert text == _report()


@pytest.mark.parametrize("bad", [float("nan"), None, True, np.bool_(True), 1 + 0j, "261"])
def test_bad_actual_values_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        _report(actual_modulus_cm3=bad)


def test_wrong_argument_types_refused():
    check = abs_panel_check(SAMPLE_PANEL, STEEL_GRADE_A, **SAMPLE_LOADS)
    rows = abs_bulkhead_scantlings(**SAMPLE_BULKHEAD)
    with pytest.raises(TypeError):
        render_w5_report(None, rows, title="t")
    for bad in ((), list(rows), (rows[0], None)):
        with pytest.raises(ValueError):
            render_w5_report(check, bad, title="t")


def test_flange_only_failure_named_in_section_1():
    # 80 / 2 / 2.5 = 16 > 15 (3-2-A4/3.3.3); every buckling mode passes
    check = abs_panel_check(SAMPLE_PANEL, STEEL_GRADE_A, as_built_flange_thickness=2.5,
                            **SAMPLE_LOADS)
    lines = render_w5_report(check, abs_bulkhead_scantlings(**SAMPLE_BULKHEAD),
                             title="t").split("\n")
    assert lines[2].startswith("**FAIL**")
    verdict = lines[lines.index("## 1. Buckling, ABS 2024 3-2-A4/9.1") + 2]
    assert verdict.startswith("**FAIL**: flange width-to-thickness b_f/t_f = 16.0 against 15")
