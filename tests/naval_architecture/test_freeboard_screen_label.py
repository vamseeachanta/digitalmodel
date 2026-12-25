# ABOUTME: Issue #6178 - the 0.025 x LWL freeboard check is a module screen, not ICLL
# ABOUTME: Pins a 46 CFR 42.20-15(b)(1) Type B table point that the screen rejects
"""The 0.025 x LWL freeboard rule must not be reported as an ICLL 1966 check.

46 CFR 42.20-15(b)(1) (the US Load Line regulations that implement ICLL 1966)
tabulates a Type B freeboard of 93.1 in for L = 500 ft. 0.025 L asks for
1.61 times that, so a ship at its tabular freeboard fails the screen. The
result must say it is a module screening rule.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.compliance import (
    check_min_freeboard,
    run_compliance_checks,
)

FT = 0.3048
IN = 0.0254
L_500FT_M = 500 * FT            # 152.40 m
TABLE_B_500FT_M = 93.1 * IN     # 2.365 m, 46 CFR 42.20-15(b)(1)


def _claims_icll(result):
    text = f"{result['name']} {result['code']}".upper()
    return "ICLL" in text or "TYPE B" in text


def test_tabular_type_b_freeboard_fails_screen_and_is_not_labelled_icll():
    result = check_min_freeboard(TABLE_B_500FT_M, L_500FT_M)
    # Numbers are unchanged: 0.025 x 152.4 m = 3.81 m.
    assert result["required"] == pytest.approx(3.81, abs=0.005)
    assert result["value"] == pytest.approx(2.36, abs=0.005)
    assert result["status"] == "FAIL"
    assert result["required"] / TABLE_B_500FT_M == pytest.approx(1.61, abs=0.01)
    assert not _claims_icll(result)
    assert result["code"] == "MODULE-SCREEN"
    assert "not ICLL" in result["basis"]


@pytest.mark.parametrize("freeboard", [np.int32(5), np.float64(5.0), 5])
def test_numpy_inputs_keep_screen_label(freeboard):
    result = check_min_freeboard(freeboard, np.int32(150))
    assert result["status"] == "PASS"
    assert result["required"] == pytest.approx(3.75)
    assert not _claims_icll(result)


@pytest.mark.parametrize("bad", [math.nan, None])
def test_invalid_or_missing_input_not_evaluated_and_not_labelled_icll(bad):
    result = check_min_freeboard(bad, 150.0)
    assert result["status"] == "NOT_EVALUATED"
    assert not _claims_icll(result)


def test_report_with_missing_freeboard_column_not_labelled_icll():
    report = run_compliance_checks({"lwl_m": 150.0})
    names = [c for c in report["checks"] if "freeboard" in c["name"].lower()]
    assert names, "freeboard screen should still appear as NOT_EVALUATED"
    for c in names:
        assert c["status"] == "NOT_EVALUATED"
        assert not _claims_icll(c)


def test_agent_pack_describes_freeboard_check_as_module_screen():
    from pathlib import Path

    import digitalmodel.naval_architecture as pkg

    pack = Path(pkg.__file__).parent / "docs" / "agent-pack.md"
    rows = [r for r in pack.read_text(encoding="utf-8").splitlines()
            if "`check_min_freeboard`" in r]
    assert rows, "agent pack should list check_min_freeboard"
    for row in rows:
        assert "simplified Type B" not in row
        assert "MODULE-SCREEN" in row
