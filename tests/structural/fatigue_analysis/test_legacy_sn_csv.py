"""Regression tests for the archive-format CSV at the calculation boundary."""

from io import StringIO
from pathlib import Path

import pandas as pd
import pytest

from digitalmodel.infrastructure.base_solvers.fatigue import fatigue_analysis as fa


ROOT = Path(__file__).resolve().parents[3]
ARCHIVE = ROOT / "docs/domains/legacy/sn_curves/Cal/fatigue_data.csv"
EXAMPLE = ROOT / "examples/workflows/fatigue-analysis/fatigue_curves.csv"


def config(source, label=""):
    return {
        "fatigue_data": {"csv": True, "io": str(source)},
        "inputs": {"fatigue_curve": label},
    }


@pytest.mark.parametrize("source,year", [(EXAMPLE, 2005), (ARCHIVE, 2011)])
def test_c2_cp_second_branch_matches_knee_and_fatigue_limit(source, year):
    # DNV-RP-C203 August 2005 / October 2011, Table 2-2, class C2.
    # Independent N = A/S**m evaluations at the knee and fatigue-limit stress
    # (MPa); the rounded tabulated limit gives 1e7 cycles within 0.01%.
    label = f"DnV {year} C2 Seawater CP"
    curve = fa.FatigueAnalysis().get_fatigue_curve(config(source, label))
    assert (curve["# of Slopes"], curve["m1"], curve["m2"]) == (2, 3, 5)
    a2 = 10 ** curve["Log a2~"]
    knee_stress = curve["Transfer Stress 1 (Mpa)"]
    assert curve["Transfer Cycles 1"] == 1e6
    assert curve["a1"] / knee_stress ** curve["m1"] == pytest.approx(1e6, abs=1)
    assert a2 / knee_stress ** curve["m2"] == pytest.approx(1e6, abs=1)
    assert a2 / 58.48 ** curve["m2"] == pytest.approx(1e7, rel=1e-4)


# DNV-RP-C203 October 2011, section 2.4, Tables 2-1 and 2-2, class C.
@pytest.mark.parametrize(
    "environment,log_a1,knee",
    [
        ("In Air", 12.592, 1e7),
        ("Seawater CP", 12.192, 1e6),
    ],
)
def test_archive_class_c_uses_verified_record(environment, log_a1, knee):
    label = f"DnV 2011 C {environment}"
    curve = fa.FatigueAnalysis().get_fatigue_curve(config(ARCHIVE, label))
    assert (curve["Log a2~"], curve["m2"]) == (16.320, 5)
    assert (curve["Log a1~"], curve["m1"]) == (log_a1, 3)
    assert curve["Transfer Cycles 1"] == knee
    assert curve["a1"] == pytest.approx(10**log_a1, rel=1e-12)
    assert "C203" in curve["Reference"]


def read_rows(monkeypatch, *rows):
    data = StringIO(pd.DataFrame(rows).to_csv(index=False))
    monkeypatch.setattr(fa.wwy, "get_library_filename", lambda _: data)
    return fa.FatigueAnalysis().get_fatigue_curve_data(config("test.csv"))


@pytest.mark.parametrize("slope", [3, -3])
def test_minimal_single_slope_schema_is_preserved(monkeypatch, slope):
    row = {"Curve Label": "simple", "# of Slopes": 1, "a1": 1e12, "m1": slope}
    assert read_rows(monkeypatch, row).to_dict("records") == [row]


def test_partial_class_c_header_returns_completed_record(monkeypatch):
    # DNV-RP-C203 October 2011, Table 2-1, class C. The knee stress is
    # independently calculated as 10**((log_a1 - log10(N_knee))/m1).
    row = {
        "Curve Label": "DnV 2011 C In Air",
        "Code": "DnV",
        "Year": 2011,
        "Curve": "C",
        "Environment": "In Air",
        "# of Slopes": 2,
    }
    curve = read_rows(monkeypatch, row).iloc[0]
    assert (curve["# of Slopes"], curve["m2"], curve["Log a2~"]) == (2, 5, 16.320)
    assert (curve["m1"], curve["Log a1~"]) == (3, 12.592)
    assert curve["a1"] == pytest.approx(10**12.592, rel=1e-12)
    assert curve["Transfer Cycles 1"] == 1e7
    assert curve["Transfer Stress 1 (Mpa)"] == pytest.approx(73.1, abs=0.02)
    assert curve["Reference"] == "DNV-RP-C203 October 2011, Table 2-1"


CONTINUOUS = {
    "Curve Label": "continuous",
    "# of Slopes": 2,
    "a1": 1e12,
    "Log a1~": 12,
    "m1": 3,
    "Transfer Cycles 1": 1e6,
    "Transfer Stress 1 (Mpa)": 100,
    "Log a2~": 1e16,
    "m2": 5,
}


@pytest.mark.parametrize(
    "changes,reason",
    [
        ({"m1": -3}, "m1"),
        ({"m2": "inf"}, "m2"),
        ({"m2": 0}, "m2"),
        ({"a1": 0}, "a1"),
        ({"Log a1~": 13}, "Log a1~"),
        ({"m2": "unknown"}, "m2"),
        ({"# of Slopes": 2.5}, "# of Slopes"),
        ({"Log a2~": 1e14}, "knee"),
        ({"Log a2~": 1e14, "m2": 100000}, "knee"),
        ({"Transfer Cycles 1": 2e6}, "knee"),
        ({"Transfer Stress 1 (Mpa)": 90}, "knee"),
        ({"# of Slopes": 3, "m2": 100000, "m3": 5}, "m2"),
    ],
)
def test_invalid_row_is_excluded_with_reason(monkeypatch, caplog, changes, reason):
    bad = {**CONTINUOUS, **changes, "Curve Label": "broken"}
    curves = read_rows(monkeypatch, bad, CONTINUOUS)
    assert list(curves["Curve Label"]) == ["continuous"]
    assert curves.iloc[0]["Log a2~"] == 16
    assert "broken" in caplog.text and reason in caplog.text


def test_third_branch_checked_at_its_own_knee(monkeypatch, caplog):
    third = {
        **CONTINUOUS,
        "# of Slopes": 3,
        "Transfer Cycles 2": 1e11,
        "Transfer Stress 2 (Mpa)": 10,
        "Log a3~": 1e15,
        "m3": 4,
    }
    bad = {**third, "Curve Label": "broken third", "Log a3~": 1e14}
    curves = read_rows(monkeypatch, third, bad)
    assert list(curves["Curve Label"]) == ["continuous"]
    assert curves.iloc[0]["Log a3~"] == 15
    assert "broken third" in caplog.text and "knee" in caplog.text


def test_excluded_curve_has_clear_lookup_error(monkeypatch):
    data = StringIO(pd.DataFrame([
        {**CONTINUOUS, "Curve Label": "unresolved", "Log a2~": 1e14}
    ]).to_csv(index=False))
    monkeypatch.setattr(fa.wwy, "get_library_filename", lambda _: data)
    with pytest.raises(ValueError, match="No usable S-N curve for 'unresolved'"):
        fa.FatigueAnalysis().get_fatigue_curve(config("test.csv", "unresolved"))


def test_csv_text_year_still_selects_verified_class_c(monkeypatch):
    other = {**CONTINUOUS, "Year": "unknown"}
    dnv = {
        **CONTINUOUS,
        "Code": "DnV",
        "Year": "2011",
        "Curve": "C",
        "Environment": "In Air",
        "m2": 100000,
    }
    curves = read_rows(monkeypatch, other, dnv)
    assert curves.iloc[1]["m2"] == 5


def test_missing_legacy_branch_count_cannot_bypass_validation(monkeypatch):
    partial = CONTINUOUS.copy()
    del partial["# of Slopes"]
    with pytest.raises(ValueError, match="# of Slopes"):
        read_rows(monkeypatch, partial)
