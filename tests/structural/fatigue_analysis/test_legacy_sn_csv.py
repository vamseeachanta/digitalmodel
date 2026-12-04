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


def test_workflow_sentinel_disables_second_branch():
    curve = fa.FatigueAnalysis().get_fatigue_curve(
        config(EXAMPLE, "DnV 2005 C2 Seawater CP")
    )
    assert curve["# of Slopes"] == 1
    assert curve["m1"] == 3
    for field in ("m2", "Log a2~", "Transfer Cycles 1", "Transfer Stress 1 (Mpa)"):
        assert pd.isna(curve[field])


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


def test_excluded_archive_curve_has_clear_lookup_error():
    with pytest.raises(ValueError, match="BP 2008 C In Air"):
        fa.FatigueAnalysis().get_fatigue_curve(config(ARCHIVE, "BP 2008 C In Air"))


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
