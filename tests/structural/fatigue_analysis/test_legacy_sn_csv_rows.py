"""Row-level compatibility and engineering basis checks for the legacy S-N loader."""

from io import StringIO
from pathlib import Path

import pandas as pd
import pytest

from digitalmodel.infrastructure.base_solvers.fatigue._legacy_sn_csv import (
    load_curve_data,
)
from digitalmodel.infrastructure.base_solvers.fatigue.fatigue_analysis import FatigueAnalysis


ARCHIVE = (
    Path(__file__).resolve().parents[3]
    / "docs/domains/legacy/sn_curves/Cal/fatigue_data.csv"
)
SINGLE = {"Curve Label": "single", "# of Slopes": 1, "a1": 1e12, "m1": 3}
BILINEAR = {
    **SINGLE,
    "Curve Label": "bilinear",
    "# of Slopes": 2,
    "Log a1~": 12,
    "Transfer Cycles 1": 1e6,
    "Transfer Stress 1 (Mpa)": 100,
    "Log a2~": 1e16,
    "m2": 5,
}


def load_rows(*rows):
    return load_curve_data(StringIO(pd.DataFrame(rows).to_csv(index=False)))


def test_identical_branches_coalesce():
    row = {**BILINEAR, "Log a2~": 1e12, "m2": 3}
    curve = load_rows(row).iloc[0]
    assert curve["# of Slopes"] == 1
    assert FatigueAnalysis().get_cycles_to_failure(curve, 80) == pytest.approx(1_953_125)

    third = {
        **row, "# of Slopes": 3, "Log a3~": 1e14, "m3": 5,
        "Transfer Stress 2 (Mpa)": 10, "Transfer Cycles 2": 1e9,
    }
    curve = load_rows(third).iloc[0]
    assert curve["# of Slopes"] == 2
    assert curve["Transfer Stress 1 (Mpa)"] == 10
    assert FatigueAnalysis().get_cycles_to_failure(curve, 5) == pytest.approx(1e14 / 5**5)


def test_parallel_branches_within_knee_tolerance_are_excluded():
    assert load_rows({**BILINEAR, "Log a2~": 1.0001e12, "m2": 3}).empty


def test_extra_branch_beyond_declared_count_is_excluded():
    third = {
        **BILINEAR, "Log a3~": 1e15, "m3": 4,
        "Transfer Cycles 2": 1e11, "Transfer Stress 2 (Mpa)": 10,
    }
    assert load_rows(third).empty


def test_checkpoint_decodes_slope_six():
    row = {
        **BILINEAR, "Log a2~": 1e18, "m2": 1000000,
        "Low Stress Range(Mpa)": 1, "N - Low Stress Range": 1e18,
    }
    curve = load_rows(row).iloc[0]
    assert curve["m2"] == 6
    assert FatigueAnalysis().get_cycles_to_failure(curve, 80) == pytest.approx(1e18 / 80**6)


def test_missing_row_count_defaults_only_for_simple_curve():
    simple = {"Curve Label": "simple", "a1": 1e12, "m1": 3}
    curves = load_rows(simple, {**simple, "Curve Label": "ambiguous", "m2": 5}, BILINEAR)
    assert curves["Curve Label"].tolist() == ["simple", "bilinear"]
    assert curves.iloc[0]["# of Slopes"] == 1
    assert FatigueAnalysis().get_cycles_to_failure(curves.iloc[0], 80) == 1_953_125


@pytest.mark.parametrize("code", ["DNV", " dNv "])
def test_dnv_material_check_ignores_code_case_and_space(code, caplog):
    row = {
        **BILINEAR, "Code": code, "Year": 2011, "Curve": "C2",
        "Environment": "In Air", "Material": "Titanium",
    }
    assert load_rows(row).empty
    assert "Titanium" in caplog.text


def test_class_c_completion_rejects_incompatible_material(caplog):
    row = {
        "Code": "DnV",
        "Year": 2011,
        "Curve": "C",
        "Environment": "In Air",
        "# of Slopes": 2,
    }
    steel = {**row, "Material": "Carbon Steel", "Curve Label": "steel"}
    titanium = {**row, "Material": "Titanium", "Curve Label": "titanium"}
    curves = load_rows(titanium, steel)
    assert curves["Curve Label"].tolist() == ["steel"]
    # DNV-RP-C203 October 2011, section 2.4, Table 2-1, class C.
    assert curves.iloc[0]["m2"] == 5
    assert "titanium" in caplog.text and "material" in caplog.text.lower()


def test_missing_count_with_partial_branch_fields():
    row = {**SINGLE, "m2": 100000, "Transfer Cycles 1": 1e6}
    del row["# of Slopes"]
    with pytest.raises(ValueError, match="# of Slopes"):
        load_rows(row)


@pytest.mark.parametrize("log_a1", [None, 12])
def test_one_slope_with_partial_branch_fields(caplog, log_a1):
    bad = {
        **SINGLE, "Curve Label": "ambiguous", "Log a1~": log_a1,
        "m2": 100000, "Transfer Cycles 1": 1e6,
    }
    curves = load_rows(bad, SINGLE)
    assert curves["Curve Label"].tolist() == ["single"]
    assert "ambiguous" in caplog.text and "branch" in caplog.text


@pytest.mark.parametrize("log_a1", [None, 12])
@pytest.mark.parametrize("slope", [3, -3])
def test_single_slope_accepts_zero_branch_placeholders(log_a1, slope):
    row = {
        **SINGLE, "m1": slope, "Log a1~": log_a1,
        "m2": 0, "Log a2~": 0, "Transfer Cycles 1": "-",
        "Transfer Stress 1 (Mpa)": "-",
    }
    curves = load_rows(row, BILINEAR)
    assert curves["Curve Label"].tolist() == ["single", "bilinear"]
    assert curves.iloc[0]["m1"] == slope


def test_rejected_row_without_label_logs_reason(caplog):
    row = {**SINGLE, "a1": 0}
    del row["Curve Label"]
    assert load_rows(row).empty
    assert "Excluded S-N curve" in caplog.text and "a1" in caplog.text


@pytest.mark.parametrize("slope", [3, -3])
def test_simple_row_survives_mixed_csv(slope):
    simple = {**SINGLE, "m1": slope}
    curves = load_rows(simple, BILINEAR)
    assert curves["Curve Label"].tolist() == ["single", "bilinear"]
    assert curves.iloc[0][list(simple)].to_dict() == simple
    assert pd.isna(curves.iloc[0]["m2"])
    assert curves.iloc[1]["Log a2~"] == 16


def test_branch_predictions_agree_with_each_other_at_knee(caplog):
    def offset_row(label, offset):
        return {
            **BILINEAR,
            "Curve Label": label,
            "a1": 10 ** (12 + offset),
            "Log a1~": 12 + offset,
            "Log a2~": 10 ** (16 - offset),
        }

    curves = load_rows(offset_row("outside", 0.0009), offset_row("inside", 0.0004))
    assert curves["Curve Label"].tolist() == ["inside"]
    assert "outside" in caplog.text and "knee" in caplog.text


@pytest.mark.parametrize(
    "environment,table",
    [
        ("In Air", "2-1"),
        ("Seawater CP", "2-2"),
        ("Free Corrosion", "2-3"),
    ],
)
def test_archive_2011_cites_only_verified_classes(environment, table, caplog):
    curves = load_curve_data(ARCHIVE)
    rows = curves[
        (curves.Code == "DnV")
        & (curves.Year == 2011)
        & (curves.Environment == environment)
    ]
    assert set(rows.Reference) == {f"DNV-RP-C203 October 2011, Table {table}"}
    # DNV-RP-C203 October 2011, section 2.4, Tables 2-1 to 2-3.
    # Literal coverage excludes T, whose basis is outside the verified module.
    assert len(rows) == 14
    assert sorted(rows.Curve) == [
        "B1", "B2", "C", "C1", "C2", "D", "E", "F", "F1", "F3",
        "G", "W1", "W2", "W3",
    ]
    assert any(
        f"DnV 2011 T {environment}" in message and "basis" in message
        for message in caplog.messages
    )


def test_unidentified_archive_dnv_row_is_excluded(caplog):
    curves = load_curve_data(ARCHIVE)
    assert "DnV 2001  No Info" not in set(curves["Curve Label"])
    assert any(
        "DnV 2001  No Info" in msg and "reference" in msg.lower()
        for msg in caplog.messages
    )


def test_2011_basis_checks_coefficients_before_citing(caplog):
    row = {
        **BILINEAR,
        "Curve Label": "off-table",
        "Code": "DnV",
        "Year": 2011,
        "Curve": "C2",
        "Material": "Carbon Steel",
        "Environment": "Seawater CP",
    }
    assert load_rows(row).empty
    assert "off-table" in caplog.text and "basis" in caplog.text
