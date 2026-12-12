"""Regression tests for the archive-format CSV at the calculation boundary.

Literal class-C expectations use DNV-RP-C203, October 2011, Tables 2-1 and 2-2.
"""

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


# Expected table values: DNV-RP-C203, October 2011, Tables 2-1 and 2-2.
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
    assert curve["S0 (Mpa)"] == 73.1
    assert curve["Reference"] == "DNV-RP-C203 October 2011, Table 2-1"


@pytest.mark.parametrize("field,value", [
    ("# of Slopes", 1), ("m1", 4), ("a1", 1e13), ("Log a1~", 13),
    ("Transfer Cycles 1", 1e5), ("Log a2~", 1e20), ("m2", 6),
])
def test_class_c_completion_rejects_conflicting_values(monkeypatch, field, value):
    row = {
        "Curve Label": "conflict", "Code": "DnV", "Year": 2011,
        "Curve": "C", "Environment": "In Air", "# of Slopes": 2, field: value,
    }
    assert read_rows(monkeypatch, row).empty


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


@pytest.mark.parametrize("slope", [3, -3])
@pytest.mark.parametrize("placeholders", [{}, {"m2": 0}, {
    "m2": 0, "m3": 0, "m4": 0,
    "Transfer Cycles 1": 0, "Transfer Cycles 2": 0, "Transfer Cycles 3": 0,
}])
def test_signed_single_slope_is_preserved_in_mixed_csv(monkeypatch, slope, placeholders):
    simple = {
        "Curve Label": "simple", "# of Slopes": 1, "a1": 1e12, "m1": slope,
        **placeholders,
    }
    curves = read_rows(monkeypatch, simple, CONTINUOUS)
    assert list(curves["Curve Label"]) == ["simple", "continuous"]
    assert tuple(curves.loc[0, ["# of Slopes", "a1", "m1"]]) == (1, 1e12, slope)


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


def test_extra_third_branch_is_not_silently_discarded(monkeypatch):
    bad = {
        **CONTINUOUS, "Curve Label": "ambiguous",
        "Transfer Cycles 2": 1e11, "Transfer Stress 2 (Mpa)": 10,
        "Log a3~": 1e15, "m3": 4,
    }
    curves = read_rows(monkeypatch, bad, CONTINUOUS)
    assert list(curves["Curve Label"]) == ["continuous"]


def test_parallel_branches_with_no_intersection_are_excluded(monkeypatch):
    row = {**CONTINUOUS, "Log a2~": 1.001e12, "m2": 3}
    assert read_rows(monkeypatch, row).empty


def test_excluded_curve_has_clear_lookup_error(monkeypatch):
    data = StringIO(pd.DataFrame([
        {**CONTINUOUS, "Curve Label": "unresolved", "Log a2~": 1e14}
    ]).to_csv(index=False))
    monkeypatch.setattr(fa.wwy, "get_library_filename", lambda _: data)
    with pytest.raises(ValueError, match="No usable S-N curve for 'unresolved'"):
        fa.FatigueAnalysis().get_fatigue_curve(config("test.csv", "unresolved"))


def test_csv_text_year_still_selects_verified_class_c(monkeypatch):
    other = {**CONTINUOUS, "Year": "unknown"}
    archive = pd.read_csv(ARCHIVE)
    dnv = archive.loc[archive["Curve Label"] == "DnV 2011 C In Air"].iloc[0].to_dict()
    dnv.update({"Year": "2011", "m2": 100000})
    curves = read_rows(monkeypatch, other, dnv)
    assert curves.iloc[1]["m2"] == 5


def test_missing_legacy_branch_count_cannot_bypass_validation(monkeypatch):
    partial = CONTINUOUS.copy()
    del partial["# of Slopes"]
    with pytest.raises(ValueError, match="# of Slopes"):
        read_rows(monkeypatch, partial)


def test_signed_single_slope_with_populated_branch_is_excluded(monkeypatch):
    row = {
        "Curve Label": "contradictory",
        "# of Slopes": 1,
        "a1": 1e12,
        "m1": -3,
        "m2": 100000,
        "Transfer Cycles 1": 1e6,
    }
    curves = read_rows(monkeypatch, row, CONTINUOUS)
    assert list(curves["Curve Label"]) == ["continuous"]


def test_explicit_titanium_cannot_inherit_class_c_steel_data(monkeypatch):
    titanium = {
        "Code": "DnV",
        "Year": 2011,
        "Curve": "C",
        "Material": "Titanium",
        "Environment": "In Air",
        "# of Slopes": 2,
        "Curve Label": "missing data",
    }
    supplied = {**CONTINUOUS, **titanium, "Curve Label": "supplied data"}
    # A 2011 DnV row is verified against a C203 steel class or refused; a
    # titanium row matches no such class, with or without supplied data.
    assert read_rows(monkeypatch, titanium, supplied).empty


@pytest.mark.parametrize("code,year", [("DNV", "2011"), ("DnV", "2011.0")])
def test_mixed_csv_dnv_material_check_survives_text_variants(monkeypatch, code, year):
    titanium = {
        **CONTINUOUS, "Curve Label": "titanium", "Code": code, "Year": year,
        "Curve": "C", "Material": "Titanium", "Environment": "In Air",
    }
    curves = read_rows(monkeypatch, titanium, {**CONTINUOUS, "Year": "unknown"})
    assert list(curves["Curve Label"]) == ["continuous"]


def test_transfer_cycles_identify_legacy_csv_without_intercept_header(monkeypatch):
    row = {"Curve Label": "partial", "m1": 3, "m2": 100000, "Transfer Cycles 1": 1e6}
    with pytest.raises(ValueError, match="# of Slopes"):
        read_rows(monkeypatch, row)


def test_predictions_must_agree_with_each_other_at_knee(monkeypatch):
    def offset_branches(label, offset):
        return {
            **CONTINUOUS,
            "Curve Label": label,
            "a1": 10 ** (12 + offset),
            "Log a1~": 12 + offset,
            "Log a2~": 10 ** (16 - offset),
        }

    curves = read_rows(
        monkeypatch, offset_branches("outside", 0.0009), offset_branches("inside", 0.0004)
    )
    assert list(curves["Curve Label"]) == ["inside"]


def test_archive_dnv_2011_references_cover_only_established_classes():
    from digitalmodel.fatigue.c203_sn_tables import CLASSES

    curves = fa.FatigueAnalysis().get_fatigue_curve_data(config(ARCHIVE))
    dnv = curves[(curves["Code"] == "DnV") & (curves["Year"] == 2011)]
    for environment, table in (
        ("In Air", "2-1"), ("Seawater CP", "2-2"), ("Free Corrosion", "2-3")
    ):
        group = dnv[dnv["Environment"] == environment]
        assert set(group["Curve"]) == set(CLASSES)
        assert set(group["Reference"]) == {f"DNV-RP-C203 October 2011, Table {table}"}


def test_archive_classless_curve_requires_a_reference(monkeypatch):
    row = {**CONTINUOUS, "Code": "synthetic", "Curve": None}
    uncited = {**row, "Curve Label": "uncited", "Reference": None}
    cited = {**row, "Curve Label": "cited", "Reference": "synthetic source"}
    curves = read_rows(monkeypatch, uncited, cited)
    assert list(curves["Curve Label"]) == ["cited"]


def test_conflicting_reference_requires_matching_table_values(monkeypatch):
    row = {
        **CONTINUOUS,
        "Code": "DnV",
        "Year": 2011,
        "Material": "Carbon Steel",
        "Curve": "C2",
        "Environment": "Seawater CP",
        "Reference": "API-RP-2A-LRFD",
    }
    assert read_rows(monkeypatch, row).empty


@pytest.mark.parametrize("field", ["S0 (Mpa)", "Transfer Stress 1 (Mpa)"])
@pytest.mark.parametrize("value", [200, 0, None, "invalid"])
@pytest.mark.parametrize("curve_class", ["C", "C2"])
def test_dnv_reference_requires_matching_stress_values(monkeypatch, field, value, curve_class):
    archive = pd.read_csv(ARCHIVE)
    label = f"DnV 2011 {curve_class} Seawater CP"
    row = archive.loc[archive["Curve Label"] == label].iloc[0].to_dict()
    assert "DNV-RP-C203" in read_rows(monkeypatch, row).iloc[0]["Reference"]
    curves = read_rows(monkeypatch, {**row, field: value})
    if curve_class == "C" and value is None:
        # A blank class C stress is not supplied; the verified record completes it.
        assert curves.iloc[0]["Reference"] == "DNV-RP-C203 October 2011, Table 2-2"
    else:
        assert curves.empty


def test_header_whitespace_is_stripped(monkeypatch):
    row = {f" {field} ": value for field, value in CONTINUOUS.items()}
    curves = read_rows(monkeypatch, row)
    assert list(curves["Curve Label"]) == ["continuous"]
    assert curves.iloc[0]["Log a2~"] == 16


def test_empty_trailing_csv_columns_do_not_duplicate_a_named_header(monkeypatch):
    text = pd.DataFrame([CONTINUOUS]).to_csv(index=False)
    padded = "\n".join(line + ",," for line in text.splitlines())
    monkeypatch.setattr(fa.wwy, "get_library_filename", lambda _: StringIO(padded))
    curves = fa.FatigueAnalysis().get_fatigue_curve_data(config("test.csv"))
    assert curves.iloc[0]["Log a2~"] == 16
    monkeypatch.setattr(fa.wwy, "get_library_filename", lambda _: StringIO(padded + "4"))
    with pytest.raises(ValueError, match="blank trailing header"):
        fa.FatigueAnalysis().get_fatigue_curve_data(config("test.csv"))


@pytest.mark.parametrize("header", ["Transfer Cycles 1 ", "transfer cycles 1"])
def test_partial_legacy_header_cannot_bypass_validation(monkeypatch, header):
    row = {"Curve Label": "partial", "m1": 3, "m2": 100000, header: 1e6}
    with pytest.raises(ValueError, match="# of Slopes|header"):
        read_rows(monkeypatch, row)


@pytest.mark.parametrize("header", ["transfer cycles 1", "LOG A2~", "M2"])
def test_case_mismatched_headers_are_rejected(monkeypatch, header):
    row = {**CONTINUOUS, header: 1e6}
    with pytest.raises(ValueError, match="header"):
        read_rows(monkeypatch, row)


@pytest.mark.parametrize("duplicate", ["m2", " m2 ", "M2", "Curve Label"])
@pytest.mark.parametrize("file_source", [False, True])
def test_duplicate_headers_are_rejected_before_pandas_renames_them(
    monkeypatch, tmp_path, duplicate, file_source
):
    columns = [*CONTINUOUS, duplicate]
    data = StringIO(pd.DataFrame([[*CONTINUOUS.values(), 0]], columns=columns).to_csv(index=False))
    if file_source:
        path = tmp_path / "curves.csv"
        path.write_text(data.getvalue())
        data = path
    monkeypatch.setattr(fa.wwy, "get_library_filename", lambda _: data)
    with pytest.raises(ValueError, match="[Dd]uplicate.*header"):
        fa.FatigueAnalysis().get_fatigue_curve_data(config("test.csv"))


def test_simple_schema_without_branch_count_preserves_numeric_types(monkeypatch):
    row = {"Curve Label": "simple", "a1": 1e12, "m1": -3, "Transfer Cycles 1": 0}
    assert read_rows(monkeypatch, row).to_dict("records") == [row]


@pytest.mark.parametrize("value", [0, "-", None])
def test_simple_schema_without_count_allows_empty_intercept(monkeypatch, value):
    row = {"Curve Label": "simple", "a1": 1e12, "m1": -3, "Log a2~": value}
    assert read_rows(monkeypatch, row).iloc[0]["m1"] == -3


@pytest.mark.parametrize("header", ["M2", " m2 "])
def test_slope_only_header_cannot_hide_active_branch(monkeypatch, header):
    row = {"Curve Label": "partial", "a1": 1e12, "m1": 3, header: 100000}
    with pytest.raises(ValueError, match="header|# of Slopes"):
        read_rows(monkeypatch, row)


@pytest.mark.parametrize("text", ["name,a,m,,\nx,1e12,3,,\n", "curve,code,a,m\nx,y,1e12,3\n"])
def test_other_schema_headers_are_not_checked_or_changed(monkeypatch, text):
    monkeypatch.setattr(fa.wwy, "get_library_filename", lambda _: StringIO(text))
    curves = fa.FatigueAnalysis().get_fatigue_curve_data(config("test.csv"))
    pd.testing.assert_frame_equal(curves, pd.read_csv(StringIO(text)))


def test_partial_class_c_row_completes_beside_supplied_stresses(monkeypatch):
    partial = {
        "Curve Label": "DnV 2011 C In Air",
        "Code": "DnV",
        "Year": 2011,
        "Curve": "C",
        "Environment": "In Air",
        "# of Slopes": 2,
    }
    curves = read_rows(monkeypatch, partial, {**CONTINUOUS, "S0 (Mpa)": 50})
    assert list(curves["Curve Label"]) == ["DnV 2011 C In Air", "continuous"]
    assert curves.iloc[0]["Log a1~"] == 12.592


def test_coded_rows_without_citation_columns_are_kept(monkeypatch):
    curves = read_rows(monkeypatch, {**CONTINUOUS, "Code": "ABS"})
    assert list(curves["Curve Label"]) == ["continuous"]
