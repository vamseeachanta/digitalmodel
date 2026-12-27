"""Exit status of the marine_analysis CLI after #6599 (after-merge read).

#6599 made ``extract --type hydro``, ``extract --type mooring`` and
``validate`` reachable, but each returned 0 even when it had failed:
hydro wrote demonstration sample coefficients for an unreadable workbook,
mooring printed [ERROR] for missing sheets, and validate ignored a FAILED
module. These tests build small real workbooks and check that a failure
gives a nonzero exit status and, for hydro, writes no coefficients.
"""

from __future__ import annotations

import datetime as dt
import json
import math
import subprocess
import sys

import numpy as np
import openpyxl
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_analysis import __main__ as cli
from digitalmodel.marine_ops.marine_analysis.extraction import (
    extract_hydro,
    extract_mooring,
)

# --- hydro ---------------------------------------------------------------


@pytest.fixture
def no_charts(monkeypatch):
    """Skip the slow chart, animation and HTML steps of the hydro pipeline."""
    cls = extract_hydro.HydrodynamicCoefficientExtractor
    for name in ("plot_frequency_response_curves", "plot_critical_damping_ratios",
                 "plot_coupling_network", "plot_natural_periods",
                 "create_heatmap_animation", "plot_heatmap_at_frequency",
                 "generate_html_report"):
        monkeypatch.setattr(cls, name, lambda self, *a, **k: None)


def _hydro_book(path, rows, sheet="Damping"):
    wb = openpyxl.Workbook()
    ws = wb.active
    ws.title = sheet
    ws.append(["omega"] + [f"A{i}{i}" for i in range(1, 7)]
              + [f"B{i}{i}" for i in range(1, 7)])
    for row in rows:
        ws.append(row)
    wb.save(path)
    return path


def _extract_hydro(src, out):
    return cli.main(["extract", "--type", "hydro", "--input", str(src),
                     "--output", str(out)])


def test_hydro_empty_file_fails_without_sample_data(monkeypatch, tmp_path, no_charts):
    monkeypatch.chdir(tmp_path)
    src = tmp_path / "book.xlsx"
    src.write_bytes(b"")
    out = tmp_path / "out"
    assert _extract_hydro(src, out) == 1
    assert not list(out.glob("*.csv"))


def test_hydro_workbook_without_damping_sheet_fails(monkeypatch, tmp_path, no_charts):
    monkeypatch.chdir(tmp_path)
    src = _hydro_book(tmp_path / "book.xlsx", [[0.5] + [1.0] * 12], sheet="Other")
    out = tmp_path / "out"
    assert _extract_hydro(src, out) == 1
    assert not list(out.glob("*.csv"))


def test_hydro_header_only_sheet_fails_before_writing(monkeypatch, tmp_path, no_charts):
    monkeypatch.chdir(tmp_path)
    src = _hydro_book(tmp_path / "book.xlsx", [])
    out = tmp_path / "out"
    assert _extract_hydro(src, out) == 1
    assert not (out / "frequencies.csv").exists()


@pytest.mark.parametrize("given", ["", "."])
def test_hydro_empty_or_folder_input_is_a_usage_error(monkeypatch, tmp_path, given):
    monkeypatch.chdir(tmp_path)
    assert _extract_hydro(given, tmp_path / "out") == 2
    assert not (tmp_path / "out").exists()


def test_hydro_reads_the_given_values_not_sample_data(monkeypatch, tmp_path, no_charts):
    monkeypatch.chdir(tmp_path)
    # omega = 0.5 and 2 rad/s; A11 and B33 given, other diagonal terms 1.
    rows = [[0.5, 1234.5, 1, 1, 1, 1, 1, 1, 1, 67.25, 1, 1, 1],
            [2, 999, 1, 1, 1, 1, 1, 1, 1, 8, 1, 1, 1]]
    src = _hydro_book(tmp_path / "book.xlsx", rows)
    out = tmp_path / "out"
    assert _extract_hydro(src, out) == 0
    freq = pd.read_csv(out / "frequencies.csv")
    assert freq["Frequency_rad_s"].tolist() == [0.5, 2.0]
    # Period = 2*pi/omega: 2*pi/0.5 = 12.566370..., 2*pi/2 = 3.141592...
    assert freq["Period_s"].tolist() == pytest.approx([12.566370614, 3.141592654])
    a = pd.read_csv(out / "added_mass_omega_0.5000.csv", index_col=0)
    b = pd.read_csv(out / "damping_omega_0.5000.csv", index_col=0)
    assert a.loc["Surge", "Surge"] == 1234.5
    assert b.loc["Heave", "Heave"] == 67.25
    assert len(list(out.glob("added_mass_omega_*.csv"))) == 2


@pytest.mark.parametrize("omega", [True, False, "NaN", "inf"])
def test_hydro_no_numeric_frequency_fails(monkeypatch, tmp_path, no_charts, omega):
    monkeypatch.chdir(tmp_path)
    src = _hydro_book(tmp_path / "book.xlsx", [[omega] + [1] * 12])
    out = tmp_path / "out"
    assert _extract_hydro(src, out) == 1
    assert not (out / "frequencies.csv").exists()


def test_hydro_module_main_no_sample_needs_excel():
    assert extract_hydro.main(["--no-sample"]) == 2


def test_hydro_report_never_installs_plotly(monkeypatch, tmp_path):
    """A missing plotly is reported, not installed (harness rule 4)."""
    monkeypatch.chdir(tmp_path)
    monkeypatch.setitem(sys.modules, "plotly", None)
    monkeypatch.setitem(sys.modules, "plotly.graph_objects", None)

    def refuse(*a, **k):
        raise AssertionError(f"subprocess.run called: {a}")

    monkeypatch.setattr(subprocess, "run", refuse)
    ex = extract_hydro.HydrodynamicCoefficientExtractor(
        excel_path="unused.xlsx", output_dir=str(tmp_path / "out"))
    ex.create_sample_data()
    report = ex.generate_html_report()
    assert report.is_file()


# --- mooring -------------------------------------------------------------

CHAIN_HEADER = ["Chain Brand", "Chain Type", "Diameter", "Weight per Unit Length",
                "Minimum Breaking Strength", "Equivalent Cross-Sectional Area",
                "Young's Modulus", "E*A Value"]
CHAIN_UNITS = ["", "", "mm", "kg/m", "N", "m2", "Pa", "N"]


WIRE_DATA = [[76, 25.3, 5000]]
LINE_DATA = [["Polyester", 160, 9000]]


def _mooring_book(path, chain_rows, wire=True, line=True, chain_header=CHAIN_HEADER,
                  wire_data=WIRE_DATA, line_data=LINE_DATA, title=None):
    wb = openpyxl.Workbook()
    ws = wb.active
    ws.title = "Mooring Chain Data"
    ws.cell(row=1, column=1, value="Chain data")
    for col, (name, unit) in enumerate(zip(chain_header, CHAIN_UNITS), start=1):
        ws.cell(row=22, column=col, value=name)
        ws.cell(row=23, column=col, value=unit)
    for r, row in enumerate(chain_rows, start=24):
        for col, value in enumerate(row, start=1):
            ws.cell(row=r, column=col, value=value)
    if wire:
        w = wb.create_sheet("Mooring Wire Data (2)")
        if title:
            w.append([title])
        w.append(["Diameter", "Weight", "Breaking Load"])
        w.append(["mm", "kg/m", "kN"])
        for row in wire_data:
            w.append(row)
    if line:
        s = wb.create_sheet("Mooring Line Data")
        s.append(["Material", "Diameter", "Breaking Load"])
        s.append(["", "mm", "kN"])
        for row in line_data:
            s.append(row)
    wb.save(path)
    return path


# One chain row: 76 mm, MBL 6,000,000 N, EA 600,000,000 N.
CHAIN_ROW = ["Brand", "R4", 76, 115.0, 6.0e6, 9.07e-3, 6.6e10, 6.0e8]


def _extract_mooring(src, out):
    return cli.main(["extract", "--type", "mooring", "--input", str(src),
                     "--output", str(out)])


def test_mooring_complete_workbook_passes(tmp_path):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW])
    out = tmp_path / "out"
    assert _extract_mooring(src, out) == 0
    chain = pd.read_csv(out / "chain_properties.csv")
    # 6.0e6 N / 1000 = 6000 kN; 6.0e8 N / 1000 = 600000 kN.
    assert chain["mbl_kn"].tolist() == [6000.0]
    assert chain["ea_kn"].tolist() == [600000.0]
    assert len(pd.read_csv(out / "wire_properties.csv")) == 1
    assert len(pd.read_csv(out / "line_properties.csv")) == 1


@pytest.mark.parametrize("count", [True, "1", 1.5])
def test_mooring_requires_integer_counts(monkeypatch, tmp_path, count):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW])
    monkeypatch.setattr(extract_mooring, "extract_chain_database", lambda *_: count)
    assert _extract_mooring(src, tmp_path / "out") == 1


def test_mooring_chain_sheet_only_fails(tmp_path, capsys):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW], wire=False, line=False)
    assert _extract_mooring(src, tmp_path / "out") == 1
    assert "[OK] Extraction complete!" not in capsys.readouterr().out


@pytest.mark.parametrize("mbl", [None, float("nan")])
def test_mooring_zero_components_fails(tmp_path, mbl):
    row = list(CHAIN_ROW)
    row[4] = mbl  # blank / NaN MBL: the row is dropped, leaving 0 chain rows
    src = _mooring_book(tmp_path / "book.xlsx", [row], wire=False, line=False)
    assert _extract_mooring(src, tmp_path / "out") == 1


def test_mooring_empty_chain_sheet_fails_even_with_wire_and_line(tmp_path):
    row = list(CHAIN_ROW)
    row[4] = None
    src = _mooring_book(tmp_path / "book.xlsx", [row])
    assert _extract_mooring(src, tmp_path / "out") == 1


def test_mooring_missing_mbl_column_fails(tmp_path):
    header = [h if h != "Minimum Breaking Strength" else "Other" for h in CHAIN_HEADER]
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW], chain_header=header)
    assert _extract_mooring(src, tmp_path / "out") == 1


@pytest.mark.parametrize("empty", ["wire", "line"])
def test_mooring_header_and_units_only_sheet_fails(tmp_path, capsys, empty):
    # A template sheet: header row + units row, 0 data rows. The units row
    # must not be counted as a component (round-2 review point 1).
    kwargs = {"wire_data": []} if empty == "wire" else {"line_data": []}
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW], **kwargs)
    assert _extract_mooring(src, tmp_path / "out") == 1
    assert "[OK] Extraction complete!" not in capsys.readouterr().out


def test_mooring_title_above_wire_header_fails_with_no_data(tmp_path):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW], wire_data=[],
                        title="Wire rope data")
    assert _extract_mooring(src, tmp_path / "out") == 1


def test_mooring_title_above_wire_header_skips_units_row(tmp_path):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW], title="Wire rope data")
    out = tmp_path / "out"
    assert _extract_mooring(src, out) == 0
    wire = pd.read_csv(out / "wire_properties.csv")
    # 1 data row, read as numbers: the units row ["mm", "kg/m", "kN"] is gone.
    assert wire.values.tolist() == [[76.0, 25.3, 5000.0]]


def test_mooring_empty_input_string_is_a_usage_error(monkeypatch, tmp_path):
    monkeypatch.chdir(tmp_path)
    assert _extract_mooring("", tmp_path / "out") == 2


def test_mooring_main_returns_int_and_handles_none(tmp_path):
    assert extract_mooring.main(excel_path=None, output_dir=str(tmp_path)) == 1
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW])
    status = extract_mooring.main(excel_path=str(src), output_dir=str(tmp_path / "o"))
    assert type(status) is int and status == 0


def test_mooring_sheet_extractors_keep_lenient_default(tmp_path):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW], wire=False)
    csv = tmp_path / "w.csv"
    assert extract_mooring.extract_wire_database(str(src), str(csv)) == 0
    with pytest.raises(ValueError):
        extract_mooring.extract_wire_database(str(src), str(csv), strict=True)


# Round-3 review: a row counts as a component only when one of its first 3
# cells is a number. Unit text inside a data row must not drop the row, and
# a units row in any units (or a footnote) must not count as a component.

def _sheet_book(path, sheet, rows):
    wb = openpyxl.Workbook()
    ws = wb.active
    ws.title = sheet
    for row in rows:
        ws.append(row)
    wb.save(path)
    return str(path)


WIRE_SHEET = "Mooring Wire Data (2)"
LINE_SHEET = "Mooring Line Data"
WIRE_HEADER = ["Diameter", "Weight", "Breaking Load", "Description"]
LINE_HEADER = ["Material", "Diameter", "Breaking Load"]


def test_wire_first_data_row_with_unit_text_is_kept(tmp_path):
    # Title row, header, no units row, 2 data rows; the first names "76 mm".
    src = _sheet_book(tmp_path / "w.xlsx", WIRE_SHEET, [
        ["Wire rope data"], WIRE_HEADER,
        [76, 25.3, 5000, "6x36 IWRC 76 mm"], [84, 30.0, 6000, "spiral"]])
    csv = tmp_path / "w.csv"
    assert extract_mooring.extract_wire_database(src, str(csv), strict=True) == 2
    assert pd.read_csv(csv)["Diameter"].tolist() == [76, 84]


def test_line_data_row_holding_kn_text_is_kept(tmp_path):
    # "Unknown" contains "kn"; it is a material name, not a units row.
    src = _sheet_book(tmp_path / "l.xlsx", LINE_SHEET,
                      [LINE_HEADER, ["Unknown", 160, 9000]])
    csv = tmp_path / "l.csv"
    assert extract_mooring.extract_line_database(src, str(csv), strict=True) == 1
    assert pd.read_csv(csv).values.tolist() == [["Unknown", 160, 9000]]


@pytest.mark.parametrize("units", [
    ["in", "lb/ft", "kips"],
    ["m", "te/m", "te"],
    ["MM", "KG/M", "T"],
])
def test_wire_header_and_non_metric_units_only_fails(tmp_path, units):
    src = _sheet_book(tmp_path / "w.xlsx", WIRE_SHEET, [WIRE_HEADER[:3], units])
    csv = tmp_path / "w.csv"
    assert extract_mooring.extract_wire_database(src, str(csv), strict=True) == 0


def test_line_header_units_and_footnote_only_fails(tmp_path):
    src = _sheet_book(tmp_path / "l.xlsx", LINE_SHEET, [
        LINE_HEADER, ["", "mm", "kN"], ["Source: catalogue"]])
    csv = tmp_path / "l.csv"
    assert extract_mooring.extract_line_database(src, str(csv), strict=True) == 0


def test_mooring_imperial_units_template_exits_1(tmp_path, capsys):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW])
    wb = openpyxl.load_workbook(src)
    del wb[WIRE_SHEET]
    w = wb.create_sheet(WIRE_SHEET)
    w.append(WIRE_HEADER[:3])
    w.append(["in", "lb/ft", "kips"])
    wb.save(src)
    assert _extract_mooring(src, tmp_path / "out") == 1
    assert "[OK] Extraction complete!" not in capsys.readouterr().out


def test_wire_rows_keep_numpy_and_nan_cells(tmp_path):
    # int32 cells, a NaN-led row with a number in column 2, and a row with
    # NaN in all first 3 cells (dropped) alongside a fully missing column.
    src = _sheet_book(tmp_path / "w.xlsx", WIRE_SHEET, [
        WIRE_HEADER + ["Empty"], ["mm", "kg/m", "kN"],
        [int(np.int32(76)), 25.3, 5000, "a", None],
        [None, 30.0, None, "b", None],
        [None, None, None, "note", None]])
    csv = tmp_path / "w.csv"
    assert extract_mooring.extract_wire_database(src, str(csv), strict=True) == 2
    df = pd.read_csv(csv)
    assert df["Description"].tolist() == ["a", "b"]
    assert df["Empty"].isna().all()



# Round-4 review: a date stamp or a TRUE/FALSE flag is not a number, even
# when its column is all dates (datetime64) or all booleans.

def test_wire_header_and_date_stamp_only_gives_0(tmp_path):
    src = _sheet_book(tmp_path / "w.xlsx", WIRE_SHEET, [
        WIRE_HEADER[:3], ["Revised:", dt.date(2026, 1, 5)]])
    csv = tmp_path / "w.csv"
    assert extract_mooring.extract_wire_database(src, str(csv), strict=True) == 0


def test_line_header_and_date_alone_gives_0(tmp_path):
    src = _sheet_book(tmp_path / "l.xlsx", LINE_SHEET, [
        LINE_HEADER, [dt.datetime(2026, 1, 5, 9, 30)], [dt.date(2026, 2, 1)]])
    csv = tmp_path / "l.csv"
    assert extract_mooring.extract_line_database(src, str(csv), strict=True) == 0


def test_wire_header_and_bool_flag_only_gives_0(tmp_path):
    src = _sheet_book(tmp_path / "w.xlsx", WIRE_SHEET, [
        WIRE_HEADER[:3], ["Checked", True], ["Approved", False]])
    csv = tmp_path / "w.csv"
    assert extract_mooring.extract_wire_database(src, str(csv), strict=True) == 0


@pytest.mark.parametrize("sheet", [WIRE_SHEET, LINE_SHEET])
def test_mooring_flags_with_blanks_and_numbers(tmp_path, sheet):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW])
    wb = openpyxl.load_workbook(src)
    ws = wb[sheet]
    ws.delete_rows(2, 2)
    ws.append(["Checked", True])
    ws.append(["Approved", False])
    ws.append(["Note"])
    wb.save(src)
    out = tmp_path / "out"
    assert _extract_mooring(src, out) == 1

    # Excel flags and the numbers 0 and 1 compare equal in Python.
    ws.append(["A", 0])
    ws.append(["B", 1])
    wb.save(src)
    assert _extract_mooring(src, out) == 0
    csv = "wire_properties.csv" if sheet == WIRE_SHEET else "line_properties.csv"
    assert pd.read_csv(out / csv).iloc[:, 0].tolist() == ["A", "B"]


def test_mooring_wire_date_stamp_only_exits_1(tmp_path, capsys):
    src = _mooring_book(tmp_path / "book.xlsx", [CHAIN_ROW])
    wb = openpyxl.load_workbook(src)
    del wb[WIRE_SHEET]
    w = wb.create_sheet(WIRE_SHEET)
    w.append(WIRE_HEADER[:3])
    w.append(["Revised:", dt.date(2026, 1, 5)])
    wb.save(src)
    assert _extract_mooring(src, tmp_path / "out") == 1
    assert "[OK] Extraction complete!" not in capsys.readouterr().out


@pytest.mark.parametrize("value, expected", [
    (76, True), (np.int32(76), True), (25.3, True), (np.float32(2.5), True),
    (" 76 ", True), ("1e3", True),
    (float("nan"), False), (None, False), (pd.NA, False), (pd.NaT, False),
    (True, False), (np.bool_(False), False),
    (pd.Timestamp("2026-01-05"), False), (dt.date(2026, 1, 5), False),
    (dt.time(9, 30), False), (pd.Timedelta(0), False), (np.timedelta64(0), False),
    ("", False), ("  ", False), ("mm", False), ("nan", False), (1 + 2j, False),
])
def test_holds_number_cells(value, expected):
    assert extract_mooring._holds_number(value) is expected


def test_component_rows_on_zero_rows_and_one_column():
    assert len(extract_mooring._component_rows(pd.DataFrame({"a": []}))) == 0
    one = pd.DataFrame({"a": [np.int32(1), np.nan, "x"]})
    assert extract_mooring._component_rows(one)["a"].tolist() == [1]

# --- validate ------------------------------------------------------------


@pytest.fixture
def fast_validator(monkeypatch):
    from digitalmodel.marine_ops.marine_analysis.validation import validate_phase2

    cls = validate_phase2.Phase2Validator
    for name in ("create_validation_charts", "generate_html_dashboard",
                 "export_statistics_to_csv"):
        monkeypatch.setattr(cls, name, lambda self, *a, **k: None)
    return validate_phase2


def _force_failed(monkeypatch, module, method):
    real = getattr(module.Phase2Validator, method)

    def failed(self, ref):
        results = real(self, ref)
        results["passed"] = False
        return results

    monkeypatch.setattr(module.Phase2Validator, method, failed)


@pytest.mark.parametrize("method", ["validate_hydro_coefficients",
                                    "validate_ocimf_module"])
def test_validate_exits_1_when_a_module_failed(monkeypatch, tmp_path,
                                               fast_validator, method, capsys):
    _force_failed(monkeypatch, fast_validator, method)
    assert cli.main(["validate", "--output", str(tmp_path)]) == 1
    assert "FAILED" in capsys.readouterr().out


def test_validate_exits_0_when_both_modules_passed(tmp_path, fast_validator, capsys):
    assert cli.main(["validate", "--output", str(tmp_path)]) == 0
    out = capsys.readouterr().out
    assert "OCIMF: PASSED" in out and "Hydro: PASSED" in out


HYDRO_STATS = {"added_mass": {"max_error": 1.0}, "damping": {"max_error": 2.0}}


@pytest.mark.parametrize("passed, stats, expected", [
    (True, {"max_error": 0.5}, True),
    (np.True_, {"max_error": np.float64(0.5)}, True),
    (False, {"max_error": 0.5}, False),
    (np.False_, {"max_error": 0.5}, False),
    (np.int64(1), {"max_error": 0.5}, False),   # not a boolean verdict
    (1, {"max_error": 0.5}, False),
    ("True", {"max_error": 0.5}, False),
    (True, {"max_error": math.nan}, False),     # statistic not evaluated
    (True, {"max_error": None}, False),
    (True, {}, False),                          # governing statistic missing
    (True, {"max_error": "n/a"}, False),
])
def test_module_passed_needs_a_real_verdict(fast_validator, passed, stats, expected):
    results = {"passed": passed, "statistics": stats}
    assert fast_validator._module_passed(results, fast_validator.OCIMF_GOVERNING) is expected


@pytest.mark.parametrize("error", [
    True, np.False_, -1, math.inf, 1e200, np.timedelta64(0), np.array([0, 1]),
])
def test_module_rejects_invalid_max_error(fast_validator, error):
    results = {"passed": True, "statistics": {"max_error": error}}
    assert not fast_validator._module_passed(results, fast_validator.OCIMF_GOVERNING)


@pytest.mark.parametrize("key, limit", [(None, 1.0), ("added_mass", 5.0), ("damping", 5.0)])
def test_suite_checks_error_limits_even_with_true_verdict(fast_validator, tmp_path, key, limit):
    validator = fast_validator.Phase2Validator(output_dir=str(tmp_path))
    validator.ocimf_results = {"passed": True, "statistics": {"max_error": 0.0}}
    validator.hydro_results = {"passed": True, "statistics": {
        "added_mass": {"max_error": 0.0}, "damping": {"max_error": 0.0}}}
    stats = (validator.hydro_results["statistics"][key] if key
             else validator.ocimf_results["statistics"])
    stats["max_error"] = limit
    assert validator.suite_passed()
    stats["max_error"] = limit + 0.00004
    assert not validator.suite_passed()
    assert "PASSED" not in fast_validator._module_badge(
        validator.hydro_results if key else validator.ocimf_results,
        fast_validator.HYDRO_GOVERNING if key else fast_validator.OCIMF_GOVERNING)
    summary = validator.export_json_summary()
    assert json.loads(summary.read_text())["hydro" if key else "ocimf"]["passed"] is False


def test_module_passed_missing_key_and_hydro_nesting(fast_validator):
    assert fast_validator._module_passed({}, fast_validator.OCIMF_GOVERNING) is False
    hydro = {"passed": True, "statistics": HYDRO_STATS}
    assert fast_validator._module_passed(hydro, fast_validator.HYDRO_GOVERNING) is True
    hydro_nan = {"passed": True, "statistics": {
        "added_mass": {"max_error": 1.0}, "damping": {"max_error": math.nan}}}
    assert fast_validator._module_passed(hydro_nan, fast_validator.HYDRO_GOVERNING) is False


# --- CLI status helper ---------------------------------------------------


@pytest.mark.parametrize("code, expected", [
    (0, 0), (np.int64(0), 0), (np.int32(0), 0),
    (1, 1), (np.int64(1), 1), (2, 1),
    (None, 1), (False, 1), (0.0, 1), (math.nan, 1), (np.timedelta64(0), 1),
])
def test_status_is_zero_only_for_integer_zero(code, expected):
    assert cli._status(code) == expected


def test_folder_as_input_is_a_usage_error(tmp_path):
    assert cli.main(["analyze", "--input", str(tmp_path)]) == 2
