"""Synthetic Excel inputs with known sheet coordinates and force units."""

import json
from pathlib import Path

import numpy as np
import openpyxl
from openpyxl.chart import BarChart, Reference
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_analysis.analysis import excel_analyzer, hydro_usage_example
from digitalmodel.marine_ops.marine_analysis.extraction import extract_hydro as hydro
from digitalmodel.marine_ops.marine_analysis.extraction import extract_mooring as mooring
from digitalmodel.marine_ops.marine_analysis.extraction import extract_ocimf as ocimf

OUTPUT = Path("data/marine_engineering/hydrodynamic")
REAL_REPORT = hydro.HydrodynamicCoefficientExtractor.generate_html_report
REAL_CURVES = hydro.HydrodynamicCoefficientExtractor.plot_frequency_response_curves


@pytest.fixture(autouse=True)
def workspace(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    for name in ("plot_frequency_response_curves", "plot_critical_damping_ratios",
                 "plot_coupling_network", "plot_natural_periods", "create_heatmap_animation",
                 "plot_heatmap_at_frequency", "generate_html_report"):
        monkeypatch.setattr(hydro.HydrodynamicCoefficientExtractor, name, lambda *a, **k: None)


def book(*rows):
    wb = openpyxl.Workbook()
    ws = wb.active
    ws.title = "Damping"
    ws.append(["omega"] + ["A"] * 6 + ["B"] * 6)
    for row in rows:
        ws.append(row)
    wb.save("your_file.xlsx")
    return wb


def test_demo():
    book([.1] + [12000] * 12, [.8] + [12000] * 12)
    hydro_usage_example.example_1_basic_extraction()
    hydro_usage_example.example_7_complete_pipeline()
    assert len(pd.read_csv(OUTPUT / "frequencies.csv")) == 2
    assert pd.read_csv(OUTPUT / "added_mass_omega_0.1000.csv", index_col=0).iloc[2, 2] == 12000
    assert len(pd.read_csv(OUTPUT / "demo/frequencies.csv")) == 84


@pytest.mark.parametrize("rows", [[], [[.4] + [1] * 12, [.5, 1, 1, "bad"] + [1] * 9]])
def test_previous_export(rows):
    book(*rows)
    OUTPUT.mkdir(parents=True)
    prior = OUTPUT / "frequencies.csv"
    prior.write_text("previous")
    with pytest.raises(hydro.HydroExtractionError):
        hydro_usage_example.example_1_basic_extraction()
    assert prior.read_text() == "previous"


def test_range(capsys):
    book(*([f] + [1] * 12 for f in [.9, .4, 1.6, .7]))
    hydro_usage_example.example_1_basic_extraction()
    assert "0.400 - 1.600 rad/s" in capsys.readouterr().out


def test_chart_sheet():
    wb = book([1, 2])
    chart = BarChart()
    chart.add_data(Reference(wb.active, min_col=2, min_row=2, max_row=2))
    wb.create_chartsheet("Plot").add_chart(chart)
    wb.save("plot.xlsx")
    report = excel_analyzer.analyze_excel_file("plot.xlsx")
    assert [s["name"] for s in report["worksheets"]] == ["Damping"]
    assert report["charts"] == ["Plot"]


def test_report_names():
    wb = book([1, "=1"])
    for ext in ("xlsx", "xlsm"):
        name = f"Case.{ext}"
        wb.save(name)
        excel_analyzer.analyze_excel_file(name)
        wb.active.append([2, "=2"])
    reports = [json.loads(p.read_text()) for p in Path().glob("Case*analysis.json")]
    assert sorted(r["formulas_count_by_sheet"]["Damping"] for r in reports) == [1, 2]


def coefficients():
    ws = openpyxl.Workbook().active
    ws.title = "OCIMF (raw)"
    for r in (5, 23, 42):
        ws.cell(r - 1, 2, 1.02)
        ws.cell(r, 1, 45)
        ws.cell(r, 2, .2)
    for r, value in [(60, .12), (110, 1.2), (149, .03)]:
        ws.cell(r - 1, 2, "Loaded Tanker")
        ws.cell(r - 1, 3, "Ballasted Tanker")
        for offset, heading in enumerate([45, 50]):
            ws.cell(r + offset, 1, heading)
            ws.cell(r + offset, 2, value)
            ws.cell(r + offset, 3, value / 3)
    return ws


def test_sections():
    current = ocimf.extract_current_coefficients(coefficients())
    loaded = current[current.vessel_type == "Loaded Tanker"]
    assert loaded[loaded.heading == 45].CXc.tolist() == [.12]


def test_vessel_join():
    coefficients().parent.save("loads.xlsx")
    result = ocimf.extract_ocimf_database("loads.xlsx", "loads.csv")
    loaded = result[result.vessel_type == "Loaded Tanker"]
    assert loaded.CYc.tolist() == [1.2, 1.2]
    assert loaded.heading.tolist() == [45, 50]
    assert result[result.vessel_type == "Ballasted Tanker"].CYc.tolist() == pytest.approx([.4, .4])


def test_matrix():
    a = np.diag(np.arange(1, 7) * 100)
    a[0, 4] = a[4, 0] = 15
    b = np.diag(np.arange(1, 7) * 10)
    book([1, *a.flat, *b.flat])
    ex = hydro.HydrodynamicCoefficientExtractor("your_file.xlsx")
    ex.extract_from_excel()
    np.testing.assert_array_equal(ex.added_mass_matrices[1], a)
    np.testing.assert_array_equal(ex.damping_matrices[1], b)


def test_sheet():
    wb = book([1] + [100] * 12)
    sheet = wb.copy_worksheet(wb.active)
    sheet.title = "Damping Loaded"
    sheet["B2"] = 250
    wb.save("two.xlsx")
    assert hydro.main(["--excel", "two.xlsx", "--sheet", sheet.title]) == 0
    assert pd.read_csv(OUTPUT / "added_mass_omega_1.0000.csv", index_col=0).iloc[0, 0] == 250


def test_no_fabrication():
    wb = book()
    wb.active.title = "Summary"
    wb.save("empty.xlsx")
    with pytest.raises(hydro.HydroExtractionError):
        hydro.HydrodynamicCoefficientExtractor("empty.xlsx").extract_from_excel()
    assert hydro.main(["--excel", "empty.xlsx"]) == 1
    assert not list(OUTPUT.glob("*.csv"))


@pytest.mark.parametrize("index,bad", [(7, "TBD"), (12, None)])
def test_invalid_pair(index, bad):
    row = [1.2] + [1.] * 12
    row[index] = bad
    ex = hydro.HydrodynamicCoefficientExtractor("unused.xlsx")
    with pytest.raises(hydro.HydroExtractionError):
        ex.parse_coefficient_matrices(pd.DataFrame([[1] + [1.] * 12, row]))
    assert len(ex.frequencies) == 0 and not ex.added_mass_matrices and not ex.damping_matrices


@pytest.mark.parametrize("unit", ["kN", "lbf"])
def test_chain(unit):
    ws = openpyxl.Workbook().active
    ws.title = "Mooring Chain Data"
    for col, values in enumerate([("Diameter", "mm", 80), ("Minimum Breaking Strength", unit, 5200),
                                  ("E*A Value", unit, 550000)], 1):
        for i, value in enumerate(values, 22):
            ws.cell(i, col, value)
    ws.parent.save("chain.xlsx")
    if unit == "lbf":
        with pytest.raises(ValueError):
            mooring.extract_chain_database("chain.xlsx", "chain.csv")
        return
    mooring.extract_chain_database("chain.xlsx", "chain.csv")
    item = pd.read_csv("chain.csv").iloc[0]
    assert (item.mbl_kn, item.ea_kn, item.mbl_n) == (5200, 550000, 5200000)


@pytest.mark.parametrize("sheet,extract", [("Mooring Wire Data (2)", mooring.extract_wire_database),
                                           ("Mooring Line Data", mooring.extract_line_database)])
def test_offset(sheet, extract):
    ws = openpyxl.Workbook().active
    ws.title = sheet
    for i, row in enumerate([["Material", "Diameter", "Breaking Load"],
                              ["", "mm", "kN"], ["Rope", 80, 3500]], 20):
        for col, value in enumerate(row, 5):
            ws.cell(i, col, value)
    ws.parent.save("rope.xlsx")
    assert extract("rope.xlsx", "rope.csv", strict=True) == 1
    assert pd.read_csv("rope.csv")["Breaking Load"].tolist() == [3500]


def test_empty_ocimf_preserves_export(tmp_path):
    source = tmp_path / "empty.xlsx"
    wb = openpyxl.Workbook()
    wb.active.title = "OCIMF (raw)"
    wb.save(source)
    output = tmp_path / "previous.csv"
    output.write_bytes(b"previous export")
    with pytest.raises(ValueError, match="No OCIMF"):
        ocimf.extract_ocimf_database(source, output)
    assert output.read_bytes() == b"previous export"


@pytest.mark.parametrize("cli", [False, True])
def test_demo_isolation(cli, monkeypatch):
    book([.1] + [12000] * 12, [.8] + [12000] * 12)
    cls = hydro.HydrodynamicCoefficientExtractor
    monkeypatch.setattr(cls, "generate_html_report", REAL_REPORT)
    monkeypatch.setattr(cls, "plot_frequency_response_curves", REAL_CURVES)
    assert hydro.main(["--excel", "your_file.xlsx"]) == 0
    report = Path("docs/hydro_coefficients_extraction_report.html")
    chart = Path("charts/phase2/frequency_response_curves.png")
    measured = {path: path.read_bytes() for path in (
        report, report.parent / chart, OUTPUT / "frequencies.csv",
        OUTPUT / "added_mass_omega_0.1000.csv",
    )}
    if cli:
        assert hydro.main(["--demo"]) == 0
    else:
        ex = cls("your_file.xlsx")
        ex.run_complete_extraction(demo=True)
    for path, original in measured.items():
        assert path.read_bytes() == original, path
    demo = report.parent / "demo" / report.name
    demo_html = demo.read_text(encoding="utf-8")
    assert "synthetic" in demo_html.lower()
    assert "synthetic" not in report.read_text(encoding="utf-8").lower()
    assert f'src="{chart.as_posix()}"' in demo_html
    assert (demo.parent / chart).read_bytes() != measured[report.parent / chart]
    sample = pd.read_csv(OUTPUT / "demo/added_mass_omega_0.1000.csv", index_col=0)
    assert sample.iloc[2, 2] == pytest.approx(8000 + 2000 * np.exp(-.1))
    if not cli:
        ex.extract_from_excel()
        assert ex.output_dir == OUTPUT and ex.chart_dir == report.parent / chart.parent


@pytest.mark.parametrize("row,field", [(5, "CXw"), (23, "CYw"), (42, "CMw"),
                                        (60, "CXc"), (110, "CYc"), (149, "CMc")])
def test_missing_section_preserves_database(row, field):
    ws = coefficients()
    for r in (row, row + 1):
        for col in (2, 3):
            ws.cell(r, col).value = None
    ws.parent.save("incomplete.xlsx")
    previous = Path("loads.csv")
    previous.write_bytes(b"previous")
    with pytest.raises(ValueError, match=field):
        ocimf.extract_ocimf_database("incomplete.xlsx", previous)
    assert previous.read_bytes() == b"previous"


@pytest.mark.parametrize("sheet,extract", [("Mooring Wire Data (2)", mooring.extract_wire_database),
                                           ("Mooring Line Data", mooring.extract_line_database)])
def test_component_properties_and_empty_export(sheet, extract):
    ws = openpyxl.Workbook().active
    ws.title = sheet
    ws.append(["Diameter", "Mass per metre", "Minimum break load", "Empty"])
    ws.append(["mm", "kg/m", "kN"])
    ws.parent.save("units.xlsx")
    ws.append(["76 mm", 25.3, 5000])
    ws.parent.save("rope.xlsx")
    path = Path("rope.csv")
    assert extract("rope.xlsx", path, strict=True) == 1
    assert pd.read_csv(path).iloc[0, :3].tolist() == ["76 mm", 25.3, 5000]
    saved = path.read_bytes()
    assert extract("units.xlsx", path, strict=True) == 0
    assert path.read_bytes() == saved


def test_component_numeric_domain():
    values = [np.int32(1), np.inf, "inf", True, np.bool_(False), np.ma.masked, np.nan,
              None, np.timedelta64(1, "D"), np.datetime64("2020-01-01"), 1j, "invalid"]
    frame = pd.DataFrame({"Diameter": values, "Empty": None}, dtype=object)
    assert mooring._component_rows(frame)["Diameter"].tolist() == [1]


def test_coefficient_numeric_domains():
    ex = hydro.HydrodynamicCoefficientExtractor("unused.xlsx")
    valid = [np.int32(1)] * 13
    ex.parse_coefficient_matrices(pd.DataFrame([valid], dtype=object))
    for bad in (np.timedelta64(1, "D"), np.datetime64("2020-01-01"), True, np.bool_(False),
                np.ma.masked, np.nan, np.inf, None, 1j, "invalid"):
        for i in (0, 1, 12):
            row = valid.copy()
            row[i] = bad
            with pytest.raises(hydro.HydroExtractionError):
                ex.parse_coefficient_matrices(pd.DataFrame([row], dtype=object))


def test_ocimf_numeric_domains():
    for extract, row in ((ocimf.extract_wind_coefficients, 5),
                         (ocimf.extract_current_coefficients, 149)):
        for col in (1, 2):
            ws = coefficients()
            ws.cell(row, col)._value = np.int32(1)
            assert not extract(ws).empty
            for bad in (True, np.bool_(True), np.ma.masked, np.nan, np.inf, np.timedelta64(1, "D"),
                        np.datetime64("2020-01-01"), 1j, "invalid"):
                # Inject raw cell values before Excel can coerce their types.
                ws.cell(row, col)._value = bad
                with pytest.raises((TypeError, ValueError)):
                    extract(ws)


@pytest.mark.parametrize("padded", [True, False])
def test_ocimf_export_round_trips_through_interpolator(padded):
    from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import OCIMFDatabase

    ws = coefficients()
    if padded:
        for r in (60, 110, 149):
            ws.cell(r - 1, 2).value = "Loaded Tanker "
            ws.cell(r, 3).value = None
            ws.cell(r + 1, 1).value = None
    else:
        # This heading has displacement and all three wind readings but no current.
        for r in (5, 23, 42):
            ws.cell(r + 1, 1, 60)
            ws.cell(r + 1, 2, .2)
    ws.parent.save("loads.xlsx")
    result = ocimf.extract_ocimf_database("loads.xlsx", "loads.csv")
    database = OCIMFDatabase("loads.csv")
    displacement = 1.02 * 300_000  # Assumed reference displacement in tonnes.
    c = database.get_coefficients(45, displacement, "Loaded Tanker")
    assert (c.CXc, c.CYc, c.CMc) == pytest.approx((.12, 1.2, .03))
    assert database.data.heading.tolist() == [45]
    assert database.data.displacement.tolist() == [displacement]
    if not padded:
        wind_only = result[result.heading == 60]
        assert wind_only.displacement.tolist() == [displacement]
        assert wind_only[["CXc", "CYc", "CMc"]].isna().all().all()
        unmatched = result[result.displacement.isna()]
        assert unmatched.set_index(["vessel_type", "heading"]).CYc.to_dict() == pytest.approx({
            ("Ballasted Tanker", 45): .4, ("Ballasted Tanker", 50): .4, ("Loaded Tanker", 50): 1.2,
        })


def test_missing_loaded_current_column_preserves_working_database():
    ws = coefficients()
    # Each current section has its own vessel label.
    ws.cell(59, 2).value = "Loaded Tanker "
    ws.cell(109, 2).value = " Loaded Tanker"
    ws.parent.save("loads.xlsx")
    ocimf.extract_ocimf_database("loads.xlsx", "loads.csv")
    previous = Path("loads.csv").read_bytes()

    # Remove the entire loaded CYc column. Other vessels cannot supply it.
    for row in range(110, 146):
        ws.cell(row, 2).value = None
    ws.parent.save("loads.xlsx")
    with pytest.raises(ValueError, match="No OCIMF observations"):
        ocimf.extract_ocimf_database("loads.xlsx", "loads.csv")
    assert Path("loads.csv").read_bytes() == previous
    assert pd.read_csv("loads.csv").CYc.tolist() == [1.2]


@pytest.mark.parametrize("case", ["unmatched", "split", "overflow", "partial port"])
def test_unusable_join_preserves_database(case):
    ws = coefficients()
    if case == "unmatched":
        for r in (60, 110, 149):
            ws.cell(r - 1, 2).value = "Other vessel"
    elif case == "split":
        # CMc exists, but only at a different heading or for another vessel.
        ws.cell(149, 2).value = None
    elif case == "overflow":
        for r in (5, 23, 42):
            ws.cell(r - 1, 2).value = 1e305
    else:
        for r in (5, 23, 42, 60, 110, 149):
            ws.cell(r, 1).value = 210
    ws.parent.save("loads.xlsx")
    previous = Path("loads.csv")
    previous.write_bytes(b"previous")
    with pytest.raises(ValueError):
        ocimf.extract_ocimf_database("loads.xlsx", previous)
    assert previous.read_bytes() == b"previous"


def test_current_vessel_label_domain():
    ws = coefficients()
    for bad in ("  ", True, np.bool_(False), np.ma.masked, np.nan, np.int32(1),
                np.timedelta64(1, "D"), np.datetime64("2020-01-01"), 1j):
        ws.cell(59, 2)._value = bad
        with pytest.raises(ValueError, match="vessel"):
            ocimf.extract_current_coefficients(ws)
