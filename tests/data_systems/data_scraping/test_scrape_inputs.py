"""Synthetic marine data, local HTML and file outputs. No network required."""

import sys
from datetime import datetime, timedelta
from types import SimpleNamespace
from unittest.mock import MagicMock, Mock

import numpy as np
import pandas as pd
import pytest

from digitalmodel.data_systems.data_scraping import cli, process_all_fender_pdfs as batch
from digitalmodel.data_systems.data_scraping.scrapers.dynamic_scraper import DynamicScraper
from digitalmodel.data_systems.data_scraping.scrapers.fender_scraper import FenderScraper
from digitalmodel.data_systems.data_scraping.scrapers.fpso_scraper import FPSOScraper
from digitalmodel.data_systems.data_scraping.scrapers.measurements import number
from digitalmodel.data_systems.data_scraping.scrapers.pdf_extractor import PDFExtractor
from digitalmodel.data_systems.data_scraping.scrapers.pipelay_scraper import PipelayVesselScraper
from digitalmodel.data_systems.data_scraping.validators.validate_ocimf_data import OCIMFValidator

URL = "https://example.org"
HTML = "<table><tr><th>Draft (m)</th></tr><tr><td>12,5</td></tr></table>"


@pytest.fixture
def scraper(tmp_path):
    return FenderScraper(base_url=URL, output_dir=tmp_path)


def test_fender_units(scraper):
    result = scraper.parse_fender_specifications({"Energy": ".75 MJ", "Reaction": "1 250 kN"})
    assert result == {"energy_absorption_kj": 750, "reaction_force_kn": 1250}


def test_decimal_comma(scraper):
    assert scraper.parse_capacity("SWL: 12,5 t") == {"working_load_t": 12.5}
    assert scraper.parse_weight("1,5 tonnes") == 1500
    assert scraper.parse_weight("1,500 kg") == 1500


def test_leading_zero_is_never_a_thousands_group(scraper, tmp_path):
    assert FPSOScraper(output_dir=tmp_path).parse_dimension("0,750 m") == 0.75
    assert scraper.parse_weight("0,750 t") == 750
    assert scraper.extract_tables(HTML.replace("12,5", "0,750"))[0].iat[0, 0] == 0.75
    assert number("0,750", decimal_comma=False) is None


def test_measurement_requires_a_complete_numeric_token():
    for invalid in (
        None, True, np.bool_(False), np.nan, np.ma.masked, np.timedelta64(1, "s"),
        np.datetime64("2025-01-01"), 1 + 2j, "1,23,4", "0,750.0", "1\n250", "1,250 000", "9" * 400,
    ):
        assert number(invalid) is None


def test_shared_dimension_unit(scraper):
    assert scraper.parse_dimensions("1500 x 750 x 500 mm") == {
        "length_m": 1.5, "width_m": 0.75, "height_m": 0.5,
    }


@pytest.mark.parametrize("source", [
    "1,5 x 0,750 x 0,500 m",
    "1,500 × 0,750 × 0,500 m",
    "Length: 1,500 m Width: 0,750 m Height: 0,5 m",
])
def test_dimension_decimal_comma_applies_to_all_axes(scraper, source):
    assert scraper.parse_dimensions(source) == {
        "length_m": 1.5, "width_m": 0.75, "height_m": 0.5,
    }


@pytest.mark.parametrize("source", [
    "1,5 x 0.750 m", "1,500 x 2,000 m", "Length: 1..5 m", "Length: -2 m Width: 3 m",
    "3, x 1,5 m", "Length: -3 m Length: 2 m",
])
def test_reject_unclear_dimensions(scraper, source):
    assert scraper.parse_dimensions(source) == {}


def test_dimension_labels(scraper):
    assert scraper.parse_dimensions("Length: 3 m Width: 2 m Height: 1 m")["height_m"] == 1


def test_distributed_units(scraper):
    assert not scraper.parse_capacity("SWL: 50 kN/m")
    assert scraper.parse_weight("100 kg/m") is None


def test_distinct_models(scraper, monkeypatch):
    products = pd.DataFrame(dict(product_name=["Cone"] * 2, manufacturer=["Maker"] * 2,
                                 model_number=["C100", "C50"], energy_absorption_kj=[500, 120]))
    monkeypatch.setattr(scraper, "scrape_nauticexpo", lambda: products)
    assert scraper.scrape().energy_absorption_kj.tolist() == [500, 120]


@pytest.mark.parametrize("method", ["static", "dynamic", "selected"])
def test_html_decimal_comma(tmp_path, method, monkeypatch):
    scraper = DynamicScraper(URL, output_dir=tmp_path)
    if method == "static":
        frame = scraper.extract_tables(HTML)[0]
    elif method == "dynamic":
        monkeypatch.setattr(scraper, "fetch_dynamic_page", lambda url: HTML)
        frame = scraper.extract_dynamic_tables(URL)[0]
    else:
        scraper.driver = Mock()
        scraper.driver.find_element.return_value.get_attribute.return_value = HTML
        frame = scraper.scrape_dynamic(URL, table_selector="table")
    assert frame.iloc[0, 0] == 12.5


def test_selected_table_size(tmp_path):
    scraper = DynamicScraper(URL, output_dir=tmp_path)
    scraper.driver = Mock()
    scraper.driver.find_element.return_value.get_attribute.return_value = HTML
    assert scraper.scrape_dynamic(URL, table_selector="table", min_rows=5) is None


def test_grouped_vessel_loads(tmp_path, monkeypatch):
    html = ("<table><tr><th>Name</th><th>DWT</th><th>Displacement</th></tr>"
            "<tr><td>A</td><td>50,000</td><td>60,000</td></tr></table>")
    scraper = FPSOScraper(output_dir=tmp_path)
    monkeypatch.setattr(scraper, "fetch_page", lambda url: SimpleNamespace(text=html))
    result = scraper.scrape(URL)
    for rows in (result, pd.read_csv(next(tmp_path.rglob("*.csv")))):
        assert rows.displacement_tonnes.item() == 60000
        assert rows.deadweight_tonnes.item() == 50000


def test_distinct_loads(tmp_path):
    df = FPSOScraper(output_dir=tmp_path).standardize_columns(
        pd.DataFrame({"DWT": [50000], "Displacement": [60000]}))
    assert df.displacement_tonnes.item() == 60000
    assert df.deadweight_tonnes.item() == 50000


@pytest.mark.parametrize("value,expected", [("9500 mm", 9.5), ("9,5 m", 9.5), ("-9.5 m", None)])
def test_vessel_dimension(tmp_path, value, expected):
    assert FPSOScraper(output_dir=tmp_path).parse_dimension(value) == expected


@pytest.mark.parametrize("unit", ["metres", "meters"])
def test_spelled_out_metres(tmp_path, unit):
    assert FPSOScraper(output_dir=tmp_path).parse_dimension(f"300 {unit}") == 300


@pytest.mark.parametrize("measurement", [
    "125 m (LOA)", "125 m [1]", "125 m*", "125 m (overall)", "125000 mm [2]",
])
def test_annotated_vessel_length_reaches_csv(tmp_path, monkeypatch, measurement):
    html = ("<table><tr><th>Name</th><th>Length</th></tr>"
            f"<tr><td>Atlas</td><td>{measurement}</td></tr></table>")
    scraper = FPSOScraper(output_dir=tmp_path)
    monkeypatch.setattr(scraper, "fetch_page", lambda url: SimpleNamespace(text=html))
    result = scraper.scrape(URL)
    assert pd.read_csv(next(tmp_path.rglob("*.csv"))).length_m.item() == 125
    assert result.length_m.item() == 125
    assert cli._usable(result, validate=True)


@pytest.mark.parametrize("validate", [False, True])
def test_failed_dimension_preserves_existing_vessel_csv(tmp_path, monkeypatch, validate):
    args = SimpleNamespace(output=tmp_path, url=URL, validate=validate)
    rows = pd.DataFrame({"Name": ["Atlas"], "Length": ["125 m"]})
    monkeypatch.setattr(FPSOScraper, "scrape_custom_url", lambda *a, **kw: rows)
    cli.scrape_fpso_cmd(args)
    saved = {path: path.read_bytes() for path in tmp_path.rglob("*") if path.is_file()}
    assert any(path.suffix == ".csv" for path in saved)
    for bad in ("125 m / 130 m", "125 m (130 m)", "125 m/s", np.nan, None):
        rows["Length"] = bad
        with pytest.raises(SystemExit, match="1"):
            cli.scrape_fpso_cmd(args)
        for path, contents in saved.items():
            assert path.read_bytes() == contents


def test_vessel_dimension_scalar_domain(tmp_path):
    parse = FPSOScraper(output_dir=tmp_path).parse_dimension
    assert parse(np.int32(125)) == 125
    for invalid in (True, np.bool_(True), np.ma.masked, np.ma.array(125, mask=True),
                    np.nan, np.inf, None, np.timedelta64(1, "s"), np.datetime64("2025-01-01"),
                    timedelta(days=1), datetime(2025, 1, 1), 1j, "125 m*2", "125 mm/yr",
                    "1,23,4 m", "125 (ft)", "125 m [10 m]", np.array([125, 130])):
        assert parse(invalid) is None


def test_cleaned_output(tmp_path, monkeypatch):
    scraper = FPSOScraper(output_dir=tmp_path)
    rows = pd.DataFrame({"Name": ["A", None], "Length": ["125000 mm", "1 m"], "Draft": ["-5 m", None]})
    monkeypatch.setattr(scraper, "scrape_custom_url", lambda *a, **kw: rows)
    result = scraper.scrape(URL)
    saved = pd.read_csv(next(tmp_path.rglob("*.csv")))
    assert len(result) == len(saved) == 1
    assert result.length_m.item() == saved.length_m.item() == 125
    assert pd.isna(saved.draft_m.item())
    assert not cli._usable(result, validate=True)


def test_empty_after_cleaning(tmp_path, monkeypatch):
    rows = pd.DataFrame({"Name": [None, None], "Year": [2001, 2002]})
    monkeypatch.setattr(FPSOScraper, "scrape_custom_url", lambda *a, **kw: rows)
    args = SimpleNamespace(output=tmp_path, url=URL, validate=True)
    with pytest.raises(SystemExit, match="1"):
        cli.scrape_fpso_cmd(args)
    assert not list(tmp_path.rglob("*.csv"))


def test_preserve_distinct_imo(tmp_path):
    rows = pd.DataFrame(dict(vessel_name=["Atlas", "Atlas"], imo=[9074729, 9321483], length_m=[100, 200]))
    assert FPSOScraper(output_dir=tmp_path).validate_vessel_data(rows).length_m.tolist() == [100, 200]


@pytest.mark.parametrize("placeholder", ["-", "0", "TBC", "9074720"])
def test_placeholder_imo_keeps_both_vessels(tmp_path, monkeypatch, placeholder):
    html = ("<table><tr><th>Name</th><th>IMO</th><th>Length</th></tr>"
            f"<tr><td>Atlas</td><td>{placeholder}</td><td>100 m</td></tr>"
            f"<tr><td>Orion</td><td>{placeholder}</td><td>200 m</td></tr></table>")
    scraper = FPSOScraper(output_dir=tmp_path)
    monkeypatch.setattr(scraper, "fetch_page", lambda url: SimpleNamespace(text=html))
    result = scraper.scrape(URL)
    for rows in (result, pd.read_csv(next(tmp_path.rglob("*.csv")))):
        assert rows.vessel_name.tolist() == ["Atlas", "Orion"]
        assert rows.length_m.tolist() == [100, 200]
        assert cli._usable(rows, validate=True)


def test_same_checked_imo_in_different_formats(tmp_path):
    # 9*7 + 0*6 + 7*5 + 4*4 + 7*3 + 2*2 = 139, check digit 9.
    rows = pd.DataFrame({"vessel_name": ["Atlas", "Renamed", "Other"],
                         "imo": [np.int32(9074729), " IMO 9074729 ", np.nan]})
    assert not cli._usable(rows, validate=True)
    saved = FPSOScraper(output_dir=tmp_path).validate_vessel_data(rows)
    assert saved.vessel_name.tolist() == ["Atlas", "Other"]


def test_masked_imo_cannot_establish_identity(tmp_path):
    rows = pd.DataFrame({"vessel_name": ["Atlas", "Orion"],
                         "imo": [np.ma.masked, np.ma.array(9074729, mask=True)]}, dtype=object)
    saved = FPSOScraper(output_dir=tmp_path).validate_vessel_data(rows)
    assert saved.vessel_name.tolist() == ["Atlas", "Orion"]
    assert saved.imo.isna().all()
    assert cli._usable(saved, validate=True)


def test_validate_namesakes(tmp_path, monkeypatch, capsys):
    rows = pd.DataFrame({"Name": ["A", "A"], "IMO": [9074729, 9321483], "Length": [100, 200]})
    monkeypatch.setattr(FPSOScraper, "scrape_custom_url", lambda *a, **kw: rows)
    cli.scrape_fpso_cmd(SimpleNamespace(output=tmp_path, url=URL, validate=True))
    assert "Successfully scraped 2" in capsys.readouterr().out


def test_pipelay_outputs(tmp_path, monkeypatch):
    scraper = PipelayVesselScraper(output_dir=tmp_path)
    for name in ["Atlas", "Orion"]:
        monkeypatch.setattr(scraper, "scrape_custom_url", lambda *a, **kw: pd.DataFrame({"Name": [name]}))
        scraper.scrape(URL + "/" + name)
    assert sorted(pd.read_csv(f).vessel_name.item() for f in tmp_path.rglob("*.csv")) == ["Atlas", "Orion"]
    assert len(list(tmp_path.rglob("*_metadata.json"))) == 2


@pytest.mark.parametrize("value", [float("nan"), "unknown", True, -2])
def test_required_length(value):
    result = cli.DataValidator().validate_dataframe(pd.DataFrame({"length_m": [value]}),
                                                     required_fields=["length_m"])
    assert not result["valid"]


@pytest.mark.parametrize("column", ["vessel_name", "absent"])
def test_unique_cli(tmp_path, column):
    path = tmp_path / "input.csv"
    pd.DataFrame({column: ["A", "A"]}).to_csv(path, index=False)
    with pytest.raises(SystemExit, match="1"):
        cli.validate_cmd(SimpleNamespace(file=path, required=None, unique="vessel_name"))


@pytest.mark.parametrize("command", [cli.scrape_fpso_cmd, cli.scrape_all_cmd])
def test_validation_exit(command, monkeypatch, capsys):
    rows = pd.DataFrame(dict(vessel_name=list("ABC"), year_built="bad", length_m="bad",
                             beam_m="bad", draft_m=None))
    monkeypatch.setattr(cli, "scrape_fpso_database", lambda **kw: rows)
    monkeypatch.setattr(cli, "scrape_drilling_rigs", lambda **kw: rows)
    with pytest.raises(SystemExit, match="1"):
        command(SimpleNamespace(output="data", validate=True, url=URL))
    output = capsys.readouterr().out
    assert "FAIL" in output
    if command == cli.scrape_all_cmd:
        assert "0/3" in output


@pytest.mark.parametrize("key,value", [("heading", None), ("CXw", True), ("CYw", float("inf"))])
def test_invalid_coefficient_row(tmp_path, key, value):
    row = dict(vessel_type="Tanker", heading=90, loa=200, beam=30, draft=10,
               CXw=0.1, CYw=0.2, CMw=0.1, CXc=0.1, CYc=0.1, CMc=0.1)
    row[key] = value
    path = tmp_path / "coeff.csv"
    pd.DataFrame([row]).to_csv(path, index=False)
    result = OCIMFValidator().validate_dataset(path)
    assert not result["valid"]
    assert key + "_range" not in result["stats"] or key == "heading"


def test_duplicate_headers(tmp_path):
    frame = pd.DataFrame([["100", "200"]], columns=["Reaction (kN)"] * 2)
    parsed = PDFExtractor(tmp_path).parse_fender_specifications(frame)
    assert parsed.columns.is_unique
    assert parsed.iloc[0].tolist() == [100, 200]


@pytest.fixture
def pdf_batch(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    folder = tmp_path / "data/equipment/raw/fenders"
    folder.mkdir(parents=True)
    (folder / "cone.pdf").touch()
    target = tmp_path / "data/equipment/fenders_2025.csv"
    target.write_text("reaction_force_kn_2\n1250\n")
    page = Mock()
    pdf = MagicMock()
    pdf.open.return_value.__enter__.return_value.pages = [page]
    monkeypatch.setitem(sys.modules, "pdfplumber", pdf)
    return page, target


def test_pdf_decimal_comma_weights_survive_publication(pdf_batch):
    page, target = pdf_batch
    page.extract_tables.return_value = [
        [["Model", "Weight"], ["A", "0,750"], ["B", "1,5"], ["C", "+0,500"], ["D", "00,750"]]
    ]
    batch.main()
    assert pd.read_csv(target).weight_kg.tolist() == [0.75, 1.5, 0.5, 0.75]


def test_pdf_decimal_convention_per_column(pdf_batch):
    page, target = pdf_batch
    page.extract_tables.return_value = [[
        ["Model", "Diameter (m)", "Reaction"],
        ["A", "1,250", "1,250"],
        ["B", "0,750", np.int32(100)],
        ["C", "1,500", "2,000"],
    ]]
    batch.main()
    saved = pd.read_csv(target)
    assert saved.diameter_m.tolist() == [1.25, 0.75, 1.5]
    assert saved.reaction_force_kn.tolist() == [1250, 100, 2000]


@pytest.mark.parametrize("reverse", [False, True])
def test_continued_pdf_uses_one_convention_per_measurement(pdf_batch, reverse):
    page, target = pdf_batch
    page.extract_tables.return_value = [[
        ["Model", "Diameter (m)"], ["A", "0,750"], ["B", "0,900"],
    ]]
    continuation = Mock()
    continuation.extract_tables.return_value = [[
        ["Model", "Diameter (m)"], ["C", "1,250"], ["D", "1,500"],
    ]]
    pages = [continuation, page] if reverse else [page, continuation]
    sys.modules["pdfplumber"].open.return_value.__enter__.return_value.pages = pages
    batch.main()
    saved = pd.read_csv(target)
    assert saved.pdf_page.tolist() == [1, 1, 2, 2]
    assert saved.product_name.tolist() == list("CDAB" if reverse else "ABCD")
    # The three digits after each decimal comma are thousandths of a metre.
    assert saved.sort_values("product_name").diameter_m.tolist() == [0.75, 0.9, 1.25, 1.5]


def test_ambiguous_pdf_metres_preserve_directory_csv(tmp_path, monkeypatch):
    extractor = PDFExtractor(tmp_path)
    (tmp_path / "cone.pdf").touch()
    target = tmp_path / f"fenders_extracted_{pd.Timestamp.now():%Y%m%d}.csv"
    # The source millimetres give 1250 / 1000 and 1500 / 1000 metres.
    original = b"product_name,diameter_m\nA,1.25\nB,1.5\n"
    target.write_bytes(original)
    table = pd.DataFrame({
        "Model": ["A", "B"], "Diameter (m)": ["1,250", "1,500"],
        "Diameter (mm)": ["1250", "1500"], "Length (m)": ["2,5", "3,0"],
    })
    monkeypatch.setattr(extractor, "find_specification_tables", lambda path: [table])
    with pytest.raises(ValueError, match="diameter_m"):
        extractor.process_directory(tmp_path)
    assert target.read_bytes() == original

    table["Diameter (m)"] = ["1.25", "1.5"]
    extractor.process_directory(tmp_path)
    saved = pd.read_csv(target)
    assert saved.diameter_m.tolist() == [1.25, 1.5]
    assert saved.length_m.tolist() == [2.5, 3.0]


def test_ambiguous_repeated_pdf_dimension_stops_batch(pdf_batch):
    page, target = pdf_batch
    page.extract_tables.return_value = [
        [["Model", "Length", "Length (m)"], ["A", np.int32(2), "1,250"]]
    ]
    with pytest.raises(SystemExit, match="Extraction failed"):
        batch.main()
    assert target.read_text() == "reaction_force_kn_2\n1250\n"


def test_conflicting_continued_pdf_preserves_catalogue(pdf_batch):
    page, target = pdf_batch
    page.extract_tables.return_value = [
        [["Model", "Diameter (m)"], ["A", "0,750"]],
        [["Model", "Reaction"], ["B", np.int32(100)]],
        [["Model", "Dia"], ["C", "1.25"]],
    ]
    with pytest.raises(SystemExit, match="Extraction failed"):
        batch.main()
    assert target.read_text() == "reaction_force_kn_2\n1250\n"


@pytest.mark.parametrize("conflict", ["1.25", "1,250,000"])
def test_mixed_pdf_separators_preserve_catalogue(pdf_batch, conflict):
    page, target = pdf_batch
    page.extract_tables.return_value = [[
        ["Model", "Diameter (m)"], ["A", "0,750"], ["B", conflict],
    ]]
    with pytest.raises(SystemExit, match="Extraction failed"):
        batch.main()
    assert target.read_text() == "reaction_force_kn_2\n1250\n"


@pytest.mark.parametrize("second", ["Force", "Reaction (kN)"])
def test_grouped_reaction_survives_publication(pdf_batch, second):
    page, target = pdf_batch
    page.extract_tables.return_value = [
        [["Model", "Reaction (kN)", second], ["Cone", np.int32(100), "1,250"]]
    ]
    batch.main()
    saved = pd.read_csv(target)
    assert saved.reaction_force_kn.item() == 100
    assert saved.reaction_force_kn_2.item() == 1250


@pytest.mark.parametrize("invalid", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, np.timedelta64(1, "s"),
    timedelta(days=1), np.datetime64("2025-01-01"), datetime(2025, 1, 1), 1+2j, "1,2,50",
])
def test_invalid_pdf_measurement_stops_publication(pdf_batch, invalid):
    page, target = pdf_batch
    page.extract_tables.return_value = [
        [["Model", "Reaction", "Force"], ["Cone", "100", invalid]]
    ]
    with pytest.raises(SystemExit, match="Extraction failed"):
        batch.main()
    assert target.read_text() == "reaction_force_kn_2\n1250\n"


@pytest.mark.parametrize("count", [0, 2])
def test_incomplete_pdf_batch(count, tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    folder = tmp_path / "data/equipment/raw/fenders"
    folder.mkdir(parents=True)
    for i in range(count):
        (folder / f"{i}.pdf").touch()
    target = tmp_path / "data/equipment/fenders_2025.csv"
    target.write_text("name\nA\nB\n")
    extract = Mock(side_effect=[pd.DataFrame({"catalog_source": ["A"]}), None])
    monkeypatch.setattr(batch.PDFExtractor, "extract_from_catalog", extract)
    with pytest.raises(SystemExit):
        batch.main()
    assert target.read_text() == "name\nA\nB\n"


@pytest.mark.parametrize("invalid", [
    None, np.nan, np.inf, True, np.bool_(False), np.ma.masked, np.timedelta64(1, "s"),
    timedelta(days=1), np.datetime64("2025-01-01"), datetime(2025, 1, 1), 1+2j, "1,2,50",
])
def test_directory_preserves_csv_on_bad_measurement(tmp_path, monkeypatch, invalid):
    extractor = PDFExtractor(tmp_path)
    for name in ("a.pdf", "b.pdf"):
        (tmp_path / name).touch()
    target = tmp_path / f"fenders_extracted_{pd.Timestamp.now():%Y%m%d}.csv"
    target.write_bytes(b"previous catalogue\n")
    tables = {
        "a.pdf": pd.DataFrame({"Model": ["A"], "Reaction": [np.int32(100)]}),
        "b.pdf": pd.DataFrame({"Model": ["B", "C"], "Reaction": [200, invalid]}, dtype=object),
    }
    monkeypatch.setattr(extractor, "find_specification_tables", lambda path: [tables[path.name]])
    with pytest.raises(ValueError, match="reaction_force_kn"):
        extractor.process_directory(tmp_path)
    assert target.read_bytes() == b"previous catalogue\n"


def test_directory_requires_every_pdf_and_keeps_conventions_separate(tmp_path, monkeypatch):
    extractor = PDFExtractor(tmp_path)
    (tmp_path / "a.pdf").touch()
    (tmp_path / "b.pdf").touch()
    tables = {
        "a.pdf": [pd.DataFrame({"Model": ["A", "B"], "Reaction": ["0,750", "1,250"]})],
        "b.pdf": [pd.DataFrame({"Model": ["C"], "Force": ["1,250"]})],
    }
    monkeypatch.setattr(extractor, "find_specification_tables", lambda path: tables[path.name])
    extractor.process_directory(tmp_path)
    target, = tmp_path.glob("*.csv")
    assert pd.read_csv(target).sort_values("product_name").reaction_force_kn.tolist() == [
        0.75, 1.25, 1250,
    ]
    original = target.read_bytes()
    tables["b.pdf"] = []
    with pytest.raises(ValueError, match="b.pdf"):
        extractor.process_directory(tmp_path)
    assert target.read_bytes() == original


def test_invalid_pdf_arguments_cannot_bypass_fender_checks(tmp_path, monkeypatch):
    extractor = PDFExtractor(tmp_path)
    pdf = tmp_path / "a.pdf"
    pdf.touch()
    table = pd.DataFrame({"Model": ["A"], "Reaction": [None]})
    monkeypatch.setattr(extractor, "find_specification_tables", lambda path: [table])
    for bad in (None, True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(1, "s"),
                np.datetime64("2025-01-01"), 1j, " "):
        with pytest.raises(ValueError, match="equipment_type"):
            extractor.extract_from_catalog(pdf, bad)
        with pytest.raises(ValueError, match="equipment_type"):
            extractor.process_directory(tmp_path, bad)
        with pytest.raises(ValueError, match="pattern"):
            extractor.process_directory(tmp_path, pattern=bad)
        with pytest.raises(ValueError, match="pdf_path"):
            extractor.extract_from_catalog(bad)
        with pytest.raises(ValueError, match="pdf_dir"):
            extractor.process_directory(bad)
        with pytest.raises(ValueError, match="DataFrame"):
            extractor.parse_fender_specifications(bad)
        with pytest.raises(ValueError, match="DataFrame"):
            extractor.parse_fender_specifications(table, bad)
    assert not list(tmp_path.glob("*.csv"))
