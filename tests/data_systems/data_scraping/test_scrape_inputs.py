"""Synthetic marine data, local HTML and file outputs. No network required."""

from types import SimpleNamespace
from unittest.mock import Mock

import pandas as pd
import pytest

from digitalmodel.data_systems.data_scraping import cli, process_all_fender_pdfs as batch
from digitalmodel.data_systems.data_scraping.scrapers.dynamic_scraper import DynamicScraper
from digitalmodel.data_systems.data_scraping.scrapers.fender_scraper import FenderScraper
from digitalmodel.data_systems.data_scraping.scrapers.fpso_scraper import FPSOScraper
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


def test_shared_dimension_unit(scraper):
    assert scraper.parse_dimensions("1500 x 750 x 500 mm") == {
        "length_m": 1.5, "width_m": 0.75, "height_m": 0.5,
    }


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
