"""Synthetic vessel tables with decimal commas and grouped tonnages."""

from datetime import datetime, timedelta
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.data_systems.data_scraping.scrapers.base_scraper import _parse_html_column
from digitalmodel.data_systems.data_scraping.scrapers.fpso_scraper import FPSOScraper


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("first, expected", [("12,5", 12.5), ("0,750", 0.75)])
def test_draft_convention_survives_csv(tmp_path, first, expected, reverse):
    scraper = FPSOScraper(output_dir=tmp_path)
    rows = [
        f"<tr><td>A</td><td>{first}</td><td>50,000</td></tr>",
        "<tr><td>B</td><td>9,750</td><td>60,000</td></tr>",
    ]
    if reverse:
        rows.reverse()
    html = (
        "<table><tr><th>Name</th><th>Draft</th><th>Displacement</th></tr>"
        + "".join(rows) + "</table>"
    )
    (table,) = scraper.extract_tables(html)
    path = scraper.save_vessel_data(table, "drafts.csv", "https://example.org", "Synthetic")
    saved = pd.read_csv(path).set_index("vessel_name")
    assert saved.draft_m.to_dict() == {"A": expected, "B": 9.75}
    assert saved.displacement_tonnes.to_dict() == {"A": 50000, "B": 60000}


def test_inconsistent_draft_separators_stop_extraction(tmp_path):
    scraper = FPSOScraper(output_dir=tmp_path)
    html = (
        "<table><tr><th>Draft</th></tr>"
        "<tr><td>12,5</td></tr><tr><td>9,750.0</td></tr></table>"
    )
    assert scraper.extract_tables(html) == []


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "decimal, grouped",
    [
        ("125,5", "1,500.0 m"),
        ("125,5m", "1,500.0"),
        ("125,5", "1,500.0FT"),
        ("125,5", "1,500,000'"),
        ("125,5", "1,500.0 m [1]"),
        ("125,5", "1,500.0<sup>[1]</sup>"),
        ("125,5", "1,500.0 [1]"),
        ("125,5", "1,500.0*"),
        ("125,5", "1,500.0 m (max)"),
        ("125,5", "1,500.0 m [a]"),
        ("125,5", "1,500,000 ft †"),
        ("125,5 [a]", "1,500.0"),
        ("125,5", "1,500.0 metres"),
        ("125,5", "1,500.0 mm"),
        ("125,5", "1,500.0 feet"),
        ("125,5", "1,500,000 cm"),
    ],
)
def test_conflicting_water_depths_never_reach_csv(
    tmp_path, monkeypatch, decimal, grouped, reverse
):
    scraper = FPSOScraper(output_dir=tmp_path)
    rows = [("A", decimal), ("B", "1,250"), ("C", grouped)]
    if reverse:
        rows.reverse()
    html = (
        "<table><tr><th>Name</th><th>Water_depth</th></tr>"
        + "".join(f"<tr><td>{name}</td><td>{depth}</td></tr>" for name, depth in rows)
        + "</table>"
    )
    monkeypatch.setattr(scraper, "fetch_page", lambda url: SimpleNamespace(text=html))

    result = scraper.scrape(custom_url="https://example.org")

    assert not list(tmp_path.rglob("*.csv"))
    assert result is None


def test_consistent_units_keep_the_column_convention_and_missing_cells(tmp_path):
    scraper = FPSOScraper(output_dir=tmp_path)
    html = (
        "<table><tr><th>Name</th><th>Water_depth</th><th>Draft</th></tr>"
        "<tr><td>A</td><td>12,5 m</td><td></td></tr>"
        "<tr><td>B</td><td>9,750</td><td></td></tr>"
        "<tr><td>C</td><td>9,750ft</td><td></td></tr>"
        "<tr><td>D</td><td>,5 m</td><td></td></tr></table>"
    )
    (table,) = scraper.extract_tables(html)
    path = scraper.save_vessel_data(table, "depths.csv", "https://example.org", "Synthetic")
    saved = pd.read_csv(path).set_index("vessel_name")
    # The vessel writer rounds 9.75 ft * 0.3048 m/ft = 2.9718 m to centimetres.
    assert saved.water_depth_m.to_dict() == {"A": 12.5, "B": 9.75, "C": 2.97, "D": 0.5}
    assert saved.draft_m.isna().all()


def test_unit_evidence_ignores_missing_cells_and_preserves_numeric_values():
    column = pd.Series(["0,750 m", np.nan, np.int32(1250), "9,750", None], dtype=object)
    parsed = _parse_html_column(column)
    assert parsed.iloc[[0, 2, 3]].tolist() == ["0.750 m", 1250, 9.75]
    assert parsed.iloc[[1, 4]].isna().all()


def test_consistent_annotated_drafts_keep_their_units(tmp_path):
    scraper = FPSOScraper(output_dir=tmp_path)
    html = (
        "<table><tr><th>Name</th><th>Draft</th></tr>"
        "<tr><td>A</td><td>12,5<sup>[a]</sup></td></tr>"
        "<tr><td>B</td><td>9,750 ft (max)</td></tr></table>"
    )
    (table,) = scraper.extract_tables(html)
    path = scraper.save_vessel_data(table, "drafts.csv", "https://example.org", "Synthetic")
    saved = pd.read_csv(path).set_index("vessel_name")
    assert saved.draft_m.to_dict() == {"A": 12.5, "B": 2.97}


def _scrape_depths(tmp_path, monkeypatch, depths):
    scraper = FPSOScraper(output_dir=tmp_path)
    html = (
        "<table><tr><th>Name</th><th>Water_depth</th></tr>"
        + "".join(f"<tr><td>{n}</td><td>{d}</td></tr>" for n, d in depths)
        + "</table>"
    )
    monkeypatch.setattr(scraper, "fetch_page", lambda url: SimpleNamespace(text=html))
    result = scraper.scrape(custom_url="https://example.org")
    paths = list(tmp_path.rglob("*.csv"))
    if result is None:
        assert not paths
        return None
    (path,) = paths
    return pd.read_csv(path).set_index("vessel_name").water_depth_m.to_dict()


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("feet", ["1,250 (ft)", "1,250 [ft]"])
def test_bracketed_feet_survive_extraction(tmp_path, monkeypatch, feet, reverse):
    rows = [("A", feet), ("B", "1,500 ft")]
    if reverse:
        rows.reverse()
    # International foot: 1,250 ft * 0.3048 m/ft = 381.0 m; 1,500 ft = 457.2 m.
    assert _scrape_depths(tmp_path, monkeypatch, rows) == {"A": 381.0, "B": 457.2}


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "qualified", ["≈1,500.0 m", "up to 1,500.0 m", "&gt;1,500.0 m", "max. 1,500.0 m"]
)
def test_leading_qualifier_cannot_hide_a_conflict(tmp_path, monkeypatch, qualified, reverse):
    rows = [("A", "125,5"), ("B", "1,250"), ("C", qualified)]
    if reverse:
        rows.reverse()
    assert _scrape_depths(tmp_path, monkeypatch, rows) is None


def test_qualified_grouped_depths_keep_thousands(tmp_path, monkeypatch):
    rows = [("A", "1,250"), ("B", "up to 1,500.0 m")]
    assert _scrape_depths(tmp_path, monkeypatch, rows) == {"A": 1250.0, "B": 1500.0}


@pytest.mark.parametrize("reverse", [False, True])
def test_superscript_footnote_digits_stay_apart(tmp_path, monkeypatch, reverse):
    rows = [("A", "1,250 m"), ("B", "1,500<sup>1</sup> m"), ("C", "2,000")]
    if reverse:
        rows.reverse()
    assert _scrape_depths(tmp_path, monkeypatch, rows) == {
        "A": 1250.0, "B": 1500.0, "C": 2000.0
    }


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "footnote",
    [
        '<span style="vertical-align:super">1</span>',
        '<a href="#fn1">1</a>',
        '<span style="color: red; VERTICAL-ALIGN: super"><b>1</b></span>',
    ],
    ids=["styled", "linked", "nested"],
)
def test_inline_footnotes_keep_grouped_depths(tmp_path, monkeypatch, footnote, reverse):
    rows = [("A", "1,250 m"), ("B", f"1,500{footnote} m"), ("C", "2,000")]
    if reverse:
        rows.reverse()
    assert _scrape_depths(tmp_path, monkeypatch, rows) == {
        "A": 1250.0, "B": 1500.0, "C": 2000.0
    }


@pytest.mark.parametrize("reverse", [False, True])
def test_ambiguous_split_digits_stop_publication(tmp_path, monkeypatch, reverse):
    rows = [("A", "1,250 m"), ("B", "1,50<b>0</b> m"), ("C", "2,000")]
    if reverse:
        rows.reverse()
    assert _scrape_depths(tmp_path, monkeypatch, rows) is None


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "tag, middle, publish",
    [
        ("td", '1,500<span style="display:none">ref</span><sup>1</sup> m', True),
        ("th", "1,500<sup>1</sup> m", True),
        ("td", '1,50<span style="display: none">ref</span>0 m', False),
        ("th", "1,50<b>0</b> m", False),
    ],
    ids=["hidden-note", "th-note", "hidden-split", "th-split"],
)
def test_visible_body_digits_control_csv_export(
    tmp_path, monkeypatch, tag, middle, publish, reverse
):
    scraper = FPSOScraper(output_dir=tmp_path)
    rows = [
        "<tr><td>A</td><td>1,250 m</td></tr>",
        f"<tr><td>B</td><{tag}>{middle}</{tag}></tr>",
        "<tr><td>C</td><td>2,000</td></tr>",
    ]
    if reverse:
        rows.reverse()
    html = (
        "<table><thead><tr><th>Name</th><th>Water_depth</th></tr></thead><tbody>"
        + "".join(rows)
        + "</tbody></table>"
    )
    monkeypatch.setattr(scraper, "fetch_page", lambda url: SimpleNamespace(text=html))

    result = scraper.scrape(custom_url="https://example.org")

    paths = list(tmp_path.rglob("*.csv"))
    if not publish:
        assert result is None
        assert not paths
        return
    (path,) = paths
    saved = pd.read_csv(path).set_index("vessel_name")
    assert saved.water_depth_m.to_dict() == {"A": 1250.0, "B": 1500.0, "C": 2000.0}


def test_inferred_headers_and_identifiers_keep_their_digits(tmp_path):
    scraper = FPSOScraper(output_dir=tmp_path)
    html = (
        "<table><tr><th>Ref1<sup>2</sup></th><th>Water_depth</th></tr>"
        "<tr><td>ID1<b>2</b></td><th>up to <b>1,500</b><sup>1</sup> m</th></tr></table>"
    )
    (table,) = scraper.extract_tables(html)
    assert table.to_dict("records") == [{"Ref12": "ID12", "Water_depth": "up to 1500 1 m"}]


def test_csv_preserves_identifiers_outside_measurement_columns(tmp_path, monkeypatch):
    scraper = FPSOScraper(output_dir=tmp_path)
    html = (
        "<table><tr><th>Name</th><th>Water_depth</th><th>Notes</th><th>Block</th></tr>"
        "<tr><td>A</td><td>1,250</td><td>Blocks 1,2 and 3</td><td>1,2</td></tr>"
        "<tr><td>B</td><td>1,500</td><td>Blocks 4,5 and 6</td><td>4,5</td></tr>"
        "</table>"
    )
    monkeypatch.setattr(scraper, "fetch_page", lambda url: SimpleNamespace(text=html))

    scraper.scrape(custom_url="https://example.org")

    (path,) = tmp_path.rglob("*.csv")
    saved = pd.read_csv(path).set_index("vessel_name")
    assert saved.notes.to_dict() == {"A": "Blocks 1,2 and 3", "B": "Blocks 4,5 and 6"}
    assert saved.block.to_dict() == {"A": "1,2", "B": "4,5"}
    assert saved.water_depth_m.to_dict() == {"A": 1250.0, "B": 1500.0}


def test_only_measurement_cells_separate_note_digits(tmp_path):
    scraper = FPSOScraper(output_dir=tmp_path)
    html = (
        "<table><tr><th>Draught</th><th>Remarks</th></tr>"
        "<tr><td>12,5</td><td>Deck m<sup>2</sup></td></tr>"
        '<tr><td>9,750<a href="#fn1">1</a> m</td><td>Ref1<a href="#fn2">2</a></td></tr>'
        "</table>"
    )
    (table,) = scraper.extract_tables(html)
    assert table["Remarks"].tolist() == ["Deck m2", "Ref12"]
    assert table["Draught"].iloc[1].startswith("9.750 ")


@pytest.mark.parametrize("invalid", ["True", "inf", "1.50.0", "invalid"])
def test_invalid_html_measurements_stop_publication(tmp_path, monkeypatch, invalid):
    assert _scrape_depths(tmp_path, monkeypatch, [("A", invalid)]) is None


@pytest.mark.parametrize(
    "value",
    [
        None, np.nan, True, np.bool_(False), np.ma.masked, np.int32(1), 1j,
        np.timedelta64(1, "D"), np.datetime64("2026-01-01"), "invalid",
    ],
)
def test_vessel_headers_require_a_dataframe(tmp_path, value):
    with pytest.raises(TypeError, match="DataFrame"):
        FPSOScraper(output_dir=tmp_path).standardize_columns(value)


@pytest.mark.parametrize("html", [None, np.nan, b"<table></table>", 12])
def test_extract_tables_refuses_non_text(tmp_path, html):
    with pytest.raises(TypeError):
        FPSOScraper(output_dir=tmp_path).extract_tables(html)


@pytest.mark.parametrize(
    "invalid",
    [
        True,
        np.bool_(False),
        np.ma.masked,
        np.inf,
        1 + 2j,
        complex(np.nan, 2),
        pd.NaT,
        np.datetime64("NaT"),
        np.timedelta64("NaT"),
        datetime(2026, 1, 1),
        timedelta(days=1),
        np.timedelta64(1, "D"),
        np.datetime64("2026-01-01"),
        "1,,500 m",
        "1,,500 [a]",
        "1,500.0.0 ft",
        pytest.param("9" * 310 + ",5", id="overflow"),
    ],
)
def test_invalid_measurements_rejected_before_conversion(invalid):
    column = pd.Series(["125,5", invalid], name="Water_depth", dtype=object)
    with pytest.raises(ValueError, match="Water_depth"):
        _parse_html_column(column)


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "hidden",
    [
        # International foot: 4,921.26 ft * 0.3048 m/ft = 1,500.000048 m.
        "1,500 m (4,921.26 feet)",
        "1,500 m (1.5 km)",
        "<sup>1</sup> 1,500.0 m",
        "[1] 1,500.0 m",
        "[1,2] 1,500 m",
        "1,500 m [2,3]",
    ],
)
def test_later_numbers_in_a_cell_cannot_hide_a_conflict(
    tmp_path, monkeypatch, hidden, reverse
):
    rows = [("A", "125,5"), ("B", "1,250 m"), ("C", hidden)]
    if reverse:
        rows.reverse()
    assert _scrape_depths(tmp_path, monkeypatch, rows) is None


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("hidden", ["[1,2] 1,500 m", "1,500 m (4,921 ft)", "[1] 1,500 m"])
def test_unresolved_multi_number_cells_stop_publication(
    tmp_path, monkeypatch, hidden, reverse
):
    # Without the guard, [1,2] would mark the column as decimal-comma and
    # save B as 1.25 m, or the writer would read the reference 1 as 1 m.
    rows = [("B", "1,250 m"), ("C", hidden)]
    if reverse:
        rows.reverse()
    assert _scrape_depths(tmp_path, monkeypatch, rows) is None


@pytest.mark.parametrize("reverse", [False, True])
def test_second_measurement_confirms_grouping(tmp_path, monkeypatch, reverse):
    rows = [("B", "1,250 m"), ("C", "1,500 m (1.5 km)")]
    if reverse:
        rows.reverse()
    assert _scrape_depths(tmp_path, monkeypatch, rows) == {"B": 1250.0, "C": 1500.0}


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("reference", ["1,2", "1, 2", "1,234"])
@pytest.mark.parametrize("markup", ["[{}]", "<sup>{}</sup>"])
def test_leading_reference_before_integer_stops_export(
    tmp_path, monkeypatch, reference, markup, reverse
):
    rows = [("A", "1,250 m (4101 feet)"), ("B", "900 m"), ("C", "2,000 m (6562 feet)")]
    if reverse:
        rows.reverse()
    assert _scrape_depths(tmp_path / "control", monkeypatch, rows) == {
        "A": 1250.0, "B": 900.0, "C": 2000.0
    }
    rows[1] = ("B", f"{markup.format(reference)} 900 m")
    assert _scrape_depths(tmp_path / "unresolved", monkeypatch, rows) is None


def test_multi_number_helper_inputs():
    column = pd.Series(["1,250 m", "1,500 m (1.5 km)", np.int32(7), np.nan], name="water_depth")
    parsed = _parse_html_column(column)
    assert parsed.iloc[:3].tolist() == ["1250 m", "1500 m (1.5 km)", 7]
    assert pd.isna(parsed.iloc[3])
    with pytest.raises(ValueError, match="Unresolved"):
        _parse_html_column(pd.Series(["[1,2] 1,500 m"], name="water_depth"))
    with pytest.raises(ValueError, match="Malformed"):
        _parse_html_column(pd.Series(["1,500 m (1.5.0 km)"], name="water_depth"))
