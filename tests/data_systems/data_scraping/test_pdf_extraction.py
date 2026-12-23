"""PDFExtractor on a generated catalogue table (#4982).

The PDF is drawn in the test with reportlab, so no catalogue is read. Needs
the optional ``pdfplumber`` package; skipped with that reason without it.
"""

from __future__ import annotations

import pytest

pytest.importorskip("pdfplumber", reason="PDFExtractor needs the optional pdfplumber package")
pytest.importorskip("reportlab", reason="the test PDF is drawn with reportlab")

from digitalmodel.data_systems.data_scraping.scrapers.pdf_extractor import PDFExtractor  # noqa: E402

ROWS = [
    ["Model", "Diameter", "Length", "Reaction"],
    ["SYN-1", "1.0", "2.0", "300"],
    ["SYN-2", "1.5", "3.0", "650"],
]


@pytest.fixture
def table_pdf(tmp_path):
    from reportlab.lib.pagesizes import A4
    from reportlab.platypus import SimpleDocTemplate, Table, TableStyle

    path = tmp_path / "synthetic_fenders.pdf"
    table = Table(ROWS)
    table.setStyle(TableStyle([("GRID", (0, 0), (-1, -1), 0.5, (0, 0, 0))]))
    SimpleDocTemplate(str(path), pagesize=A4).build([table])
    return path


def test_table_is_found_and_parsed(table_pdf, tmp_path):
    extractor = PDFExtractor(output_dir=tmp_path / "out")
    tables = extractor.extract_tables_from_pdf(table_pdf)
    assert len(tables) == 1
    assert list(tables[0]["Model"]) == ["SYN-1", "SYN-2"]
    assert set(tables[0]["pdf_page"]) == {1}

    specs = extractor.find_specification_tables(table_pdf)
    assert len(specs) == 1
    parsed = extractor.parse_fender_specifications(specs[0])
    assert list(parsed["diameter_m"]) == [1.0, 1.5]
    assert list(parsed["length_m"]) == [2.0, 3.0]
    assert list(parsed["reaction_force_kn"]) == [300, 650]


def test_text_extraction(table_pdf, tmp_path):
    text = PDFExtractor(output_dir=tmp_path / "out").extract_text_from_pdf(table_pdf)
    assert "SYN-2" in text and "650" in text
