"""Check the page break using the same browser renderer as the report packs."""

from pathlib import Path

import pytest
from pypdf import PdfReader

from digitalmodel.reporting.pdf import render_pdf


def test_nozzle_summary_and_appendix_each_fit_one_page(tmp_path):
    root = Path(__file__).resolve().parents[2]
    report = root / "docs/domains/asset-integrity/calculix-nozzle-report.html"
    pdf = tmp_path / "nozzle.pdf"
    status = render_pdf(report, pdf)
    if not status.rendered:
        pytest.skip(status.message)
    pages = PdfReader(pdf).pages
    assert len(pages) == 2
    # PDF extraction may insert spaces between individually positioned glyphs.
    summary, appendix = ("".join(page.extract_text().split()) for page in pages)
    assert "Wayforward" in summary
    assert "Modelandindependentchecks" in appendix
    assert "FigureA1." in appendix
    assert "Signedshearandmomentbalance" in appendix
