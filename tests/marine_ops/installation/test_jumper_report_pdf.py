"""Optional PDF output for the jumper installation report (#6962, decision on #479).

WeasyPrint is an optional extra. Both tests run without it: one makes the
import fail, the other supplies a fake module that writes ``%PDF`` bytes.
"""
import sys
import types
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation import jumper_report
from digitalmodel.marine_ops.installation.jumper_installation import run_pipeline

SPEC = (
    Path(__file__).resolve().parents[3]
    / "docs/domains/orcaflex/subsea/jumper/installation/gom_tieback_mf_plet/spec.yml"
)


@pytest.fixture(scope="module")
def output(tmp_path_factory):
    return run_pipeline(
        str(SPEC), str(tmp_path_factory.mktemp("pipeline")), run_orcaflex=False, run_go_no_go=False
    )


def test_missing_weasyprint_writes_html_and_warns(output, tmp_path, monkeypatch):
    monkeypatch.setitem(sys.modules, "weasyprint", None)  # import raises ImportError
    with pytest.warns(UserWarning, match="WeasyPrint"):
        result = jumper_report.write_installation_report_pdf(output, str(tmp_path))
    assert result.html == tmp_path / "jumper_installation.html"
    assert result.html.is_file()
    assert result.pdf is None
    assert not list(tmp_path.glob("*.pdf"))
    assert len(result.warnings) == 1 and "WeasyPrint" in result.warnings[0]


def test_fake_weasyprint_returns_pdf_next_to_html(output, tmp_path, monkeypatch):
    calls = []

    class HTML:
        def __init__(self, filename):
            calls.append(Path(filename))

        def write_pdf(self, target):
            Path(target).write_bytes(b"%PDF-1.7\n%fake\n")

    monkeypatch.setitem(sys.modules, "weasyprint", types.SimpleNamespace(HTML=HTML))
    result = jumper_report.write_installation_report_pdf(output, str(tmp_path))
    assert result.pdf == tmp_path / "jumper_installation.pdf"
    assert result.pdf.read_bytes().startswith(b"%PDF")
    assert calls == [result.html]
    assert result.warnings == ()


def test_default_html_unchanged_and_no_pdf(output, tmp_path):
    html = jumper_report.write_installation_report(output, str(tmp_path))
    assert html == tmp_path / "jumper_installation.html"
    assert not list(tmp_path.glob("*.pdf"))
