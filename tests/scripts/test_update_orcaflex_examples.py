"""Tests for scripts/update_orcaflex_examples.py. No test uses the network."""

import importlib.util
import io
import re
import sys
import zipfile
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "docs/domains/orcaflex/examples/catalog/orcina_examples_catalogue.md"


def _load():
    path = ROOT / "scripts/update_orcaflex_examples.py"
    spec = importlib.util.spec_from_file_location("update_orcaflex_examples", path)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module  # dataclasses look the module up by name
    spec.loader.exec_module(module)
    return module


updater = _load()


def panel(code="Q01", title="Sample", date="2026-12-14 10:08:35", size="14Mb"):
    """One example panel with the structure the site used on 2026-12-18."""
    base = f"https://example.invalid/{code.lower()}/{code} {title}"
    return f"""
    <div class="row examples"><div class="col-md-12 example-panel">
      <h3 id="1">{code} {title}</h3>
      <a href="{base}.zip" class="btn">Example<i>ZIP file ({size})</i></a>
      <a href="{base}.pdf" class="btn">Description<i>PDF file (270Kb)</i></a>
      <!--<h6> Zip file : {size} </h6>-->
      <!-- {date} -->
      <a href="{base}.pdf"><img src="preview.png"/></a>
    </div></div>"""


class FakeResponse:
    def __init__(self, text="", content=b"", error=None):
        self.text, self.content, self.error = text, content, error

    def raise_for_status(self):
        if self.error:
            raise self.error

    def iter_content(self, chunk_size):
        yield self.content

    def __enter__(self):
        return self

    def __exit__(self, *exc):
        return False


class FakeSession:
    """Serves category pages by key and any other URL as a zip file."""

    def __init__(self, pages, content=b""):
        self.pages, self.content, self.headers, self.urls = pages, content, {}, []

    def get(self, url, params=None, **kwargs):
        self.urls.append(url)
        if params:
            page = self.pages[params["key"]]
            return page if isinstance(page, FakeResponse) else FakeResponse(text=page)
        return FakeResponse(content=self.content)


@pytest.fixture
def run(monkeypatch, tmp_path):
    """Run main() on category k against a fake site."""
    monkeypatch.setattr(updater, "REQUEST_DELAY_S", 0)
    index = tmp_path / "index.json"

    def _run(page, *args, content=b""):
        session = FakeSession({"k": page}, content)
        monkeypatch.setattr(updater.requests, "Session", lambda: session)
        code = updater.main(["--categories", "k", "--index", str(index), *args])
        return code, session

    _run.index = index
    return _run


def test_parse_reads_every_field():
    (example,) = updater.parse_category_page(panel(), "k")
    assert example == updater.Example(
        code="Q01", title="Sample", category="Renewables", updated="2026-12-14",
        zip_url="https://example.invalid/q01/Q01 Sample.zip", zip_mb=14.0,
        pdf_url="https://example.invalid/q01/Q01 Sample.pdf",
    )


@pytest.mark.parametrize(
    ("size", "expected"), [("14Mb", 14.0), ("540Kb", 0.54), ("1.5Gb", 1500.0), ("?", None)]
)
def test_parse_size_units(size, expected):
    assert updater.parse_category_page(panel(size=size), "k")[0].zip_mb == expected


@pytest.mark.parametrize(
    "html",
    ["<html></html>", panel(code="Untitled"), panel().replace(".zip", ".7z")],
    ids=["no examples", "no code", "no zip link"],
)
def test_changed_site_layout_is_an_error(html):
    with pytest.raises(updater.SiteFormatError):
        updater.parse_category_page(html, "k")


def test_compare_reports_new_changed_and_withdrawn(run, capsys):
    old = updater.parse_category_page(
        panel("Q01") + panel("Q02") + panel("Q03"), "k"
    )
    updater.write_index(run.index, {row.code: row for row in old})
    page = panel("Q01") + panel("Q02", date="2026-12-17 17:55:01") + panel("Q04")
    code, _ = run(page)
    out = capsys.readouterr().out
    assert code == 3
    assert re.findall(r"^(new|changed|withdrawn)\s+(Q\d\d)", out, re.M) == [
        ("new", "Q04"), ("changed", "Q02"), ("withdrawn", "Q03"),
    ]


def test_unchanged_site_returns_zero_and_downloads_nothing(run):
    rows = updater.parse_category_page(panel(), "k")
    updater.write_index(run.index, {row.code: row for row in rows})
    code, session = run(panel())
    assert code == 0
    assert session.urls == [updater.ORCINA_EXAMPLES_URL]


def test_fetch_failure_is_not_reported_as_unchanged(run):
    code, _ = run(FakeResponse(error=updater.requests.HTTPError("503")))
    assert code == 1


def test_compare_ignores_categories_that_were_not_read():
    recorded = {
        row.code: row for row in updater.parse_category_page(panel("C01"), "c")
    }
    assert updater.compare(recorded, {}, ["k"])["withdrawn"] == []


def test_download_unpacks_by_code_and_date(run, tmp_path):
    buffer = io.BytesIO()
    with zipfile.ZipFile(buffer, "w") as archive:
        archive.writestr("model.sim", b"x")
        archive.writestr("build.py", "pass")
    out = tmp_path / "private"
    code, _ = run(
        panel(), "--download", "q01", "--output-dir", str(out),
        "--delete-binaries", "--delete-zips", content=buffer.getvalue(),
    )
    assert code == 3  # the example is not in the index yet
    files = [p.relative_to(out).as_posix() for p in out.rglob("*") if p.is_file()]
    assert files == ["Q01/2026-12-14/files/build.py"]


def test_download_into_this_repository_is_refused(run):
    inside = ROOT / "docs/domains/orcaflex/examples/raw"
    code, session = run(panel(), "--download", "Q01", "--output-dir", str(inside))
    assert code == 1
    assert session.urls == []  # refused before any request


def test_download_of_an_unknown_code_fails(run, tmp_path):
    code, session = run(panel(), "--download", "Q99", "--output-dir", str(tmp_path / "p"))
    assert code == 1
    assert len(session.urls) == 1


def test_catalogue_lists_every_recorded_example_with_its_date():
    """The written catalogue must keep up with the recorded index."""
    index = updater.load_index(updater.DEFAULT_INDEX)
    rows = re.findall(
        r"^\| ([A-Z]\d{2}) \|.*\| (\d{4}-\d{2}-\d{2}) \| "
        r"(?:converted|held|missing|new)\b",
        CATALOGUE.read_text(encoding="utf-8"),
        re.M,
    )
    assert rows == [(code, index[code].updated) for code in sorted(index)]
