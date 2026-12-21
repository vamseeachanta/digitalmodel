# ABOUTME: #1625 regression: standard report HTML never scrolls the page sideways.
# ABOUTME: Wide tables scroll inside their own block; masthead chips wrap on a phone.
"""Horizontal-overflow checks for the standard report engine (#1625).

The engineering-report HTML QA requires ``document.documentElement.scrollWidth``
to equal ``clientWidth`` at 1440x1000 and 390x844. The static test checks that
every rendered ``<table>`` sits inside a scroll container. The browser tests
measure the rendered page; they skip only when no Chromium-family browser can
be launched on the host.
"""

from __future__ import annotations

import shutil
from pathlib import Path

import pytest
import yaml
from bs4 import BeautifulSoup

from digitalmodel.reporting import StandardLabel, TableBlock, render_html
from digitalmodel.report_pack.workflow import router as report_pack_router

from .test_engine_golden import fixture_spec

REPO_ROOT = Path(__file__).resolve().parents[2]
#: Every committed report_pack example (the issue measured hull-girder and foam).
EXAMPLE_PACKS = (
    "report-pack",
    "hull-girder-report-pack",
    "foam-system-report-pack",
    "alt-fuel-report-pack",
)
VIEWPORTS = ((1440, 1000), (390, 844))
#: Classes whose CSS sets ``overflow-x:auto`` (standard_report.css, house CSS .kv).
SCROLL_CONTAINERS = {"tbl-wrap", "kv"}


def _wide_spec():
    """The golden fixture plus a 30-column table and six standard chips."""
    spec = fixture_spec()
    wide = TableBlock(
        title="Thirty-column screening summary",
        columns=[f"Column header {i}" for i in range(30)],
        units=["-"] * 30,
        rows=[[f"{i * 1.2345:.4f}" for i in range(30)] for _ in range(5)],
        source="synthetic layout fixture",
    )
    section = spec.sections[0]
    standards = [
        StandardLabel(code_id=f"DNV-RP-C20{i}", edition="2021", provenance="licensed copy")
        for i in range(6)
    ]
    return spec.model_copy(
        update={
            "standards": standards,
            "sections": [section.model_copy(update={"blocks": [*section.blocks, wide]})],
        }
    )


def test_every_table_sits_in_a_scroll_container():
    soup = BeautifulSoup(render_html(_wide_spec()), "html.parser")
    tables = soup.find_all("table")
    assert len(tables) >= 8
    for table in tables:
        classes = {c for parent in table.parents for c in (parent.get("class") or [])}
        assert classes & SCROLL_CONTAINERS, f"table outside a scroll container: {table.get('class')}"


def _launch(playwright):
    try:
        return playwright.chromium.launch()
    except Exception:
        pass
    candidates = [shutil.which(n) for n in ("chromium", "chromium-browser", "google-chrome", "chrome")]
    candidates.append("/opt/pw-browsers/chromium")
    for exe in candidates:
        if exe and Path(exe).is_file():
            try:
                return playwright.chromium.launch(executable_path=exe)
            except Exception:
                continue
    return None


@pytest.fixture(scope="module")
def browser():
    sync_api = pytest.importorskip("playwright.sync_api")
    with sync_api.sync_playwright() as playwright:
        launched = _launch(playwright)
        if launched is None:
            pytest.skip("no Chromium-family browser can be launched on this host")
        yield launched
        launched.close()


def _page_overflow(browser, html_path: Path) -> dict[tuple[int, int], int]:
    overflow = {}
    for width, height in VIEWPORTS:
        page = browser.new_page(viewport={"width": width, "height": height})
        page.goto(html_path.resolve().as_uri())
        scroll, client = page.evaluate(
            "[document.documentElement.scrollWidth, document.documentElement.clientWidth]"
        )
        page.close()
        overflow[(width, height)] = scroll - client
    return overflow


def test_wide_table_and_many_chips_do_not_widen_the_page(browser, tmp_path):
    html_path = tmp_path / "wide.html"
    html_path.write_text(render_html(_wide_spec()), encoding="utf-8")
    assert _page_overflow(browser, html_path) == {(1440, 1000): 0, (390, 844): 0}


@pytest.mark.parametrize("example", EXAMPLE_PACKS)
def test_example_report_pack_does_not_widen_the_page(browser, tmp_path, example):
    demo = REPO_ROOT / "examples" / "workflows" / example
    settings = yaml.safe_load((demo / "input.yml").read_text(encoding="utf-8"))
    pack = settings["report_pack"]
    pack["output_dir"] = str(tmp_path / "results")
    pack["pdf"] = "off"
    report_pack_router(
        {
            "basename": "report_pack",
            "report_pack": pack,
            "_config_dir_path": str(demo),
            "_config_file_path": str(demo / "input.yml"),
        }
    )
    html_path = tmp_path / "results" / "input_report.html"
    assert _page_overflow(browser, html_path) == {(1440, 1000): 0, (390, 844): 0}
