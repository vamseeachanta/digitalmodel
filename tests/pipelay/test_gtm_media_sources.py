"""The GTM demo GIFs are rendered from the current results (#4389).

A GIF cannot be read back cheaply, so each generator records the digests of the
GIF and of its results. These tests compare the record with the committed files.
"""

import html
import importlib.util
import json
import re
from pathlib import Path

import pytest

GTM = Path(__file__).resolve().parents[2] / "examples" / "demos" / "gtm"
MEDIA = GTM / "media"
GIFS = sorted(p.name for p in MEDIA.glob("*.gif"))


def _sources():
    spec = importlib.util.spec_from_file_location("gtm_media_sources", MEDIA / "media_sources.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_every_gif_is_listed_and_has_a_generator():
    readme = (MEDIA / "README.md").read_text(encoding="utf-8")
    listed = sorted(re.findall(r"^\| `([^`]+\.gif)` \|", readme, re.MULTILINE))
    written = sorted(
        name for path in MEDIA.glob("generate_*.py")
        for name in re.findall(r'^OUTPUT_GIF = SCRIPT_DIR / "([^"]+)"',
                               path.read_text(encoding="utf-8"), re.MULTILINE))
    assert GIFS
    assert listed == GIFS
    assert written == GIFS


@pytest.mark.parametrize("gif", GIFS)
def test_gif_was_rendered_from_the_current_results(gif):
    sources = _sources()
    entry = json.loads(sources.RECORD.read_text(encoding="utf-8"))[gif]
    assert entry["sha256"] == sources.gif_digest(gif)
    assert entry["results"]
    for name, digest in entry["results"].items():
        assert digest == sources.results_digest(name), f"render {gif} again: {name} changed"


def test_demo_04_report_shows_the_verdicts_of_the_results():
    """The GIF scrolls through this report; its table must match the results."""
    cases = json.loads((GTM / "results" / "demo_04_shallow_pipelay_results.json")
                       .read_text(encoding="utf-8"))["cases"]
    report = (GTM / "output" / "demo_04_shallow_pipelay_report.html").read_text(encoding="utf-8")
    table = re.search(r"<table.*?</table>", report, re.DOTALL).group(0)
    rows = [[html.unescape(re.sub(r"<[^>]+>", "", cell)).strip()
             for cell in re.findall(r"<td.*?</td>", row, re.DOTALL)]
            for row in re.findall(r"<tr.*?</tr>", table, re.DOTALL)]
    shown = {(r[0], r[1].rstrip('"'), int(r[3])): r[-1].replace("-", "_") for r in rows if r}
    expected = {(c["vessel_name"], c["pipe_size"].removesuffix("in"), c["water_depth_m"]):
                c["overall_status"] for c in cases}
    assert len(expected) == 60
    assert shown == expected
    for size in ("12", "16", "20"):
        assert shown["Large PLV", size, 30] == "MARGINAL"


def test_comparison_matrix_page_ignores_catalog_citations(monkeypatch):
    """Citation-only edits (#5883) leave the comparison matrix GIF unchanged (#6226).

    The page shows no catalog titles or URLs, so editing them needs a new
    record but no new render. Stubs Playwright, which only main() uses.
    """
    import sys
    import types

    stub = types.ModuleType("playwright.sync_api")
    stub.sync_playwright = None
    monkeypatch.setitem(sys.modules, "playwright", types.ModuleType("playwright"))
    monkeypatch.setitem(sys.modules, "playwright.sync_api", stub)
    monkeypatch.syspath_prepend(str(MEDIA))
    spec = importlib.util.spec_from_file_location(
        "gtm_comparison_matrix_gif", MEDIA / "generate_comparison_matrix_gif.py")
    gen = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(gen)

    vessels = gen.load_json("vessel_comparison_matrix.json")
    structures = gen.load_json("structure_comparison_matrix.json")
    page = gen.build_html(vessels, structures)
    catalogs = vessels["suitability"]["catalogs"]
    cited = [ref for cat in catalogs.values() for ref in cat["sources"].values()]
    assert cited
    for ref in cited:
        assert ref["title"] not in page and ref["url"] not in page
        ref["title"], ref["url"] = "Edited title", "https://example.org/edited.pdf"
    assert gen.build_html(vessels, structures) == page
