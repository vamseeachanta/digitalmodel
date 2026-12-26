"""The report gallery is a whitelist of the HTML pages under docs/api (#913).

Every HTML page under ``docs/api`` is either linked from ``docs/api/gallery.md``
or listed in ``EXCLUDED`` with a reason, every gallery link resolves to a
tracked page, and the gallery is reachable from the mkdocs navigation.
"""
from __future__ import annotations

import re
from pathlib import Path

import yaml

REPO_ROOT = Path(__file__).resolve().parents[2]
DOCS_API = REPO_ROOT / "docs" / "api"
GALLERY = DOCS_API / "gallery.md"
MKDOCS = REPO_ROOT / "mkdocs.yml"

# Pages under docs/api that the gallery does not list, each with its reason.
EXCLUDED = {
    "artificial-lift/dynacard-troubleshooting.html": "shows anonymised field measurements, not public data",
    "ffs/riser-joint-acceptance-explorer.html": "shows anonymised field measurements, not public data",
    "capabilities/index.html": "redirect to the canonical capabilities site, not a report",
    "ffs/build-wave-2026-07.html": "project status record, not an analysis",
    "ffs/ffs-readiness.html": "review evidence record, not an analysis",
    "hydro/unit-box-benchmark/benchmark_amplitude.html": "panel of the listed self-test report",
    "hydro/unit-box-benchmark/benchmark_combined.html": "panel of the listed self-test report",
    "hydro/unit-box-benchmark/benchmark_heatmap.html": "panel of the listed self-test report",
    "hydro/unit-box-benchmark/benchmark_phase.html": "panel of the listed self-test report",
}

_LINK = re.compile(r"\]\(([^)\s]+)\)")


def gallery_links(text: str) -> list[str]:
    """Return the page-relative link targets of a markdown text, in order."""
    return [t for t in _LINK.findall(text) if not re.match(r"[a-z]+:", t)]


def published_pages(root: Path = DOCS_API) -> set[str]:
    """Return every HTML page under ``root``, relative to it, with '/' separators."""
    return {p.relative_to(root).as_posix() for p in root.rglob("*.html")}


def _nav_targets(node) -> list[str]:
    if isinstance(node, str):
        return [node]
    if isinstance(node, list):
        return [t for item in node for t in _nav_targets(item)]
    if isinstance(node, dict):
        return [t for value in node.values() for t in _nav_targets(value)]
    return []


def test_gallery_is_in_mkdocs_nav() -> None:
    config = yaml.safe_load(MKDOCS.read_text(encoding="utf-8"))
    assert "gallery.md" in _nav_targets(config["nav"])


def test_every_gallery_link_resolves() -> None:
    links = gallery_links(GALLERY.read_text(encoding="utf-8"))
    assert links, "gallery lists no pages"
    missing = [t for t in links if not (DOCS_API / t).is_file()]
    assert not missing, f"gallery links to missing pages: {missing}"
    duplicates = sorted({t for t in links if links.count(t) > 1})
    assert not duplicates, f"gallery lists a page twice: {duplicates}"


def test_every_published_page_is_listed_or_excluded() -> None:
    listed = set(gallery_links(GALLERY.read_text(encoding="utf-8")))
    unaccounted = sorted(published_pages() - listed - set(EXCLUDED))
    assert not unaccounted, f"pages neither in the gallery nor excluded: {unaccounted}"


def test_exclusions_are_live_and_not_also_listed() -> None:
    listed = set(gallery_links(GALLERY.read_text(encoding="utf-8")))
    pages = published_pages()
    stale = sorted(set(EXCLUDED) - pages)
    assert not stale, f"excluded pages that no longer exist: {stale}"
    both = sorted(set(EXCLUDED) & listed)
    assert not both, f"pages both excluded and listed: {both}"
    assert all(reason.strip() for reason in EXCLUDED.values())


def test_gallery_links_ignore_external_urls() -> None:
    text = "[a](https://example.org/x.html) [b](hydro/x.html) [c](mailto:x@y.z)"
    assert gallery_links(text) == ["hydro/x.html"]


def test_unlisted_page_is_reported(tmp_path: Path) -> None:
    (tmp_path / "sub").mkdir()
    (tmp_path / "sub" / "new.html").write_text("<html></html>", encoding="utf-8")
    assert published_pages(tmp_path) == {"sub/new.html"}


# The gallery states that every listed page is built from public data, published
# benchmarks or synthetic inputs. A page that says it shows anonymised real
# measurements contradicts that sentence, so it must not be listed (#7023 read).
_ANONYMISED = re.compile(r"anonymi[sz]", re.IGNORECASE)


def test_no_listed_page_shows_anonymised_field_data() -> None:
    listed = gallery_links(GALLERY.read_text(encoding="utf-8"))
    flagged = sorted(
        t
        for t in listed
        if t.endswith(".html")
        and _ANONYMISED.search((DOCS_API / t).read_text(encoding="utf-8", errors="replace"))
    )
    assert not flagged, f"gallery lists pages that show anonymised field data: {flagged}"
