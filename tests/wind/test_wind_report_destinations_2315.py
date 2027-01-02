"""Issue #2315: the wind page generators refuse colliding destinations before any write."""

from __future__ import annotations

import hashlib
import os
from pathlib import Path

import pytest

from digitalmodel.wind import benchmark_report, spread_report

pytest.importorskip("matplotlib")

DOCS = Path(__file__).resolve().parents[2] / "docs" / "domains" / "wind"
SPREAD_TEXT = (DOCS / "spread-study.md").read_text(encoding="utf-8")
LOOKUP_TEXT = (DOCS / "verification-lookup.md").read_text(encoding="utf-8")
BENCHMARK_TEXT = (DOCS / "benchmark-structures.md").read_text(encoding="utf-8")
STALE = "| stale | table |"


def _stale(text: str, key: str) -> str:
    """Replace one generated block body, so a rewrite of the page changes its bytes."""
    start = text.index(f"<!-- generated:{key} -->\n") + len(f"<!-- generated:{key} -->\n")
    end = text.index(f"<!-- /generated:{key} -->")
    return text[:start] + STALE + "\n" + text[end:]


def _tree(root: Path) -> dict[str, str]:
    return {str(p.relative_to(root)): hashlib.sha256(p.read_bytes()).hexdigest()
            for p in sorted(root.rglob("*")) if p.is_file()}


def _put(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return path


# ------------------------------------------------------------------ spread_report


def _spread_case(tmp_path: Path, case: str) -> tuple[Path, Path]:
    spread = _put(tmp_path / "spread-study.md", _stale(SPREAD_TEXT, "summary"))
    if case == "same page":
        return spread, spread
    if case == "case alias":
        return spread, tmp_path / "SPREAD-STUDY.md"
    if case == "dot-dot alias":
        return spread, tmp_path / "figures" / ".." / "spread-study.md"
    if case == "hard link":
        lookup = tmp_path / "linked.md"
        os.link(spread, lookup)
        return spread, lookup
    if case == "lookup page is a run CSV":
        return spread, _put(tmp_path / "figures" / "spread-stack.csv", LOOKUP_TEXT)
    if case == "lookup page is a figure":
        return spread, _put(tmp_path / "figures" / "spread-pipe-rack.png", LOOKUP_TEXT)
    if case == "spread page is the lookup CSV":
        lookup = _put(tmp_path / "verification-lookup.md", LOOKUP_TEXT)
        return _put(tmp_path / "wind-force-1m2-lookup.csv", _stale(SPREAD_TEXT, "summary")), lookup
    if case == "lookup CSV hard-linked to the spread page":
        lookup = _put(tmp_path / "other" / "verification-lookup.md", LOOKUP_TEXT)
        os.link(spread, lookup.parent / "wind-force-1m2-lookup.csv")
        return spread, lookup
    raise AssertionError(case)


@pytest.mark.parametrize("case", ["same page", "case alias", "dot-dot alias", "hard link",
                                  "lookup page is a run CSV", "lookup page is a figure",
                                  "spread page is the lookup CSV",
                                  "lookup CSV hard-linked to the spread page"])
def test_spread_write_refuses_colliding_destinations_before_any_write(tmp_path, case):
    spread, lookup = _spread_case(tmp_path, case)
    before = _tree(tmp_path)
    with pytest.raises(ValueError, match="distinct"):
        spread_report.write(spread, lookup)
    assert _tree(tmp_path) == before
    if case not in {"dot-dot alias", "lookup page is a run CSV", "lookup page is a figure"}:
        assert not (tmp_path / "figures").exists()


def test_spread_write_leaves_the_spread_page_when_the_lookup_page_cannot_render(tmp_path):
    spread = _put(tmp_path / "spread-study.md", _stale(SPREAD_TEXT, "summary"))
    lookup = _put(tmp_path / "verification-lookup.md", LOOKUP_TEXT.replace("generated:lookup", "generated:other"))
    before = _tree(tmp_path)
    with pytest.raises(ValueError, match="lookup"):
        spread_report.write(spread, lookup)
    assert _tree(tmp_path) == before


def test_spread_write_with_pages_in_different_folders(tmp_path):
    spread = _put(tmp_path / "a" / "spread-study.md", _stale(SPREAD_TEXT, "summary"))
    lookup = _put(tmp_path / "b.v1.md" / "verification-lookup", _stale(LOOKUP_TEXT, "lookup"))
    spread_report.write(str(spread), str(lookup))
    assert STALE not in spread.read_text(encoding="utf-8")
    assert STALE not in lookup.read_text(encoding="utf-8")
    for key in ("stack", "pipe-rack", "ship", "topsides"):
        assert (tmp_path / "a" / "figures" / f"spread-{key}.csv").is_file()
        assert (tmp_path / "a" / "figures" / f"spread-{key}.png").is_file()
    assert (tmp_path / "b.v1.md" / "wind-force-1m2-lookup.csv").read_text(encoding="utf-8").startswith("code,")


# --------------------------------------------------------------- benchmark_report


@pytest.mark.parametrize("link", ["hard", "symbolic"])
@pytest.mark.parametrize("name", ["benchmark-stack.csv", "benchmark-ship.png", "benchmark-topsides.csv",
                                  "benchmark-stack-crosswind.csv", "benchmark-stack-crosswind.png"])
def test_benchmark_write_refuses_an_output_linked_to_the_page(tmp_path, name, link):
    """The outputs sit one folder below the page, so only a link can make one of them the page."""
    page = _put(tmp_path / "benchmark-structures.md", _stale(BENCHMARK_TEXT, "summary"))
    (tmp_path / "figures").mkdir()
    if link == "hard":
        os.link(page, tmp_path / "figures" / name)
    else:
        (tmp_path / "figures" / name).symlink_to(page)
    before = _tree(tmp_path)
    with pytest.raises(ValueError, match="distinct"):
        benchmark_report.write(page)
    assert _tree(tmp_path) == before


def test_benchmark_write_regenerates_an_extensionless_page(tmp_path):
    page = _put(tmp_path / "figures.md" / "benchmark-structures", _stale(BENCHMARK_TEXT, "summary"))
    benchmark_report.write(str(page))
    assert STALE not in page.read_text(encoding="utf-8")
    assert (tmp_path / "figures.md" / "figures" / "benchmark-stack-crosswind.csv").is_file()
