"""#7600: the catenary usage page names only paths that exist, and pack citations fit it."""
from __future__ import annotations

import re
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PAGE = "docs/domains/catenary/catenary_usage_analysis.md"
PATH = re.compile(r"`((?:src|tests|docs)/[A-Za-z0-9_./-]+)`")
CITE = re.compile(re.escape(PAGE) + r":L(\d+)-L(\d+)\]")
PACKS = (
    "src/digitalmodel/subsea/catenary_riser/docs/agent-pack.md",
    "src/digitalmodel/marine_ops/marine_engineering/docs/agent-pack.md",
)


def test_every_repository_path_named_exists() -> None:
    text = (ROOT / PAGE).read_text(encoding="utf-8")
    missing = sorted({p for p in PATH.findall(text) if not (ROOT / p).exists()})
    assert missing == []


def test_agent_pack_citations_fall_inside_the_page() -> None:
    lines = len((ROOT / PAGE).read_text(encoding="utf-8").splitlines())
    for pack in PACKS:
        for start, end in CITE.findall((ROOT / pack).read_text(encoding="utf-8")):
            assert 1 <= int(start) <= int(end) <= lines, (pack, start, end, lines)


def test_pinned_example_is_listed_under_its_solver():
    rows = (ROOT / PAGE).read_text(encoding="utf-8").split("## Tests")[1].splitlines()
    owners = [row.split("|")[1].strip() for row in rows if "test_pinned_catenary_example.py" in row]
    assert owners == ["`marine_ops/marine_analysis/catenary/`"]


def test_adapter_distinguishes_the_two_force_routes():
    text = " ".join((ROOT / PAGE).read_text(encoding="utf-8").split())
    assert "force-input branch of `catenaryEquation` calls `subsea.catenary_riser.legacy.catenary_equation`" in text
    assert "`catenaryForces` computes the force components locally" in text
