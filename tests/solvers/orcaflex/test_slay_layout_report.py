"""Committed S-lay layout schematics and their report section (#2431, plan Steps 4-5)."""

import re
from html.parser import HTMLParser
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex.slay_layout_campaign import case_ids
from digitalmodel.solvers.orcaflex.slay_layout_reader import read_layout
from digitalmodel.solvers.orcaflex.slay_layout_svg import render_svg

ROOT = Path(__file__).resolve().parents[3]
CAMPAIGN = ROOT / "docs/domains/pipeline-installation/slay-campaign"
SCHEMATICS = CAMPAIGN / "schematics"
CASES = ["d0-t0", "d0-t1", "d0-t2", "d1-t0", "d1-t1", "d1-t2"]  # case-table.yml cases


class _Section(HTMLParser):
    """Collect <img src> and <figcaption> text inside the layout-schematics section."""

    def __init__(self):
        super().__init__()
        self.inside = False
        self.in_caption = False
        self.images: list[str] = []
        self.captions: list[str] = []

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == "h2":
            self.inside = attrs.get("id") == "layout-schematics"
        elif self.inside and tag == "img":
            self.images.append(attrs.get("src", ""))
        elif self.inside and tag == "figcaption":
            self.in_caption = True
            self.captions.append("")

    def handle_endtag(self, tag):
        if tag == "figcaption":
            self.in_caption = False

    def handle_data(self, data):
        if self.in_caption:
            self.captions[-1] += data


def _report() -> str:
    return (CAMPAIGN / "analysis.html").read_text(encoding="utf-8")


def test_committed_schematics_cover_exactly_the_case_table():
    assert case_ids(CAMPAIGN) == CASES
    assert sorted(p.name for p in SCHEMATICS.iterdir()) == [f"{c}.svg" for c in CASES]


@pytest.mark.parametrize("case", CASES)
def test_committed_schematic_equals_regenerated_bytes(case):
    committed = (SCHEMATICS / f"{case}.svg").read_bytes().replace(b"\r\n", b"\n")
    regenerated = render_svg(read_layout(CAMPAIGN / "models" / case / "master.yml"))
    assert "\r" not in regenerated
    assert committed == regenerated.encode("utf-8")
    assert b"Plan (x, y)" in committed and b"Elevation (x, z)" in committed
    assert b"suspended configuration not computed" in committed


def test_report_section_shows_each_schematic_in_case_order_with_a_caption():
    section = _Section()
    section.feed(_report())
    assert section.images == [f"schematics/{c}.svg" for c in CASES]
    assert len(section.captions) == len(CASES)
    for case, caption in zip(CASES, section.captions):
        assert caption.startswith("Figure ") and case in caption


def test_report_states_declared_inputs_only_and_keeps_counts_and_anchors():
    report = _report()
    assert '<h2 id="layout-schematics">Layout schematics</h2>' in report
    assert report.index('id="layout-schematics"') < report.index('id="analytical-method"')
    assert "Native runs attempted on the regenerated inputs: 0" in report
    assert "suspended configuration is not computed" in report
    assert "1.485 m from the pipe axis, normal to the support path" in report
    for anchor in ("acceptance-assessment", "native-results", "driver-retention", "analytical-method"):
        assert f'id="{anchor}"' in report
    rows = re.findall(r"<tr><td>(\d+)</td><td>(\d{4}-\d{2}-\d{2})</td>", report)
    assert [int(r) for r, _ in rows] == [0, 1, 2, 3, 4, 5, 6]
    assert rows[4][1] == "2026-12-24"
    assert rows[5][1] == "2026-12-24"
