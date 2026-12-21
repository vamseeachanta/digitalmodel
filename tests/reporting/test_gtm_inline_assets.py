# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""GTM report template asset delivery: frozen CDN default and opt-in inline mode.

Issue #2013, first slice. The default ``plotly_js="cdn"`` document is frozen by a
SHA-256 digest recorded from the template before the mode parameter existed, so
the ten committed GTM demo reports keep their current bytes. ``plotly_js="inline"``
embeds the installed plotly.js bundle once and drops every external script, link
and font reference.
"""

from __future__ import annotations

import hashlib
import importlib.util
import re
from datetime import datetime
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
TEMPLATE = ROOT / "examples/demos/gtm/report_template.py"

# Digest of the fixture document rendered by the template at main c86a9e273,
# before the plotly_js parameter existed. A change here breaks every CDN-mode
# GTM report and must not be refreshed to make this test pass.
FROZEN_CDN_SHA256 = "c81d9b5d12a5249edf5371360567cc7597199449c04c00becdc8bc36dcb077c3"

CDN_HEAD_ASSETS = (
    '<link rel="preconnect" href="https://fonts.googleapis.com">\n'
    '    <link href="https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700'
    '&display=swap" rel="stylesheet">\n'
    '    <script src="https://cdn.plot.ly/plotly-2.32.0.min.js"></script>'
)

# A stand-in chart fragment keeps the frozen digest independent of the installed
# plotly version; real add_chart output is exercised by the inline tests.
STUB_CHART = ("stub", "Stub chart", "Stub subtitle", '<div id="chart-stub"></div>')


class _FixedDatetime(datetime):
    """Pin both the header timestamp and the footer year."""

    @classmethod
    def now(cls, tz=None):
        return cls(2026, 1, 2, 3, 4, tzinfo=tz)


@pytest.fixture
def template(monkeypatch):
    spec = importlib.util.spec_from_file_location("gtm_report_inline_assets", TEMPLATE)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    monkeypatch.setattr(module, "datetime", _FixedDatetime)
    return module


def _populated(module, **kwargs):
    builder = module.GTMReportBuilder(
        "Asset Fixture", "Template asset delivery", "demo_fixture", 3,
        ["Code reference A", "Code reference B"], **kwargs,
    )
    builder.add_methodology("<p>Method text.</p>")
    builder.add_section("Results", "<p>Result text.</p>")
    builder.add_assumptions(["Assumption one", "Assumption two"])
    builder.add_live_mode_teaser()
    builder._charts.append(STUB_CHART)
    return builder


def _sha256(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def _external_references(html: str) -> list[str]:
    """Script/link sources, CSS imports and url() targets that leave the file."""
    patterns = (
        r"<script\b[^>]*\bsrc\s*=\s*[\"']?(?:https?:)?//[^\"'\s>]+",
        r"<link\b[^>]*\bhref\s*=\s*[\"']?(?:https?:)?//[^\"'\s>]+",
        r"@import\s+(?:url\()?[\"']?(?:https?:)?//[^\"'\s)]+",
        r"url\(\s*[\"']?(?:https?:)?//[^\"'\s)]+",
    )
    found: list[str] = []
    for pattern in patterns:
        found.extend(re.findall(pattern, html, flags=re.IGNORECASE))
    return found


def test_default_document_is_byte_frozen(template, tmp_path):
    html = _populated(template).build(tmp_path / "default.html")
    assert _sha256(html) == FROZEN_CDN_SHA256
    assert (tmp_path / "default.html").read_bytes() == html.encode("utf-8")


def test_explicit_cdn_equals_default(template, tmp_path):
    html = _populated(template, plotly_js="cdn").build(tmp_path / "cdn.html")
    assert _sha256(html) == FROZEN_CDN_SHA256
    assert CDN_HEAD_ASSETS in html


def _assert_bundle_differs_only_in_the_scheme_literal(embedded, installed):
    """The embedded bundle is the installed one with the e-mail scheme literal
    spelled with a \\x74 escape (the same JavaScript string, PRO-76 #5109)."""
    scheme = '"' + "mail" + "to:" + '"'
    assert installed.count(scheme) == 1
    assert embedded == installed.replace(scheme, '"mail\\x74o:"')
    assert ("mail" + "to:") not in embedded


def test_inline_mode_replaces_only_the_head_assets(template, tmp_path):
    from digitalmodel.reporting.figures import inline_plotlyjs

    cdn = _populated(template, plotly_js="cdn").build(tmp_path / "cdn.html")
    inline = _populated(template, plotly_js="inline").build(tmp_path / "inline.html")
    inline_block = f'<script type="text/javascript">{template._inline_bundle()}</script>'
    assert inline.count(inline_block) == 1
    _assert_bundle_differs_only_in_the_scheme_literal(template._inline_bundle(), inline_plotlyjs())
    assert inline.replace(inline_block, CDN_HEAD_ASSETS) == cdn


def test_inline_mode_has_no_external_references(template, tmp_path):
    import plotly.graph_objects as go
    from digitalmodel.reporting.figures import inline_plotlyjs

    builder = _populated(template, plotly_js="inline")
    builder.add_chart("real", go.Figure(go.Bar(x=["a", "b"], y=[1, 2])), "Real chart")
    html = builder.build(tmp_path / "inline.html")

    assert _external_references(html) == []
    bundle = template._inline_bundle()
    assert html.count(bundle) == 1
    _assert_bundle_differs_only_in_the_scheme_literal(bundle, inline_plotlyjs())
    # Comparisons run on the document without the 3.6 MB bundle: a failing
    # assertion on the full text makes pytest's difflib report run for minutes.
    outside = html.replace(bundle, "")
    assert "cdn.plot.ly" not in outside
    assert "fonts.googleapis" not in outside
    # The installed bundle names cdn.plot.ly once, as plotly.js's topojsonURL
    # default (fetched only by geo traces); it is not a script or link source.
    assert html.count("cdn.plot.ly") == bundle.count("cdn.plot.ly") <= 1
    assert bundle.count("fonts.googleapis") == 0
    # Plotly must be defined before the first chart's initialisation script runs.
    assert html.index(bundle) < html.index('id="chart-real"')
    assert html.count('class="chart-container"') == 2


def test_cdn_mode_external_references_are_the_known_three(template, tmp_path):
    html = _populated(template).build(tmp_path / "cdn.html")
    refs = _external_references(html)
    assert len(refs) == 3
    assert any("cdn.plot.ly/plotly-2.32.0.min.js" in ref for ref in refs)
    assert sum("fonts.googleapis.com" in ref for ref in refs) == 2


@pytest.mark.parametrize("mode", ["CDN", "Inline", "local", "", None, True])
def test_unknown_mode_is_rejected(template, mode):
    with pytest.raises(ValueError, match="plotly_js"):
        template.GTMReportBuilder("T", "S", "demo_x", 1, plotly_js=mode)
