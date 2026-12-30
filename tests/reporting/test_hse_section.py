"""Tests for the standard HSE and safety report appendix."""

from __future__ import annotations

import datetime as dt
import json
from html.parser import HTMLParser

import numpy as np
import pytest

from digitalmodel.reporting.hse_section import (
    HSE_BLOCKS,
    check_consistency,
    check_sidecar,
    hse_content,
    hse_section_spec,
    load_hse_appendix,
    markdown_to_html,
    with_hse_section,
)
from digitalmodel.reporting.skeleton import ReportSkeleton

HEADINGS = [h for _, h in HSE_BLOCKS.values()]


def _markdown(skip: int = 0) -> str:
    parts = ["## Appendix F HSE and safety", "", "Opening sentence.", ""]
    for n, heading in enumerate(HEADINGS, start=1):
        if n == skip:
            continue
        parts += [f"### F.{n} {heading}", ""]
        if n == 1:
            parts += ["| Source | Records |", "|---|---|", "| Synthetic set | 7 |", ""]
        elif n == 5:
            parts += [
                "| Finding or recommendation stated by the investigation | Case | Addressed in |",
                "|---|---|---|",
                "| Synthetic finding (p. 1) | 1 | Section 6.3 |",
                "",
            ]
        elif n == 6:
            parts += [
                "- [H1] Synthetic set. https://example.org/a.zip (read 2026-01-31).",
                "",
            ]
        else:
            parts += [f"Text of **part {n}** with <angle> brackets.", ""]
    return "\n".join(parts)


def _sidecar(**over) -> dict:
    base = {
        "equipment_class": "mooring_line",
        "sources": [
            {
                "source_id": "synthetic",
                "url": "https://example.org/a.zip",
                "retrieved": "2026-01-31",
            }
        ],
        "references": ["Synthetic set. https://example.org/a.zip (read 2026-01-31)."],
        "lessons": [{"key": "case#1", "addressed_in": "Section 6.3"}],
        "open_items": [],
    }
    base.update(over)
    return base


def _skeleton() -> ReportSkeleton:
    return ReportSkeleton.model_validate(
        {
            "title": "Mooring analysis",
            "require_provenance": False,
            "sections": [
                {
                    "key": "summary",
                    "label": "Summary",
                    "blocks": [{"key": "scope", "label": "Scope"}],
                }
            ],
        }
    )


def test_section_has_six_required_slots_with_fixed_headings() -> None:
    spec = hse_section_spec()
    assert spec.label == "Appendix F HSE and safety"
    assert [b.label for b in spec.blocks] == [
        f"F.{n} {h}" for n, h in enumerate(HEADINGS, start=1)
    ]
    assert all(b.required for b in spec.blocks)
    assert hse_section_spec("G").blocks[0].label == "G.1 Data used"


def test_with_hse_section_appends_once_and_report_is_incomplete_without_it() -> None:
    skeleton = with_hse_section(_skeleton())
    assert skeleton.sections[-1].key == "hse_safety"
    assert with_hse_section(skeleton) is skeleton
    status = skeleton.completeness({"scope": "<p>x</p>"})
    assert not status.complete and len(status.missing_blocks) == 6
    content = {"scope": "<p>x</p>", **hse_content(_markdown())}
    assert skeleton.completeness(content).complete
    assert "Appendix F HSE and safety" in skeleton.build_html(content)


def test_content_is_split_by_subsection_and_escaped() -> None:
    content = hse_content(_markdown())
    assert list(content) == list(HSE_BLOCKS)
    assert content["hse_data_used"].startswith("<h3>F.1 Data used</h3>")
    assert content["hse_references"].startswith(
        "<h3>F.6 References for this appendix</h3>"
    )
    assert "<td>Synthetic set</td><td>7</td>" in content["hse_data_used"]
    assert (
        "<strong>part 2</strong> with &lt;angle&gt; brackets"
        in content["hse_incident_history"]
    )
    assert '<a href="https://example.org/a.zip">' in content["hse_references"]


def test_missing_or_renamed_subsection_is_refused() -> None:
    with pytest.raises(ValueError, match="subsection 4"):
        hse_content(_markdown(skip=4))
    with pytest.raises(ValueError, match="not 'Incident history'"):
        hse_content(_markdown().replace("F.2 Incident history", "F.2 History"))


@pytest.mark.parametrize(
    "change,expected",
    [
        ({"sources": []}, "no data source listed"),
        (
            {
                "sources": [
                    {"source_id": "s", "url": "http://x", "retrieved": "2026-01-31"}
                ]
            },
            "no public link",
        ),
        (
            {
                "sources": [
                    {"source_id": "s", "url": "https://x", "retrieved": "Jan 2026"}
                ]
            },
            "no date read",
        ),
        ({"references": []}, "no references"),
        ({"lessons": [{"key": "c#1", "addressed_in": ""}]}, "no design response"),
        ({"open_items": ["lesson c#1 has no design response"]}, "open item"),
        ({"equipment_class": ""}, "no equipment class"),
    ],
)
def test_sidecar_checks(change, expected) -> None:
    assert any(expected in p for p in check_sidecar(_sidecar(**change)))


def test_ready_sidecar_has_no_problems_and_open_items_can_be_allowed() -> None:
    assert check_sidecar(_sidecar()) == []
    assert check_sidecar(_sidecar(open_items=["x"]), allow_open=True) == []


def test_load_appendix_reads_the_pair_of_files(tmp_path) -> None:
    md = tmp_path / "appendix.md"
    md.write_text(_markdown(), encoding="utf-8")
    md.with_suffix(".json").write_text(json.dumps(_sidecar()), encoding="utf-8")
    assert set(load_hse_appendix(md)) == set(HSE_BLOCKS)
    md.with_suffix(".json").write_text(
        json.dumps(_sidecar(open_items=["x"])), encoding="utf-8"
    )
    with pytest.raises(ValueError, match="not ready"):
        load_hse_appendix(md)
    assert load_hse_appendix(md, allow_open=True)


def test_markdown_subset() -> None:
    assert markdown_to_html("- a\n- b") == "<ul><li>a</li><li>b</li></ul>"
    assert markdown_to_html("<script>") == "<p>&lt;script&gt;</p>"


class _Anchors(HTMLParser):
    def __init__(self) -> None:
        super().__init__()
        self.attrs: list[dict] = []

    def handle_starttag(self, tag, attrs):
        if tag == "a":
            self.attrs.append(dict(attrs))


@pytest.mark.parametrize(
    "text",
    [
        'https://example.org/a"onmouseover="alert(1) x',
        "https://example.org/a'onmouseover='alert(1) x",
        'see https://example.org/a"><script>alert(1)</script>',
        "https://example.org/a<b onmouseover=x>",
    ],
)
def test_link_text_cannot_add_attributes_or_tags(text) -> None:
    out = markdown_to_html(text)
    parser = _Anchors()
    parser.feed(out)
    assert parser.attrs == [{"href": "https://example.org/a"}]
    assert "<script" not in out and "<b " not in out


def test_link_keeps_query_and_drops_trailing_full_stop() -> None:
    out = markdown_to_html("Read https://example.org/a?x=1&y=2 (read 2026-01-31).")
    parser = _Anchors()
    parser.feed(out)
    assert parser.attrs == [{"href": "https://example.org/a?x=1&y=2"}]
    assert out.endswith("(read 2026-01-31).</p>")


@pytest.mark.parametrize(
    "path", ["report.pdf", "report(final).pdf", "report(rev(a))"]
)
def test_parenthesized_reference_keeps_only_url_parentheses(tmp_path, path):
    url = f"https://example.org/{path}"
    reference = f"Investigation ({url})."
    data = _sidecar()
    data["references"].append(reference)
    md = tmp_path / "appendix.md"
    md.write_text(_markdown() + f"- {reference}\n", encoding="utf-8")
    md.with_suffix(".json").write_text(json.dumps(data), encoding="utf-8")

    rendered = load_hse_appendix(md)["hse_references"]
    parser = _Anchors()
    parser.feed(rendered)
    assert parser.attrs[-1] == {"href": url}
    assert f'Investigation (<a href="{url}">{url}</a>).' in rendered


@pytest.mark.parametrize(
    "value",
    [
        True,
        np.bool_(False),
        np.int64(1),
        np.uint32(2),
        np.ma.masked,
        float("nan"),
        None,
        dt.timedelta(days=1),
        np.timedelta64(1, "D"),
        dt.datetime(2026, 1, 1),
        np.datetime64("2026-01-01"),
        1j,
        "",
    ],
)
def test_reference_requires_nonblank_text_even_if_printed(value):
    data = _sidecar(references=[value])
    assert check_consistency(_markdown() + f"- {value}\n", data)
    assert check_consistency(value, _sidecar())
    assert check_consistency(_markdown(), value)
    if not isinstance(value, str):
        with pytest.raises(ValueError, match="text"):
            markdown_to_html(value)


@pytest.mark.parametrize(
    "response", ["", "   ", None, 7, "not yet assigned", " Not Yet Assigned "]
)
def test_unanswered_lesson_blocks_issue_but_not_a_draft(response) -> None:
    sidecar = _sidecar(lessons=[{"key": "c#1", "addressed_in": response}])
    assert check_sidecar(sidecar) == ["lesson c#1: no design response"]
    assert check_sidecar(sidecar, allow_open=True) == []


@pytest.mark.parametrize(
    "value", ["2026-02-30", "2026-13-01", "2026-1-31", "20260131", None, 20260131]
)
def test_impossible_or_malformed_date_read_is_refused(value) -> None:
    src = {"source_id": "s", "url": "https://example.org/a.zip", "retrieved": value}
    assert check_sidecar(_sidecar(sources=[src])) == ["source s: no date read"]


def test_text_must_print_each_source_and_reference() -> None:
    assert check_consistency(_markdown(), _sidecar()) == []
    stripped = _markdown().replace("(read 2026-01-31)", "")
    problems = check_consistency(stripped, _sidecar())
    assert "source synthetic: its link and date read are not in the text" in problems
    assert "a reference in the sidecar is not in the text" in problems


def test_load_refuses_text_that_lost_its_citation(tmp_path) -> None:
    md = tmp_path / "appendix.md"
    md.write_text(
        _markdown().replace("https://example.org/a.zip", "the data set"),
        encoding="utf-8",
    )
    md.with_suffix(".json").write_text(json.dumps(_sidecar()), encoding="utf-8")
    with pytest.raises(ValueError, match="not in the text"):
        load_hse_appendix(md)


def _load(tmp_path, markdown: str):
    md = tmp_path / "appendix.md"
    md.write_text(markdown, encoding="utf-8")
    md.with_suffix(".json").write_text(json.dumps(_sidecar()), encoding="utf-8")
    return load_hse_appendix(md)


def _split_at_last_heading(markdown: str) -> tuple:
    head, _, tail = markdown.rpartition("### F.6 ")
    return head, "### F.6 " + tail


def test_citation_before_the_first_subsection_does_not_count(tmp_path) -> None:
    head, last = _split_at_last_heading(_markdown())
    body = last.split("\n", 1)[1].strip()
    moved = body + "\n\n" + head + "### F.6 " + HEADINGS[5] + "\n\nNone.\n"
    assert "https://example.org/a.zip (read 2026-01-31)" in moved
    assert check_consistency(moved, _sidecar()) != []
    with pytest.raises(ValueError, match="not in the text"):
        _load(tmp_path, moved)


def test_repeated_subsection_is_refused(tmp_path) -> None:
    doubled = _markdown() + "\n### F.6 " + HEADINGS[5] + "\n\nNone.\n"
    with pytest.raises(ValueError, match="subsection 6 appears twice"):
        hse_content(doubled)
    assert check_consistency(doubled, _sidecar()) == [
        "HSE appendix: subsection 6 appears twice"
    ]
    with pytest.raises(ValueError, match="appears twice"):
        _load(tmp_path, doubled)


def test_mixed_appendix_letters_are_refused() -> None:
    mixed = _markdown().replace("### F.3 ", "### G.3 ")
    with pytest.raises(ValueError, match="different letters"):
        hse_content(mixed)


def test_every_citation_reaches_the_rendered_slots(tmp_path) -> None:
    html_text = "".join(_load(tmp_path, _markdown()).values())
    assert "https://example.org/a.zip" in html_text


@pytest.mark.parametrize("stale", ["not yet assigned", "Section 6.30"])
def test_lesson_response_must_match_retained_cell(tmp_path, stale):
    text = _markdown().replace("Section 6.3", stale)
    with pytest.raises(ValueError, match="lesson"):
        _load(tmp_path, "Section 6.3\n" + text)


@pytest.mark.parametrize(
    "replacement",
    [
        "| Additional finding | 2 | not yet assigned |",
        "| --- |     | --- |",
        "| --- | :-:-- | --- |",
    ],
)
def test_lesson_separator_cannot_hide_a_finding(tmp_path, replacement):
    text = _markdown().replace("|---|---|---|", replacement)
    assert check_sidecar(_sidecar()) == []
    assert check_consistency(text, _sidecar()) == ["invalid lesson table separator"]
    with pytest.raises(ValueError, match="lesson table separator"):
        _load(tmp_path, text)


def test_lesson_table_cannot_omit_response_column(tmp_path):
    text = (
        _markdown()
        .replace(" Case | Addressed in |", " Case |")
        .replace("|---|---|---|", "|---|---|")
        .replace(" 1 | Section 6.3 |", " 1 |")
    )
    with pytest.raises(ValueError, match="lesson table column"):
        _load(tmp_path, text)


def test_table_after_prose_cannot_hide_lessons_from_empty_sidecar():
    text = _markdown().replace("| Finding", "No findings.\n\n| Finding")
    assert check_consistency(text, _sidecar(lessons=[]))


def test_aligned_lesson_separator_is_not_rendered_as_a_response(tmp_path):
    text = _markdown().replace("|---|---|---|", "| :--- |\t:---:\t| ---: |")
    rendered = _load(tmp_path, text)["hse_lessons"]
    assert rendered.count("<td>") == 3


def test_open_lesson_requires_a_matching_draft(tmp_path):
    md = tmp_path / "appendix.md"
    draft = _markdown().replace("Section 6.3", "not yet assigned")
    md.write_text(draft, encoding="utf-8")
    data = _sidecar()
    data["lessons"][0]["addressed_in"] = "not yet assigned"
    md.with_suffix(".json").write_text(json.dumps(data), encoding="utf-8")
    assert "not yet assigned" in load_hse_appendix(md, allow_open=True)["hse_lessons"]
    with pytest.raises(ValueError, match="no design response"):
        load_hse_appendix(md)


def test_source_title_cannot_shift_record_counts(tmp_path):
    text = _markdown().replace("| Source | Records |", "| Source | Read | Matching |")
    text = text.replace("|---|---|", "|---|---|---|", 1)
    text = text.replace("| Synthetic set | 7 |", "| Public | Data | 2 | 1 |")
    with pytest.raises(ValueError, match="column"):
        _load(tmp_path, text)


@pytest.mark.parametrize("url", ["https://", "https:///file", "https://bad host/file"])
def test_source_requires_https_host(url):
    data = _sidecar()
    data["sources"][0]["url"] = url
    assert check_sidecar(data) == ["source synthetic: no public link"]


@pytest.mark.parametrize("url", [
    "https://example.org/files/Report(2026).zip",
    "https://example.org/a?tag=one,two;",
])
def test_source_reaches_anchor_intact(tmp_path, url):
    md = tmp_path / "appendix.md"
    md.write_text(_markdown().replace("https://example.org/a.zip", url), encoding="utf-8")
    md.with_suffix(".json").write_text(
        json.dumps(_sidecar()).replace("https://example.org/a.zip", url), encoding="utf-8"
    )
    assert f'<a href="{url}">' in load_hse_appendix(md)["hse_references"]


def test_existing_empty_hse_section_cannot_bypass_required_blocks():
    skeleton = _skeleton().model_dump()
    skeleton["sections"].append({"key": "hse_safety", "label": "HSE and safety"})
    with pytest.raises(ValueError, match="HSE"):
        with_hse_section(ReportSkeleton.model_validate(skeleton))
