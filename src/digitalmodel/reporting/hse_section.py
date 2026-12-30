#!/usr/bin/env python3
"""Standard "HSE and safety" report appendix.

ABOUTME: Every engineering report carries an HSE and safety appendix: the public
incident history of the equipment it analyses, the recorded failure modes and
causes, and the lessons for the design. This module adds that appendix to a
report skeleton as six required slots and fills them from the files written by
the worldenergydata equipment failure table
(``python -m worldenergydata.safety_analysis.equipment section``).

The appendix is generated, not written by hand. This module adds no words of its
own to the incident text: it checks the generated section and places it. A
cause appears only where the source data codes it or the cited investigation
states it; that rule, and the correctness of every count and case statement,
is enforced where the section is generated. The checks here are structural:
:func:`check_sidecar` refuses a section with open items, an unanswered lesson
or a data source without a public link and a real date read, and
:func:`check_consistency` refuses text that does not print each source and
reference listed in the sidecar.
"""

from __future__ import annotations

import datetime as dt
import html
import json
import re
from pathlib import Path
from typing import Dict, List, Optional
from urllib.parse import urlsplit

from digitalmodel.reporting.skeleton import BlockSpec, ReportSkeleton, SectionSpec

HSE_SECTION_KEY = "hse_safety"
UNASSIGNED = "not yet assigned"  # placeholder the generator writes

# Slot key -> (subsection number, heading). The headings are fixed.
HSE_BLOCKS: Dict[str, tuple] = {
    "hse_data_used": (1, "Data used"),
    "hse_incident_history": (2, "Incident history"),
    "hse_failure_modes": (3, "Failure modes and stated causes"),
    "hse_public_cases": (4, "Illustrative public cases"),
    "hse_lessons": (5, "Lessons for this design"),
    "hse_references": (6, "References for this appendix"),
}


def hse_section_spec(letter: str = "F") -> SectionSpec:
    """The appendix as a skeleton section; every slot is required."""
    return SectionSpec(
        key=HSE_SECTION_KEY,
        label=f"Appendix {letter} HSE and safety",
        blocks=[
            BlockSpec(key=key, label=f"{letter}.{n} {heading}", required=True)
            for key, (n, heading) in HSE_BLOCKS.items()
        ],
    )


def with_hse_section(skeleton: ReportSkeleton, letter: str = "F") -> ReportSkeleton:
    """Return ``skeleton`` with the HSE appendix as its last section."""
    expected = hse_section_spec(letter)
    existing = [s for s in skeleton.sections if s.key == HSE_SECTION_KEY]
    if existing:
        if existing != [expected]:
            raise ValueError("HSE section conflicts with the six required blocks")
        return skeleton
    return skeleton.model_copy(update={"sections": [*skeleton.sections, expected]})


def check_sidecar(sidecar: dict, *, allow_open: bool = False) -> List[str]:
    """Problems that stop the appendix going into a report (empty when ready)."""
    problems: List[str] = []
    if not sidecar.get("equipment_class"):
        problems.append("no equipment class")
    sources = sidecar.get("sources") or []
    if not sources:
        problems.append("no data source listed")
    for src in sources:
        name = src.get("source_id", "?")
        if not _source_link(src.get("url")):
            problems.append(f"source {name}: no public link")
        if not _is_date(src.get("retrieved")):
            problems.append(f"source {name}: no date read")
    if not sidecar.get("references"):
        problems.append("no references")
    if not allow_open:
        for lesson in sidecar.get("lessons") or []:
            if not _answered(lesson.get("addressed_in")):
                problems.append(f"lesson {lesson.get('key', '?')}: no design response")
        problems.extend(f"open item: {x}" for x in sidecar.get("open_items") or [])
    return problems


def _is_date(value: object) -> bool:
    """True for a real calendar date written as YYYY-MM-DD."""
    if not isinstance(value, str):
        return False
    try:
        return dt.date.fromisoformat(value).isoformat() == value
    except ValueError:
        return False


def _answered(value: object) -> bool:
    """True when a lesson carries a design response the analyst wrote."""
    return (
        isinstance(value, str)
        and bool(value.strip())
        and value.strip().lower() != UNASSIGNED
    )


_TABLE_SEPARATOR = re.compile(r"(?:\|[ \t]*:?-+:?[ \t]*)+\|?\r?")


def check_consistency(markdown: str, sidecar: dict) -> List[str]:
    """Structural agreement between the appendix text and its sidecar.

    Accept generated Markdown text and a JSON object with lists of source
    and lesson records and nonblank reference strings. A lesson table has
    three columns, a Markdown separator and one response per sidecar lesson.

    Each data source in the sidecar must appear in the text with its link and
    the date it was read, and each reference must be printed. Only the text
    that is placed in the report counts: text before the first subsection is
    not placed, and a repeated or misplaced subsection is refused. This does
    not prove any number: the counts and case statements are checked where
    the section is generated.
    """
    if not isinstance(markdown, str) or not isinstance(sidecar, dict):
        return ["expected Markdown text and a sidecar object"]
    lessons = sidecar.get("lessons", [])
    sources = sidecar.get("sources", [])
    references = sidecar.get("references", [])
    if not all(isinstance(items, list) for items in (lessons, sources, references)):
        return ["expected lists of lessons, sources and references"]
    if not all(isinstance(record, dict) for record in lessons + sources):
        return ["expected lesson and source records"]
    try:
        sections = _subsections(markdown)
        markdown = "\n".join(body for _, body in sections.values())
    except ValueError as exc:
        return [str(exc)]
    problems: List[str] = []
    # The generator writes one row per lesson in sidecar order.
    lesson_lines = sections[5][1].split("\n")
    expected = [lesson.get("addressed_in") for lesson in lessons]
    if expected or any(line.startswith("|") for line in lesson_lines):
        table = [_cells(line) for line in lesson_lines]
        if any(not line.startswith("|") for line in lesson_lines) or any(
            len(row) != 3 for row in table
        ):
            problems.append("expected three lesson table columns")
        elif len(table) < 2 or not _TABLE_SEPARATOR.fullmatch(lesson_lines[1]):
            problems.append("invalid lesson table separator")
        elif (
            table[0][2] != "Addressed in"
            or any(not isinstance(value, str) for value in expected)
            or [row[2] for row in table[2:]] != expected
        ):
            problems.append("lesson responses differ from the sidecar")
    for src in sources:
        name = src.get("source_id", "?")
        url, read = src.get("url"), src.get("retrieved")
        if (
            not _source_link(url)
            or not _is_date(read)
            or f"{url} (read {read})" not in markdown
        ):
            problems.append(
                f"source {name}: its link and date read are not in the text"
            )
    for ref in references:
        if not isinstance(ref, str) or not ref.strip() or ref not in markdown:
            problems.append("a reference in the sidecar is not in the text")
    return problems


_BOLD = re.compile(r"\*\*(.+?)\*\*")
# A link is plain https with URL-safe characters only: no quotes, brackets or
# spaces, so nothing in the text can add an attribute to the anchor.
_LINK = re.compile(r"https://[A-Za-z0-9\-._~:/?#@!$&()*+,;=%]+")
_HOST_LABEL = re.compile(r"[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?")


def _source_link(url: object) -> bool:
    """Accept only complete links that the inline renderer can preserve."""
    if not isinstance(url, str) or not _LINK.fullmatch(url):
        return False
    try:
        parsed = urlsplit(url)
        host = parsed.hostname
        return bool(
            host
            and parsed.username is None
            and parsed.port != 0
            and all(_HOST_LABEL.fullmatch(label) for label in host.split("."))
        )
    except ValueError:
        return False


def _escape(text: str) -> str:
    out = html.escape(text, quote=True)
    return _BOLD.sub(r"<strong>\1</strong>", out)


def _inline(text: str) -> str:
    """Escape one Markdown text string and mark up bold spans and HTTPS links."""
    parts: List[str] = []
    last = 0
    for match in _LINK.finditer(text):
        url = match.group(0)
        if not text.startswith(" (read ", match.end()):
            # Without an explicit retrieval marker, the first unmatched
            # closing parenthesis belongs to the surrounding prose.
            depth = 0
            for i, char in enumerate(url):
                if char == "(":
                    depth += 1
                elif char == ")":
                    if not depth:
                        url = url[:i]
                        break
                    depth -= 1
            url = url.rstrip(".,;:")
        end = match.start() + len(url)
        parts.append(_escape(text[last : match.start()]))
        safe = html.escape(url, quote=True)
        parts.append(f'<a href="{safe}">{safe}</a>')
        last = end
    parts.append(_escape(text[last:]))
    return "".join(parts)


def _cells(line: str) -> List[str]:
    row = line.strip().removeprefix("|").removesuffix("|")
    return [c.strip() for c in row.split("|")]


def markdown_to_html(text: str) -> str:
    """Convert a string in the small Markdown subset the generator writes.

    Paragraphs, ``-`` bullets, pipe tables and ``**bold**``. All text is
    escaped; nothing is passed through as raw HTML.
    """
    if not isinstance(text, str):
        raise ValueError("expected Markdown text")
    out: List[str] = []
    lines = text.strip().split("\n")
    i = 0
    while i < len(lines):
        line = lines[i].rstrip()
        if not line:
            i += 1
        elif line.startswith("|"):
            rows = []
            while i < len(lines) and lines[i].startswith("|"):
                rows.append(lines[i])
                i += 1
            head, body = rows[0], rows[1:]
            if body and _TABLE_SEPARATOR.fullmatch(body[0]):
                body = body[1:]
            out.append("<table><thead><tr>")
            headers = _cells(head)
            out += [f"<th>{_inline(c)}</th>" for c in headers]
            out.append("</tr></thead><tbody>")
            for row in body:
                cells = _cells(row)
                if len(cells) != len(headers):
                    raise ValueError("HSE table column count differs from its header")
                out.append(
                    "<tr>"
                    + "".join(f"<td>{_inline(c)}</td>" for c in cells)
                    + "</tr>"
                )
            out.append("</tbody></table>")
        elif line.startswith("- "):
            out.append("<ul>")
            while i < len(lines) and lines[i].startswith("- "):
                out.append(f"<li>{_inline(lines[i][2:].strip())}</li>")
                i += 1
            out.append("</ul>")
        else:
            out.append(f"<p>{_inline(line)}</p>")
            i += 1
    return "".join(out)


_HEADING = re.compile(r"^### ([A-Z])\.(\d) (.+)$", re.MULTILINE)


def _subsections(markdown: str) -> Dict[int, tuple]:
    """Letter and retained text of each subsection, keyed by its number.

    Raises ``ValueError`` for a repeated number, more than one appendix letter,
    or a missing, renamed or empty subsection.
    """
    marks = list(_HEADING.finditer(markdown))
    numbers = [int(m.group(2)) for m in marks]
    repeated = sorted({n for n in numbers if numbers.count(n) > 1})
    if repeated:
        raise ValueError(f"HSE appendix: subsection {repeated[0]} appears twice")
    if len({m.group(1) for m in marks}) > 1:
        raise ValueError("HSE appendix: subsections carry different letters")
    found = {int(m.group(2)): (i, m) for i, m in enumerate(marks)}
    out: Dict[int, tuple] = {}
    for n, heading in HSE_BLOCKS.values():
        if n not in found:
            raise ValueError(f"HSE appendix: subsection {n} ({heading}) is missing")
        idx, mark = found[n]
        got = mark.group(3).strip()
        if got != heading:
            raise ValueError(
                f"HSE appendix: subsection {n} is {got!r}, not {heading!r}"
            )
        end = marks[idx + 1].start() if idx + 1 < len(marks) else len(markdown)
        body = markdown[mark.end() : end].strip()
        if not body:
            raise ValueError(f"HSE appendix: subsection {n} ({heading}) is empty")
        out[n] = (mark.group(1), body)
    return out


def hse_content(markdown: str) -> Dict[str, str]:
    """Split the generated appendix into the six slots, as HTML.

    Raises ``ValueError`` if a subsection is missing, empty or repeated, or
    its heading differs from the fixed one.
    """
    parts = _subsections(markdown)
    content: Dict[str, str] = {}
    for key, (n, heading) in HSE_BLOCKS.items():
        letter, body = parts[n]
        title = f"<h3>{letter}.{n} {html.escape(heading)}</h3>"
        content[key] = title + markdown_to_html(body)
    return content


def load_hse_appendix(
    markdown_path: str | Path,
    sidecar_path: Optional[str | Path] = None,
    *,
    allow_open: bool = False,
) -> Dict[str, str]:
    """Read the generated appendix and return slot content for a skeleton.

    ``sidecar_path`` defaults to the ``.json`` file beside the Markdown file.
    """
    markdown_path = Path(markdown_path)
    sidecar_path = (
        Path(sidecar_path) if sidecar_path else markdown_path.with_suffix(".json")
    )
    sidecar = json.loads(sidecar_path.read_text(encoding="utf-8"))
    markdown = markdown_path.read_text(encoding="utf-8")
    problems = check_sidecar(sidecar, allow_open=allow_open)
    problems += check_consistency(markdown, sidecar)
    if problems:
        raise ValueError("HSE appendix is not ready: " + "; ".join(problems))
    return hse_content(markdown)


__all__ = [
    "HSE_BLOCKS",
    "HSE_SECTION_KEY",
    "check_consistency",
    "check_sidecar",
    "hse_content",
    "hse_section_spec",
    "load_hse_appendix",
    "markdown_to_html",
    "with_hse_section",
]
