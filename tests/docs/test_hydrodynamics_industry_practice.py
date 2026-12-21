"""Offline checks for the hydrodynamics survey and its evidence register."""

import re
from pathlib import Path
from urllib.parse import urlsplit

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOCUMENT = ROOT / "docs/research/hydrodynamics-industry-practice.md"
SOURCES = DOCUMENT.with_suffix(".sources.yaml")


def section(text, heading, level=2):
    title = f"{'#' * level} {heading}"
    lines = text.splitlines()
    if title not in lines:
        raise ValueError(f"missing heading: {heading}")
    start = lines.index(title) + 1
    boundaries = tuple("#" * n + " " for n in range(1, level + 1))
    for end in range(start, len(lines)):
        if lines[end].startswith(boundaries):
            return "\n".join(lines[start:end])
    return "\n".join(lines[start:])


def table_rows(text):
    lines = [line for line in text.splitlines() if line.startswith("|")]
    return [[cell.strip() for cell in line.strip("|").split("|")]
            for line in lines[2:]]


def require_fields(entry, fields):
    if not isinstance(entry, dict) or any(field not in entry for field in fields):
        raise ValueError("missing required field")
    if any(entry[field] in (None, "") for field in fields):
        raise ValueError("empty required field")


def validate_url(url):
    parsed = urlsplit(url)
    if (parsed.scheme not in {"http", "https"} or not parsed.hostname
            or parsed.username or parsed.password or re.search(r"[\s<>]", url)
            or not re.fullmatch(r"[A-Za-z0-9.-]+", parsed.hostname)
            or re.search(r"%(?![0-9a-fA-F]{2})", url)):
        raise ValueError("invalid HTTP(S) URL")
    _ = parsed.port


def validate_sources(data, text):
    require_fields(data, ("schema_version", "document", "issue", "source_of_entries",
                          "checked", "follow_up_checked", "sources", "located_not_read",
                          "gap_analysis", "counts"))
    if (data["schema_version"] != 1 or data["issue"] != 1800
            or data["document"] != DOCUMENT.relative_to(ROOT).as_posix()
            or data["checked"] != "2026-10-11"
            or data["follow_up_checked"] != "2026-12-17"
            or any(data[key] not in text for key in ("checked", "follow_up_checked"))):
        raise ValueError("invalid document provenance")
    expected = [f"H{i}" for i in range(1, len(data["sources"]) + 1)]
    if [entry.get("id") for entry in data["sources"]] != expected:
        raise ValueError("source identifiers out of sequence")
    if (data["counts"]["sources_read"] != len(expected)
            or data["counts"]["located_not_read_groups"] != len(data["located_not_read"])):
        raise ValueError("counts differ from register")
    read_list = section(text, "Sources read")
    survey = text.split("## Sources read", 1)[0]
    read_urls = set()
    bibliography = []
    for entry in data["sources"]:
        require_fields(entry, ("id", "citation", "url", "status"))
        if entry["status"] != "read":
            raise ValueError("read status changed")
        validate_url(entry["url"])
        read_urls.add(entry["url"])
        bibliography.append(f"- [{entry['id']}] [{entry['citation']}]({entry['url']})")
        if f"[{entry['id']}]" not in survey:
            raise ValueError("uncited source")
    if read_list.strip().splitlines() != bibliography:
        raise ValueError("source list differs from register")
    if not set(re.findall(r"\[(H\d+)\]", text)) <= set(expected):
        raise ValueError("unresolved source reference")
    validate_located(data["located_not_read"], text, read_urls)
    validate_gaps(data["gap_analysis"], text, set(expected))
    if "*(unverified)*" in survey:
        raise ValueError("unverified evidence in survey")


def validate_located(entries, text, read_urls):
    block = section(text, "Located, not read (kept out of conclusions)")
    bullets = re.findall(r"^- (.+)$", block, re.M)
    if len(bullets) != len(entries):
        raise ValueError("located count differs")
    # Keep the original IDs. The follow-up resolved L1, L11 and L12.
    for number, (entry, bullet) in enumerate(zip(entries, bullets), 2):
        require_fields(entry, ("id", "text", "urls", "status"))
        if (entry["id"] != f"L{number}" or entry["text"] != bullet
                or entry["status"] != "located_not_read"
                or entry["urls"] != re.findall(r"https?://\S+", bullet)):
            raise ValueError("located entry differs")
        for url in entry["urls"]:
            validate_url(url)
            if url in read_urls:
                raise ValueError("located URL promoted to read")


def validate_gaps(entries, text, source_ids):
    rows = table_rows(section(
        text, "10. Gap analysis for a small consultancy with strong open analysis capability"))
    if len(rows) != len(entries) or len(entries) != 8:
        raise ValueError("gap row count differs")
    for entry, row in zip(entries, rows):
        require_fields(entry, ("area", "verdict", "basis_source_ids"))
        if (len(row) != 3 or row[0] != entry["area"]
                or row[1] != f"**{entry['verdict']}**"
                or re.findall(r"\[(H\d+)\]", row[2]) != entry["basis_source_ids"]
                or not set(entry["basis_source_ids"]) <= source_ids):
            raise ValueError("gap analysis differs")


def load_artifacts():
    return yaml.safe_load(SOURCES.read_text(encoding="utf-8")), DOCUMENT.read_text(
        encoding="utf-8")


def test_survey_register():
    validate_sources(*load_artifacts())


def test_conference_papers():
    data, text = load_artifacts()
    sources = {item["id"]: item for item in data["sources"]}
    papers = section(text, "3. Key state-of-art papers (2024+)")
    rows = table_rows(section(papers, "OMAE and ISOPE proceedings", level=3))
    assert len(rows) == data["counts"]["conference_papers"]
    events = []
    urls = set()
    for event, topic, method, finding, citation in rows:
        assert topic and method and finding
        source = sources[citation.removeprefix("[").removesuffix("]")]
        assert event in source["citation"]
        assert "presentation" not in source["citation"].lower()
        events.append(event)
        urls.add(source["url"])
    assert len(urls) == len(rows)
    assert set(events) == {f"{venue} {year}" for venue in ("OMAE", "ISOPE")
                           for year in range(2022, 2026)}
    assert sum(event.endswith(("2024", "2025")) for event in events) >= 5


def test_journal_findings_cite_the_named_journals():
    data, text = load_artifacts()
    sources = {item["id"]: item["citation"] for item in data["sources"]}
    rows = table_rows(section(text, "Journals and emerging methods", level=3))
    journals = set()
    for publication, finding, citations in rows:
        journal = publication.split(" (", 1)[0]
        references = re.findall(r"\[(H\d+)\]", citations)
        assert finding and references
        assert all(journal in sources[key] for key in references), journal
        journals.add(journal)
    assert {"Marine Structures", "Applied Ocean Research", "Ocean Engineering",
            "Journal of Offshore Mechanics and Arctic Engineering"} <= journals


@pytest.mark.parametrize(("heading", "tools"), [
    ("4. Vendor capability matrix", ("OrcaWave", "Aqwa", "WAMIT", "HydroD", "NEMOH")),
    ("5. Open-source landscape (NEMOH, Capytaine)", ("NEMOH", "Capytaine")),
])
def test_cited_tool_comparisons(heading, tools):
    _, text = load_artifacts()
    rows = table_rows(section(text, heading))
    assert len(rows) >= len(tools)
    for tool in tools:
        assert any(tool in row[0] and re.fullmatch(r"(?:\[H\d+\])+", row[-1])
                   for row in rows), tool


@pytest.mark.parametrize("defect", ["missing", "order", "url", "status", "gap",
                                    "reference", "tag", "located", "count"])
def test_validator_rejects_broken_entry(defect):
    data, text = load_artifacts()
    if defect == "missing":
        del data["sources"][0]["citation"]
    elif defect == "order":
        data["sources"][1]["id"] = "H1"
    elif defect == "url":
        data["sources"][0]["url"] = "https:///missing-host"
    elif defect == "status":
        data["located_not_read"][0]["status"] = "read"
    elif defect == "gap":
        data["gap_analysis"][0]["verdict"] = ""
    elif defect == "reference":
        text += "\n[H9999]\n"
    elif defect == "tag":
        text = "*(unverified)*\n" + text
    elif defect == "count":
        data["counts"]["sources_read"] -= 1
    else:
        data["located_not_read"][0]["urls"] = [data["sources"][0]["url"]]
    with pytest.raises(ValueError):
        validate_sources(data, text)
