"""Offline checks for the mooring bibliography, topic map and PDF evidence."""

from collections import Counter
from copy import deepcopy
import json
from pathlib import Path
import re
from urllib.parse import urlsplit

import pytest

DOCUMENT = Path(__file__).resolve().parents[2] / "docs/research/mooring-academic-references.md"
FIELDS = {"id", "key", "citation", "identifier", "identifier_status", "access", "pointers", "use"}
COUNTS = {"[CR]": 38, "[OL]": 4, "[source]": 4, "unverified": 1, "no identifier": 8}
STATUSES = set(COUNTS) | {"[OL, LCCN 2010016934]"}
UNVERIFIED = {"M8"}
NO_IDENTIFIER = {"M9", "M34", "M36", "M42", "M43", "M53", "M54", "M55"}


def require(condition, message):
    if not condition:
        raise ValueError(message)


def unique_object(pairs):
    result = {}
    for key, value in pairs:
        require(key not in result, f"duplicate field: {key}")
        result[key] = value
    return result


def table_rows(text, heading):
    marker = f"## {heading}\n"
    require(text.count(marker) == 1, f"missing or duplicate {heading}")
    section = text.split(marker, 1)[1].split("\n## ", 1)[0]
    rows = [line for line in section.splitlines() if line.startswith("|")]
    require(len(rows) > 2, f"empty {heading}")
    return [[cell.strip() for cell in line.strip("|").split("|")] for line in rows[2:]]


def parse_document(text):
    blocks = re.findall(r"^```json\n(.*?)\n```$", text, re.M | re.S)
    entries = [json.loads(block, object_pairs_hook=unique_object) for block in blocks]
    references = []
    for topic, primary, supporting in table_rows(text, "Topic-to-source cross-reference"):
        require(topic and primary and supporting, "empty topic or source list")
        for item in (primary + "," + supporting).split(","):
            ref = item.strip()
            # The 1968 presentation is known via a secondary citation only.
            require(ref == "M34" or re.fullmatch(r"\[M\d+\]", ref), "invalid topic link")
            references.append(ref.strip("[]"))
    return entries, references


def isbn_valid(value):
    digits = value.replace("-", "")
    if re.fullmatch(r"\d{13}", digits):
        return sum(int(digit) * (1 if i % 2 == 0 else 3)
                   for i, digit in enumerate(digits)) % 10 == 0
    if re.fullmatch(r"\d{9}[\dX]", digits):
        return sum((10 - i) * (10 if digit == "X" else int(digit))
                   for i, digit in enumerate(digits)) % 11 == 0
    return False


def identifiers(text):
    dois = re.findall(r"\bDOI\s+(\S+)", text)
    # Include multiple editions and ISBNs retained inside the full citation.
    isbns = re.findall(r"\bISBN\s+([0-9X-]+)", text)
    isbns += re.findall(r"\s/\s+([0-9X-]+)", text)
    return [doi.rstrip(";,") for doi in dois], isbns


def urls(text):
    return re.findall(r"https?://[^\s]+", text)


def validate_url(url):
    parts = urlsplit(url)
    require(parts.scheme in {"http", "https"} and bool(parts.hostname), "invalid URL")
    require(parts.username is None and parts.password is None, "URL credentials")
    require(not any(char.isspace() for char in url), "URL whitespace")
    try:
        parts.port
    except ValueError as error:
        raise ValueError("invalid URL port") from error


def validate_entry(entry):
    require(isinstance(entry, dict) and set(entry) == FIELDS, "entry fields")
    for field in FIELDS - {"pointers"}:
        require(isinstance(entry[field], str) and bool(entry[field]), f"invalid {field}")
    require(entry["pointers"] is None or isinstance(entry["pointers"], str), "pointers type")
    require(re.fullmatch(r"[a-z][a-z0-9]*", entry["key"]), "invalid key")
    require(entry["identifier_status"] in STATUSES, "unknown status")
    dois, isbns = identifiers(entry["citation"] + " " + entry["identifier"])
    absent = "no identifier" in entry["identifier"]
    require(absent == (not dois and not isbns), "identifier absence mismatch")
    require(absent == (entry["identifier_status"] == "no identifier"), "absence status")
    for doi in dois:
        require(re.fullmatch(r"10\.\d{4,9}/\S+", doi), "invalid DOI")
    for isbn in isbns:
        require(isbn_valid(isbn), f"invalid ISBN: {entry['id']} {isbn}")
    for url in urls(entry["access"]):
        validate_url(url)
        if urlsplit(url).hostname == "doi.org":
            require(urlsplit(url).path.lstrip("/") in dois, "DOI link mismatch")


def validate_document(entries, references):
    count = sum(COUNTS.values())
    require(len(entries) == count, "entry count")
    ids = {entry["id"] for entry in entries}
    require(ids == {f"M{i}" for i in range(1, count + 1)}, "missing or duplicate id")
    require(len({entry["key"] for entry in entries}) == count, "duplicate keys")
    for entry in entries:
        validate_entry(entry)
    # M5 has a print ISBN from Open Library and a separate chapter DOI.
    statuses = ("[OL]" if e["identifier_status"].startswith("[OL")
                else e["identifier_status"] for e in entries)
    require(Counter(statuses) == COUNTS, "status counts")
    for status, expected in (("unverified", UNVERIFIED), ("no identifier", NO_IDENTIFIER)):
        require({e["id"] for e in entries if e["identifier_status"] == status} == expected,
                f"wrong {status} entries")
    mapped = set(references)
    require(mapped <= ids, "unknown cross-reference")
    require(ids <= mapped, "source missing from topic map")


def validate_links(text, entries):
    definitions = re.findall(r"^\[(M\d+)\]: <(https://\S+)>$", text, re.M)
    links = dict(definitions)
    require(len(links) == len(definitions), "duplicate link definition")
    require(set(links) == {e["id"] for e in entries} - {"M34"}, "missing or extra link")
    for entry in entries:
        if entry["id"] in links:
            require([links[entry["id"]]] == urls(entry["access"]), "access link mismatch")

    # Page counts come from downloaded files. CI checks the recorded evidence offline.
    indexed = set()
    for source, link, pages in table_rows(text, "Verified free PDFs"):
        require(re.fullmatch(rf"\[[^]]+\]\[{source}\]", link), "incorrect PDF link")
        require(links.get(source, "").endswith(".pdf"), "expected PDF URL")
        require(pages.isdecimal() and int(pages) > 0, "invalid page count")
        require(source not in indexed, "duplicate PDF evidence")
        indexed.add(source)
    verified = {e["id"] for e in entries if e["access"].startswith("verified PDF — ")}
    require(indexed == verified, "PDF index mismatch")
    require(indexed == {"M9", "M13", "M17", "M36", "M41", "M43", "M46",
                        "M47", "M51", "M52"}, "verified PDF coverage")


def test_mooring_references():
    text = DOCUMENT.read_text(encoding="utf-8")
    entries, references = parse_document(text)
    validate_document(entries, references)
    validate_links(text, entries)


@pytest.mark.parametrize("field,value", [
    ("key", "Bad Key"), ("identifier_status", "verified"),
    ("identifier", "no identifier"), ("identifier", "DOI 9.1234/bad"),
    ("identifier", "ISBN 978-0-12-818551-4 [CR]"),
    ("access", "free — https:///missing-host"),
    ("access", "publisher record — https://doi.org/10.1016/B978-0-08-044381-2.50020-5"),
])
def test_validator_rejects_broken_entry(field, value):
    entries, _ = parse_document(DOCUMENT.read_text(encoding="utf-8"))
    broken = deepcopy(entries[0])
    broken[field] = value
    with pytest.raises(ValueError):
        validate_entry(broken)


def test_validator_rejects_unknown_reference():
    entries, references = parse_document(DOCUMENT.read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="unknown cross-reference"):
        validate_document(entries, references + ["M999"])
    with pytest.raises(ValueError, match="missing from topic map"):
        validate_document(entries, [ref for ref in references if ref != "M1"])


def test_validator_rejects_landing_page_as_verified_pdf():
    text = DOCUMENT.read_text(encoding="utf-8")
    url = re.search(r"^\[M13\]: <(\S+)>$", text, re.M)[1]
    text = text.replace(url, "https://www.osti.gov/biblio/921803")
    entries, _ = parse_document(text)
    with pytest.raises(ValueError, match="expected PDF URL"):
        validate_links(text, entries)
