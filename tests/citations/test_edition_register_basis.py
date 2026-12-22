"""Every register row carries an edition and a verification basis (#5735).

Two kinds of register are checked:

* the edition evidence record, ``citations/edition_evidence.yaml``: each record
  states the edition it was verified against and how. Where the source files
  cite another edition or document (``cites``), each file says "verified
  against" and names the verified edition, and the values stay as they are;
* the code-value basis registers (``*/data/*_basis_register.yml``): each row
  names a document that carries an edition, and each row that holds a value
  states its clause or locator status.

Metadata only; no value is asserted.
"""

from __future__ import annotations

import re
from pathlib import Path

import pytest
import yaml

from digitalmodel.citations.edition_evidence import edition_records

REPO = Path(__file__).resolve().parents[2]
SRC = REPO / "src" / "digitalmodel"
YEAR = re.compile(r"\b(?:19|20)\d\d\b")
TEXT_FIELDS = ("id", "standard", "edition", "label", "checked", "verified_against", "basis")
BASIS_REGISTERS = sorted(SRC.glob("*/data/*_basis_register.yml"))
STATUS_FIELDS = ("clause_status", "locator_status")
STATUS_VALUES = {"confirmed", "to verify", "unconfirmed"}


def _first_year(text: str) -> str | None:
    m = YEAR.search(text)
    return m.group(0) if m else None


# -- edition evidence record ----------------------------------------------------


@pytest.mark.parametrize("record", edition_records(), ids=lambda r: r["id"])
def test_record_carries_an_edition_and_a_verification_basis(record):
    for name in TEXT_FIELDS:
        value = record.get(name)
        assert isinstance(value, str) and value.strip(), (record["id"], name)
    assert record["files"], record["id"]
    assert isinstance(record["not_checked"], list), record["id"]
    # The full verified edition and the edition key agree.
    assert _first_year(record["verified_against"]) == str(record["edition"]), record["id"]


def test_record_ids_are_unique():
    ids = [r["id"] for r in edition_records()]
    assert len(ids) == len(set(ids))


CITING = [r for r in edition_records() if r.get("cites")]


def test_the_edition_only_rows_have_records():
    # The four module families whose cited edition differs from the one verified.
    assert {r["id"] for r in CITING} >= {
        "dnv-os-e301-2008-mooring-sn",
        "api-rp-2a-wsd-2000-pile-soil",
        "noble-denton-0030nd-2016-towing-gear",
        "abs-fpso-fatigue-2010-sn-classes",
    }


@pytest.mark.parametrize(
    ("record", "path"),
    [(r, p) for r in CITING for p in r["files"]],
    ids=lambda x: x["id"] if isinstance(x, dict) else Path(x).name,
)
def test_file_citing_another_edition_says_verified_against(record, path):
    text = (REPO / path).read_text(encoding="utf-8")
    flat = re.sub(r"\s+", " ", text)
    year = str(record["edition"])
    hits = [m.start() for m in re.finditer(r"verified against", flat, re.IGNORECASE)]
    assert hits, f"{path}: cites {record['cites']!r} but does not say 'verified against'"
    assert any(year in flat[i:i + 160] for i in hits), (
        f"{path}: 'verified against' does not name the verified edition ({year})")
    assert record["id"] in flat, f"{path}: does not name record {record['id']}"


def test_cited_edition_differs_from_the_verified_one():
    for r in CITING:
        assert r["cites"].strip() != r["verified_against"].strip(), r["id"]


# -- code-value basis registers -------------------------------------------------


def test_basis_registers_found():
    assert len(BASIS_REGISTERS) >= 4


@pytest.mark.parametrize("path", BASIS_REGISTERS, ids=lambda p: p.parent.parent.name)
def test_basis_register_row_carries_an_edition_and_a_status(path):
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    documents = data["documents"]
    for key, doc in documents.items():
        assert str((doc or {}).get("edition", "")).strip(), (path.name, key)
    assert data["values"]
    for key, row in data["values"].items():
        assert row["document"] in documents, (path.name, key)
        statuses = [row[f] for f in STATUS_FIELDS if f in row]
        if not statuses and row.get("value") is None:
            # No value held: the loader raises MissingCodeValue, nothing to verify.
            continue
        assert len(statuses) == 1, (path.name, key, "one clause or locator status")
        assert statuses[0] in STATUS_VALUES, (path.name, key, statuses[0])
