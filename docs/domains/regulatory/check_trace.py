"""Check offshore pipeline citations offline with Python 3.12."""

import argparse
import json
import re
import sys
from datetime import date, datetime
from pathlib import Path
from urllib.parse import urlsplit

ROOT = Path(__file__).resolve().parent
SCHEMA = json.loads((ROOT / "schema.json").read_text(encoding="utf-8"))
RECORD = SCHEMA["$defs"]["record"]
UNKNOWN = "not established"
PUBLIC_SOURCES = {
    "laws-lois.justice.gc.ca",
    "gazette.gc.ca",
    "cer-rec.gc.ca",
    "natural-resources.canada.ca",
    "www.legislation.gov.uk",
    "www.hse.gov.uk",
    "www.havtil.no",
    "www.gov.br",
    "pesquisa.in.gov.br",
}

# Independent transcription of the cited identifiers and editions. A change
# needs a source review, including when the source specifies no year.
CITATIONS = {
    "canada": {
        "cer-steel": ("in_force", "CAN/CSA-Z187", "M87"),
        "cer-flexible": ("in_force", "Det norske Veritas TNA 503", UNKNOWN),
        "cer-authorization": ("in_force", UNKNOWN, UNKNOWN),
        "nl-accord": ("in_force", "CSA Z662", UNKNOWN),
        "ns-accord": ("in_force", "CSA Z662", UNKNOWN),
    },
    "uk": {
        "psr-design": ("in_force", UNKNOWN, UNKNOWN),
        "psr-isolation": ("in_force", UNKNOWN, UNKNOWN),
        "psr-guidance": ("guidance", "DNV-OS-F101", UNKNOWN),
        "installation-case": (
            "in_force",
            "Pipelines Safety Regulations, reg 23",
            "SI 1996/825",
        ),
    },
    "norway": {
        "facilities-57": ("in_force", UNKNOWN, UNKNOWN),
        "steel": ("guidance", "DNV-ST-F101", "August 2021, amended December 2021"),
        "risers": ("guidance", "DNV-ST-F201", "January 2020, amended October 2021"),
        "transport": ("guidance", "ISO 13623", "3rd edition, 2017"),
        "flexible": ("guidance", "API Spec 17J", "5th edition, May 2024"),
    },
    "brazil": {
        "sgss": ("in_force", UNKNOWN, UNKNOWN),
        "sgso-consultation": ("proposed", "Resolução ANP 41", "2015"),
    },
}


def check_fields(obj, schema):
    if not isinstance(obj, dict) or obj.keys() != set(schema["required"]):
        raise ValueError(f"expected fields {schema['required']}")
    for name, field in schema["properties"].items():
        value = obj[name]
        if field.get("type") == "array":
            if not isinstance(value, list):
                raise ValueError(f"{name} must be a list")
        elif not isinstance(value, str) or not value.strip() or value != value.strip():
            raise ValueError(f"{name} requires non-blank text")
        elif "enum" in field and value not in field["enum"]:
            raise ValueError(f"invalid {name}: {value}")


def parse_date(value):
    if value == UNKNOWN:
        return None
    result = date.fromisoformat(value)
    if result.isoformat() != value:
        raise ValueError(f"expected YYYY-MM-DD, got {value}")
    return result


def check_record(row, citations, location, assessment):
    check_fields(row, RECORD)
    for url in [row["source_url"], *row["supporting_urls"]]:
        if not isinstance(url, str) or not re.fullmatch(
            SCHEMA["$defs"]["url"]["pattern"], url
        ):
            raise ValueError("expected an HTTPS source address")
        if urlsplit(url).netloc not in PUBLIC_SOURCES:
            raise ValueError("expected a public government or regulator source")

    if citations.get(row["id"]) != (
        row["source_status"],
        row["cited_code"],
        row["edition"],
    ):
        raise ValueError(
            "source status, code or edition differs from the recorded citation"
        )
    stamp = row["retrieved_at"]
    if not re.fullmatch(RECORD["properties"]["retrieved_at"]["pattern"], stamp):
        raise ValueError("expected UTC retrieval time ending in Z")
    retrieved = datetime.fromisoformat(stamp).date()
    effective = parse_date(row["effective_date"])
    if row["source_status"] == "proposed" and effective:
        raise ValueError("a proposal has no effective date")
    if row["source_status"] == "in_force" and effective and effective > retrieved:
        raise ValueError("rule was not in force at retrieval")
    if row["status"] == "candidate" and (
        location.casefold() == UNKNOWN
        or not assessment
        or not effective
        or not effective <= assessment <= retrieved
    ):
        raise ValueError(
            "applicability must remain unresolved for this location or date"
        )


def check_trace(trace):
    check_fields(trace, SCHEMA)
    citations = CITATIONS[trace["jurisdiction"]]
    assessment = parse_date(trace["assessment_date"])
    seen = set()
    for index, row in enumerate(trace["records"], 1):
        try:
            check_record(row, citations, trace["location"], assessment)
            if row["id"] in seen:
                raise ValueError("duplicate record")
            seen.add(row["id"])
        except ValueError as exc:
            raise ValueError(f"record {index}: {exc}") from exc
    if missing := citations.keys() - seen:
        raise ValueError(f"missing records: {sorted(missing)}")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("files", type=Path, nargs="*", help="default: all four drafts")
    files = parser.parse_args().files
    targets = [(path, None) for path in files] or [
        (ROOT / f"{country}.json", country) for country in CITATIONS
    ]
    failed = False
    for path, expected in targets:
        try:
            trace = json.loads(path.read_text(encoding="utf-8"))
            check_trace(trace)
            if expected and trace["jurisdiction"] != expected:
                raise ValueError(f"expected {expected}")
        except (OSError, ValueError) as exc:
            print(f"{path.name}: {exc}", file=sys.stderr)
            failed = True
        else:
            unresolved = sum(row["status"] == "unresolved" for row in trace["records"])
            print(
                f"{path.name}: {len(trace['records'])} records, {unresolved} unresolved"
            )
    print("Evidence check only. A numerical pass never grants approval.")
    return int(failed)


if __name__ == "__main__":
    sys.exit(main())
