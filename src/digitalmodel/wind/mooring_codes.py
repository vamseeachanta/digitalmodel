"""How each code treats a design wind: records behind the mooring wind basis page.

The statements are this project's own wording with clause and page. No clause
text is stored, so a reader opens a licensed copy for the wording itself.
"""
from __future__ import annotations

from pathlib import Path

import yaml

PATH = Path(__file__).with_name("data") / "mooring_code_methods.yml"
MISSING = "not established"
EVIDENCE = {
    "held": "clause read in the edition named, 21 December 2026",
    "notes": "desk notes made with the document open, 19 December 2026; not read again",
    "register": "confirmed register entries only",
}
GROUPS = ("mooring", "offshore", "onshore")


def load_methods(path: Path = PATH) -> dict:
    """Return ``{"fields": {key: heading}, "codes": [record, ...]}`` after checking it."""
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    fields, seen, covered = data["fields"], set(), set()
    for record in data["codes"]:
        name = record["id"]
        if name in seen:
            raise ValueError(f"{name}: listed twice")
        seen.add(name)
        if record["evidence"] not in EVIDENCE or record["group"] not in GROUPS:
            raise ValueError(f"{name}: unknown evidence or group")
        for key in fields:
            text, clause = record[key]["text"], record[key]["clause"]
            if not text.strip():
                raise ValueError(f"{name}.{key}: empty; write {MISSING!r}")
            if text == MISSING and clause:
                raise ValueError(f"{name}.{key}: a clause is cited for a missing statement")
        for label in record["rows"]:
            if label in covered:
                raise ValueError(f"{label}: covered twice")
            covered.add(label)
    return data


def cell(record: dict, key: str) -> str:
    """Statement and locator as one table cell."""
    entry = record[key]
    return entry["text"] + (f" ({entry['clause']})" if entry["clause"] else "")

