"""Inventory of edition years of standards named in ``src/`` (#1588).

For every (file, standard, edition year) named in ``src/``, look for recorded
evidence that values were checked against that edition:

* ``record``: an entry of ``src/digitalmodel/citations/edition_evidence.yaml``
  (hand-reviewed, with its locator and test);
* ``test``: a file under ``tests/`` that imports or names the module and names
  the same standard and year on one line;
* ``comment``: a line of the same source file that names the standard and year
  next to a checking verb (verified, checked, reproduces, hand calculation,
  worked example).

Rows read by hand are in ``edition_labels_reviewed.yaml``; their result
replaces the automatic one and is marked "reviewed".

A bare citation template or docstring label is a label, not evidence. Pull
requests are not searched; the record file names the ones reviewed.

Usage::

    python scripts/audits/edition_labels.py --update-doc docs/audits/edition-labels-2026-12-20.md

``--update-doc`` replaces the table between the ``edition-labels`` markers of
the document and leaves its hand-written text alone; ``--check`` fails when
the table is out of date.
"""

from __future__ import annotations

import argparse
import json
import re
from collections import defaultdict
from dataclasses import dataclass, field
from pathlib import Path

import yaml

REPO = Path(__file__).resolve().parents[2]
SRC = REPO / "src"
TESTS = REPO / "tests"
RECORD = SRC / "digitalmodel" / "citations" / "edition_evidence.yaml"
REVIEWED = Path(__file__).with_name("edition_labels_reviewed.yaml")

SUFFIXES = {".py", ".md", ".yml", ".yaml", ".json", ".ini", ".txt", ".csv", ".sql", ".html", ".rst"}
SKIP_PARTS = {"__pycache__", "legacy_data"}
MAX_BYTES = 400_000

YEAR = r"(19[6-9]\d|20[0-2]\d)"
MONTH = (
    r"(?:Jan(?:uary)?|Feb(?:ruary)?|Mar(?:ch)?|Apr(?:il)?|May|June?|July?|"
    r"Aug(?:ust)?|Sep(?:t(?:ember)?)?|Oct(?:ober)?|Nov(?:ember)?|Dec(?:ember)?)\.?"
)
# One designation per family. The number is consumed so that, for example,
# the 1993 of EN 1993-1-9 is never read as a year.
DESIGNATION = re.compile(
    r"\b(?:"
    r"(?P<dnv>DNV(?:[- ]?GL)?[- _]?(?P<dnvtype>RP|OS|ST|CG|OTG|SE|CN|RU|SI)[- _]?(?P<dnvnum>[A-Z]\d{3}|[A-Z]\d{1,2}|\d{1,2}\.\d{1,2}))"
    r"|(?P<dnvcn>DNV(?:[- ]?GL)?\s+Classification\s+Note\s+(?P<cnnum>\d{1,2}\.\d{1,2}))"
    r"|(?P<api>API(?:[- _](?:RP|STD|Std|Spec|SPEC|Bull|BULL|TR|MPMS|Recommended Practice))?[- _]?(?P<apinum>\d{1,4}[A-Z]{0,3}(?:-\d)?(?:[- ](?:WSD|LRFD))?))"
    r"|(?P<iso>(?:BS\s+)?(?:EN\s+)?ISO[- _]?(?P<isonum>\d{3,5}(?:-\d{1,2})*))"
    r"|(?P<bs>BS[- _]?(?:EN[- _])?(?P<bsnum>\d{3,5}(?:-\d{1,2})*))"
    r"|(?P<en>EN[- _]?(?P<ennum>\d{3,5}(?:-\d{1,2})*))"
    r"|(?P<norsok>NORSOK[- _]?(?P<norsoknum>[A-Z]-?\d{3}))"
    r"|(?P<abs>ABS\b)"
    r")"
)
# What may sit between a designation and its year: a suffix, punctuation, a
# month, "edition", "Rev." or an ordinal edition; no sentence break.
GAP = re.compile(
    r"^[\s:,(\[\-_/\"']*"
    r"(?:(?:\d{1,2}(?:st|nd|rd|th)\s+(?:Ed(?:ition)?|ed\.?)[\s,]*)|(?:Rev(?:ision)?\.?\s*\d*[\s,]*)|(?:edition\s*)|(?:Ed\.?\s*))?"
    r"[\s:,(\[\-_/\"']*(?:" + MONTH + r"\s+)?" + YEAR + r"\b"
)
ABS_GAP = re.compile(r"^[^.;\n]{0,70}?\b(?:" + MONTH + r"\s+)?" + YEAR + r"\b")
VERBS = re.compile(
    r"verif|checked|cross-check|reproduc|hand[- ]calc|worked example|"
    r"published example|example \d|anchor|read from|transcri", re.IGNORECASE)


def family(m: re.Match) -> str | None:
    g = m.groupdict()
    if g["dnv"]:
        kind = g["dnvtype"].upper()
        num = g["dnvnum"].upper()
        if kind in {"OS", "ST"}:
            kind = "OS/ST"
        return f"DNV-{kind}-{num}"
    if g["dnvcn"]:
        return f"DNV-CN-{g['cnnum']}"
    if g["api"]:
        num = re.sub(r"[ _]", "-", g["apinum"].upper())
        return f"API {num}"
    if g["iso"]:
        return f"ISO {g['isonum']}"
    if g["bs"]:
        return f"BS {g['bsnum']}"
    if g["en"]:
        return f"EN {g['ennum']}"
    if g["norsok"]:
        return f"NORSOK {g['norsoknum'].upper().replace('-', '')[:1]}-{g['norsoknum'][-3:]}"
    if g["abs"]:
        return "ABS"
    return None


# A structured label: the designation as one string literal and the edition
# in a field on the next line ("edition": "2018-07", standard_edition="2021").
FIELD = re.compile(
    r"""(?:edition|revision|standard_edition|edition_year)["']?\s*[:=]\s*["']?""" + YEAR)


def scan_file(lines: list[str]) -> list[tuple[int, str, str]]:
    out = [(no, fam, year) for no, line in enumerate(lines, 1) for fam, year in scan_line(line)]
    for no, line in enumerate(lines[:-1], 1):
        m = list(DESIGNATION.finditer(line))
        if not m or not re.search(r"[\"'],?\s*$", line):
            continue
        fam = family(m[-1])
        nxt = FIELD.search(lines[no])
        if fam and nxt and not scan_line(line):
            out.append((no, fam, nxt.group(1)))
    return out


def scan_line(line: str) -> list[tuple[str, str]]:
    out = []
    for m in DESIGNATION.finditer(line):
        fam = family(m)
        if fam is None:
            continue
        rest = line[m.end():]
        gap = (ABS_GAP if fam == "ABS" else GAP).match(rest)
        if gap:
            out.append((fam, gap.group(1)))
    return out


def iter_files(root: Path):
    for path in sorted(root.rglob("*")):
        if not path.is_file() or path.suffix not in SUFFIXES:
            continue
        if SKIP_PARTS & set(path.parts):
            continue
        if path.stat().st_size > MAX_BYTES:
            continue
        yield path


# A clause that says an edition was not checked is not evidence for it.
NEGATION = re.compile(
    r"\bnot\b[^.;]{0,30}\b(?:checked|verified|established|held|qualified|evaluated|traced)|"
    r"unchecked|unverified|NOT_EVALUATED|is not on file", re.IGNORECASE)
CLAUSE = re.compile(r";|\.\s|\bwhile\b|\bbut\b|\bwhereas\b")


def positive_clauses(text: str, locator: bool = False) -> list[str]:
    """Clauses of ``text`` that state a check (or, in tests, a locator)."""
    out = []
    for clause in CLAUSE.split(text):
        if NEGATION.search(clause):
            continue
        if VERBS.search(clause) or (locator and LOCATOR.search(clause)):
            out.append(clause)
    return out


# In a test, a clause locator next to the edition also counts: the test then
# states which table or equation its asserted values come from.
LOCATOR = re.compile(r"\b(?:Tables?|Eqs?\.?|Equations?|Sec\.|Section|Appendix|Annex|Clause)\s*[A-Z]?\d")


def checked_mentions(lines: list[str]) -> set[tuple[str, str]]:
    """(standard, year) named on a test line that carries a checking verb or locator."""
    out: set[tuple[str, str]] = set()
    for no, line in enumerate(lines):
        window = " ".join(lines[no:no + 2])
        for clause in positive_clauses(window, locator=True):
            out.update(scan_line(clause))
    return out


@dataclass
class Row:
    file: str
    standard: str
    edition: str
    lines: list[int] = field(default_factory=list)
    evidence: list[str] = field(default_factory=list)
    other: dict[str, list[str]] = field(default_factory=dict)
    result: str = ""
    reviewed_edition: str = ""


def module_keys(path: Path) -> list[str]:
    rel = path.relative_to(SRC).with_suffix("")
    dotted = ".".join(rel.parts)
    keys = [dotted, str(path.relative_to(REPO))]
    if path.suffix != ".py":
        keys.append(path.name)
    return keys


def load_record() -> list[dict]:
    if not RECORD.exists():
        return []
    return yaml.safe_load(RECORD.read_text(encoding="utf-8"))["records"]


def build() -> list[Row]:
    rows: dict[tuple[str, str, str], Row] = {}
    src_text: dict[str, list[str]] = {}
    for path in iter_files(SRC):
        rel = str(path.relative_to(REPO))
        if path == RECORD:
            continue
        lines = path.read_text(encoding="utf-8", errors="replace").splitlines()
        src_text[rel] = lines
        for no, fam, year in scan_file(lines):
            row = rows.setdefault((rel, fam, year), Row(rel, fam, year))
            row.lines.append(no)

    tests: list[tuple[str, str, set[tuple[str, str]]]] = []
    for path in iter_files(TESTS):
        text = path.read_text(encoding="utf-8", errors="replace")
        named = checked_mentions(text.splitlines())
        if named:
            tests.append((str(path.relative_to(REPO)), text, named))

    records = load_record()
    by_file: dict[str, set[tuple[str, str]]] = defaultdict(set)
    for rel, fam, year in rows:
        by_file[rel].add((fam, year))

    for (rel, fam, year), row in rows.items():
        keys = module_keys(REPO / rel)
        linked = [(t, named) for t, text, named in tests if any(k in text for k in keys)]
        for rec in records:
            if rec["standard"] == fam and rel in rec.get("files", []):
                if str(rec["edition"]) == year:
                    row.evidence.append(f"record: {rec['id']}")
                else:
                    row.other.setdefault(str(rec["edition"]), []).append(f"record: {rec['id']}")
        for t, named in linked:
            for f2, y2 in named:
                if f2 != fam:
                    continue
                if y2 == year:
                    row.evidence.append(f"test: {t}")
                else:
                    row.other.setdefault(y2, []).append(f"test: {t}")
        lines = src_text[rel]
        for no, line in enumerate(lines, 1):
            if not VERBS.search(line):
                continue
            window = " ".join(lines[no - 1:no + 1])
            hits = [h for c in positive_clauses(window) for h in scan_line(c)]
            for f2, y2 in hits:
                if f2 != fam:
                    continue
                tag = f"comment: line {no}"
                if y2 == year:
                    if tag not in row.evidence:
                        row.evidence.append(tag)
                else:
                    row.other.setdefault(y2, [])
                    if tag not in row.other[y2]:
                        row.other[y2].append(tag)
        row.evidence = sorted(set(row.evidence))
        if any(e.startswith("record:") for e in row.evidence) or row.evidence:
            row.result = "evidence for named edition"
        elif row.other:
            row.result = "named edition not evidenced; evidence for " + ", ".join(sorted(row.other))
        else:
            row.result = "edition not established"
    # Reviewed outcomes replace the automatic result.
    reviewed = yaml.safe_load(REVIEWED.read_text(encoding="utf-8"))["rows"] if REVIEWED.exists() else []
    for item in reviewed:
        key = (item["file"], item["standard"], str(item["named"]))
        if key in rows:
            rows[key].result = "reviewed: " + " ".join(item["result"].split())
            if item.get("evidenced"):
                rows[key].reviewed_edition = str(item["evidenced"])
    return sorted(rows.values(), key=lambda r: (r.file, r.standard, r.edition))


def to_markdown(rows: list[Row]) -> str:
    out = [
        "| File | Standard | Edition named | Edition with evidence | Result |",
        "|---|---|---|---|---|",
    ]
    for r in rows:
        ev = r.edition if r.evidence else ""
        if not r.evidence and r.other:
            ev = ", ".join(sorted(r.other))
        if r.reviewed_edition:
            ev = r.reviewed_edition
        lines = ",".join(str(n) for n in r.lines[:6]) + ("..." if len(r.lines) > 6 else "")
        pointers = r.evidence or [p for v in r.other.values() for p in v]
        where = "; ".join(sorted(set(pointers))[:2]) + (" ..." if len(set(pointers)) > 2 else "")
        out.append(
            f"| `{r.file}:{lines}` | {r.standard} | {r.edition} | {ev or 'none'} "
            f"| {r.result}{' (' + where + ')' if where else ''} |"
        )
    return "\n".join(out) + "\n"


BEGIN = "<!-- edition-labels:begin (generated by scripts/audits/edition_labels.py) -->"
END = "<!-- edition-labels:end -->"


def summary(rows: list[Row]) -> str:
    counts: dict[str, int] = defaultdict(int)
    for r in rows:
        key = r.result.split(";")[0].split(":")[0]
        counts[key] += 1
    parts = [f"{counts[k]} {k}" for k in ("reviewed", "evidence for named edition",
                                          "named edition not evidenced", "edition not established")
             if counts[k]]
    return f"{len(rows)} rows: " + ", ".join(parts) + "."


def render_block(rows: list[Row]) -> str:
    return (
        f"{BEGIN}\n\n{summary(rows)}\n\n{to_markdown(rows)}\n"
        "Table 3. Every standard edition year named in src/, one row per file, "
        "standard and edition.\n\n" + END
    )


def update_doc(path: Path, rows: list[Row], check: bool) -> bool:
    text = path.read_text(encoding="utf-8")
    start, stop = text.index(BEGIN), text.index(END) + len(END)
    new = text[:start] + render_block(rows) + text[stop:]
    if check:
        return new == text
    path.write_text(new, encoding="utf-8")
    return True


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("--json", type=Path)
    ap.add_argument("--markdown", type=Path)
    ap.add_argument("--update-doc", type=Path)
    ap.add_argument("--check", action="store_true")
    args = ap.parse_args()
    rows = build()
    if args.update_doc and not update_doc(args.update_doc, rows, args.check):
        raise SystemExit(f"{args.update_doc} is out of date; rerun without --check")
    if args.json:
        args.json.write_text(json.dumps([r.__dict__ for r in rows], indent=1) + "\n", encoding="utf-8")
    if args.markdown:
        args.markdown.write_text(to_markdown(rows), encoding="utf-8")
    counts: dict[str, int] = defaultdict(int)
    for r in rows:
        counts[r.result.split(";")[0].split(":")[0]] += 1
    print(len(rows), dict(counts))


if __name__ == "__main__":
    main()
