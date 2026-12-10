#!/usr/bin/env python3
"""Cut the annual BSEE production table that the Deckhand server ships.

Input: a folder holding BSEE's OGOR-A annual files (``ogora<year>delimit.zip``
and the current-year ``ogoradelimit.zip``) and the ``manifest.json`` written
when they were downloaded (name, source_url, sha256, downloaded_utc). The
files are US federal public data from https://www.data.bsee.gov/.

Output, in ``src/digitalmodel/deckhand_server/data/``:

* ``bsee_annual_production.csv``: lease, field, year, oil, gas and water
  totals. Rows whose three totals are all zero are left out. Operator, well
  and completion columns are not carried over.
* ``bsee_annual_production.json``: source file, sha256 and retrieval time per
  year, the months each file covers, and the sha256 of the CSV.

The server never runs this script and never downloads anything. Re-run it by
hand when BSEE republishes::

    python scripts/deckhand/build_bsee_annual.py --source <folder>

A file whose sha256 differs from the manifest stops the build.
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import io
import json
import re
import zipfile
from collections import defaultdict
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEFAULT_OUTPUT = ROOT / "src" / "digitalmodel" / "deckhand_server" / "data"
OGOR_A_NAME = re.compile(r"^ogora(\d{4})?delimit\.zip$")

# Column positions in the OGOR-A delimited file (19 columns, no header).
N_COLUMNS = 19
LEASE, MONTH, OIL, GAS, WATER, FIELD = 0, 2, 5, 6, 7, 13


def _read_rows(payload: bytes):
    with zipfile.ZipFile(io.BytesIO(payload)) as archive:
        (member,) = archive.namelist()
        with archive.open(member) as handle:
            yield from csv.reader(io.TextIOWrapper(handle, encoding="latin-1"))


def build(source: Path, output: Path) -> dict:
    """Aggregate every OGOR-A file named in the source manifest."""
    manifest = json.loads((source / "manifest.json").read_text(encoding="utf-8"))
    entries = [e for e in manifest["files"] if OGOR_A_NAME.match(e["name"])]
    if not entries:
        raise SystemExit("the manifest names no OGOR-A file")

    totals: dict[tuple[str, str, int], list[int]] = defaultdict(lambda: [0, 0, 0])
    sources: dict[int, dict] = {}
    for entry in entries:
        payload = (source / entry["name"]).read_bytes()
        digest = hashlib.sha256(payload).hexdigest()
        if digest != entry["sha256"]:
            raise SystemExit(f"{entry['name']}: sha256 differs from the manifest")
        months: set[str] = set()
        n_rows = 0
        for row in _read_rows(payload):
            if len(row) != N_COLUMNS:
                raise SystemExit(f"{entry['name']}: expected {N_COLUMNS} columns")
            months.add(row[MONTH])
            n_rows += 1
            key = (row[LEASE].strip(), row[FIELD].strip(), int(row[MONTH][:4]))
            bucket = totals[key]
            for index, column in enumerate((OIL, GAS, WATER)):
                bucket[index] += int(row[column])
        years = {int(month[:4]) for month in months}
        if len(years) != 1:
            raise SystemExit(f"{entry['name']}: expected one production year")
        (year,) = years
        if year in sources:
            raise SystemExit(f"{entry['name']}: year {year} is already covered")
        sources[year] = {
            "file": entry["name"],
            "source_url": entry["source_url"],
            "sha256": digest,
            "retrieved_utc": entry["downloaded_utc"],
            "first_month": min(months),
            "last_month": max(months),
            "months_covered": len(months),
            "rows": n_rows,
        }

    buffer = io.StringIO()
    writer = csv.writer(buffer, lineterminator="\n")
    writer.writerow(["lease", "field", "year", "oil_bbl", "gas_mcf", "water_bbl"])
    kept = 0
    for key in sorted(totals):
        if any(totals[key]):
            writer.writerow([*key, *totals[key]])
            kept += 1
    table = buffer.getvalue().encode("ascii")

    description = {
        "dataset": "BSEE OGOR-A production, summed by lease, field and year",
        "publisher": "Bureau of Safety and Environmental Enforcement (BSEE), "
        "US Department of the Interior",
        "licence": "US federal government public data",
        "rows": kept,
        "csv_sha256": hashlib.sha256(table).hexdigest(),
        "years": {str(year): sources[year] for year in sorted(sources)},
    }
    output.mkdir(parents=True, exist_ok=True)
    (output / "bsee_annual_production.csv").write_bytes(table)
    (output / "bsee_annual_production.json").write_bytes(
        (json.dumps(description, indent=1) + "\n").encode("ascii")
    )
    return description


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--source", type=Path, required=True)
    parser.add_argument("--output", type=Path, default=DEFAULT_OUTPUT)
    args = parser.parse_args()
    description = build(args.source, args.output)
    years = list(description["years"])
    print(f"{description['rows']} rows, {years[0]} to {years[-1]}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
