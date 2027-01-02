# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Move atlas provenance rows out of atlases/historical-provenance.json.

Each row goes to ``atlases/<workflow>/<atlas>/provenance.json`` with its
citation correction link, and the header keeps no rows. Rows are moved
byte for byte as JSON values; a row that already has a different per-atlas
record is refused. Run it on a branch that still edits the single file, for
example after merging main (see docs/plans/parametric-refresh/historical-provenance.md):

    python scripts/maintenance/split_atlas_provenance.py          # rewrite
    python scripts/maintenance/split_atlas_provenance.py --check  # exit 1 if rows remain
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.parametric import historical_provenance as history  # noqa: E402

HEADER_NOTE = ("Each atlas folder holds its own provenance.json; "
               "historical_provenance.load_index assembles the index. Keep this list empty.")


def header() -> dict:
    return {"schema": history.SCHEMA, "snapshot_semantics": history.SNAPSHOT_SEMANTICS,
            "records": HEADER_NOTE, "atlases": []}


def split(root: Path = ROOT) -> list[str]:
    """Move every header row into its folder. Returns the files written."""
    path = root / history.INDEX
    data = json.loads(path.read_text(encoding="utf-8")) if path.is_file() else {}
    corrections = data.get("citation_corrections", {})
    written = []
    for row in data.get("atlases", []):
        target = root / history.record_path(row["manifest"])
        text = history.record_text(row, corrections.get(row["manifest"]))
        if target.is_file() and target.read_text(encoding="utf-8") != text:
            existing = json.loads(target.read_text(encoding="utf-8"))
            if existing.get("record") != row:
                raise SystemExit(f"{target.relative_to(root)} already holds a different record")
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(text, encoding="utf-8", newline="\n")
        written.append(target.relative_to(root).as_posix())
    unmatched = set(corrections) - {row["manifest"] for row in data.get("atlases", [])}
    if unmatched:
        raise SystemExit(f"citation corrections without a row: {sorted(unmatched)}")
    path.write_text(json.dumps(header(), indent=2) + "\n", encoding="utf-8", newline="\n")
    history.load_index(root)  # refuses duplicates and misplaced records
    return written


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--check", action="store_true", help="Exit 1 if the header still holds rows.")
    parser.add_argument("--root", type=Path, default=ROOT)
    args = parser.parse_args(argv)
    path = args.root / history.INDEX
    if args.check:
        data = json.loads(path.read_text(encoding="utf-8")) if path.is_file() else header()
        if data != header():
            print(f"{history.INDEX} holds rows; run {Path(__file__).relative_to(ROOT)}", file=sys.stderr)
            return 1
        return 0
    written = split(args.root)
    print(f"moved {len(written)} row(s) into per-atlas provenance.json files")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
