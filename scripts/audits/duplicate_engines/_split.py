"""Split an audit CSV into one file per group (PRO-108).

The combined file would exceed the repository's 1000 KB limit for added files
(``check-added-large-files``), so each script writes one CSV per group,
``<stem>_<group>.csv``, with the same columns, and removes the combined file.
"""

from __future__ import annotations

import csv
import re
from pathlib import Path


def split_by_group(path: Path) -> list[Path]:
    """Write ``<stem>_<group>.csv`` for each value of the first column."""
    with path.open(newline="", encoding="utf-8") as fh:
        reader = csv.reader(fh)
        header = next(reader)
        groups: dict[str, list[list[str]]] = {}
        for row in reader:
            groups.setdefault(row[0], []).append(row)
    written = []
    for group, rows in groups.items():
        slug = re.sub(r"[^A-Za-z0-9]+", "_", group).strip("_").lower()
        out = path.with_name(f"{path.stem}_{slug}.csv")
        with out.open("w", newline="", encoding="utf-8") as fh:
            writer = csv.writer(fh, lineterminator="\n")
            writer.writerow(header)
            writer.writerows(rows)
        written.append(out)
    path.unlink()
    return written
