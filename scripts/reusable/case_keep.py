#!/usr/bin/env python3
"""Print a read-only OpenFOAM inventory and copy comparison as Markdown.

python scripts/reusable/case_keep.py cases cases/first cases/second
"""

import argparse
import os
import sys
from collections import Counter, defaultdict
from pathlib import Path

if __name__ == "__main__":
    sys.dont_write_bytecode = True
    sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from scripts.cfd import case_keep as archive


def cases(root):
    """Include linked dictionary trees in the inventory, without traversing them."""

    def fail(error):
        raise error

    for current, dirs, files in os.walk(root, onerror=fail):
        folder = Path(current)
        system = folder / "system"
        # Detect the case before pruning: a linked or junction system folder
        # still marks a case when constant sits beside it.
        linked = system.is_symlink() or (
            "system" in dirs and archive.is_junction(system)
        )
        if "system" in dirs and (
            (linked and "constant" in dirs)
            or (not linked and (system / "controlDict").is_file())
        ):
            yield folder
        dirs[:] = sorted(d for d in dirs if not archive.is_junction(folder / d))


def label(path):
    return str(path).replace("|", r"\|").replace("\n", r"\n").replace("`", r"\x60")


def report(root, left, right):
    comparison = archive.compare(left, right)
    rows = []
    for case in cases(root):
        rows.append((case.relative_to(root), archive.keep(case)))
    if not rows:
        raise ValueError("no cases found")
    before = sum(row["before_bytes"] for _, row in rows)
    after = sum(row["after_bytes"] for _, row in rows)
    print(f"# Copies are {comparison['status']}. No files changed.\n")
    print(
        f"The {len(rows)} cases under `{label(root)}` total {before:,} bytes. "
        f"Their keep folders would total {after:,} bytes including summaries. "
        "Logical sizes count each path independently. Linked targets are excluded.\n"
    )
    print(f"## Copy comparison\n\nLeft `{label(left)}`  \nRight `{label(right)}`\n")
    counts = comparison["counts"]
    print(
        f"{counts['same']:,} same, {counts['different']:,} different, "
        f"{counts['only_left']:,} only on the left, {counts['only_right']:,} only on the right. "
        "SHA-256 covers equal-size pairs of the same type, including link text. "
        "Empty directories, permissions and dates are outside the comparison.\n"
    )
    groups = defaultdict(Counter)
    for path, record in comparison["files"].items():
        group = groups[path.split("/")[0]]
        group[record.get("side", record["status"])] += 1
        group["hashed"] += "left_sha256" in record
    print("| Top level | Same | Different | Left only | Right only | Pairs hashed |")
    print("|---|---:|---:|---:|---:|---:|")
    for name, c in sorted(groups.items()):
        print(
            f"| `{label(name)}` | {c['same']} | {c['different']} | {c['left']} | {c['right']} | {c['hashed']} |"
        )
    print("\n## Case preview\n")
    print(
        f"Each latest force history must have two final windows of {archive.WINDOW} samples. "
        f"The vector mean change divided by the older mean magnitude must be at most {archive.LIMIT_PCT:g}%. "
        f"{archive.NOTICE}\n"
    )
    print(
        "Review covers positive time folders, processor results, dynamicCode and meshes. "
        "Keep folders cannot restart a solve. No solver ran. A dash means unavailable.\n"
    )
    print(
        "| Case | Before B | Keep B | Review B | Cells | Solver | Version | Steps | Last time | Worst drift % | Converged | Links skipped |"
    )
    print("|---|---:|---:|---:|---:|---|---|---:|---:|---:|---|---:|")
    for path, row in rows:
        drift = [h["drift_pct"] for h in row["histories"] if "drift_pct" in h]
        status = {True: "yes", False: "no", None: "not evaluated"}[row["converged"]]
        fields = [
            f"`{label(path)}`",
            row["before_bytes"],
            row["after_bytes"],
            sum(row["could_go_bytes"].values()),
            row["cells"],
            row["solver"],
            row["version"],
            row["time_steps"],
            row["last_time"],
            f"{max(drift):.5g}" if drift else None,
            status,
            len(row["skipped_links"]),
        ]
        print("| " + " | ".join("-" if x is None else str(x) for x in fields) + " |")
    print(
        "\n## Continual improvement\n\nTrack missing histories and mesh checks across future runs."
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("root", "left", "right"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    try:
        report(args.root, args.left, args.right)
    except (OSError, ValueError, EOFError) as error:
        parser.error(str(error))
