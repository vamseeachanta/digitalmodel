"""Run the common riser frame over all ten riser types, beside the fleet case matrix.

The fleet matrix (``matrix.py``) expands public rigs and hosts for five riser
labels (MDR, CWO, SCR, SLWR, FLEX). This command runs every riser type of
``digitalmodel.riser_frame`` through every load case at every site and writes one
flat result table, so all ten types share one row format. ``FLEET_TO_FRAME``
maps each fleet label to its frame type; ``coverage()`` lists the frame types the
fleet matrix does not yet expand.

    PYTHONPATH=src python scripts/riser_capability/fleet_brute_force/frame.py --output results/riser-frame
"""

import argparse
import csv
from pathlib import Path

from digitalmodel.riser_frame import runner
from digitalmodel.riser_frame.load_cases import catalogue

FLEET_TO_FRAME = {
    "MDR": "drilling", "CWO": "completion_workover", "SCR": "scr", "SLWR": "slwr",
    "FLEX-free-hanging": "flexible", "FLEX-lazy-wave": "flexible",
}


def coverage():
    """Frame types with and without fleet case expansion."""
    expanded = sorted(set(FLEET_TO_FRAME.values()))
    return {"expanded": expanded, "frame_only": [t for t in runner.TYPE_IDS if t not in expanded]}


def rows(factors=None):
    out = []
    for site in catalogue()["sites"]:
        out += [row.flat() for row in runner.run(site=site["id"], factors=factors)]
    return out


def write(table, folder):
    folder.mkdir(parents=True, exist_ok=True)
    with (folder / "rows.csv").open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(table[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(table)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--output", type=Path, default=runner.ROOT / "results/riser-frame")
    args = parser.parse_args(argv)
    table = rows()
    write(table, args.output)
    print(len(table), "rows;", coverage())
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
