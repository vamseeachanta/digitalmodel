"""Build or check the static S-lay strain table (overbend and sagbend against tension and depth).

The rows come from ``installation.pipelay.static_slay.strain_table``. The table is
the solver's own output (comparator class archived-run): a regression record, not
a validation. ``--check`` rebuilds it and fails on any difference.
"""

import argparse
import csv
import io
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if __name__ == "__main__":
    sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.installation.pipelay.static_slay import strain_table  # noqa: E402

OUT = ROOT / "data/static_slay/strain_table.csv"


def render() -> str:
    rows = strain_table()
    buf = io.StringIO()
    writer = csv.DictWriter(buf, fieldnames=list(rows[0]), lineterminator="\n")
    writer.writeheader()
    writer.writerows(rows)
    return buf.getvalue()


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--check", action="store_true", help="fail if the table would change")
    args = parser.parse_args(argv)
    start = time.perf_counter()
    text = render()
    if args.check:
        same = OUT.exists() and OUT.read_text() == text
        print("unchanged" if same else f"{OUT.relative_to(ROOT)} differs from a rebuild")
        return 0 if same else 1
    OUT.write_text(text)
    print(f"{text.count(chr(10)) - 1} rows, {time.perf_counter() - start:.1f} s")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
