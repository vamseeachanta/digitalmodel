"""Copy the set-up and manifest of every finished run into a results folder.

    python collect.py <runs folder> <results folder>
"""

import json
import sys
from pathlib import Path


def main(runs, out):
    rec = {}
    for c in sorted(Path(runs).iterdir()):
        m, s = c / "manifest.json", c / "case_setup.json"
        if m.exists() and s.exists() and json.loads(m.read_text(encoding="utf-8"))["finished"]:
            rec[c.name] = {"setup": json.loads(s.read_text(encoding="utf-8")), "manifest": json.loads(m.read_text(encoding="utf-8"))}
    (Path(out) / "runs.json").write_text(json.dumps(rec, indent=1) + "\n", encoding="utf-8")
    print(f"{len(rec)} runs recorded")


if __name__ == "__main__":
    main(*sys.argv[1:3])
