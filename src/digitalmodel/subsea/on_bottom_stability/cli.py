# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Command line for the checked E305 segment-table run (#689).

    python -m digitalmodel.subsea.on_bottom_stability.cli checked --config input.yml
    python -m digitalmodel.subsea.on_bottom_stability.cli checked --config input.yml \\
        --ledger-out ledger.json

``checked`` runs the YAML segment table through ``checked_e305_from_yaml``:
the assumption ledger, the ``router`` calculation and the recomputed output
checks. The result is printed as JSON only after every check passes. The
file's ``outputs`` block is ignored, so no result file is written;
``--ledger-out`` writes the assumption ledger as JSON to the named file.
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

import yaml

from digitalmodel.subsea.on_bottom_stability.checked_e305 import checked_e305_from_yaml


def main(argv: list[str] | None = None) -> int:
    """Run the command; return 1 for an unreadable, invalid or out-of-domain
    input, a failed output check or an unwritable ledger file."""
    parser = argparse.ArgumentParser(prog="digitalmodel.subsea.on_bottom_stability.cli")
    commands = parser.add_subparsers(dest="command", required=True)
    checked = commands.add_parser(
        "checked", help="run a YAML segment table with its ledger and output checks")
    checked.add_argument("--config", required=True, help="YAML segment table")
    checked.add_argument("--ledger-out", help="write the assumption ledger JSON here")
    args = parser.parse_args(argv)
    try:
        result = checked_e305_from_yaml(args.config)
        text = json.dumps(result, indent=2, sort_keys=True, allow_nan=False)
        if args.ledger_out is not None:
            ledger = json.dumps(result["assumption_ledger"], indent=2, sort_keys=True)
            Path(args.ledger_out).write_text(ledger + "\n", encoding="utf-8")
    except (OSError, yaml.YAMLError, TypeError, ValueError) as exc:
        print(f"E305 checked run failed: {exc}", file=sys.stderr)
        return 1
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
