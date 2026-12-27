# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Command line for the YAML cathodic protection screening.

    python -m digitalmodel.cathodic_protection.cli design --config spec.yml
    python -m digitalmodel.cathodic_protection.cli design --config spec.yml \\
        --checked --ledger-out ledger.json

A file with a top-level ``zones`` key is read as a multi-zone specification; any
other file as a single zone. The result is printed as JSON. ``--checked`` adds
the assumption ledger and recomputed output checks (#689), through
``checked_design_from_yaml`` for one zone and ``checked_design_zones_from_yaml``
for several, where each zone and each total is checked. ``--ledger-out`` (only
with ``--checked``) writes the assumption ledger as JSON to the named file after
the checks pass; no other file is written.
"""

from __future__ import annotations

import argparse
import json
import sys
from collections.abc import Mapping
from pathlib import Path

import yaml

from digitalmodel.cathodic_protection.checked_design import (
    checked_design_from_yaml,
    checked_design_zones_from_yaml,
)
from digitalmodel.cathodic_protection.design_spec import design_from_yaml, load_unique_yaml
from digitalmodel.cathodic_protection.multi_zone_design_spec import design_zones_from_yaml


def main(argv: list[str] | None = None) -> int:
    """Run the command; return 1 for an unreadable, invalid or out-of-range input,
    a failed output check or an unwritable ledger file."""
    parser = argparse.ArgumentParser(prog="digitalmodel.cathodic_protection.cli")
    commands = parser.add_subparsers(dest="command", required=True)
    design = commands.add_parser("design", help="screen a YAML design basis")
    design.add_argument("--config", required=True, help="YAML specification")
    design.add_argument(
        "--checked",
        action="store_true",
        help="add the assumption ledger and recomputed output checks",
    )
    design.add_argument("--ledger-out", help="with --checked: write the ledger JSON here")
    args = parser.parse_args(argv)
    if args.ledger_out is not None and not args.checked:
        design.error("--ledger-out needs --checked")
    try:
        data = load_unique_yaml(args.config)
        multi_zone = isinstance(data, Mapping) and "zones" in data
        if args.checked:
            run = checked_design_zones_from_yaml if multi_zone else checked_design_from_yaml
            result = run(args.config)
            if args.ledger_out is not None:
                target = Path(args.ledger_out)
                if target.exists() and target.samefile(args.config):
                    raise ValueError("ledger output would overwrite the design input")
                ledger = json.dumps(result["assumption_ledger"], indent=2, sort_keys=True)
                target.write_text(ledger + "\n", encoding="utf-8")
        else:
            run = design_zones_from_yaml if multi_zone else design_from_yaml
            result = run(args.config)
    except (OSError, yaml.YAMLError, ValueError) as exc:
        print(f"CP design failed: {exc}", file=sys.stderr)
        return 1
    print(json.dumps(result, indent=2))
    return 0


if __name__ == "__main__":
    sys.exit(main())
