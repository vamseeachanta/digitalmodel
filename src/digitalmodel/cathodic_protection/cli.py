# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Command line for the YAML cathodic protection screening.

    python -m digitalmodel.cathodic_protection.cli design --config spec.yml

A file with a top-level ``zones`` key is read as a multi-zone specification; any
other file as a single zone. The result is printed as JSON and no file is written.
"""

from __future__ import annotations

import argparse
import json
import sys
from collections.abc import Mapping

import yaml

from digitalmodel.cathodic_protection.design_spec import design_from_yaml, load_unique_yaml
from digitalmodel.cathodic_protection.multi_zone_design_spec import design_zones_from_yaml


def main(argv: list[str] | None = None) -> int:
    """Run the command; return 1 for an unreadable, invalid or out-of-range input."""
    parser = argparse.ArgumentParser(prog="digitalmodel.cathodic_protection.cli")
    commands = parser.add_subparsers(dest="command", required=True)
    design = commands.add_parser("design", help="screen a YAML design basis")
    design.add_argument("--config", required=True, help="YAML specification")
    args = parser.parse_args(argv)
    try:
        data = load_unique_yaml(args.config)
        multi_zone = isinstance(data, Mapping) and "zones" in data
        run = design_zones_from_yaml if multi_zone else design_from_yaml
        result = run(args.config)
    except (OSError, yaml.YAMLError, ValueError) as exc:
        print(f"CP design failed: {exc}", file=sys.stderr)
        return 1
    print(json.dumps(result, indent=2))
    return 0


if __name__ == "__main__":
    sys.exit(main())
