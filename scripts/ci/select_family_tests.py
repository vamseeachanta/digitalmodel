# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Explain advisory family test selection without changing CI or running tests."""

from __future__ import annotations

import argparse
import json
import subprocess
import sys
from pathlib import Path

if __package__:
    from . import detect_touched_domains as detector
    from .generate_module_families import (
        OUTPUT, load_family_map, module_for_path, relative_path, validate_family_map,
    )
else:
    import detect_touched_domains as detector
    from generate_module_families import (
        OUTPUT, load_family_map, module_for_path, relative_path, validate_family_map,
    )

ROOT = Path(__file__).resolve().parents[2]


def select_tests(changed_paths: list[str], inventory: dict) -> dict:
    """Union exact homes and measured ENGINE dependents; explain unknown paths."""
    validate_family_map(inventory)
    selected: set[str] = set()
    reasons = []
    unmapped = []
    for path in sorted({relative_path(path) for path in changed_paths}):
        family = inventory["test_file_to_family"].get(path)
        module = module_for_path(path)
        if family is not None:
            names = {family}
            rule = "test-home"
        elif module in inventory["module_to_family"]:
            family = inventory["module_to_family"][module]
            names = {family}
            rule = "module-home"
            if family == "ENGINE":
                names.update(
                    name for name, dependencies in inventory["family_to_engine_deps"].items()
                    if module in dependencies
                )
                rule = "engine-dependents"
        else:
            names = set(inventory["families"])
            rule = "unmapped"
            unmapped.append(path)
        selected.update(names)
        reasons.append({"path": path, "rule": rule, "families": sorted(names)})
    # Exact files are valid pytest roots. Collapsing a mixed directory would
    # silently select other families or include files absent from this map.
    return {
        "families": sorted(selected),
        "test_roots": sorted(
            path for path, family in inventory["test_file_to_family"].items()
            if family in selected
        ),
        "reasons": reasons,
        "unmapped_paths": unmapped,
    }


def validate_revisions(base: str | None, head: str | None) -> None:
    """Prevent revision endpoints from being interpreted as Git options."""
    if bool(base) != bool(head) or any(
        ref and ref.startswith("-") for ref in (base, head)
    ):
        raise ValueError("revision endpoints must be paired and cannot begin with '-'")


def explain(
    changed_paths: list[str], inventory: dict, domains: list[detector.Domain],
    base: str | None = None, head: str | None = None,
) -> dict:
    """Compare with the active detector, including both revisions' record pins."""
    validate_revisions(base, head)
    selection = select_tests(changed_paths, inventory)
    pins: dict[str, set[str]] = {}
    if base and head:
        for ref in dict.fromkeys((base, head)):
            for path, names in detector.git_pinned_domains(ref, domains).items():
                pins.setdefault(path, set()).update(names)
    active = detector.touched_domains(
        [reason["path"] for reason in selection["reasons"]], domains,
        base, head, pinned_domains=pins,
    )
    roots = sorted({root for domain in active for root in domain.roots})
    active_files = {
        path for path in inventory["test_file_to_family"]
        if any(detector.path_matches_root(path, root) for root in roots)
    }
    family_files = set(selection["test_roots"])
    return {
        "advisory": True,
        **selection,
        "domain_comparison": {
            "domains": [domain.name for domain in active],
            "test_roots": roots,
            "family_only_test_files": sorted(family_files - active_files),
            "domain_only_test_files": sorted(active_files - family_files),
            "basis": "Recorded test files only; collection parity is not established.",
        },
    }


def main(argv: list[str] | None = None) -> int:
    """Print a JSON dry run for revision endpoints or explicit changed paths."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--families-file", type=Path, default=OUTPUT)
    parser.add_argument("--domains-file", type=Path, default=ROOT / "tests/DOMAINS.md")
    parser.add_argument("--base", help="Base revision endpoint (git diff, not merge-base).")
    parser.add_argument("--head", help="Head revision endpoint.")
    parser.add_argument("--changed-path", action="append", dest="paths", help="Repository-relative path; repeat for multiple paths.")
    args = parser.parse_args(argv)
    if bool(args.base) != bool(args.head) or bool(args.paths) == bool(args.base):
        parser.error("provide --base and --head, or one or more --changed-path arguments")
    try:
        validate_revisions(args.base, args.head)
    except ValueError as error:
        parser.error(str(error))
    try:
        inventory = load_family_map(args.families_file)
    except (OSError, ValueError, subprocess.CalledProcessError):
        print("family inventory unavailable or invalid; supply --families-file", file=sys.stderr)
        return 2
    try:
        changed = args.paths if args.paths is not None else detector.git_changed_files(args.base, args.head)
        report = explain(changed, inventory, detector.parse_domains(args.domains_file), args.base, args.head)
    except (OSError, ValueError, subprocess.CalledProcessError):
        print("could not read diff or compare domain selection", file=sys.stderr)
        return 2
    print(json.dumps(report, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
