# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Derive test families from Git paths and check or prune redundant assignments.

Run with --check for a read-only check, or --prune to compact an old map.
Repository rows must agree with module-family-rules.json. A separate rules
file requires a standalone output with every assignment and ENGINE dependency.
"""

from __future__ import annotations

import argparse
import json
import subprocess
import sys
from pathlib import Path, PureWindowsPath

ROOT = Path(__file__).resolve().parents[2]
RULES = ROOT / "config/ci/module-family-rules.json"
OUTPUT = ROOT / "config/ci/module-families.json"
EMPTY_RECORD = {"schema_version": 2, "module_to_family": {}, "test_file_to_family": {}}


def relative_path(path: str) -> str:
    """Accept normalized repository paths with an optional leading dot slash."""
    if not isinstance(path, str):
        raise ValueError("path must be a string")
    normalized = path.removeprefix("./")
    if (
        not normalized or PureWindowsPath(normalized).drive
        or "\\" in normalized or any(ord(char) < 32 for char in normalized)
        or any(part in {"", ".", ".."} for part in normalized.split("/"))
    ):
        raise ValueError("path must be normalized and repository-relative")
    return normalized


def unique_object(pairs: list[tuple]) -> dict:
    """Reject duplicate inventory keys instead of silently dropping homes."""
    result: dict = {}
    for key, value in pairs:
        if key in result:
            raise ValueError("duplicate inventory key")
        result[key] = value
    return result


def validate_family_map(inventory: dict) -> None:
    """Check the version-one inventory consumed by the advisory selector."""
    if (
        not isinstance(inventory, dict)
        or type(inventory.get("schema_version")) is not int
        or inventory["schema_version"] != 1
    ):
        raise ValueError("expected inventory schema_version 1")
    families = inventory.get("families")
    if (
        not isinstance(families, list) or not families
        or any(not isinstance(name, str) or not name for name in families)
        or len(set(families)) != len(families) or "ENGINE" not in families
    ):
        raise ValueError("expected unique families including ENGINE")
    for field in ("module_to_family", "test_file_to_family"):
        homes = inventory.get(field)
        if not isinstance(homes, dict) or not homes:
            raise ValueError(f"expected nonempty {field}")
        for path, family in homes.items():
            if not isinstance(family, str) or family not in families:
                raise ValueError(f"unknown family in {field}")
            if field == "module_to_family":
                if not isinstance(path, str) or not (
                    path == "digitalmodel" or path.startswith("digitalmodel.")
                ):
                    raise ValueError("invalid module name")
                # The inventory derives names from file paths, including legacy
                # filenames that are not valid import identifiers.
                relative_path(path.replace(".", "/"))
            elif relative_path(path) != path or not path.endswith(".py"):
                raise ValueError("invalid test file path")
    deps = inventory.get("family_to_engine_deps")
    if not isinstance(deps, dict) or set(deps) != set(families) - {"ENGINE"}:
        raise ValueError("expected dependencies for each application family")
    for modules in deps.values():
        if not isinstance(modules, list) or any(
            not isinstance(module, str)
            or inventory["module_to_family"].get(module) != "ENGINE"
            for module in modules
        ):
            raise ValueError("dependency must name a recorded ENGINE module")


def module_for_path(path: str) -> str | None:
    """Translate a Python source path, treating package initializers exactly."""
    if not path.startswith("src/digitalmodel/") or not path.endswith(".py"):
        return None
    module = path.removeprefix("src/").removesuffix(".py").replace("/", ".")
    return module.removesuffix(".__init__")


def load_rules(path: Path) -> dict:
    """Read a UTF-8 version-one rules object from a filesystem Path.

    Families and ENGINE names are arrays of strings. Prefix objects and
    the default route must name declared application families.
    """
    if not isinstance(path, Path):
        raise TypeError("rules path must be a Path")
    rules = json.loads(path.read_text(encoding="utf-8"), object_pairs_hook=unique_object)
    if not isinstance(rules, dict):
        raise ValueError("expected a rules object")
    if type(rules.get("schema_version")) is not int or rules["schema_version"] != 1:
        raise ValueError("expected rules schema_version 1")

    for field in ("families", "engine_exact", "engine_prefixes"):
        names = rules.get(field)
        if not isinstance(names, list) or any(
            not isinstance(name, str) or not name or name != name.strip()
            for name in names
        ):
            raise ValueError(f"{field} must be an array of nonempty names")
    families = rules["families"]
    if "ENGINE" not in families or len(set(families)) != len(families):
        raise ValueError("expected unique families including ENGINE")
    applications = [name for name in families if name != "ENGINE"]
    if rules.get("default_family") not in applications:
        raise ValueError("default_family names an unknown family or ENGINE")
    for field in ("module_prefixes", "test_prefixes"):
        prefixes = rules.get(field)
        if not isinstance(prefixes, dict):
            raise ValueError(f"{field} must be an object mapping prefixes to families")
        for prefix, family in prefixes.items():
            if not prefix or prefix != prefix.strip():
                raise ValueError(f"{field} requires nonempty prefixes")
            if family not in applications:
                raise ValueError(f"{field} names an unknown family or ENGINE")
    return rules


def longest_prefix(name: str, prefixes: dict, sep: str) -> str | None:
    """Return the family of the longest prefix equal to ``name`` or above it."""
    hits = [p for p in prefixes if name == p or name.startswith(p if p.endswith(sep) else p + sep)]
    return prefixes[max(hits, key=len)] if hits else None


def family_for_path(path: str, rules: dict) -> str:
    """Route a source or test path by the longest matching component prefix."""
    module = module_for_path(path)
    if module is None:
        if not path.startswith("tests/") or not path.endswith(".py"):
            raise ValueError(f"not a source or test file: {path}")
        family = longest_prefix(path, rules["test_prefixes"], "/")
        if family is not None:
            return family
        # A test directory mirrors the top-level package. A root test has none.
        parts = path.split("/")
        if len(parts) == 2:
            return rules["default_family"]
        module = "digitalmodel." + parts[1]
    if module in rules["engine_exact"] or longest_prefix(
        module, dict.fromkeys(rules["engine_prefixes"], "ENGINE"), "."
    ):
        return "ENGINE"
    return longest_prefix(module, rules["module_prefixes"], ".") or rules["default_family"]


def build_map(paths: list[str], rules: dict) -> dict:
    """Assign one family to each tracked source module and test file."""
    modules: dict[str, str] = {}
    tests: dict[str, str] = {}
    for path in sorted(paths):
        module = module_for_path(path)
        if module is not None:
            if module in modules:
                raise ValueError(f"two files give module {module}")
            modules[module] = family_for_path(path, rules)
        elif path.startswith("tests/") and path.endswith(".py"):
            tests[path] = family_for_path(path, rules)
    engine = sorted(name for name, family in modules.items() if family == "ENGINE")
    inventory = {
        "schema_version": 1,
        "generated_by": "scripts/ci/generate_module_families.py",
        "families": list(rules["families"]),
        "module_to_family": modules,
        "test_file_to_family": tests,
        "family_to_engine_deps": {f: engine for f in rules["families"] if f != "ENGINE"},
    }
    validate_family_map(inventory)
    return inventory


def render(inventory: dict) -> str:
    return json.dumps(inventory, indent=1, sort_keys=True) + "\n"


def tracked_paths(root: Path) -> list[str]:
    out = subprocess.run(
        ["git", "ls-files", "-z", "--", "src/digitalmodel", "tests"],
        cwd=root, check=True, capture_output=True,
    ).stdout.decode("utf-8")
    return [p for p in out.split("\0") if p]


def read_record(path: Path) -> dict:
    record = json.loads(path.read_text(encoding="utf-8"), object_pairs_hook=unique_object)
    if not isinstance(record, dict):
        raise ValueError("expected a family map object")
    return record


def checked_map(record: dict, rules: dict) -> dict:
    """Expand the sparse file. An old row is an assertion, never an override."""
    inventory = build_map(tracked_paths(ROOT), rules)
    # Open branches may still have the complete generated file. Check its
    # metadata and dependency lists too, before allowing it to be compacted.
    version = record.get("schema_version")
    if type(version) is not int or version not in (1, 2):
        raise ValueError("expected family map schema_version 1 or 2")
    if version == 1:
        validate_family_map(record)
    expected = inventory if version == 1 else EMPTY_RECORD
    if record.keys() != expected.keys():
        raise ValueError("invalid family map fields")
    for field, value in record.items():
        if field not in ("module_to_family", "test_file_to_family"):
            if value != expected[field]:
                raise ValueError(f"incorrect {field}")
            continue
        if not isinstance(value, dict):
            raise ValueError(f"expected a mapping for {field}")
        for name, family in value.items():
            if name not in inventory[field]:
                raise ValueError(f"untracked {field} entry: {name}")
            actual = inventory[field][name]
            if family != actual:
                raise ValueError(f"{name}: expected {actual}, found {family!r}")
    return inventory


def load_family_map(path: Path) -> dict:
    """Expand the repository map or read a standalone version-one inventory."""
    record = read_record(path)
    if path.resolve() != OUTPUT.resolve() and record.get("schema_version") == 1:
        validate_family_map(record)
        return record
    return checked_map(record, load_rules(RULES))


def main(argv: list[str] | tuple[str, ...] = ()) -> int:
    """Accept a list or tuple of nonblank, NUL-free CLI strings, including file paths."""
    if not isinstance(argv, (list, tuple)) or any(
        not isinstance(arg, str) or not arg.strip() or "\0" in arg for arg in argv
    ):
        print("arguments must be nonblank strings without NUL", file=sys.stderr)
        return 1
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument("--check", action="store_true", help="Validate without writing.")
    mode.add_argument(
        "--prune", action="store_true",
        help="Validate an existing map and compact it only with repository rules.",
    )
    parser.add_argument(
        "--rules", type=Path, default=RULES,
        help="Custom rules require a separate --out and keep a full inventory.",
    )
    parser.add_argument("--out", type=Path, default=OUTPUT)
    args = parser.parse_args(argv)
    try:
        custom = args.rules.resolve() != RULES.resolve()
        repository = args.out.resolve() == OUTPUT.resolve()
        if custom and repository:
            raise ValueError("custom --rules require a separate --out")
        # The original no-flag invocation can also initialise a new output.
        record = read_record(args.out) if args.check or args.prune or args.out.exists() else {}
        if not record and not (args.check or args.prune):
            record = EMPTY_RECORD
        inventory = checked_map(record, load_rules(args.rules))
        if args.check:
            # load_family_map reads standalone version-one files as written.
            # Sparse files can only be expanded with the repository rules.
            standalone = not repository and record["schema_version"] == 1
            if (standalone or custom) and record != inventory:
                raise ValueError("expected a complete standalone version-one inventory")
            # Every row is derived from the rules, so a committed row only
            # makes open branches conflict. --prune removes rows that match.
            if record["schema_version"] == 2 and record != EMPTY_RECORD:
                raise ValueError("version-two rows are derived from module-family-rules.json; "
                                 "run --prune to remove them")
        else:
            args.out.write_text(render(inventory if custom else EMPTY_RECORD), encoding="utf-8")
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        print(f"{args.out}: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
