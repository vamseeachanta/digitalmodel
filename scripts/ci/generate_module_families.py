# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Write config/ci/module-families.json from tracked Git paths and short rules.

Every tracked ``src/digitalmodel/**/*.py`` module and ``tests/**/*.py`` file
gets exactly one family from ``config/ci/module-family-rules.json``:

- a module takes ENGINE when it equals an ``engine_exact`` name or equals or
  lies below an ``engine_prefixes`` name; otherwise the longest
  ``module_prefixes`` match; otherwise ``default_family``;
- a test file takes the longest ``test_prefixes`` match; otherwise the family
  of the module ``digitalmodel.<first folder under tests/>``; otherwise
  ``default_family``.

Each application family records every ENGINE module as a dependency until
dependencies are measured, so an ENGINE change selects all families.

Run ``python scripts/ci/generate_module_families.py`` to write the map and
``--check`` to fail when the committed map has drifted.
"""

from __future__ import annotations

import argparse
import json
import subprocess
import sys
from pathlib import Path

if __package__:
    from .select_family_tests import module_for_path, unique_object, validate_family_map
else:
    from select_family_tests import module_for_path, unique_object, validate_family_map

ROOT = Path(__file__).resolve().parents[2]
RULES = ROOT / "config/ci/module-family-rules.json"
OUTPUT = ROOT / "config/ci/module-families.json"


def load_rules(path: Path) -> dict:
    """Read the rules and refuse unknown families or a missing ENGINE."""
    rules = json.loads(path.read_text(encoding="utf-8"), object_pairs_hook=unique_object)
    families = rules.get("families")
    if rules.get("schema_version") != 1 or not isinstance(families, list) or "ENGINE" not in families:
        raise ValueError("expected rules schema_version 1 with families including ENGINE")
    named = [rules.get("default_family"), *rules["module_prefixes"].values(), *rules["test_prefixes"].values()]
    if any(name not in families or name == "ENGINE" for name in named):
        raise ValueError("rules name an unknown family or route a prefix to ENGINE")
    return rules


def longest_prefix(name: str, prefixes: dict, sep: str) -> str | None:
    """Return the family of the longest prefix equal to ``name`` or above it."""
    hits = [p for p in prefixes if name == p or name.startswith(p if p.endswith(sep) else p + sep)]
    return prefixes[max(hits, key=len)] if hits else None


def module_family(module: str, rules: dict) -> str:
    if module in rules["engine_exact"] or longest_prefix(
        module, dict.fromkeys(rules["engine_prefixes"], "ENGINE"), "."
    ):
        return "ENGINE"
    return longest_prefix(module, rules["module_prefixes"], ".") or rules["default_family"]


def test_family(path: str, rules: dict) -> str:
    family = longest_prefix(path, rules["test_prefixes"], "/")
    parts = path.split("/")
    if family is None and len(parts) > 2:
        module = "digitalmodel." + parts[1]
        if module_family(module, rules) == "ENGINE" or longest_prefix(module, rules["module_prefixes"], "."):
            family = module_family(module, rules)
    return family or rules["default_family"]


def build_map(paths: list[str], rules: dict) -> dict:
    """Assign one family to each tracked source module and test file."""
    modules: dict[str, str] = {}
    tests: dict[str, str] = {}
    for path in sorted(paths):
        module = module_for_path(path)
        if module is not None:
            if module in modules:
                raise ValueError(f"two files give module {module}")
            modules[module] = module_family(module, rules)
        elif path.startswith("tests/") and path.endswith(".py"):
            tests[path] = test_family(path, rules)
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


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--check", action="store_true", help="Fail if the committed map differs.")
    parser.add_argument("--rules", type=Path, default=RULES)
    parser.add_argument("--out", type=Path, default=OUTPUT)
    args = parser.parse_args(argv)
    text = render(build_map(tracked_paths(ROOT), load_rules(args.rules)))
    if args.check:
        if not args.out.is_file() or args.out.read_text(encoding="utf-8") != text:
            print(f"{args.out} is stale; run python scripts/ci/generate_module_families.py", file=sys.stderr)
            return 1
        return 0
    args.out.write_text(text, encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
