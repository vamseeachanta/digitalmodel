#!/usr/bin/env python3
"""List, rebuild or check the module reports built by scripts/reports/build_<slug>_module_report.py.

    python scripts/reusable/module_report.py --list
    python scripts/reusable/module_report.py field_development_water_production --check
    python scripts/reusable/module_report.py field_development_water_production

--list prints each slug, its builder, its report folder and whether the builder
takes --output-dir. --check builds into a scratch folder and compares each file
with the committed report byte for byte; it needs a builder that takes
--output-dir. With no option the builder rewrites its report in place. Run in
the project test environment (uv run), because builders import digitalmodel.
"""

import argparse
import ast
import json
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPORTS = ROOT / "scripts/reports"
PATTERN = "build_*_module_report.py"


def describe(builder: Path) -> dict:
    """Slug, report folder and --output-dir support, read from the builder's source."""
    slug = builder.name[len("build_"):-len("_module_report.py")]
    tree = ast.parse(builder.read_text(encoding="utf-8"))
    folder = f"docs/reports/modules/{slug}"
    for node in tree.body:
        if (isinstance(node, ast.Assign) and len(node.targets) == 1
                and isinstance(node.targets[0], ast.Name) and node.targets[0].id == "OUT"
                and isinstance(node.value, ast.Constant) and isinstance(node.value.value, str)):
            folder = node.value.value
    option = any(isinstance(node, ast.Constant) and node.value == "--output-dir" for node in ast.walk(tree))
    return {"slug": slug, "builder": builder.relative_to(ROOT).as_posix(), "report": folder,
            "output_dir_option": option}


def builders() -> list[dict]:
    return [describe(path) for path in sorted(REPORTS.glob(PATTERN))]


def run_builder(row: dict, output: Path | None) -> None:
    command = [sys.executable, "-B", str(ROOT / row["builder"])]
    if output is not None:
        command += ["--output-dir", str(output)]
    subprocess.run(command, cwd=ROOT, check=True)


def check(row: dict) -> list[str]:
    """Names of files that differ between a scratch build and the committed report."""
    committed = ROOT / row["report"]
    with tempfile.TemporaryDirectory() as scratch:
        built = Path(scratch)
        run_builder(row, built)
        names = sorted({p.relative_to(built).as_posix() for p in built.rglob("*") if p.is_file()})
        return [name for name in names
                if not (committed / name).is_file() or (committed / name).read_bytes() != (built / name).read_bytes()]


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("slug", nargs="?", help="report slug, as in build_<slug>_module_report.py")
    parser.add_argument("--list", action="store_true", help="list every module-report builder")
    parser.add_argument("--json", action="store_true", help="with --list, print JSON")
    parser.add_argument("--check", action="store_true", help="rebuild in a scratch folder and compare bytes")
    args = parser.parse_args()
    rows = builders()
    if args.list:
        if args.json:
            print(json.dumps(rows, indent=2))
        else:
            for row in rows:
                print(f"{row['slug']}\t{row['report']}\t{'--output-dir' if row['output_dir_option'] else 'fixed folder'}")
        return 0
    if not args.slug:
        parser.error("give a report slug, or --list")
    row = next((r for r in rows if r["slug"] == args.slug), None)
    if row is None:
        print(f"no builder scripts/reports/build_{args.slug}_module_report.py", file=sys.stderr)
        return 2
    if args.check:
        if not row["output_dir_option"]:
            print(f"{row['builder']} takes no --output-dir, so it cannot be checked without "
                  "rewriting the committed report; run its own report test", file=sys.stderr)
            return 2
        differ = check(row)
        if differ:
            print("differs from the committed report: " + ", ".join(differ))
            return 1
        print(f"{row['report']} matches a fresh build")
        return 0
    run_builder(row, ROOT / row["report"] if row["output_dir_option"] else None)
    return 0


if __name__ == "__main__":
    sys.exit(main())
