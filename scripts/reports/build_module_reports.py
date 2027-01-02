# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the module reports that are built at read time.

A report whose folder under docs/reports/modules holds a ``history`` folder
commits no built files. This command builds its index.html, results.json,
changes.json, manifest.json and README.md into that folder (Git ignores all
but README.md), or into --output-root/<slug> when given. The Main after merge
workflow runs it and uploads the result as the ``module-reports`` artifact.

    PYTHONPATH=src python scripts/reports/build_module_reports.py [--slug SLUG ...]
"""
import argparse
import importlib.util
from pathlib import Path
import sys
import tempfile

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

REPORTS = Path(__file__).resolve().parent


def read_time_slugs():
    """Slugs of every report built at read time, sorted."""
    root = kit.ROOT / "docs/reports/modules"
    return sorted(p.parent.name for p in root.glob(f"*/{kit.HISTORY}") if p.is_dir())


def builder(slug):
    """Import scripts/reports/build_<slug>_module_report.py."""
    path = REPORTS / f"build_{slug}_module_report.py"
    spec = importlib.util.spec_from_file_location(f"build_{slug}_module_report", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    if module.SPEC.slug != slug:
        raise ValueError(f"{path.name} builds {module.SPEC.slug}, not {slug}")
    return module


def build(slugs, output_root=None, scratch=None):
    """Build each report; return the output folders."""
    scratch = Path(scratch or tempfile.mkdtemp(prefix="module-reports-"))
    done = []
    for slug in slugs:
        if not kit.built_on_read(slug):
            raise ValueError(f"{slug} commits its built files; run its own builder")
        out = Path(output_root) / slug if output_root else kit.report_dir(slug)
        builder(slug).build(scratch / slug, out)
        done.append(out)
    return done


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--slug", action="append", help="report to build (default: all built at read time)")
    parser.add_argument("--output-root", type=Path, help="write <root>/<slug>/ instead of the report folder")
    parser.add_argument("--scratch", type=Path, help="calculation scratch outside the checkout")
    args = parser.parse_args(argv)
    for out in build(args.slug or read_time_slugs(), args.output_root, args.scratch):
        print(out)
    return 0


if __name__ == "__main__":
    sys.exit(main())
