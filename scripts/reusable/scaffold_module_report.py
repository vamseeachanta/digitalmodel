#!/usr/bin/env python3
"""Create a draft module report builder and its delivery test from report.yaml.

Example from the repository root
    python scripts/reusable/scaffold_module_report.py examples/reporting/capytaine/report.yaml --dry

Use slug (lowercase with underscores), title, package (repository directory),
sources (repository file paths), and entry_point (module:function). Define the
function in src/ or scripts/ with no arguments or one scratch argument. It must
return a nonempty dict of computed results. Its file is bound automatically.

Remove --dry to create the pair. Fill in the sections, reviewed revision, change
history and independent checks before publishing. Run the printed commands in
the project test environment. A rerun preserves identical files and refuses edits.
The report folder docs/reports/modules/<slug> must be absent, empty or already
built by this builder (its manifest.json names it as generator); the scaffold and
the generated builder both refuse a folder that holds another report.
"""

import argparse
import ast
import json
import keyword
import re
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
FIELDS = {"slug", "title", "package", "sources", "entry_point"}


class ReportLoader(yaml.SafeLoader):
    """Reject ambiguous input instead of silently keeping the last value."""

    def construct_mapping(self, node, deep=False):
        values = super().construct_mapping(node, deep=deep)
        if len(values) != len(node.value):
            raise ValueError("duplicate report key")
        return values


def repo_path(name):
    """Keep source links and both output paths local, including their parents."""
    if not isinstance(name, str) or not all(
        re.fullmatch(r"[\w-][\w.-]*", part) for part in name.split("/")
    ):
        raise ValueError(f"unsafe repository path {name!r}")
    path = ROOT / name
    if path.resolve() != path or path.is_symlink():
        raise ValueError(f"refusing symlink in {name}")
    return path


def owner_conflict(path, builder):
    """Return why the report folder belongs to someone else, or None if free.

    Accepts a missing or empty folder and one whose manifest.json names this
    builder as generator, so the draft can be rebuilt. Anything else, including
    an unreadable manifest or one without a generator, is someone else's work.
    """
    if path.is_symlink() or (path.exists() and not path.is_dir()):
        return f"{path.name} is not a plain directory"
    if not path.exists() or not any(path.iterdir()):
        return None
    try:
        manifest = json.loads((path / "manifest.json").read_text(encoding="utf-8"))
        generator = manifest.get("generator")
    except (OSError, ValueError, AttributeError):
        generator = None
    if generator != builder:
        return f"it holds a report not built by {builder}"
    return None


def calculation(entry):
    """Check the author function without importing or executing any source."""
    module, _, function = entry.partition(":")
    parts = module.split(".")
    for part in [*parts, function]:
        if not part.isascii() or not part.isidentifier() or keyword.iskeyword(part):
            raise ValueError("entry_point must be module:function")
    filename = "/".join(parts) + ".py"
    if parts[0] != "scripts":
        filename = "src/" + filename
    path = repo_path(filename)
    if not path.is_file():
        raise ValueError(f"missing entry_point source {filename}")
    tree = ast.parse(path.read_text(encoding="utf-8"), filename)
    for node in tree.body:
        if not isinstance(node, ast.FunctionDef) or node.name != function:
            continue
        args = node.args
        params = [p.arg for p in (*args.posonlyargs, *args.args, *args.kwonlyargs)]
        if args.vararg or args.kwarg or params not in ([], ["scratch"]):
            raise ValueError(f"{entry} must take no arguments or just scratch")
        argument = "scratch=scratch" if args.kwonlyargs else ", ".join(params)
        return filename, module, function, argument
    raise ValueError(f"missing function {function} in {filename}")


def render(config):
    if not isinstance(config, dict):
        raise ValueError("report.yaml must be a mapping")
    if missing := FIELDS.difference(config):
        raise ValueError("missing report fields " + ", ".join(sorted(missing)))
    if extra := config.keys() - FIELDS:
        raise ValueError("unknown report fields " + ", ".join(sorted(map(str, extra))))
    for key in sorted(FIELDS - {"sources"}):
        value = config[key]
        if not isinstance(value, str) or not value.strip() or not value.isprintable():
            raise ValueError(f"{key} must be a nonempty single line of text")
    slug = config["slug"]
    if not re.fullmatch(r"[a-z][a-z0-9_]*", slug):
        raise ValueError(
            "slug must start with a letter and use lowercase a-z, 0-9 or _"
        )
    if not repo_path(config["package"]).is_dir():
        raise ValueError(f"missing package directory {config['package']}")
    if not isinstance(config["sources"], list) or not config["sources"]:
        raise ValueError("sources must be a nonempty list of repository paths")
    sources = config["sources"].copy()
    for name in sources:
        if not repo_path(name).is_file():
            raise ValueError(f"missing source file {name}")
    filename, module, function, argument = calculation(config["entry_point"])
    if filename not in sources:
        sources.append(filename)
    source_lines = "\n".join(f"        {name!r}," for name in sources)
    builder = f"scripts/reports/build_{slug}_module_report.py"
    test = f"tests/reporting/test_{slug}_module_report.py"
    return {
        builder: f'''"""Build a draft module report with the author's calculation."""

import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path[:0] = [str(ROOT), str(ROOT / "src")]
from scripts.reports import module_report_kit as kit  # noqa: E402
from {module} import {function} as calculate  # noqa: E402

SPEC = kit.ReportSpec(
    slug={slug!r},
    title={config["title"]!r},
    subtitle="Draft. Engineering review pending.",
    package={config["package"]!r},
    reviewed_revision="not established",
    builder={builder!r},
    report_test={test!r},
    sources=[
{source_lines}
    ],
    changes=[],
    readme_intro=(
        "is a draft. Only delivery is tested. The hand checks described below "
        "still need author-supplied expected values."
    ),
)


def sections(data):
    """Author the sections from the same data that goes into results.json."""
    return [
        f"<p>{{title}} not established. Author review pending.</p>"
        for title in kit.SECTION_TITLES
    ]


def check_destination(output_dir):
    """Write only to a missing or empty folder, or one this builder made."""
    path = Path(output_dir)
    if path.is_symlink() or (path.exists() and not path.is_dir()):
        raise ValueError(f"{{path}} is not a plain directory")
    if not path.exists() or not any(path.iterdir()):
        return
    try:
        manifest = json.loads((path / "manifest.json").read_text(encoding="utf-8"))
        generator = manifest.get("generator")
    except (OSError, ValueError, AttributeError):
        generator = None
    if generator != SPEC.builder:
        raise ValueError(f"refusing to replace {{path}}: it holds another report")


def build(scratch, output_dir):
    if Path(output_dir).resolve() == ROOT:
        raise ValueError("Choose an output directory other than the checkout root")
    check_destination(output_dir)
    scratch = kit.check_scratch(scratch)
    data = kit.canonical(calculate({argument}))
    if not isinstance(data, dict) or not data:
        raise ValueError("Calculation must return a nonempty result mapping")
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
''',
        test: f'''"""Check draft delivery. Add independent engineering checks before publication."""

import json

import pytest

from scripts.reports import build_{slug}_module_report as report


@pytest.fixture
def results(tmp_path):
    report.build(tmp_path / "scratch", tmp_path / "out")
    return json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8"))


def test_calculation_returns_results(results):
    assert results  # Add sourced hand-calculation assertions here.


def test_delivery(tmp_path):
    report.kit.check_delivery(report.SPEC, report.build, tmp_path)
''',
    }


def scaffold(config, dry):
    if not repo_path("scripts/reports/module_report_kit.py").is_file():
        raise ValueError("missing scripts/reports/module_report_kit.py")
    files = render(config)
    builder, test = files
    report = f"docs/reports/modules/{config['slug']}"
    if reason := owner_conflict(repo_path(report), builder):
        raise ValueError(f"refusing report folder {report}: {reason}")
    pending = {}
    for name, content in files.items():
        path = repo_path(name)
        if any(p.exists() and not p.is_dir() for p in path.parents):
            raise ValueError(f"expected a directory above {name}")
        if path.exists():
            if not path.is_file() or path.read_bytes() != content.encode("utf-8"):
                raise ValueError(f"refusing to overwrite {name}")
            print(f"unchanged {name}")
        else:
            pending[path] = content
    for path, content in pending.items():
        if not dry:
            path.parent.mkdir(parents=True, exist_ok=True)
            with path.open("x", encoding="utf-8", newline="\n") as stream:
                stream.write(content)
        print("would create" if dry else "created", path.relative_to(ROOT))
    print(f"python {builder} --scratch ../report-scratch --output-dir {report}")
    print(f"python -m pytest {test}")


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("report", type=Path, help="path to report.yaml")
    parser.add_argument("--dry", action="store_true", help="validate and preview only")
    args = parser.parse_args()
    try:
        if not args.report.is_file():
            raise ValueError(f"missing report file {args.report}")
        config = yaml.load(args.report.read_text(encoding="utf-8"), Loader=ReportLoader)
        scaffold(config, args.dry)
    except (OSError, ValueError, RuntimeError, SyntaxError, yaml.YAMLError) as error:
        parser.error(str(error))


if __name__ == "__main__":
    main()
