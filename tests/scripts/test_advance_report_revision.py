"""Exercise the CLI on a disposable module report built with the repository kit."""

import json
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

from scripts.reusable import advance_report_revision as tool

SCRIPT = Path("scripts/reusable/advance_report_revision.py")
BUILDER = Path("scripts/reports/build_example_module_report.py")
BUNDLE = Path("docs/reports/modules/example")
REQUEST = (
    "slug: example\ndate: 2026-12-26\nchange: 'Check \"layers\" <limit> & load.'\n"
)

# A synthetic report uses the real builder interface and manifest writer.
SOURCE = """\
import module_report_kit as kit

CHANGES = [{"revision": "A", "date": "2026-12-25", "change": "Initial α."},]
SPEC = kit.ReportSpec(
    slug="example", title="Example", subtitle="", package="", reviewed_revision="",
    builder="scripts/reports/build_example_module_report.py",
    report_test="test_example.py", sources=[], changes=CHANGES, readme_intro="",
)

def build(scratch, output_dir):
    kit.check_scratch(scratch)
    kit.build(SPEC, {}, [""] * 10, output_dir)

kit.main(build, __doc__)
"""


def run(root, *args):
    return subprocess.run(
        [sys.executable, "-B", SCRIPT, "revision.yaml", *args],
        cwd=root,
        capture_output=True,
        text=True,
        encoding="utf-8",
    )


@pytest.fixture
def report(tmp_path, request):
    for name in (
        SCRIPT,
        "scripts/reports/module_report_kit.py",
        "docs/api/_assets/brand.css",
        "docs/api/cfd/turbulent-flat-plate-verification.html",
    ):
        target = tmp_path / name
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(tool.ROOT / name, target)
    (tmp_path / "test_example.py").touch()
    source = SOURCE
    if getattr(request, "param", None) == "inline":
        rows = [
            {"revision": letter, "date": "2026-12-25", "change": f"Entry {letter}"}
            for letter in "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
        ]
        source = source.replace(
            next(line for line in SOURCE.splitlines() if line.startswith("CHANGES =")),
            "",
        )
        source = source.replace("changes=CHANGES", f"changes={rows!r}")
    (tmp_path / BUILDER).write_text(source, encoding="utf-8")
    (tmp_path / "revision.yaml").write_text(REQUEST, encoding="utf-8")
    subprocess.run(
        [
            sys.executable,
            "-B",
            BUILDER,
            "--scratch",
            tmp_path.parent / "scratch",
            "--output-dir",
            BUNDLE,
        ],
        cwd=tmp_path,
        check=True,
    )
    return tmp_path


def snapshot(root):
    return {p: p.read_bytes() for p in root.rglob("*") if p.is_file()}


def test_preview_advance_and_repeat(report):
    before = snapshot(report)
    preview = run(report, "--dry")
    assert preview.returncode == 0, preview.stderr
    assert json.loads(preview.stdout)["status"] == "planned"
    assert snapshot(report) == before

    result = run(report)
    assert result.returncode == 0, result.stderr
    check = json.loads(result.stdout)
    assert check["status"] == "advanced"
    assert check["revision"] == check["checked_revision"] == "B"
    assert check["earlier_rows_preserved"] == 1
    history = report / BUNDLE / "changes.json"
    assert json.loads(history.read_bytes()) == [
        *json.loads(before[history]),
        {
            "revision": "B",
            "date": "2026-12-26",
            "change": 'Check "layers" <limit> & load.',
        },
    ]
    after = snapshot(report)
    again = run(report)
    assert again.returncode == 0, again.stderr
    assert json.loads(again.stdout)["status"] == "unchanged"
    assert snapshot(report) == after


@pytest.mark.parametrize("old,new", [("Z", "AA"), ("AZ", "BA"), ("ZZ", "AAA")])
def test_carry(old, new):
    assert tool.successor(old) == new


@pytest.mark.parametrize(
    "text",
    [
        REQUEST.replace("example", "../escape"),
        REQUEST.replace("12-26", "02-30"),
        REQUEST.replace("12-26", "12-24"),
        REQUEST + "slug: duplicate\n",
        REQUEST.split("change:")[0],
        REQUEST.split("change:")[0] + "change: null\n",
    ],
)
def test_bad_input_leaves_files_alone(report, text):
    (report / "revision.yaml").write_text(text, encoding="utf-8")
    before = snapshot(report)
    result = run(report)
    assert result.returncode and "error:" in result.stderr
    assert snapshot(report) == before


@pytest.mark.parametrize(
    "fault, message",
    [
        ("raise ValueError('failed build')", "failed build"),
        ("SPEC.changes.pop(0)", "changes.json"),
        ("kit.render = lambda *args: ''", "HTML revision table"),
    ],
)
def test_reject_failed_or_inconsistent_build(report, fault, message):
    builder = report / BUILDER
    builder.write_text(
        SOURCE.replace("    kit.build", f"    {fault}\n    kit.build"), encoding="utf-8"
    )
    before = snapshot(report)
    result = run(report)
    assert result.returncode and message in result.stderr
    assert snapshot(report) == before


def test_refuse_stale_history(report):
    (report / BUNDLE / "changes.json").write_text("[]", encoding="utf-8")
    before = snapshot(report)
    result = run(report)
    assert result.returncode and "changes.json" in result.stderr
    assert snapshot(report) == before


@pytest.mark.parametrize("report", ["inline"], indirect=True)
def test_inline_report_spec_z_to_aa(report):
    history = report / BUNDLE / "changes.json"
    earlier = json.loads(history.read_bytes())
    result = run(report)
    assert result.returncode == 0, result.stderr
    rows = json.loads(history.read_bytes())
    assert rows[:-1] == earlier
    assert rows[-1]["revision"] == "AA"
    assert json.loads(result.stdout)["earlier_rows_preserved"] == 26


def test_repeat_checks_digests(report):
    assert run(report).returncode == 0
    (report / BUNDLE / "results.json").write_text("null", encoding="utf-8")
    result = run(report)
    assert result.returncode and "manifest" in result.stderr
