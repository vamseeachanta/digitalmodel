"""module_report.py lists, rebuilds and checks the scripts/reports module-report builders."""

import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TOOL = ROOT / "scripts/reusable/module_report.py"
SLUG = "field_development_water_production"


def run(*args):
    return subprocess.run([sys.executable, "-B", str(TOOL), *args], cwd=ROOT,
                          capture_output=True, text=True, timeout=300)


def test_record_finds_the_tool():
    out = subprocess.run([sys.executable, str(ROOT / "scripts/reusable/find_script.py"), "--json",
                          "rebuild module report"], cwd=ROOT, capture_output=True, text=True, check=True)
    rows = json.loads(out.stdout)
    assert rows[0]["path"] == "scripts/reusable/module_report.py"


def test_list_names_every_builder_once():
    builders = sorted(ROOT.glob("scripts/reports/build_*_module_report.py"))
    rows = json.loads(run("--list", "--json").stdout)
    slugs = [row["slug"] for row in rows]
    assert len(slugs) == len(set(slugs)) == len(builders)
    row = next(row for row in rows if row["slug"] == SLUG)
    assert row["builder"] == f"scripts/reports/build_{SLUG}_module_report.py"
    assert row["output_dir_option"] is True


def test_check_passes_on_the_committed_report():
    result = run(SLUG, "--check")
    assert result.returncode == 0, result.stderr
    assert "matches" in result.stdout


def test_check_fails_when_a_committed_file_differs(tmp_path):
    report = ROOT / "docs/reports/modules" / SLUG / "README.md"
    original = report.read_bytes()
    try:
        report.write_bytes(original + b"\n")
        result = run(SLUG, "--check")
    finally:
        report.write_bytes(original)
    assert result.returncode == 1
    assert "README.md" in result.stdout


def test_unknown_slug_is_refused():
    result = run("no_such_report", "--check")
    assert result.returncode == 2
    assert "no builder" in result.stderr
