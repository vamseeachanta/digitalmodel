"""The fast gate selects tests/well_access for well_access source and report changes (#9673).

Before the fix, a change under ``src/digitalmodel/well_access/`` or
``docs/reports/modules/well_access/`` selected none of ``tests/well_access``:
no domain command ran the folder, and no import points from the report to it.
"""

from pathlib import Path
import sys
import tomllib

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts" / "ci"))

import detect_touched_domains as detector  # noqa: E402
import fast_gate  # noqa: E402

FOLDER = "tests/well_access/"
WELL_ACCESS_TESTS = sorted(
    path.relative_to(ROOT).as_posix() for path in (ROOT / FOLDER).glob("test_*.py"))


def test_folder_holds_tests():
    assert len(WELL_ACCESS_TESTS) >= 6


@pytest.mark.parametrize("change", [
    "src/digitalmodel/well_access/router.py",
    "src/digitalmodel/well_access/docs/notes.md",
    "docs/reports/modules/well_access/README.md",
    "docs/reports/modules/well_access/manifest.json",
])
def test_well_access_change_selects_the_whole_folder(change):
    assert sorted(fast_gate.folder_tests([change])) == WELL_ACCESS_TESTS


@pytest.mark.parametrize("change", [
    "src/digitalmodel/well/drilling/hydraulics.py",
    "docs/reports/modules/well/README.md",
    "tests/well_access/test_well_access.py",
    "README.md",
])
def test_other_change_selects_no_folder(change):
    assert fast_gate.folder_tests([change]) == set()


def test_new_test_file_in_the_folder_is_selected(tmp_path):
    folder = tmp_path / FOLDER
    folder.mkdir(parents=True)
    (folder / "test_new.py").write_text("def test_x():\n    pass\n", encoding="utf-8")
    (folder / "helpers.py").write_text("", encoding="utf-8")
    selected = fast_gate.folder_tests(["docs/reports/modules/well_access/index.html"], root=tmp_path)
    assert selected == {"tests/well_access/test_new.py"}


def test_report_folder_routes_to_the_domain_that_runs_the_tests():
    domains = detector.parse_domains(ROOT / "tests/DOMAINS.md")
    names = [d.name for d in detector.touched_domains(["docs/reports/modules/well_access/README.md"], domains)]
    assert names == ["marine-ops-other"]


def test_marine_ops_other_gate_runs_the_folder():
    gates = yaml.safe_load((ROOT / ".claude/quality-gates.yaml").read_text(encoding="utf-8"))

    def find(node):
        if isinstance(node, dict):
            if "tests-marine-ops-other" in node:
                return node["tests-marine-ops-other"]
            for value in node.values():
                hit = find(value)
                if hit:
                    return hit
        return None

    gate = find(gates)
    assert FOLDER in gate["test_roots"]
    assert f" {FOLDER} " in gate["command"]


def test_folder_is_no_longer_an_orphan_exception():
    exceptions = tomllib.loads((ROOT / "scripts/ci/orphan_exceptions.toml").read_text(encoding="utf-8"))
    paths = {path for entry in exceptions["unselected"] for path in entry["paths"]}
    assert not {path for path in paths if path.startswith(FOLDER)}
