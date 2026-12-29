"""Shadow report of tests testmon selects beside the fast gate (#8761)."""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/ci/testmon_shadow.py"
WORKFLOW = ROOT / ".github/workflows/testmon-shadow.yml"

COLLECTED = """\
tests/a/test_x.py::test_one
tests/a/test_x.py::test_case[a::b]
tests/b/test_y.py::test_two
tests/c/test_z.py::TestK::test_three

3/9 tests collected (6 deselected) in 0.21s
"""


@pytest.fixture(scope="module")
def shadow():
    spec = importlib.util.spec_from_file_location("testmon_shadow", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_reads_only_node_ids_from_quiet_collection(shadow):
    assert shadow.collected_nodes(COLLECTED) == [
        "tests/a/test_x.py::test_one", "tests/a/test_x.py::test_case[a::b]",
        "tests/b/test_y.py::test_two", "tests/c/test_z.py::TestK::test_three"]
    assert shadow.collected_nodes("no tests ran in 0.01s\n") == []


def test_reports_tests_testmon_selects_outside_the_gate(shadow):
    selection = {"selected": ["tests/a/test_x.py"], "workflow_nodes": ["tests/c/test_z.py::TestK::test_three"]}
    report = shadow.shadow_diff(selection, shadow.collected_nodes(COLLECTED))
    assert report["testmon_only"] == ["tests/b/test_y.py::test_two"]
    assert report["testmon_only_files"] == ["tests/b/test_y.py"]
    assert (report["testmon_selected"], report["gate_files"]) == (4, 1)


def test_empty_testmon_selection_reports_nothing(shadow):
    report = shadow.shadow_diff({"selected": ["tests/a/test_x.py"]}, [])
    assert report["testmon_only"] == [] and report["testmon_selected"] == 0


@pytest.mark.parametrize("selection", [{}, {"selected": "tests/a.py"}, {"selected": [None]},
                                       {"selected": [], "workflow_nodes": [True]}, []])
def test_malformed_selection_is_refused(shadow, selection):
    with pytest.raises(ValueError):
        shadow.shadow_diff(selection, [])


def test_cli_writes_the_report_and_leaves_the_selection_alone(shadow, tmp_path):
    selection = tmp_path / "selection.json"
    selection.write_text(json.dumps({"selected": ["tests/a/test_x.py"]}), encoding="utf-8")
    before = selection.read_bytes()
    collected = tmp_path / "collected.txt"
    collected.write_text(COLLECTED, encoding="utf-8")
    out = tmp_path / "out" / "shadow.json"
    assert shadow.main(["--selection", str(selection), "--testmon", str(collected), "--out", str(out)]) == 0
    assert selection.read_bytes() == before
    assert json.loads(out.read_text(encoding="utf-8"))["testmon_only_files"] == [
        "tests/b/test_y.py", "tests/c/test_z.py"]


def test_cli_refuses_a_malformed_selection(shadow, tmp_path, capsys):
    selection = tmp_path / "selection.json"
    selection.write_text("{}", encoding="utf-8")
    collected = tmp_path / "collected.txt"
    collected.write_text("", encoding="utf-8")
    assert shadow.main(["--selection", str(selection), "--testmon", str(collected),
                        "--out", str(tmp_path / "o.json")]) == 2
    assert "selected" in capsys.readouterr().err


def test_nightly_job_records_and_uploads_the_testmon_database():
    workflow = yaml.safe_load(WORKFLOW.read_text(encoding="utf-8"))
    triggers = workflow[True]
    assert set(triggers) == {"schedule", "workflow_dispatch"}
    steps = workflow["jobs"]["testmon-nightly"]["steps"]
    run = next(s["run"] for s in steps if "make testmon-check" in s.get("run", ""))
    assert "TESTMON_WORKERS=auto" in run and "--continue-on-collection-errors" in run
    upload = next(s for s in steps if str(s.get("uses", "")).startswith("actions/upload-artifact@"))
    assert upload["with"]["path"] == ".testmondata" and upload["with"]["if-no-files-found"] == "error"
    assert upload["with"]["include-hidden-files"] is True
    makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
    assert "TESTMON_WORKERS ?= logical" in makefile and "-n $(TESTMON_WORKERS)" in makefile


def test_cli_refuses_collection_counts_without_ids(shadow, tmp_path):
    selection = tmp_path / "selection.json"
    selection.write_text('{"selected":[]}', encoding="utf-8")
    collected = tmp_path / "collected.txt"
    collected.write_text("tests/scripts/test_testmon_shadow.py: 11\n", encoding="utf-8")
    out = tmp_path / "shadow.json"
    assert shadow.main(["--selection", str(selection), "--testmon", str(collected),
                        "--out", str(out)]) == 2
    assert not out.exists()


@pytest.mark.parametrize("source", ["selection.json", "collected.txt"])
@pytest.mark.parametrize("alias", ["direct", "hardlink"])
def test_cli_preserves_both_inputs(shadow, tmp_path, source, alias):
    selection = tmp_path / "selection.json"
    selection.write_text('{"selected":[]}', encoding="utf-8")
    collected = tmp_path / "collected.txt"
    collected.write_text(COLLECTED, encoding="utf-8")
    out = tmp_path / source
    if alias == "hardlink":
        out = tmp_path / "alias"
        out.hardlink_to(tmp_path / source)
    before = out.read_bytes()
    assert shadow.main(["--selection", str(selection), "--testmon", str(collected),
                        "--out", str(out)]) == 2
    assert out.read_bytes() == before
