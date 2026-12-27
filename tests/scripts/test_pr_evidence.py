"""Synthetic gate artifacts and disposable Git history for the PR evidence CLI."""

import json
import os
from pathlib import Path
import subprocess
import time

import pytest

from scripts.reusable import pr_evidence as cli


def write(path, data):
    path.write_text(json.dumps(data), encoding="utf-8")


@pytest.fixture
def gate(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    selected = [
        "tests/test_a.py",
        "tests/test_b.py::test_skip",
        "tests/test_b.py::test_expected",
    ]
    groups = [
        {"tests": tests, "extras": ["test"], "serial": False}
        for tests in (selected[:1], selected[1:])
    ]
    pages = ["report.html"]
    write(
        Path("selection.json"),
        dict(selected=selected, groups=groups, shards=[], generated_pages=pages),
    )
    runs = [
        dict(
            extras=["test"],
            serial=False,
            selected_count=n,
            exit_code=0,
            duration_seconds=1,
        )
        for n in (1, 2, 1)
    ]
    runs[-1]["pages"] = pages
    result = dict(
        selected_count=3,
        shards=[],
        runs=runs,
        verdict="pass",
        exit_code=0,
        duration_seconds=3.1,
        junit=dict(tests=3, failures=0, errors=0, skipped=2),
    )
    write(Path("result.json"), result)
    Path("junit.xml").write_text(
        '<testsuite tests="1" failures="0" errors="0" skipped="0">'
        '<testcase classname="tests.test_a" name="test_ok"/></testsuite>',
        encoding="utf-8",
    )
    Path("junit-1.xml").write_text(
        '<testsuites><testsuite tests="2" failures="0" errors="0" skipped="2">'
        '<testcase classname="tests.test_b" name="test_skip"><skipped type="pytest.skip"/></testcase>'
        '<testcase classname="tests.test_b" name="test_expected"><skipped type="pytest.xfail"/></testcase>'
        "</testsuite></testsuites>",
        encoding="utf-8",
    )
    # fast_gate run writes the JUnit files after reading the selection, then the result.
    now = time.time()
    for age, names in (
        (30, ["selection.json"]),
        (20, ["junit.xml", "junit-1.xml"]),
        (10, ["result.json"]),
    ):
        for name in names:
            os.utime(name, (now - age, now - age))
    return ["render_local_gate_evidence", "--reports", "."]


@pytest.mark.parametrize("newer", ["selection.json", "junit-1.xml"])
def test_reports_from_an_earlier_selection_are_refused(gate, newer, capsys):
    # A new selection (such as one with ``whole`` set) whose run stopped early
    # leaves the earlier reports in place; their counts still agree.
    path = Path(newer)
    path.write_bytes(path.read_bytes())
    assert cli.main(gate) == 2
    assert "predate the selection" in capsys.readouterr().err


def test_gate_counts_files_once_and_splits_skips(gate, capsys):
    assert cli.main(gate) == 0
    output = capsys.readouterr().out
    assert "**PASS** over 2 selected test files in 3.1 s" in output
    assert "1 passed, 1 skipped, 1 expected failure, 0 failed, 0 errors" in output
    assert cli.main(gate) == 0
    assert capsys.readouterr().out == output


@pytest.mark.parametrize(
    "fault",
    ["missing", "stale", "wrong case", "total", "verdict", "exit", "elapsed", "empty"],
)
def test_incomplete_evidence_writes_nothing(gate, fault, capsys):
    path = Path("junit-1.xml")
    summary = Path("result.json")
    result = json.loads(summary.read_text(encoding="utf-8"))
    if fault == "missing":
        path.unlink()
    elif fault == "stale":
        Path("junit-2.xml").write_bytes(path.read_bytes())
    elif fault == "wrong case":
        path.write_text(
            path.read_text(encoding="utf-8").replace("test_b", "test_c"),
            encoding="utf-8",
        )
    elif fault == "total":
        result["junit"]["skipped"] = 1
    elif fault == "verdict":
        result["verdict"] = "fail"
    elif fault == "exit":
        result["runs"][0]["exit_code"] = 5
    elif fault == "elapsed":
        result["duration_seconds"] = -1
    elif fault == "empty":
        path.write_bytes(b"")
    write(summary, result)
    assert cli.main([*gate, "--output", "evidence.md"]) == 2
    assert not Path("evidence.md").exists()
    assert "incomplete or inconsistent" in capsys.readouterr().err


def test_failed_gate_reports_failure(gate, capsys):
    summary = Path("result.json")
    result = json.loads(summary.read_text(encoding="utf-8"))
    result["verdict"] = "fail"
    result["exit_code"] = result["runs"][-1]["exit_code"] = 1
    write(summary, result)
    assert cli.main(gate) == 1
    assert "**FAIL**" in capsys.readouterr().out


LINE = "Numbers-changed: Update fixture counts"


def git(*args):
    subprocess.run(
        [
            "git",
            "-c",
            "user.name=fixture",
            "-c",
            "user.email=fixture@example.invalid",
            *args,
        ],
        check=True,
        capture_output=True,
    )


@pytest.fixture
def trailer(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    git("init", "-q")
    for value in ("1", "2"):
        Path("data.json").write_text(
            '{"count":' + value + ',"note":"sample"}', encoding="utf-8"
        )
        Path("data.yml").write_text(f"counts: [{value}]\n", encoding="utf-8")
        Path("data.csv").write_text(f"count,{value}\n", encoding="utf-8")
        git("add", "data.json", "data.yml", "data.csv")
        git("commit", "-qm", "Fixture")
    record = {
        "approved": True,
        "declaration": LINE,
        "changes": {
            "data.json": {"/count": ["1", "2"]},
            "data.yml": {"doc0/counts/[0]": ["1", "2"]},
            "data.csv": {
                "row 1 col 2": ["1", "2"],
                "row 1": [["count", "1"], ["count", "2"]],
            },
        },
    }
    write(Path("numeric-changes.json"), record)
    Path("message").write_text("Merge fixture\n", encoding="utf-8")
    return [
        "preserve_numeric_change_trailer",
        "--base",
        "HEAD^",
        "--review",
        "numeric-changes.json",
        "--message",
        "message",
    ]


def test_trailer_dry_and_repeat(trailer, capsys):
    output = Path("proposal")
    args = [*trailer, "--output", str(output)]
    assert cli.main([*args, "--dry"]) == 0
    expected = f"Merge fixture\n\n{LINE}\n"
    assert capsys.readouterr().out == expected
    assert not output.exists()
    assert cli.main(args) == 0
    assert output.read_text(encoding="utf-8") == expected
    assert cli.main([*trailer[:-1], str(output)]) == 0
    assert capsys.readouterr().out == expected


@pytest.mark.parametrize(
    "fault",
    [
        "unapproved",
        "partial",
        "extra",
        "old",
        "new",
        "empty",
        "waiver",
        "injection",
        "conflict",
        "duplicate",
        "bad ref",
    ],
)
def test_review_is_mandatory_and_exact(trailer, fault, capsys):
    path = Path("numeric-changes.json")
    record = json.loads(path.read_text(encoding="utf-8"))
    if fault == "unapproved":
        record["approved"] = 1
    elif fault == "partial":
        del record["changes"]["data.csv"]
    elif fault == "extra":
        record["changes"]["extra.csv"] = {}
    elif fault in ("old", "new"):
        record["changes"]["data.json"]["/count"][int(fault == "new")] = "3"
    elif fault == "empty":
        record["changes"] = {}
        trailer[2] = "HEAD"
    elif fault == "waiver":
        record["waiver"] = True
    elif fault == "injection":
        record["declaration"] += "\nOther: injected"
    elif fault == "conflict":
        Path("message").write_text(
            "Merge\n\nNumbers-changed: Other\n", encoding="utf-8"
        )
    elif fault == "bad ref":
        trailer[1:3] = ["--base=--help"]
    write(path, record)
    if fault == "duplicate":
        path.write_text('{"approved":false,' + json.dumps(record)[1:], encoding="utf-8")
    assert cli.main(trailer) == 2
    captured = capsys.readouterr()
    assert not captured.out
    assert "renewed review" in captured.err


def test_precision_and_embedded_multiplicity(trailer):
    Path("data.json").write_text(
        '{"count":2.00000000000000001,"note":"3 m, 3 m"}', encoding="utf-8"
    )
    git("commit", "-qam", "Fixture correction")
    assert cli.numeric_delta("HEAD^", "HEAD") == {
        "data.json": {
            "/count": ["2", "2.00000000000000001"],
            "/note": [None, ["3", "3"]],
        }
    }


def test_csv_review_is_bound_to_rows(trailer, capsys):
    Path("data.csv").write_text("id,bar\nA,10\nB,20\n", encoding="utf-8")
    git("commit", "-qam", "Fixture base")
    Path("data.csv").write_text("id,bar\nA,15\nB,20\n", encoding="utf-8")
    git("commit", "-qam", "Reviewed change")
    reviewed = cli.numeric_delta("HEAD^", "HEAD")
    assert reviewed == {
        "data.csv": {
            "row 2 col 2": ["10", "15"],
            "row 2": [["A", "10"], ["A", "15"]],
        }
    }
    record = {
        "approved": True,
        "declaration": "Numbers-changed: Raise A from 10 to 15 bar",
        "changes": reviewed,
    }
    write(Path("numeric-changes.json"), record)
    assert cli.main(trailer) == 0
    capsys.readouterr()
    # Same positional delta (row 2 col 2: 10 -> 15), but A rises to 20 and B falls to 15.
    Path("data.csv").write_text("id,bar\nB,15\nA,20\n", encoding="utf-8")
    git("commit", "-q", "--amend", "-am", "Swapped rows")
    assert cli.numeric_delta("HEAD^", "HEAD")["data.csv"]["row 2 col 2"] == ["10", "15"]
    assert cli.main(trailer) == 2
    captured = capsys.readouterr()
    assert not captured.out
    assert "renewed review" in captured.err


@pytest.mark.parametrize(
    "key, embedded",
    [("pressure [10]", ["10"]), ("[20]", ["20"]), ("<1", ["1"]), ("a/b~3", ["3"])],
)
def test_escaped_keys_keep_their_numbers(trailer, key, embedded):
    Path("data.json").write_text(json.dumps({key: "x"}), encoding="utf-8")
    git("commit", "-qam", "Key")
    delta = cli.numeric_delta("HEAD^", "HEAD")["data.json"]
    added = {k: v for k, v in delta.items() if k.startswith("/<key ")}
    assert list(added.values()) == [[None, embedded]]
