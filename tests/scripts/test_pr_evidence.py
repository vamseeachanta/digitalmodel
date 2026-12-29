"""Synthetic gate artifacts and disposable Git history for the PR evidence CLI."""

from datetime import datetime, timedelta
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import time

import numpy as np
import pytest

from scripts.ci import fast_gate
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
        dict(
            selection_id="e" * 32,
            selected=selected,
            groups=groups,
            shards=[],
            generated_pages=pages,
        ),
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
        selection_sha256=hashlib.sha256(
            Path("selection.json").read_bytes()
        ).hexdigest(),
        selected_count=3,
        shards=[],
        runs=runs,
        verdict="pass",
        exit_code=0,
        duration_seconds=3.1,
        junit=dict(tests=3, failures=0, errors=0, skipped=2),
    )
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
    for run, name in zip(runs, ("junit.xml", "junit-1.xml")):
        run["junit_sha256"] = hashlib.sha256(Path(name).read_bytes()).hexdigest()
    write(Path("result.json"), result)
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


GATE_RUN = [
    "run",
    "--selection",
    "selection.json",
    "--out",
    "result.json",
    "--junit",
    "junit.xml",
    "--enforce",
    "--timeout",
    "0",
    "--budget-marker",
    "unused",
]


def test_gate_creates_fresh_report_directory(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(fast_gate, "ROOT", tmp_path)
    Path("test_ok.py").write_text("def test_ok(): pass\n", encoding="utf-8")
    write(
        Path("selection.json"),
        dict(selection_id="e" * 32, selected=["test_ok.py"], shards=[]),
    )
    reports = Path("new/reports")
    result = reports / "result.json"
    junit = reports / "junit.xml"
    assert not reports.exists()
    args = [
        "run",
        "--selection",
        "selection.json",
        "--junit",
        str(junit),
        "--out",
        str(result),
        "--timeout",
        "0",
        "--enforce",
    ]
    assert fast_gate.main(args) == 0
    summary = json.loads(result.read_bytes())
    assert summary["verdict"] == "pass"
    assert summary["junit"]["tests"] == 1
    assert (
        summary["runs"][0]["junit_sha256"]
        == hashlib.sha256(junit.read_bytes()).hexdigest()
    )


def test_gate_binds_selection_before_pytest_starts(tmp_path, monkeypatch, capsys):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(fast_gate, "ROOT", tmp_path)
    module = Path("test_modes.py")
    module.write_text(
        """import json
from pathlib import Path
import pytest

def test_fast():
    path = Path("selection.json")
    selection = json.loads(path.read_text(encoding="utf-8"))
    selection["groups"][0]["whole"] = True
    path.write_text(json.dumps(selection), encoding="utf-8")

@pytest.mark.slow
def test_slow():
    assert False
""",
        encoding="utf-8",
    )
    selected = [module.name]
    group = dict(tests=selected, extras=["test"], serial=False)
    write(
        Path("selection.json"),
        dict(selection_id="e" * 32, selected=selected, groups=[group], shards=[]),
    )
    render = ["render_local_gate_evidence", "--reports", "."]
    for expected in (0, 1):
        assert fast_gate.main(GATE_RUN) == expected
        # Give even the stale selection the expected timestamp order.
        os.utime("selection.json", (1, 1))
        capsys.readouterr()
        if expected == 0:
            assert cli.main(render) == 2
            assert "selection digest" in capsys.readouterr().err
        else:
            assert cli.main(render) == 1
            assert (
                "1 passed, 0 skipped, 0 expected failures, 1 failed"
                in capsys.readouterr().out
            )


@pytest.mark.parametrize("changed", ["selection.json", "junit.xml", "result.json"])
def test_copied_reports_require_matching_digests(gate, changed, capsys):
    path = Path(changed)
    timestamp = path.stat().st_mtime_ns
    if changed == "selection.json":
        selection = json.loads(path.read_text(encoding="utf-8"))
        selection["groups"][0]["whole"] = True
        write(path, selection)
    elif changed == "junit.xml":
        path.write_text(
            path.read_text(encoding="utf-8").replace("test_ok", "test_other"),
            encoding="utf-8",
        )
    else:
        result = json.loads(path.read_text(encoding="utf-8"))
        result.pop("selection_sha256", None)
        write(path, result)
    os.utime(path, ns=(timestamp, timestamp))
    assert cli.main(gate) == 2
    captured = capsys.readouterr()
    assert not captured.out
    assert "digest" in captured.err


@pytest.mark.parametrize("invalid", ["missing ID", None, np.nan, []])
def test_selection_without_identity_is_refused(gate, capsys, invalid):
    path = Path("selection.json")
    selection = json.loads(path.read_bytes())
    selection.pop("selection_id")
    write(path, selection if invalid == "missing ID" else invalid)
    os.utime(path, (1, 1))
    summary = Path("result.json")
    result = json.loads(summary.read_bytes())
    result["selection_sha256"] = hashlib.sha256(path.read_bytes()).hexdigest()
    write(summary, result)
    assert cli.main(gate) == 2
    assert not capsys.readouterr().out


@pytest.mark.parametrize("scenario", ["copied", "rerun", "missing XML"])
def test_interruption_cannot_reuse_pass(tmp_path, monkeypatch, capsys, scenario):
    monkeypatch.chdir(tmp_path)
    monkeypatch.delenv("GITHUB_OUTPUT", raising=False)
    git("init", "-q")
    git("commit", "-qm", "Base", "--allow-empty")
    module = Path("test_repeat.py")
    owners = {"shards": {"fixture": {"tests": [module.name]}}}
    monkeypatch.setattr(fast_gate, "read_owners", lambda *_: (owners, True))
    select = ["select", "--base", "HEAD^", "--head", "HEAD", "--out", "selection.json"]
    render = ["render_local_gate_evidence", "--reports", "."]
    module.write_text("def test_repeat(): assert 5 == 5\n", encoding="utf-8")
    git("add", module.name)
    git("commit", "-qm", "Passing")
    assert fast_gate.main(select) == 0
    with monkeypatch.context() as patch:
        patch.setattr(fast_gate, "ROOT", tmp_path)
        assert fast_gate.main(GATE_RUN) == 0
    assert cli.main(render) == 0
    module.write_text("def test_repeat(): assert 5 == 6\n", encoding="utf-8")
    git("commit", "-qam", "Failing")
    if scenario == "copied":
        assert fast_gate.main(select) == 0
        Path("copy").mkdir()
        for i, name in enumerate(("selection.json", "junit.xml", "result.json")):
            dest = shutil.copyfile(name, Path("copy") / name)
            os.utime(dest, (i + 1, i + 1))
        render[-1] = "copy"
    elif scenario == "rerun":

        def interrupt(*args, **kwargs):
            raise KeyboardInterrupt

        monkeypatch.setattr(fast_gate.subprocess, "run", interrupt)
        with pytest.raises(KeyboardInterrupt):
            fast_gate.main(GATE_RUN)
    else:
        monkeypatch.setattr(
            fast_gate.subprocess,
            "run",
            lambda *a, **kw: subprocess.CompletedProcess(a, 0),
        )
        fast_gate.main(GATE_RUN)
    capsys.readouterr()
    assert cli.main(render) == 2
    assert not capsys.readouterr().out


def test_duration_domain():
    assert cli.duration({"duration_seconds": np.int32(0)}) == 0
    for invalid in (
        True,
        np.bool_(False),
        np.ma.masked,
        np.ma.array(1, mask=True),
        np.nan,
        np.inf,
        None,
        timedelta(seconds=1),
        datetime(2026, 1, 1),
        np.timedelta64(1, "s"),
        np.datetime64("2026-01-01"),
        1j,
        "1 s",
        -1,
    ):
        with pytest.raises((TypeError, ValueError)):
            cli.duration({"duration_seconds": invalid})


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
    if fault in ("wrong case", "empty"):
        # Keep the digest valid so these still exercise the XML checks.
        result["runs"][1]["junit_sha256"] = hashlib.sha256(
            path.read_bytes()
        ).hexdigest()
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
    return subprocess.run(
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
        text=True,
    ).stdout.splitlines()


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
            "data.json": {
                "/count": ["1", "2"],
                "blobs": git("rev-parse", "HEAD^:data.json", "HEAD:data.json"),
            },
            "data.yml": {
                "doc0/counts/[0]": ["1", "2"],
                "blobs": git("rev-parse", "HEAD^:data.yml", "HEAD:data.yml"),
            },
            "data.csv": {
                "row 1 col 2": ["1", "2"],
                "blobs": git("rev-parse", "HEAD^:data.csv", "HEAD:data.csv"),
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
            "blobs": git("rev-parse", "HEAD^:data.json", "HEAD:data.json"),
        }
    }


def test_csv_review_is_bound_to_unchanged_header(trailer, capsys):
    for header in ("bar,A,B", "bar,B,A"):
        for pressure in (10, 15):
            Path("data.csv").write_text(
                f"{header}\nlimit,{pressure},20\n", encoding="utf-8"
            )
            git("commit", "-qam", "Equipment limits")
        delta = cli.numeric_delta("HEAD^", "HEAD")
        assert delta["data.csv"]["row 2 col 2"] == ["10", "15"]
        if header == "bar,A,B":
            write(
                Path("numeric-changes.json"),
                {
                    "approved": True,
                    "declaration": "Numbers-changed: Raise A from 10 to 15 bar",
                    "changes": delta,
                },
            )
            assert cli.main(trailer) == 0
            capsys.readouterr()
        else:
            assert cli.main(trailer) == 2
            assert not capsys.readouterr().out


def test_csv_review_is_bound_to_rows(trailer, capsys):
    Path("data.csv").write_text("id,bar\nA,10\nB,20\n", encoding="utf-8")
    git("commit", "-qam", "Fixture base")
    Path("data.csv").write_text("id,bar\nA,15\nB,20\n", encoding="utf-8")
    git("commit", "-qam", "Reviewed change")
    reviewed = cli.numeric_delta("HEAD^", "HEAD")
    assert reviewed == {
        "data.csv": {
            "row 2 col 2": ["10", "15"],
            "blobs": git("rev-parse", "HEAD^:data.csv", "HEAD:data.csv"),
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
    "path,location", [("data.json", "/[0]/bar"), ("data.yml", "doc0/[0]/bar")]
)
def test_structured_review_is_bound_to_equipment(trailer, path, location, capsys):
    for pressure in (10, 15):
        write(Path(path), [{"id": "A", "bar": pressure}, {"id": "B", "bar": 20}])
        git("commit", "-qam", "Equipment readings")
    reviewed = cli.numeric_delta("HEAD^", "HEAD")
    record = {
        "approved": True,
        "declaration": "Numbers-changed: Raise A from 10 to 15 bar",
        "changes": reviewed,
    }
    write(Path("numeric-changes.json"), record)
    assert cli.main(trailer) == 0
    capsys.readouterr()
    write(Path(path), [{"id": "B", "bar": 15}, {"id": "A", "bar": 20}])
    git("commit", "-q", "--amend", "-am", "Swapped equipment")
    swapped = cli.numeric_delta("HEAD^", "HEAD")
    assert reviewed[path][location] == swapped[path][location] == ["10", "15"]
    assert cli.main(trailer) == 2
    captured = capsys.readouterr()
    assert not captured.out
    assert "renewed review" in captured.err


def test_removed_csv_column_records_each_value(trailer):
    Path("data.csv").write_text("id,bar\nA,10\nB,20\n", encoding="utf-8")
    git("commit", "-qam", "Both readings")
    Path("data.csv").write_text("id\nA\nB\n", encoding="utf-8")
    git("commit", "-qam", "Missing readings")
    delta = cli.numeric_delta("HEAD^", "HEAD")["data.csv"]
    assert delta["row 2 col 2"] == ["10", None]
    assert delta["row 3 col 2"] == ["20", None]


def test_added_and_deleted_documents_have_one_blob(trailer):
    Path("new.yml").write_text("bar: 10\n", encoding="utf-8")
    git("add", "new.yml")
    git("commit", "-qm", "Add reading")
    [oid] = git("rev-parse", "HEAD:new.yml")
    added = cli.numeric_delta("HEAD^", "HEAD")["new.yml"]
    removed = cli.numeric_delta("HEAD", "HEAD^")["new.yml"]
    assert added == {"doc0/bar": [None, "10"], "blobs": [None, oid]}
    assert removed == {"doc0/bar": ["10", None], "blobs": [oid, None]}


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
