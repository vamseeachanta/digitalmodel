"""Exercise the enrolment CLI against tracked synthetic tests and real CI readers."""

from pathlib import Path
import subprocess
import tomllib

import pytest
import yaml

from scripts.reusable import enrol_tests as enrol


@pytest.fixture
def repo(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    for path in ("test_auto.py", "test_old.py", "test_new.py", "more/test_case.py"):
        target = Path("tests") / path
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text("def test_case(): pass\n", encoding="utf-8")
    Path("pytest.ini").write_text("[pytest]\ntestpaths = tests\n", encoding="utf-8")
    workflows = Path(".github/workflows")
    workflows.mkdir(parents=True)
    (workflows / "check.yml").write_text(
        "on: [push]\njobs:\n  check:\n    steps:\n      - run: pytest tests/test_auto.py tests/more/\n",
        encoding="utf-8",
    )
    (workflows / "manual.yml").write_text(
        "on: [workflow_dispatch]\njobs:\n  check:\n    steps:\n      - run: pytest tests/\n",
        encoding="utf-8",
    )
    gates = Path(enrol.GATES)
    gates.parent.mkdir()
    gates.write_text(
        """gates:
  tests-one:
    domain: one
    test_roots: ["tests/test_auto.py", "tests/test_old.py"]  # concurrent
    command: "uv run --locked python -m pytest tests/test_auto.py -q -p no:sugar -m 'not slow'"
  tests-two:
    domain: two
    test_roots:
      [
        "tests/test_auto.py",
      ]
    command: "pytest tests/test_auto.py --tb=line"
""",
        encoding="utf-8",
    )
    ledger = Path(enrol.EXCEPTIONS)
    ledger.parent.mkdir(parents=True)
    ledger.write_text(
        """# keep the review
[[unselected]]
issue = 1
reason = "first"
paths = ["tests/test_auto.py", "tests/test_old.py"]

[[unselected]]
issue = 1
reason = "second"
paths = ["tests/more/test_case.py"]

[[divergence]]
gate = "tests-one"
path = "tests/more/"
reason = "other gate"
""",
        encoding="utf-8",
    )
    subprocess.run(["git", "init", "-q"], check=True)
    subprocess.run(["git", "add", "."], check=True)
    subprocess.run(
        [
            "git",
            "-c",
            "user.name=fixture",
            "-c",
            "user.email=fixture@example.invalid",
            "commit",
            "-qm",
            "baseline",
        ],
        check=True,
    )
    return gates, ledger


def apply_twice(operation, target, data, capsys):
    args = [operation, "review.yaml"]
    Path(args[1]).write_text(yaml.safe_dump(data), encoding="utf-8")
    before = target.read_bytes()
    assert enrol.main([*args, "--dry"]) == 0
    assert target.read_bytes() == before
    assert "+++" in capsys.readouterr().out
    assert enrol.main(args) == 0
    result = target.read_bytes()
    assert result != before
    assert enrol.main(args) == 0
    assert target.read_bytes() == result
    return result.decode("utf-8")


def test_domain_repairs_one_side_and_preserves_options(repo, capsys):
    result = apply_twice(
        "domain",
        repo[0],
        {"domain": "one", "paths": ["tests/test_old.py", "tests/test_new.py"]},
        capsys,
    )
    assert "# concurrent" in result
    gate = yaml.safe_load(result)["gates"]["tests-one"]
    assert gate["test_roots"] == [
        "tests/test_auto.py",
        "tests/test_old.py",
        "tests/test_new.py",
    ]
    assert gate["command"] == (
        "uv run --locked python -m pytest tests/test_old.py tests/test_new.py "
        "tests/test_auto.py -q -p no:sugar -m 'not slow'"
    )


def test_multi_domain_mapping(repo, capsys):
    result = apply_twice(
        "domain",
        repo[0],
        {"selectors": {"tests/more/": "tests-two", "tests/test_new.py": "tests-one"}},
        capsys,
    )
    gates = yaml.safe_load(result)["gates"]
    for name, path in [
        ("tests-two", "tests/more/"),
        ("tests-one", "tests/test_new.py"),
    ]:
        assert gates[name]["test_roots"].count(path) == 1
        assert gates[name]["command"].split().count(path) == 1


def test_existing_group_manual_only_and_stale_removal(repo, capsys):
    result = apply_twice(
        "orphans",
        repo[1],
        {
            "unselected": [
                {"issue": 1, "reason": "second", "paths": ["tests/test_new.py"]}
            ]
        },
        capsys,
    )
    assert "# keep the review" in result
    ledger = tomllib.loads(result)
    assert [group["paths"] for group in ledger["unselected"]] == [
        ["tests/test_old.py"],
        ["tests/test_new.py"],
    ]
    assert ledger["divergence"][0]["reason"] == "other gate"


def test_remove_exhausted_group(repo, capsys):
    result = apply_twice(
        "orphans",
        repo[1],
        {
            "unselected": [
                {"issue": 1, "reason": "first", "paths": ["tests/test_new.py"]}
            ]
        },
        capsys,
    )
    assert len(tomllib.loads(result)["unselected"]) == 1


@pytest.mark.parametrize(
    ("operation", "review", "message"),
    [
        ("domain", "domain: one\npaths: [tests/../test_auto.py]", "exact path"),
        ("domain", "domain: one\npaths: [tests/test_missing.py]", "untracked"),
        ("domain", "domain: one\npaths: [tests/test_local.py]", "untracked"),
        ("domain", "domain: one\npaths: [tests/more, tests/more/]", "duplicate"),
        ("domain", "domain: absent\npaths: [tests/more/]", "unknown"),
        ("domain", "domain: one\ndomain: two\npaths: [tests/more/]", "duplicate YAML"),
        ("domain", "domain: one\npaths: [tests/more/]\nwaiver: true", "expected"),
        ("orphans", "unselected: []", "unselected: tests/test_new.py"),
        (
            "orphans",
            "unselected: [{issue: 1, reason: other, paths: [tests/test_new.py]}]",
            "exact existing",
        ),
        (
            "orphans",
            "unselected: [{issue: 1, reason: first, paths: ['tests/*.py']}]",
            "exact path",
        ),
        (
            "orphans",
            "unselected: [{issue: 1, reason: second, paths: [tests/test_old.py]}]",
            "conflicting",
        ),
        ("orphans", "unselected: []\ndivergence: []", "expected"),
    ],
)
def test_bad_review_leaves_both_files_untouched(
    repo, operation, review, message, capsys
):
    before = [file.read_bytes() for file in repo]
    Path("tests/test_local.py").touch()
    Path("review.yaml").write_text(review, encoding="utf-8")
    with pytest.raises(SystemExit) as error:
        enrol.main([operation, "review.yaml"])
    assert error.value.code != 0
    assert message in capsys.readouterr().err
    assert [file.read_bytes() for file in repo] == before


def test_unreviewed_local_addition(repo, capsys):
    ledger = repo[1]
    ledger.write_text(
        ledger.read_text(encoding="utf-8").replace(
            '"tests/test_old.py"', '"tests/test_old.py", "tests/test_new.py"'
        ),
        encoding="utf-8",
    )
    Path("review.yaml").write_text("unselected: []", encoding="utf-8")
    with pytest.raises(SystemExit):
        enrol.main(["orphans", "review.yaml"])
    assert "undeclared exception" in capsys.readouterr().err


def test_incomplete_inventory_cannot_retire_exceptions(repo, capsys):
    Path(".github/workflows/check.yml").write_text("invalid", encoding="utf-8")
    before = repo[1].read_bytes()
    Path("review.yaml").write_text("unselected: []", encoding="utf-8")
    with pytest.raises(SystemExit):
        enrol.main(["orphans", "review.yaml"])
    assert "incomplete CI inventory" in capsys.readouterr().err
    assert repo[1].read_bytes() == before


def test_concurrent_change_is_not_overwritten(tmp_path):
    target = tmp_path / "table"
    target.write_bytes(b"newer")
    with pytest.raises(ValueError, match="changed concurrently"):
        enrol.write_result(target, "old", "proposed", False)
    assert target.read_bytes() == b"newer"


def test_conflicting_gate(repo, capsys):
    Path("review.yaml").write_text(
        "domain: two\npaths: [tests/test_old.py]", encoding="utf-8"
    )
    with pytest.raises(SystemExit):
        enrol.main(["domain", "review.yaml"])
    assert "already belongs to tests-one" in capsys.readouterr().err


def test_ignored_operand_cannot_count_as_enrolment(repo, capsys):
    gate = repo[0]
    before = gate.read_text(encoding="utf-8").replace(
        "pytest tests/test_auto.py -q",
        "pytest tests/test_auto.py --ignore tests/test_new.py -q",
    )
    gate.write_text(before, encoding="utf-8")
    Path("review.yaml").write_text(
        "domain: one\npaths: [tests/test_new.py]", encoding="utf-8"
    )
    with pytest.raises(SystemExit):
        enrol.main(["domain", "review.yaml"])
    assert "pytest excludes" in capsys.readouterr().err
    assert gate.read_text(encoding="utf-8") == before


def test_retire_final_exception(repo, capsys):
    Path(".github/workflows/check.yml").write_text(
        "on: [push]\njobs:\n  check:\n    steps:\n      - run: pytest tests/\n",
        encoding="utf-8",
    )
    result = apply_twice("orphans", repo[1], {"unselected": []}, capsys)
    assert set(tomllib.loads(result)) == {"divergence"}


def test_partially_excluded_directory_is_refused(repo, capsys):
    """Review round 3, point 1: every eligible file under a directory must run."""
    hidden = Path("tests/more/test_hidden.py")
    hidden.write_text("def test_case(): pass\n", encoding="utf-8")
    subprocess.run(["git", "add", str(hidden)], check=True)
    gate = repo[0]
    before = gate.read_text(encoding="utf-8").replace(
        "pytest tests/test_auto.py --tb=line",
        "pytest tests/test_auto.py --tb=line --ignore=tests/more/test_hidden.py",
    )
    gate.write_text(before, encoding="utf-8")
    Path("review.yaml").write_text(
        "domain: two\npaths: [tests/more/]", encoding="utf-8"
    )
    for args in (["--dry"], []):
        with pytest.raises(SystemExit) as error:
            enrol.main(["domain", "review.yaml", *args])
        assert error.value.code != 0
        assert "tests/more/test_hidden.py" in capsys.readouterr().err
        assert gate.read_text(encoding="utf-8") == before


def test_divergence_exception_still_allows_directory(repo, capsys):
    """A validated divergence for the same gate keeps its exclusion allowed."""
    hidden = Path("tests/more/test_hidden.py")
    hidden.write_text("def test_case(): pass\n", encoding="utf-8")
    subprocess.run(["git", "add", str(hidden)], check=True)
    gate = repo[0]
    gate.write_text(
        gate.read_text(encoding="utf-8").replace(
            "pytest tests/test_auto.py --tb=line",
            "pytest tests/test_auto.py --tb=line --ignore=tests/more/test_hidden.py",
        ),
        encoding="utf-8",
    )
    ledger = repo[1]
    ledger.write_text(
        ledger.read_text(encoding="utf-8")
        + '\n[[divergence]]\ngate = "tests-two"\npath = "tests/more/test_hidden.py"\n'
        'reason = "runs in check"\n',
        encoding="utf-8",
    )
    result = apply_twice("domain", gate, {"domain": "two", "paths": ["tests/more/"]}, capsys)
    assert yaml.safe_load(result)["gates"]["tests-two"]["test_roots"][-1] == "tests/more/"


@pytest.mark.parametrize("newline", ["\n", "\r\n"], ids=["lf", "crlf"])
@pytest.mark.parametrize(
    "gap",
    ["", "\n", "\n \t\n  # Separate approval\n\n"],
    ids=["adjacent", "blank", "spaced-comments"],
)
def test_retiring_group_keeps_next_table_comment(repo, capsys, newline, gap):
    """Retiring a group preserves the review notes and spacing of the next table."""
    ledger = repo[1]
    notes = "# This divergence was reviewed separately\n" + gap
    before, header, rest = ledger.read_text(encoding="utf-8").partition("[[divergence]]")
    suffix = notes + header + rest
    ledger.write_text(before + suffix, encoding="utf-8", newline=newline)
    subprocess.run(["git", "add", str(ledger)], check=True)
    result = apply_twice(
        "orphans",
        ledger,
        {"unselected": [{"issue": 1, "reason": "first", "paths": ["tests/test_new.py"]}]},
        capsys,
    )
    assert result.endswith(suffix.replace("\n", newline))
    assert "# keep the review" in result
    assert 'reason = "second"' not in result
