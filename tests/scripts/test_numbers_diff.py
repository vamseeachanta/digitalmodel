"""Exercise the CLI against two local commits with synthetic calculations."""

import json
from pathlib import Path
import subprocess
import sys

import pytest

SCRIPT = Path(__file__).resolve().parents[2] / "scripts/reusable/numbers_diff.py"
FUNCTION = "digitalmodel.sample:calculate"


@pytest.fixture
def repo(tmp_path):
    def git(*args):
        subprocess.run(["git", *args], cwd=tmp_path, check=True, capture_output=True)

    git("init", "-q")
    package = tmp_path / "src/digitalmodel"
    package.mkdir(parents=True)
    (package / "__init__.py").touch()
    (tmp_path / "pyproject.toml").touch()
    source = package / "sample.py"
    for side in ("old", "new"):
        source.write_text(
            "def calculate(old, new):\n"
            "    print('diagnostic')\n"
            f"    return {side}\n"
            "def broken():\n"
            "    return float('nan')\n",
            encoding="utf-8",
        )
        git("add", ".")
        git("-c", "user.name=test", "-c", "user.email=test@example.invalid", "commit", "-qm", side)
    source.write_text("raise RuntimeError('dirty checkout')\n", encoding="utf-8")
    return tmp_path


def case(old, new, name="example", **kwargs):
    return dict(id=name, function=FUNCTION, inputs=dict(old=old, new=new), **kwargs)


def run(repo, cases, *args, base="HEAD^"):
    path = repo / "cases.yaml"
    text = cases if isinstance(cases, str) else json.dumps({"cases": cases})
    path.write_text(text, encoding="utf-8")
    return subprocess.run(
        [sys.executable, SCRIPT, base, "HEAD", path, *args],
        cwd=repo,
        capture_output=True,
        text=True,
        timeout=30,
    )


def test_replay_and_repeat(repo):
    records = [
        case(100, 101, "golden", expected=999, safe_direction="higher"),
        case(-200, -199, safe_direction="lower"),
        case(42, 42, "fixed"),
    ]
    first = run(repo, records)
    assert first.returncode == 0, first.stderr
    assert first.stdout == run(repo, records).stdout
    assert FUNCTION in first.stdout and "golden" in first.stdout
    assert '"old":100' in first.stdout and "101" in first.stdout
    assert "+1%" in first.stdout and "+0.5%" in first.stdout
    assert "safe" in first.stdout.split() and "unsafe" in first.stdout.split()
    assert all(word not in first.stdout for word in ("fixed", "999", "diagnostic"))
    assert "dirty checkout" in (repo / "src/digitalmodel/sample.py").read_text(encoding="utf-8")


def test_all_outputs_and_zero(repo):
    records = [
        case({"a": 2, "b": 0}, {"a": 1, "b": 1}, outputs={"one": "a", "two": "b"}),
        case(100, 100.01, "small"),
        case(0, 0, "unchanged"),
    ]
    result = run(repo, records)
    assert result.returncode == 1, result.stderr
    for token in ("-50%", "undefined", "one", "two", "small", "+0.01%", "unknown"):
        assert token in result.stdout
    assert "unchanged" not in result.stdout


def test_selection_and_precision(repo):
    records = [case(10**18, 101 * 10**16 + 1), case(1, 1, "fixed")]
    assert run(repo, records, "--case", "example").returncode == 1
    equal = run(repo, records, "--case", "fixed")
    assert equal.returncode == 0 and "0 changed" in equal.stdout
    assert run(repo, records, "--case", "missing").returncode == 2


@pytest.mark.parametrize(
    "records, message",
    [
        ([], "cases"),
        ([case(1, 2)] * 2, "duplicate"),
        ("cases: []\ncases: []", "duplicate"),
        ([{"id": "bad", "function": FUNCTION}], "inputs"),
        ([case(1, 2, safe_direction="guess")], "safe_direction"),
        ([{"id": "bad", "function": "os:system", "inputs": {}}], "digitalmodel"),
        ([case(1, 2, output="__class__")], "output"),
        ([case(1, 2, ouput="typo")], "ouput"),
        ([case(1, True)], "number"),
        ([{"id": "bad", "function": "digitalmodel.sample:broken", "inputs": {}}], "finite"),
        (
            "cases: [{id: bad, function: 'digitalmodel.sample:calculate', inputs: {old: .inf, new: 1}}]",
            "JSON",
        ),
    ],
)
def test_no_partial_result(repo, records, message):
    result = run(repo, records)
    assert result.returncode == 2
    assert message in result.stderr and not result.stdout


def test_raw_json_and_per_output_directions(repo):
    path = repo / "cases.json"
    path.write_text(
        """{"cases":[{"id":"loads","function":"digitalmodel.sample:calculate",
        "kwargs":{"old":{"value":1e2,"b":10},"new":{"value":99,"b":11}},
        "outputs":{"a":"value","b":"b"},"safe_direction":{"a":"lower","b":"lower"}}]}""",
        encoding="utf-8",
    )
    result = subprocess.run(
        [sys.executable, SCRIPT, "HEAD^", "HEAD", path],
        cwd=repo,
        capture_output=True,
        text=True,
        timeout=30,
    )
    assert result.returncode == 1, result.stderr
    _, first, second, summary = result.stdout.splitlines()
    assert "-1%" in first and "safe" in first.split()
    assert "+10%" in second and "unsafe" in second.split()
    assert "1 outside" in summary


def test_missing_result_in_second_commit(repo):
    records = [case(2, 3), case({"field": 1}, {}, "missing", output="field")]
    result = run(repo, records)
    assert result.returncode == 2 and not result.stdout
    assert "missing" in result.stderr and "field" in result.stderr


def test_bad_revision_and_dry(repo):
    records = [case(1, 2)]
    result = run(repo, records, base="missing-commit")
    assert result.returncode == 2 and "missing-commit" in result.stderr
    dry = run(repo, records, "--dry")
    assert dry.returncode == 0 and "example" in dry.stdout and "%" not in dry.stdout
