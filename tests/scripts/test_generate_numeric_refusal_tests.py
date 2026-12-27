"""End-to-end checks for the contract-driven pytest generator."""

import subprocess
import sys
from pathlib import Path

import pytest

from scripts.reusable import generate_numeric_refusal_tests as generator

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/numeric_refusal_tests/input_contracts.yml"


def run(source, output, *flags):
    return subprocess.run(
        [sys.executable, generator.__file__, source, "--output", output, *flags],
        capture_output=True,
        text=True,
        check=False,
    )


def test_real_contracts_dry_repeat_and_pytest(tmp_path):
    output = tmp_path / "test_refusals.py"
    dry = run(EXAMPLE, output, "--dry")
    assert dry.returncode == 0, dry.stderr
    assert not output.exists()
    first = run(EXAMPLE, output)
    assert first.returncode == 0, first.stderr
    assert output.read_text(encoding="utf-8") == dry.stdout
    before = output.stat().st_mtime_ns
    assert run(EXAMPLE, output).returncode == 0
    assert output.stat().st_mtime_ns == before
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", str(output)],
        cwd=ROOT,
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, result.stdout + result.stderr
    assert "70 passed" in result.stdout


def test_nullable_boundary_and_independent_mutations(tmp_path, monkeypatch):
    monkeypatch.setattr(generator, "ROOT", tmp_path)
    src = tmp_path / "src"
    src.mkdir()
    # Deliberate bug: bool is a subclass of int, so this accepts boolean limits.
    (src / "sample.py").write_text(
        """
import math

def check(values, *, limit=None):
    assert values[0] == 2 and (values[1] == 3 or limit == 1)
    if not math.isfinite(values[1]) or isinstance(values[1], bool):
        raise TypeError
    if limit is not None and not math.isfinite(limit):
        raise ValueError
    values.clear()
""",
        encoding="utf-8",
    )
    code = generator.generate("""
contracts:
  - callable: sample.check
    args: [[2, 3]]
    kwargs: {limit: 1}
    fields:
      args[0][1]: {raises: TypeError}
      kwargs.limit: {raises: ValueError, optional: true, accept: [null, 0]}
""")
    (src / "test_sample.py").write_text(code, encoding="utf-8")
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", "test_sample.py"],
        cwd=src,
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 1, result.stdout + result.stderr
    assert "2 failed, 12 passed" in result.stdout
    assert "kwargs.limit-True" in result.stdout
    assert "kwargs.limit-False" in result.stdout


@pytest.mark.parametrize(
    ("old", "new", "message"),
    [
        ("kwargs.required_clearance_mm", "kwargs.missing", "missing field"),
        ("kwargs.path_ratings_kw[0]", "kwargs.path_ratings_kw[4]", "missing field"),
        (
            "required_clearance_mm: 12.7",
            "required_clearance_mm: true",
            "numeric example",
        ),
        ("required_clearance_mm: 12.7", "required_clearance_mm: .nan", "finite"),
        ("tool_passage_check\n", "missing_function\n", "missing_function"),
        ("required_clearance_mm: 12.7", "other: 12.7", "required_clearance_mm"),
        ("accept: [0.0, 15.0]", "optional: true", "required_clearance_mm"),
        ("accept: [0.0, 15.0]", "accept: [-1]", "conflicting"),
        ('["12.7", null]', "[-1]", "conflicting"),
        ("raises: ValueError", "raises: Exception", "raises"),
        (
            "raises: ValueError",
            "raises: TypeError\n        raises: ValueError",
            "duplicate",
        ),
        ("raises: ValueError", "raises: !!python/name:os.system", "constructor"),
    ],
)
def test_bad_contract_fails_before_writing(tmp_path, old, new, message):
    source = tmp_path / "input_contracts.yml"
    output = tmp_path / "test_output.py"
    source.write_text(
        EXAMPLE.read_text(encoding="utf-8").replace(old, new, 1), encoding="utf-8"
    )
    result = run(source, output)
    assert result.returncode != 0
    assert message in result.stderr
    assert "Traceback" not in result.stderr
    assert not output.exists()


def test_missing_input_and_unrelated_output(tmp_path):
    output = tmp_path / "test_existing.py"
    assert "missing input" in run(tmp_path / "missing.yml", output).stderr
    output.write_text("# handwritten\n", encoding="utf-8")
    result = run(EXAMPLE, output)
    assert result.returncode != 0
    assert "overwrite" in result.stderr
    assert output.read_text(encoding="utf-8") == "# handwritten\n"
