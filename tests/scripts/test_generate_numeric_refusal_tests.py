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


def test_reject_scientific_probability_exposes_false_pass(tmp_path):
    source = EXAMPLE.read_text(encoding="utf-8").replace(
        "[-1, 1.5, null]", """[-1, 1.5, null, 1e-3, '1e-3', "0o5"]"""
    )
    output = tmp_path / "test_probability.py"
    output.write_text(generator.generate(source), encoding="utf-8")
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", str(output)],
        cwd=ROOT,
        capture_output=True,
        text=True,
        check=False,
    )
    # The function accepts 0.001, but refuses both quoted strings.
    assert result.returncode == 1, result.stdout + result.stderr
    assert "1 failed, 72 passed" in result.stdout
    assert "args[1][1]-reject-0.001" in result.stdout


def test_scientific_decimals_in_examples_and_boundaries():
    source = EXAMPLE.read_text(encoding="utf-8")
    scientific = (
        source.replace("design_it_load_kw: 1350.0", "design_it_load_kw: +1.35E3")
        .replace("accept: [0.0, 15.0]", "accept: [-0e0, .15e+2]")
        .replace("[-1.0]", "[-1.e0]")
    )
    assert generator.generate(scientific) == generator.generate(
        source.replace("accept: [0.0, 15.0]", "accept: [-0.0, 15.0]")
    )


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
        ("accept: [0.0, 15.0]", "accept: [-1.0]", "conflicting"),
        ('["12.7", null]', "[-1.0]", "conflicting"),
        ("raises: ValueError", "raises: Exception", "raises"),
        (
            "raises: ValueError",
            "raises: TypeError\n        raises: ValueError",
            "duplicate",
        ),
        ("raises: ValueError", "raises: !!python/name:os.system", "constructor"),
        # YAML 1.1 would pass these as 45000, 750, 744, 1350, 1350 and 1.0 kW.
        ("design_it_load_kw: 1350.0", "design_it_load_kw: 12:30:00", "ambiguous"),
        ("design_it_load_kw: 1350.0", "design_it_load_kw: 12:30", "ambiguous"),
        ("design_it_load_kw: 1350.0", "design_it_load_kw: 01350", "ambiguous"),
        ("design_it_load_kw: 1350.0", "design_it_load_kw: 1_350", "ambiguous"),
        ("design_it_load_kw: 1350.0", "design_it_load_kw: 0x546", "ambiguous"),
        ("accept: [1]", "accept: [1:00]", "ambiguous"),
        ("[-1, 1.5, null]", "[0o5]", "ambiguous"),
        ("[-1, 1.5, null]", "[08]", "ambiguous"),
        ("n_plus_k: 1", "n_plus_k: !!int 0o1", "ambiguous"),
        ("topology: N+1", "topology: on", "ambiguous"),
        ("[-1, 1.5, null]", "[0o5]", "ambiguous"),
        ("[-1, 1.5, null]", "[08]", "ambiguous"),
        ("[-1, 1.5, null]", "[01e2]", "ambiguous"),
        ("[-1, 1.5, null]", "[1_0e-3]", "ambiguous"),
        ("[-1, 1.5, null]", "[08:05]", "ambiguous"),
        ("[-1, 1.5, null]", "[1e309]", "finite"),
        ("[-1, 1.5, null]", "[1e-400]", "underflow"),
        ("[-1, 1.5, null]", "[1e-3, 0.001]", "conflicting"),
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


def test_scientific_rejection_exercises_numeric_probability(tmp_path):
    source = EXAMPLE.read_text().replace("[-1, 1.5, null]", "[-1, 1.5, null, 1e-3]")
    code = generator.generate(source)
    assert code == generator.generate(source.replace("1e-3", "0.001"))
    output = tmp_path / "test_probability.py"
    output.write_text(code)
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", str(output), "-k", "reject-0.001"],
        capture_output=True, text=True,
    )
    # Probability 0.001 is valid, so a contract requiring refusal must fail.
    assert result.returncode == 1 and "DID NOT RAISE" in result.stdout


@pytest.mark.parametrize(("accepted", "rejected"), [("5e-1", "+.5"), ("-5e-1", "-.5")])
def test_signed_decimal_conflicts_with_equivalent_probability(accepted, rejected):
    source = EXAMPLE.read_text(encoding="utf-8").replace(
        "accept: [0, 1]", f"accept: [0, 1, {accepted}]"
    ).replace("[-1, 1.5, null]", f"[{rejected}]")
    with pytest.raises(ValueError, match=r"conflicting or automatic value at args\[1\]\[1\]"):
        generator.generate(source)

    quoted = source.replace(rejected, repr(rejected))
    assert f"{rejected!r}, ValueError" in generator.generate(quoted)


@pytest.mark.parametrize(
    "rejected", ["+.000_001", "-.000_001", "+.1_0e-5", "-.1_0E+3", ".1_0e3"]
)
def test_underscored_leading_dot_rejection_requires_quotes(rejected):
    source = EXAMPLE.read_text(encoding="utf-8").replace(
        "accept: [0, 1]", "accept: [0, 1, 1e-6]"
    ).replace("[-1, 1.5, null]", f"[{rejected}]")
    with pytest.raises(ValueError, match="ambiguous float"):
        generator.generate(source)

    quoted = source.replace(rejected, repr(rejected))
    assert f"{rejected!r}, ValueError" in generator.generate(quoted)


def test_quoted_numbers_stay_text():
    source = EXAMPLE.read_text().replace("[-1, 1.5, null]", "['1e-3', '0o5']")
    code = generator.generate(source)
    assert "'1e-3', ValueError" in code
    assert "'0o5', ValueError" in code


def test_missing_input_and_unrelated_output(tmp_path):
    output = tmp_path / "test_existing.py"
    assert "missing input" in run(tmp_path / "missing.yml", output).stderr
    output.write_text("# handwritten\n", encoding="utf-8")
    result = run(EXAMPLE, output)
    assert result.returncode != 0
    assert "overwrite" in result.stderr
    assert output.read_text(encoding="utf-8") == "# handwritten\n"


def test_float_boundary_equal_to_integer_example_is_tested(tmp_path, monkeypatch):
    """4.0 == 4, but a whole-number argument may refuse 4.0; both are cases."""
    monkeypatch.setattr(generator, "ROOT", tmp_path)
    src = tmp_path / "src"
    src.mkdir()
    (src / "whole.py").write_text(
        """
import math

def count(n, offset):
    if type(n) is not int or n < 0:
        raise ValueError
    if not math.isfinite(offset) or isinstance(offset, bool):
        raise ValueError
    return math.copysign(1.0, offset)
""",
        encoding="utf-8",
    )
    code = generator.generate("""
contracts:
  - callable: whole.count
    args: [4, 0.0]
    fields:
      args[0]: {raises: ValueError, accept: [4.0, 4, 0]}
      args[1]: {raises: ValueError, accept: [-0.0]}
""")
    assert "id='args[0]-accept-4.0'" in code
    assert "id='args[0]-accept-4'" not in code
    assert "id='args[1]-accept--0.0'" in code
    # A float rejection beside an integer example is a distinct value, not a conflict.
    generator.generate("""
contracts:
  - callable: whole.count
    args: [4, 0.0]
    fields:
      args[0]: {raises: ValueError, reject: {ValueError: [4.0, 2.5]}}
""")
    (src / "test_whole.py").write_text(code, encoding="utf-8")
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", "-p", "no:randomly", "test_whole.py"],
        cwd=src,
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 1, result.stdout + result.stderr
    assert "1 failed, 13 passed" in result.stdout
    assert "args[0]-accept-4.0" in result.stdout
