"""Exercise the generated tests through pytest, including both report interfaces."""

import json
from pathlib import Path
import shutil
import subprocess
import sys

import pytest

from scripts.reusable import generate_report_oracle_tests as generator

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = Path("scripts/reusable/generate_report_oracle_tests.py")
EXAMPLES = ROOT / "examples/report_oracles"


def run(root, *args):
    return subprocess.run(
        [sys.executable, *args],
        cwd=root,
        capture_output=True,
        encoding="utf-8",
        timeout=55,
    )


def test_real_reports(tmp_path):
    tests = []
    for case in ("hp_modu", "storage_tank"):
        output = tmp_path / f"test_{case}.py"
        args = (SCRIPT, EXAMPLES / case / "oracle.yaml", "--output", output)
        preview = run(ROOT, *args, "--dry")
        assert preview.returncode == 0, preview.stderr
        assert not output.exists()
        first = run(ROOT, *args)
        assert first.returncode == 0, first.stderr
        assert output.read_bytes() == preview.stdout.encode()
        timestamp = output.stat().st_mtime_ns
        second = run(ROOT, *args)
        assert second.returncode == 0, second.stderr
        assert output.stat().st_mtime_ns == timestamp
        assert output.read_bytes() == preview.stdout.encode()
        tests.append(output)
    result = run(ROOT, "-m", "pytest", "-q", "-p", "no:cacheprovider", *tests)
    assert result.returncode == 0, result.stdout + result.stderr
    assert "6 passed" in result.stdout


@pytest.fixture
def sample(tmp_path):
    (tmp_path / SCRIPT.parent).mkdir(parents=True)
    shutil.copyfile(ROOT / SCRIPT, tmp_path / SCRIPT)
    builder = tmp_path / "scripts/reports/build_demo.py"
    builder.parent.mkdir()
    builder.write_text(
        "from pathlib import Path\n"
        "def calculate(scratch: Path):\n"
        "    assert scratch.is_dir()\n"
        '    return {"rows": [100.5, True]}\n',
        encoding="utf-8",
    )
    (tmp_path / "results.json").write_text('{"rows": [100, true]}', encoding="utf-8")
    oracle = tmp_path / "oracle.yaml"
    oracle.write_text(
        """builder: scripts/reports/build_demo.py
results: results.json
checks:
  - {path: [rows, 0], expected: 100, rel: 0.01, multiply: 1.02}
  - {path: [rows, 1], expected: true, replace: 1}
""",
        encoding="utf-8",
    )
    return oracle


def test_independent_checks_and_negative_control_baseline(sample):
    root = sample.parent
    output = root / "test_demo.py"
    generated = run(root, SCRIPT, sample, "--output", output)
    assert generated.returncode == 0, generated.stderr
    args = ("-m", "pytest", "-q", output)
    result = run(root, *args)
    assert result.returncode == 0 and "6 passed" in result.stdout, result.stdout

    # Break different leaves in the two sources after generation.
    (root / "results.json").write_text('{"rows": [100, 1]}', encoding="utf-8")
    (root / "scripts/reports/build_demo.py").write_text(
        'def calculate(scratch):\n    return {"rows": [110, True]}\n', encoding="utf-8"
    )
    failed = run(root, *args)
    assert failed.returncode == 1, failed.stdout
    assert "3 failed, 3 passed" in failed.stdout
    for name in ("test_committed", "test_replay", "test_negative_control"):
        assert f"FAILED test_demo.py::{name}" in failed.stdout


@pytest.mark.parametrize(
    ("old", "new", "error"),
    [
        ("rows, 0", "rows, -1", "invalid result path"),
        ("rows, 0", "rows, false", "invalid result path"),
        ("rows, 0", "missing, 0", "invalid result path"),
        ("expected: 100,", "", "expected"),
        ("expected: 100", "expected: .nan", "finite"),
        ("rel: 0.01", "rel: -1", "nonnegative"),
        ("rel: 0.01", "rel: true", "finite"),
        ("rel: 0.01", "abs: .inf", "finite"),
        ("rel: 0.01", "rel: 0, rel: 1", "duplicate"),
        ("multiply: 1.02", "multiply: 1.001", "within tolerance"),
        ("multiply: 1.02", "replace: null, multiply: 2", "exactly one"),
        ("replace: 1", "replace:", "missing replace"),
        ("replace: 1", "replace: !!python/name:builtins.print ''", "constructor"),
        ("results.json", "../results.json", "unsafe"),
        ("results.json", "absent.json", "missing"),
        ("build_demo.py", "build_demo.py; echo", "repository path"),
        ("build_demo.py", "build_absent.py", "missing"),
    ],
)
def test_bad_input_never_writes(sample, old, new, error):
    sample.write_text(
        sample.read_text(encoding="utf-8").replace(old, new), encoding="utf-8"
    )
    output = sample.parent / "test_demo.py"
    result = run(sample.parent, SCRIPT, sample, "--output", output)
    assert result.returncode != 0 and error in result.stderr, result.stderr
    assert not output.exists()


def test_refuses_to_overwrite_existing_test_or_follow_links(sample):
    existing = sample.parent / "test_existing.py"
    existing.write_text("# keep\n", encoding="utf-8")
    link = sample.parent / "test_link.py"
    link.symlink_to(existing)
    for output in (existing, link):
        result = run(sample.parent, SCRIPT, sample, "--output", output)
        assert result.returncode != 0
    assert existing.read_text(encoding="utf-8") == "# keep\n"


def test_absolute_and_linked_results_are_rejected(sample, monkeypatch):
    monkeypatch.setattr(generator, "ROOT", sample.parent)
    results = sample.parent / "results.json"
    (sample.parent / "link.json").symlink_to(results)
    for path in (str(results), "link.json"):
        with pytest.raises(ValueError, match="unsafe"):
            generator.committed(path)


@pytest.mark.parametrize("value", ["NaN", "1e999", '1, "rows": 2'])
def test_ambiguous_or_nonfinite_results(sample, monkeypatch, value):
    monkeypatch.setattr(generator, "ROOT", sample.parent)
    (sample.parent / "results.json").write_text(
        '{"rows": ' + value + "}", encoding="utf-8"
    )
    with pytest.raises(ValueError, match="duplicate|non-finite"):
        generator.generate(sample)


def test_generation_only_inspects_the_builder(sample, monkeypatch):
    monkeypatch.setattr(generator, "ROOT", sample.parent)
    builder = sample.parent / "scripts/reports/build_demo.py"
    builder.write_text("raise RuntimeError\ndef calculate(): pass\n", encoding="utf-8")
    assert "return calculate()" in generator.generate(sample)
    builder.write_text("def calculate(unknown): pass\n", encoding="utf-8")
    with pytest.raises(ValueError, match="calculate"):
        generator.generate(sample)


def test_metadata_example_and_missing_input(tmp_path):
    metadata = json.loads(
        (ROOT / SCRIPT.with_suffix(".json")).read_text(encoding="utf-8")
    )
    assert metadata["example"] in run(ROOT, SCRIPT, "--help").stdout
    output = tmp_path / "test_missing.py"
    result = run(ROOT, SCRIPT, tmp_path / "missing.yaml", "--output", output)
    assert result.returncode != 0 and "missing oracle" in result.stderr
    assert not output.exists()
