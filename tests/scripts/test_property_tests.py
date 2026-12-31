"""Exercise the CLI and the checks it writes without changing project functions."""

import json
import runpy
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from scripts.reusable import property_tests

ROOT = Path(__file__).resolve().parents[2]
CLI = ROOT / "scripts/reusable/property_tests.py"
EXAMPLES = ROOT / "examples/property_tests"
COLUMN = EXAMPLES / "column.json"


def run_cli(record, output, *flags):
    return subprocess.run(
        [sys.executable, str(CLI), str(record), str(output), *flags],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )


def test_preview_write_and_repeat(tmp_path):
    output = tmp_path / "test_column.py"
    preview = run_cli(COLUMN, output, "--dry")
    assert preview.returncode == 0, preview.stderr
    assert not output.exists()
    first = run_cli(COLUMN, output)
    assert first.returncode == 0, first.stderr
    assert output.read_bytes() == preview.stdout.encode()
    stamp = output.stat().st_mtime_ns
    repeat = run_cli(COLUMN, output)
    assert repeat.returncode == 0, repeat.stderr
    assert output.stat().st_mtime_ns == stamp

    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", output.name],
        cwd=tmp_path,
        capture_output=True,
        text=True,
    )
    assert result.returncode == 0, result.stdout + result.stderr
    assert "13 passed" in result.stdout


@pytest.mark.parametrize(
    "change, error",
    [
        ({"vary": "x); pass"}, "identifier"),
        ({"fixed": {}}, "density"),
        ({"function": "os.remove"}, "local module"),
        ({"function": "digitalmodel.hydrostatics.fluid_column.typo"}, "top-level"),
        ({"samples": [0, 1, 2]}, "magnitude"),
        ({"samples": [-1, 2, 3]}, "domain"),
        ({"samples": [1, 2, float("inf")]}, "finite"),
        ({"array": "false"}, "true or false"),
        ({"monotonic": "yes"}, "monotonic"),
        ({"symmetry": "even"}, "real domain"),
        ({"scale": {"input": 1, "output": 1}}, "distinct"),
        ({"scale": {"input": 1e308, "output": 1}}, "finite"),
        ({"scale": {"input": 2}}, "output"),
        ({"rtol": 1}, "rtol"),
        ({"symetry": "odd"}, "unknown fields"),
    ],
)
def test_invalid_record(change, error, monkeypatch):
    monkeypatch.chdir(ROOT)
    record = json.loads(COLUMN.read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match=error):
        property_tests.render(record | change)


def test_cli_errors_preserve_files(tmp_path):
    output = tmp_path / "test_existing.py"
    record = tmp_path / "record.json"
    missing = run_cli(record, output)
    assert missing.returncode and "missing record" in missing.stderr
    record.write_text('{"domain": "real", "domain": "positive"}', encoding="utf-8")
    bad = run_cli(record, output)
    assert bad.returncode and "duplicate key" in bad.stderr
    assert not output.exists()
    output.write_text("# existing", encoding="utf-8")
    conflict = run_cli(COLUMN, output)
    assert conflict.returncode and "overwrite" in conflict.stderr
    assert output.read_text(encoding="utf-8") == "# existing"
    unsafe = tmp_path / "conftest.py"
    assert run_cli(COLUMN, unsafe).returncode
    assert not unsafe.exists()


def test_generated_checks_detect_faults(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    module = tmp_path / "synthetic_target.py"
    module.write_text(
        "raise RuntimeError()\ndef evaluate(x): return x\n", encoding="utf-8"
    )
    record = {
        "function": "synthetic_target.evaluate",
        "vary": "x",
        "fixed": {},
        "samples": [1e-8, 1, 1e8],
        "domain": "real",
        "symmetry": "odd",
        "array": True,
        "rtol": 0,
        "scale": {"input": 2, "output": 2},
    }
    source = property_tests.render(record)
    assert "test_monotonic" not in source
    output = tmp_path / "test_generated.py"
    output.write_text(source, encoding="utf-8")
    target = SimpleNamespace(evaluate=lambda x: x)
    monkeypatch.setitem(sys.modules, "synthetic_target", target)
    checks = runpy.run_path(str(output))
    checks["test_symmetry"](1)
    checks["test_unit_scaling"]()
    checks["test_array_agrees_with_scalars"]()

    target.evaluate = lambda x: 1
    faulty = runpy.run_path(str(output))
    with pytest.raises(AssertionError):
        faulty["test_unit_scaling"]()
    with pytest.raises(AssertionError):
        faulty["test_array_agrees_with_scalars"]()
    with pytest.raises(AssertionError):
        faulty["test_symmetry"](1)


def test_strict_domain_refuses_zero_and_wrong_sign(monkeypatch):
    monkeypatch.chdir(ROOT)
    record = json.loads(COLUMN.read_text(encoding="utf-8"))
    record.update(domain="negative", samples=[-1e-9, -1, -1e6], array=False)
    source = property_tests.render(record)
    assert "POINTS = [-1000000.0, -1.0, -1e-09]" in source
    assert "[np.nan, np.inf, -np.inf, 0.0, 1.0]" in source
    assert "test_array_agrees" not in source


MASKED_TARGETS = {
    # Reviewer reproduction: array result masked at x=1, scalars unmasked.
    "partial array": lambda x: np.ma.masked_where(x == 1, x) if np.ndim(x) else x,
    "full array": lambda x: np.ma.masked_array(x, mask=True) if np.ndim(x) else x,
    "masked scalar": lambda x: np.ma.masked if x == 1 else x,
    "unmasked numpy.ma": lambda x: np.ma.masked_array(x),
}


@pytest.mark.parametrize("kind", MASKED_TARGETS)
def test_generated_checks_refuse_masked_results(kind, tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "masked_target.py").write_text(
        "def evaluate(x): return x\n", encoding="utf-8"
    )
    record = {
        "function": "masked_target.evaluate",
        "vary": "x",
        "fixed": {},
        "samples": [0.1, 1, 10],
        "domain": "real",
        "monotonic": "increasing",
        "array": True,
        "rtol": 0,
    }
    output = tmp_path / "test_masked.py"
    output.write_text(property_tests.render(record), encoding="utf-8")

    def evaluate(x):
        if not np.isfinite(x).all():
            raise ValueError
        return MASKED_TARGETS[kind](x)

    monkeypatch.setitem(
        sys.modules, "masked_target", SimpleNamespace(evaluate=evaluate)
    )
    checks = runpy.run_path(str(output))
    if kind == "full array" or kind == "partial array":
        checks["test_limits"](1.0)  # scalar calls are unmasked
    else:
        with pytest.raises(AssertionError):
            checks["test_limits"](1.0)
    with pytest.raises(AssertionError):
        checks["test_array_agrees_with_scalars"]()


def test_odd_symmetry_rejects_nonzero_origin(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "demo.py").write_text(
        "import numpy as np\n"
        "def evaluate(x):\n"
        "    if not np.isfinite(x).all():\n"
        "        raise ValueError\n"
        "    return np.where(x >= 0, 1.0, -1.0)\n",
        encoding="utf-8",
    )
    record = {
        "function": "demo.evaluate",
        "vary": "x",
        "fixed": {},
        "samples": [0.1, 1, 10],
        "domain": "real",
        "symmetry": "odd",
        "monotonic": "nondecreasing",
        "scale": {"input": 2, "output": 1},
        "array": True,
        "rtol": 0,
    }
    output = tmp_path / "test_demo.py"
    output.write_text(property_tests.render(record), encoding="utf-8")
    result = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", output.name],
        capture_output=True, text=True,
    )
    assert result.returncode == 1, result.stdout + result.stderr
    assert "FAILED test_demo.py::test_symmetry" in result.stdout
