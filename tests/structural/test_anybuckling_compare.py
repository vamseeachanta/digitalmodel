"""Exercise the comparison protocol without installing or running ANYbuckling."""

import json
import math
import subprocess
import sys
import venv
from pathlib import Path

import pytest

from scripts.validation import anybuckling_compare as screen

RECORD = json.loads(screen.FIXTURE.read_text(encoding="utf-8"))
CASE = RECORD["inputs"]
ADAPTER = screen.ORACLE
EXPECTED = 100 * 1.15 / 355
REPLY = {
    "case_id": "unstiffened-longitudinal-01",
    "version": "0.1.3",
    "units": "dimensionless",
    "utilization": EXPECTED,
}
VALID = json.dumps(REPLY)
DUPLICATE = '{"utilization": 1,' + VALID[1:]


@pytest.fixture(scope="module")
def interpreter(tmp_path_factory):
    # A real, empty interpreter under a path that would break a shell command.
    root = tmp_path_factory.mktemp("external & python")
    builder = venv.EnvBuilder()
    builder.create(root)
    return Path(builder.ensure_directories(root).env_exe)


@pytest.fixture
def child(tmp_path, monkeypatch):
    script = tmp_path / "fake.py"
    monkeypatch.setattr(screen, "ORACLE", script)
    return script


def test_isolated_comparison(interpreter, child, monkeypatch):
    for key in ("GIT_DIR", "GIT_WORK_TREE", "PYTHONPATH", "PYTHONHOME"):
        monkeypatch.setenv(key, "must not reach the child")
    child.write_text(
        f"""
import importlib.metadata, os, runpy, sys
from unittest.mock import Mock
assert sys.flags.isolated
assert not any(k.startswith(("GIT_", "PYTHON")) for k in os.environ)
assert os.getcwd() != {str(Path.cwd())!r}
importlib.metadata.version = dict(ANYbuckling="0.1.3", numpy="1.26.4", scipy="1.13.1").get
sys.modules["anybuckling"] = fake = Mock()
plate = fake.FlatStru.return_value
plate.get_buckling_results.return_value = {{"Plate": {{"Plate buckling": {EXPECTED!r}}}}}
runpy.run_path({str(ADAPTER)!r}, run_name="__main__")
fake.FlatStru.assert_called_once_with("Flat plate, unstiffened")
plate.set_plate_geometry.assert_called_once_with(spacing=600, thickness=20, span=1000)
plate.set_material.assert_called_once_with(
    mat_yield=355, emodule=210000, material_factor=1.15, poisson=0.3)
plate.set_stresses.assert_called_once_with(
    sigma_x1=100, sigma_x2=100, sigma_y1=0, sigma_y2=0, tau_xy=0, pressure=0)
plate.set_buckling_parameters.assert_called_once_with(
    calculation_method="DNV-RP-C201 - prescriptive", buckling_acceptance="ultimate")
""",
        encoding="utf-8",
    )
    result = screen.compare(interpreter, CASE)
    assert screen.REL_TOL == RECORD["relative_tolerance"] == 1e-9
    assert RECORD["observed"] == pytest.approx(result, rel=1e-9)
    assert result["resistance_mpa"] == pytest.approx(355 / 1.15)
    for key in ("hand", "digitalmodel", "anybuckling"):
        assert result[key] == pytest.approx(EXPECTED, rel=1e-9)


@pytest.mark.parametrize(
    "change",
    [
        {"case_id": "shell"},
        {"thickness_mm": 5},
        {"sigma_x2_mpa": 99},
        {"pressure_mpa": False},
        {"tau_xy_mpa": "0"},
        {"extra": 0},
        {"width_mm": math.nan},
        {"poisson": math.inf},
    ],
)
def test_reject_unsupported_inputs_before_launch(tmp_path, change):
    with pytest.raises(ValueError, match="case"):
        screen.compare(tmp_path / "absent", CASE | change)


@pytest.mark.parametrize(
    "change",
    [
        {"case_id": "other"},
        {"version": "0.1.4"},
        {"units": "MPa"},
        {"extra": 1},
        *({"utilization": v} for v in (True, None, "0.32", math.inf, math.nan, -1)),
    ],
)
def test_reject_wrong_metadata_or_value(interpreter, child, change):
    child.write_text(f"print({json.dumps(REPLY | change)!r})", encoding="utf-8")
    with pytest.raises(ValueError, match="result"):
        screen.compare(interpreter, CASE)


@pytest.mark.parametrize("output", ["", "!", "[]", "{}", "null", VALID * 2, DUPLICATE])
def test_reject_invalid_json_protocol(interpreter, child, output):
    child.write_text(f"print({output!r})", encoding="utf-8")
    with pytest.raises(ValueError):
        screen.compare(interpreter, CASE)


def test_disagreement_is_reported(interpreter, child):
    wrong = json.dumps(REPLY | {"utilization": 0.33})
    child.write_text(f"print({wrong!r})", encoding="utf-8")
    with pytest.raises(ValueError, match=r"disagree.*0\.33"):
        screen.compare(interpreter, CASE)


def test_nonzero_exit_discards_stdout(interpreter, child):
    child.write_text(f"print({VALID!r})\nraise SystemExit(2)", encoding="utf-8")
    with pytest.raises(subprocess.CalledProcessError):
        screen.compare(interpreter, CASE)


def test_timeout(interpreter, child, monkeypatch):
    assert screen.TIMEOUT == 30
    monkeypatch.setattr(screen, "TIMEOUT", 0.1)
    child.write_text("import time\ntime.sleep(5)", encoding="utf-8")
    with pytest.raises(subprocess.TimeoutExpired):
        screen.compare(interpreter, CASE)


def test_require_separate_interpreter(tmp_path):
    with pytest.raises(ValueError, match="separate"):
        screen.compare(Path(sys.executable), CASE)
    with pytest.raises(FileNotFoundError):
        screen.compare(tmp_path / "absent", CASE)


def test_imports_do_not_load_or_start_the_oracle():
    audit = """
import sys
def check(event, args):
    if event == 'import' and args[0].startswith(('anybuckling', 'anystruct')):
        raise AssertionError(args[0])
    if event == 'subprocess.Popen' and 'anybuckling' in str(args[1]):
        raise AssertionError(args[1])
sys.addaudithook(check)
import digitalmodel.infrastructure.calculations.plate_buckling
import digitalmodel.structural.structural_analysis.buckling
import scripts.validation.anybuckling_compare
"""
    subprocess.run([sys.executable, "-c", audit], check=True, cwd=screen.ROOT)
