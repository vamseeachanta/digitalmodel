"""CALM buoy validation scripts import the real package and never pass unchecked levels.

PRO-32. No licensed solver is used: OrcFxAPI is absent in CI, so level 2 is
either skipped by option or reported as not available.
"""

from __future__ import annotations

import ast
import importlib.util
from pathlib import Path
import subprocess
import sys

import pytest

from digitalmodel.solvers.orcaflex.modular_input_validation import (
    ModularInputValidator,
    ValidationStatus,
)
from digitalmodel.solvers.orcaflex.modular_input_validation.models import (
    Level1Result,
    Level2Result,
    Level3Result,
    OrcaFlexAvailability,
    ValidationResult,
)

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
CANONICAL = "digitalmodel.solvers.orcaflex.modular_input_validation"
MODEL = "General: {StageDuration: [10, 100]}\n"


def load(name: str):
    spec = importlib.util.spec_from_file_location(f"pro32_{name}", SCRIPTS / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def model_file(tmp_path: Path, name: str = "calm_buoy_base.yml") -> Path:
    path = tmp_path / name
    path.write_text(MODEL, encoding="utf-8")
    return path


def common_args(tmp_path: Path) -> list[str]:
    return ["--reports-dir", str(tmp_path / "reports"), "--data-dir", str(tmp_path / "data")]


def judged(tmp_path, level_2_status, level_3_status=ValidationStatus.PASS):
    """A real ValidationResult judged by the real orchestrator precedence."""
    result = ValidationResult(
        file_path=tmp_path / "m.yml",
        level_1=Level1Result(yaml_valid=True, file_exists=True, includes_resolved=True,
                             status=ValidationStatus.PASS),
        level_2=None if level_2_status is None else Level2Result(
            orcaflex_available=OrcaFlexAvailability.YES, status=level_2_status),
        level_3=Level3Result(status=level_3_status, parameters_validated=2),
    )
    validator = ModularInputValidator.__new__(ModularInputValidator)
    validator.config = None
    result.overall_status = validator._determine_overall_status(result)
    return result


@pytest.mark.parametrize(
    "name", ["run_validation", "validate_calm_buoy_files", "generate_calm_buoy_project"]
)
def test_scripts_import_the_canonical_validation_package(name):
    tree = ast.parse((SCRIPTS / f"{name}.py").read_text(encoding="utf-8"))
    modules = {
        node.module for node in ast.walk(tree)
        if isinstance(node, ast.ImportFrom) and node.module
        and node.module.startswith("digitalmodel")
    }
    assert "digitalmodel.orcaflex.modular_input_validation" not in modules
    if name != "run_validation":
        assert CANONICAL in modules


@pytest.mark.parametrize("name", ["run_validation", "validate_calm_buoy_files"])
def test_scripts_run_from_a_clean_interpreter_without_an_installed_package(name, tmp_path):
    """The sys.path line must point at the repository src folder."""
    env = {"PATH": "/usr/bin:/bin", "PYTHONNOUSERSITE": "1"}
    probe = (
        "import sys, runpy; sys.argv = [sys.argv[0], '--help'];"
        f"runpy.run_path({str(SCRIPTS / (name + '.py'))!r}, run_name='__main__')"
    )
    completed = subprocess.run(
        [sys.executable, "-S", "-c", probe], cwd=tmp_path, env=env,
        capture_output=True, text=True,
    )
    # -S drops site-packages, so only an import of src via sys.path reaches the
    # package; a missing third-party dependency is not what this test is about.
    assert "No module named 'digitalmodel" not in completed.stderr


@pytest.mark.parametrize("name", ["run_validation", "validate_calm_buoy_files"])
def test_no_input_files_is_a_clear_usage_error(name, capsys):
    with pytest.raises(SystemExit) as raised:
        load(name).main([])
    assert raised.value.code == 2
    assert "no input files given" in capsys.readouterr().err


def test_missing_input_file_fails(tmp_path, capsys):
    status = load("validate_calm_buoy_files").main(
        [str(tmp_path / "absent.yml"), *common_args(tmp_path)])
    assert status == 1
    assert "Input file not found" in capsys.readouterr().err


def test_run_validation_exits_non_zero_and_names_level_2(tmp_path, capsys):
    path = model_file(tmp_path)
    status = load("run_validation").main([str(path), *common_args(tmp_path)])
    out = capsys.readouterr().out
    assert status == 2
    assert "VALIDATION INCOMPLETE" in out
    assert "calm_buoy_base.yml: level(s) 2" in out
    assert "skipped by configuration" in out


def test_validate_without_orcaflex_installed_is_incomplete(tmp_path, capsys, monkeypatch):
    # Make OrcFxAPI unimportable so this runs the not-installed path on every
    # host; on a licensed host the import would succeed and level 2 would load
    # the model and run statics (#5278).
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)
    path = model_file(tmp_path)
    status = load("validate_calm_buoy_files").main([str(path), *common_args(tmp_path)])
    out = capsys.readouterr().out
    assert status == 2
    assert "level(s) 2" in out


def test_exit_status_precedence(tmp_path):
    module = load("validate_calm_buoy_files")
    passed = judged(tmp_path, ValidationStatus.PASS)
    warned = judged(tmp_path, ValidationStatus.PASS, ValidationStatus.WARN)
    incomplete = judged(tmp_path, ValidationStatus.SKIPPED)
    failed = judged(tmp_path, ValidationStatus.FAIL)
    assert passed.overall_status == ValidationStatus.PASS
    assert incomplete.overall_status == ValidationStatus.INCOMPLETE
    assert module.exit_status([passed, warned]) == 0
    assert module.exit_status([passed, incomplete]) == 2
    assert module.exit_status([incomplete, failed]) == 1
    assert module.exit_status([]) == 1
    assert module.unchecked_report([passed, warned]) == []
    assert module.unchecked_report([incomplete])[0].startswith("m.yml: level(s) 2 not checked")


# ---------------------------------------------------------------------------
# generate_calm_buoy_project.py: the project record
# ---------------------------------------------------------------------------


def generator(tmp_path):
    module = load("generate_calm_buoy_project")
    gen = module.CALMBuoyProjectGenerator.__new__(module.CALMBuoyProjectGenerator)
    gen.config = {"ai_generated": {"validation": {}}}
    gen.project_root = tmp_path / "project"
    (gen.project_root / "orcaflex").mkdir(parents=True)
    (gen.project_root / "orcaflex" / "P1_calm_buoy.yml").write_text(MODEL, encoding="utf-8")
    return module, gen


def test_generator_records_orcaflex_check_as_not_checked(tmp_path, capsys):
    _module, gen = generator(tmp_path)
    passed = gen.run_validation()
    record = gen.config["ai_generated"]["validation"]
    assert passed is False
    assert record["checks"]["orcaflex_syntax_valid"] == "Not checked"
    assert record["validated_by_ai"] is False
    assert "Levels not checked: 2" in capsys.readouterr().out


@pytest.mark.parametrize(
    ("level_2", "level_3", "orcaflex", "geometry", "validated"),
    [
        (ValidationStatus.PASS, ValidationStatus.PASS, "Pass", "Pass", True),
        (ValidationStatus.FAIL, ValidationStatus.PASS, "Fail", "Pass", False),
        (None, ValidationStatus.PASS, "Not checked", "Pass", False),
        (ValidationStatus.PASS, ValidationStatus.UNKNOWN, "Pass", "Not checked", False),
    ],
)
def test_generator_record_follows_each_level(
    tmp_path, monkeypatch, level_2, level_3, orcaflex, geometry, validated
):
    module, gen = generator(tmp_path)
    result = judged(tmp_path, level_2, level_3)

    class Stub(ModularInputValidator):
        def validate_files(self, file_paths):
            return [result]

        def generate_reports(self, results, timestamp=None):
            return None

    monkeypatch.setattr(module, "ModularInputValidator", Stub)
    assert gen.run_validation() is validated
    record = gen.config["ai_generated"]["validation"]
    assert record["checks"] == {
        "geometry_within_ranges": geometry,
        "orcaflex_syntax_valid": orcaflex,
    }
    assert record["validated_by_ai"] is validated
