"""Unwired fatigue_apps paths refuse instead of reporting work they did not do (#6509)."""

import logging
import subprocess
import sys
from types import SimpleNamespace

import pytest

from digitalmodel.structural.fatigue_apps import (
    cli_load_scaling,
    fatigue_damage,
    validate_load_scaling_interactive as vli,
)


# Item 1: the load-scaling CLI has no working processor behind it.
def _cli_inputs(tmp_path):
    ref = tmp_path / "ref.csv"
    fat = tmp_path / "fat.csv"
    ref.write_text("a,b\n1,2\n", encoding="utf-8")
    fat.write_text("Occurrence (%)\n100\n", encoding="utf-8")
    return ["--reference-seastates", str(ref), "--fatigue-conditions", str(fat),
            "--output-dir", str(tmp_path / "out")]


@pytest.mark.parametrize("mode", [[], ["--test"], ["--batch"]])
def test_load_scaling_cli_refuses_with_exit_2(tmp_path, monkeypatch, capsys, mode):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(sys, "argv", ["cli_load_scaling.py", *_cli_inputs(tmp_path), *mode])
    assert cli_load_scaling.main() == 2
    err = capsys.readouterr().err
    assert "load_scaling" in err and "config" in err
    assert not (tmp_path / "out" / "cli_processing_report.json").exists()


def test_load_scaling_cli_dry_run_still_returns_0(tmp_path, monkeypatch):
    monkeypatch.setattr(sys, "argv", ["cli_load_scaling.py", "--dry-run"])
    assert cli_load_scaling.main() == 0


def test_load_scaling_cli_processing_raises_clear_error(tmp_path):
    cli = cli_load_scaling.LoadScalingCLI.__new__(cli_load_scaling.LoadScalingCLI)
    cli.logger = logging.getLogger("test")
    cli.output_dir = tmp_path
    cli.start_time = 0.0
    cli.args = SimpleNamespace(reference_seastates="r.csv", fatigue_conditions="f.csv",
                               no_save=True)
    with pytest.raises(NotImplementedError, match="load_scaling"):
        cli.process_single_configuration("cfg")


@pytest.mark.parametrize("flag", ["--validate-only", "--generate-template"])
def test_load_scaling_cli_documents_only_defined_flags(flag):
    assert flag not in cli_load_scaling.__doc__


# Item 5: batch damage mode does not read stress files, so it refuses.
def test_fatigue_damage_batch_mode_refuses(tmp_path, monkeypatch, capsys):
    out = tmp_path / "out"
    monkeypatch.setattr(sys, "argv", ["fatigue_damage.py", "--stress-dir", str(tmp_path),
                                      "--output-dir", str(out)])
    with pytest.raises(SystemExit) as exc:
        fatigue_damage.main()
    assert exc.value.code == 2
    assert "--single-file" in capsys.readouterr().err
    assert not (out / "fatigue_report.txt").exists()


def test_fatigue_report_is_written_with_explicit_utf8(tmp_path):
    # After imports, an open() without encoding= raises EncodingWarning (-X warn_default_encoding).
    code = (
        "from digitalmodel.structural.fatigue_apps.fatigue_damage import FatigueDamageCalculator as C\n"
        "import sys, warnings\n"
        "warnings.simplefilter('error', EncodingWarning)\n"
        "p = sys.argv[1] + '/r.txt'\n"
        "C(output_dir=sys.argv[1]).generate_fatigue_report({'cfg': {'Strut1': {"
        "'annual_damage': 0.5, 'fatigue_life': 2.0, 'critical_condition': 1}}}, p)\n"
        "print(open(p, 'rb').read().decode('utf-8'))\n"
    )
    run = subprocess.run(
        [sys.executable, "-X", "warn_default_encoding", "-c", code, str(tmp_path)],
        capture_output=True, text=True, encoding="utf-8")
    assert run.returncode == 0, run.stderr
    assert "✗ FAIL" in run.stdout


# Item 7: step 6 runs nothing, so it is recorded as not run and blocks "all passed".
def test_validation_step_6_is_not_reported_as_passed(monkeypatch, capsys):
    monkeypatch.setattr("builtins.input", lambda *a: "yes")
    validator = vli.LoadScalingValidator()
    validator.validate_processing_chain()
    out = capsys.readouterr().out
    assert validator.validation_log[-1]["status"] == "NOT RUN"
    assert validator.all_steps_passed is False
    assert "loaded successfully" not in out and "saved" not in out
    assert "chain is valid" not in out
