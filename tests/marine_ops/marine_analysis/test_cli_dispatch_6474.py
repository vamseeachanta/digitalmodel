"""CLI dispatch of ``python -m digitalmodel.marine_ops.marine_analysis`` (#6474).

Each subcommand must reach a real function with the arguments the user gave.
The heavy work (profiling, charting, Excel reading) is replaced by recorders,
so these tests check only the wiring between the CLI and each module.
"""

from __future__ import annotations

import subprocess
import sys
from pathlib import Path

import pytest

from digitalmodel.marine_ops.marine_analysis import __main__ as cli

PKG = "digitalmodel.marine_ops.marine_analysis"


def _run(monkeypatch, *argv: str) -> int | None:
    """Call the CLI as the console would, through ``sys.argv``."""
    monkeypatch.setattr(sys, "argv", ["marine_analysis", *argv])
    return cli.main()


class _Recorder:
    """Stand-in class that records its constructor arguments."""

    calls: list = []

    def __init__(self, *args, **kwargs):
        type(self).calls.append((args, kwargs))

    def __getattr__(self, name):
        return lambda *a, **k: None


def _recorder():
    return type("Rec", (_Recorder,), {"calls": []})


def test_profile_passes_module_and_output(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.profiling import profile_modules

    rec = _recorder()
    monkeypatch.setattr(profile_modules, "PerformanceProfiler", rec)
    assert _run(monkeypatch, "profile", "--module", "ocimf",
                "--output", str(tmp_path)) == 0
    assert rec.calls == [((), {"output_dir": str(tmp_path)})]


def test_profile_refuses_unknown_module(monkeypatch):
    with pytest.raises(SystemExit) as exc:
        _run(monkeypatch, "profile", "--module", "nonsense")
    assert exc.value.code == 2


def test_extract_ocimf_calls_database_extractor(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.extraction import extract_ocimf

    src = tmp_path / "book.xlsm"
    src.write_bytes(b"")
    seen = []
    monkeypatch.setattr(extract_ocimf, "extract_ocimf_database",
                        lambda excel, csv: seen.append((excel, csv)))
    out = tmp_path / "out"
    assert _run(monkeypatch, "extract", "--type", "ocimf", "--input", str(src),
                "--output", str(out)) == 0
    assert seen == [(str(src), str(out / "ocimf_database.csv"))]


def test_extract_hydro_passes_excel_path(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.extraction import extract_hydro

    src = tmp_path / "book.xlsx"
    src.write_bytes(b"")
    rec = _recorder()
    monkeypatch.setattr(extract_hydro, "HydrodynamicCoefficientExtractor", rec)
    assert _run(monkeypatch, "extract", "--type", "hydro", "--input", str(src),
                "--output", str(tmp_path)) == 0
    assert rec.calls == [((), {"excel_path": str(src),
                               "output_dir": str(tmp_path),
                               "strict": True})]


def test_extract_mooring_uses_given_paths(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.extraction import extract_mooring

    src = tmp_path / "book.xlsm"
    src.write_bytes(b"")
    seen = []
    for name in ("extract_chain_database", "extract_wire_database",
                 "extract_line_database"):
        monkeypatch.setattr(extract_mooring, name,
                            lambda excel, csv, **kw: seen.append((excel, csv)) or 1)
    out = tmp_path / "out"
    assert _run(monkeypatch, "extract", "--type", "mooring", "--input", str(src),
                "--output", str(out)) == 0
    assert [Path(c).name for _, c in seen] == [
        "chain_properties.csv", "wire_properties.csv", "line_properties.csv"]
    assert {e for e, _ in seen} == {str(src)}
    assert {Path(c).parent for _, c in seen} == {out}


@pytest.mark.parametrize("kind", ["ocimf", "hydro", "mooring"])
def test_extract_refuses_missing_input(monkeypatch, tmp_path, kind):
    assert _run(monkeypatch, "extract", "--type", kind,
                "--input", str(tmp_path / "absent.xlsx")) == 2


def test_validate_phase2_passes_output(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.validation import validate_phase2

    rec = type("Rec", (_Recorder,), {
        "calls": [], "run_complete_validation": lambda self: True})
    monkeypatch.setattr(validate_phase2, "Phase2Validator", rec)
    assert _run(monkeypatch, "validate", "--phase", "2",
                "--output", str(tmp_path)) == 0
    assert rec.calls == [((), {"output_dir": str(tmp_path)})]


@pytest.mark.parametrize("phase", ["1", "3"])
def test_validate_refuses_phases_without_a_suite(monkeypatch, phase):
    with pytest.raises(SystemExit) as exc:
        _run(monkeypatch, "validate", "--phase", phase)
    assert exc.value.code == 2


def test_visualize_integration_uses_output(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.visualization import (
        integration_charts,
    )

    made = []

    class Gen:
        def __init__(self, output_dir):
            made.append(output_dir)
            self.data_dir = Path(output_dir)
            self.metrics = {}

        def generate_all_charts(self):
            pass

    monkeypatch.setattr(integration_charts, "IntegrationChartGenerator", Gen)
    assert _run(monkeypatch, "visualize", "--type", "integration",
                "--output", str(tmp_path)) == 0
    assert made == [str(tmp_path)]
    assert (tmp_path / "generation_metrics.json").is_file()


def test_visualize_ocimf_passes_csv_by_keyword(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.visualization import ocimf_charts

    src = tmp_path / "db.csv"
    src.write_text("a\n1\n")
    seen = []
    monkeypatch.setattr(ocimf_charts, "main", lambda *a, **k: seen.append((a, k)))
    assert _run(monkeypatch, "visualize", "--type", "ocimf", "--input", str(src),
                "--output", str(tmp_path)) == 0
    assert seen == [((), {"csv_file": str(src), "output_dir": str(tmp_path)})]


def test_visualize_performance_passes_metrics_file(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.profiling import (
        performance_charts,
    )

    src = tmp_path / "metrics.json"
    src.write_text("{}")
    rec = _recorder()
    monkeypatch.setattr(performance_charts, "PerformanceVisualizer", rec)
    assert _run(monkeypatch, "visualize", "--type", "performance",
                "--input", str(src), "--output", str(tmp_path)) == 0
    assert rec.calls == [((str(src), str(tmp_path)), {})]


def test_visualize_performance_requires_input(monkeypatch):
    assert _run(monkeypatch, "visualize", "--type", "performance") == 2


def test_analyze_calls_excel_analyzer(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.analysis import excel_analyzer

    src = tmp_path / "book.xlsx"
    src.write_bytes(b"")
    seen = []
    monkeypatch.setattr(excel_analyzer, "analyze_excel_file",
                        lambda p: seen.append(p) or {"ok": True})
    assert _run(monkeypatch, "analyze", "--input", str(src)) == 0
    assert seen == [str(src)]


def test_analyze_reports_failure(monkeypatch, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.analysis import excel_analyzer

    src = tmp_path / "book.xlsx"
    src.write_bytes(b"")
    seen = []
    monkeypatch.setattr(excel_analyzer, "analyze_excel_file",
                        lambda p: seen.append(p))
    assert _run(monkeypatch, "analyze", "--input", str(src)) == 1
    assert seen == [str(src)]


@pytest.mark.parametrize(
    "command", ["profile", "extract", "validate", "visualize", "analyze"])
def test_subcommand_help_runs(command):
    done = subprocess.run([sys.executable, "-m", PKG, command, "--help"],
                          capture_output=True, text=True, timeout=120)
    assert done.returncode == 0, done.stderr
    assert "usage:" in done.stdout


def test_missing_input_exits_2_in_a_real_process(tmp_path):
    done = subprocess.run(
        [sys.executable, "-m", PKG, "analyze", "--input", str(tmp_path / "no.xlsx")],
        capture_output=True, text=True, timeout=120)
    assert done.returncode == 2
    assert "input not found" in done.stderr
