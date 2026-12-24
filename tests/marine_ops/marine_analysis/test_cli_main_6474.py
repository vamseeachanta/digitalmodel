"""The marine_analysis CLI runs each subcommand (#6474).

Before the fix every subcommand raised ``TypeError`` (an argument list passed
to a ``main()`` that takes none) or ``AttributeError`` (no ``main()``).
These tests replace the heavy workers with recorders and check that each
command reaches its worker with the arguments the user gave.
"""

import importlib
import subprocess
import sys
import types

import pytest

from digitalmodel.marine_ops.marine_analysis import __main__ as cli

PKG = "digitalmodel.marine_ops.marine_analysis"


def _fake_module(monkeypatch, dotted, **attrs):
    parent, _, child = dotted.rpartition(".")
    importlib.import_module(parent)
    module = types.ModuleType(dotted)
    for name, value in attrs.items():
        setattr(module, name, value)
    monkeypatch.setitem(sys.modules, dotted, module)
    monkeypatch.setattr(importlib.import_module(parent), child, module, raising=False)
    return module


@pytest.fixture
def workbook(tmp_path):
    path = tmp_path / "book.xlsm"
    path.write_bytes(b"placeholder")
    return str(path)


@pytest.mark.parametrize(
    "argv",
    [
        [],
        ["profile"],
        ["extract"],
        ["validate"],
        ["visualize"],
        ["analyze"],
    ],
)
def test_help_runs_in_a_subprocess(argv):
    result = subprocess.run(
        [sys.executable, "-m", PKG, *argv, "--help"],
        capture_output=True, text=True, timeout=120,
    )
    assert result.returncode == 0, result.stderr
    assert "usage:" in result.stdout


@pytest.mark.parametrize(
    "module, method",
    [
        ("wave_spectra", "profile_wave_spectrum"),
        ("ocimf", "profile_ocimf_lookup"),
        ("catenary", "profile_catenary_solver"),
        ("hydro", "profile_hydro_interpolation"),
        ("all", "run_all"),
    ],
)
def test_profile_calls_the_selected_profiler(monkeypatch, tmp_path, module, method):
    calls = []

    class Profiler:
        def __init__(self, output_dir):
            calls.append(("init", output_dir))

        def __getattr__(self, name):
            return lambda: calls.append(name)

    _fake_module(monkeypatch, f"{PKG}.profiling.profile_modules",
                 PerformanceProfiler=Profiler)
    out = str(tmp_path / "prof")
    assert cli.main(["profile", "--module", module, "--output", out]) == 0
    assert calls[0] == ("init", out)
    assert calls[1] == method
    assert calls[2:] == ([] if module == "all" else ["save_metrics"])


def test_profile_refuses_an_unknown_module():
    with pytest.raises(SystemExit) as exc:
        cli.main(["profile", "--module", "nope"])
    assert exc.value.code == 2


def test_extract_ocimf_writes_into_the_output_dir(monkeypatch, tmp_path, workbook):
    calls = []
    _fake_module(monkeypatch, f"{PKG}.extraction.extract_ocimf",
                 extract_ocimf_database=lambda src, dst: calls.append((src, dst)))
    out = tmp_path / "ex"
    assert cli.main(["extract", "--type", "ocimf", "--input", workbook,
                     "--output", str(out)]) == 0
    assert calls == [(workbook, str(out / "ocimf_database.csv"))]
    assert out.is_dir()


def test_extract_hydro_passes_input_and_output(monkeypatch, tmp_path, workbook):
    calls = []

    class Extractor:
        def __init__(self, excel_path, output_dir):
            calls.append((excel_path, output_dir))

        def run_complete_extraction(self):
            calls.append("run")

    _fake_module(monkeypatch, f"{PKG}.extraction.extract_hydro",
                 HydrodynamicCoefficientExtractor=Extractor)
    out = str(tmp_path / "hy")
    assert cli.main(["extract", "--type", "hydro", "--input", workbook,
                     "--output", out]) == 0
    assert calls == [(workbook, out), "run"]


def test_extract_mooring_writes_three_tables(monkeypatch, tmp_path, workbook):
    calls = []

    def recorder(kind):
        return lambda src, dst: calls.append((kind, src, dst)) or 1

    _fake_module(monkeypatch, f"{PKG}.extraction.extract_mooring",
                 extract_chain_database=recorder("chain"),
                 extract_wire_database=recorder("wire"),
                 extract_line_database=recorder("line"))
    out = tmp_path / "mo"
    assert cli.main(["extract", "--type", "mooring", "--input", workbook,
                     "--output", str(out)]) == 0
    assert calls == [
        ("chain", workbook, out / "chain_properties.csv"),
        ("wire", workbook, out / "wire_properties.csv"),
        ("line", workbook, out / "line_properties.csv"),
    ]


def test_extract_refuses_a_missing_input(tmp_path, capsys):
    with pytest.raises(SystemExit) as exc:
        cli.main(["extract", "--type", "ocimf", "--input",
                  str(tmp_path / "absent.xlsm")])
    assert exc.value.code == 2
    assert "--input file not found" in capsys.readouterr().err


def test_validate_runs_phase_2(monkeypatch, tmp_path):
    calls = []

    class Validator:
        def __init__(self, output_dir):
            calls.append(output_dir)

        def run_complete_validation(self):
            calls.append("run")

    _fake_module(monkeypatch, f"{PKG}.validation.validate_phase2",
                 Phase2Validator=Validator)
    out = str(tmp_path / "val")
    assert cli.main(["validate", "--output", out]) == 0
    assert calls == [out, "run"]


@pytest.mark.parametrize("phase", ["1", "3"])
def test_validate_refuses_phases_without_a_suite(phase):
    with pytest.raises(SystemExit) as exc:
        cli.main(["validate", "--phase", phase])
    assert exc.value.code == 2


def test_visualize_integration_saves_metrics(monkeypatch, tmp_path):
    class Generator:
        def __init__(self, output_dir):
            self.data_dir = tmp_path / "data"
            self.data_dir.mkdir()
            self.metrics = {"chart_count": 3, "output_dir": output_dir}

        def generate_all_charts(self):
            self.metrics["generated"] = True

    _fake_module(monkeypatch, f"{PKG}.visualization.integration_charts",
                 IntegrationChartGenerator=Generator)
    out = str(tmp_path / "viz")
    assert cli.main(["visualize", "--type", "integration", "--output", out]) == 0
    saved = (tmp_path / "data" / "generation_metrics.json").read_text()
    assert '"generated": true' in saved
    assert out in saved


def test_visualize_integration_refuses_an_input(tmp_path, workbook):
    with pytest.raises(SystemExit) as exc:
        cli.main(["visualize", "--type", "integration", "--input", workbook])
    assert exc.value.code == 2


def test_visualize_ocimf_passes_csv_and_output(monkeypatch, tmp_path):
    csv = tmp_path / "ocimf.csv"
    csv.write_text("a\n1\n")
    calls = []
    _fake_module(monkeypatch, f"{PKG}.visualization.ocimf_charts",
                 main=lambda csv_file=None, output_dir=None:
                 calls.append((csv_file, output_dir)))
    out = str(tmp_path / "oc")
    assert cli.main(["visualize", "--type", "ocimf", "--input", str(csv),
                     "--output", out]) == 0
    assert calls == [(str(csv), out)]


def test_visualize_ocimf_without_input_uses_the_default_csv(monkeypatch, tmp_path):
    calls = []
    _fake_module(monkeypatch, f"{PKG}.visualization.ocimf_charts",
                 main=lambda csv_file=None, output_dir=None:
                 calls.append((csv_file, output_dir)))
    assert cli.main(["visualize", "--type", "ocimf", "--output", "o"]) == 0
    assert calls == [(None, "o")]


def test_visualize_performance_passes_metrics(monkeypatch, tmp_path):
    metrics = tmp_path / "metrics.json"
    metrics.write_text("{}")
    calls = []

    class Visualizer:
        def __init__(self, metrics_file, output_dir):
            calls.append((metrics_file, output_dir))

        def generate_all_charts(self):
            calls.append("run")

    _fake_module(monkeypatch, f"{PKG}.profiling.performance_charts",
                 PerformanceVisualizer=Visualizer)
    out = str(tmp_path / "pc")
    assert cli.main(["visualize", "--type", "performance", "--input", str(metrics),
                     "--output", out]) == 0
    assert calls == [(str(metrics), out), "run"]


def test_visualize_performance_requires_input():
    with pytest.raises(SystemExit) as exc:
        cli.main(["visualize", "--type", "performance"])
    assert exc.value.code == 2


@pytest.mark.parametrize("result, code", [({"sheets": []}, 0), (None, 1)])
def test_analyze_reports_the_analyzer_outcome(monkeypatch, workbook, result, code):
    calls = []
    _fake_module(monkeypatch, f"{PKG}.analysis.excel_analyzer",
                 analyze_excel_file=lambda path: calls.append(path) or result)
    assert cli.main(["analyze", "--input", workbook]) == code
    assert calls == [workbook]


def test_a_failing_worker_returns_1(monkeypatch, tmp_path, capsys):
    class Validator:
        def __init__(self, output_dir):
            raise RuntimeError("boom")

    _fake_module(monkeypatch, f"{PKG}.validation.validate_phase2",
                 Phase2Validator=Validator)
    assert cli.main(["validate", "--output", str(tmp_path)]) == 1
    assert "boom" in capsys.readouterr().err


def test_no_command_prints_help_and_returns_1(capsys):
    assert cli.main([]) == 1
    assert "usage:" in capsys.readouterr().out


@pytest.mark.parametrize(
    "dotted, names",
    [
        ("profiling.profile_modules", ["PerformanceProfiler"]),
        ("extraction.extract_ocimf", ["extract_ocimf_database"]),
        ("extraction.extract_hydro", ["HydrodynamicCoefficientExtractor"]),
        ("extraction.extract_mooring", ["extract_chain_database",
                                        "extract_wire_database",
                                        "extract_line_database"]),
        ("validation.validate_phase2", ["Phase2Validator"]),
        ("visualization.integration_charts", ["IntegrationChartGenerator"]),
        ("visualization.ocimf_charts", ["main"]),
        ("profiling.performance_charts", ["PerformanceVisualizer"]),
        ("analysis.excel_analyzer", ["analyze_excel_file"]),
    ],
)
def test_real_workers_expose_what_the_cli_calls(dotted, names):
    module = importlib.import_module(f"{PKG}.{dotted}")
    for name in names:
        assert callable(getattr(module, name)), f"{dotted}.{name}"


def test_real_profiler_has_every_selectable_method():
    from digitalmodel.marine_ops.marine_analysis.profiling.profile_modules import (
        PerformanceProfiler,
    )
    for method in [*cli._PROFILE_METHODS.values(), "run_all", "save_metrics"]:
        assert callable(getattr(PerformanceProfiler, method)), method
    assert set(cli._PROFILE_METHODS) | {"all"} == set(cli.PROFILE_MODULES)
