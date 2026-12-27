"""Regression cases for selection and explicit OrcaFlex YAML documents."""

from unittest.mock import Mock
from pathlib import Path

from click.testing import CliRunner

from digitalmodel.solvers.orcaflex import universal_cli
from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_dump, orcaflex_load


def test_config_selection(tmp_path, monkeypatch):
    config = tmp_path / "batch.yaml"
    config.write_text("processing: {pattern: 'storm*.yml', recursive: true}")
    runner = Mock()
    runner.return_value.run.return_value = Mock(failed=0, successful=1)
    monkeypatch.setattr(universal_cli, "UniversalOrcaFlexRunner", runner)
    monkeypatch.setattr(universal_cli, "StatusReporter", Mock())
    result = CliRunner().invoke(universal_cli.main, ["-c", str(config)])
    assert result.exit_code == 0, result.output
    options = runner.return_value.run.call_args.kwargs
    assert all(options[k] is None for k in ("pattern", "recursive", "parallel"))
    assert runner.call_args.kwargs["max_workers"] is None


def test_storm_discovery(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "extreme").mkdir()
    for name in ("calm.yml", "extreme/storm01.yml"):
        (tmp_path / name).write_text("General: {StageDuration: [10, 100]}")
    Path("batch.yaml").write_text("processing: {pattern: 'storm*.yml', recursive: true}")
    result = CliRunner().invoke(universal_cli.main, ["--mock", "-c", "batch.yaml", "--report", "out.json"])
    assert result.exit_code == 0, result.output
    report = Path("out.json").read_text()
    assert "storm01" in report and "calm" not in report


def test_inline_document(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("--- {General: {StageDuration: [10, 300]}}\n")
    data, header = orcaflex_load(path)
    assert data == {"General": {"StageDuration": [10, 300]}}
    orcaflex_dump(data, path, "\n".join(header))
    assert orcaflex_load(path)[0] == data


def test_yaml12_decimal_duration(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("%YAML 1.2\n---\nGeneral: {StageDuration: [010, 060]}\n")
    assert orcaflex_load(path)[0]["General"]["StageDuration"] == [10, 60]
