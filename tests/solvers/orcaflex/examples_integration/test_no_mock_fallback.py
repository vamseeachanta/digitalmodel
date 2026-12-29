"""examples_integration converters: no silent mock, .sim loaded as a simulation,
and ``download_all_examples --test`` runs from the package (issue #4962)."""

from __future__ import annotations

import sys
import types
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex.examples_integration import (
    download_all_examples as dae,
)
from digitalmodel.solvers.orcaflex.examples_integration.batch_converter import (
    OrcaFlexBatchConverter,
)
from digitalmodel.solvers.orcaflex.examples_integration.converter import (
    YamlConverter,
)
from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import (
    OrcFxAPIUnavailableError,
)


@pytest.fixture
def no_api(monkeypatch):
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)


class _Model:
    calls: list = []

    def LoadData(self, p):
        _Model.calls.append(("LoadData", Path(p).name))

    def LoadSimulation(self, p):
        _Model.calls.append(("LoadSimulation", Path(p).name))

    def SaveData(self, p):
        _Model.calls.append(("SaveData", Path(p).name))
        Path(p).write_text(
            "General:\n  StageDuration: [8, 16]\n" + "#" * 120, encoding="utf-8"
        )


@pytest.fixture
def standin_api(monkeypatch):
    fake = types.ModuleType("OrcFxAPI")
    fake.Model = _Model
    fake.Version = lambda: "stand-in"
    monkeypatch.setitem(sys.modules, "OrcFxAPI", fake)
    _Model.calls = []


def test_yaml_converter_without_solver_raises(no_api):
    with pytest.raises(OrcFxAPIUnavailableError):
        YamlConverter(use_mock=False)


def test_yaml_converter_loads_sim_as_simulation(tmp_path, standin_api):
    conv = YamlConverter(use_mock=False)
    status = conv.convert_batch([tmp_path / "run.sim"])
    assert status[0][0] == "success"
    assert ("LoadSimulation", "run.sim") in _Model.calls
    assert ("LoadData", "run.sim") not in _Model.calls


def test_batch_converter_without_solver_raises(tmp_path, no_api):
    with pytest.raises(OrcFxAPIUnavailableError):
        OrcaFlexBatchConverter(tmp_path, tmp_path / "out", use_mock=False)


def test_batch_converter_loads_sim_as_simulation_and_reports_collisions(
    tmp_path, standin_api
):
    src = tmp_path / "raw"
    src.mkdir()
    for name in ("A.dat", "B.sim", "B.dat"):
        (src / name).write_text("x" * 50)
    conv = OrcaFlexBatchConverter(src, tmp_path / "yaml", validate=False)
    stats = conv.convert_batch()["statistics"]
    assert ("LoadSimulation", "B.sim") in _Model.calls or (
        "LoadData", "B.dat") in _Model.calls
    assert not any(c == ("LoadData", "B.sim") for c in _Model.calls)
    assert stats["successful"] == 2
    assert stats["failed"] == 1
    assert stats["status"] == "partial"
    assert len(stats["not_converted"]) == 1
    assert stats["files_by_type"] == {"dat": 2, "sim": 1}


def test_batch_converter_forwards_api_available(tmp_path, standin_api):
    """The batch converter reports whether the interface was imported."""
    conv = OrcaFlexBatchConverter(tmp_path, tmp_path / "yaml", validate=False)
    assert conv.api_available is True
    mock = OrcaFlexBatchConverter(tmp_path, tmp_path / "yaml2", use_mock=True)
    assert mock.api_available is False


def test_download_test_mode_does_not_import_from_tests_tree(monkeypatch):
    calls = []

    class StandInDownloader:
        def parse_examples_page(self):
            return [
                {"category_code": "B", "description": "big", "size_mb": 9.0,
                 "url": "u2"},
                {"category_code": "A", "description": "small", "size_mb": 1.5,
                 "url": "u1"},
            ]

        def download_zip_file(self, zf):
            calls.append(("download", zf["url"]))
            return Path("a.zip")

        def extract_zip_file(self, path, zf):
            calls.append(("extract", zf["url"]))
            return [Path("x.dat")]

        def generate_catalog(self):
            calls.append(("catalog",))

    monkeypatch.setattr(dae, "EnhancedOrcaflexDownloader", StandInDownloader)
    monkeypatch.setattr(sys, "argv", ["download_all_examples", "--test"])
    monkeypatch.delitem(sys.modules, "test_single_download", raising=False)
    with pytest.raises(SystemExit) as exc:
        dae.main()
    assert exc.value.code == 0
    assert calls == [("download", "u1"), ("extract", "u1"), ("catalog",)]


@pytest.mark.parametrize("prefix", ["  # model\n", "   \n"])
def test_yaml12_duration_after_document_prefix(tmp_path, prefix):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    header = prefix + "%YAML 1.2\n---\n"
    converter = YamlConverter(use_mock=True)
    path.write_text(header + "General: {StageDuration: [010, 060]}\n", encoding="utf-8")
    # YAML 1.2.2 sections 9.1.1 and 10.3.2. Both synthetic stages are decimal seconds.
    assert converter.validate_yaml(path)
    analysis = FeatureAnalyzer().analyze_file(path)["analysis"]
    assert analysis["time_domain_duration"] == 10 + 60


@pytest.mark.parametrize("prefix", ["  # model\n", "   \n"])
def test_yaml12_clock_is_not_a_duration_after_document_prefix(tmp_path, prefix):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    converter = YamlConverter(use_mock=True)
    header = prefix + "%YAML 1.2\n---\n"
    path.write_text(header + "General: {StageDuration: [10, 12:00:00.0]}\n", encoding="utf-8")
    assert not converter.validate_yaml(path)
    with pytest.raises(ValueError, match="StageDuration"):
        FeatureAnalyzer().analyze_file(path)


def test_equal_size_examples_keep_distinct_legacy_buoys(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    def example(folder, dimension):
        path = tmp_path / folder / "model.yml"
        path.parent.mkdir()
        path.write_bytes(b"Vessels: [{}]\nLines: [{}]\nBuoys: {B: {Type: " + dimension + b"DOF}}\n")
        return FeatureAnalyzer().analyze_file(path)

    legacy = example("A01", b"6")
    legacy["metadata"]["category"] = None
    new = example("B02", b"3")
    assert legacy["metadata"]["file_size"] == new["metadata"]["file_size"] == 51
    db = KnowledgeIntegrator(tmp_path / "db")
    db.save_knowledge(db.integrate_examples([legacy]))
    db.save_knowledge(db.integrate_examples([new]))
    db.save_knowledge(db.integrate_examples([new]))  # Repeat the same import.
    saved = db.load_existing_knowledge()
    assert saved["examples"]["model"]["features"]["components"]["buoys"]["6d_buoys"] == 1
    assert saved["examples"]["B02/model"]["features"]["components"]["buoys"]["3d_buoys"] == 1
    assert saved["patterns"]["component_combinations"]["vessel_line_1_1"] == 2
