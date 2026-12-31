"""examples_integration converters: no silent mock, .sim loaded as a simulation,
and ``download_all_examples --test`` runs from the package (issue #4962)."""

from __future__ import annotations

import json
import sys
import types
from datetime import date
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


@pytest.mark.parametrize("cache", ["General: [", "OrcaFlexModel: {MockConversion: true}",
                                   "General: {}\nLines: failed", "General: {}\n3DBuoys: [null]"])
def test_invalid_cache(tmp_path, standin_api, cache):
    source = tmp_path / "run.dat"
    source.write_bytes(b"model")
    out = tmp_path / "out"
    out.mkdir()
    (out / "run.yml").write_text(cache + "\n#" + "x" * 120)
    stats = OrcaFlexBatchConverter(tmp_path, out, validate=True).convert_batch()["statistics"]
    assert stats["failed"] == stats["validation_failed"] == 1
    assert not stats["successful"] and not stats["skipped"]


def test_same_stem(tmp_path, standin_api):
    result = YamlConverter().convert_batch([tmp_path / "run.dat", tmp_path / "run.sim"])
    assert [row[0] for row in result] == ["success", "failed"]
    assert _Model.calls.count(("SaveData", "run.yml")) == 1


@pytest.mark.parametrize("text", ["Lines: failed", "unrelated: value"])
def test_invalid_model(tmp_path, text):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "run.yml"
    path.write_text(text)
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError):
        FeatureAnalyzer().analyze_file(path)


def test_native_features(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "run.yml"
    path.write_text("General: {StageDuration: [2]}\n3DBuoys: [{Name: B}]\n"
                    "Environment: {WaveTrains: [{WaveHeight: 5, WavePeriod: 9}]}")
    data = FeatureAnalyzer().analyze_file(path)
    assert data["environment"]["waves"] == {"height": 5, "period": 9, "type": None}
    assert data["analysis"]["time_domain_duration"] == 2
    assert data["analysis"]["dynamic_analysis"] is True
    assert data["components"]["buoys"]["3d_buoys"] == 1


@pytest.mark.parametrize("categories", [("A01", "B02"), ("A01",)])
def test_example_identity(tmp_path, categories):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    for index, code in enumerate(categories, 1):
        folder = tmp_path / code
        folder.mkdir()
        (folder / "model.yml").write_text("Vessels: [{}]\nLines: [" + ", ".join(["{}"] * index) + "]")
    analyses = FeatureAnalyzer().analyze_directory(tmp_path)
    integrator = KnowledgeIntegrator(tmp_path)
    integrator.save_knowledge(integrator.integrate_examples(analyses))
    saved = integrator.integrate_examples(analyses)
    assert len(saved["examples"]) == len(categories)
    assert saved["patterns"]["component_combinations"]["vessel_line_1_1"] == 1


def test_yaml12_duration_in_features(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "run.yml"
    path.write_text("%YAML 1.2\n---\nGeneral:\n  StageDuration: [010, 060]\n", encoding="utf-8")
    assert FeatureAnalyzer().analyze_file(path)["analysis"]["time_domain_duration"] == 70


@pytest.mark.parametrize("text", [
    "3DBuoys: [null]", "6DBuoys: [5]", "Lines: [{}, null]", "Vessels: {V1: null}",
    "Buoys: {B1: 3}", "Environment: {Current: null}", "Environment: {Waves: [1]}",
    "General: {StageDuration: [10, .nan]}", "General: {StageDuration: [true, 10]}",
    "General: {StageDuration: [0, 10]}", "General: {StageDuration: ['10']}",
    "General: {StageDuration: 10}",
])
def test_missing_or_malformed_entries_are_refused(tmp_path, text):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "run.yml"
    path.write_text(text, encoding="utf-8")
    with pytest.raises(ValueError):
        FeatureAnalyzer().analyze_file(path)


def test_legacy_records_are_reconciled(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    folder = tmp_path / "A01"
    folder.mkdir()
    source = folder / "model.yml"
    source.write_bytes(b"Vessels: [{}]\nLines: [{}]")
    integrator = KnowledgeIntegrator(tmp_path)
    # The original analyzer supplied no digest and used zeros for unknowns.
    legacy = {
        "metadata": {"name": "model", "category": None, "file_size": 25,
                     "orcaflex_version": None, "conversion_date": None},
        "components": {"vessels": {"count": 1, "types": []}, "lines": {"count": 1, "types": []},
                       "buoys": {"6d_buoys": 0, "3d_buoys": 0, "types": []},
                       "constraints": {"types": []}},
        "analysis": {"static_analysis": False, "dynamic_analysis": False, "modal_analysis": False,
                     "fatigue_analysis": False, "viv_analysis": False, "time_domain_duration": 0.0},
        "environment": {"waves": {"type": None, "height": 0.0, "period": 0.0},
                        "current": {"profile": None, "surface_speed": 0.0},
                        "wind": {"type": None, "speed": 0.0}},
    }
    assert source.stat().st_size == legacy["metadata"]["file_size"]
    record = {"features": legacy, "added": "2026-12-01"}
    integrator.save_knowledge({"examples": {"model": record},
                               "patterns": {"component_combinations": {"vessel_line_1_1": 1}}})
    for _ in range(2):
        integrator.save_knowledge(integrator.integrate_examples([FeatureAnalyzer().analyze_file(source)]))
        saved = integrator.load_existing_knowledge()
        assert saved["patterns"]["component_combinations"] == {"vessel_line_1_1": 1}
        assert list(saved["examples"]) == ["A01/model"]
        assert saved["unresolved_legacy"] == {"model": record}

    other = {**legacy, "metadata": {**legacy["metadata"], "name": "other"}}
    saved = integrator.integrate_examples([other])
    assert sorted(saved["examples"]) == ["A01/model", "other"]
    assert saved["patterns"]["component_combinations"] == {"vessel_line_1_1": 2}


def test_yaml12_time_only_duration_is_refused(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "run.yml"
    path.write_text("%YAML 1.2\n---\nGeneral: {StageDuration: [10, 12:00:00.0]}\n", encoding="utf-8")
    with pytest.raises(ValueError):
        FeatureAnalyzer().analyze_file(path)
    assert not YamlConverter(use_mock=True).validate_yaml(path)


@pytest.mark.parametrize("new_text, pattern", [
    ("Vessels: [{}]\nLines: [{}, {}]", "vessel_line_1_2"),       # different size and lines
    ("Vessels: [{}, {}]\nLines: [{}]", "vessel_line_2_1"),       # same byte size, other counts
])
def test_distinct_same_stem_legacy_example_is_kept(tmp_path, new_text, pattern):
    import json

    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    old_text = "Vessels: [{}]\nLines: [{}]"
    a01, b02 = tmp_path / "A01", tmp_path / "B02"
    a01.mkdir()
    b02.mkdir()
    (a01 / "model.yml").write_text(old_text, encoding="utf-8")
    (b02 / "model.yml").write_text(new_text, encoding="utf-8")
    integrator = KnowledgeIntegrator(tmp_path / "db")
    legacy = FeatureAnalyzer().analyze_file(a01 / "model.yml")
    legacy["metadata"]["category"] = None          # main stored the stem only
    integrator.save_knowledge(integrator.integrate_examples([legacy]))
    assert list(json.loads(integrator.knowledge_file.read_text())["examples"]) == ["model"]

    saved = integrator.integrate_examples([FeatureAnalyzer().analyze_file(b02 / "model.yml")])
    assert sorted(saved["examples"]) == ["B02/model", "model"]
    combos = saved["patterns"]["component_combinations"]
    assert (combos["vessel_line_1_1"], combos[pattern]) == (1, 1)
    integrator.save_knowledge(saved)
    assert "model" in json.loads(integrator.knowledge_file.read_text())["examples"]


@pytest.mark.parametrize("prefix", ["  # model", "  "])
def test_yaml12_after_document_prefix(tmp_path, prefix):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer
    from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_load

    path = tmp_path / "run.yml"
    header = f"{prefix}\n%YAML 1.2\n---\n"
    path.write_text(header + "General: {StageDuration: [010, 060]}\n", encoding="utf-8")
    assert FeatureAnalyzer().analyze_file(path)["analysis"]["time_domain_duration"] == 10 + 60
    assert orcaflex_load(path)[1] == header.splitlines()


@pytest.mark.parametrize("prefix", ["  # model", "  "])
def test_yaml12_prefix_refuses_time_only_duration(tmp_path, prefix):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "run.yml"
    path.write_text(f"{prefix}\n%YAML 1.2\n---\nGeneral: {{StageDuration: [10, 12:00:00.0]}}\n",
                    encoding="utf-8")
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError, match="StageDuration"):
        FeatureAnalyzer().analyze_file(path)


@pytest.mark.parametrize("new_type", ["3DOF", "6DOF"])
def test_unidentified_legacy_record_survives_reload(tmp_path, new_type):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    analyzer = FeatureAnalyzer()
    integrator = KnowledgeIntegrator(tmp_path / "db")
    text = "Vessels: [{}]\nLines: [{}]\nBuoys: {B: {Type: 6DOF}}\n"
    old = tmp_path / "A01" / "model.yml"
    new = tmp_path / "B02" / "model.yml"
    old.parent.mkdir()
    new.parent.mkdir()
    old.write_bytes(text.encode())
    new.write_bytes(text.replace("6DOF", new_type).encode())
    legacy = analyzer.analyze_file(old)
    legacy["metadata"] = {"name": "model", "category": None, "file_size": len(text.encode())}
    integrator.save_knowledge(integrator.integrate_examples([legacy]))
    for _ in range(2):
        integrator.save_knowledge(integrator.integrate_examples([analyzer.analyze_file(new)]))
        saved = integrator.load_existing_knowledge()
        distinct = new_type == "3DOF"
        expected = ["B02/model", "model"] if distinct else ["B02/model"]
        assert sorted(saved["examples"]) == expected
        records = saved["examples"] if distinct else saved["unresolved_legacy"]
        assert records["model"]["features"] == legacy
        assert saved["patterns"]["component_combinations"]["vessel_line_1_1"] == len(expected)


@pytest.mark.parametrize("field", ["WaveHeight", "WavePeriod"])
@pytest.mark.parametrize("token", ["2026-12-01", "12:00:00.0", ".nan", ".inf", "null", "true", "'5'", "-1"])
def test_wave_validation_is_shared(tmp_path, standin_api, field, token):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "run.yml"
    path.write_text(f"%YAML 1.2\n---\nEnvironment:\n  WaveTrains:\n    - WaveType: Airy\n"
                    f"      WaveHeight: {token if field == 'WaveHeight' else 5}\n"
                    f"      WavePeriod: {token if field == 'WavePeriod' else 9}\n", encoding="utf-8")
    cached = OrcaFlexBatchConverter(tmp_path, tmp_path / "out")._converter
    assert (YamlConverter().validate_yaml(path), cached._validate_file(path)) == (False, False)
    with pytest.raises(ValueError, match=field):
        FeatureAnalyzer().analyze_file(path)


def test_wave_quantity_domains():
    import numpy as np

    from digitalmodel.solvers.orcaflex.examples_integration.analyzer import validate_model

    validate_model({"Environment": {"WaveTrains": [{"WaveHeight": np.int32(0), "WavePeriod": np.int32(9)}]}})
    for key in ("WaveHeight", "WavePeriod"):
        for value in (True, np.bool_(False), np.ma.masked, None, np.nan, np.inf, 1j,
                      np.timedelta64(5, "s"), np.datetime64("2026-12-01"), "bad"):
            with pytest.raises(ValueError, match=key):
                validate_model({"Environment": {"WaveTrains": [{}, {key: value}]}})
    with pytest.raises(ValueError, match="WavePeriod"):
        validate_model({"Environment": {"WaveTrains": [{"WavePeriod": 0}]}})


@pytest.mark.parametrize("data", ["WaveTrains: [{WaveType: 2026-12-01}]", "Waves: {Type: [Airy]}",
                                  "Current: {Profile: false}"])
def test_environment_labels_are_text(tmp_path, data):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "run.yml"
    path.write_text(f"Environment: {{{data}}}", encoding="utf-8")
    with pytest.raises(ValueError):
        FeatureAnalyzer().analyze_file(path)


@pytest.mark.parametrize("bad", [date(2026, 12, 1), float("nan")])
def test_failed_knowledge_save_preserves_database(tmp_path, bad):
    from digitalmodel.solvers.orcaflex.examples_integration import KnowledgeIntegrator

    integrator = KnowledgeIntegrator(tmp_path)
    original = integrator.integrate_examples([])
    integrator.save_knowledge(original)
    before = integrator.knowledge_file.read_bytes()
    with pytest.raises((ValueError, TypeError)):
        integrator.save_knowledge({**original, "bad": bad})
    assert integrator.knowledge_file.read_bytes() == before
    assert integrator.load_existing_knowledge() == original


def test_legacy_comparison_requires_whole_counts(tmp_path):
    import numpy as np

    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    path = tmp_path / "model.yml"
    path.write_text("Vessels: [{}]\nLines: [{}]", encoding="utf-8")
    sample = FeatureAnalyzer().analyze_file(path)
    integrator = KnowledgeIntegrator(tmp_path)
    for invalid in (True, np.bool_(False), np.ma.masked, None, np.nan, np.inf, 1j, -1, 0.5,
                    np.timedelta64(1, "s"), np.datetime64("2026-12-01"), "1"):
        sample["components"]["lines"]["count"] = invalid
        with pytest.raises(ValueError):
            integrator.integrate_examples([sample])
    sample["components"]["lines"]["count"] = np.int32(1)
    saved = integrator.integrate_examples([sample])
    assert saved["patterns"]["component_combinations"] == {"vessel_line_1_1": 1}


def test_unparsed_legacy_record_is_set_aside(tmp_path):
    """Main's analyzer saved a file it failed to parse under "null" with no size."""
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    folder = tmp_path / "A01"
    folder.mkdir()
    (folder / "model.yml").write_text("Vessels: [{}]\nLines: [{}]", encoding="utf-8")
    good = FeatureAnalyzer().analyze_file(folder / "model.yml")
    broken = {"metadata": {"name": None, "category": None, "file_size": None},
              "components": {"vessels": {"count": 0}, "lines": {"count": 0},
                             "buoys": {"3d_buoys": 0, "6d_buoys": 0}}}
    stored = {"features": broken, "added": "2026-12-01"}
    integrator = KnowledgeIntegrator(tmp_path)
    integrator.knowledge_file.write_text(json.dumps({"examples": {"null": stored, "bare": {}}}))
    assert list(integrator.integrate_examples([])["unresolved_legacy"]) == ["null", "bare"]
    integrator.save_knowledge(integrator.integrate_examples([good]))
    saved = integrator.load_existing_knowledge()
    assert list(saved["examples"]) == ["A01/model"]
    assert saved["unresolved_legacy"]["null"] == stored
    assert saved["patterns"]["component_combinations"] == {"vessel_line_1_1": 1}
    # New analyses are still checked strictly.
    bad = {**broken, "metadata": {"name": "x", "category": "A01", "file_size": None}}
    with pytest.raises(ValueError):
        integrator.integrate_examples([bad])
