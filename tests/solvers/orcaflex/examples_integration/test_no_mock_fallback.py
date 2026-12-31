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


def test_indexed_stage_edits_follow_one_based_source_order(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    text = "General:\n  StageDuration: [10, 100]\n  StageDuration[2]: 50\n"
    path.write_text(text)
    analyzer = FeatureAnalyzer()
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert analyzer.analyze_file(path)["analysis"]["time_domain_duration"] == 10 + 50
    path.write_text(text + "  StageDuration[1]: 8\n  StageDuration[2]: 16\n")
    assert analyzer.analyze_file(path)["analysis"]["time_domain_duration"] == 8 + 16


@pytest.mark.parametrize("edit", [
    "StageDuration[2]: .nan", "StageDuration[2]: null", "StageDuration[1]: true",
    "StageDuration[2]: 0", "StageDuration[2]: bad", "StageDuration[2]: 2026-01-01",
    "StageDuration[0]: 20", "StageDuration[3]: 20", "StageDuration[x]: 20",
])
def test_invalid_stage_edit_refused_by_both_readers(tmp_path, edit):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(f"General:\n  StageDuration: [10, 100]\n  {edit}\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError, match="StageDuration"):
        FeatureAnalyzer().analyze_file(path)


def test_missing_stage_table_cannot_be_edited(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text("General:\n  StageDuration[2]: 50\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError, match="StageDuration"):
        FeatureAnalyzer().analyze_file(path)


@pytest.mark.parametrize("prefix", ["IncludeFile: ", "- includefile: "])
def test_include_masters_keep_directory_results(tmp_path, prefix):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    (tmp_path / "first.yml").write_text("General: {StageDuration: [10, 100]}\n")
    (tmp_path / "second.yml").write_text("Lines: [{}]\n")
    master = tmp_path / "master.yml"
    master.write_text(f"%YAML 1.1\n---\n{prefix}first.yml\n{prefix}second.yml\n")
    files = FeatureAnalyzer().analyze_directory(tmp_path)
    results = {item["metadata"]["name"]: item for item in files}
    assert set(results) == {"first", "second", "master"}
    assert YamlConverter(use_mock=True).validate_yaml(master)
    assert results["master"]["analysis"]["time_domain_duration"] == 10 + 100
    assert results["master"]["components"]["lines"]["count"] == 1


def test_nested_sources_survive_separate_imports_and_reloads(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    analyzer = FeatureAnalyzer()
    for folder, dimension in (("A01", "6"), ("B02", "3")):
        path = tmp_path / folder / "models" / "model.yml"
        path.parent.mkdir(parents=True)
        path.write_text(f"Vessels: [{{}}]\nLines: [{{}}]\nBuoys: {{B: {{Type: {dimension}DOF}}}}\n")
        db = KnowledgeIntegrator(tmp_path / "db")
        db.save_knowledge(db.integrate_examples([analyzer.analyze_file(path)]))
    db.save_knowledge(db.integrate_examples(analyzer.analyze_directory(tmp_path)))
    saved = db.load_existing_knowledge()
    assert len(saved["examples"]) == 2
    buoys = [row["features"]["components"]["buoys"] for row in saved["examples"].values()]
    assert sorted(b["6d_buoys"] for b in buoys) == [0, 1]
    assert saved["patterns"]["component_combinations"]["vessel_line_1_1"] == 2


def test_bad_includes_do_not_hide_other_examples(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    models = tmp_path / "models"
    models.mkdir()
    (tmp_path / "outside.yml").write_text("General: {StageDuration: [1]}\n")
    (models / "valid.yml").write_text("General: {StageDuration: [10]}\n")
    (models / "cycle.yml").write_text("IncludeFile: cycle.yml\n")
    (models / "escape.yml").write_text("IncludeFile: ../outside.yml\n")
    (models / "missing.yml").write_text("IncludeFile: absent.yml\n")
    analyses = FeatureAnalyzer().analyze_directory(models)
    # Orcina resolves an include from the file that names it, so ../ is valid.
    assert sorted(row["metadata"]["name"] for row in analyses) == ["escape", "valid"]


def test_stage_total_must_fit_in_finite_seconds(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "overflow.yml"
    path.write_text("%YAML 1.2\n---\nGeneral: {StageDuration: [1.0e+308, 1.0e+308]}\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError, match="StageDuration"):
        FeatureAnalyzer().analyze_file(path)


@pytest.mark.parametrize("edits, expected", [
    ("StageCount: 1", 10),
    ("StageCount: 1\n  StageCount: 3\n  StageDuration[3]: 2\n  StageDuration[2]: 16", 10 + 16 + 2),
    ("StageCount: 3\n  StageDuration[3]: 12", 10 + 100 + 12),
    ("StageCount: 1\n  StageDuration: [8, 16]", 8 + 16),
])
def test_stage_count_changes_the_active_rows(tmp_path, edits, expected):
    from digitalmodel.solvers.orcaflex.examples_integration.analyzer import load_example

    path = tmp_path / "model.yml"
    path.write_text(f"General:\n  StageDuration: [10, 100]\n  {edits}\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    general = load_example(path)["General"]
    assert len(general["StageDuration"]) == general["StageCount"]
    assert sum(general["StageDuration"]) == expected


@pytest.mark.parametrize("count", [
    ".nan", ".inf", "true", "null", "0", "-1", "1.5", "bad", "'1'", "2026-01-01",
    "3", "1\n  StageDuration[2]: 50", "1\n  StageCount: 2",
])
def test_unresolved_stage_count_is_refused(tmp_path, count):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(f"General:\n  StageDuration: [10, 100]\n  StageCount: {count}\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError, match="Stage"):
        FeatureAnalyzer().analyze_file(path)


def test_stage_count_without_any_durations_is_unresolved(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("General: {StageCount: 2}\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)


def test_general_includes_apply_in_place(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text("General:\n  StageDuration: [10, 100]\n  IncludeFile: timing.yml\n")
    (tmp_path / "timing.yml").write_text("StageDuration[2]: 50\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    analyzer = FeatureAnalyzer()
    assert analyzer.analyze_file(path)["analysis"]["time_domain_duration"] == 10 + 50
    with path.open("a") as stream:
        stream.write("  IncludeFile: later.yml\n  StageDuration[1]: 8\n")
    (tmp_path / "later.yml").write_text("IncludeFile: nested.yml\n")
    (tmp_path / "nested.yml").write_text("StageDuration[2]: 16\n")
    assert analyzer.analyze_file(path)["analysis"]["time_domain_duration"] == 8 + 16


@pytest.mark.parametrize("target", ["missing.yml", "model.yml", "bad.yml", "../absent.yml"])
def test_unresolved_general_include_is_refused(tmp_path, target):
    models = tmp_path / "models"
    models.mkdir()
    (tmp_path / "external.yml").write_text("StageDuration[2]: 50\n")
    (models / "bad.yml").write_text("StageDuration[2]: .nan\n")
    path = models / "model.yml"
    path.write_text(f"General:\n  StageDuration: [10, 100]\n  IncludeFile: {target}\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)


@pytest.mark.parametrize("lines", [
    "[{Name: Line1, Length: 20}, {Name: Line2}]",
    "{Line1: {Length: 20}, Line2: {}}",
])
def test_included_named_edit_preserves_other_objects(tmp_path, lines):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer
    from digitalmodel.solvers.orcaflex.examples_integration.analyzer import load_example

    path = tmp_path / "model.yml"
    path.write_text(f"Lines: {lines}\nIncludeFile: update.yml\n")
    (tmp_path / "update.yml").write_text("Lines: {Line1: {IncludeTorsion: Yes}}\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert FeatureAnalyzer().analyze_file(path)["components"]["lines"]["count"] == 2
    objects = load_example(path)["Lines"]
    first = objects[0] if isinstance(objects, list) else objects["Line1"]
    assert first["Length"] == 20 and first["IncludeTorsion"] is True


def test_unversioned_followup_uses_legacy_stage_seconds(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(
        "%YAML 1.2\n---\nGeneral: {StageDuration: [010, 060]}\n"
        "---\nGeneral:\n  StageDuration[2]: 060\n"
    )
    assert FeatureAnalyzer().analyze_file(path)["analysis"]["time_domain_duration"] == 10 + 48


def test_unsupported_include_version_does_not_abort_directory(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    (tmp_path / "bad.yml").write_text("%YAML 1.3\n---\nStageDuration: [10]\n")
    (tmp_path / "model.yml").write_text("General: {IncludeFile: bad.yml}\n")
    (tmp_path / "valid.yml").write_text("General: {StageDuration: [10]}\n")
    results = FeatureAnalyzer().analyze_directory(tmp_path)
    assert [row["metadata"]["name"] for row in results] == ["valid"]


@pytest.mark.parametrize("edit, seconds", [
    ("stagecount: 1", 10),
    ("stageduration[2]: 50", 10 + 50),
    ("STAGEDURATION: [8, 16]", 8 + 16),
])
def test_case_insensitive_stage_assignments(tmp_path, edit, seconds):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(f"General: {{StageDuration: [10, 100]}}\n---\ngENERAL:\n  {edit}\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert FeatureAnalyzer().analyze_file(path)["analysis"]["time_domain_duration"] == seconds


@pytest.mark.parametrize("edit", [
    "stageduration[2]: .nan", "stageCOUNT: null", "stageDuration: [null, null]",
    "stageDuration[1]: true", "stageCount: 3", "stageDuration[2]: bad",
])
def test_case_insensitive_included_edits_are_validated(tmp_path, edit):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text("General:\n  StageDuration: [10, 100]\n  IncludeFile: edit.yml\n")
    (tmp_path / "edit.yml").write_text(edit + "\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError, match="Stage"):
        FeatureAnalyzer().analyze_file(path)


@pytest.mark.parametrize("via_include", [True, False])
@pytest.mark.parametrize("original", ["[{Name: Line1}, {Name: Line2}]", "{Line1: {}, Line2: {}}"])
def test_object_sequence_replaces_prior_objects(tmp_path, via_include, original):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer
    from digitalmodel.solvers.orcaflex.examples_integration.analyzer import load_example

    path = tmp_path / "model.yml"
    replacement = "Lines: [{Name: Only}]\n"
    (tmp_path / "update.yml").write_text(replacement)
    tail = "IncludeFile: update.yml\n" if via_include else "---\n" + replacement
    path.write_text(f"Lines: {original}\n" + tail)
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert FeatureAnalyzer().analyze_file(path)["components"]["lines"]["count"] == 1
    assert load_example(path)["Lines"] == [{"Name": "Only"}]


@pytest.mark.parametrize("prefix, setting", [
    ("", "DynamicsSolutionMethod: Frequency domain"),
    ("", "DynamicsEnabled: No"),
    ("%YAML 1.2\n---\n", "dynamicsENABLED: no"),
    ("", "dynamicssolutionmethod: FREQUENCY DOMAIN"),
])
def test_inactive_stage_table_has_no_time_domain_run(tmp_path, prefix, setting):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text("General: {StageDuration: [10, 100]}\n---\nGeneral: {IncludeFile: mode.yml}\n")
    (tmp_path / "mode.yml").write_text(prefix + setting + "\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    analyzer = FeatureAnalyzer()
    result = analyzer.analyze_file(path)["analysis"]
    assert result["time_domain_duration"] == 0
    assert result["dynamic_analysis"] is False
    with path.open("a") as stream:
        stream.write("---\nGENERAL: {DynamicsEnabled: Yes, DynamicsSolutionMethod: Implicit time domain}\n")
    active = analyzer.analyze_file(path)["analysis"]
    assert active["dynamic_analysis"] is True
    assert active["time_domain_duration"] == 10 + 100


@pytest.mark.parametrize("category", [None, "models"])
def test_two_unidentified_legacy_imports_survive_reload(tmp_path, category):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer, KnowledgeIntegrator

    path = tmp_path / "model.yml"
    for dimension in ("6", "3"):
        path.write_bytes(f"Vessels: [{{}}]\nLines: [{{}}]\nBuoys: {{B: {{Type: {dimension}DOF}}}}\n".encode())
        record = FeatureAnalyzer().analyze_file(path)
        assert record["metadata"]["file_size"] == 51
        record["metadata"]["category"] = category
        del record["metadata"]["source_id"]
        db = KnowledgeIntegrator(tmp_path / "db")
        db.save_knowledge(db.integrate_examples([record]))
    saved = KnowledgeIntegrator(tmp_path / "db").load_existing_knowledge()
    assert len(saved["examples"]) == 2
    buoys = [row["features"]["components"]["buoys"] for row in saved["examples"].values()]
    assert sorted((b["6d_buoys"], b["3d_buoys"]) for b in buoys) == [(0, 1), (1, 0)]
    assert saved["patterns"]["component_combinations"]["vessel_line_1_1"] == 2


@pytest.mark.parametrize("setting", [
    "DynamicsEnabled: .nan", "DynamicsEnabled: 1", "DynamicsEnabled: unknown",
    "DynamicsSolutionMethod: null", "DynamicsSolutionMethod: bad",
])
def test_invalid_dynamics_settings_cannot_enable_stages(tmp_path, setting):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(f"General:\n  StageDuration: [10, 100]\n  {setting}\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError, match="Dynamics"):
        FeatureAnalyzer().analyze_file(path)


def test_replacement_buoy_sequence_is_counted(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text("Buoys: [{Name: Old, Type: 6DOF}]\n---\nbuoys: [{Name: New, Type: 3DOF}]\n")
    buoys = FeatureAnalyzer().analyze_file(path)["components"]["buoys"]
    assert (buoys["6d_buoys"], buoys["3d_buoys"]) == (0, 1)


@pytest.mark.parametrize("edit, seconds, dynamic", [
    ("DynamicsEnabled*: No", 0, False),
    ("dynamicsSolutionMethod*: Frequency domain", 0, False),
    ("StageDuration*: [10, 50]", 10 + 50, True),
    ("StageDuration[2]*: 50", 10 + 50, True),
    ("StageCount*: 1", 10, True),
])
def test_marked_settings_are_applied(tmp_path, edit, seconds, dynamic):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    (tmp_path / "parent.yml").write_text("General: {StageDuration: [1, 2, 3]}\n")
    path = tmp_path / "child.yml"
    path.write_text(f"BaseFile: parent.yml\nGeneral:\n  StageDuration: [10, 100]\n  {edit}\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    result = FeatureAnalyzer().analyze_file(path)["analysis"]
    assert (result["time_domain_duration"], result["dynamic_analysis"]) == (seconds, dynamic)


@pytest.mark.parametrize("edit", [
    "StageDuration*: [.nan, 100]", "StageDuration*: []", "StageDuration[3]*: 5",
    "StageCount*: 0", "DynamicsEnabled*: 1", "DynamicsSolutionMethod*: bad",
])
def test_marked_settings_are_validated(tmp_path, edit):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(f"General:\n  StageDuration: [10, 100]\n  {edit}\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError):
        FeatureAnalyzer().analyze_file(path)


@pytest.mark.parametrize("master, objects, count", [
    ("IncludeFile: obj.yml\n", "Lines: {New: Line1, Line1: {IncludeTorsion: Yes}}\n", 1),
    ("Lines: [{Name: A}]\nIncludeFile: obj.yml\n", "Lines: {New: B, B: {Length: 5}}\n", 2),
    ("Lines: {A: {}}\nIncludeFile: obj.yml\n", "Lines: {New: B}\n", 2),
    ("Lines: [{Name: A}, {Name: B}]\nIncludeFile: obj.yml\n", "Lines: {Deleted: A}\n", 1),
    ("Lines: {A: {}, B: {}}\nIncludeFile: obj.yml\n", "Lines: {Delete: B}\n", 1),
])
def test_object_directives_are_applied(tmp_path, master, objects, count):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "master.yml"
    path.write_text(master)
    (tmp_path / "obj.yml").write_text(objects)
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert FeatureAnalyzer().analyze_file(path)["components"]["lines"]["count"] == count


@pytest.mark.parametrize("text", [
    "Lines: [{Name: Line1}]\n---\nLines: [null, null]\n",
    "Lines: [null]\n",
    "Buoys: [{Name: B}, 5]\n",
    "Vessels: [.nan]\n",
    "Lines: [{Name: A}]\n---\nLines: {New: A}\n",
    "Lines: [{Name: A}]\n---\nLines: {Deleted: Z}\n",
    "Lines: {New: null}\n",
    "Lines: {New: [A, B]}\n",
    "Lines: {New: 5}\n",
])
def test_missing_or_unresolved_objects_are_refused(tmp_path, text):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(text)
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises(ValueError):
        FeatureAnalyzer().analyze_file(path)


@pytest.mark.parametrize("method, seconds", [("Implicit", 8 + 16), ("explicit", 8 + 16)])
def test_saved_short_form_solution_method_is_time_domain(tmp_path, method, seconds):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(f"General:\n  DynamicsSolutionMethod: {method}\n  StageDuration:\n    - 8\n    - 16\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    result = FeatureAnalyzer().analyze_file(path)["analysis"]
    assert result["time_domain_duration"] == seconds and result["dynamic_analysis"] is True
    assert [r["metadata"]["name"] for r in FeatureAnalyzer().analyze_directory(tmp_path)] == ["model"]


# --- round 6: parent-directory, base-file and section includes ----------------


def test_parent_directory_and_absolute_includes_resolve_from_their_file(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    for folder in ("base", "variations", "cases"):
        (tmp_path / folder).mkdir()
    (tmp_path / "base" / "b.yml").write_text("General: {StageDuration: [10, 100]}\n")
    (tmp_path / "variations" / "v.yml").write_text("General: {IncludeFile: t.yml}\n")
    (tmp_path / "variations" / "t.yml").write_text("StageDuration[2]: 50\n")
    path = tmp_path / "cases" / "case.yml"
    path.write_text("BaseFile: ../base/b.yml\nIncludeFile: ../variations/v.yml\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert FeatureAnalyzer().analyze_file(path)["analysis"]["time_domain_duration"] == 10 + 50
    path.write_text(f"IncludeFile: {(tmp_path / 'base' / 'b.yml').as_posix()}\n")
    assert FeatureAnalyzer().analyze_file(path)["analysis"]["time_domain_duration"] == 10 + 100


@pytest.mark.parametrize("parent, child, lines, vessels", [
    ("Lines: [{Name: A}]\n", "Lines: {New: B, B: {IncludeTorsion: Yes}}\n", 2, 0),
    ("Lines: {A: {}}\n", "Lines: {New: B}\n", 2, 0),
    ("Vessels: [{Name: FPSO}]\nLines: [{Name: A}]\n", "Vessels: {Deleted: FPSO}\n", 1, 0),
    ("Vessels: [{Name: FPSO}]\n", "Delete: FPSO\n", 0, 0),
    # A base file clears the model before its own contents load.
    ("Vessels: [{Name: FPSO}]\n", "", 0, 1),
])
def test_base_file_objects_are_inherited(tmp_path, parent, child, lines, vessels):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    (tmp_path / "parent.yml").write_text(parent)
    path = tmp_path / "child.yml"
    prior = "Lines: [{Name: X}, {Name: 'Y'}]\n---\n"
    path.write_text(prior + "BaseFile: parent.yml\n" + child)
    assert YamlConverter(use_mock=True).validate_yaml(path)
    components = FeatureAnalyzer().analyze_file(path)["components"]
    assert components["lines"]["count"] == lines
    assert components["vessels"]["count"] == (vessels if child else 1)


@pytest.mark.parametrize("text", [
    "BaseFile: parent.dat\nLines: {New: B}\n",
    "BaseFile: absent.yml\n",
    "BaseFile: child.yml\n",
    "BaseFile: null\n",
    "Delete: Ghost\n",
    "Vessels: [{Name: FPSO}]\nDelete: [FPSO]\n",
    "Vessels: [{Name: FPSO}]\nDelete: .nan\n",
    "Vessels: [{Name: FPSO}]\nDelete: null\n",
    "Vessels: [{Name: FPSO}]\nDelete: 5\n",
    "Lines: {New: A, IncludeFile: lines.dat}\n",
])
def test_unresolved_base_file_or_deletion_is_refused(tmp_path, text):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    (tmp_path / "parent.dat").write_bytes(b"\x00binary")
    path = tmp_path / "child.yml"
    path.write_text(text)
    assert not YamlConverter(use_mock=True).validate_yaml(path)
    with pytest.raises((ValueError, OSError)):
        FeatureAnalyzer().analyze_file(path)


@pytest.mark.parametrize("text, count", [
    ("Lines:\n  New: A\n  A: {IncludeTorsion: Yes}\n  New: B\n", 2),
    ("Lines:\n  New: A\n  Deleted: A\n  New: A\n", 1),
    ("Lines:\n  New: A\n  New: B\n  Delete: A\n  New: C\n", 2),
])
def test_repeated_object_directives_apply_in_order(tmp_path, text, count):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(text)
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert FeatureAnalyzer().analyze_file(path)["components"]["lines"]["count"] == count
    names = [row["metadata"]["name"] for row in FeatureAnalyzer().analyze_directory(tmp_path)]
    assert names == ["model"]


def test_repeated_new_of_one_name_is_still_refused(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("Lines:\n  New: A\n  New: A\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)


def test_general_include_list_applies_in_order(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text("General:\n  - includefile: time.yml\n  - includefile: edit.yml\n")
    (tmp_path / "time.yml").write_text("StageDuration: [10, 100]\n")
    (tmp_path / "edit.yml").write_text("StageDuration[2]: 50\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert FeatureAnalyzer().analyze_file(path)["analysis"]["time_domain_duration"] == 10 + 50


@pytest.mark.parametrize("master, included, count", [
    ("Lines: {IncludeFile: lines.yml}\n", "New: B\nB: {}\n", 1),
    ("Lines: [{Name: A}]\n---\nLines: {IncludeFile: lines.yml}\n", "New: B\nB: {}\n", 2),
    ("Lines: {New: A, IncludeFile: lines.yml}\n", "Deleted: A\n", 0),
])
def test_object_section_include_applies_in_its_section(tmp_path, master, included, count):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "model.yml"
    path.write_text(master)
    (tmp_path / "lines.yml").write_text(included)
    assert YamlConverter(use_mock=True).validate_yaml(path)
    assert FeatureAnalyzer().analyze_file(path)["components"]["lines"]["count"] == count


@pytest.mark.parametrize("general", [
    "General: []\n", "General: [{includefile: absent.yml}]\n",
    "General: [{StageDuration: [10]}]\n", "General: [null]\n",
    "General: [{includefile: time.yml, StageCount: 1}]\n",
])
def test_malformed_general_include_list_is_refused(tmp_path, general):
    path = tmp_path / "model.yml"
    path.write_text(general)
    (tmp_path / "time.yml").write_text("StageDuration: [10, 100]\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)


@pytest.mark.parametrize("directive", ["BaseFileNoTracking", "RestartingFrom"])
def test_example_inherits_objects_and_stage_rows(tmp_path, directive):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    (tmp_path / "parent.yml").write_text(
        "General: {StageDuration: [10, 100]}\nLines: [{Name: A}]\n"
    )
    path = tmp_path / "child.yml"
    child = f"{directive}: parent.yml\nLines: {{New: B, B: {{IncludeTorsion: Yes}}}}\n"
    path.write_text(child)
    analyzer = FeatureAnalyzer()
    assert analyzer.analyze_file(path)["components"]["lines"]["count"] == 2
    path.write_text(child + "General:\n  StageDuration[2]: 50\n")
    assert analyzer.analyze_file(path)["analysis"]["time_domain_duration"] == 60


@pytest.mark.parametrize("parent", ["absent.yml", "child.yml", "binary.dat", "null"])
def test_example_requires_readable_restart_parent(tmp_path, parent):
    path = tmp_path / "child.yml"
    path.write_text(f"RestartingFrom: {parent}\nLines: {{New: B}}\n")
    assert not YamlConverter(use_mock=True).validate_yaml(path)


def test_legacy_variation_creates_and_edits_lines(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer
    from digitalmodel.solvers.orcaflex.examples_integration.analyzer import load_example

    (tmp_path / "parent.yml").write_text("Vessels: [{Name: FPSO}]\nLines: [{Name: Riser}]\n")
    path = tmp_path / "child.yml"
    path.write_text(
        "BaseFile: parent.yml\nDelete: FPSO\nLine:\n  Name: MooringChain\n"
        "Riser:\n  Length[1]: 180\n"
    )
    components = FeatureAnalyzer().analyze_file(path)["components"]
    assert (components["lines"]["count"], components["vessels"]["count"]) == (2, 0)
    assert load_example(path)["Lines"][0]["Length[1]"] == 180


@pytest.mark.parametrize("text", [
    "Buoys: [{Name: Test, type: 3DOF}]",
    "Buoys: {New: NeW, NeW: {type: 3DOF}}",
    "Buoys: [{Name: Test, Type*: 3DOF}]",
    "Buoys: {MiXeD: {Type: 6DOF}}\n---\nBuoys: {MiXeD: {tYpE*: 3DOF}}",
    "Lines: [{name: A}]\nDelete: A\nBuoys: [{Type: 3DOF}]",
])
def test_object_data_names_preserve_user_names(tmp_path, text):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "case.yml"
    path.write_text(text)
    components = FeatureAnalyzer().analyze_file(path)["components"]
    assert components["lines"]["count"] == 0
    counts = components["buoys"]
    assert (counts["3d_buoys"], counts["6d_buoys"]) == (1, 0)


@pytest.mark.parametrize("text", [
    "Lines: [{Name: A}]\n---\nLines: {A: {Name: B}, New: B}",
    "Lines: {New: A, Deleted: A, A: {IncludeTorsion: Yes}}",
    "Lines: {A: {}}\nDelete: A\n---\nLines: {A: {}}",
    "Lines: {A: {}, B: {}}\n---\nLines: {A: {Name*: B}}",
    "Lines: [{Name: A}, {name: A}]",
    "Lines: [{Name: A}]\nVessels: {New: A}",
    "Lines: {New: A, A: {name: B}, A: {}}",
    "Lines: {A: {Name: B}, A: {}}",
    "Lines: [{Name: A}]\nDelete: A\nA: {Length: 5}",
])
def test_invalid_ordered_object_edits_are_refused(tmp_path, text):
    path = tmp_path / "case.yml"
    path.write_text(text)
    assert not YamlConverter(use_mock=True).validate_yaml(path)


def test_rename_allows_reusing_old_name_and_editing_new_one(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "case.yml"
    path.write_text("Lines: [{Name: A}]\n---\nLines: {A: {Name: B}, New: A, B: {Length: 5}}")
    assert FeatureAnalyzer().analyze_file(path)["components"]["lines"]["count"] == 2


@pytest.mark.parametrize("name", ["[A]", "{}", "null", ".nan", "true", "5", "''", "2026-01-01"])
def test_bad_object_name_skips_only_that_file(tmp_path, name):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    (tmp_path / "good.yml").write_text("Lines: [{Name: A}]")
    bad = tmp_path / "bad.yml"
    bad.write_text(f"Lines: [{{Name: {name}}}]\nDelete: A")
    assert len(FeatureAnalyzer().analyze_directory(tmp_path)) == 1
    bad.write_text(f"Lines: [{{Name: {name}}}]")
    assert not YamlConverter(use_mock=True).validate_yaml(bad)


@pytest.mark.parametrize("kind", ["null", ".nan", "false", "[6]", "unknown", "2026-01-01"])
def test_invalid_buoy_type_is_not_a_dimension(tmp_path, kind):
    path = tmp_path / "bad.yml"
    path.write_text(f"Buoys: [{{Name: A, type*: {kind}}}]")
    assert not YamlConverter(use_mock=True).validate_yaml(path)


@pytest.mark.parametrize("text", [
    "Buoys: [{Name: Float1, IncludeFile: props.yml}]",
    "Buoys: {Float1: {IncludeFile: props.yml}}",
    "Buoy: {Name: Float1, IncludeFile: props.yml}",
    "Buoys: [{Name: Float1}]\n---\nFloat1: {IncludeFile: props.yml}",
])
def test_property_include_sets_buoy_type(tmp_path, text):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer

    path = tmp_path / "case.yml"
    path.write_text(text)
    (tmp_path / "props.yml").write_text("Type: 6DOF\nIncludeFile: kind.yml\n")
    (tmp_path / "kind.yml").write_text("type*: 3DOF\n")
    assert YamlConverter(use_mock=True).validate_yaml(path)
    counts = FeatureAnalyzer().analyze_file(path)["components"]["buoys"]
    assert (counts["3d_buoys"], counts["6d_buoys"]) == (1, 0)


@pytest.mark.parametrize("properties", [
    "Name: B", "IncludeFile: missing.yml", "IncludeFile: rename.yml", "Name: .nan",
])
def test_property_include_cannot_hide_invalid_edit(tmp_path, properties):
    path = tmp_path / "case.yml"
    path.write_text("Lines: [{Name: A}, {Name: B}]\n---\nLines: {A: {IncludeFile: rename.yml}}")
    (tmp_path / "rename.yml").write_text(properties)
    assert not YamlConverter(use_mock=True).validate_yaml(path)


def test_selected_wave_assignments_keep_source_order(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration import FeatureAnalyzer
    from digitalmodel.solvers.orcaflex.simulation_stages import model_entries

    # Orcina, Text data files, Examples of setting data, wave trains.
    path = tmp_path / "case.yml"
    path.write_text(
        "General: {StageDuration: [10, 100]}\nEnvironment:\n"
        "  NumberOfWaveTrains: 2\n  WaveName[2]: AiryWave\n  WaveType: Airy\n"
        "  WaveDirection: 180\n  WaveHeight: 3.2\n  WavePeriod: 12.5\n"
        "  SelectedWave: Wave1\n  WaveDirection: 100\n  SelectedWaveIndex: 1\n"
        "  WaveHeight: 4.3\n  WavePeriod: 7.8\n"
    )
    assert YamlConverter(use_mock=True).validate_yaml(path)
    env = dict(model_entries(path))["Environment"]
    assert [(key, value) for key, value in env if key in {"WaveDirection", "SelectedWave"}] == [
        ("WaveDirection", 180), ("SelectedWave", "Wave1"), ("WaveDirection", 100),
    ]
    analyzer = FeatureAnalyzer()
    result = analyzer.analyze_file(path)
    assert result["analysis"]["time_domain_duration"] == 10 + 100
    assert analyzer.analyze_directory(tmp_path) == [result]


def test_property_reader_leaves_native_object_keys_alone(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration.analyzer import load_example

    path = tmp_path / "case.yml"
    path.write_text("6DBuoys: {1: {}, 2: {}}\n")
    assert load_example(path)["6DBuoys"] == {1: {}, 2: {}}
