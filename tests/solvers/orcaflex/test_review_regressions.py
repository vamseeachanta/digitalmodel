"""Regression tests for defects found in the OrcaFlex package review.

No test needs OrcFxAPI: the solver objects are small fakes.
"""

import importlib
import os
from collections import OrderedDict
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest
import yaml
from click.testing import CliRunner


class Config(dict):
    """Mapping with attribute access, as the workflow configuration has."""

    def __getattr__(self, name):
        try:
            return self[name]
        except KeyError:
            raise AttributeError(name) from None


# -- Report extraction and rendering --------------------------------------------


def _mesh(lengths):
    from digitalmodel.solvers.orcaflex.reporting.models.mesh import (
        MeshData, MeshQualityData, SegmentData,
    )

    arcs = np.concatenate([[0.0], np.cumsum(lengths)[:-1]])
    return MeshData(
        total_segment_count=len(lengths),
        segments=[SegmentData(arc_length_m=a, length_m=n) for a, n in zip(arcs, lengths)],
        quality=MeshQualityData(
            max_adjacent_ratio=1.0, worst_ratio_arc_length_m=0.0, verdict="PASS",
            adjacent_ratios=[max(a, b) / min(a, b) for a, b in zip(lengths, lengths[1:])],
        ),
    )


def test_safe_extract_passes_only_the_extractor_arguments(caplog):
    from digitalmodel.solvers.orcaflex.reporting.extractors.aggregator import _safe_extract

    def fail(_):
        raise RuntimeError("no such data")

    assert _safe_extract(lambda line: line * 2, 21, label="geometry") == 42
    assert _safe_extract(fail, 1, label="geometry") is None
    assert "geometry" in caplog.text and "no such data" in caplog.text


def test_report_sections_are_extracted(monkeypatch):
    from digitalmodel.solvers.orcaflex.reporting.extractors import aggregator
    from digitalmodel.solvers.orcaflex.reporting.models.geometry import GeometryData

    line = SimpleNamespace(Name="Riser", NodeArclengths=[0.0, 30.0])
    monkeypatch.setattr(aggregator, "ofx", object())
    monkeypatch.setattr(aggregator, "_collect_lines", lambda model: [line])
    monkeypatch.setattr(aggregator, "extract_geometry", lambda ln: GeometryData(water_depth_m=77.0))
    monkeypatch.setattr(aggregator, "extract_mesh", lambda ln: _mesh([10.0, 20.0]))

    report = aggregator.build_report_from_model(SimpleNamespace())
    assert report.geometry.water_depth_m == 77.0
    assert report.mesh.total_segment_count == 2


def test_worst_mesh_ratio_is_located_on_the_right_line(monkeypatch):
    from digitalmodel.solvers.orcaflex.reporting.extractors import aggregator

    meshes = {"a": _mesh([10.0, 10.0, 10.0]), "b": _mesh([5.0, 5.0, 20.0])}
    monkeypatch.setattr(aggregator, "extract_mesh", meshes.__getitem__)
    quality = aggregator.extract_mesh_all_lines(["a", "b"]).quality
    # Line b starts at 30 m; its 5 -> 20 m step follows the segment at 5 m.
    assert quality.max_adjacent_ratio == 4.0
    assert quality.worst_ratio_arc_length_m == 35.0


def test_bending_stiffness_is_not_reported_as_youngs_modulus():
    from digitalmodel.solvers.orcaflex.reporting.extractors.materials_extractor import (
        _build_line_type_data,
    )

    data = _build_line_type_data("Pipe", SimpleNamespace(OD=0.3, ID=0.26, EIx=12345.0, EA=7e5),
                                 {"force": "kN", "length": "m", "mass": "te"})
    assert data.youngs_modulus_mpa is None
    assert data.ei_knm2 == 12345.0


@pytest.mark.parametrize(("tensions", "expected"), [
    ({"Line1": {"End A": 1200.0, "End B": 800.5}}, ["End A [kN]", "1200.0", "800.5"]),
    ({"run/Line1": 950.0}, ["Pretension [kN]", "950.0"]),
])
def test_mooring_tension_table_accepts_both_extractor_shapes(tensions, expected):
    from digitalmodel.solvers.orcaflex.reporting.renderers.mooring import MooringRenderer

    report = SimpleNamespace(static_results=SimpleNamespace(per_line_tensions=tensions))
    html = MooringRenderer()._build_mooring_static_results(
        report, "cdn", lambda *_: '<div id="static-summary"></div>'
    )
    assert all(text in html for text in expected)


def test_design_check_heatmap_shows_the_worst_load_case(monkeypatch):
    from digitalmodel.solvers.orcaflex.reporting.models.design_checks import (
        DesignCheckData, UtilizationData,
    )
    from digitalmodel.solvers.orcaflex.reporting.section_builders import design_checks

    matrices = []
    real = design_checks.go.Heatmap
    monkeypatch.setattr(
        design_checks.go, "Heatmap", lambda **kw: matrices.append(kw["z"]) or real(**kw)
    )
    checks = [
        UtilizationData(name="Burst", uc=uc, location_arc_m=arc, load_case=case)
        for uc, arc, case in [(0.4, 0.0, "LC1"), (1.3, 0.0, "LC2"), (0.5, 10.0, "LC1")]
    ]
    report = SimpleNamespace(design_checks=DesignCheckData(code="X", checks=checks))
    design_checks._build_design_checks_html(report)
    assert matrices == [[[1.3, 0.5]]]


def test_boundary_section_does_not_invent_fixity():
    from digitalmodel.solvers.orcaflex.reporting.models.boundary_conditions import (
        BCData, BCEndData, SeabedModelData,
    )
    from digitalmodel.solvers.orcaflex.reporting.section_builders.boundary_conditions import (
        _build_boundary_conditions_html,
    )

    data = BCData(
        end_b=BCEndData(name="End B", type="Free", x=50.0, y=0.0, z=-5.0),
        seabed=SeabedModelData(type="Linear"),
    )
    page = _build_boundary_conditions_html(SimpleNamespace(boundary_conditions=data, geometry=None))
    assert "Fixed</td>" not in page
    assert "<td>Slope [deg]</td><td>-</td>" in page


def test_failed_report_section_is_escaped_and_logged(caplog):
    from digitalmodel.solvers.orcaflex.reporting.models.report import OrcaFlexAnalysisReport
    from digitalmodel.solvers.orcaflex.reporting.renderers.base import BaseRenderer

    def fail(report):
        raise ValueError("<script>bad</script>")

    renderer = BaseRenderer()
    renderer.get_section_config = lambda: [
        {"id": "mesh", "title": "7. Mesh", "builder": fail, "mandatory": True}
    ]
    page = renderer.render(
        OrcaFlexAnalysisReport(project_name="P", structure_id="S", structure_type="riser")
    )
    assert "&lt;script&gt;bad" in page and "<script>bad" not in page
    assert "mesh" in caplog.text


def test_pipeline_table_shows_missing_values_as_missing():
    from digitalmodel.solvers.orcaflex.reporting.renderers.pipeline import PipelineRenderer

    rows = [{"KP": 1200.0, "E": 5.0, "WD": None}]
    report = SimpleNamespace(geometry=SimpleNamespace(kp_chainage_table=rows))
    page = PipelineRenderer()._build_pipeline_geometry(
        report, "cdn", lambda *_: '<h3 id="geometry-key-points">'
    )
    assert "<td>1200.0</td><td>5.0</td><td>-</td><td>-</td>" in page


def test_validation_reports_count_critical_issues_of_every_level(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_input_validation.models import (
        Level2Result, OrcaFlexAvailability, ValidationStatus,
    )
    from digitalmodel.solvers.orcaflex.modular_input_validation.reporters.html_reporter import (
        HTMLReporter,
    )
    from digitalmodel.solvers.orcaflex.modular_input_validation.reporters.markdown_reporter import (
        MarkdownReporter,
    )
    from digitalmodel.solvers.orcaflex.modular_input_validation.validator import (
        ModularInputValidator,
    )
    from digitalmodel.solvers.orcaflex.modular_input_validation.config import ValidationConfig

    broken = tmp_path / "broken.yml"
    broken.write_text("Lines: [unclosed\n", encoding="utf-8")
    config = ValidationConfig(reports_dir=tmp_path / "reports")
    result = ModularInputValidator(config).validate_file(broken)
    assert result.has_critical_issues

    markdown = MarkdownReporter(tmp_path / "r.md")
    assert "| Critical Issues | 1 |" in markdown._generate_summary([result])
    skipped = markdown._generate_level_2_section(
        Level2Result(
            orcaflex_available=OrcaFlexAvailability.NO, status=ValidationStatus.SKIPPED
        )
    )
    assert "| Static Analysis | Not run |" in skipped and "Failed" not in skipped

    result.file_path = SimpleNamespace(name="<b>.yml")
    page = HTMLReporter(tmp_path / "r.html")
    assert page._generate_chart_data([result])["critical"] == [1]
    assert "&lt;b&gt;.yml" in page._generate_results_table([result])
    assert "<b>" not in page._generate_javascript(page._generate_chart_data([result]))


# -- Results analysis ------------------------------------------------------------


def test_monte_carlo_pairs_survive_failed_samples(monkeypatch):
    from digitalmodel.solvers.orcaflex.results_analysis.sensitivity_analysis import (
        ParameterRange, SensitivityAnalysisService,
    )

    service = SensitivityAnalysisService()
    xs = [5.0, 1.0, 4.0, 2.0, 8.0, 3.0, 7.0, 6.0]
    monkeypatch.setattr(service, "_generate_parameter_samples", lambda *_: [{"p": x} for x in xs])

    def response(params):
        if params["p"] in (1.0, 8.0):
            raise RuntimeError("did not converge")
        return {"r": 3.0 * params["p"]}

    result = service.perform_monte_carlo_sensitivity(
        {"p": ParameterRange("p", 1.0, 8.0, 4.0)}, response, ["r"], n_samples=len(xs)
    )

    def find(node, key):
        if isinstance(node, dict):
            if key in node:
                return node[key]
            node = list(node.values())
        if isinstance(node, (list, tuple)):
            return next((hit for hit in (find(n, key) for n in node) if hit is not None), None)
        return None

    assert find(result, "correlation") == pytest.approx(1.0)


@pytest.mark.parametrize(("percent", "effect", "preference", "expected"), [
    (-25.0, -1.2, "higher", "significantly_worse"),
    (25.0, 1.2, "higher", "significantly_better"),
    (-25.0, -0.3, "higher", "worse"),
    (1.0, 0.1, "higher", "equivalent"),
    # #4958: "better" follows the caller's direction; none given, none declared
    (25.0, 1.2, "lower", "significantly_worse"),
    (-25.0, -0.3, "lower", "better"),
    (25.0, 1.2, None, "significantly_higher"),
    (-25.0, -0.3, None, "lower"),
])
def test_performance_categories(percent, effect, preference, expected):
    from digitalmodel.solvers.orcaflex.results_analysis.comparative_analysis import (
        ComparativeAnalysisService,
    )

    assert ComparativeAnalysisService()._assess_performance(
        percent, effect, preference) == expected


def test_confidence_interval_uses_student_t_above_30_points():
    from scipy import stats

    from digitalmodel.solvers.orcaflex.results_analysis.statistical_analysis import (
        StatisticalAnalysisService,
    )

    data = np.arange(31.0)
    result = StatisticalAnalysisService().calculate_confidence_interval(data)
    expected = stats.t.ppf(0.975, 30) * data.std(ddof=1) / np.sqrt(31)
    assert result["margin_error"] == pytest.approx(expected)
    with pytest.raises(ValueError, match="at least 2"):
        StatisticalAnalysisService().calculate_confidence_interval(np.array([5.0]))


# -- Universal runner ------------------------------------------------------------


class FakeRunner:
    counts = (0, 0)

    def __init__(self, **_):
        pass

    def run(self, **_):
        return SimpleNamespace(successful=self.counts[0], failed=self.counts[1])


@pytest.mark.parametrize(("counts", "code"), [((2, 0), 0), ((1, 1), 1), ((0, 0), 1)])
def test_universal_exit_codes(monkeypatch, counts, code):
    import importlib

    from digitalmodel.solvers.orcaflex import universal_cli

    module = importlib.import_module("digitalmodel.solvers.orcaflex.universal.__main__")
    monkeypatch.setattr(FakeRunner, "counts", counts)
    monkeypatch.setattr(universal_cli, "UniversalOrcaFlexRunner", FakeRunner)
    monkeypatch.setattr(module, "UniversalOrcaFlexRunner", FakeRunner)

    assert CliRunner().invoke(universal_cli.main, ["--all", "--mock"]).exit_code == code
    monkeypatch.setattr("sys.argv", ["universal", "--all", "--mock"])
    assert module.main() == code


@pytest.mark.parametrize("platform", ["win32", "linux"])
def test_terminal_title_never_reaches_a_shell(monkeypatch, capsys, platform):
    from digitalmodel.solvers.orcaflex.universal import status_reporter

    titles = []
    console = SimpleNamespace(kernel32=SimpleNamespace(SetConsoleTitleW=titles.append))
    monkeypatch.setattr(status_reporter.sys, "platform", platform)
    monkeypatch.setattr(status_reporter.ctypes, "windll", console, raising=False)
    monkeypatch.setattr(
        status_reporter.os, "system", lambda command: pytest.fail(f"shell call: {command}")
    )
    status_reporter._set_terminal_title("a.yml & calc\x1b]0;x\x07")
    shown = titles[0] if platform == "win32" else capsys.readouterr().out
    assert "a.yml & calc" in shown
    assert "\x1b]0;x" not in shown


# -- Modular input validation ----------------------------------------------------


@pytest.mark.parametrize("text", ["", "# only a comment\n", "just text\n"])
def test_document_without_sections_fails_level_1(tmp_path, text):
    from digitalmodel.solvers.orcaflex.modular_input_validation.level_1_yaml import (
        Level1YAMLValidator,
    )
    from digitalmodel.solvers.orcaflex.modular_input_validation.models import ValidationStatus

    path = tmp_path / "empty.yml"
    path.write_text(text, encoding="utf-8")
    result = Level1YAMLValidator().validate(path)
    assert result.status == ValidationStatus.FAIL
    assert "No OrcaFlex sections" in result.syntax_errors[0]


def test_level_3_failure_fails_the_file():
    from digitalmodel.solvers.orcaflex.modular_input_validation.models import ValidationStatus
    from digitalmodel.solvers.orcaflex.modular_input_validation.validator import (
        ModularInputValidator,
    )

    result = SimpleNamespace(
        level_1=SimpleNamespace(status=ValidationStatus.PASS),
        level_2=None,
        level_3=SimpleNamespace(status=ValidationStatus.FAIL, critical_issues=0, warnings=0),
    )
    validator = ModularInputValidator.__new__(ModularInputValidator)
    assert validator._determine_overall_status(result) == ValidationStatus.FAIL


def test_mooring_values_are_checked_against_their_own_range():
    from digitalmodel.solvers.orcaflex.modular_input_validation.level_3_physical import (
        Level3PhysicalValidator,
    )

    def bounds(low, high):
        return SimpleNamespace(min_value=low, max_value=high, reference_basis="test")

    # Listed so that the first key sharing a word is the wrong range.
    ranges = {
        "hawser_capacity": bounds(1.0, 2.0),
        "chain_safety_factor": bounds(1.67, 3.0),
        "chain_capacity": bounds(5000.0, 9000.0),
        "connector_capacity": bounds(6000.0, 8000.0),
    }
    content = {"Line": {"MBL": 7000.0, "SafetyFactor": 1.2}, "Connector": {"Capacity": 7000.0}}
    validator = Level3PhysicalValidator.__new__(Level3PhysicalValidator)
    checks = {c.parameter: c for c in validator._validate_mooring_capacity(content, ranges)}
    assert {name: check.within_range for name, check in checks.items()} == {
        "chain_mbl": True, "chain_safety_factor": False, "connector_capacity": True,
    }


# -- Readers, converters and generators ------------------------------------------


def test_orcaflex_load_keeps_block_scalars(tmp_path):
    from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_load

    path = tmp_path / "model.yml"
    path.write_text("# header\nGeneral:\n  Comments: |\n    one\n    two\n", encoding="utf-8")
    data, header = orcaflex_load(path)
    assert data["General"]["Comments"] == "one\ntwo\n"
    assert header == ["# header"]


def test_empty_include_is_reported(tmp_path):
    from digitalmodel.solvers.orcaflex.format_converter.modular_to_single import (
        ModularToSingleConverter,
    )

    (tmp_path / "empty.yml").write_text("# nothing\n", encoding="utf-8")
    master = tmp_path / "master.yml"
    master.write_text("- includefile: empty.yml\n", encoding="utf-8")
    report = ModularToSingleConverter().convert(source=master, target=tmp_path / "out.yml")
    assert any("no sections: empty.yml" in warning for warning in report.warnings)


@pytest.mark.parametrize("existing", [True, False])
def test_added_component_can_be_found_again(tmp_path, existing):
    from digitalmodel.solvers.orcaflex.model_generator import OrcaFlexModelGenerator

    category = tmp_path / "vessels"
    category.mkdir()
    if existing:
        pd.DataFrame([{"VesselID": "Old", "LOA": 200.0}]).to_csv(
            category / "fleet.csv", index=False
        )
    generator = OrcaFlexModelGenerator.__new__(OrcaFlexModelGenerator)
    generator.components_dir = tmp_path
    generator._component_cache = {}
    generator.add_component("vessels", "New", {"LOA": 310.0})

    table = pd.read_csv(next(category.glob("*.csv")))
    assert table[table.iloc[:, 0] == "New"]["LOA"].tolist() == [310.0]
    with pytest.raises(ValueError, match="already exists"):
        generator.add_component("vessels", "New", {"LOA": 1.0})


def test_yaml_converter_changes_only_the_suffix(tmp_path):
    from digitalmodel.solvers.orcaflex.examples_integration.converter import YamlConverter

    saved = []
    converter = YamlConverter(use_mock=True)
    converter.use_mock = False
    converter.ofx = SimpleNamespace(LoadData=lambda path: None, SaveData=saved.append)
    source = tmp_path / "set.data" / "run.sim.dat"
    assert converter.convert_batch([source])[0][0] == "success"
    assert saved == [str(tmp_path / "set.data" / "run.sim.yml")]


def test_gdf_mesh_covers_the_whole_quad(tmp_path):
    from digitalmodel.solvers.orcaflex import schematic_capture

    if not schematic_capture._PLOTLY_AVAILABLE:
        pytest.skip("plotly is not installed")
    path = tmp_path / "square.gdf"
    path.write_text("title\n1 9.81\n0 0\n1\n0 0 0 2 0 0 2 2 0 0 2 0\n", encoding="utf-8")
    mesh = schematic_capture.gdf_to_mesh3d(path)
    points = np.column_stack([mesh.x, mesh.y, mesh.z])
    area = sum(
        0.5 * np.linalg.norm(np.cross(points[j] - points[i], points[k] - points[i]))
        for i, j, k in zip(mesh.i, mesh.j, mesh.k)
    )
    assert area == pytest.approx(4.0)


def test_failed_statics_make_the_model_invalid(monkeypatch, tmp_path):
    import sys

    from digitalmodel.solvers.orcaflex import template_generator

    def diverge():
        raise RuntimeError("Statics calculation not converged")

    model = SimpleNamespace(environment=SimpleNamespace(WaterDepth=100.0), CalculateStatics=diverge)
    monkeypatch.setitem(sys.modules, "OrcFxAPI", SimpleNamespace(Model=lambda path: model))
    validator = template_generator.ModelValidator()
    assert validator.validate_with_orcaflex(tmp_path / "m.yml")["valid"] is True
    result = validator.validate_with_orcaflex(tmp_path / "m.yml", run_statics=True)
    assert (result["valid"], result["statics_converged"]) == (False, False)


def test_every_referenced_support_type_is_defined():
    from digitalmodel.solvers.orcaflex.modular_generator.builders.supports_builder import (
        SupportsBuilder,
    )

    builder = SupportsBuilder.__new__(SupportsBuilder)
    station = SimpleNamespace(support_type="V roller")
    builder.spec = SimpleNamespace(equipment=SimpleNamespace(
        rollers=SimpleNamespace(support_type="Deck roller"),
        get_effective_rollers=lambda: SimpleNamespace(stations=[station, station]),
        stinger=SimpleNamespace(rollers=[SimpleNamespace(support_type="Stinger roller"),
                                         SimpleNamespace(support_type="Support type2")]),
    ))
    registered = {}
    builder._register_entity = registered.__setitem__
    names = [entry["Name"] for entry in builder.build()["SupportTypes"]]
    assert names == [
        "Support type1", "Support type2", "Deck roller", "V roller", "Stinger roller",
    ]
    assert registered["support_type_names"] == names


def test_unreadable_generated_file_is_an_error(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator.post_validator import (
        PostGenerationValidator,
    )

    (tmp_path / "01_general.yml").write_text("General:\n  StageDuration: [8]\n", encoding="utf-8")
    (tmp_path / "07_lines.yml").write_text("Lines: [unclosed\n", encoding="utf-8")
    findings = PostGenerationValidator().validate_directory(tmp_path)
    assert [(f.level, f.file) for f in findings if f.level == "error"] == [("error", "07_lines.yml")]


@pytest.mark.parametrize(("start", "end", "spacing", "count"), [
    (0.0, 1.0, 0.1, 11), (0.3, 0.9, 0.2, 4), (0.0, 1.05, 0.1, 11), (5.0, 4.0, 1.0, 0),
])
def test_buoyancy_modules_include_the_last_position(start, end, spacing, count):
    from digitalmodel.solvers.orcaflex.modular_generator.schema.root import ProjectInputSpec

    spec = SimpleNamespace(
        equipment=SimpleNamespace(buoyancy_modules=SimpleNamespace(
            start_arc_length=start, end_arc_length=end, spacing=spacing)),
        get_total_pipeline_length=lambda: 10.0,
    )
    positions = ProjectInputSpec.get_buoyancy_module_positions(spec)
    assert positions == [round(start + i * spacing, 6) for i in range(count)]


# -- Modal and installation workflows --------------------------------------------


def _modal(tmp_path):
    from digitalmodel.solvers.orcaflex.orcaflex_modal_analysis import OrcModalAnalysis

    modal = OrcModalAnalysis()
    modal.cfg = Config({
        "Analysis": {"result_folder": f"{tmp_path}/", "file_name_for_overwrite": "case"},
        "Files": [{"Label": "A"}, {"Label": "B"}],
        "default": {"Analysis": {"Analyze": {"modal": {"dof_analysis": {
            "dofs": ["X", "Y"], "threshold_percentages": {"X": 50, "Y": 50}}}}}},
    })
    return modal


def test_modal_peak_node_and_shares(tmp_path):
    shapes = pd.DataFrame({
        "node": [1, 2, 3, 1, 2, 3],
        "dof": ["X"] * 3 + ["Y"] * 3,
        "shapeWrtGlobal": [-0.1, 0.2, 0.8, 0.1, -0.6, 0.3],
    })
    values, nodes, shares, largest, selected = _modal(tmp_path).get_mode_dof_responses(shapes)
    assert values == {"X": 0.8, "Y": -0.6}
    assert nodes == {"X": 3, "Y": 2}
    assert shares == {"X": 64.0, "Y": 36.0}
    assert (largest, selected) == (0.8, {"X": True, "Y": False})


def test_modal_summary_of_all_files_uses_the_selected_modes(tmp_path, monkeypatch):
    modal = _modal(tmp_path)
    columns = modal.modes_summary_df_columns

    def table(period):
        frame = pd.DataFrame([[0, period, "Line", 1.0, {}, {}, {}, {}]], columns=columns)
        return frame.reset_index()  # the saved frame carries the old index

    modal.all_file_selected_modes = {
        label: {"X": table(period), "Y": table(period)}
        for label, period in [("A", 12.5), ("B", 9.5)]
    }
    written = {}
    monkeypatch.setattr(
        pd.DataFrame, "to_csv", lambda self, path, **_: written.__setitem__(path[-5:], self.copy())
    )
    modal.summarize_all_files()
    assert written["X.csv"][["Label", "period"]].values.tolist() == [["A", 12.5], ["B", 9.5]]


def test_installation_keeps_every_line_and_buoy():
    from digitalmodel.solvers.orcaflex.orcaflex_installation import OrcInstallation

    cfg = {"Lines": [{"name": "L1", "EndBZ": 0}, {"name": "L2", "EndBZ": 0}], "6DBuoys": ["S", "T"]}
    reference = {
        "Lines": {"L1": {"EndBZ": -10.0}, "L2": {"EndBZ": -20.0}},
        "6DBuoys": {"S": {"InitialZ": -5.0}, "T": {"InitialZ": -6.0}},
    }
    model = OrderedDict()
    installation = OrcInstallation.__new__(OrcInstallation)
    installation.update_lines_for_installation(cfg, model, reference, -100, "Lines")
    installation.update_elevation_for_orc_object(cfg, model, reference, -100, "6DBuoys")
    installation.update_elevation_for_orc_object(cfg, model, reference, -100, "3DBuoys")
    assert model == {
        "Lines": {"L1": {"EndBZ": -110.0}, "L2": {"EndBZ": -120.0}},
        "6DBuoys": {"S": {"InitialZ": -105.0}, "T": {"InitialZ": -106.0}},
    }


# -- Post-processing and batch runs ----------------------------------------------


def _time_series_cfg(tmp_path):
    columns = [{"Label": name, "SimulationPeriod": [0, None]} for name in ("good", "bad")]
    return Config({
        "time_series_settings": {"groups": [{"Label": "g", "Columns": columns}]},
        "Analysis": {"result_folder": str(tmp_path)},
        "orcaflex": {"postprocess": {"time_series": {}}},
        "meta": {"basename": "orcaflex"},
    })


def test_time_series_keeps_all_files_and_leaves_the_configuration_alone(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex.opp_time_series import OPPTimeSeries

    cfg = _time_series_cfg(tmp_path)
    opp = OPPTimeSeries()

    def history(model_dict, column):
        if column["Label"] == "bad":
            raise RuntimeError("no such variable")
        stop = column["SimulationPeriod"][1]
        return [1.0, 2.0], [0.0, stop]

    monkeypatch.setattr(opp, "get_time_series_from_orcaflex_run", history)
    opp.get_time_series_data(cfg, {"model": None, "stop_time": 100.0}, "a.sim")
    opp.get_time_series_data(cfg, {"model": None, "stop_time": 250.0}, "b.sim")

    assert [entry["file_name"] for entry in cfg["orcaflex"]["time_series"]] == ["a.sim", "b.sim"]
    first, second = (pd.read_csv(tmp_path / f"{stem}_g.csv") for stem in ("a", "b"))
    assert first["time"].tolist() == [0.0, 100.0]
    assert second["time"].tolist() == [0.0, 250.0]
    assert first["good"].tolist() == [1.0, 2.0] and first["bad"].isna().all()
    periods = [c["SimulationPeriod"] for c in cfg["time_series_settings"]["groups"][0]["Columns"]]
    assert periods == [[0, None], [0, None]]


def test_post_processing_without_a_time_series_block_keeps_its_results(monkeypatch):
    from digitalmodel.solvers.orcaflex import opp

    model_dict = {"model": object(), "run_status": "ok", "start_time": 0, "stop_time": 10}
    received = []
    monkeypatch.setattr(opp.ou, "get_model_and_metadata", lambda file_name: model_dict)
    monkeypatch.setattr(
        opp.opp_ls, "get_linked_statistics", lambda cfg, md, name: received.append(md) or {"g": 1}
    )
    cfg = {"orcaflex": {"postprocess": {"linked_statistics": {"flag": True}}}}
    result = opp.process_single_file(("a.sim", 3, cfg))
    assert result["error"] is None
    assert result["linked_statistics"] == {"g": 1}
    assert received == [model_dict]


def test_summary_statistics_are_added_once(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex import opp_summary

    calls = []
    monkeypatch.setattr(
        opp_summary.ou, "add_basic_statistics_to_df", lambda df: calls.append(1) or df
    )
    flags = {"Minimum": True, "Maximum": True, "Mean": True, "StdDev": True}
    cfg = Config({
        "orcaflex": {"postprocess": {"summary": {"statistics": flags}}},
        "Analysis": {"result_folder": str(tmp_path), "file_name": "case"},
        "meta": {"basename": "orcaflex"},
    })
    summary = {"tension": pd.DataFrame({"value": [1.0, 2.0]})}
    opp_summary.OPPSummary().save_summary(summary, cfg)
    assert calls == [1]


def test_parallel_batch_with_failures_raises(monkeypatch):
    from digitalmodel.solvers.orcaflex import orcaflex_custom_analysis, orcaflex_parallel_analysis

    outcome = {
        "successful": 1, "failed": 1,
        "results": [{"status": "failed", "file_path": "b.yml", "error": "diverged"}],
    }
    monkeypatch.setattr(
        orcaflex_parallel_analysis, "OrcaFlexParallelAnalysis",
        lambda **_: SimpleNamespace(process_files_parallel=lambda files, cfg: outcome),
    )
    custom = orcaflex_custom_analysis.OrcaFlexCustomAnalysis.__new__(
        orcaflex_custom_analysis.OrcaFlexCustomAnalysis
    )
    custom._ensure_orcaflex = lambda: None
    flags = dict.fromkeys(("static", "simulation", "save_sim", "save_dat"), False)
    custom.cfg = {"orcaflex": {"analysis": flags}}
    with pytest.raises(RuntimeError, match="1 of 2"):
        custom.process_files_parallel(["a.yml", "b.yml"])
    assert custom.parallel_results is outcome


def test_all_vars_skips_a_file_without_a_model(monkeypatch):
    from digitalmodel.solvers.orcaflex import all_vars

    monkeypatch.setattr(all_vars.ou, "is_orcaflex_available", lambda: True)
    monkeypatch.setattr(all_vars.ou, "get_model_and_metadata", lambda file_name: {"model": None})
    cfg = {
        "orcaflex": {"postprocess": {"all_vars": {"flag": True}}},
        "file_management": {"input_files": {"sim": ["missing.sim"]}},
    }
    assert all_vars.AllVars().router(cfg) == []


def test_orcaflex_yaml_round_trip(tmp_path):
    """Generated multi-line text survives dump and load unchanged."""
    from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_dump, orcaflex_load

    data = {"General": {"Comments": "line one\nline two\n", "Flag": True, "None": None}}
    path = tmp_path / "out.yml"
    orcaflex_dump(data, path)
    assert orcaflex_load(path)[0] == data
    assert yaml.safe_load(path.read_text(encoding="utf-8")) == data


# -- Campaign generation ---------------------------------------------------------


def _campaign(tmp_path, matrix, naming):
    from digitalmodel.solvers.orcaflex.modular_generator.schema._overrides import dump_authored
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import (
        CampaignGenerator, CampaignSpec,
    )

    base = CampaignSpec.from_legacy_config(
        {"structure": {"delta_elevations": [-10], "reference_depth": 100}}
    ).base
    path = tmp_path / "campaign.yml"
    path.write_text(yaml.dump({
        "base": dump_authored(base, mode="json"), "campaign": matrix, "output_naming": naming,
    }), encoding="utf-8")
    return CampaignGenerator(path)


def test_campaign_continues_after_an_impossible_combination(tmp_path):
    campaign = _campaign(tmp_path, {"route_lengths": [5000, 0, 6000]}, "rl{route_length:.0f}")
    result = campaign.generate(tmp_path / "out", spec_only=True)
    assert [path.name for path in result.run_dirs] == ["rl5000", "rl6000"]
    assert len(result.errors) == 1 and "combination 2" in result.errors[0]


def test_campaign_reports_combinations_that_share_a_name(tmp_path):
    campaign = _campaign(tmp_path, {"water_depths": [100.2, 100.4]}, "wd{water_depth:.0f}")
    result = campaign.generate(tmp_path / "out", spec_only=True)
    assert (result.run_count, result.skipped_count) == (1, 0)
    assert len(result.errors) == 1 and "already used" in result.errors[0]


def test_campaign_rejects_a_current_profile_below_the_seabed(tmp_path):
    current = {"speed": 1.0, "direction": 0, "profile": [[0, 1.0], [100, 0.2]]}
    environment = {"name": "deep", "waves": {}, "wind": {}, "current": current}
    campaign = _campaign(
        tmp_path, {"water_depths": [50, 150], "environments": [environment]},
        "wd{water_depth:.0f}_{environment}",
    )
    result = campaign.generate(tmp_path / "out", spec_only=True)
    assert [path.name for path in result.run_dirs] == ["wd150_deep"]
    assert len(result.errors) == 1 and "wd50_deep" in result.errors[0]
    assert not (tmp_path / "out" / "wd50_deep").exists()


def test_campaign_accepts_list_valued_sweeps(tmp_path):
    stages = [[8, 16], [8, 20]]
    sweep = {"parameter": "simulation.stages", "values": stages, "alias": "stg"}
    campaign = _campaign(tmp_path, {"water_depths": [100], "sweeps": [sweep]}, "{water_depth}_{stg}")
    result = campaign.generate(tmp_path / "out", spec_only=True)
    assert result.run_count == 2
    assert result.matrix_summary["simulation.stages"] == stages


def test_campaign_resume_regenerates_an_incomplete_run(tmp_path):
    campaign = _campaign(tmp_path, {"water_depths": [100, 200]}, "wd{water_depth:.0f}")
    unfinished = tmp_path / "out" / "wd100"
    unfinished.mkdir(parents=True)
    result = campaign.generate(tmp_path / "out", spec_only=True, resume=True)
    assert (result.run_count, result.skipped_count) == (2, 0)
    assert (unfinished / "spec.yml").exists()
    again = campaign.generate(tmp_path / "out", spec_only=True, resume=True)
    assert (again.run_count, again.skipped_count) == (0, 2)


# -- Run tools -------------------------------------------------------------------
@pytest.mark.parametrize("module", [
    "digitalmodel.solvers.orcaflex.orcaflex_model_components",
    "digitalmodel.infrastructure.base_solvers.marine.orcaflex_model_components",
])
def test_dean_stream_wave_comes_from_the_load_case(module):
    components = importlib.import_module(module).OrcaflexModelComponents
    train = {"WaveType": "Dean Stream", "WaveDirection": 45, "WaveHeight": 12.5, "WavePeriod": 14.0}
    load = {"EnvironmentLoad": {"Extreme": [{"Wave": {"WaveTrains": [train]}}]}}
    stub = SimpleNamespace(
        riser_model=SimpleNamespace(cfg=load), fea_type="Extreme", loading_index=0
    )
    written = components.wave(stub)["WaveTrains"][0]
    assert {key: written[key] for key in train} == train


def test_run_to_sim_fails_when_no_model_matches(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex import run_to_sim_cli

    monkeypatch.setattr(
        "sys.argv", ["run-to-sim", "--all", "--mock", "--directory", str(tmp_path)]
    )
    with pytest.raises(SystemExit) as stopped:
        run_to_sim_cli.main()
    assert stopped.value.code == 1


def test_view_images_keep_decimals_in_the_case_name(tmp_path):
    from digitalmodel.solvers.orcaflex.opp_visualization import OPPVisualization

    saved = []
    model = SimpleNamespace(SaveModelView=lambda path, params: saved.append(Path(path).name))
    cfg = {"visualization": {"output_directory": str(tmp_path)}}
    for name in ("Hs_2.5_Tp_8.yml", "Hs_2.0_Tp_8.yml"):
        OPPVisualization.save_image(SimpleNamespace(), cfg, model, name, None, "plan")
    assert saved == ["Hs_2.5_Tp_8_plan.jpg", "Hs_2.0_Tp_8_plan.jpg"]


@pytest.mark.parametrize("method, suffix", [
    ("get_files_for_postprocess", ".sim"), ("get_files_for_analysis", ".dat"),
])
def test_missing_file_does_not_shift_the_files_after_it(tmp_path, method, suffix):
    from digitalmodel.solvers.orcaflex.orcaflex_analysis_components import OrcaFlexAnalysis

    folder = tmp_path / "x.sim_runs"
    folder.mkdir()
    found = folder / "b"
    found.with_suffix(suffix).touch()
    names = [str(folder / "missing"), str(found), str(folder / "a.sim")]
    stub = SimpleNamespace(
        simulation_filenames=names,
        cfg={"default": {"Analysis": {"Analyze": {"flag": False}}}},
    )
    with_extension, without_extension = [], []
    for index in range(len(names)):
        getattr(OrcaFlexAnalysis, method)(stub, [], index, with_extension, without_extension)
    assert without_extension == [str(found), str(folder / "a")]
    assert len(with_extension) == 2 and with_extension[0].startswith(str(found))


def test_verbose_output_handles_zero_files(capsys):
    from digitalmodel.solvers.orcaflex.output_control import OutputController

    with OutputController(OutputController.VERBOSE).progress_context(0, 4):
        pass
    assert "Files Processed:    0" in capsys.readouterr().out


def test_thread_choice_ignores_small_inputs_and_is_never_zero(monkeypatch):
    from digitalmodel.solvers.orcaflex import performance_monitor
    from digitalmodel.solvers.orcaflex.file_size_optimizer import FileSizeOptimizer

    optimizer = FileSizeOptimizer()
    monkeypatch.setattr(
        optimizer, "get_file_size_mb", lambda f: 1500.0 if f.endswith(".sim") else 0.01
    )
    sims = [f"{i}.sim" for i in range(3)]
    mixed = sims + [f"{i}.yml" for i in range(5)]
    assert optimizer.get_optimal_threads(mixed)[0] == optimizer.get_optimal_threads(sims)[0]

    monkeypatch.setattr(
        performance_monitor.psutil, "virtual_memory", lambda: SimpleNamespace(available=0.3e9, total=8e9)
    )
    assert performance_monitor.ResourceManager().calculate_optimal_threads([__file__]) == 1


@pytest.mark.parametrize("kind", ["time_series", "linked_statistics"])
@pytest.mark.parametrize("existing", [True, False])
def test_failed_group_export_leaves_no_unrecorded_csv(tmp_path, monkeypatch, kind, existing):
    from digitalmodel.solvers.orcaflex import opp_linkedstatistics as linked
    from digitalmodel.solvers.orcaflex.opp_time_series import OPPTimeSeries

    cfg = _time_series_cfg(tmp_path)
    cfg["Analysis"]["file_name_for_overwrite"] = "case"
    cfg.orcaflex["postprocess"]["linked_statistics"] = {}
    output = tmp_path / "case_T.csv"
    if existing:
        output.write_text("tension\n900\n")
    labels = ["T", "Axial/Shear"]
    with pytest.raises(OSError):
        if kind == "time_series":
            opp = OPPTimeSeries()
            monkeypatch.setattr(opp, "get_time_series_from_orcaflex_run",
                                lambda *_: ([400, 410], [0, 1]))
            cfg["time_series_settings"]["groups"] = [
                {"Label": label, "Columns": [{"Label": "tension", "SimulationPeriod": [0, 1]}]}
                for label in labels
            ]
            opp.get_time_series_data(cfg, {}, "case.sim")
        else:
            monkeypatch.setattr(linked.ou, "add_basic_statistics_to_df", lambda df: df)
            frames = {label: pd.DataFrame({"tension": [400, 410]}) for label in labels}
            linked.OPPLinkedStatistics().save_linked_statistics(frames, cfg)
    assert list(tmp_path.iterdir()) == ([output] if existing else [])
    if existing:
        assert output.read_text() == "tension\n900\n"


def _two_group_history_export(tmp_path, monkeypatch, labels):
    from digitalmodel.solvers.orcaflex.opp_time_series import OPPTimeSeries

    cfg = _time_series_cfg(tmp_path)
    opp = OPPTimeSeries()
    monkeypatch.setattr(opp, "get_time_series_from_orcaflex_run", lambda *_: ([400, 410], [0, 1]))
    cfg["time_series_settings"]["groups"] = [
        {"Label": label, "Columns": [{"Label": "tension", "SimulationPeriod": [0, 1]}]}
        for label in labels
    ]
    return opp.get_time_series_data(cfg, {}, "case.sim")


def test_read_only_history_csv_is_refused_before_publication(tmp_path, monkeypatch):
    output = tmp_path / "case_T.csv"
    output.write_text("tension\n900\n")
    output.chmod(0o444)
    try:
        if os.access(output, os.W_OK):
            pytest.skip("this account can write read-only files")
        with pytest.raises(PermissionError, match="read-only"):
            _two_group_history_export(tmp_path, monkeypatch, ["T"])
        assert output.read_text() == "tension\n900\n"
        assert list(tmp_path.iterdir()) == [output]
    finally:
        output.chmod(0o644)


def test_failed_restoration_keeps_the_earlier_csv_and_names_it(tmp_path, monkeypatch):
    output = tmp_path / "case_T.csv"
    output.write_text("tension\n900\n")
    replace = Path.replace

    def locked_restore(self, target):
        # A reader holding the new file open blocks the move back on Windows.
        if self.parent.name.startswith(".csv-recovery-"):
            raise PermissionError(13, "file is open", str(target))
        return replace(self, target)

    monkeypatch.setattr(Path, "replace", locked_restore)
    with pytest.raises(OSError, match="earlier file kept at") as raised:
        _two_group_history_export(tmp_path, monkeypatch, ["T", "Axial/Shear"])
    kept = [p for p in tmp_path.glob(".csv-recovery-*/*")]
    assert len(kept) == 1 and str(kept[0]) in str(raised.value)
    assert kept[0].read_text() == "tension\n900\n"


def test_duplicate_history_label_in_later_group_writes_nothing(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex.opp_time_series import OPPTimeSeries

    cfg = _time_series_cfg(tmp_path)
    column = {"Label": "tension", "SimulationPeriod": [0, 1]}
    cfg["time_series_settings"]["groups"] = [
        {"Label": "linked_T", "Columns": [column]},
        {"Label": "U", "Columns": [column, column]},
    ]
    opp = OPPTimeSeries()
    monkeypatch.setattr(opp, "get_time_series_from_orcaflex_run", lambda *_: ([400, 410], [0, 1]))
    with pytest.raises(ValueError, match="duplicate"):
        opp.get_time_series_data(cfg, {}, "case.sim")
    assert not list(tmp_path.iterdir())


def test_all_vars_rejects_duplicate_stems_before_export(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex import all_vars

    monkeypatch.setattr(all_vars.ou, "is_orcaflex_available", lambda: True)
    calls = []
    router = all_vars.AllVars()
    monkeypatch.setattr(router, "get_var_data_by_model", lambda cfg, path: calls.append(path))
    cfg = {
        "Analysis": {"result_folder": tmp_path, "file_name_for_overwrite": "job"},
        "orcaflex": {"postprocess": {"all_vars": {"flag": True}}},
        "file_management": {"input_files": {"sim": ["storm/case.sim", "calm/case.sim"]}},
    }
    with pytest.raises(ValueError, match="case"):
        router.router(cfg)
    assert not calls


@pytest.mark.parametrize("mass, diameter, length, transverse, axial, drag", [
    # Solid cylinder about its centre (Illinois Dynamics, Moments of inertia).
    # Orcina, Spar buoy and towed fish drag, projected curved surface only.
    (0.005, 0.2, 0.2, 0.00002916666666666667, 0.000025, 0.000010),
    (0.020, 0.4, 0.3, 0.00035, 0.0004, 0.00010125),
    (0.030, 0.2, 0.61, 0.00100525, 0.00015, 0.0008653650625),
])
def test_small_buoy_moments_keep_solver_precision(mass, diameter, length, transverse, axial, drag):
    from digitalmodel.solvers.fea_model.buoy_components import Buoy

    def moments(scale):
        cylinder = dict(Mass=mass * scale, CylinderMassDiameter=diameter,
                        CylinderLength=length, CentreOfMass=[0, 0, length / 2],
                        CylinderOuterDiameter=diameter * scale, DragAreaMoment="Calculated")
        buoy = Buoy(dict(StackedBuoy=dict(Cylinders=[cylinder]), MomentsOfInertia="Calculated"))
        data = buoy.get_orcaflex_properties()
        return [*data["MomentsOfInertia"], data["Cylinders"][0]["DragAreaMoment"][0]]

    # At fixed mass diameter and length, inertia is proportional to mass
    # and Orcina's normal drag area moment to projected width.
    small = moments(1)
    assert small == pytest.approx([transverse, transverse, axial, drag], rel=1e-12)
    assert moments(2) == pytest.approx([2 * value for value in small])


def test_buoy_shifts_each_inertia_to_the_mass_weighted_centre():
    from digitalmodel.solvers.fea_model.buoy_components import Buoy

    cylinders = [
        dict(Mass=np.int32(m), CylinderMassDiameter=np.int32(2), CylinderLength=np.int32(3),
             CentreOfMass=np.array(xyz, dtype=np.int32))
        for m, xyz in [(1, [0, 0, 0]), (3, [4, 8, 12])]
    ]
    cfg = {"StackedBuoy": {"Cylinders": cylinders}}
    # Centroid (3, 6, 9). Intrinsic totals (4, 4, 2) plus 3/4 times
    # the squared distances between centres projected normal to each axis.
    assert Buoy(cfg).get_inertia_MomentsOfInertia(cfg) == pytest.approx([160, 124, 62])


def test_buoy_drag_uses_growth_once_without_rounding_the_width():
    from digitalmodel.solvers.fea_model.buoy_components import Buoy

    cylinder = dict(CylinderOuterDiameter=np.int32(2), MarineGrowthThickness=0.0002,
                    CylinderLength=np.int32(2), DragAreaMoment="Calculated")
    for _ in range(2):
        data = Buoy({}).get_cylinder(cylinder)
        assert data["DragAreaMoment"] == pytest.approx([1.0002, 0])
        assert data["CylinderOuterDiameter"] == pytest.approx(2.0004)
        assert type(data["CylinderLength"]) is float
    assert cylinder["CylinderOuterDiameter"] == 2


@pytest.mark.parametrize("field", [
    "Mass", "CylinderMassDiameter", "CylinderLength", "CylinderOuterDiameter",
    "MarineGrowthThickness", "CentreOfMass",
])
def test_buoy_rejects_invalid_calculated_moment_inputs(field):
    from datetime import datetime, timedelta

    from digitalmodel.solvers.fea_model.buoy_components import Buoy

    cylinder = dict(Mass=1, CylinderMassDiameter=2, CylinderOuterDiameter=2,
                    CylinderLength=3, CentreOfMass=[0, 0, 0], DragAreaMoment="Calculated")
    cfg = dict(StackedBuoy=dict(Cylinders=[cylinder]), MomentsOfInertia="Calculated")
    invalid = [True, np.bool_(True), np.ma.masked, np.nan, np.inf, None, 1j, "bad",
               np.timedelta64(1, "s"), np.datetime64("2026-01-01"), timedelta(1),
               datetime(2026, 1, 1)]
    if field != "CentreOfMass":
        invalid.append(-1)
        if field != "MarineGrowthThickness":
            invalid.append(0)
    for value in invalid:
        cylinder[field] = [0, value, 0] if field == "CentreOfMass" else value
        with pytest.raises((TypeError, ValueError), match=field):
            Buoy(cfg).get_orcaflex_properties()


def test_buoy_requires_a_stack_and_three_coordinates_per_cylinder():
    from digitalmodel.solvers.fea_model.buoy_components import Buoy

    cylinders = []
    cfg = {"StackedBuoy": {"Cylinders": cylinders}}
    with pytest.raises(ValueError, match="Cylinders"):
        Buoy(cfg).get_inertia_MomentsOfInertia(cfg)
    cylinders.append(dict(Mass=1, CylinderMassDiameter=2, CylinderLength=3))
    with pytest.raises(KeyError, match="CentreOfMass"):
        Buoy(cfg).get_inertia_MomentsOfInertia(cfg)
    for centre in ([0, 0], [0, 0, 0, 0], [[0, 0, 0]], np.ma.array([0, 0, 0], mask=[0, 0, 1])):
        cylinders[0]["CentreOfMass"] = centre
        with pytest.raises(ValueError, match="CentreOfMass"):
            Buoy(cfg).get_inertia_MomentsOfInertia(cfg)
