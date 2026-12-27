"""Regression tests for #4951: range graphs, failed files and unresolved names.

No test needs OrcFxAPI: the solver objects are small fakes.
"""

import importlib
import importlib.util
from types import SimpleNamespace

import pytest


class Config(dict):
    """Mapping with attribute access, as the workflow configuration has."""

    def __getattr__(self, name):
        try:
            return self[name]
        except KeyError:
            raise AttributeError(name) from None


# -- Range graphs ---------------------------------------------------------------


def _fake_api():
    return SimpleNamespace(
        arSpecifiedArclengths=lambda start, end: ("arc", start, end),
        SpecifiedPeriod=lambda start, end: ("period", start, end),
        PeriodNum=SimpleNamespace(WholeSimulation="whole", StaticState="static"),
        rtRangeGraph="range-graph",
    )


class _Line:
    def __init__(self, data):
        self.data = data
        self.calls = []

    def RangeGraph(self, variable, period, arclengthRange=None):
        self.calls.append((variable, period, arclengthRange))
        return SimpleNamespace(**self.data)

    def varDetails(self, result_type):
        # #2519: range-graph columns record the units OrcFxAPI reports.
        names = ("Arc length", "Effective tension", "API STD 2RD Method 1")
        return [SimpleNamespace(VarName=name, VarUnits="") for name in names]


@pytest.fixture
def range_graph(monkeypatch):
    from digitalmodel.solvers.orcaflex import opp_range_graph, orcaflex_objects

    api = _fake_api()
    monkeypatch.setattr(opp_range_graph, "OrcFxAPI", api)
    monkeypatch.setattr(orcaflex_objects, "OrcFxAPI", api)
    return opp_range_graph.OPPRangeGraph()


def _entry(**overrides):
    entry = {
        "ObjectName": "Riser",
        "SimulationPeriod": "WholeSimulation",
        "Variable": "Effective tension",
        "ArcLength": [],
        "AdditionalData": ["Max"],
    }
    entry.update(overrides)
    return entry


def test_range_graph_runs_and_keeps_every_statistic(range_graph):
    line = _Line({"X": [0.0, 50.0], "Max": [10.0, 12.0], "Min": [1.0, 2.0], "Mean": [5.0, 6.0]})
    cfg = {"RangeGraph": [_entry(AdditionalData=["Max", "Min", "Mean"], ArcLength=[0, 50])]}

    (frame,) = range_graph.postProcessRange({"Riser": line}, cfg, "Dummy_Object")

    assert frame["X"].tolist() == [0.0, 50.0]
    assert frame["Effective tension Max"].tolist() == [10.0, 12.0]
    assert frame["Effective tension Min"].tolist() == [1.0, 2.0]
    assert frame["Effective tension Mean"].tolist() == [5.0, 6.0]
    # The plotters read the bare variable column: it is the first statistic.
    assert frame["Effective tension"].tolist() == [10.0, 12.0]
    assert line.calls == [("Effective tension", "whole", ("arc", 0, 50))]


def test_range_graph_single_arc_length_is_one_point(range_graph):
    line = _Line({"X": [20.0], "Max": [3.0]})
    range_graph.postProcessRange({"Riser": line}, {"RangeGraph": [_entry(ArcLength=[20])]})
    assert line.calls[0][2] == ("arc", 20, 20)


def test_range_graph_rejects_a_bad_arc_length_instead_of_using_the_whole_line(range_graph):
    line = _Line({"X": [0.0], "Max": [1.0]})
    with pytest.raises(ValueError, match="ArcLength"):
        range_graph.postProcessRange(
            {"Riser": line}, {"RangeGraph": [_entry(ArcLength=[0, 10, 20])]}
        )
    assert line.calls == []


def test_range_graph_unknown_object_raises(range_graph):
    with pytest.raises(KeyError):
        range_graph.postProcessRange({}, {"RangeGraph": [_entry()]}, "Dummy_Object")


def test_range_graph_needs_a_statistic(range_graph):
    line = _Line({"X": [0.0]})
    with pytest.raises(ValueError, match="AdditionalData"):
        range_graph.postProcessRange({"Riser": line}, {"RangeGraph": [_entry(AdditionalData=[])]})


def test_api_2rd_square_root_applies_to_extremes_only(range_graph):
    variable = "API STD 2RD Method 1"
    line = _Line({"X": [0.0, 1.0], "Max": [0.81, 0.25], "Min": [0.04, 0.09], "Mean": [0.5, 0.5]})
    (frame,) = range_graph.postProcessRange(
        {"Riser": line},
        {"RangeGraph": [_entry(Variable=variable, AdditionalData=["Max", "Min"])]},
    )
    assert frame[f"{variable} Max"].tolist() == pytest.approx([0.9, 0.5])
    assert frame[f"{variable} Min"].tolist() == pytest.approx([0.2, 0.3])

    with pytest.raises(ValueError, match="not established"):
        range_graph.postProcessRange(
            {"Riser": line},
            {"RangeGraph": [_entry(Variable=variable, AdditionalData=["Mean"])]},
        )


def test_range_graph_refuses_the_unsupported_cfg_option(range_graph):
    cfg = {
        "RangeGraph": [_entry()],
        "RangeGraph_settings": {"add_effective_tension_to_cfg": True},
    }
    with pytest.raises(NotImplementedError):
        range_graph.postProcessRange({"Riser": _Line({"X": [0.0], "Max": [1.0]})}, cfg)


# -- Failed files fail the run ----------------------------------------------------


def test_unloadable_simulation_is_a_file_error(monkeypatch):
    from digitalmodel.solvers.orcaflex import opp

    monkeypatch.setattr(
        opp.ou, "get_model_and_metadata",
        lambda file_name: {"model": None, "run_status": None, "start_time": None, "stop_time": None},
    )
    result = opp.process_single_file(("a.sim", 0, {"orcaflex": {"postprocess": {}}}))
    assert result["error"]


def test_range_graph_failure_is_a_file_error(monkeypatch):
    from digitalmodel.solvers.orcaflex import opp

    model_dict = {"model": object(), "run_status": "ok", "start_time": 0, "stop_time": 10}
    monkeypatch.setattr(opp.ou, "get_model_and_metadata", lambda file_name: model_dict)

    def boom(model, cfg, name):
        raise ValueError("bad arc length")

    monkeypatch.setattr(opp.opp_rg, "postProcessRange", boom)
    cfg = {"orcaflex": {"postprocess": {"RangeGraph": {"flag": True}}}}
    result = opp.process_single_file(("a.sim", 0, cfg))
    assert result["range_data"] is None
    assert "bad arc length" in result["error"]


def _sequential_run(monkeypatch, outcomes):
    from digitalmodel.solvers.orcaflex import opp

    monkeypatch.setattr(opp.ou, "get_load_matrix_with_filenames", lambda cfg: None)
    monkeypatch.setattr(
        opp, "process_single_file",
        lambda args: {"file_name": args[0], "file_index": args[1], **outcomes[args[0]]},
    )
    saved = []
    monkeypatch.setattr(opp.opp_summary, "save_summary", lambda summary, cfg: saved.append(summary))
    monkeypatch.setattr(opp.opp_ls, "save_linked_statistics", lambda data, cfg: None)
    post = opp.OrcaFlexPostProcess()
    monkeypatch.setattr(post, "_update_load_matrix", lambda matrix, updates: None)
    cfg = Config({
        "meta": {"basename": "orcaflex_post_process"},
        "orcaflex_post_process": {},
        "parallel_processing": {"save_error_reports": False},
        "file_management": {"input_files": {"sim": list(outcomes)}},
    })
    output = SimpleNamespace(file_started=lambda name: None, file_completed=lambda *a: None)
    return opp, post, cfg, output, saved


def test_sequential_run_with_a_failed_file_raises_after_saving(monkeypatch):
    opp, post, cfg, output, saved = _sequential_run(
        monkeypatch, {"a.sim": {"error": None}, "b.sim": {"error": "statics failed"}}
    )
    with pytest.raises(opp.PostProcessFilesFailed, match="1 of 2") as caught:
        post._post_process_sequential_with_output(cfg, output)
    assert caught.value.failures == [{"file_name": "b.sim", "error": "statics failed"}]
    assert cfg["orcaflex_post_process"]["failed_files"] == caught.value.failures
    assert saved == [None]  # results of the good file were saved first


def test_sequential_run_without_failures_returns(monkeypatch):
    opp, post, cfg, output, _ = _sequential_run(
        monkeypatch, {"a.sim": {"error": None}, "b.sim": {"error": None}}
    )
    assert post._post_process_sequential_with_output(cfg, output) is cfg
    assert cfg["orcaflex_post_process"]["failed_files"] == []


# -- Names that do not resolve ----------------------------------------------------


@pytest.mark.parametrize(
    "module",
    [
        "digitalmodel.solvers.orcaflex.orcaflex_analysis_components",
    ],
)
def test_lazy_imports_resolve(module):
    """Every function-level import in these modules names a real module."""
    import ast
    import inspect

    loaded = importlib.import_module(module)
    source = inspect.getsource(loaded)
    checked = 0
    for node in ast.walk(ast.parse(source)):
        if not isinstance(node, ast.ImportFrom) or not node.module:
            continue
        if node.level:
            target = importlib.util.resolve_name("." * node.level + node.module, loaded.__package__)
        elif node.module.split(".")[0] in {"digitalmodel", "assetutilities", "common"}:
            target = node.module
        else:
            continue
        imported = importlib.import_module(target)
        for alias in node.names:
            assert hasattr(imported, alias.name), f"{target}.{alias.name}"
        checked += 1
    assert checked


def test_update_model_copies_without_a_name_error(monkeypatch, tmp_path):
    from digitalmodel.solvers.orcaflex import orcaflex_utilities

    model = {"Lines": {"Umbilical": {"Length[7]": 100.0}}}
    written = []
    monkeypatch.setattr(orcaflex_utilities, "ymlInput", lambda path: model)
    monkeypatch.setattr(
        orcaflex_utilities.save_data, "saveDataYaml",
        lambda data, stem, **kwargs: written.append(data),
    )
    orcaflex_utilities.OrcaflexUtilities.__new__(orcaflex_utilities.OrcaflexUtilities).update_model(
        {"model_file": str(tmp_path / "m.yml"), "variable_value": 120.0}
    )
    assert written[0]["Lines"]["Umbilical"]["Length[7]"] == 120.0
    assert model["Lines"]["Umbilical"]["Length[7]"] == 100.0


def test_sim_file_analysis_reads_the_sim_file_list(monkeypatch):
    from digitalmodel.solvers.orcaflex import orcaflex_utilities

    utilities = orcaflex_utilities.OrcaflexUtilities.__new__(orcaflex_utilities.OrcaflexUtilities)
    cfg = Config({
        "basename": "orcaflex",
        "orcaflex": {},
        "file_management": {"input_files": {"sim": []}, "update_unfinished": {"flag": False}},
    })
    utilities.sim_file_analysis_and_update(cfg)
    assert cfg["orcaflex"]["sim_status"] == []


def test_bad_arc_length_reports_the_real_error(monkeypatch):
    from digitalmodel.solvers.orcaflex import orcaflex_objects

    monkeypatch.setattr(orcaflex_objects, "OrcFxAPI", _fake_api())
    objects = orcaflex_objects.OrcaFlexObjects()
    with pytest.raises(ValueError, match="Midspan"):
        objects.get_arc_length_objects({"ArcLength": "Midspan"})


def test_empty_batch_is_rejected():
    from digitalmodel.solvers.orcaflex.run_to_sim import OrcaFlexModelRunner

    runner = OrcaFlexModelRunner.__new__(OrcaFlexModelRunner)
    with pytest.raises(ValueError, match="no models"):
        runner.run_batch([])
