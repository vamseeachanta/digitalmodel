"""Second part of #4951: lost records, blank cells, failed saves, settings.

No test needs OrcFxAPI: the solver objects are small fakes, and the numbers
are scripted test values.
"""

import sys
from concurrent.futures import Future
from types import SimpleNamespace
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex import (
    opp,
    opp_linkedstatistics,
    opp_summary,
    orcaflex_analysis,
    orcaflex_objects,
)
from digitalmodel.solvers.orcaflex import orcaflex_custom_analysis as oca
from digitalmodel.solvers.orcaflex.iterate_settings import iterate_settings
from digitalmodel.solvers.orcaflex.preprocess import load_vessel


class Config(dict):
    """Mapping with attribute access, as the workflow configuration has."""

    def __getattr__(self, name):
        try:
            return self[name]
        except KeyError:
            raise AttributeError(name) from None

    def __deepcopy__(self, memo):
        import copy

        return Config({k: copy.deepcopy(v, memo) for k, v in self.items()})


# -- Post-processing ----------------------------------------------------------------


class _Results:
    """An object whose results are fixed; ``broken`` variables raise."""

    type = "line"
    name = "Riser"

    def _read(self, variable):
        if variable == "broken":
            raise RuntimeError("no such variable")
        return pd.Series([1.0, 3.0])

    def TimeHistory(self, variable, period, objectExtra=None):
        return self._read(variable)

    def StaticResult(self, variable, objectExtra=None):
        return float(self._read(variable).max())

    def RangeGraph(self, variable, period, arclengthRange=None, objectExtra=None):
        values = list(self._read(variable))
        return SimpleNamespace(X=[0.0, 1.0], Max=values, Min=values, Mean=values)


class _Model(dict):
    def SampleTimes(self, period):
        return [0.0, 1.0]


@pytest.fixture(autouse=True)
def fake_api(monkeypatch):
    api = SimpleNamespace(
        PeriodNum=SimpleNamespace(WholeSimulation="whole"),
        SpecifiedPeriod=lambda *a: a,
        ObjectType=SimpleNamespace(Vessel="vessel"),
    )
    monkeypatch.setattr(orcaflex_objects, "OrcFxAPI", api)


MODEL = {
    "model": _Model(Riser=_Results()), "run_status": "done",
    "start_time": 0.0, "stop_time": 1.0, "current_time": 1.0,
}


def _column(label="tension", **overrides):
    column = {
        "Label": label, "ObjectName": "Riser", "Command": "TimeHistory",
        "Variable": "Effective tension", "Statistic_Type": "Max",
        "SimulationPeriod": "WholeSimulation", "ArcLength": [],
    }
    column.update(overrides)
    return column


def _value(**overrides):
    return opp_summary.OPPSummary().process_summary_by_model_and_cfg_item(
        MODEL, _column(**overrides)
    )


def test_supported_columns_still_give_their_value():
    assert _value() == 3.0
    assert _value(Statistic_Type="Mean") == 2.0
    assert _value(Command="Range Graph", Statistic_Type="Min") == 1.0
    assert _value(Command="Static Result") == 3.0


@pytest.mark.parametrize(
    "overrides, message",
    [
        ({"Command": "TimeHistry"}, "unknown Command 'TimeHistry'"),
        ({"Command": None}, "unknown Command"),
        ({"Statistic_Type": "StdDev"}, "unknown Statistic_Type 'StdDev'"),
        ({"Command": "Range Graph", "Statistic_Type": None}, "unknown Statistic_Type"),
        ({"Command": "Range Graph", "Variable": "API STD 2RD Method 1",
          "Statistic_Type": "Mean"}, "not established"),
        ({"ObjectName": "Absent"}, "'Absent' is not in the model"),
        ({"Variable": "broken"}, "no such variable"),
        ({"Variable": "broken", "Command": "StaticResult"}, "no such variable"),
    ],
)
def test_a_column_without_a_value_raises_instead_of_a_blank_cell(overrides, message):
    with pytest.raises(Exception, match=message):
        _value(**overrides)


def test_a_transform_is_applied_and_leaves_the_configuration_alone():
    column = _column(transform={"type": "linear", "scale": 2.0, "shift": 1.0})
    value = opp_summary.OPPSummary().process_summary_by_model_and_cfg_item(MODEL, column)
    assert value == 7.0
    assert "data" not in column["transform"]


def _cfg(tmp_path, files, summary=None, series=None, linked=False):
    none = {"Minimum": False, "Maximum": False, "Mean": False, "StdDev": False}
    cfg = Config({
        "basename": "orcaflex_post_process",
        "meta": {"basename": "orcaflex_post_process"},
        "Analysis": {
            "result_folder": str(tmp_path), "file_name": "case",
            "file_name_for_overwrite": "case",
        },
        "orcaflex": {"postprocess": {
            "summary": {"flag": bool(summary), "statistics": none},
            "time_series": {"flag": bool(series)},
            "linked_statistics": {"flag": linked},
        }},
        "parallel_processing": {"save_error_reports": False, "auto_optimize": False},
        "file_management": {"input_files": {"sim": files}},
    })
    if summary:
        cfg["summary_settings"] = {"groups": [{"Label": "s", "Columns": summary}]}
    if series:
        cfg["time_series_settings"] = {
            "data": True, "groups": [{"Label": "ts", "Columns": series}]
        }
    return cfg


class _WorkerCopies:
    """Runs a job on a copy of its arguments, as a worker process does."""

    def __init__(self, max_workers=None):
        pass

    def __enter__(self):
        return self

    def __exit__(self, *exc):
        return False

    def submit(self, function, args):
        import copy

        future = Future()
        future.set_result(function(copy.deepcopy(args)))
        return future


def _run(monkeypatch, cfg, parallel):
    monkeypatch.setattr(opp.ou, "require_orcaflex_or_raise", lambda what: None)
    monkeypatch.setattr(opp.ou, "get_model_and_metadata", lambda file_name: MODEL)
    monkeypatch.setattr(
        opp.ou, "get_load_matrix_with_filenames",
        lambda cfg: pd.DataFrame({"fe_filename": cfg["file_management"]["input_files"]["sim"]}),
    )
    monkeypatch.setattr(opp, "should_use_parallel", lambda **kwargs: (parallel, 2, ""))
    monkeypatch.setattr(opp, "ProcessPoolExecutor", _WorkerCopies)
    # Finish in reverse order: the records must still be in file order.
    monkeypatch.setattr(opp, "as_completed", lambda futures: reversed(list(futures)))
    return opp.OrcaFlexPostProcess().post_process_router(cfg)


def _period_column(**overrides):
    return _column(SimulationPeriod=[0, None], **overrides)


@pytest.mark.parametrize("parallel", [False, True])
def test_records_of_written_files_reach_the_configuration(monkeypatch, tmp_path, parallel):
    cfg = _cfg(tmp_path, ["a.sim", "b.sim"], [_column()], [_period_column()])
    result = _run(monkeypatch, cfg, parallel)["orcaflex_post_process"]

    assert [entry["file_name"] for entry in result["time_series"]] == ["a.sim", "b.sim"]
    for entry, stem in zip(result["time_series"], "ab"):
        (group,) = entry["time_series"]["groups"]
        assert group == {"label": "ts", "data": str(tmp_path / f"{stem}_ts.csv")}
    assert result["summary"]["groups"] == [
        {"data": str(tmp_path / "case_s.csv"), "label": "s"}
    ]
    assert pd.read_csv(tmp_path / "case_s.csv")["tension"].tolist() == [3.0, 3.0]
    assert result["failed_files"] == []


def test_linked_statistics_keep_the_other_records(tmp_path, monkeypatch):
    monkeypatch.setattr(
        opp_linkedstatistics.ou, "add_basic_statistics_to_df", lambda df: df
    )
    cfg = _cfg(tmp_path, [], linked=True)
    cfg["Analysis"]["file_name_for_overwrite"] = str(tmp_path / "case")
    cfg["orcaflex_post_process"] = {"summary": {"groups": ["kept"]}}
    opp_linkedstatistics.OPPLinkedStatistics().save_linked_statistics(
        {"ls": pd.DataFrame({"value": [1.0]})}, cfg
    )
    assert cfg["orcaflex_post_process"]["summary"] == {"groups": ["kept"]}
    assert cfg["orcaflex_post_process"]["linked_statistics"]["groups"]


@pytest.mark.parametrize("parallel", [False, True])
def test_an_unread_column_fails_the_file_with_its_reason(monkeypatch, tmp_path, parallel):
    cfg = _cfg(
        tmp_path, ["a.sim"],
        [_column(), _column("wrong", Statistic_Type="StdDev")],
        [_period_column(), _period_column(label="lost", Variable="broken")],
    )
    with pytest.raises(opp.PostProcessFilesFailed) as caught:
        _run(monkeypatch, cfg, parallel)
    (failure,) = caught.value.failures
    assert "s/wrong: ValueError: unknown Statistic_Type 'StdDev'" in failure["error"]
    assert "ts/lost: no such variable" in failure["error"]
    # What could be read is saved, and the other cell is blank.
    saved = pd.read_csv(tmp_path / "case_s.csv")
    assert saved["tension"].tolist() == [3.0] and saved["wrong"].isna().all()
    (record,) = cfg["orcaflex_post_process"]["time_series"]
    assert record["not_evaluated"] == [
        {"group": "ts", "column": "lost", "reason": "no such variable"}
    ]


def test_cumulative_histograms_are_refused(monkeypatch, tmp_path):
    cfg = _cfg(tmp_path, ["a.sim"])
    cfg["orcaflex"]["postprocess"]["cummulative_histograms"] = {"flag": True}
    with pytest.raises(NotImplementedError, match="not evaluated"):
        _run(monkeypatch, cfg, False)


# -- Solve step ---------------------------------------------------------------------


class _Solver:
    """Records calls; a method named in ``fails`` raises."""

    def __init__(self, events, fails=()):
        self.events, self.fails = events, fails
        self.state = "InStaticState"

    def __getattr__(self, name):
        if name.startswith("_"):
            raise AttributeError(name)

        def call(*args, **kwargs):
            if name in self.fails:
                raise OSError("disk full")
            self.events.append((name, *args))

        return call


def _analysis(monkeypatch, input_files, fails=(), iterate=None, top=None, **flags):
    events = []
    monkeypatch.setattr(oca, "ORCAFLEX_AVAILABLE", True)
    monkeypatch.setattr(
        oca, "OrcFxAPI", SimpleNamespace(Model=lambda: _Solver(events, fails))
    )
    analysis = oca.OrcaFlexCustomAnalysis()
    settings = {"static": False, "simulation": False, "save_sim": True, "save_dat": False}
    settings.update(flags)
    if iterate is not None:
        settings["iterate"] = iterate
    analysis.cfg = {
        "file_management": {"input_files": input_files},
        "orcaflex": {"analysis": settings, "iterate": top or {}},
    }
    return analysis, events


@pytest.mark.parametrize(
    "flags, fails, message",
    [
        ({}, ("SaveSimulation",), "Saving the simulation of a.yml failed: disk full"),
        ({"save_dat": True}, ("SaveData",), "Saving the data file of a.yml failed: disk full"),
    ],
)
def test_a_failed_save_fails_the_run(monkeypatch, flags, fails, message):
    analysis, _ = _analysis(monkeypatch, {"yml": ["a.yml"]}, fails, **flags)
    with pytest.raises(RuntimeError, match=message):
        analysis.perform_simulations()


def test_every_file_type_is_run(monkeypatch):
    analysis, events = _analysis(
        monkeypatch, {"yml": ["a.yml"], "yml_orcaflex_check": [True], "dat": ["b.dat"]}
    )
    analysis.perform_simulations()
    assert [e[1] for e in events if e[0] == "LoadData"] == ["a.yml", "b.dat"]
    assert [e[1] for e in events if e[0] == "SaveSimulation"] == ["a.sim", "b.sim"]


@pytest.mark.parametrize("parallel", [False, True])
def test_inputs_that_overwrite_each_other_are_refused(monkeypatch, parallel):
    analysis, events = _analysis(monkeypatch, {"yml": ["a.yml"], "dat": ["a.dat"]})
    analysis.cfg["orcaflex"]["parallel"] = {"enabled": parallel}
    analysis.process_files_parallel = lambda *a: pytest.fail("started")
    with pytest.raises(ValueError, match="a.yml and a.dat"):
        analysis.perform_simulations()
    assert events == []


@pytest.mark.parametrize("input_files", [{}, {"yml": []}, {"yml": None}])
def test_a_run_without_input_files_is_refused(monkeypatch, input_files):
    analysis, _ = _analysis(monkeypatch, input_files)
    with pytest.raises(ValueError, match="No input files"):
        analysis.perform_simulations()


def test_a_script_only_run_needs_no_model_files(monkeypatch):
    analysis, events = _analysis(monkeypatch, {})
    analysis.cfg["default"] = {"Analysis": {"Analyze": {"file_type": "batch_script"}}}
    analysis.cfg["Analysis"] = {"input_files": {"with_ext": ["run.txt"]}}
    analysis.perform_simulations()
    assert events == [("ProcessBatchScript", "run.txt")]


def test_a_failed_clean_up_stops_before_the_solve(monkeypatch):
    analysis, events = _analysis(monkeypatch, {"yml": ["a.yml"]})
    analysis.cfg["orcaflex"]["analysis"]["UseCalculatedPositions_cfg"] = {
        "flag": True, "clean_StaleCalculatedPositions": True
    }
    monkeypatch.setattr(oca, "ymlInput", lambda name: {})
    with pytest.raises(RuntimeError, match="Cleaning stale data from a.yml failed"):
        analysis.perform_simulations()
    assert events == []


def test_the_analysis_refuses_cumulative_histograms(monkeypatch):
    analysis, events = _analysis(monkeypatch, {"yml": ["a.yml"]})
    analysis.cfg["default"] = {"postprocess": {"cummulative_histograms": {"flag": True}}}
    with pytest.raises(NotImplementedError, match="not evaluated"):
        analysis.perform_simulations()
    assert events == []


# -- Iterate settings -----------------------------------------------------------------


def _places(analysis=None, top=None, column=None):
    cfg = {"orcaflex": {"analysis": {}}}
    if analysis is not None:
        cfg["orcaflex"]["analysis"]["iterate"] = analysis
    if top is not None:
        cfg["orcaflex"]["iterate"] = top
    if column is not None:
        cfg["default"] = {"Analysis": {"Analyze": {"iterate": {"column": column}}}}
    return cfg


def test_iterate_settings_are_merged_from_the_three_places():
    settings = iterate_settings(
        _places({"flag": True, "to_target_value": True}, {"rerun": False}, {"Variable": "x"})
    )
    assert settings == {
        "flag": True, "to_target_value": True, "rerun": False, "column": {"Variable": "x"}
    }
    assert iterate_settings({"orcaflex": {}}) == {"flag": False, "to_target_value": False}


def test_iterate_settings_that_disagree_are_refused():
    cfg = _places({"flag": False}, {"flag": True})
    with pytest.raises(ValueError, match="orcaflex.analysis.iterate but True in orcaflex.iterate"):
        iterate_settings(cfg)
    with pytest.raises(ValueError, match="state it once"):
        orcaflex_analysis.OrcaflexAnalysis().router(cfg)


def test_iterating_files_are_not_sent_to_workers_that_do_not_iterate(monkeypatch):
    column = {"ObjectName": "Umbilical", "Variable": "Effective Tension"}
    analysis, _ = _analysis(
        monkeypatch, {"yml": ["a.yml", "b.yml"]},
        iterate={"flag": True, "to_target_value": True}, top={"column": column},
    )
    analysis.cfg["orcaflex"]["parallel"] = {"enabled": True}
    analysis.cfg["default"] = {"Analysis": {"Analyze": {"file_type": "yml"}}}
    analysis.process_files_parallel = lambda *a: pytest.fail("not iterated")
    analysis.run_static_analysis = lambda name, model: (model, True)
    seen = []
    analysis.iterate_to_target_value = lambda model, cfg: seen.append(
        (cfg["filename_without_ext"], cfg["iterate"]["column"])
    )
    analysis.perform_simulations()
    assert seen == [("a", column), ("b", column)]


def test_a_missing_iterate_column_is_refused_before_any_solve(monkeypatch):
    analysis, events = _analysis(
        monkeypatch, {"yml": ["a.yml"]}, iterate={"flag": True, "to_target_value": True}
    )
    with pytest.raises(ValueError, match="iterate.column is missing"):
        analysis.perform_simulations()
    assert events == []


# -- Vessel import --------------------------------------------------------------------


def _vessel_cfg(root, **settings):
    settings.setdefault("input_program", "aqwa")
    group = {
        "input_file": "vessel.lis", "output_template": "template.dat",
        "output_file": "out.dat", "vt_names": ["VT1"], "multibodyGroupName": "MB",
    }
    return {
        "Analysis": {"analysis_root_folder": str(root)},
        "orcaflex": {"preprocess": {"load_vessel": settings}},
        "preprocess": {"load_vessel": {"groups": [group]}},
    }


@pytest.mark.parametrize("key", ["input_program", "input_prgram"])
def test_vessel_import_ignores_the_process_arguments(monkeypatch, tmp_path, key):
    monkeypatch.setattr(sys, "argv", ["prog", "--unrelated", "x", "y"])
    for name in ("vessel.lis", "template.dat"):
        (tmp_path / name).write_text("")
    saved = []

    class Model:
        def __init__(self, path, threadCount):
            pass

        def ImportVesselTypeData(self, *args, **kwargs):
            return True, ""

        def SaveData(self, path):
            saved.append(path)

    names = (
        "iftAQWA vdtStructure vdtLoadRAOs vdtStiffnessAddedMassDamping "
        "vdtDisplacementRAOs vdtNewmanQTFs vdtFullQTFs"
    ).split()
    api = SimpleNamespace(
        Model=Model, VesselTypeDataDiffractionImportBodyMap=lambda *a: a,
        **dict.fromkeys(names, 0),
    )
    monkeypatch.setattr(load_vessel, "OrcFxAPI", api)
    monkeypatch.setattr(load_vessel.orcaflex_api, "available", lambda: True)
    cfg = _vessel_cfg(tmp_path, input_program=None)
    cfg["orcaflex"]["preprocess"]["load_vessel"] = {key: "aqwa"}
    load_vessel.LoadVessel().router(cfg)
    assert saved == [str(tmp_path / "out.dat")]


def test_vessel_import_names_the_missing_file(tmp_path):
    with pytest.raises(Exception, match="File not found: vessel.lis"):
        load_vessel.LoadVessel().router(_vessel_cfg(tmp_path))
    (tmp_path / "vessel.lis").write_text("")
    with pytest.raises(Exception, match="import not found: template.dat"):
        load_vessel.LoadVessel().router(_vessel_cfg(tmp_path))


def test_vessel_import_refuses_what_it_cannot_do(tmp_path):
    with pytest.raises(ValueError, match="'wamit' is not supported"):
        load_vessel.LoadVessel().router(_vessel_cfg(tmp_path, input_program="wamit"))
    with pytest.raises(ValueError, match="no groups"):
        load_vessel.LoadVessel().router(_vessel_cfg(tmp_path, groups=[]))


def test_quoted_false_cannot_enable_overwrite():
    with pytest.raises(ValueError, match="overwrite_data"):
        iterate_settings(_places({}, {"flag": True, "rerun": True, "overwrite_data": "false"}))


def test_linked_and_summary_paths_are_distinct(tmp_path, monkeypatch):
    cfg = _cfg(tmp_path, [], [_column()], linked=True)
    monkeypatch.setattr(opp_linkedstatistics.ou, "add_basic_statistics_to_df", lambda df: df)
    opp.opp_summary.save_summary({"T": pd.DataFrame({"max": [900]})}, cfg)
    opp.opp_ls.save_linked_statistics({"T": pd.DataFrame({"max": [400]})}, cfg)
    for block, expected in [("summary", 900), ("linked_statistics", 400)]:
        path = cfg["orcaflex_post_process"][block]["groups"][0]["data"]
        assert pd.read_csv(path)["max"][0] == expected


def test_duplicate_linked_groups():
    group = {"Label": "T", "Columns": []}
    with pytest.raises(ValueError, match="duplicate"):
        opp.opp_ls.get_linked_statistics({"linked_statistics_settings": {"groups": [group, group]}}, {}, "a.sim")


def test_expanded_summary_without_statistics(tmp_path, monkeypatch):
    cfg = _cfg(tmp_path, ["a.sim"])
    cfg.orcaflex["postprocess"]["summary"] = {"flag": True}
    cfg["parameters"] = {"VarNames": {"Line": ["Bend radius"]}}
    monkeypatch.setattr(_Results, "_read", lambda self, variable: pd.Series([10, 20]))
    opp.OrcaFlexPostProcess().get_cfg_with_expanded_postprocess(cfg, ["Riser"])
    _run(monkeypatch, cfg, False)
    assert pd.read_csv(tmp_path / "case_Bend radius.csv")["Riser"][0] == 20


@pytest.mark.parametrize("parallel", [True, False])
def test_repeated_simulation_stems_refused_before_writes(tmp_path, monkeypatch, parallel):
    cfg = _cfg(tmp_path, ["east/run.sim", "west/run.sim"], series=[_period_column()])
    with pytest.raises(ValueError, match="collision"):
        _run(monkeypatch, cfg, parallel)
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize("labels", [["T", "T"], ["time"]])
def test_history_labels(tmp_path, labels):
    cfg = _cfg(tmp_path, [], series=[_column(label) for label in labels])
    cfg["orcaflex_post_process"] = {}
    with pytest.raises(ValueError, match="label"):
        opp.opp_ts.get_time_series_data(cfg, MODEL, "a.sim")


@pytest.mark.parametrize("labels", [["T", "T"], ["start_time"]])
def test_summary_labels(tmp_path, labels):
    cfg = _cfg(tmp_path, [], summary=[_column(label) for label in labels])
    with pytest.raises(ValueError, match="label"):
        opp.opp_summary.get_summary_for_file(cfg, MODEL, "a.sim")


@pytest.mark.parametrize("period", [0, [0], np.int32(0)])
def test_single_time_history(tmp_path, monkeypatch, period):
    cfg = _cfg(tmp_path, ["a.sim"], series=[_column(SimulationPeriod=period)])
    monkeypatch.setattr(_Model, "SampleTimes", lambda self, p: [p[0]])
    monkeypatch.setattr(_Results, "_read", lambda self, var: [100])
    _run(monkeypatch, cfg, False)
    assert pd.read_csv(tmp_path / "a_ts.csv").values.tolist() == [[0, 100]]


@pytest.mark.parametrize("values,times", [([200, 210], [10, 11]), ([100, float("nan")], [0, 1]), ([], [])])
def test_history_failure_record(tmp_path, monkeypatch, values, times):
    cfg = _cfg(tmp_path, [], series=[_column("A"), _column("B")])
    cfg["orcaflex_post_process"] = {}
    reads = iter([([100, 110], [0, 1]), (values, times)])
    monkeypatch.setattr(opp.opp_ts, "get_time_series_from_orcaflex_run", lambda *_: next(reads))
    result = opp.opp_ts.get_time_series_data(cfg, MODEL, "a.sim")
    assert result["not_evaluated"][0]["column"] == "B"
    saved = pd.read_csv(tmp_path / "a_ts.csv")
    assert saved["time"].tolist() == [0, 1] and saved["B"].isna().all()


def test_empty_history_cannot_replace_results(tmp_path, monkeypatch):
    cfg = _cfg(tmp_path, [], series=[_column()])
    cfg["orcaflex_post_process"] = {}
    monkeypatch.setattr(opp.opp_ts, "get_time_series_from_orcaflex_run", lambda *_: ([], []))
    record = opp.opp_ts.get_time_series_data(cfg, MODEL, "a.sim")
    assert record["not_evaluated"][0]["column"] == "tension"
    assert not list(tmp_path.glob("*.csv"))


def test_summary_and_linked_cannot_share_a_file(tmp_path, monkeypatch):
    # Review round 2, point 1: summary "linked_T" and linked "T" both mapped to
    # case_linked_T.csv, and the 400 kN linked result replaced the 900 kN summary.
    cfg = _cfg(tmp_path, [], linked=True)
    monkeypatch.setattr(opp_linkedstatistics.ou, "add_basic_statistics_to_df", lambda df: df)
    opp.opp_summary.save_summary({"linked_T": pd.DataFrame({"max": [900]})}, cfg)
    with pytest.raises(ValueError, match="collision"):
        opp.opp_ls.save_linked_statistics({"T": pd.DataFrame({"max": [400]})}, cfg)
    assert pd.read_csv(tmp_path / "case_linked_T.csv")["max"][0] == 900
    assert "linked_statistics" not in cfg["orcaflex_post_process"]


@pytest.mark.parametrize("parallel", [False, True])
def test_export_collisions_across_types_refused_before_writes(tmp_path, monkeypatch, parallel):
    cfg = _cfg(tmp_path, ["case.sim"], [_column()], [_period_column()], linked=True)
    cfg["summary_settings"]["groups"][0]["Label"] = "linked_T"
    cfg["linked_statistics_settings"] = {"groups": [{"Label": "T", "Columns": []}]}
    with pytest.raises(ValueError, match="collision"):
        _run(monkeypatch, cfg, parallel)
    assert not list(tmp_path.glob("*.csv"))
    # A time-series group can also land on a summary file: case.sim + "s".
    cfg = _cfg(tmp_path, ["case.sim"], [_column()], [_period_column()])
    cfg["time_series_settings"]["groups"][0]["Label"] = "S"
    with pytest.raises(ValueError, match="collision"):
        _run(monkeypatch, cfg, parallel)
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize("first, label", [("linked", "linked_T"), ("summary", "s")])
def test_direct_time_series_save_cannot_replace_recorded_exports(tmp_path, monkeypatch, first, label):
    # Review round 3, point 2: linked "T" (900 kN) wrote case_linked_T.csv; a direct
    # time-series save of case.sim with group "linked_T" (400, 410 kN) replaced it.
    cfg = _cfg(tmp_path, [], series=[_period_column()], linked=True)
    monkeypatch.setattr(opp_linkedstatistics.ou, "add_basic_statistics_to_df", lambda df: df)
    target = tmp_path / ("case_linked_T.csv" if first == "linked" else "case_s.csv")
    if first == "linked":
        opp.opp_ls.save_linked_statistics({"T": pd.DataFrame({"max": [900]})}, cfg)
    else:
        opp.opp_summary.save_summary({"s": pd.DataFrame({"max": [900]})}, cfg)
    cfg["time_series_settings"]["groups"][0]["Label"] = label
    monkeypatch.setattr(
        opp.opp_ts, "get_time_series_from_orcaflex_run", lambda *_: ([400.0, 410.0], [0.0, 1.0])
    )
    with pytest.raises(ValueError, match="collision"):
        opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")
    assert pd.read_csv(target)["max"].tolist() == [900]
    assert "time_series" not in cfg["orcaflex_post_process"]


@pytest.mark.parametrize("second", ["linked", "summary"])
def test_separate_saves_keep_earlier_destinations(tmp_path, monkeypatch, second):
    # Review round 4, point 3: linked "T" (900 kN), then linked "U" (500 kN), replaced
    # the record of case_linked_T.csv, and summary "linked_T" (400 kN) overwrote it.
    cfg = _cfg(tmp_path, [], linked=True)
    monkeypatch.setattr(opp_linkedstatistics.ou, "add_basic_statistics_to_df", lambda df: df)
    opp.opp_ls.save_linked_statistics({"T": pd.DataFrame({"max": [900]})}, cfg)
    opp.opp_ls.save_linked_statistics({"U": pd.DataFrame({"max": [500]})}, cfg)
    if second == "linked":
        with pytest.raises(ValueError, match="collision"):
            opp.opp_summary.save_summary({"linked_T": pd.DataFrame({"max": [400]})}, cfg)
    else:
        # The same holds for two summary saves followed by a linked save.
        opp.opp_summary.save_summary({"linked_V": pd.DataFrame({"max": [300]})}, cfg)
        opp.opp_summary.save_summary({"W": pd.DataFrame({"max": [200]})}, cfg)
        with pytest.raises(ValueError, match="collision"):
            opp.opp_ls.save_linked_statistics({"V": pd.DataFrame({"max": [100]})}, cfg)
        assert pd.read_csv(tmp_path / "case_linked_V.csv")["max"].tolist() == [300]
    assert pd.read_csv(tmp_path / "case_linked_T.csv")["max"].tolist() == [900]
    assert pd.read_csv(tmp_path / "case_linked_U.csv")["max"].tolist() == [500]
    linked = cfg["orcaflex_post_process"]["linked_statistics"]["groups"]
    assert sorted(Path(g["data"]).name for g in linked) == ["case_linked_T.csv", "case_linked_U.csv"]


def test_rewriting_a_group_keeps_one_record(tmp_path, monkeypatch):
    cfg = _cfg(tmp_path, [], linked=True)
    monkeypatch.setattr(opp_linkedstatistics.ou, "add_basic_statistics_to_df", lambda df: df)
    for value in (900, 950):
        opp.opp_ls.save_linked_statistics({"T": pd.DataFrame({"max": [value]})}, cfg)
    assert len(cfg["orcaflex_post_process"]["linked_statistics"]["groups"]) == 1
    assert pd.read_csv(tmp_path / "case_linked_T.csv")["max"].tolist() == [950]


@pytest.mark.parametrize("parallel", [False, True])
def test_batch_checks_recorded_paths_before_any_write(tmp_path, monkeypatch, parallel):
    cfg = _cfg(tmp_path, ["other.sim", "case.sim"], series=[_column()])
    monkeypatch.setattr(opp_linkedstatistics.ou, "add_basic_statistics_to_df", lambda df: df)
    opp.opp_ls.save_linked_statistics({"T": pd.DataFrame({"max": [900]})}, cfg)
    target = tmp_path / "case_linked_T.csv"
    before = target.read_bytes()
    cfg["time_series_settings"]["groups"][0]["Label"] = "linked_T"
    monkeypatch.setattr(_Results, "_read", lambda *_: [400, 410])

    with pytest.raises(ValueError, match="collision"):
        _run(monkeypatch, cfg, parallel)

    assert target.read_bytes() == before
    assert pd.read_csv(target)["max"].tolist() == [900]
    assert not (tmp_path / "other_linked_T.csv").exists()
    assert cfg["orcaflex_post_process"] == {
        "linked_statistics": {"groups": [{"data": str(target)}]}
    }


@pytest.mark.parametrize("parallel", [False, True])
def test_late_reserved_column_prevents_all_history_writes(tmp_path, monkeypatch, parallel):
    cfg = _cfg(tmp_path, ["case.sim"], series=[_column("load")])
    groups = cfg["time_series_settings"]["groups"]
    groups[0]["Label"] = "linked_T"
    groups.append({"Label": "B", "Columns": [_column("time")]})
    monkeypatch.setattr(_Results, "_read", lambda *_: [900, 910])

    with pytest.raises(opp.PostProcessFilesFailed, match="reserved label 'time'"):
        _run(monkeypatch, cfg, parallel)

    assert not list(tmp_path.glob("*.csv"))
    opp.opp_ls.save_linked_statistics({"T": pd.DataFrame({"load": [400]})}, cfg)
    assert pd.read_csv(tmp_path / "case_linked_T.csv")["load"].iloc[0] == 400


@pytest.mark.parametrize("invalid", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "bad", -1, 0.5,
])
def test_invalid_worker_index_cannot_write_history(tmp_path, monkeypatch, invalid):
    cfg = _cfg(tmp_path, ["case.sim"], series=[_column("load")])
    monkeypatch.setattr(opp.ou, "get_model_and_metadata", lambda file_name: MODEL)
    with pytest.raises((TypeError, ValueError), match="file_index"):
        opp.process_single_file(("case.sim", invalid, cfg))
    assert not list(tmp_path.glob("*.csv"))
    result = opp.process_single_file(("case.sim", np.int32(0), cfg))
    assert result["error"] is None
    assert result["time_series"]["file_name"] == "case.sim"


@pytest.mark.parametrize("invalid", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "bad",
])
def test_open_history_end_requires_finite_stop_time(tmp_path, monkeypatch, invalid):
    cfg = _cfg(tmp_path, [], series=[_period_column()])
    monkeypatch.setattr(opp.opp_ts, "get_time_series_from_orcaflex_run",
                        lambda *_: ([900, 910], [0, 1]))
    with pytest.raises((TypeError, ValueError), match="stop_time"):
        opp.opp_ts.get_time_series_data(cfg, dict(MODEL, stop_time=invalid), "case.sim")
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize("invalid", [np.bool_(True), np.timedelta64(1, "ns"), "1"])
def test_history_period_refuses_coercible_non_numbers(tmp_path, invalid):
    cfg = _cfg(tmp_path, [], series=[_column(SimulationPeriod=[0, invalid])])
    result = opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")
    assert result["not_evaluated"][0]["column"] == "tension"
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize("file_name", ["", "  ", "case\x00.sim"])
def test_malformed_simulation_path_cannot_write_history(tmp_path, file_name):
    cfg = _cfg(tmp_path, [], series=[_column()])
    with pytest.raises(ValueError, match="file_name"):
        opp.opp_ts.get_time_series_data(cfg, MODEL, file_name)
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize("route", ["direct", "sequential", "parallel"])
def test_late_write_failure_protects_completed_history(tmp_path, monkeypatch, route):
    cfg = _cfg(tmp_path, ["case.sim"], series=[_column("load")])
    groups = cfg["time_series_settings"]["groups"]
    groups[0]["Label"] = "linked_T"
    groups.append({"Label": "B", "Columns": [_column("load")]})
    monkeypatch.setattr(_Results, "_read", lambda *_: np.array([900, 910], dtype=np.int32))
    target = tmp_path / "case_linked_T.csv"
    (tmp_path / "case_B.csv").mkdir()  # The second CSV cannot be opened for writing.

    if route == "direct":
        with pytest.raises(OSError, match="case_B.csv"):
            opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")
    else:
        with pytest.raises(opp.PostProcessFilesFailed, match="case_B.csv"):
            _run(monkeypatch, cfg, route == "parallel")

    assert pd.read_csv(target)["load"].tolist() == [900, 910]
    before = target.read_bytes()
    with pytest.raises(ValueError, match="collision"):
        opp.opp_ls.save_linked_statistics({"T": pd.DataFrame({"load": [400]})}, cfg)
    assert target.read_bytes() == before
    (record,) = cfg["orcaflex_post_process"]["time_series"]
    assert record["time_series"]["groups"] == [{"label": "linked_T", "data": str(target)}]


@pytest.mark.parametrize("parallel", [False, True])
def test_batch_keeps_earlier_exports_once(tmp_path, monkeypatch, parallel):
    cfg = _cfg(tmp_path, ["case.sim"], series=[_column()])
    opp.opp_summary.save_summary({"s": pd.DataFrame({"max": [900]})}, cfg)
    group = cfg["time_series_settings"]["groups"][0]
    group["Label"] = "A"
    opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")
    group["Label"] = "B"
    _run(monkeypatch, cfg, parallel)

    block = cfg["orcaflex_post_process"]
    assert [r["time_series"]["groups"][0]["label"] for r in block["time_series"]] == ["A", "B"]
    assert block["summary"]["groups"][0]["data"] == str(tmp_path / "case_s.csv")
    for label in ("a", "b", "S"):
        group["Label"] = label
        with pytest.raises(ValueError, match="collision"):
            _run(monkeypatch, cfg, parallel)


@pytest.mark.parametrize("kind", ["summary", "linked_statistics"])
def test_batch_can_refresh_its_own_aggregate(tmp_path, monkeypatch, kind):
    cfg = _cfg(tmp_path, ["case.sim"], summary=[_column()] if kind == "summary" else None,
               linked=kind == "linked_statistics")
    if kind == "linked_statistics":
        cfg["linked_statistics_settings"] = {"groups": [{"Label": "s", "Columns": [_column()]}]}
        monkeypatch.setattr(opp_linkedstatistics.ou, "add_basic_statistics_to_df", lambda df: df)
        monkeypatch.setattr(opp.opp_ls, "get_linked_statistics_from_orcaflex_run",
                            lambda *_: {"variables": ["tension"], "values": [3]})
    for _ in range(2):
        _run(monkeypatch, cfg, False)
    (group,) = cfg["orcaflex_post_process"][kind]["groups"]
    assert pd.read_csv(group["data"])["tension"].tolist() == [3]


def test_separate_history_groups_use_actual_paths(tmp_path, monkeypatch):
    cfg = _cfg(tmp_path, [], series=[_column()])
    cfg["orcaflex"]["postprocess"]["time_series"]["csv_decimal"] = np.int32(2)
    cfg["orcaflex_post_process"] = {}
    group = cfg["time_series_settings"]["groups"][0]
    for label, values in (("A", [100, 110]), ("B", [200, 210])):
        group["Label"] = label
        monkeypatch.setattr(_Results, "_read", lambda *_, v=values: np.array(v, dtype=np.int32))
        opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")

    with pytest.raises(ValueError, match="collision"):
        opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")
    assert pd.read_csv(tmp_path / "case_A.csv")["tension"].tolist() == [100, 110]
    assert pd.read_csv(tmp_path / "case_B.csv")["tension"].tolist() == [200, 210]


@pytest.mark.parametrize("field", ["group", "column", "csv_decimal"])
@pytest.mark.parametrize("invalid", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "  ",
])
def test_history_refuses_invalid_export_settings(tmp_path, field, invalid):
    cfg = _cfg(tmp_path, [], series=[_column()])
    cfg["orcaflex_post_process"] = {}
    group = cfg["time_series_settings"]["groups"][0]
    if field == "csv_decimal":
        cfg.orcaflex["postprocess"]["time_series"][field] = invalid
    else:
        item = group if field == "group" else group["Columns"][0]
        item["Label"] = invalid
    with pytest.raises((ValueError, TypeError), match="label|csv_decimal"):
        opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")
    assert not list(tmp_path.glob("*.csv"))


@pytest.mark.parametrize("invalid", [
    [np.nan, np.nan], [None, None], [True, False], [np.bool_(False), 1],
    np.ma.masked_all(2), [np.timedelta64(1, "s"), 2], [np.datetime64("2026-01-01")] * 2,
    [1 + 0j, 2], ["bad", "data"],
])
@pytest.mark.parametrize("bad_times", [False, True])
def test_unwritten_history_does_not_reserve_a_path(tmp_path, monkeypatch, invalid, bad_times):
    cfg = _cfg(tmp_path, [], series=[_column()])
    cfg["orcaflex_post_process"] = {}
    times = np.array([0, 1], dtype=np.int32)
    values = np.array([100, 110], dtype=np.int32)
    reads = iter([(values, invalid) if bad_times else (invalid, times), (values, times)])
    monkeypatch.setattr(opp.opp_ts, "get_time_series_from_orcaflex_run", lambda *_: next(reads))
    failed = opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")
    assert failed["not_evaluated"][0]["column"] == "tension"
    assert failed["time_series"]["groups"] == []
    assert not (tmp_path / "case_ts.csv").exists()

    opp.opp_ts.get_time_series_data(cfg, MODEL, "case.sim")
    assert pd.read_csv(tmp_path / "case_ts.csv").values.tolist() == [[0, 100], [1, 110]]
