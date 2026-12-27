"""Orcina 10.2a Code checks, RangeGraphResult and annual exposure examples."""

import sys
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex import orcaflex_api as api
from digitalmodel.solvers.orcaflex.orcaflex_analysis_components import OrcaFlexAnalysis


class Config(dict):
    __getattr__ = dict.__getitem__


@pytest.fixture
def campaign(monkeypatch):
    monkeypatch.setitem(
        sys.modules,
        "OrcFxAPI",
        SimpleNamespace(DLLVersion=lambda: "10.2a", SpecifiedPeriod=lambda: None),
    )
    column = dict(
        Variable="Tension",
        AdditionalData=["Max"],
        Label=["Max"],
        Command="Range Graph",
        SimulationPeriod=[],
        ArcLength=[],
    )
    cfg = Config(
        default={
            "Analysis": {"RangeGraph": {"flag": False}, "time_series": {"flag": True}},
            "rain_flow": {"bins": 1, "range": [0, 10]},
        },
        Files={
            "data_source": "yml",
            "data": [
                dict(
                    Name="one.yml",
                    ObjectName="L1",
                    SimulationDuration=3600,
                    ProbabilityRatio=0.25,
                    Label="LC1",
                )
            ],
        },
        Analysis={"input_files": {"no_ext": ["one"]}},
        time_series=[{"Label": "stress"}],
        Summary=[{"Columns": [column]}],
        RangeGraph=[column],
    )
    run = OrcaFlexAnalysis(cfg)
    run.get_simulation_filenames()
    run.HistogramAllFiles = [[np.array([4])]]
    run.histogram_labels = ["stress"]
    return run


def results(run, graph, summary=False):
    model = {"L1": SimpleNamespace(RangeGraph=lambda *args, **kwargs: graph)}
    if summary:
        return run.postProcessSummary(
            model, pd.DataFrame(), 0, "one", "L1", "one.sim", 0
        )
    return run.postProcessRange(model, run.cfg, "L1")[0]


@pytest.mark.parametrize(
    "version, peak", [("10.1b", 1.20), ("10.2a", 1.44), ("11.6b", 1.44)]
)
def test_method_one(campaign, version, peak):
    sys.modules["OrcFxAPI"].DLLVersion = lambda: version
    variable = "API STD 2RD Method 1"
    campaign.cfg.RangeGraph[0]["Variable"] = variable
    graph = SimpleNamespace(X=[0, 1], Max=[1.21, 1.44])
    assert results(campaign, graph)[variable].max() == pytest.approx(peak)
    assert results(campaign, graph, True).Max.iloc[0] == pytest.approx(peak)


def test_missing_case_blocks_totals(campaign):
    campaign.cfg.Files["data"].append(
        dict(campaign.cfg.Files["data"][0], Name="two.yml")
    )
    campaign.get_simulation_filenames()
    campaign.get_model_from_filename = lambda file_name: (
        {} if file_name == "one.yml" else None
    )
    campaign.post_process_histograms = lambda *args: [np.array([4])]
    campaign.postProcessRange = lambda *args: [120]
    campaign.cfg["Summary"] = []
    with pytest.raises(RuntimeError, match="two.yml"):
        campaign.postProcess()


@pytest.mark.parametrize("summary", [False, True])
def test_unknown_line(campaign, summary):
    campaign.cfg.RangeGraph[0]["ObjectName"] = "L22"
    with pytest.raises(KeyError, match="L22"):
        results(campaign, SimpleNamespace(X=[0], Max=[120]), summary)


def test_range_columns(campaign):
    campaign.cfg.RangeGraph[0]["AdditionalData"] = ["Max", "Min"]
    table = results(campaign, SimpleNamespace(X=[0, 1], Max=[100, 120], Min=[60, 80]))
    assert list(table.Tension) == list(table["Tension Max"]) == [100, 120]
    assert list(table["Tension Min"]) == [60, 80]


def test_summary_deviation(campaign):
    labels = ["Min", "StdDev"]
    campaign.cfg.RangeGraph[0].update(AdditionalData=labels, Label=labels)
    graph = SimpleNamespace(X=[0], Min=[10], StdDev=[30])
    assert results(campaign, graph, True).StdDev.iloc[0] == np.std([10, 70])


@pytest.mark.parametrize(
    "seconds, probability",
    [
        (-3600, 0.25),
        (0, 0.25),
        (True, 0.25),
        (np.inf, 0.25),
        (3600, 25),
        (3600, np.nan),
        (3600, False),
        (3600, -0.1),
        (np.timedelta64(3600, "s"), 0.25),
        ("3600", 0.25),
        (3600, None),
        (3600, 0.25 + 0j),
    ],
)
def test_exposure(campaign, seconds, probability):
    campaign.simulation_SimulationDuration[0] = seconds
    campaign.simulation_ProbabilityRatio[0] = probability
    with pytest.raises((TypeError, ValueError)):
        campaign.prepare_histogram_bins_for_output()


def test_ratio_histogram(campaign):
    campaign.generate_cummulative_histograms()
    assert campaign.file_label_array[0] == "LC1"
    assert campaign.all_histogram_file_dfs[1].stress.item() == 4 * 8766 * 0.25


@pytest.mark.parametrize("requested", ["11.6c", "11.60"])
def test_unavailable_build(monkeypatch, tmp_path, requested):
    dll = tmp_path / "solver.dll"
    dll.touch()
    monkeypatch.delitem(sys.modules, "OrcFxAPI", raising=False)
    monkeypatch.setattr(api, "_record", None)
    monkeypatch.setattr(api, "installed_versions", lambda: {"11.6": str(dll)})
    fake = SimpleNamespace(setLibPath=lambda path: None, DLLVersion=lambda: "11.6b")
    monkeypatch.setattr(api.importlib, "import_module", lambda name: fake)
    with pytest.raises(api.OrcaFlexVersionUnavailableError):
        api.configure(requested)
    if requested == "11.6c":
        with pytest.raises(api.OrcaFlexVersionUnavailableError):
            api.api()


def test_full_campaign_totals(campaign):
    campaign.cfg.Files["data"][0]["ProbabilityRatio"] = 0.5
    campaign.cfg.Files["data"].append(
        dict(campaign.cfg.Files["data"][0], Name="two.yml", Label="LC2")
    )
    campaign.get_simulation_filenames()

    def load(file_name):
        peak = 120 if file_name == "one.yml" else 240
        graph = SimpleNamespace(X=[0], Max=[peak])
        return {"L1": SimpleNamespace(RangeGraph=lambda *args, **kwargs: graph)}

    campaign.get_model_from_filename = load
    campaign.post_process_histograms = lambda *args: [
        np.array([(4, 12)[campaign.fileIndex]])
    ]
    campaign.postProcess()
    campaign.generate_cummulative_histograms()
    assert campaign.SummaryDFAllFiles[0].Max.max() == 240
    assert campaign.all_histogram_file_dfs[2].stress.item() == (4 + 12) * 0.5 * 8766


@pytest.mark.parametrize("requested", ["11.6", "11.6b"])
def test_matching_build(monkeypatch, tmp_path, requested):
    dll = tmp_path / "solver.dll"
    dll.touch()
    monkeypatch.delitem(sys.modules, "OrcFxAPI", raising=False)
    monkeypatch.setattr(api, "_record", None)
    monkeypatch.setattr(api, "installed_versions", lambda: {"11.6": str(dll)})
    fake = SimpleNamespace(setLibPath=lambda path: None, DLLVersion=lambda: "11.6b")
    monkeypatch.setattr(api.importlib, "import_module", lambda name: fake)
    assert api.configure(requested)["resolved_version"] == "11.6b"
    assert api.api() is fake


@pytest.mark.parametrize("complete", [False, True])
def test_paused_run_blocks_totals(campaign, monkeypatch, tmp_path, complete):
    # Review round 2, point 1: SimulationStopped also covers a paused run.
    monkeypatch.chdir(tmp_path)
    (tmp_path / "one.sim").touch()
    campaign.loadSimulation = lambda name: SimpleNamespace(
        state="SimulationStopped", simulationComplete=complete
    )
    campaign.post_process_histograms = lambda *args: [np.array([4])]
    campaign.postProcessRange = lambda *args: []
    campaign.cfg["Summary"] = []
    if not complete:
        with pytest.raises(RuntimeError, match="one.yml"):
            campaign.postProcess()
        return
    campaign.postProcess()
    campaign.generate_cummulative_histograms()
    # 4 half-cycles in 3,600 s for a year of 8,766 h at probability 0.25.
    assert campaign.all_histogram_file_dfs[1].stress.item() == 4 * 8766 * 0.25


def time_history(run, version, samples, statistics):
    sys.modules["OrcFxAPI"].DLLVersion = lambda: version
    column = run.cfg.RangeGraph[0]
    column.update(
        Command="TimeHistory",
        Variable="API STD 2RD Method 1",
        AdditionalData=statistics,
        Label=statistics,
    )
    model = {"L1": SimpleNamespace(TimeHistory=lambda *args, **kwargs: samples)}
    return run.postProcessSummary(model, pd.DataFrame(), 0, "one", "L1", "one.sim", 0)


@pytest.mark.parametrize(
    "version, samples",
    [
        ("10.1b", [0.04, 0.36]),
        ("10.1b", np.array([0.04, 0.36], dtype=np.float32)),
        ("10.2a", [0.2, 0.6]),
    ],
)
def test_method_one_history(campaign, version, samples):
    # Review round 2, point 5: legacy samples are squares, so roots come first.
    table = time_history(campaign, version, samples, ["StdDev", "Max", "Mean"])
    # Unity checks [0.2, 0.6]: population deviation 0.2, peak 0.6, mean 0.4.
    assert table.StdDev.iloc[0] == pytest.approx(0.2)
    assert table.Max.iloc[0] == pytest.approx(0.6)
    assert table.Mean.iloc[0] == pytest.approx(0.4)


@pytest.mark.parametrize("bad", [np.nan, -0.04, np.inf])
def test_method_one_bad_history(campaign, bad):
    with pytest.raises(ValueError):
        time_history(campaign, "10.1b", [0.04, bad], ["Max"])


@pytest.mark.parametrize(
    "statistic, curve",
    [
        ("Max", [240, np.nan]),
        ("Max", None),
        ("Max", [240, None]),
        ("StdDev", None),
        ("StdDev", [30, np.nan]),
        ("Max", np.array([240, 1], dtype="timedelta64[s]")),
        ("Max", [240, True]),
    ],
)
def test_incomplete_station_result(campaign, statistic, curve):
    # Review round 3, point 1: np.max of [240, NaN] is NaN, and the campaign
    # maximum then skips that file and reports the other file's 120 kN.
    campaign.cfg.RangeGraph[0].update(AdditionalData=[statistic], Label=[statistic])
    graph = SimpleNamespace(X=[0, 1], **{statistic: curve})
    with pytest.raises(ValueError, match=f"Tension {statistic}"):
        results(campaign, graph, True)


def test_campaign_maximum_needs_every_station(campaign):
    campaign.cfg.Files["data"].append(
        dict(campaign.cfg.Files["data"][0], Name="two.yml", Label="LC2")
    )
    campaign.get_simulation_filenames()

    def load(file_name):
        curve = [110, 120] if file_name == "one.yml" else [240, np.nan]
        graph = SimpleNamespace(X=[0, 1], Max=curve)
        return {"L1": SimpleNamespace(RangeGraph=lambda *args, **kwargs: graph)}

    campaign.get_model_from_filename = load
    campaign.post_process_histograms = lambda *args: [np.array([4])]
    with pytest.raises(ValueError, match="Tension Max"):
        campaign.postProcess()


def test_complete_stations_keep_int32(campaign):
    graph = SimpleNamespace(X=[0, 1], Max=np.array([110, 240], dtype=np.int32))
    assert results(campaign, graph, True).Max.iloc[0] == 240


def two_stress_channels(run):
    run.cfg.Files["data"][0]["ProbabilityRatio"] = 0.5
    run.cfg.Files["data"].append(
        dict(run.cfg.Files["data"][0], Name="two.yml", Label="LC2")
    )
    run.get_simulation_filenames()
    run.HistogramAllFiles = [[np.array([4]), np.array([12])]] * 2


def test_shared_channel_label(campaign):
    # Review round 3, point 4: one label summed 2 x (4 + 12) x 8,766 x 0.5 =
    # 140,256 half-cycles/yr instead of 35,064 and 105,192 per channel.
    two_stress_channels(campaign)
    campaign.histogram_labels = ["stress", "stress"]
    with pytest.raises(ValueError, match="more than one channel"):
        campaign.generate_cummulative_histograms()


def test_separate_channel_totals(campaign):
    two_stress_channels(campaign)
    campaign.histogram_labels = ["stress A", "stress B"]
    campaign.generate_cummulative_histograms()
    total = campaign.all_histogram_file_dfs[2]
    assert total["stress A"].item() == 4 * 8766 * 0.5 * 2 == 35064
    assert total["stress B"].item() == 12 * 8766 * 0.5 * 2 == 105192


@pytest.mark.parametrize("labels", [["stress", "stress"], ["stress", None], ["", "b"], [1, 2]])
def test_channel_labels_checked_before_reading(campaign, labels):
    campaign.cfg["time_series"] = [{"Label": label} for label in labels]
    campaign.get_histogram_object_from_orcaflex_run = lambda *args: pytest.fail("read")
    with pytest.raises(ValueError, match="Label"):
        campaign.post_process_histograms({}, "L1")


@pytest.mark.parametrize("empty", [[], np.array([], dtype=np.int32), ()])
@pytest.mark.parametrize("statistic", ["StdDev", "Max", "Mean"])
def test_empty_history_refused(campaign, empty, statistic):
    # Review round 4, point 1: np.std([]) is NaN, so the campaign maximum
    # skipped the empty case and reported the other case's 30.
    with pytest.raises(ValueError, match=f"{statistic} has no values"):
        time_history(campaign, "10.2a", empty, [statistic])


@pytest.mark.parametrize("statistic", ["Mean", "Max", "StdDev"])
def test_empty_range_refused(campaign, statistic):
    campaign.cfg.RangeGraph[0].update(AdditionalData=[statistic], Label=[statistic])
    graph = SimpleNamespace(X=[], **{statistic: []})
    with pytest.raises(ValueError, match=f"Tension {statistic} has no values"):
        results(campaign, graph, True)


def test_campaign_deviation_needs_every_case(campaign):
    # Case one [90, 150] has deviation 30; case two is empty.
    campaign.cfg.Files["data"].append(
        dict(campaign.cfg.Files["data"][0], Name="two.yml", Label="LC2")
    )
    campaign.get_simulation_filenames()
    column = campaign.cfg.RangeGraph[0]
    column.update(Command="TimeHistory", AdditionalData=["StdDev"], Label=["StdDev"])

    def load(file_name):
        samples = [90, 150] if file_name == "one.yml" else []
        return {"L1": SimpleNamespace(TimeHistory=lambda *args, **kwargs: samples)}

    campaign.get_model_from_filename = load
    campaign.post_process_histograms = lambda *args: [np.array([4])]
    campaign.postProcessRange = lambda *args: []
    with pytest.raises(ValueError, match="Tension StdDev has no values"):
        campaign.postProcess()
    assert np.std([90, 150]) == 30


def two_bins(run, label):
    run.cfg["default"]["rain_flow"] = {"bins": 2, "range": [0, 10]}
    run.HistogramAllFiles = [[np.array([4, 12])]]
    run.histogram_labels = [label]


def test_bins_label_refused(campaign):
    # Review round 4, point 7: a channel labelled "bins" replaced the bin
    # starts [0, 5] with its totals [8766, 26298].
    two_bins(campaign, "bins")
    with pytest.raises(ValueError, match="reserved"):
        campaign.generate_cummulative_histograms()


def test_bin_starts_kept(campaign):
    two_bins(campaign, "stress")
    campaign.generate_cummulative_histograms()
    total = campaign.all_histogram_file_dfs[1]
    assert list(total["bins"]) == [0, 5]
    # 4 and 12 half-cycles in 3,600 s, 8,766 h/yr, probability 0.25.
    assert list(total["stress"]) == [4 * 8766 * 0.25, 12 * 8766 * 0.25] == [8766, 26298]


def test_bins_label_checked_before_reading(campaign):
    campaign.cfg["time_series"] = [{"Label": "bins"}]
    campaign.get_histogram_object_from_orcaflex_run = lambda *args: pytest.fail("read")
    with pytest.raises(ValueError, match="reserved"):
        campaign.post_process_histograms({}, "L1")
