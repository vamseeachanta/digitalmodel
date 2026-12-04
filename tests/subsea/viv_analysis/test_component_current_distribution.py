"""Synthetic probability and eigenvector regressions for VIV audit items 21, 22, 33."""

from copy import deepcopy
import importlib
import sys
from types import ModuleType, SimpleNamespace

import matplotlib
import pandas as pd
import pytest

matplotlib.use("Agg")


@pytest.fixture(params=["subsea", "infrastructure"])
def component_class(request):
    module = {
        "subsea": "digitalmodel.subsea.viv_analysis.viv_analysis_components",
        "infrastructure": (
            "digitalmodel.infrastructure.base_solvers.viv.viv_analysis_components"
        ),
    }[request.param]
    return importlib.import_module(module).VIVAnalysisComponents


class Config(dict):
    """Support the legacy configuration's mapping and attribute interfaces."""

    def __getattr__(self, name):
        try:
            return self[name]
        except KeyError as error:
            raise AttributeError(name) from error


@pytest.fixture
def current_case(component_class, tmp_path, monkeypatch):
    plotted = []
    saved = []

    class Visualization:
        def from_df_columns(self, frame, settings):
            # Capture the actual plotting boundary, including stale config names.
            plotted.append((frame.copy(deep=True), deepcopy(settings)))

        def add_title_and_axis_labels(self):
            pass

        def add_legend(self):
            pass

        def save_and_close(self):
            saved.append(True)

    common = ModuleType("common")
    common.__path__ = []
    monkeypatch.setitem(sys.modules, "common", common)
    for name in (
        "common.visualizations",
        "digitalmodel.infrastructure.utils.visualization.visualizations",
    ):
        module = ModuleType(name)
        module.Visualization = Visualization
        monkeypatch.setitem(sys.modules, name, module)

    settings = {
        kind: [{
            "title": kind,
            "file_suffix": kind,
            "y": ["exceedance" if kind == "non_exceedance" else "non_exceedance"],
            "ylabel": "Exceedance (%)",
        }]
        for kind in ("exceedance", "non_exceedance")
    }
    cfg = Config(
        current_data={"plot": settings, "from_xlsx": [{"label": "synthetic"}]},
        Analysis={"result_folder": str(tmp_path) + "/", "file_name": "current"},
    )
    component = component_class(cfg)
    # Nonsequential indices and reversed rows exercise label alignment after sorting.
    component.current_data = [pd.DataFrame({
        "depth": [0, 0, 10, 10],
        "current_speed": [2., 1., .5, .25],
        "probability": [.1, .9, .1, .9],
        "current_profile_id": ["rare", "common", "rare", "common"],
    }, index=[19, 3, 27, 8])]
    return SimpleNamespace(
        component=component, plotted=plotted, saved=saved,
        output=tmp_path, original=deepcopy(cfg),
    )


@pytest.mark.parametrize("kind", ["exceedance", "non_exceedance"])
def test_current_probability_endpoints(current_case, kind):
    case = current_case
    getattr(case.component, "plot_current_" + kind)()
    frame, settings = case.plotted[0]
    # Both conventions include the observation at the threshold.
    expected = {1.: 1., 2.: .1} if kind == "exceedance" else {1.: .9, 2.: 1.}
    assert kind in frame.columns
    assert frame.set_index("current_speed")[kind].to_dict() == pytest.approx(expected)
    assert frame.current_speed.tolist() == (
        [2., 1.] if kind == "exceedance" else [1., 2.]
    )
    assert settings["title"] == kind
    assert settings["y"] == [kind]
    assert frame[settings["y"]].columns.tolist() == [kind]
    assert "probability" in settings["ylabel"].lower()
    assert "%" not in settings["ylabel"]
    assert settings["file_name"].endswith(f"current_{kind}.png")
    exported = pd.read_csv(case.output / f"current_{kind}_0.csv")
    pd.testing.assert_frame_equal(exported[frame.columns], frame.reset_index(drop=True))
    assert case.component.cfg == case.original
    assert len(case.saved) == 1


@pytest.mark.parametrize("kind", ["exceedance", "non_exceedance"])
def test_current_tied_speeds_include_all_probability(current_case, kind):
    case = current_case
    case.component.current_data = [pd.DataFrame({
        "depth": [0, 0, 0], "current_speed": [1., 2., 2.],
        "probability": [.6, .1, .3], "current_profile_id": ["a", "b", "c"],
    })]
    getattr(case.component, "plot_current_" + kind)()
    frame, _ = case.plotted[0]
    expected = [.4, .4] if kind == "exceedance" else [1., 1.]
    assert kind in frame.columns
    assert frame.loc[frame.current_speed == 2., kind].tolist() == pytest.approx(expected)


@pytest.mark.parametrize("kind", ["exceedance", "non_exceedance"])
def test_current_requested_reference_depth(current_case, kind):
    case = current_case
    original = case.component.current_data[0].copy(deep=True)
    getattr(case.component, "plot_current_" + kind)(reference_depth=10)
    frame, _ = case.plotted[0]
    assert frame.depth.tolist() == [10, 10]
    assert sorted(frame.current_speed) == [.25, .5]
    exported = pd.read_csv(case.output / f"current_{kind}_0.csv")
    assert exported.depth.tolist() == [10, 10]
    pd.testing.assert_frame_equal(case.component.current_data[0], original)


@pytest.mark.parametrize("kind", ["exceedance", "non_exceedance"])
def test_current_unavailable_reference_depth(current_case, kind):
    case = current_case
    with pytest.raises(ValueError, match="reference depth.*99"):
        getattr(case.component, "plot_current_" + kind)(reference_depth=99)
    assert case.plotted == []
    assert case.saved == []
    assert not list(case.output.glob("*.csv"))


def test_modal_peak_curvature_sign_invariance(component_class, tmp_path):
    modal_file = tmp_path / "modes.txt"
    # Paired eigenvectors, mixed signed extrema, ties and a zero mode.
    curvatures = [[0., -2., 0.], [0., 2., 0.], [1., -3., 2.],
                  [-1., 3., -2.], [-2., 2., 0.], [0., 0., 0.]]
    lines = [f"{len(curvatures)} 3"]
    lines.extend(f"{mode} 6.283185307179586" for mode in range(1, 7))
    lines.extend(
        f"{mode} {node} 0 0 {curvature} 0"
        for mode, values in enumerate(curvatures, 1)
        for node, curvature in enumerate(values)
    )
    modal_file.write_text("\n".join(lines) + "\n", encoding="utf-8")
    component = component_class(Config(
        modal_sets=[{"io": str(modal_file), "label": "synthetic"}],
        model_state_information={"from_dict": {"model_length": 10., "model_start": 0.}},
    ))
    component.modal_analysis()
    summary = component.ModesSummarydfArray[0]
    assert summary["Mode Curvature"].tolist() == [2., 2., 3., 3., 2., 0.]
    assert summary["Mode Curvature Signed"].tolist() == [-2., 2., -3., 3., -2., 0.]
    assert summary["Mode Curvature Node Number"].tolist() == [1, 1, 1, 1, 0, 0]
    assert component.ModalSolutiondfArray[0]["Mode Curvature"].tolist() == [
        value for values in curvatures for value in values
    ]
