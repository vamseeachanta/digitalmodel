"""Synthetic probability and eigenvector regressions for VIV audit items 21, 22, 33."""

from copy import deepcopy
import importlib
from types import SimpleNamespace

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

    from digitalmodel.infrastructure.utils.visualization import visualizations

    monkeypatch.setattr(visualizations, "Visualization", Visualization)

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


@pytest.mark.parametrize("kind", ["exceedance", "non_exceedance"])
@pytest.mark.parametrize("ids", [
    ["a"], ["a", "a"], ["a", "b", "b"], ["a", None],
], ids=["missing", "duplicate-replaces-missing", "extra-duplicate", "unknown-id"])
def test_current_requires_one_row_per_profile(current_case, kind, ids):
    case = current_case
    profiles = ["a", "b", *ids]
    case.component.current_data = [pd.DataFrame({
        "depth": [0, 0] + [10] * len(ids),
        "current_speed": range(len(profiles)),
        "current_profile_id": profiles,
        "probability": [.4 if profile == "b" else .6 for profile in profiles],
    })]
    with pytest.raises(ValueError, match="profile.*reference depth 10"):
        getattr(case.component, "plot_current_" + kind)(reference_depth=10)
    assert not list(case.output.glob("*.csv"))
    assert not case.plotted and not case.saved


@pytest.mark.parametrize("kind", ["exceedance", "non_exceedance"])
@pytest.mark.parametrize("invalid", ["absent-depth", "incomplete", "empty", "unloaded"])
def test_current_invalid_second_dataset_preserves_outputs(current_case, kind, invalid):
    case = current_case
    case.component.cfg.current_data["from_xlsx"].append({"label": "second"})
    data = case.component.current_data[0]
    if invalid == "absent-depth":
        case.component.current_data.append(data[data.depth == 0])
    elif invalid == "incomplete":
        case.component.current_data.append(data.iloc[:-1])
    elif invalid == "empty":
        case.component.current_data.append(pd.DataFrame())
    prior = {
        case.output / f"current_{kind}_0.csv": b"first csv",
        case.output / f"current_{kind}_1.csv": b"second csv",
        case.output / f"current_{kind}.png": b"prior plot",
    }
    for path, content in prior.items():
        path.write_bytes(content)
    with pytest.raises(ValueError, match="reference depth 10.*current data 1"):
        getattr(case.component, "plot_current_" + kind)(reference_depth=10)
    assert {path: path.read_bytes() for path in prior} == prior
    assert not case.plotted and not case.saved


@pytest.mark.parametrize("kind", ["exceedance", "non_exceedance"])
@pytest.mark.parametrize("empty", ["datasets", "plot-settings", "missing-probabilities"])
def test_current_no_distribution_to_plot(current_case, kind, empty):
    case = current_case
    if empty == "datasets":
        case.component.cfg.current_data["from_xlsx"].clear()
        case.component.current_data.clear()
    elif empty == "plot-settings":
        case.component.cfg.current_data["plot"][kind].clear()
        case.component.current_data.clear()
    else:
        case.component.current_data[0].loc[19, "probability"] = float("nan")
    getattr(case.component, "plot_current_" + kind)()
    assert not case.plotted and not case.saved
    assert not list(case.output.glob("*.csv"))


@pytest.mark.parametrize("empty_range", [True, False], ids=["unmatched", "all-nan"])
def test_modal_unavailable_peak_retains_frequency(component_class, tmp_path, empty_range):
    modal_file = tmp_path / "modes.txt"
    curvature = "2" if empty_range else "NaN"
    modal_file.write_text(
        "1 3\n1 6.283185307179586\n" +
        "".join(f"1 {node} 4 5 {curvature} 6\n" for node in range(3)),
        encoding="utf-8",
    )
    modal_set = {"io": str(modal_file), "label": "synthetic"}
    if empty_range:
        modal_set["x_by_L_range"] = [0, .5]
    component = component_class(Config(
        modal_sets=[modal_set],
        model_state_information={"from_dict": {"model_length": 10., "model_start": 0.}},
    ))
    component.modal_analysis()
    summary = component.ModesSummarydfArray[0]
    assert summary["Mode Number"].tolist() == [1]
    assert summary["Frequency"].tolist() == pytest.approx([1.])
    assert summary[["Mode Curvature", "Mode Curvature Signed",
                    "Mode Curvature Node Number"]].isna().all().all()
    if empty_range:
        assert component.ModalSolutiondfArray[0].empty
    else:
        assert summary["Mode Shape"].tolist() == [4.]


def test_modal_empty_sets(component_class):
    component = component_class(Config(modal_sets=[]))
    component.modal_analysis()
    assert component.ModesSummarydfArray == []
    assert component.ModalSolutiondfArray == []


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


def test_modal_fractional_range(component_class, tmp_path):
    path = tmp_path / "modes.txt"
    path.write_text("1 5\n1 6.283185307179586\n" + "".join(
        f"1 {i} 0 0 {k} 0\n" for i, k in enumerate([0, -10, 2, 1, 0])))
    component = component_class(Config(
        modal_sets=[{"io": str(path), "label": "synthetic", "x_by_L_range": [.1, .9]}],
        model_state_information={"from_dict": {"model_length": 10., "model_start": 0.}},
    ))
    component.modal_analysis()
    row = component.ModesSummarydfArray[0].iloc[0]
    assert row["Mode Curvature"] == 10 and row["Mode Curvature Node Number"] == 1


@pytest.mark.parametrize("values", [[.8, .6], [1.1, -.1], [.5, float("inf")]])
def test_current_probability_mass(current_case, values):
    current_case.component.current_data[0].loc[[19, 3], "probability"] = values
    with pytest.raises(ValueError, match="probabilit"):
        current_case.component.plot_current_exceedance()
    assert not list(current_case.output.glob("*.csv"))


@pytest.fixture
def wave_case(current_case):
    component = current_case.component
    component.cfg["wave_data"] = deepcopy(component.cfg.current_data)
    component.wave_data = [pd.DataFrame({"Hs": [1, 2, 2], "probability": [.6, .1, .3]})]
    return current_case


def test_wave_preserves_current(wave_case):
    wave_case.component.plot_current_non_exceedance()
    path = wave_case.output / "current_non_exceedance_0.csv"
    before = path.read_bytes()
    wave_case.component.plot_wave_exceedance()
    assert path.read_bytes() == before
    assert (wave_case.output / "current_wave_exceedance_0.csv").exists()


def test_wave_tied_heights(wave_case):
    wave_case.component.plot_wave_exceedance()
    frame, settings = wave_case.plotted[0]
    assert settings["y"] == ["exceedance"]
    assert frame["exceedance"].tolist() == pytest.approx([.4, .4, 1])


@pytest.mark.parametrize("hs, probability", [
    ([1, 2], [.8, .6]),                       # total 1.4
    ([1, 2], [1.1, -.1]),                     # outside [0, 1]
    ([1, float("nan"), 2], [.2, .6, .2]),     # missing height
    ([1, 2], [.5, float("inf")]),
    ([1, 2], [True, False]),                  # booleans
    ([1, 2], ["0.5", "0.5"]),                 # text
    ([1, 2], [.5 + 0j, .5]),                  # complex
    ([1, -2], [.5, .5]),                      # negative height
    ([pd.Timedelta(1), pd.Timedelta(2)], [.5, .5]),
])
def test_wave_invalid_data_writes_nothing(wave_case, hs, probability):
    """Review r3 #2: no wave CSV or plot from invalid heights or probabilities."""
    wave_case.component.wave_data = [pd.DataFrame({"Hs": hs, "probability": probability})]
    with pytest.raises(ValueError):
        wave_case.component.plot_wave_exceedance()
    assert not list(wave_case.output.glob("*.csv"))
    assert not wave_case.plotted and not wave_case.saved


@pytest.mark.parametrize("column", ["Hs", "probability"])
def test_wave_missing_column_refused(wave_case, column):
    wave_case.component.wave_data[0] = wave_case.component.wave_data[0].drop(columns=column)
    with pytest.raises(ValueError, match=column):
        wave_case.component.plot_wave_exceedance()
    assert not list(wave_case.output.glob("*.csv"))


def test_wave_invalid_second_dataset_preserves_first(wave_case):
    wave_case.component.cfg.wave_data["from_xlsx"].append({"label": "second"})
    wave_case.component.wave_data.append(pd.DataFrame({"Hs": [1, 2], "probability": [.8, .6]}))
    with pytest.raises(ValueError, match="Wave data 1"):
        wave_case.component.plot_wave_exceedance()
    assert not list(wave_case.output.glob("*.csv"))


def test_wave_numpy_integer_heights(wave_case):
    import numpy as np

    wave_case.component.wave_data = [pd.DataFrame({
        "Hs": np.array([1, 2, 2], dtype=np.int32),
        "probability": np.array([.6, .1, .3], dtype=np.float64),
    })]
    wave_case.component.plot_wave_exceedance()
    frame, _ = wave_case.plotted[0]
    assert frame["exceedance"].tolist() == pytest.approx([.4, .4, 1])
    assert frame["exceedance"].max() <= 1


@pytest.mark.parametrize("empty_index", [0, 1])
def test_empty_wave_filter_preserves_export(wave_case, empty_index):
    component = wave_case.component
    component.plot_wave_exceedance()
    path = wave_case.output / "current_wave_exceedance_0.csv"
    before = path.read_bytes()
    assert pd.read_csv(path).exceedance.tolist() == pytest.approx([.4, .4, 1])

    df = component.wave_data[0]
    if empty_index:
        component.cfg.wave_data["from_xlsx"].append({"label": "second"})
        component.wave_data = [df.assign(Hs=df.Hs + 1), df]
    component.wave_data[empty_index] = df[df.Hs > 3]
    with pytest.raises(ValueError, match=f"Wave data {empty_index}"):
        component.plot_wave_exceedance()
    assert path.read_bytes() == before
    assert not (wave_case.output / "current_wave_exceedance_1.csv").exists()
    assert len(wave_case.plotted) == len(wave_case.saved) == 1


@pytest.mark.parametrize("missing", [[None, None, None], [.6, float("nan"), .3]])
def test_missing_probabilities_skip_wave_output(wave_case, missing):
    wave_case.component.wave_data[0]["probability"] = missing
    wave_case.component.plot_wave_exceedance()
    assert not list(wave_case.output.glob("*.csv"))
    assert not wave_case.plotted and not wave_case.saved


def test_wave_render_matches_export_and_survives_missing_data(component_class, tmp_path):
    """Exercise the real Matplotlib renderer, including its save and close calls."""
    import matplotlib.pyplot as plt
    from PIL import Image

    plot = dict(x=["Hs"], xlabel="Hs (m)", y=["non_exceedance"],
                file_suffix="exceedance", grid=True, legend=True)
    component = component_class(Config(
        wave_data={"plot": {"exceedance": [plot]}, "from_xlsx": [{"label": "synthetic"}]},
        Analysis={"result_folder": str(tmp_path) + "/", "file_name": "case"},
    ))
    component.wave_data = [pd.DataFrame({"Hs": [1, 2, 2], "probability": [.6, .1, .3]})]
    fig = plt.figure(figsize=(4, 3), layout="constrained")
    try:
        component.plot_wave_exceedance()
        assert not plt.fignum_exists(fig.number)
        # An extra opaque axes can hide the curve even when the line data are correct.
        assert len(fig.axes) == 1
        line, = fig.axes[0].lines
        assert fig.axes[0].get_legend().get_texts()[0].get_text() == "synthetic"
        assert fig.axes[0].get_ylabel() == "Exceedance probability P(Hs >= h)"
        assert list(line.get_xdata()) == [2, 2, 1]
        assert list(line.get_ydata()) == pytest.approx([.4, .4, 1])
        csv = tmp_path / "case_wave_exceedance_0.csv"
        assert pd.read_csv(csv).exceedance.tolist() == pytest.approx(line.get_ydata())
        png = tmp_path / "case_wave_exceedance.png"
        with Image.open(png) as image:
            assert image.format == "PNG"
            image.verify()
        saved = png.read_bytes(), csv.read_bytes()
        component.wave_data[0]["probability"] = float("nan")
        component.plot_wave_exceedance()
        assert (png.read_bytes(), csv.read_bytes()) == saved
    finally:
        plt.close(fig)
