"""#711: RAO read-across workflow and the RAO plot output path.

The plot writer joined the result folder and the file stem by string
concatenation. The engine gives the folder without a trailing separator, so
the plots landed beside ``results/`` as ``resultsinput_*.html``.
"""

from pathlib import Path

import numpy as np
import plotly.graph_objects as go
import pytest
import yaml

from digitalmodel.hydrodynamics.rao_analysis import RAOAnalysis

REPO_ROOT = Path(__file__).resolve().parents[3]
EXAMPLE = REPO_ROOT / "examples/workflows/rao-read-across"


def _cfg(result_folder, files):
    return {
        "rao_plot": {
            "displacement": {"flag": True, "xaxis_range": [], "RAODirections": [0, 90]}
        },
        "Files": files,
        "Analysis": {"result_folder": result_folder, "file_name_for_overwrite": "case"},
    }


def _bundled_files():
    cfg = yaml.safe_load((EXAMPLE / "input.yml").read_text(encoding="utf-8"))
    files = []
    for entry in cfg["Files"]:
        files.append({**entry, "Name": str(REPO_ROOT / entry["Name"])})
    return files


@pytest.mark.parametrize("separator", ["", "/"])
def test_plots_are_written_inside_the_result_folder(tmp_path, separator):
    results = tmp_path / "results"
    results.mkdir()
    RAOAnalysis().read_orcaflex_displacement_raos(
        _cfg(str(results) + separator, _bundled_files())
    )
    written = sorted(p.name for p in results.iterdir())
    assert written == [
        "case_candidate_barge_operating_rao_amp.html",
        "case_candidate_barge_operating_rao_phase.html",
        "case_reference_barge_operating_rao_amp.html",
        "case_reference_barge_operating_rao_phase.html",
    ]
    assert sorted(p.name for p in tmp_path.iterdir()) == ["results"]


def test_read_across_carries_the_bundled_heave_values():
    analysis = RAOAnalysis()
    files = _bundled_files()
    heave = {}
    for entry in files:
        vessels = analysis.read_vessel_data_from_file(entry["Name"])
        vessel = analysis.get_vessel_data(
            vessels, entry, [v["Name"] for v in vessels]
        )
        draughts = analysis.get_draught_indices(entry, vessel)
        frame = analysis.get_rao_data_for_vessel(vessel, draughts)["operating"]
        row = frame[(frame["RAODirection"] == 0) & (frame["RAOPeriodOrFrequency"] == 8.0)]
        heave[entry["Label"]] = float(row["RAOHeaveAmp"].iloc[0])
    # Values typed in the two bundled files at 0 deg relative wave direction
    # (waves from astern in the OrcaFlex convention, not head seas), 8 s.
    assert heave == {"reference": 0.80, "candidate": 0.88}


@pytest.mark.parametrize("stem", ["/case", r"\case"])
def test_leading_separator_keeps_runs_separate(monkeypatch, tmp_path, stem):
    written = []
    monkeypatch.setattr(
        go.Figure, "write_html", lambda fig, path: written.append(Path(path))
    )
    folders = [tmp_path / run / "results" for run in ("A", "B")]
    for folder in folders:
        cfg = _cfg(str(folder), _bundled_files())
        cfg["Analysis"]["file_name_for_overwrite"] = stem
        RAOAnalysis().router(cfg)

    assert sorted(written) == sorted(
        folder / f"case_{vessel}_barge_operating_rao_{kind}.html"
        for folder in folders
        for vessel in ("reference", "candidate")
        for kind in ("amp", "phase")
    )


@pytest.fixture(params=["Amp", "Phase"])
def plot_case(request, monkeypatch, tmp_path):
    analysis = RAOAnalysis()
    analysis.cfg = _cfg(str(tmp_path), _bundled_files())
    vessel = analysis.read_vessel_data_from_file(analysis.cfg["Files"][0]["Name"])[0]
    draughts = analysis.get_draught_indices(analysis.cfg["Files"][0], vessel)
    frame = analysis.get_rao_data_for_vessel(vessel, draughts)["operating"]
    plot = {
        "Amp": analysis.plot_displacement_RAOs_amplitudes_for_draught,
        "Phase": analysis.plot_displacement_RAOs_phases_for_draught,
    }[request.param]
    figures = []
    monkeypatch.setattr(go.Figure, "write_html", lambda fig, path: figures.append(fig))
    return analysis.cfg, plot, frame, request.param, figures


@pytest.mark.parametrize("stem", ["../case", r"D:\case", r"folder\case", " ", "/"])
def test_stem_cannot_redirect_output(plot_case, stem):
    cfg, plot, frame, _, figures = plot_case
    cfg["Analysis"]["file_name_for_overwrite"] = stem
    with pytest.raises(ValueError, match="file_name_for_overwrite"):
        plot(frame, "operating")
    assert not figures


def test_int32_directions_keep_the_inclusive_period_range(plot_case):
    cfg, plot, frame, kind, figures = plot_case
    cfg["rao_plot"]["displacement"].update(
        RAODirections=[np.int32(0)], xaxis_range=np.array([6, 8], dtype=np.int32)
    )
    plot(frame, "operating")
    (figure,) = figures
    assert len(figure.data) == 6
    heave = figure.data[0]
    assert heave.name == heave.legendgroup == "0"
    assert list(heave.x) == [6, 8]
    assert list(heave.y) == ([0.50, 0.80] if kind == "Amp" else [5, 2])


@pytest.mark.parametrize(
    "bad",
    [True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
     np.datetime64("2026-01-01"), 1j, "bad"],
)
def test_invalid_samples_are_refused_before_plotting(plot_case, bad):
    _, plot, frame, kind, figures = plot_case
    column = "RAOHeave" + kind
    frame[column] = frame[column].astype(object)
    frame.at[0, column] = bad
    with pytest.raises(ValueError, match=column):
        plot(frame, "operating")
    assert not figures


@pytest.mark.parametrize("column", ["RAODirection", "RAOPeriodOrFrequency", "RAOHeave"])
def test_fully_missing_column_is_refused(plot_case, column):
    _, plot, frame, kind, figures = plot_case
    if column == "RAOHeave":
        column += kind
    frame[column] = np.nan
    with pytest.raises(ValueError, match=column):
        plot(frame, "operating")
    assert not figures


@pytest.mark.parametrize("key", ["RAODirections", "xaxis_range"])
def test_invalid_plot_selection_is_refused(plot_case, key):
    cfg, plot, frame, _, figures = plot_case
    cfg["rao_plot"]["displacement"][key] = [False, 90]
    with pytest.raises(ValueError, match=key):
        plot(frame, "operating")
    assert not figures


@pytest.mark.parametrize("key", ["draught", "vessel", "file_name_for_overwrite", "result_folder"])
def test_plot_labels_and_paths_require_text(plot_case, key):
    cfg, plot, frame, _, figures = plot_case
    if key == "vessel":
        frame.attrs[key] = None
    elif key != "draught":
        cfg["Analysis"][key] = None
    with pytest.raises((TypeError, ValueError), match=key):
        plot(frame, None if key == "draught" else "operating")
    assert not figures
