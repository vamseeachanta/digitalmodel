"""#711: RAO read-across workflow and the RAO plot output path.

The plot writer joined the result folder and the file stem by string
concatenation. The engine gives the folder without a trailing separator, so
the plots landed beside ``results/`` as ``resultsinput_*.html``.
"""

from datetime import date, datetime, time, timedelta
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


@pytest.mark.parametrize("endpoint", [np.inf, "Infinity"])
def test_infinite_period_is_omitted_from_traces(plot_case, endpoint):
    cfg, plot, frame, _, figures = plot_case
    cfg["rao_plot"]["displacement"]["xaxis_range"] = [4, 10]
    frame.loc[len(frame)] = [0, endpoint, 1, 90, 0, 0, 1, 0, 0, 0, 0, 270, 0, 0]
    plot(frame, "operating")
    (figure,) = figures
    assert len(figure.data) == 12
    assert all(list(trace.x) == [4, 6, 8, 10] for trace in figure.data)


def test_zero_frequency_is_omitted_without_period_bounds(tmp_path, monkeypatch):
    entry = _bundled_files()[0]
    data = yaml.safe_load(Path(entry["Name"]).read_text(encoding="utf-8"))
    vessel = data["VesselTypes"][0]
    vessel["WavesReferredToBy"] = "frequency (Hz)"
    for table in vessel["Draughts"][0]["DisplacementRAOs"]["RAOs"]:
        rows = table[next(key for key in table if key.startswith("RAOPeriod"))]
        for row in rows:
            row[0] = 1 / row[0]
        rows.append([0, *rows[-1][1:]])
    path = tmp_path / "frequency.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    figures = []
    monkeypatch.setattr(go.Figure, "write_html", lambda fig, path: figures.append(fig))
    RAOAnalysis().router(_cfg(tmp_path, [{**entry, "Name": str(path)}]))
    assert len(figures) == 2
    for figure in figures:
        assert all(list(trace.x) == [4, 6, 8, 10] for trace in figure.data)


def test_all_headings_survive_palette_wrap(plot_case, wave_directions):
    cfg, plot, frame, _, figures = plot_case
    cfg["rao_plot"]["displacement"]["RAODirections"] = []
    frame = frame.iloc[[0] * len(wave_directions)].copy()
    frame["RAODirection"] = wave_directions.astype(np.int32)
    plot(frame, "operating")
    (figure,) = figures
    assert len(figure.data) == 6 * len(wave_directions)
    legend = [trace for trace in figure.data if trace.showlegend]
    assert [trace.name for trace in legend] == list(map(str, wave_directions))
    assert legend[20].line.color == legend[0].line.color
    assert all(list(trace.x) == [4] for trace in figure.data)


@pytest.mark.parametrize("draughts", [["operating"], []])
def test_duplicate_destinations_fail_before_any_write(tmp_path, monkeypatch, draughts):
    files = _bundled_files()
    for entry in files:
        data = yaml.safe_load(Path(entry["Name"]).read_text(encoding="utf-8"))
        data["VesselTypes"][0]["Name"] = "Barge"
        path = tmp_path / (entry["Label"] + ".yml")
        path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
        entry.update(Name=str(path), vessel_name="Barge", draughts=draughts)
    written = []
    monkeypatch.setattr(go.Figure, "write_html", lambda fig, path: written.append(path))
    with pytest.raises(ValueError, match="Barge_operating"):
        RAOAnalysis().router(_cfg(tmp_path, files))
    assert not written


@pytest.mark.parametrize("frequency", [False, np.bool_(False), np.inf, np.nan, None,
                                       np.ma.masked, np.timedelta64(0, "s"),
                                       np.datetime64("2026-01-01"), 0j, "bad"])
def test_invalid_frequency_cannot_become_an_endpoint(frequency):
    entry = _bundled_files()[0]
    vessel = yaml.safe_load(Path(entry["Name"]).read_text(encoding="utf-8"))["VesselTypes"][0]
    vessel["WavesReferredToBy"] = "frequency (Hz)"
    table = vessel["Draughts"][0]["DisplacementRAOs"]["RAOs"][0]
    rows = table[next(key for key in table if key.startswith("RAOPeriod"))]
    rows[0][0] = frequency
    analysis = RAOAnalysis()
    with pytest.raises(ValueError, match="RAOPeriodOrFrequency"):
        analysis.get_rao_data_for_vessel(vessel, analysis.get_draught_indices(entry, vessel))


@pytest.mark.parametrize("field", ["RAODirection", "RAOPeriodOrFrequency", "RAOHeavePhase", "RAORollAmp"])
def test_invalid_samples_cannot_turn_into_numbers_during_import(field):
    entry = _bundled_files()[0]
    vessel = yaml.safe_load(Path(entry["Name"]).read_text(encoding="utf-8"))["VesselTypes"][0]
    vessel.update(RAOResponseUnits="radians", RAOPhaseUnitsConvention="radians")
    table = vessel["Draughts"][0]["DisplacementRAOs"]["RAOs"][0]
    if field == "RAODirection":
        table[field] = False
    else:
        header = next(key for key in table if key.startswith("RAOPeriod"))
        table[header][0][header.split(", ").index(field)] = False
    analysis = RAOAnalysis()
    with pytest.raises(ValueError, match=field):
        analysis.get_rao_data_for_vessel(vessel, analysis.get_draught_indices(entry, vessel))


def test_complex_infinity_is_not_a_period_endpoint(plot_case):
    _, plot, frame, _, figures = plot_case
    column = "RAOPeriodOrFrequency"
    frame[column] = frame[column].astype(object)
    frame.at[0, column] = complex(np.inf, 0)
    with pytest.raises((TypeError, ValueError), match=column):
        plot(frame, "operating")
    assert not figures


@pytest.mark.parametrize("key", ["Name", "Label"])
def test_file_identity_requires_text(tmp_path, monkeypatch, key):
    entry = _bundled_files()[0]
    entry[key] = False
    written = []
    monkeypatch.setattr(go.Figure, "write_html", lambda fig, path: written.append(path))
    with pytest.raises(ValueError, match=key):
        RAOAnalysis().router(_cfg(tmp_path, [entry]))
    assert not written


def test_b01_numeric_draught_names_both_plots(tmp_path):
    entry = {
        "Name": str(REPO_ROOT / "docs/domains/orcaflex/examples/raw/B01/B01 Drilling riser.yml"),
        "Label": "B01", "vessel_name": "8 column semisub", "draughts": [],
    }
    cfg = _cfg(tmp_path, [entry])
    cfg["rao_plot"]["displacement"]["RAODirections"] = []
    RAOAnalysis().read_orcaflex_displacement_raos(cfg)
    assert sorted(p.name for p in tmp_path.iterdir()) == [
        "case_8%20column%20semisub_24.38_rao_amp.html",
        "case_8%20column%20semisub_24.38_rao_phase.html",
    ]


@pytest.mark.parametrize("draught", [np.int32(12), date(2026, 1, 2), time(12, 30)])
def test_draught_name_is_printed_as_supplied(plot_case, draught):
    _, plot, frame, _, figures = plot_case
    plot(frame, draught)
    assert figures[0].layout.title.text.endswith(f"Draught: {draught}")


@pytest.mark.parametrize("draught", [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, " ", "a\nb",
    datetime(2026, 1, 2), timedelta(1), np.datetime64("2026"), np.timedelta64(1), 1j,
])
def test_invalid_draught_does_not_create_a_filename(plot_case, draught):
    _, plot, frame, _, figures = plot_case
    with pytest.raises((TypeError, ValueError), match="draught"):
        plot(frame, draught)
    assert not figures


@pytest.mark.parametrize("heading, surge", [(0, 0.0035), (90, 0.0007)])
def test_exponent_in_selected_or_unselected_heading(tmp_path, monkeypatch, heading, surge):
    # At 3 s the 90 degree surge entry is 700e-6, or 700 / 1_000_000.
    entry = {
        "Name": str(REPO_ROOT / "docs/domains/orcaflex/installation/manifold/region_a"
                    / "monolithic/__01a_7Seas_08-10-2022.yml"),
        "Label": "example", "vessel_name": "7Seas_RAO_29.8.2013",
        "draughts": ["Loaded(LC27)-7.49m"],
    }
    cfg = _cfg(tmp_path, [entry])
    cfg["rao_plot"]["displacement"]["RAODirections"] = [heading]
    figures = []
    monkeypatch.setattr(go.Figure, "write_html", lambda fig, path: figures.append(fig))
    RAOAnalysis().read_orcaflex_displacement_raos(cfg)
    amplitude, phase = figures
    for figure in (amplitude, phase):
        assert len(figure.data) == 6
        for trace in figure.data:
            assert trace.name == str(heading)
            assert np.isfinite(trace.y).all()
    assert amplitude.data[1].x[0] == 3
    assert amplitude.data[1].y[0] == surge


@pytest.mark.parametrize("bad", ["7e", "7e-6x", "7_0e-6", "1e999", "NaN", "Inf",
                                 True, np.bool_(True), np.ma.masked, np.nan, None,
                                 np.timedelta64(1), np.datetime64("2026"), 1j])
def test_exponent_does_not_hide_invalid_samples(bad):
    header = "RAOPeriodOrFrequency, RAOSurgeAmp"
    table = {"RAODirection": np.int32(0), header: [[3, "700e-6"], [4, bad]]}
    with pytest.raises(ValueError, match="RAOSurgeAmp"):
        RAOAnalysis().get_DisplacementRAOs_for_draught([table])
