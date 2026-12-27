"""#711: RAO read-across workflow and the RAO plot output path.

The plot writer joined the result folder and the file stem by string
concatenation. The engine gives the folder without a trailing separator, so
the plots landed beside ``results/`` as ``resultsinput_*.html``.
"""

from pathlib import Path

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
    # Values typed in the two bundled files (head seas, 8 s).
    assert heave == {"reference": 0.80, "candidate": 0.88}


def test_bundled_rao_files_are_listed_in_the_registry():
    row = yaml.safe_load(
        (REPO_ROOT / "docs/registry/workflows/rao-read-across.yaml").read_text(
            encoding="utf-8"
        )
    )
    assert row["basename"] == "rao_analysis"
    assert row["runtime"] == "offline"
    assert all(out.startswith("examples/workflows/rao-read-across/results/") for out in row["outputs"])
    for entry in _bundled_files():
        assert Path(entry["Name"]).is_file()
