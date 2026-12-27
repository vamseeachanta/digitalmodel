"""Workflow inputs without effect, third part, group B (#5415, job PRO-107).

Open ``no effect`` rows of docs/audits/unused-inputs-2026-12-20.csv for
time-series, rigging, nodal-analysis and nodal-analysis-ipr-vlp. Each test
marked "fails on main" fails on origin/main 0c3b4e26: there the input is
neither used nor named beside the result.
"""

from __future__ import annotations

import copy
import csv
from pathlib import Path

import pytest
import yaml

from digitalmodel.engine import engine

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/workflows"


def _example(name: str) -> dict:
    return yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))


def _run(cfg: dict, tmp_path: Path) -> dict:
    return engine(cfg=copy.deepcopy(cfg), embed=True, root_folder=str(tmp_path),
                  log_to_file=False)


def _fft_rows(result: dict) -> list[dict[str, str]]:
    path = Path(result["time_series"]["csv"]["signal_fft"])
    with path.open(encoding="utf-8", newline="") as stream:
        return list(csv.DictReader(stream))


# Fails on main: the sample FFT passed the whole cfg to the signal generator,
# so the ``fft`` block was ignored and the built-in defaults always applied.
@pytest.mark.parametrize("key, value", [
    ("seed", 99),
    ("time_step", 0.04),
    ("peak_period", 8.0),
    ("time_range", [0, 30]),
])
def test_time_series_sample_signal_reads_the_fft_block(key, value, tmp_path):
    cfg = _example("time-series")
    baseline = _fft_rows(_run(cfg, tmp_path / "base"))
    cfg["fft"][key] = value
    changed = _fft_rows(_run(cfg, tmp_path / "changed"))
    assert changed != baseline


def test_time_series_example_includes_nyquist(tmp_path):
    # The example fft block holds the former defaults: 1000 samples at 0.02 s.
    rows = _fft_rows(_run(_example("time-series"), tmp_path))
    assert len(rows) == 501  # DC through N/2 inclusive
    assert float(rows[-1]["fft_freq"]) == pytest.approx(25.0)
    assert float(rows[1]["fft_freq"]) == pytest.approx(1.0 / 20.0)


# Fails on main: no inputs_not_used is returned.
def test_time_series_window_and_peak_inputs_are_named(tmp_path):
    entries = _run(_example("time-series"), tmp_path)["time_series"]["inputs_not_used"]
    assert {entry["input"] for entry in entries} == {
        "fft.window.size",
        "fft.window.moving_average.flag",
        "fft.window.moving_average.window_size",
        "fft.peaks.flag",
    }
    assert all(entry["reason"] for entry in entries)


def test_time_series_window_inputs_not_named_when_window_fft_runs(tmp_path):
    cfg = _example("time-series")
    cfg["analysis"]["basic"]["sample_window_averaged_fft"] = True
    assert "inputs_not_used" not in _run(cfg, tmp_path)["time_series"]


# Fails on main: no inputs_not_used is returned.
def test_rigging_wll_and_length_are_named(tmp_path):
    entries = _run(_example("rigging"), tmp_path)["rigging"]["inputs_not_used"]
    assert {entry["input"] for entry in entries} == {
        "rigging.groups[uta1_clump_weight].elements[0].wll_mt",
        "rigging.groups[uta1_clump_weight].elements[1].length",
        "rigging.groups[uta1_clump_weight].elements[1].wll_mt",
        "rigging.groups[uta1_clump_weight].elements[2].wll_mt",
    }
    assert all(entry["reason"] for entry in entries)


# Fails on main: no inputs_not_used is returned.
@pytest.mark.parametrize("name, path", [
    ("nodal-analysis", ("nodal_analysis",)),
    ("nodal-analysis-ipr-vlp", ("production", "nodal_analysis")),
])
def test_nodal_bubble_point_is_named(name, path, tmp_path):
    result = _run(_example(name), tmp_path)
    for key in path:
        result = result[key]
    entries = result["inputs_not_used"]
    assert [entry["input"] for entry in entries] == [
        "nodal_analysis.reservoir.bubble_point_psi"
    ]
    assert entries[0]["reason"]


# Guard, passes on main: the four open rows of riser-fatigue-atlas-query were
# recorded while the atlas was stale and every query escalated. With a current
# atlas each point input changes the served result.
@pytest.mark.parametrize("key, value", [
    ("scf", 1.25),
    ("viv_stress_scale", 1.2),
    ("design_life_years", 30.0),
    ("dff", 3.0),
])
def test_riser_fatigue_atlas_query_point_inputs_change_the_result(key, value, tmp_path):
    cfg = _example("riser-fatigue-atlas-query")
    cfg["parametric_query"]["output_dir"] = str(tmp_path / "base")
    baseline = _run(cfg, tmp_path)["parametric_query"]["result"]
    assert baseline["in_range"] and not baseline["stale"]
    cfg["parametric_query"]["point"][key] = value
    cfg["parametric_query"]["output_dir"] = str(tmp_path / "changed")
    changed = _run(cfg, tmp_path)["parametric_query"]["result"]
    assert changed["in_range"]
    assert (changed["value"], changed["dff_margin"]) != (
        baseline["value"], baseline["dff_margin"]
    )
