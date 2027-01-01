"""Processing paths of fatigue_apps do what their text says (#6318 items 2, 3, 4, 6)."""

import sys
from types import SimpleNamespace

import matplotlib

matplotlib.use("Agg")

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import tension_stress_conversion
from digitalmodel.structural.fatigue_apps.integrated_processor_with_naming import (
    IntegratedFatigueProcessorWithNaming,
)
from digitalmodel.structural.fatigue_apps.rainflow_counting import RainflowCounter
from digitalmodel.structural.fatigue_apps.visualizer import FatigueVisualizer

# Reversals 0, 10, 9.5, 10, 0, 9.5, 0 give ranges 0.5, 9.5 and 10.0, one cycle each.
SERIES = np.array([0, 10, 9.5, 10, 0, 9.5, 0], dtype=float)


# Item 3: the gate filter removes small ranges and their counts.
@pytest.mark.parametrize("gate", [5.0, 0.5, np.float32(5.0)])
def test_gate_value_removes_small_ranges(tmp_path, gate):
    result = RainflowCounter(gate_value=gate, output_dir=tmp_path).process_time_series(SERIES)
    np.testing.assert_allclose(result["ranges"], [9.5, 10.0])
    np.testing.assert_allclose(result["counts"], [1.0, 1.0])
    assert result["statistics"]["total_cycles"] == 2.0


def test_gate_zero_keeps_every_range(tmp_path):
    result = RainflowCounter(gate_value=0.0, output_dir=tmp_path).process_time_series(SERIES)
    np.testing.assert_allclose(result["ranges"], [0.5, 9.5, 10.0])


def test_gate_above_every_range_leaves_no_cycles(tmp_path):
    result = RainflowCounter(gate_value=50.0, output_dir=tmp_path).process_time_series(SERIES)
    assert len(result["ranges"]) == 0 and len(result["counts"]) == 0


# Item 2: strut life is 1 / summed annual damage (Miner sum), not the minimum per-condition life.
def _processor(tmp_path, damages):
    proc = IntegratedFatigueProcessorWithNaming.__new__(IntegratedFatigueProcessorWithNaming)
    proc.data_handler = SimpleNamespace(
        configurations={"cfg": SimpleNamespace(description="d", weight=50.0)})
    proc.namers = {"cfg": SimpleNamespace(get_summary_filename=lambda: tmp_path / "s.csv")}
    rows = iter(damages)

    def single(config_name, item, strut_num, save_intermediate):
        damage = next(rows)
        life = 1.0 / damage if damage > 0 else float("inf")
        return {"strut": strut_num, "annual_damage": damage, "fatigue_life_years": life}

    proc.process_single_condition = single
    proc.process_single_sea_state = single
    return proc


@pytest.mark.parametrize("method", ["process_configuration", "process_configuration_with_sea_states"])
def test_strut_life_is_inverse_of_summed_damage(tmp_path, method):
    proc = _processor(tmp_path, [0.01, 0.01])
    cases = [SimpleNamespace(id=i, occurrence=50) for i in (1, 2)]
    _, summary = getattr(proc, method)("cfg", [1], cases, False)
    assert summary["min_fatigue_life"] == pytest.approx(50.0)
    assert summary["strut_lives"]["Strut1"] == pytest.approx(50.0)


def test_strut_with_no_damage_has_infinite_life(tmp_path):
    proc = _processor(tmp_path, [0.0, 0.02])
    _, summary = proc.process_configuration("cfg", [1, 2], [SimpleNamespace(id=1, occurrence=100)], False)
    assert summary["strut_lives"]["Strut1"] == float("inf")
    assert summary["critical_strut"] == "Strut2"
    assert summary["min_fatigue_life"] == pytest.approx(50.0)


# Item 4: the command line applies --scf-file to files named after an SCF location.
def _write_cli_inputs(tmp_path):
    lookup = tmp_path / "lookup.csv"
    pd.DataFrame({"tension_kn": [0.0, 1000.0], "stress_mpa": [0.0, 1000.0]}).to_csv(lookup, index=False)
    scf = tmp_path / "scf.csv"
    pd.DataFrame({"location": ["Strut1", "Strut1_top"], "scf": [1.2, 1.5]}).to_csv(scf, index=False)
    cycles = tmp_path / "in"
    cycles.mkdir()
    pd.DataFrame({"range": [250.0], "cycles": [np.int32(1)]}).to_csv(
        cycles / "Strut1_top_cycles.csv", index=False)
    return lookup, scf, cycles


def _stress(path):
    return float(pd.read_csv(path, comment="#")["stress_mpa"].iloc[0])


@pytest.mark.parametrize("single", [True, False])
def test_cli_applies_scf_file(tmp_path, monkeypatch, single):
    lookup, scf, cycles = _write_cli_inputs(tmp_path)
    out = tmp_path / "out"
    out.mkdir()
    argv = ["prog", "--lookup-table", str(lookup), "--scf-file", str(scf),
            "--input-dir", str(cycles), "--output-dir", str(out)]
    if single:
        argv += ["--single-file", str(cycles / "Strut1_top_cycles.csv")]
    monkeypatch.setattr(sys, "argv", argv)
    tension_stress_conversion.main()
    # 250 kN x 1 MPa/kN x SCF 1.5 (longest matching location, not Strut1 at 1.2)
    assert _stress(out / "Strut1_top_cycles_stress.csv") == pytest.approx(375.0)


# Item 6: the summary panel uses the caller's design life.
def _panel_text(fig):
    return "\n".join(t.get_text() for ax in fig.axes for t in ax.texts)


def test_summary_panel_uses_given_design_life(tmp_path):
    data = {"overall_fatigue_life": 50.0, "configurations": [
        {"config_name": "A", "weight_pct": 100.0, "min_fatigue_life": 50.0}]}
    fig = FatigueVisualizer(tmp_path).plot_configuration_comparison(data, design_life_years=25)
    text = _panel_text(fig)
    assert "Design Life Target: 25 years" in text
    assert "Safety Factor: 2.00" in text
