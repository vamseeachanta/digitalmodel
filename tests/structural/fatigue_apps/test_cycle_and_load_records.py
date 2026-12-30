"""Synthetic load and cycle checks for audit 041."""

import numpy as np
import pytest

from digitalmodel.structural.fatigue_apps.load_scaling_efficient_v2 import (
    EfficientDataReaderV2,
    EfficientOutputWriterV2,
)
from digitalmodel.structural.fatigue_apps.rainflow_counter import RainflowCounter


@pytest.mark.parametrize("gate", [np.nan, np.inf, -1, True, "bad"])
def test_invalid_gate_cannot_hide_cycles(gate):
    with pytest.raises(ValueError):
        RainflowCounter(gate).count_cycles([0, 0.5, 0])


@pytest.mark.parametrize("values", [None, [0, None], [0, True], ["0", "100"]])
def test_invalid_load_samples(values):
    with pytest.raises(ValueError):
        RainflowCounter().count_cycles(values)


def test_header_retains_strain_range(tmp_path):
    counter = RainflowCounter(4e-7)
    # Two half cycles exactly on the gate give one cycle at 0.4 microstrain.
    ranges, counts = counter.count_cycles([0, 4e-7, 0])
    assert ranges.tolist() == [4e-7]
    assert counts.tolist() == [1]
    path = tmp_path / "cycles.csv"
    counter.export_results(path)
    lines = path.read_text().splitlines()
    assert [float(s.split()[-1]) for s in lines if "Range:" in s] == [4e-7] * 3


def test_small_factors_and_tension_round_trip(tmp_path):
    writer = EfficientOutputWriterV2(tmp_path)
    for case, factor in enumerate([1e-7, 4e-7], 1):
        # A 1 kN peak scaled by f gives f kN. Both round to zero at six decimals.
        writer.write_scaled_tension("cfg", case, 1, [0, 1, 2], [0, factor, 0],
                                    factor, 0, "wind", "wave")
    writer.finalize()
    data = EfficientDataReaderV2(tmp_path).read_scaled_tension("cfg", 2, 1)
    assert (data["Wind Factor"][1], data["Scaled Tension (kN)"][1]) == (4e-7, 4e-7)


def test_distinct_configuration_and_reference_ids(tmp_path):
    writer = EfficientOutputWriterV2(tmp_path)
    for config, peak in [("001", 200), ("1", 30)]:
        writer.write_scaled_tension(config, 1, 1, [0, 1], [0, peak], 1, 0, "001", "002")
    writer.finalize()
    data = EfficientDataReaderV2(tmp_path).read_scaled_tension("001", 1, 1)
    assert data["Scaled Tension (kN)"][1] == 200
    assert data["Wind Reference"][1] == "001"


@pytest.mark.parametrize("time,loads,factor", [
    ([0, 0], [10, 20], 1), ([0, 1], None, 1), ([0, 1], [0, True], 1),
    ([0, 1], [10, np.nan], 1), ([0, 1], [10, 20], -1), ([0, 1], [10, 20], True),
    ([0, 1], [10, 20], np.nan), ([], [], 1),
])
def test_invalid_data_cannot_enter_file_mapping(tmp_path, time, loads, factor):
    writer = EfficientOutputWriterV2(tmp_path)
    with pytest.raises(ValueError):
        writer.write_scaled_tension("cfg", 1, 1, time, loads, factor, 0, "wind", "wave")
    assert not writer.metadata_cache


def test_statistics_weight_residual_half_cycles(tmp_path):
    counter = RainflowCounter()
    ranges, counts = counter.count_cycles([0, 100, 20, 60, 0])
    # One 20–60 loop and two 0–100 halves. Each range contributes one cycle.
    assert ranges.tolist() == [40, 100]
    assert counts.tolist() == [1, 1]
    stats = counter.get_cycle_statistics()
    assert stats["mean_range"] == 70  # (40 + 100) / 2
    assert stats["std_range"] == 30  # both ranges lie 30 from the mean
    assert stats["mean_mean"] == 45  # (40 + 50) / 2
    path = tmp_path / "cycles.csv"
    counter.export_results(path)
    assert "# Mean Range: 70.0" in path.read_text().splitlines()


def test_duration_cannot_gate_a_load_range():
    with pytest.raises(ValueError, match="gate_value"):
        RainflowCounter(np.timedelta64(200, "ns")).count_cycles([0, 100, 0])
