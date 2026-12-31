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


def test_audit597_pair_by_sample_position(tmp_path):
    import pandas as pd

    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", 1, 1, pd.Series([0, 1], index=[1, 2]),
                                pd.Series([10, 20]), 1, 0, "wind", "wave")
    writer.finalize()
    data = EfficientDataReaderV2(tmp_path).read_scaled_tension("cfg", 1, 1)
    assert data.iloc[:, :2].values.tolist() == [[0, 10], [1, 20]]


def test_audit597_masked_tension(tmp_path):
    writer = EfficientOutputWriterV2(tmp_path)
    loads = np.ma.array([10, 20], mask=[False, True])
    with pytest.raises(ValueError, match="scaled_tension"):
        writer.write_scaled_tension("cfg", 1, 1, [0, 1], loads, 1, 0, "wind", "wave")
    assert not writer.metadata_cache


@pytest.mark.parametrize("case,strut", [(True, 1), (1, True), (0, 1), (1, -1), (None, 1)])
def test_audit597_invalid_case_key(tmp_path, case, strut):
    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", 1, 1, [0, 1], [10, 20], 1, 0, "wind", "wave")
    writer.finalize()
    reader = EfficientDataReaderV2(tmp_path)
    with pytest.raises(ValueError):
        reader.read_scaled_tension("cfg", case, strut)
    with pytest.raises(ValueError):
        writer.write_scaled_tension("cfg", case, strut, [0, 1], [10, 5], 0.5, 0, "wind", "wave")


def test_audit597_duplicate_case_cannot_replace_peak(tmp_path):
    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", 1, 1, [0, 1], [10, 20], 1, 0, "wind", "wave")
    with pytest.raises(ValueError, match="Duplicate"):
        writer.write_scaled_tension("cfg", 1, 1, [0, 1], [10, 5], 0.5, 0, "wind", "wave")
    writer.finalize()
    assert EfficientDataReaderV2(tmp_path).read_scaled_tension("cfg", 1, 1).iloc[1, 1] == 20


@pytest.mark.parametrize("last", ["", "1,NaN\n", "0,20\n", "1,bad\n"])
def test_audit597_damaged_history(tmp_path, last):
    from pathlib import Path

    writer = EfficientOutputWriterV2(tmp_path)
    record = writer.write_scaled_tension("cfg", 1, 1, [0, 1], [10, 20], 1, 0, "wind", "wave")
    writer.finalize()
    Path(record["tension_file"]).write_text(
        "Time (s),Scaled Tension (kN)\n0,10\n" + last, encoding="utf-8"
    )
    # The mapping promises two valid pairs. Losing the 20 kN peak loses the 10 kN range.
    with pytest.raises(ValueError):
        EfficientDataReaderV2(tmp_path).read_scaled_tension("cfg", 1, 1)


@pytest.mark.parametrize("bad", ["NaN", "-1", "False", ""])
def test_audit597_invalid_saved_factor(tmp_path, bad):
    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", 1, 1, [0, 1], [0, 20], 1, 0, "wind", "wave")
    writer.finalize()
    path = tmp_path / "metadata/metadata_lookup.csv"
    # The square of a speed ratio must be finite and nonnegative.
    path.write_text(path.read_text().replace("1,1,0,wind", f"1,{bad},0,wind"))
    with pytest.raises(ValueError, match="wind_factor"):
        EfficientDataReaderV2(tmp_path).read_scaled_tension("cfg", 1, 1)


def test_audit597_ambiguous_saved_mapping(tmp_path):
    writer = EfficientOutputWriterV2(tmp_path)
    for case, peak in [(1, 20), (2, 5)]:
        writer.write_scaled_tension("cfg", case, 1, [0, 1], [0, peak], peak / 20, 0, "wind", "wave")
    writer.finalize()
    path = tmp_path / "metadata/file_metadata_mapping.csv"
    # Mapping the quarter-load file to case 1 hides 15 kN of its peak.
    path.write_text(path.read_text().replace("cfg,2,1,2", "cfg,1,1,2"))
    with pytest.raises(ValueError, match="Duplicate"):
        EfficientDataReaderV2(tmp_path).read_scaled_tension("cfg", 1, 1)


@pytest.mark.parametrize("alias", ["CFG", "cfg"])
def test_reader_rejects_saved_filename_collision(tmp_path, alias):
    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", 1, 1, [0, 1], [0, 20], 1, 0, "wind", "wave")
    writer.write_scaled_tension("other", 1, 1, [0, 1], [0, 5], 0.25, 0, "wind", "wave")
    writer.finalize()
    # Recreate a legacy mapping with distinct case keys sharing one file.
    path = tmp_path / "metadata/file_metadata_mapping.csv"
    rows = path.read_text(encoding="utf-8").replace("other_FC", f"{alias}_FC")
    path.write_text(rows.replace(",other,", ",CFG,"), encoding="utf-8")
    with pytest.raises(ValueError, match="Duplicate.*filename"):
        EfficientDataReaderV2(tmp_path)


def test_case_insensitive_path_collision_preserves_peak(tmp_path):
    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", np.int32(1), 1, [0, 1], [0, 20], 1, 0, "wind", "wave")
    with pytest.raises(ValueError, match="Duplicate"):
        writer.write_scaled_tension("CFG", 1, np.int32(1), [0, 1], [0, 5], 0.25, 0, "wind", "wave")
    assert len(writer.file_metadata_mapping) == len(writer.metadata_cache) == 1
    assert len(list(writer.tensiondata_dir.glob("*.csv"))) == 1
    writer.finalize()
    data = EfficientDataReaderV2(tmp_path).read_scaled_tension("cfg", 1, 1)
    assert data["Scaled Tension (kN)"].tolist() == [0, 20]


@pytest.mark.parametrize("field,bad", [
    ("config_id", "../cfg"), ("config_id", np.bool_(True)),
    ("wind_reference", None), ("wave_reference", " "),
    ("fc_number", np.timedelta64(1, "s")), ("strut_number", np.timedelta64(1, "s")),
    ("wind_factor", np.timedelta64(1, "ns")), ("wave_factor", np.timedelta64(1, "ns")),
    ("time_series", [0, np.timedelta64(1, "ns")]),
    ("scaled_tension", [0, np.timedelta64(1, "ns")]),
])
def test_invalid_case_inputs_leave_no_record(tmp_path, field, bad):
    writer = EfficientOutputWriterV2(tmp_path)
    args = dict(config_id="cfg", fc_number=1, strut_number=1, time_series=[0, 1],
                scaled_tension=[0, 20], wind_factor=1, wave_factor=0,
                wind_reference="wind", wave_reference="wave")
    args[field] = bad
    with pytest.raises(ValueError, match=field):
        writer.write_scaled_tension(**args)
    assert not writer.file_metadata_mapping and not writer.metadata_cache


@pytest.mark.parametrize("contents", [
    "Time (s),Scaled Tension (kN)\n0,10,0\n1,20,0\n",
    "Time (s),Scaled Tension (kN)\n0,10,0,0\n1,20,1,0\n",
    "Time (s),Scaled Tension (kN),extra\n0,10,0\n1,20,0\n",
    "Time (s),Scaled Tension (kN)\n0,10\n\n1,20\n",
])
def test_saved_csv_requires_exactly_two_fields(tmp_path, contents):
    from pathlib import Path

    writer = EfficientOutputWriterV2(tmp_path)
    record = writer.write_scaled_tension("cfg", 1, 1, [0, 1], [10, 20], 1, 0, "wind", "wave")
    writer.finalize()
    Path(record["tension_file"]).write_text(contents, encoding="utf-8")
    # An implicit index can shift [10, 20] into the time column and erase the range.
    with pytest.raises(ValueError):
        EfficientDataReaderV2(tmp_path).read_scaled_tension("cfg", np.int32(1), np.int32(1))


@pytest.mark.parametrize("bad", [
    None, True, np.bool_(False), np.nan, np.ma.masked, np.timedelta64(1, "s"),
    np.datetime64("2020-01-01"), 1j, " ", "../cfg",
])
def test_reader_validates_configuration_before_lookup(tmp_path, bad):
    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", 1, 1, [0, 1], [10, 20], 1, 0, "wind", "wave")
    writer.finalize()
    with pytest.raises(ValueError, match="config_id"):
        EfficientDataReaderV2(tmp_path).read_scaled_tension(bad, 1, 1)


@pytest.mark.parametrize("row", ["1,1,0,0,wind,wave", "1,1,0,wind", "1,1,0,wind,"])
def test_shifted_or_short_lookup_row_is_refused(tmp_path, row):
    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", 1, 1, [0, 1], [0, 20], 1, 0, "wind", "wave")
    writer.finalize()
    path = tmp_path / "metadata/metadata_lookup.csv"
    # An extra field turns metadata_id into an implicit index and shifts
    # wind_factor 1 to 0, so the saved 20 kN wind load reads back with no factor.
    header = "metadata_id,wind_factor,wave_factor,wind_reference,wave_reference"
    path.write_text(f"{header}\n{row}\n", encoding="utf-8")
    with pytest.raises(ValueError):
        EfficientDataReaderV2(tmp_path)


def test_shifted_mapping_row_is_refused(tmp_path):
    writer = EfficientOutputWriterV2(tmp_path)
    writer.write_scaled_tension("cfg", 1, 1, [0, 1], [0, 20], 1, 0, "wind", "wave")
    writer.finalize()
    path = tmp_path / "metadata/file_metadata_mapping.csv"
    header, row = path.read_text(encoding="utf-8").splitlines()
    path.write_text(f"{header}\nextra,{row}\n", encoding="utf-8")
    with pytest.raises(ValueError):
        EfficientDataReaderV2(tmp_path)
