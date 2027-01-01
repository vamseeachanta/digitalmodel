"""Synthetic checks for reference histories and rainflow exports."""

import json
from dataclasses import replace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import integrated_processor as batch
from digitalmodel.structural.fatigue_apps import reference_seastate_processor as ref
from digitalmodel.structural.fatigue_apps import strut_foundation_processor as strut
from digitalmodel.structural.fatigue_apps.integrated_processor_with_naming import (
    IntegratedFatigueProcessorWithNaming,
)
from digitalmodel.structural.fatigue_apps.rainflow_counting import RainflowCounter


CONDITION = ref.FatigueCondition(7, 10, 90, 0.5, 2.7, 90, 100)
CONFIG = next(iter(ref.ReferenceSeaStateProcessor.DEFAULT_CONFIGS))


def _csv(path, time, tension):
    path.parent.mkdir(exist_ok=True, parents=True)
    pd.DataFrame({"time": time, "Effective Vessel End": tension}).to_csv(path, index=False)


@pytest.mark.parametrize("processor", ["reference", "strut"])
def test_condition_csv(tmp_path, monkeypatch, processor):
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/fatigue_conditions.csv"
    path.parent.mkdir()
    # INPUT_FILE_STRUCTURE.md
    path.write_text("condition_id,wind_speed,wind_direction,hs,tp,wave_direction,occurrence_pct\n"
                    "7,10,90,0.5,2.7,90,100\n")
    def load():
        if processor == "reference":
            return ref.ReferenceSeaStateProcessor(tmp_path).load_fatigue_conditions(path)
        return strut.LoadScaler(strut.ProductionDataHandler(tmp_path)).fatigue_conditions

    assert vars(load()[0]) == vars(CONDITION)
    path.write_text("condition_id,hs\n7,0.5\n")
    with pytest.raises(ValueError, match="wind_speed"):
        load()


def _processor(tmp_path):
    table = tmp_path / "stress.csv"
    table.write_text("Tension Range (kN),Stress Range (Mpa)\n0,0\n400,100\n")
    return ref.ReferenceSeaStateProcessor(
        tmp_path, output_path=tmp_path / "results", stress_table_path=table,
        sn_curve=ref.SNCurveParameters("synthetic", 12, 3),
    )


def test_missing_history_cannot_establish_life(tmp_path):
    for name in ("wind_090deg", "wave_090deg_Tp270cs"):
        (tmp_path / CONFIG / name).mkdir(parents=True)
    proc = _processor(tmp_path)
    assert not proc.run_analysis([CONDITION], [2], [CONFIG])
    assert not proc.summary and not proc.results


def _flat_or_peak(tmp_path, peak):
    time = np.linspace(0, 20, 401)
    loads = np.zeros_like(time)
    loads[200] = peak
    _csv(tmp_path / CONFIG / "wind_090deg/Strut2.csv", time, loads)
    _csv(tmp_path / CONFIG / "wave_090deg_Tp270cs/Strut2.csv", time, 0)
    return _processor(tmp_path)


def test_elapsed_damage(tmp_path):
    result = _flat_or_peak(tmp_path, 400).process_fatigue_condition(CONFIG, CONDITION, 2)
    # One cycle with N = 10**12 / 100**3 over 20 s.
    assert result.annual_damage == pytest.approx(31557600 / (20 * 1e6))


def test_flat_history_cannot_establish_life(tmp_path):
    # A flat record has no cycles; like main's calculator, it cannot establish life.
    proc = _flat_or_peak(tmp_path, 0)
    assert proc.process_fatigue_condition(CONFIG, CONDITION, 2) is None
    assert not proc.run_analysis([CONDITION], [2], [CONFIG])
    assert not proc.summary and not proc.results


def test_new_reference_names(tmp_path):
    for name, loads in [("REF_WIND01", [10, 20, 10]), ("REF_WAVE01", [5, 15, 5])]:
        _csv(tmp_path / f"unit_mwl_{name}_Strut1.csv", [0, 1, 2], loads)
    scaler = strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
    sea = strut.SeaState("SS002", 10, 0, 0.5, 2.7, 0, 100)
    loads, _ = scaler.process_sea_state("unit", sea, 1)
    np.testing.assert_array_equal(loads, [15, 35, 15])


def test_misaligned_loads(tmp_path):
    time = np.arange(5)*0.5
    _csv(tmp_path / "unit_mwl_wind01_Strut1.csv", time, [10, 20, 10, 20, 10])
    _csv(tmp_path / "unit_mwl_wave01_Strut1.csv", time+0.5, [20, 10, 20, 10, 20])
    scaler = strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
    sea = strut.SeaState("SS002", 10, 0, 0.5, 2.7, 0, 100)
    with pytest.raises(ValueError, match="timestamp"):
        scaler.process_sea_state("unit", sea, 1)


def test_unique_cycle_files(tmp_path):
    out = tmp_path / "out"
    for i in [1, 2]:
        np.savez(tmp_path / f"FC001_Strut{i}.npz", combined_loads=[0, 20*i, 0],
                 metadata=json.dumps({"condition_id": 1}))
    RainflowCounter(output_dir=out).process_batch(tmp_path)
    for i in [1, 2]:
        data = pd.read_csv(out / f"FC001_Strut{i}_cycles.csv", comment="#")
        assert data["range"].tolist() == [20*i]
        assert data["cycles"].tolist() == [1]


def test_histogram_maximum(tmp_path):
    counter = RainflowCounter(output_dir=tmp_path, bin_width=0.3)
    _, counts = counter.create_cycle_histogram(np.array([0.9]), np.array([1]))
    np.testing.assert_array_equal(counts, [0, 0, 1])


def test_duplicate_output_stems(tmp_path):
    for name in ("a", "b"):
        folder = tmp_path / name
        folder.mkdir()
        np.savez(folder / "same.npz", combined_loads=[0, 20, 0])
    counter = RainflowCounter(output_dir=tmp_path / "out")
    with pytest.raises(ValueError, match="duplicate"):
        counter.process_batch(tmp_path, "*/*.npz")
    assert not list(counter.output_dir.glob("*.csv"))


def test_bad_timestamps(tmp_path):
    for name in ("wind_090deg", "wave_090deg_Tp270cs"):
        _csv(tmp_path / CONFIG / name / "Strut2.csv", [0, 1, 1], [0, 400, 0])
    with pytest.raises(ValueError, match="timestamp"):
        _processor(tmp_path).process_fatigue_condition(CONFIG, CONDITION, 2)


def _indexed_csv(path, time, tension, time_name="time"):
    """A CSV saved with its row index first and the time column second."""
    path.parent.mkdir(exist_ok=True, parents=True)
    pd.DataFrame({time_name: time, "Effective Vessel End": tension}).to_csv(path, index=True)


def _peak_history(tmp_path, writer=_indexed_csv, **kw):
    time = np.linspace(0, 20, 401)
    loads = np.zeros_like(time)
    loads[200] = 400
    writer(tmp_path / CONFIG / "wind_090deg/Strut2.csv", time, loads, **kw)
    writer(tmp_path / CONFIG / "wave_090deg_Tp270cs/Strut2.csv", time, 0 * time, **kw)


@pytest.mark.parametrize("time_name", ["time", "Time (s)", "time [s]", "time_s"])
def test_leading_index_is_not_time(tmp_path, time_name):
    """Review round 2 point 2: the index 0-400 must not be read as 400 seconds."""
    _peak_history(tmp_path, time_name=time_name)
    result = _processor(tmp_path).process_fatigue_condition(CONFIG, CONDITION, 2)
    # 31,557,600 s/yr / (20 s * 10**6 cycles to failure) = 1.57788, not 0.078894.
    assert result.annual_damage == pytest.approx(1.57788)


def test_strut_leading_index_is_not_time(tmp_path):
    time = np.linspace(0, 20, 401)
    for name in ("wind01", "wave01"):
        _indexed_csv(tmp_path / f"unit_mwl_{name}_Strut1.csv", time, np.ones_like(time))
    scaler = strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
    sea = strut.SeaState("SS002", 10, 0, 0.5, 2.7, 0, 100)
    _, meta = scaler.process_sea_state("unit", sea, 1)
    assert meta["duration_s"] == pytest.approx(20.0)


@pytest.mark.parametrize("columns", [
    {"Unnamed": [0, 1, 2]},                       # no time column at all
    {"time": [0, 1, 2], "Time (s)": [0, 1, 2]},   # two time columns
    {"Time (h)": [0, 1, 2]},                      # not in seconds
])
def test_missing_or_ambiguous_time_column(tmp_path, columns):
    for name in ("wind_090deg", "wave_090deg_Tp270cs"):
        path = tmp_path / CONFIG / name / "Strut2.csv"
        path.parent.mkdir(parents=True)
        pd.DataFrame({**columns, "Effective Vessel End": [0, 400, 0]}).to_csv(path, index=False)
    with pytest.raises(ValueError, match="timestamp"):
        _processor(tmp_path).process_fatigue_condition(CONFIG, CONDITION, 2)


def test_repeated_time_header(tmp_path):
    for name in ("wind_090deg", "wave_090deg_Tp270cs"):
        path = tmp_path / CONFIG / name / "Strut2.csv"
        path.parent.mkdir(parents=True)
        path.write_text("time,time,Effective Vessel End\n0,5,0\n1,6,400\n2,7,0\n")
    # An ambiguous history is refused outright, never read as a missing one.
    with pytest.raises(ValueError, match="Repeated CSV columns"):
        _processor(tmp_path).process_fatigue_condition(CONFIG, CONDITION, 2)


@pytest.mark.parametrize("processor", ["reference", "strut"])
def test_repeated_condition_header(tmp_path, monkeypatch, processor):
    """Review round 2 point 5: occurrence_pct twice (0 and 100) must be refused."""
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/fatigue_conditions.csv"
    path.parent.mkdir()
    path.write_text("condition_id,wind_speed,wind_direction,hs,tp,wave_direction,"
                    "occurrence_pct,occurrence_pct\n7,10,90,0.5,2.7,90,0,100\n")
    with pytest.raises(ValueError, match="Repeated"):
        if processor == "reference":
            ref.ReferenceSeaStateProcessor(tmp_path).load_fatigue_conditions(path)
        else:
            strut.LoadScaler(strut.ProductionDataHandler(tmp_path))


def test_output_cannot_overwrite_input(tmp_path):
    """Review round 2 point 4: unit.npz must not write over the input unit_cycles.csv."""
    np.savez(tmp_path / "unit.npz", combined_loads=[0, 20, 0],
             metadata=json.dumps({"condition_id": 7}))
    history = tmp_path / "unit_cycles.csv"
    pd.DataFrame({"time": [0, 1, 2], "load": [0, 30, 0]}).to_csv(history, index=False)
    before = history.read_bytes()
    with pytest.raises(ValueError, match="overwrite"):
        RainflowCounter(output_dir=tmp_path).process_batch(tmp_path, "unit*")
    assert history.read_bytes() == before


# Review round 3 (the second reader).


@pytest.mark.parametrize("processor", ["reference", "strut"])
@pytest.mark.parametrize("blank", ["\n", "\r\n", " \n"])
def test_blank_line_before_repeated_condition_header(tmp_path, monkeypatch, processor, blank):
    """Point 1: pandas skips a leading blank line, so the header it reads is checked."""
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/fatigue_conditions.csv"
    path.parent.mkdir()
    path.write_text(blank + "condition_id,wind_speed,wind_direction,hs,tp,wave_direction,"
                    "occurrence_pct,occurrence_pct\n7,10,90,0.5,2.7,90,0,100\n", newline="")
    with pytest.raises(ValueError, match="Repeated CSV columns.*occurrence_pct"):
        if processor == "reference":
            ref.ReferenceSeaStateProcessor(tmp_path).load_fatigue_conditions(path)
        else:
            strut.LoadScaler(strut.ProductionDataHandler(tmp_path))


def test_blank_line_before_repeated_time_header(tmp_path):
    """Point 1: two time columns after a blank line are refused, not read as 0-20 s."""
    for name in ("wind_090deg", "wave_090deg_Tp270cs"):
        path = tmp_path / CONFIG / name / "Strut2.csv"
        path.parent.mkdir(parents=True)
        path.write_text("\ntime,time,Effective Vessel End\n0,0,0\n1,10,400\n2,20,0\n")
    with pytest.raises(ValueError, match="Repeated CSV columns.*time"):
        _processor(tmp_path).process_fatigue_condition(CONFIG, CONDITION, 2)


def test_default_pattern_keeps_load_history(tmp_path):
    """Point 2: *.npz does not select unit_cycles.csv, yet the history must survive."""
    np.savez(tmp_path / "unit.npz", combined_loads=[0, 20, 0],
             metadata=json.dumps({"condition_id": 7}))
    history = tmp_path / "unit_cycles.csv"
    pd.DataFrame({"time": [0, 1, 2], "load": [0, 30, 0]}).to_csv(history, index=False)
    before = history.read_bytes()
    with pytest.raises(ValueError, match="Refusing to overwrite"):
        RainflowCounter(output_dir=tmp_path).process_batch(tmp_path)
    assert history.read_bytes() == before
    assert not (tmp_path / "rainflow_summary.csv").exists()


def test_default_pattern_replaces_prior_cycle_report(tmp_path):
    """Point 2: a cycle report from an earlier run may still be replaced."""
    np.savez(tmp_path / "unit.npz", combined_loads=[0, 20, 0],
             metadata=json.dumps({"condition_id": 7}))
    counter = RainflowCounter(output_dir=tmp_path / "out")
    counter.process_batch(tmp_path)
    counter.process_batch(tmp_path)
    data = pd.read_csv(tmp_path / "out/unit_cycles.csv", comment="#")
    assert data["range"].tolist() == [20]


def _bom_csv(path, time, tension):
    path.parent.mkdir(exist_ok=True, parents=True)
    pd.DataFrame({"time": time, "Effective Vessel End": tension}).to_csv(
        path, index=False, encoding="utf-8-sig")
    assert path.read_bytes().startswith(b"\xef\xbb\xbftime,")


def test_utf8_signature_strut_history(tmp_path):
    """Point 3: an Excel 'CSV UTF-8' history keeps its time header."""
    for name in ("wind01", "wave01"):
        _bom_csv(tmp_path / f"unit_mwl_{name}_Strut1.csv", [0, 1, 2], [0, 100, 0])
    scaler = strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
    sea = strut.SeaState("SS002", 10, 0, 0.5, 2.7, 0, 100)
    loads, meta = scaler.process_sea_state("unit", sea, 1)
    np.testing.assert_array_equal(loads, [0, 200, 0])
    assert meta["duration_s"] == 2


def test_utf8_signature_reference_history(tmp_path):
    """Point 3: the reference loader decodes the signature too."""
    _bom_csv(tmp_path / CONFIG / "wind_090deg/Strut2.csv", [0, 1, 2], [0, 100, 0])
    times, tensions = ref.ReferenceSeaStateProcessor(tmp_path).load_strut_data(
        CONFIG, "wind_090deg", 2)
    np.testing.assert_array_equal(times, [0, 1, 2])
    np.testing.assert_array_equal(tensions, [0, 100, 0])


def test_latin1_history_still_read(tmp_path):
    """Point 3: a legacy Latin-1 history (a degree sign, no signature) is still read."""
    path = tmp_path / CONFIG / "wind_090deg/Strut2.csv"
    path.parent.mkdir(parents=True)
    path.write_bytes("time,Effective Vessel End,Angle (°)\n0,0,1\n1,100,1\n2,0,1\n".encode("latin-1"))
    times, tensions = ref.ReferenceSeaStateProcessor(tmp_path).load_strut_data(
        CONFIG, "wind_090deg", 2)
    np.testing.assert_array_equal(tensions, [0, 100, 0])


@pytest.fixture
def integrated(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    table = tmp_path / "stress.csv"
    table.write_text("Tension Range (kN),Stress Range (Mpa)\n0,0\n400,100\n")
    return batch.IntegratedFatigueProcessor(
        batch.ProductionDataHandler(tmp_path), ref.SNCurveParameters("synthetic", 12, 3),
        stress_table_path=table,
    )


@pytest.mark.parametrize("occurrence", [100, 50])
def test_integrated_indexed_exposure(tmp_path, integrated, occurrence):
    _peak_history(tmp_path, time_name="Time (s)")
    case = replace(CONDITION, occurrence=occurrence)
    result = integrated.process_fatigue_condition(CONFIG, case, np.int32(2))
    annual = 365.25 * 86400 / 20 * (100**3 / 10**12) * occurrence / 100
    assert result["annual_damage"] == pytest.approx(annual)
    assert result["fatigue_life_years"] == pytest.approx(1 / annual)
    assert result["fatigue_life_years"] < 20


@pytest.mark.parametrize("header,grid", [
    ("time", [0.5, 1.5, 2.5]), ("time", [0, np.nan, 2]), ("time", [None] * 3),
    ("time", [False, True, False]), ("time", [0, "bad", 2]), ("Time (ms)", [0, 1, 2]),
])
def test_integrated_index_cannot_hide_invalid_time(tmp_path, integrated, header, grid):
    _indexed_csv(tmp_path / CONFIG / "wind_090deg/Strut2.csv", [0, 1, 2], [0, 400, 0])
    _indexed_csv(tmp_path / CONFIG / "wave_090deg_Tp270cs/Strut2.csv", grid, [0] * 3, header)
    with pytest.raises(ValueError, match="time"):
        integrated.process_fatigue_condition(CONFIG, CONDITION, 2)


@pytest.fixture
def named(tmp_path, integrated):
    processor = IntegratedFatigueProcessorWithNaming(
        strut.ProductionDataHandler(tmp_path), stress_table_path=tmp_path / "stress.csv",
    )
    processor.fatigue_calculator = integrated.fatigue_calculator
    return processor


SEA = strut.SeaState("SS001", 10, 90, 0.5, 2.7, 90, 100)


def _reference_pair(tmp_path, grid, peak):
    for name, loads in [("WIND", [0, peak, 0]), ("WAVE", [0, 0, 0])]:
        _indexed_csv(tmp_path / f"{CONFIG}_mwl_REF_{name}01_Strut2.csv", grid, loads)


def test_flat_named_configuration_is_incomplete(tmp_path, named):
    _reference_pair(tmp_path, [0, 1, 2], 0)
    assert named.process_configuration(CONFIG, [2], [CONDITION]) == ([], {})
    assert not named.namers[CONFIG].get_summary_filename().exists()


def test_flat_sea_state_is_incomplete(tmp_path, named):
    _reference_pair(tmp_path, [0, 1, 2], 0)
    assert named.process_single_sea_state(CONFIG, SEA, 2) is None


def test_flat_integrated_batch_is_incomplete(tmp_path, integrated):
    _flat_or_peak(tmp_path, 0)
    integrated.fatigue_conditions = [CONDITION]
    assert batch.main(processor=integrated, strut_nums=[2]) == ([], {})


@pytest.mark.parametrize("grid", [[0, 1, 2], [8, 8.25, 10]])
@pytest.mark.parametrize("case", [CONDITION, SEA])
def test_named_export_preserves_seconds(tmp_path, named, case, grid):
    _reference_pair(tmp_path, grid, 400)
    run = named.process_single_sea_state if case is SEA else named.process_single_condition
    result = run(CONFIG, case, np.int32(2))
    assert result["annual_damage"] == pytest.approx(365.25 * 86400 / (2 * 10**6))
    path = named.namers[CONFIG].get_combined_filename(case.id, 2)
    exported = pd.read_csv(path)
    np.testing.assert_array_equal(exported["Time"], grid)
    np.testing.assert_array_equal(exported["Effective_Tension_kN"], [0, 400, 0])


def test_strut_export_preserves_seconds(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    grid = [8, 8.25, 10]
    _reference_pair(tmp_path, grid, 400)
    summary = strut.main(tmp_path)
    path = tmp_path / "output" / CONFIG / "FC001_Strut2_combined.csv"
    np.testing.assert_array_equal(pd.read_csv(path)["time_s"], grid)
    assert summary[0]["duration_s"] == 2
    assert "time_s" not in summary[0]


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1j, "bad",
])
def test_scaler_rejects_invalid_strut(tmp_path, bad):
    scaler = strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
    with pytest.raises((ValueError, TypeError), match="strut_num"):
        scaler.process_sea_state(CONFIG, SEA, bad)


@pytest.mark.parametrize("values", [[False, True, False], [None] * 3, [0, np.nan, 0], [0, "bad", 0]])
def test_scaler_refuses_invalid_tension(tmp_path, values):
    _reference_pair(tmp_path, [0, 1, 2], 400)
    _csv(tmp_path / f"{CONFIG}_mwl_REF_WIND01_Strut2.csv", [0, 1, 2], values)
    scaler = strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
    with pytest.raises(ValueError, match="tension"):
        scaler.process_fatigue_condition(CONFIG, CONDITION, np.int32(2))


@pytest.mark.parametrize("field,value", [
    ("id", np.timedelta64(2, "s")), ("wind_speed", np.bool_(True)), ("hs", np.ma.masked),
    ("wave_dir", None), ("tp", np.nan), ("occurrence", "bad"), ("wind_dir", 1j),
])
def test_direct_scaling_validates_condition(tmp_path, field, value):
    scaler = strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
    with pytest.raises((ValueError, TypeError), match=field):
        scaler.process_fatigue_condition(CONFIG, replace(CONDITION, **{field: value}), 2)


def test_named_export_requires_boolean_flag(named, tmp_path):
    _reference_pair(tmp_path, [0, 1, 2], 400)
    with pytest.raises(TypeError, match="save_intermediate"):
        named.process_single_condition(CONFIG, CONDITION, 2, save_intermediate=np.nan)


def test_progress_export_preserves_seconds(tmp_path, monkeypatch):
    from digitalmodel.structural.fatigue_apps.strut_foundation_processor_with_progress import (
        ProductionDataHandlerWithProgress,
    )

    monkeypatch.chdir(tmp_path)
    grid = [8, 8.25, 10]
    _reference_pair(tmp_path, grid, 400)
    summary = ProductionDataHandlerWithProgress(tmp_path).process_single_analysis(
        CONFIG, CONDITION, np.int32(2), tmp_path,
    )
    exported = pd.read_csv(tmp_path / "FC007_Strut2_combined.csv")
    np.testing.assert_array_equal(exported["time_s"], grid)
    assert "time_s" not in summary


def test_condition_csv_cannot_coerce_boolean_wind(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/fatigue_conditions.csv"
    path.parent.mkdir()
    path.write_text("condition_id,wind_speed,wind_direction,hs,tp,wave_direction,"
                    "occurrence_pct\n7,True,90,0.5,2.7,90,100\n")
    with pytest.raises(ValueError, match="condition"):
        strut.LoadScaler(strut.ProductionDataHandler(tmp_path))


SEA_FIELDS = ["Wind Speed (m/s)", "Wind Dir (°)", "Hs (m)", "Tp (s)", "Wave Dir (°)", "Occurrence (%)"]


@pytest.mark.parametrize("field", SEA_FIELDS)
def test_sea_state_requires_physical_columns(tmp_path, monkeypatch, field):
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/sea_states.csv"
    path.parent.mkdir()
    pd.DataFrame([[10, 0, 0.5, 2.7, 0, 100]], columns=SEA_FIELDS).drop(columns=field).to_csv(
        path, index=False
    )
    with pytest.raises(ValueError, match="Missing"):
        strut.LoadScaler(strut.ProductionDataHandler(tmp_path))


@pytest.mark.parametrize("header,value", [
    ("Occurrence (%), Occurrence (%) ", "0,100"),
    ("Occurrence (%)", ""), ("Occurrence (%)", "NaN"), ("Occurrence (%)", "True"),
    ("Occurrence (%)", "101"), ("Occurrence (%)", "1j"), ("Occurrence (%)", "2026-01-01"),
])
def test_unusable_sea_state_occurrence(tmp_path, monkeypatch, header, value):
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/sea_states.csv"
    path.parent.mkdir()
    path.write_text("\n" + ",".join(SEA_FIELDS[:-1]) + f",{header}\n10,0,0.5,2.7,0,{value}\n")
    with pytest.raises((TypeError, ValueError), match="Occurrence|occurrence"):
        strut.LoadScaler(strut.ProductionDataHandler(tmp_path))


@pytest.mark.parametrize("units", [("MN", "kN"), ("kN", "MN"), ("MN",), ("kN/m",), ("kN", "[kN]")])
def test_ambiguous_or_wrong_tension_units(tmp_path, named, units):
    for name, peak in [("WIND", 400), ("WAVE", 0)]:
        data = {"time": [0, 1, 2]}
        for unit in units:
            label = unit if unit.startswith("[") else f"({unit})"
            data[f"Effective Vessel End {label}"] = [0, peak / 1000 if unit == "MN" else peak, 0]
        pd.DataFrame(data).to_csv(tmp_path / f"{CONFIG}_mwl_REF_{name}01_Strut2.csv", index=False)
    with pytest.raises(ValueError, match="kN"):
        named.process_single_sea_state(CONFIG, SEA, np.int32(2))
    assert not named.namers[CONFIG].get_combined_filename(SEA.id, 2).exists()


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1j, "bad", 1.5, 0,
])
def test_history_loader_rejects_invalid_strut(tmp_path, bad):
    with pytest.raises((TypeError, ValueError), match="strut_num"):
        strut.ProductionDataHandler(tmp_path).load_strut_data(CONFIG, "REF_WIND01", bad)


@pytest.mark.parametrize("occurrence", [50, 0])
@pytest.mark.parametrize("sea", [True, False])
def test_partial_strut_withholds_life(tmp_path, named, occurrence, sea):
    _reference_pair(tmp_path, [0, 1, 2], 40)
    case = SEA if sea else CONDITION
    run = named.process_configuration_with_sea_states if sea else named.process_configuration
    cases = [replace(case, occurrence=np.int32(occurrence)),
             replace(case, id="SS002" if sea else 8, wind_speed=0, occurrence=100 - occurrence)]
    results, summary = run(CONFIG, [np.int32(2)], cases)
    assert len(results) == 1
    assert results[0]["annual_damage"] == pytest.approx(365.25 * 86400 / 2 * 10**3 / 10**12 * occurrence / 100)
    assert summary["missing_contributions"]
    assert summary["min_fatigue_life"] is None
    assert summary["critical_strut"] is None
    assert "Strut2" not in summary["strut_lives"]
    row = pd.read_csv(named.namers[CONFIG].get_summary_filename()).iloc[0]
    assert row["missing_contributions"] == 1
    assert pd.isna(row["annual_damage"]) and pd.isna(row["fatigue_life_years"])


def test_sea_state_csv_all_rows_and_complete_strut(tmp_path, named):
    path = tmp_path / "input/sea_states.csv"
    path.parent.mkdir()
    path.write_text(",".join(SEA_FIELDS) + "\n" + "10,0,0.5,2.7,0,20\n" * 4 + "0,0,0.5,2.7,0,20\n")
    named.sea_states = named.load_scaler.load_sea_states()
    for number, wind, wave in [(1, 0, 400), (2, 400, 0)]:
        for name, peak in [("WIND", wind), ("WAVE", wave)]:
            pd.DataFrame({"time": [0, 1, 2], "Effective Vessel End (kN)": [0, peak, 0]}).to_csv(
                tmp_path / f"{CONFIG}_mwl_REF_{name}01_Strut{number}.csv", index=False
            )
    _, summary = named.process_configuration_with_sea_states(CONFIG, [1, 2])
    annual = 365.25 * 86400 / 2 * 100**3 / 10**12
    assert summary["missing_contributions"] == [f"{CONFIG} SS005 Strut2"]
    assert summary["min_fatigue_life"] is None
    assert summary["strut_lives"] == {"Strut1": pytest.approx(1 / annual)}
    rows = pd.read_csv(named.namers[CONFIG].get_summary_filename()).set_index("strut")
    assert rows.loc[1, "annual_damage"] == pytest.approx(annual)
    assert pd.isna(rows.loc[2, "fatigue_life_years"])


def test_flat_rerun_cannot_leave_previous_life(tmp_path, named):
    _reference_pair(tmp_path, [0, 1, 2], 400)
    run = named.process_configuration_with_sea_states
    run(CONFIG, [2], [SEA])
    path = named.namers[CONFIG].get_summary_filename()
    assert pd.read_csv(path).loc[0, "annual_damage"] == pytest.approx(365.25 * 86400 / (2 * 10**6))
    _reference_pair(tmp_path, [0, 1, 2], 0)
    assert run(CONFIG, [2], [SEA]) == ([], {})
    assert pd.read_csv(path)["fatigue_life_years"].isna().all()


def test_reference_row_must_match_header(tmp_path):
    history = tmp_path / f"{CONFIG}_mwl_REF_WIND01_Strut2.csv"
    # A surplus leading field would make pandas silently shift time and tension.
    history.write_text("time,Effective Vessel End (kN)\n0,0,0\n1,400,0\n2,500,0\n")
    with pytest.raises(ValueError, match="header"):
        strut.ProductionDataHandler(tmp_path).load_strut_data(CONFIG, "REF_WIND01", np.int32(2))


@pytest.mark.parametrize("reader", ["reference", "strut", "integrated"])
@pytest.mark.parametrize("row", ["7,10,10,0.5,2.7,10,100,0", "7,10,10,0.5,2.7,10"])
def test_condition_record_width(tmp_path, integrated, reader, row):
    path = tmp_path / "input/fatigue_conditions.csv"
    path.parent.mkdir()
    header = "condition_id,wind_speed,wind_direction,hs,tp,wave_direction,occurrence_pct"
    if reader == "integrated":
        header = "Row," + ",".join(SEA_FIELDS)
    path.write_text(f"{header}\n{row}\n", encoding="utf-8")
    # With a surplus zero, an inferred index changes occurrence from 100% to 0%.
    with pytest.raises(ValueError, match="header.*7 fields"):
        if reader == "reference":
            _processor(tmp_path).load_fatigue_conditions(path)
        elif reader == "strut":
            strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
        else:
            integrated.load_fatigue_conditions()


@pytest.mark.parametrize("reader", ["reference", "integrated"])
@pytest.mark.parametrize("malformed", ["trailing", "short", "late_extra"])
def test_history_record_width(tmp_path, integrated, reader, malformed):
    processor = _processor(tmp_path) if reader == "reference" else integrated
    for name, peak in [("wind_090deg", 40), ("wave_090deg_Tp270cs", 0)]:
        path = tmp_path / CONFIG / name / "Strut2.csv"
        path.parent.mkdir(parents=True)
        rows = ["0,0,0,0", f"0.1,1,{peak},{peak}", "0.2,2,0,0"]
        if malformed == "trailing":
            rows = [row + "," for row in rows]
        elif malformed == "short":
            rows[-1] = "0.2,2,0"  # Missing only the unused column.
        else:
            rows[-1] += ",0"
        path.write_text("time,Sample,Effective Vessel End (kN),Other (kN)\n"
                        + "\n".join(rows) + "\n")
    with pytest.raises(ValueError, match="header.*4 fields"):
        processor.process_fatigue_condition(CONFIG, CONDITION, np.int32(2))

    # A quoted comma is part of a single field. Sample remains a counter.
    for name, peak in [("wind_090deg", 40), ("wave_090deg_Tp270cs", 0)]:
        path = tmp_path / CONFIG / name / "Strut2.csv"
        path.write_text('time,Sample,Effective Vessel End (kN),Note\n'
                        f'0,0,0,first\n0.1,1,{peak},"middle, peak"\n0.2,2,0,last\n')
    result = processor.process_fatigue_condition(CONFIG, CONDITION, np.int32(2))
    values = vars(result) if reader == "reference" else result
    # One cycle at 40 kN = 10 MPa with the synthetic table and S-N curve.
    annual = 365.25 * 86400 / 0.2 * 10**3 / 10**12
    assert values["annual_damage"] == pytest.approx(annual)
    assert values["fatigue_life_years"] == pytest.approx(1 / annual)


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1j, "bad", 1.5, 0,
])
def test_reference_strut_requires_positive_integer(tmp_path, bad):
    with pytest.raises((TypeError, ValueError), match="strut_num"):
        _processor(tmp_path).load_strut_data(CONFIG, "wind_090deg", bad)


@pytest.mark.parametrize("field", ["config_name", "ref_dir"])
def test_reference_directory_required(tmp_path, field):
    arguments = dict(config_name=CONFIG, ref_dir="wind_090deg", strut_num=2)
    arguments[field] = " "
    with pytest.raises(ValueError, match=field):
        _processor(tmp_path).load_strut_data(**arguments)


@pytest.mark.parametrize("cell", ["", "NaN", "True", "1j", "2026-01-01", "01:00", "bad"])
@pytest.mark.parametrize("column", ["time", "tension"])
def test_reference_sample_domain(tmp_path, column, cell):
    path = tmp_path / CONFIG / "wind_090deg/Strut2.csv"
    path.parent.mkdir(parents=True)
    rows = [f"{cell},0" if column == "time" else f"{i},{cell}" for i in range(3)]
    path.write_text("time,Effective Vessel End (kN)\n" + "\n".join(rows))
    with pytest.raises(ValueError, match=column):
        _processor(tmp_path).load_strut_data(CONFIG, "wind_090deg", np.int32(2))


@pytest.mark.parametrize("record", ['" "', '0,"10', '0,10\x00bad', '0,"10"bad'])
def test_malformed_history_record(tmp_path, record):
    path = tmp_path / CONFIG / "wind_090deg/Strut2.csv"
    path.parent.mkdir(parents=True)
    path.write_text(f"time,Effective Vessel End (kN)\n{record}\n")
    with pytest.raises(ValueError, match="CSV"):
        _processor(tmp_path).load_strut_data(CONFIG, "wind_090deg", 2)


def test_blank_condition_path(tmp_path):
    with pytest.raises(ValueError, match="path"):
        _processor(tmp_path).load_fatigue_conditions(" ")


@pytest.mark.parametrize("headings", ["occurrence_pct, Occurrence (%)", "Occurrence (%),occurrence_pct "])
def test_conflicting_occurrence_aliases(tmp_path, monkeypatch, headings):
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/fatigue_conditions.csv"
    path.parent.mkdir()
    header = "Row,Wind Speed (m/s),Wind Dir (°),Hs (m),Tp (s),Wave Dir (°),"
    path.write_text(f"{header}{headings}\n7,10,90,0.5,2.7,90,0,100\n", encoding="utf-8")
    proc = _processor(tmp_path)
    with pytest.raises(ValueError, match="unique.*occurrence_pct"):
        proc.load_fatigue_conditions(path)
    with pytest.raises(ValueError, match="unique.*occurrence_pct"):
        strut.LoadScaler(strut.ProductionDataHandler(tmp_path))

    path.write_text(f"{header} Occurrence (%) \n7,10,90,0.5,2.7,90,100\n", encoding="utf-8")
    assert proc.load_fatigue_conditions(path) == [CONDITION]


def test_reference_wave_height_before_scaling(tmp_path):
    proc = _processor(tmp_path)
    path = tmp_path / "conditions.csv"
    header = "Row,Wind Speed (m/s),Wind Dir (°),hs,Tp (s),Wave Dir (°),Occurrence (%)"
    _csv(tmp_path / CONFIG / "wind_090deg/Strut2.csv", [0, 1, 2], [0, 200, 0])
    _csv(tmp_path / CONFIG / "wave_090deg_Tp270cs/Strut2.csv", [0, 1, 2], [0, 180, 0])
    path.write_text(f"{header}\n7,10,90,-0.5,2.7,90,100\n", encoding="utf-8")
    with pytest.raises(ValueError, match="hs"):
        proc.load_fatigue_conditions(path)

    path.write_text(f"{header}\n7,10,90,0.5,2.7,90,100\n", encoding="utf-8")
    case, = proc.load_fatigue_conditions(path)
    result = proc.process_fatigue_condition(CONFIG, case, np.int32(2))
    # Both scale factors are one. One cycle over two seconds at 100 MPa per 400 kN.
    peak = 200 + 180
    annual = 365.25 * 86400 / 2 * (peak * 100 / 400) ** 3 / 10**12
    assert result.max_tension == pytest.approx(peak)
    assert result.annual_damage == pytest.approx(annual)
    assert result.fatigue_life_years == pytest.approx(1 / annual)


@pytest.mark.parametrize("field,value", [
    ("hs", -0.5), ("wind_speed", -1), ("tp", 0), ("occurrence", 101),
    ("id", np.timedelta64(2, "s")), ("id", 1.5), ("wind_speed", np.bool_(True)),
    ("hs", np.ma.masked), ("tp", np.nan), ("wave_dir", None), ("wind_dir", 1j),
    ("wave_dir", np.datetime64("2026-01-01")), ("occurrence", "bad"), ("occurrence", True),
])
def test_reference_direct_condition_domain(tmp_path, field, value):
    proc = _processor(tmp_path)
    with pytest.raises((TypeError, ValueError), match=field):
        proc.process_fatigue_condition(CONFIG, replace(CONDITION, **{field: value}), 2)


@pytest.mark.parametrize("arguments", [{"config_name": " "}, {"strut_num": np.timedelta64(2, "s")}])
def test_reference_arguments_before_lookup(tmp_path, arguments):
    inputs = dict(config_name=CONFIG, condition=CONDITION, strut_num=2)
    with pytest.raises((TypeError, ValueError), match=next(iter(arguments))):
        _processor(tmp_path).process_fatigue_condition(**(inputs | arguments))
