"""Synthetic checks for reference histories and rainflow exports."""

import json

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import reference_seastate_processor as ref
from digitalmodel.structural.fatigue_apps import strut_foundation_processor as strut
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
