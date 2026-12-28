"""Coincident load sums, a 2000 mm² stress lookup and fatigue plot values."""
import numpy as np
import pandas as pd
import pytest
from matplotlib import pyplot as plt

from digitalmodel.structural.fatigue_apps import validate_load_scaling_interactive as checks
from digitalmodel.structural.fatigue_apps.examples import load_scaling_runner as runner
from digitalmodel.structural.fatigue_apps.strut_foundation_processor_with_progress import (
    FatigueCondition, LoadScaler, ProductionDataHandlerWithProgress,
)
from digitalmodel.structural.fatigue_apps.tension_stress_conversion import TensionStressConverter
from digitalmodel.structural.fatigue_apps.visualizer import FatigueVisualizer


@pytest.fixture
def handler(tmp_path, monkeypatch):
    data = ProductionDataHandlerWithProgress(tmp_path)
    monkeypatch.setattr(LoadScaler, "select_closest_reference", lambda self, config, kind, *args: kind)
    return data


def history(config, kind, strut):
    if kind.startswith("wind"):
        return np.array([0, .2, .4]), np.array([100, 200, 100])
    return np.array([.2, .4, .6]), np.array([100, 0, 0])


def test_progress_time(handler, tmp_path):
    handler.load_strut_data = history
    fc = FatigueCondition(1, 10, 0, .5, 3, 0, 100)
    row = handler.process_single_analysis("A", fc, 1, tmp_path)
    assert row["max_tension"] == 300
    frame = pd.read_csv(tmp_path / "FC001_Strut1_combined.csv")
    assert frame.time_s.tolist() == [.2, .4]
    assert frame.effective_tension_kN.tolist() == [300, 100]


@pytest.mark.parametrize("v,hs", [(10, -.5), (-10, .5), (np.nan, .5), (10, np.inf)])
def test_physical_inputs(handler, tmp_path, v, hs):
    handler.load_strut_data = history
    with pytest.raises(ValueError):
        handler.process_single_analysis("A", FatigueCondition(1, v, 0, hs, 3, 0, 100), 1, tmp_path)


def test_duplicate_condition(handler, tmp_path):
    handler.load_strut_data = history
    (tmp_path / f"{next(iter(handler.configurations))}_mwl_wind_Strut1.csv").touch()
    conditions = [FatigueCondition(1, v, 0, .5, 3, 0, 50) for v in (20, 10)]
    with pytest.raises(ValueError, match="uplicate"):
        handler.process_all_configurations(conditions, [1], tmp_path)
    assert not list(tmp_path.rglob("*combined.csv"))


def converter(path, scf="location,scf\n007,2\n"):
    (path / "lookup.csv").write_text("Tension (kN),Stress (MPa)\n0,0\n100,50\n")
    (path / "scf.csv").write_text(scf)
    return TensionStressConverter(str(path / "lookup.csv"), str(path / "scf.csv"), str(path / "out"))


def test_location(tmp_path):
    conv = converter(tmp_path)
    (tmp_path / "FC001_007_cycles.csv").write_text("range,cycles\n100,1\n")
    summary = conv.process_batch(str(tmp_path), "*cycles.csv", {k: k for k in conv.scf_dict})
    assert summary.iloc[0]["max_stress_mpa"] == 100


def test_duplicate_header(tmp_path):
    with pytest.raises(ValueError, match="one scf"):
        converter(tmp_path, "location,scf,scf\nA,1,2\n")


def test_batch_collision(tmp_path):
    conv = converter(tmp_path)
    for folder, value in [("A", 100), ("B", 20)]:
        (tmp_path / folder).mkdir()
        (tmp_path / folder / "FC001_cycles.csv").write_text(f"range,cycles\n{value},1\n")
    with pytest.raises(ValueError, match="collision"):
        conv.process_batch(str(tmp_path), "*/FC001_cycles.csv")
    assert not list((tmp_path / "out").glob("*stress.csv"))


@pytest.mark.parametrize("a,b", [(2, -1), (1, np.nan), (1, np.inf), (0, 0)])
def test_cycle_weights(tmp_path, a, b):
    conv = converter(tmp_path)
    path = tmp_path / "cycles.csv"
    path.write_text(f"range,cycles\n20,{a}\n100,{b}\n")
    with pytest.raises(ValueError, match="cycles"):
        conv.process_rainflow_results(path)
    path.write_text("range,cycles\n20,1\n100,3\n")
    assert conv.process_rainflow_results(path)["statistics"]["weighted_mean_stress"] == 40


@pytest.mark.parametrize("occurrence", [None, [60], [120, -20], [np.nan]])
def test_confirmation_cannot_override(tmp_path, monkeypatch, occurrence):
    monkeypatch.setattr(checks, "wait_for_confirmation", lambda *args: True)
    validator = checks.LoadScalingValidator()
    validator.input_dir = validator.sample_data_dir = tmp_path
    if occurrence is None:
        (tmp_path / "fsts_l015_mwl_wind01_Strut1.csv").write_text("t,F\n0,100\n1,NaN\n")
        assert not validator.validate_with_sample_data()
    else:
        pd.DataFrame({"Row": 1, "Wind Speed (m/s)": 10, "Hs (m)": .5,
                      "Occurrence (%)": occurrence}).to_csv(tmp_path / "fatigue_seastates_sample.csv", index=False)
        assert not validator.validate_scaling_factors()
    assert not validator.all_steps_passed
    assert not any(entry["status"] == "PASSED" for entry in validator.validation_log)


@pytest.fixture
def example(tmp_path, monkeypatch):
    monkeypatch.setattr(runner, "INPUT_DIR", tmp_path)
    return runner.LoadScalingProcessor(tmp_path, tmp_path)


def test_runner_time(example):
    example.load_time_series = history
    result = example.process_fatigue_condition(1, "A", 1, 1, 1)
    assert result["time"].tolist() == [.2, .4]
    assert result["combined"].tolist() == [300, 100]


def test_runner_references(example, tmp_path):
    (tmp_path / "reference_seastates.csv").write_text(
        "env reference,Wind Dir [deg],Wave Dir [deg],Tp [s]\n"
        "wind01,0,,\nwind02,45,,\nwave01,,0,2.7\nwave02,,45,6\nwave03,,45,2.7\n")
    (tmp_path / "fatigue_seastates_sample.csv").write_text(
        "Row,Wind Speed (m/s),Hs (m),Occurrence (%),Wind Dir (deg),Wave Dir (deg),Tp (s),tag\n"
        "1,10,0.5,100,45,45,2.7,A\n")
    forces = {"wind01": 110, "wind02": 220, "wave01": 20, "wave02": 30, "wave03": 40}
    example.load_time_series = lambda c, k, s: (np.array([0]), np.array([forces[k]]))
    assert example.process_all_conditions("A").max_tension.tolist() == [260] * 8


def test_numeric_row(example, tmp_path):
    csv = tmp_path / "fatigue_seastates_sample.csv"
    csv.write_text("Row,Wind Speed (m/s),Hs (m),Occurrence (%)\n1,10,.5,100\n")
    example.load_time_series = history
    example.process_all_conditions("A")
    assert (tmp_path / "A/FC001_Strut1_combined.csv").exists()
    csv.write_text("Row,Wind Speed (m/s),Hs (m),Occurrence (%)\n1.5,10,.5,100\n")
    with pytest.raises(ValueError, match="Row"):
        example.process_all_conditions("A")


@pytest.mark.parametrize("v,hs", [(-10, .5), (10, -.5), (10, np.nan)])
def test_runner_inputs(example, v, hs):
    with pytest.raises(ValueError):
        example.calculate_scaling_factors(pd.DataFrame(
            {"Row": [1], "Wind Speed (m/s)": v, "Hs (m)": hs, "Occurrence (%)": 100}))


@pytest.fixture
def plots(tmp_path, monkeypatch):
    monkeypatch.setattr(plt, "savefig", lambda *args, **kwargs: None)
    yield FatigueVisualizer(tmp_path)
    plt.close("all")


def test_missing_damage(plots):
    with pytest.raises(ValueError, match="damage"):
        plots.plot_damage_histogram(pd.DataFrame({
            "condition_id": [1], "max_stress_range": 50, "damage": np.nan, "annual_damage": np.nan}))


def test_missing_life(plots):
    configs = [dict(config_name=name, weight_pct=50, min_fatigue_life=10, strut_lives=lives)
               for name, lives in [("A", {1: 10}), ("B", {1: 10, 2: np.inf})]]
    fig = plots.plot_configuration_comparison({"configurations": configs, "overall_fatigue_life": 10})
    values = fig.axes[2].images[0].get_array()
    assert np.ma.is_masked(values[0, 1])
    assert values[1, 1] == 1000
    assert "Safety Factor: 0.50" in fig.axes[3].texts[0].get_text()


def test_boolean_target(plots):
    with pytest.raises(ValueError, match="design life"):
        plots.plot_configuration_comparison({"design_life_years": True})


def test_sorted_distribution(plots):
    line = plots.plot_rainflow_results([20, 10], [1, 3]).axes[1].lines[0]
    np.testing.assert_array_equal(line.get_xdata(), [10, 20])
    np.testing.assert_array_equal(line.get_ydata(), [75, 100])


def test_runner_duplicate_numeric_ids(example, tmp_path):
    # Review round 2, point 2: rows 1 and 1.0 at 20 and 10 m/s give 900 and
    # 300 kN; both would write FC001_Strut*_combined.csv.
    (tmp_path / "fatigue_seastates_sample.csv").write_text(
        "Row,Wind Speed (m/s),Hs (m),Occurrence (%)\n1,20,0.5,50\n1.0,10,0.5,50\n")
    example.load_time_series = lambda c, k, s: (
        np.array([0.0]), np.array([200.0 if k.startswith("wind") else 100.0]))
    with pytest.raises(ValueError, match="Duplicate"):
        example.process_all_conditions("A")
    assert not list(tmp_path.rglob("*combined.csv"))
    assert not (tmp_path / "scaling_factors.csv").exists()


def test_runner_distinct_ids_scale(example, tmp_path):
    # (20/10)^2 x 200 + 0.5/0.5 x 100 = 900 kN; (10/10)^2 x 200 + 100 = 300 kN.
    (tmp_path / "fatigue_seastates_sample.csv").write_text(
        "Row,Wind Speed (m/s),Hs (m),Occurrence (%)\n1,20,0.5,50\n2,10,0.5,50\n")
    example.load_time_series = lambda c, k, s: (
        np.array([0.0]), np.array([200.0 if k.startswith("wind") else 100.0]))
    summary = example.process_all_conditions("A")
    assert sorted(set(summary.max_tension)) == [300, 900]
    assert pd.read_csv(tmp_path / "A/FC001_Strut1_combined.csv").effective_tension.tolist() == [900]


@pytest.mark.parametrize("field,value,error", [
    ("Row", np.nan, ValueError), ("Row", True, TypeError), ("Row", "1", TypeError),
    ("Hs (m)", np.timedelta64(1, "s"), TypeError), ("Wind Speed (m/s)", 1 + 0j, TypeError),
    ("Wind Speed (m/s)", None, TypeError)])
def test_runner_unusual_inputs(example, field, value, error):
    row = {"Row": 1, "Wind Speed (m/s)": 10.0, "Hs (m)": .5, "Occurrence (%)": 100}
    row[field] = value
    with pytest.raises(error):
        example.calculate_scaling_factors(pd.DataFrame([row], dtype=object))


def test_runner_numpy_integer_row(example):
    frame = pd.DataFrame({"Row": np.array([7], dtype=np.int32), "Wind Speed (m/s)": np.int32(10),
                          "Hs (m)": .5, "Occurrence (%)": 100})
    assert example.calculate_scaling_factors(frame).condition_id.tolist() == [7]


def test_batch_case_alias(tmp_path):
    # Review round 2, point 3: FC001 and fc001 name one file on Windows.
    conv = converter(tmp_path)
    for folder, stem, value in [("A", "FC001", 100), ("B", "fc001", 20)]:
        (tmp_path / folder).mkdir()
        (tmp_path / folder / f"{stem}_cycles.csv").write_text(f"range,cycles\n{value},1\n")
    with pytest.raises(ValueError, match="collision"):
        conv.process_batch(str(tmp_path), "*/*_cycles.csv")
    assert not list((tmp_path / "out").glob("*"))


def test_batch_hard_link_alias(tmp_path):
    conv = converter(tmp_path)
    for stem in ("FC001", "FC002"):
        (tmp_path / f"{stem}_cycles.csv").write_text("range,cycles\n100,1\n")
    out = tmp_path / "out"
    out.mkdir(exist_ok=True)
    (out / "FC001_cycles_stress.csv").write_text("keep\n")
    (out / "FC002_cycles_stress.csv").hardlink_to(out / "FC001_cycles_stress.csv")
    with pytest.raises(ValueError, match="collision"):
        conv.process_batch(str(tmp_path), "*_cycles.csv")
    assert (out / "FC001_cycles_stress.csv").read_text() == "keep\n"


@pytest.mark.parametrize("ranges,counts", [
    ([20, 10], [1, 3, 96]), ([20, 10, 5], [1, 3]), ([], []), ([[20, 10]], [[1, 3]])])
def test_rainflow_shapes(plots, ranges, counts):
    # Review round 2, point 5: [20, 10] with [1, 3, 96] dropped 96 cycles.
    with pytest.raises(ValueError):
        plots.plot_rainflow_results(ranges, counts)


@pytest.mark.parametrize("counts", [
    [1, np.nan], [1, -3], [True, 3], np.ma.masked_array([1, 3], mask=[0, 1]), ["1", "3"],
    np.array([1, 3], dtype="timedelta64[s]"), [1 + 0j, 3], [None, 3]])
def test_rainflow_counts_domain(plots, counts):
    with pytest.raises(ValueError, match="counts"):
        plots.plot_rainflow_results([20, 10], counts)


def test_rainflow_numpy_integers(plots):
    line = plots.plot_rainflow_results(np.array([20, 10], dtype=np.int32),
                                       np.array([1, 3], dtype=np.int32)).axes[1].lines[0]
    np.testing.assert_array_equal(line.get_ydata(), [75, 100])


# Closing round, open point 1: the integrated selector on this branch, with
# main's _number and _direction_distance helpers (from ed027c370b, #8745).
# Wave score = 0.7 * direction difference / 180 + 0.3 * |Tp - Tp_ref| / 10.
REFS = pd.DataFrame({
    "env reference": ["wind01", "wind02", "wave01", "wave02", "wave03"],
    "Wind Dir [deg]": [0, 45, None, None, None],
    "Wave Dir [deg]": [None, None, 0, 45, 45],
    "Tp [s]": [None, None, 2.7, 6, 2.7]})


@pytest.mark.parametrize("wind,wave,tp,expected", [
    # wave01 0.7*45/180 = 0.175, wave02 0.3*3.3/10 = 0.099, wave03 0
    (45, 45, 2.7, ("wind02", "wave03")),
    # wave02 0, wave03 0.3*3.3/10 = 0.099, wave01 0.175 + 0.099 = 0.274
    (45, 45, 6, ("wind02", "wave02")),
    # -315 deg is 45 deg; 350 deg is 10 deg from wave01 (0.0389) and 55 deg from wave03 (0.2139)
    (-315, 350, 2.7, ("wind02", "wave01")),
    # 20 deg is 20 from wind01 and 25 from wind02
    (20, 0, 2.7, ("wind01", "wave01")),
])
def test_integrated_selector_scores(wind, wave, tp, expected):
    from digitalmodel.structural.fatigue_apps.load_scaling import LoadScalingProcessor
    state = pd.Series({"Wind Dir (deg)": wind, "Wave Dir (deg)": wave, "Tp (s)": tp})
    assert LoadScalingProcessor.select_references(REFS, state) == expected
    # The instance method on main delegates to the same selection.
    processor = object.__new__(LoadScalingProcessor)
    processor.reference_metadata = REFS
    assert processor.select_reference_conditions(state) == expected


def test_runner_documented_ids_select_and_require_history(example, tmp_path):
    # The documented WD02 and W02 IDs map to wind02 and wave02 and are selected.
    (tmp_path / "reference_seastates.csv").write_text(
        "reference_id,wind_direction,wave_direction,tp\n"
        "WD01,0,,\nWD02,45,,\nW01,,0,2.7\nW02,,45,6\n")
    refs = example.load_reference_definitions(tmp_path / "reference_seastates.csv")
    state = pd.Series({"Wind Dir (deg)": 45, "Wave Dir (deg)": 45, "Tp (s)": 6})
    selected = runner.ScalingWorkflow.select_references(refs, state)
    assert selected == ("wind02", "wave02")
    (tmp_path / "A_mwl_wind01_Strut1.csv").write_text("t,F\n0,200\n")
    (tmp_path / "A_mwl_wave01_Strut1.csv").write_text("t,F\n0,100\n")
    args = (np.int32(1), "A", np.int32(1), np.int32(1), np.int32(1))
    for name, force in zip(selected, [220, 30]):
        path = tmp_path / f"A_mwl_{name}_Strut1.csv"
        with pytest.raises(FileNotFoundError) as error:
            example.process_fatigue_condition(*args, references=selected)
        assert error.value.filename == str(path)
        path.write_text(f"t,F\n0,{force}\n")
    assert example.process_fatigue_condition(*args, references=selected)["combined"].tolist() == [250]
    assert example.process_fatigue_condition(*args)["combined"].tolist() == [300]


def test_runner_requires_default_history(example):
    with pytest.raises(FileNotFoundError, match="wind01"):
        example.process_fatigue_condition(1, "A", 1, 1, 1)


def test_runner_invalid_arguments(example, tmp_path):
    for name in ("wind01", "wave01"):
        (tmp_path / f"A_mwl_{name}_Strut1.csv").write_text("t,F\n0,100\n")
    args = dict(condition_id=1, config="A", wind_scale=1, wave_scale=1, strut=1)
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, np.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "../bad"):
        for key in (*args, "references"):
            with pytest.raises((TypeError, ValueError)):
                example.process_fatigue_condition(**{**args, key: bad})
    for bad_pair in (("wind01",), ("wave01", "wind01"), ("wind01", None)):
        with pytest.raises((TypeError, ValueError)):
            example.process_fatigue_condition(**args, references=bad_pair)
    for key, value in (("strut", 0), ("strut", 9), ("strut", 1.5), ("condition_id", 1.5),
                       ("wind_scale", -1), ("wave_scale", -1)):
        with pytest.raises(ValueError):
            example.process_fatigue_condition(**{**args, key: value})


@pytest.mark.parametrize("csv", ["t,F\n0,\n1,\n", "t\n0\n", "t,F\n0,True\n"])
def test_runner_invalid_history(example, tmp_path, csv):
    (tmp_path / "A_mwl_wind01_Strut1.csv").write_text(csv)
    with pytest.raises(ValueError):
        example.load_time_series("A", "wind01", 1)


# Closing round, open point 2: native Matplotlib rendering (Agg), no savefig stub.
def test_rainflow_native_render(tmp_path):
    fig = FatigueVisualizer(tmp_path).plot_rainflow_results([20, 10], [1, 3])
    try:
        png = tmp_path / "rainflow_results.png"
        assert png.read_bytes()[:8] == b"\x89PNG\r\n\x1a\n"
        bars = fig.axes[0].patches
        assert [b.get_x() + b.get_width() / 2 for b in bars] == pytest.approx([10, 20])
        assert [b.get_height() for b in bars] == [3, 1]
        np.testing.assert_array_equal(fig.axes[1].lines[0].get_ydata(), [75, 100])
    finally:
        plt.close(fig)
