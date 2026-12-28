"""Faults found by the after-merge read of #6511 (SCF match, empty gate result, null design life)."""

import sys

import matplotlib

matplotlib.use("Agg")

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import tension_stress_conversion
from digitalmodel.structural.fatigue_apps.rainflow_counting import RainflowCounter
from digitalmodel.structural.fatigue_apps.tension_stress_conversion import TensionStressConverter
from digitalmodel.structural.fatigue_apps.visualizer import FatigueVisualizer


# Review point 1: an SCF location matches only a whole "_"-separated token of the file stem.
def _cli_inputs(tmp_path, scf_rows, cycle_files):
    lookup = tmp_path / "lookup.csv"
    # 0 to 1000 kN onto 0 to 1000 MPa, so 250 kN is 250 MPa before the SCF
    pd.DataFrame({"tension_kn": [0.0, 1000.0], "stress_mpa": [0.0, 1000.0]}).to_csv(lookup, index=False)
    scf = tmp_path / "scf.csv"
    pd.DataFrame(scf_rows).to_csv(scf, index=False)
    cycles = tmp_path / "in"
    cycles.mkdir()
    for name in cycle_files:
        pd.DataFrame({"range": [250.0], "cycles": [1]}).to_csv(cycles / name, index=False)
    out = tmp_path / "out"
    out.mkdir()
    return lookup, scf, cycles, out


def _run_cli(monkeypatch, lookup, scf, cycles, out, single=None):
    argv = ["prog", "--lookup-table", str(lookup), "--scf-file", str(scf),
            "--input-dir", str(cycles), "--output-dir", str(out)]
    if single:
        argv += ["--single-file", str(cycles / single)]
    monkeypatch.setattr(sys, "argv", argv)
    tension_stress_conversion.main()


def _stress(path):
    return float(pd.read_csv(path, comment="#")["stress_mpa"].iloc[0])


@pytest.mark.parametrize("single", [True, False])
def test_location_inside_another_name_does_not_match(tmp_path, monkeypatch, single):
    files = ["FC001_Strut12_cycles.csv", "FC001_Strut1_cycles.csv"]
    lookup, scf, cycles, out = _cli_inputs(tmp_path, {"location": ["Strut1"], "scf": [1.5]}, files)
    with pytest.raises(ValueError, match="Strut12_cycles.csv"):
        _run_cli(monkeypatch, lookup, scf, cycles, out, single=files[0] if single else None)
    assert not (out / "FC001_Strut12_cycles_stress.csv").exists()
    if not single:
        (cycles / files[0]).unlink()
        _run_cli(monkeypatch, lookup, scf, cycles, out)
        assert _stress(out / "FC001_Strut1_cycles_stress.csv") == pytest.approx(375.0)


@pytest.mark.parametrize("single", [True, False])
@pytest.mark.parametrize("ids", [[1, 2, 3], [1.0, 2.0, 3.0, np.nan]], ids=["int", "float-with-blank"])
def test_numeric_location_ids(tmp_path, monkeypatch, single, ids):
    scfs = [2.0, 1.1, 1.3, 9.9][: len(ids)]
    files = ["FC010_3_cycles.csv", "FC010_Strut3_cycles.csv"]
    lookup, scf, cycles, out = _cli_inputs(tmp_path, {"location": ids, "scf": scfs}, files)
    with pytest.raises(ValueError, match="Strut3_cycles.csv"):
        _run_cli(monkeypatch, lookup, scf, cycles, out, single=files[1] if single else None)
    assert not list(out.glob("*_stress.csv"))
    (cycles / files[1]).unlink()
    _run_cli(monkeypatch, lookup, scf, cycles, out, single=files[0] if single else None)
    # "3" is a whole token of FC010_3_cycles: 250 x 1.3 = 325.0
    assert _stress(out / "FC010_3_cycles_stress.csv") == pytest.approx(325.0)


def test_numpy_integer_location_key(tmp_path):
    lookup, scf, cycles, out = _cli_inputs(tmp_path, {"location": [3], "scf": [1.3]}, ["FC010_3_cycles.csv"])
    conv = TensionStressConverter(lookup_table_path=lookup, scf_path=scf, output_dir=out)
    conv.scf_dict = {np.int64(3): 1.3}  # a caller building the dict from .to_numpy() gets NumPy keys
    summary = conv.process_batch(cycles, "*_cycles.csv", {k: k for k in conv.scf_dict})
    assert summary["max_stress_mpa"].iloc[0] == pytest.approx(325.0)


def test_location_zero_applies_its_scf(tmp_path):
    lookup, scf, _, out = _cli_inputs(tmp_path, {"location": [0], "scf": [2.0]}, [])
    conv = TensionStressConverter(lookup_table_path=lookup, scf_path=scf, output_dir=out)
    # 250 x 2.0 = 500.0; main skipped the SCF because location 0 is falsy
    assert float(conv.convert_tension_to_stress(250.0, 0)) == pytest.approx(500.0)


@pytest.mark.parametrize("ids", [[0, 1, 3], [0.0, 1.0, 3.0]], ids=["int", "float"])
def test_location_zero_is_labelled_in_the_batch_summary(tmp_path, monkeypatch, ids):
    # Round 2 point 1: the summary row of a location-0 file said "default" while its SCF was applied
    files = ["FC001_0_cycles.csv", "FC001_1_cycles.csv", "FC001_9_cycles.csv"]
    lookup, scf, cycles, out = _cli_inputs(tmp_path, {"location": ids, "scf": [2.0, 1.5, 1.3]}, files)
    with pytest.raises(ValueError, match="9_cycles.csv"):
        _run_cli(monkeypatch, lookup, scf, cycles, out)
    (cycles / files[2]).unlink()
    _run_cli(monkeypatch, lookup, scf, cycles, out)
    summary = pd.read_csv(out / "stress_conversion_summary.csv", dtype={"location": str}).set_index("file")
    # 250 x 2.0 = 500.0 and 250 x 1.5 = 375.0
    assert summary.loc["FC001_0_cycles.csv", "max_stress_mpa"] == pytest.approx(500.0)
    assert float(summary.loc["FC001_0_cycles.csv", "location"]) == 0.0
    assert float(summary.loc["FC001_1_cycles.csv", "location"]) == 1.0
    assert summary.loc["FC001_1_cycles.csv", "max_stress_mpa"] == pytest.approx(375.0)


def test_unmatched_file_is_rejected(tmp_path, monkeypatch):
    inputs = _cli_inputs(tmp_path, {"location": ["Strut1_top"], "scf": [1.15]}, ["FC001_cycles.csv"])
    with pytest.raises(ValueError, match="FC001_cycles.csv matches no SCF location"):
        _run_cli(monkeypatch, *inputs)
    assert not (inputs[-1] / "FC001_cycles_stress.csv").exists()


def test_decimal_text_pattern_matches_integer_location(tmp_path):
    lookup, scf, cycles, out = _cli_inputs(
        tmp_path, {"location": [3], "scf": [2]}, ["FC001_3_cycles.csv"])
    pd.DataFrame({"tension_kn": [0, 250], "stress_mpa": [0, 100]}).to_csv(lookup, index=False)
    conv = TensionStressConverter(lookup, scf, out)
    summary = conv.process_batch(cycles, locations={"3.0": "3.0"})
    assert summary["max_stress_mpa"].iloc[0] == pytest.approx(200.0)


@pytest.mark.parametrize("single", [True, False])
def test_specific_decimal_location_beats_shorter_match(tmp_path, monkeypatch, single):
    name = "FC001_Strut1_3.0_cycles.csv"
    lookup, scf, cycles, out = _cli_inputs(
        tmp_path, {"location": ["Strut1", "Strut1_3.0"], "scf": [1.1, 2.0]}, [name])
    # 250 kN × 0.4 MPa/kN × 2.0 = 200 MPa at the more specific location.
    lookup.write_text("tension_kn,stress_mpa\n0,0\n250,100\n", encoding="utf-8")
    _run_cli(monkeypatch, lookup, scf, cycles, out, single=name if single else None)
    assert _stress(out / "FC001_Strut1_3.0_cycles_stress.csv") == pytest.approx(200.0)


@pytest.mark.parametrize("single", [True, False], ids=["single", "batch"])
@pytest.mark.parametrize("reverse", [False, True])
def test_token_count_beats_character_length(tmp_path, monkeypatch, single, reverse):
    name = "FC001_Strut1_3.0_top_cycles.csv"
    rows = [{"location": "Strut1", "scf": 1.1}, {"location": "3.0_top", "scf": 2.0}]
    lookup, scf, cycles, out = _cli_inputs(tmp_path, rows[::-1] if reverse else rows, [name])
    lookup.write_text("tension_kn,stress_mpa\n0,0\n250,100\n", encoding="utf-8")
    _run_cli(monkeypatch, lookup, scf, cycles, out, single=name if single else None)
    # The two tokens in 3_top win even though Strut1 has more characters.
    assert _stress(out / "FC001_Strut1_3.0_top_cycles_stress.csv") == pytest.approx(200.0)


@pytest.mark.parametrize("single", [True, False], ids=["single", "batch"])
def test_decimal_sea_state_in_rainflow_filename(tmp_path, monkeypatch, single):
    lookup, scf, cycles, out = _cli_inputs(tmp_path, {"location": ["Strut1"], "scf": [1.1]}, [])
    lookup.write_text("tension_kn,stress_mpa\n0,0\n250,100\n", encoding="utf-8")
    loads = tmp_path / "loads"
    loads.mkdir()
    (loads / "FC001_Strut1_Hs_2.5.csv").write_text("load\n0\n250\n0\n", encoding="utf-8")
    RainflowCounter(output_dir=cycles).process_batch(loads, "*.csv")
    name = "FC001_Strut1_Hs_2.5_cycles.csv"
    _run_cli(monkeypatch, lookup, scf, cycles, out, single=name if single else None)
    assert _stress(out / "FC001_Strut1_Hs_2.5_cycles_stress.csv") == pytest.approx(110.0)


@pytest.mark.parametrize("single", [True, False], ids=["single", "batch"])
@pytest.mark.parametrize("field,other", [("Tp_10.0", 10), ("Hs_2.0", 2)])
def test_sea_state_cannot_select_scf(tmp_path, monkeypatch, single, field, other):
    stem = f"FC001_3_{field}"
    loads = tmp_path / "loads"
    loads.mkdir()
    (loads / f"{stem}.csv").write_text("load\n0\n250\n0\n", encoding="utf-8")
    rows = [{"location": other, "scf": 1.1}, {"location": 3, "scf": 2.0}]
    lookup, scf, cycles, output = _cli_inputs(tmp_path, rows, [])
    lookup.write_text("tension_kn,stress_mpa\n0,0\n250,100\n", encoding="utf-8")
    RainflowCounter(output_dir=cycles).process_batch(loads, "*.csv")

    reversed_scf = tmp_path / "reversed.csv"
    pd.DataFrame(rows[::-1]).to_csv(reversed_scf, index=False)
    for table in (scf, reversed_scf):
        out = output / table.stem
        _run_cli(monkeypatch, lookup, table, cycles, out, single=f"{stem}_cycles.csv" if single else None)
        # Both halves have a 250 kN range. Location 3 gives 100 MPa × 2 = 200 MPa.
        result = out / f"{stem}_cycles_stress.csv"
        assert _stress(result) == pytest.approx(200.0)
        assert "# Location: 3\n" in result.read_text(encoding="utf-8")
        if not single:
            summary = pd.read_csv(out / "stress_conversion_summary.csv")
            assert summary.loc[0, "max_stress_mpa"] == pytest.approx(200.0)


def test_sea_state_separates_location_patterns():
    match = tension_stress_conversion.match_location
    name = "FC001_Strut1_hs_2_TP_10.0_3.0_top_cycles.csv"
    locations = {"Strut1_3_top": "A", "3_top": np.int32(3), "TP_10": "B"}
    assert match(name, locations) == 3
    with pytest.raises(ValueError, match="no SCF location"):
        match(name, {np.int32(2): "A", "10": "B", "hs": "C"})


@pytest.mark.parametrize("value", ["NaN", "inf", "bad", ""])
def test_malformed_sea_state_refused(value):
    with pytest.raises(ValueError):
        tension_stress_conversion.match_location(f"FC001_3_Tp_{value}_cycles.csv", {3: 3})


@pytest.mark.parametrize("other", [2, 10])
def test_ambiguous_locations_stop_batch_before_output(tmp_path, other):
    lookup, scf, cycles, out = _cli_inputs(
        tmp_path, {"location": [3, other], "scf": [2.0, 1.1]},
        ["FC000_3_cycles.csv", f"FC001_3_{other}.0_cycles.csv"])
    conv = TensionStressConverter(lookup, scf, out)
    with pytest.raises(ValueError, match="ambiguous SCF"):
        conv.process_batch(cycles, locations={3: 3, other: other})
    assert not list(out.iterdir())


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("prefix", ["", "Strut1_"])
def test_conflicting_patterns_refused_before_batch_output(tmp_path, reverse, prefix):
    lookup, scf, cycles, out = _cli_inputs(
        tmp_path, {"location": ["A", "B"], "scf": [1.1, 2.0]},
        ["FC000_other_cycles.csv", f"FC001_{prefix}3.0_cycles.csv"])
    conv = TensionStressConverter(lookup, scf, out)
    pairs = [(prefix + "3", "A"), (prefix + "3.0", "B")]
    locations = dict(reversed(pairs) if reverse else pairs)
    locations["other"] = "A"
    with pytest.raises(ValueError, match="conflicting SCF"):
        conv.process_batch(cycles, locations=locations)
    assert not list(out.iterdir())


def test_equivalent_aliases_keep_specific_location():
    match = tension_stress_conversion.match_location
    locations = {"Strut1": "A", "Strut1_3.0": np.int32(3), "Strut1_3.00": "3"}
    assert match("FC001_Strut1_3_cycles.csv", locations) == 3


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.nan, np.inf, None, np.timedelta64(3, "D"),
    np.datetime64("2020-01-01"), 3 + 0j, 3.5, " ", "Strut1__3", "3.0.0", "NaN",
])
def test_invalid_mapping_refused_even_with_valid_match(bad):
    match = tension_stress_conversion.match_location
    with pytest.raises((TypeError, ValueError)):
        match("FC001_good_cycles.csv", {"good": "A", bad: "B"})
    with pytest.raises((TypeError, ValueError)):
        match("FC001_good_cycles.csv", {"good": "A", "other": bad})


def test_masked_mapping_target_refused():
    with pytest.raises((TypeError, ValueError)):
        tension_stress_conversion.match_location("FC001_3_cycles.csv", {3: np.ma.masked})


# Review point 2: a file whose every cycle is gated out gives zero cycles, not a batch abort.
def _load_files(tmp_path):
    src = tmp_path / "loads"
    src.mkdir()
    for name, load in [("calm", [100, 101, 100, 101, 100]), ("storm", [100, 200, 100, 200, 100]),
                       ("flat", [100, 100, 100, 100, 100])]:
        pd.DataFrame({"time": range(5), "load": load}).to_csv(src / f"{name}.csv", index=False)
    return src


def test_gate_removing_every_cycle_keeps_the_batch(tmp_path):
    src = _load_files(tmp_path)
    counter = RainflowCounter(gate_value=5.0, output_dir=tmp_path / "out")
    summary = counter.process_batch(src, "*.csv").set_index("label")
    # calm ranges are 1.0 kN, below the 5 kN gate; flat has no reversals; storm keeps 2 cycles of 100
    assert summary.loc["calm", "total_cycles"] == 0.0
    assert summary.loc["flat", "total_cycles"] == 0.0
    assert summary.loc["storm", "total_cycles"] == 2.0
    assert summary.loc["storm", "max_range"] == 100.0
    assert np.isnan(summary.loc["calm", "max_range"])
    assert summary.loc["calm", "unique_ranges"] == 0


def test_empty_gate_result_statistics(tmp_path):
    result = RainflowCounter(gate_value=50.0, output_dir=tmp_path).process_time_series(
        np.array([0, 10, 9.5, 10, 0, 9.5, 0], dtype=float))
    stats = result["statistics"]
    assert stats["total_cycles"] == 0.0 and stats["unique_ranges"] == 0
    assert stats["turning_points"] == 7 and stats["original_points"] == 7
    assert np.isnan(stats["max_range"]) and np.isnan(stats["weighted_mean_range"])


def test_stress_batch_accepts_a_zero_cycle_file(tmp_path):
    src = _load_files(tmp_path)
    cycles = tmp_path / "cycles"
    RainflowCounter(gate_value=5.0, output_dir=cycles).process_batch(src, "*.csv")
    lookup, _, _, out = _cli_inputs(tmp_path, {"location": ["x"], "scf": [1.0]}, [])
    summary = TensionStressConverter(lookup_table_path=lookup, output_dir=out).process_batch(
        cycles, "*_cycles.csv").set_index("file")
    assert summary.loc["calm_cycles.csv", "total_cycles"] == 0.0
    assert summary.loc["calm_cycles.csv", "num_ranges"] == 0
    # 100 kN range onto the 1 MPa/kN table: 100.0 MPa, 2 cycles
    assert summary.loc["storm_cycles.csv", "max_stress_mpa"] == pytest.approx(100.0)
    assert summary.loc["storm_cycles.csv", "total_cycles"] == 2.0


# Review point 3: a null design life falls back to 20 years; a bad one is refused.
DATA = {"overall_fatigue_life": 50.0, "configurations": [
    {"config_name": "A", "weight_pct": 100.0, "min_fatigue_life": 50.0}]}


def _panel_text(fig):
    return "\n".join(t.get_text() for ax in fig.axes for t in ax.texts)


@pytest.mark.parametrize("stored,expected", [
    (None, "Design Life Target: 20 years"),
    (np.int64(25), "Design Life Target: 25 years"),
    ("25", "Design Life Target: 25 years"),
])
def test_stored_design_life(tmp_path, stored, expected):
    fig = FatigueVisualizer(tmp_path).plot_configuration_comparison({**DATA, "design_life_years": stored})
    text = _panel_text(fig)
    assert expected in text
    # 50 / 20 = 2.50, 50 / 25 = 2.00
    assert ("Safety Factor: 2.50" if stored is None else "Safety Factor: 2.00") in text


@pytest.mark.parametrize("bad", [0, -5, np.nan, np.inf, np.float32(0.0)])
@pytest.mark.parametrize("where", ["argument", "summary"])
def test_bad_design_life_is_refused(tmp_path, bad, where):
    vis = FatigueVisualizer(tmp_path)
    with pytest.raises(ValueError, match="design life"):
        if where == "argument":
            vis.plot_configuration_comparison(DATA, design_life_years=bad)
        else:
            vis.plot_configuration_comparison({**DATA, "design_life_years": bad})


def test_stress_batch_accepts_a_header_only_cycles_file(tmp_path):
    lookup, _, cycles, out = _cli_inputs(tmp_path, {"location": ["x"], "scf": [1.0]}, ["FC002_cycles.csv"])
    (cycles / "FC001_cycles.csv").write_text("# Total Cycles: 0.00\nrange,cycles\n")
    summary = TensionStressConverter(lookup_table_path=lookup, output_dir=out).process_batch(
        cycles, "*_cycles.csv").set_index("file")
    assert summary.loc["FC001_cycles.csv", "num_ranges"] == 0
    assert np.isnan(summary.loc["FC001_cycles.csv", "max_stress_mpa"])
    assert summary.loc["FC002_cycles.csv", "max_stress_mpa"] == pytest.approx(250.0)
