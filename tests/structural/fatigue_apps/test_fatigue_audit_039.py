"""Audit 039. Hand checks use ABS E in air, N = 1.04e12 / S**3 above the knee."""

import json
import sys
from argparse import Namespace
from unittest.mock import patch

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import __main__ as cli, cli_load_scaling
from digitalmodel.structural.fatigue_apps.fatigue_damage import (
    FatigueDamageCalculator, SNCurve, read_csv_unique_headings,
)


@pytest.fixture
def calc(tmp_path):
    return FatigueDamageCalculator(output_dir=tmp_path)


@pytest.mark.parametrize("curve", ["DNV_X", "", None])
def test_no_substitute_curve(curve):
    with pytest.raises(ValueError, match="curve"):
        SNCurve(curve)


@pytest.mark.parametrize("stress", [-10, np.nan, np.inf, True, None, "100"])
def test_invalid_range(calc, stress):
    with pytest.raises((TypeError, ValueError), match="stress_range"):
        calc.sn_curve.calculate_cycles_to_failure(stress)


@pytest.mark.parametrize("ranges,counts,seconds", [
    ([100, 200], [1], 200), ([], [1], 200), ([100], [], 200),
    ([100], [1], 0), ([100], [1], np.nan),
])
def test_incomplete_histogram_or_invalid_duration(calc, ranges, counts, seconds):
    with pytest.raises(ValueError):
        calc.calculate_damage(ranges, counts, seconds)


@pytest.mark.parametrize("field", ["design_life_years", "safety_factor"])
@pytest.mark.parametrize("value", [0, -1, np.nan, np.inf, True, "25", None])
def test_invalid_design_inputs(tmp_path, field, value):
    with pytest.raises((ValueError, TypeError), match=field):
        FatigueDamageCalculator(output_dir=tmp_path, **{field: value})


@pytest.mark.parametrize("life", [True, "25"])
def test_invalid_report_life(calc, life):
    with pytest.raises((ValueError, TypeError), match="fatigue_life"):
        calc.generate_fatigue_report({"A": {"S1": {"fatigue_life": life}}})


def test_stress_file_requires_mpa_and_counts(calc, tmp_path):
    path = tmp_path / "stress.csv"
    path.write_text("stress_ksi,cycles\n10,1\n", encoding="utf-8")
    with pytest.raises(ValueError, match="stress_mpa"):
        calc.process_stress_file(path)


def test_critical_range_governs_miner_damage(calc, tmp_path):
    path = tmp_path / "stress.csv"
    path.write_text("cycles,stress_mpa\n4,100\n1,200\n", encoding="utf-8")
    result = calc.process_stress_file(path, occurrence_percentage=50, duration_seconds=31557600)
    # Four cycles at 100 MPa contribute 4/1040000, one at 200 contributes 8/1040000.
    assert result["damage"] == pytest.approx(12 / 1040000)
    assert result["annual_damage"] == pytest.approx(6 / 1040000)
    assert result["fatigue_life"] == pytest.approx(1040000 / 6)
    assert result["statistics"]["critical_stress"] == 200


def test_occurrence_bounds(calc):
    with pytest.raises(ValueError, match="occurrence"):
        calc.calculate_annual_damage(0.02, 31557600, 150)


@pytest.fixture
def stress_dir(tmp_path):
    for i in (1, 2):
        (tmp_path / f"FC00{i}_Strut1_stress.csv").write_text(
            "stress_mpa,cycles\n100,1\n", encoding="utf-8")
    return tmp_path


@pytest.mark.parametrize("weight", [-50, True, np.nan, 101])
def test_config_weight(calc, stress_dir, weight):
    with pytest.raises((ValueError, TypeError), match="config_weight"):
        calc.process_configuration(stress_dir, pd.DataFrame({"condition_id": [1]}), "A", weight)


@pytest.mark.parametrize("conditions", [
    {"condition_id": [1.8]}, {"condition_id": [1, 2], "occurrence_pct": [70, 50]},
])
def test_invalid_conditions(calc, stress_dir, conditions):
    with pytest.raises(ValueError):
        calc.process_configuration(stress_dir, pd.DataFrame(conditions), "A", 100)


def test_condition_csv_columns(calc, stress_dir):
    conditions = pd.DataFrame({"Row": [2, 1], "Occurrence (%)": [10, 90]})
    rows = calc.process_configuration(stress_dir, conditions, "A", 50)
    assert list(rows.condition_id) == [2, 1]
    assert rows.weighted_annual_damage.tolist() == pytest.approx(
        [31557600 / 200 / 1040000 * p * 0.5 for p in (0.1, 0.9)])


def _rows():
    return pd.DataFrame(dict(config=["A", "A"], strut=[1, 1], condition_id=[1, 2],
                             annual_damage=[0.02, 0.04], weighted_annual_damage=[0.02, 0.04]))


@pytest.mark.parametrize("field,value", [
    ("weighted_annual_damage", np.nan), ("weighted_annual_damage", -0.01),
    ("strut", 9), ("strut", 1.5), ("strut", True),
])
def test_no_dropped_or_cancelled_contributions(calc, field, value):
    data = _rows()
    data[field] = [data[field][0], value]
    with pytest.raises(ValueError, match=field):
        calc.aggregate_damage(data)


def test_repeated_dataframe_index(calc):
    data = _rows()
    data.index = [0, 0]
    result = calc.aggregate_damage(data)
    assert result["A"]["Strut1"]["critical_condition"] == 2
    assert result["A"]["Strut1"]["fatigue_life"] == pytest.approx(1 / 0.06)
    assert "Overall Status: FAIL" in calc.generate_fatigue_report(result)


@pytest.fixture
def cli_case(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    for ref, peak in [("wind_000deg", 400), ("wave_000deg_Tp193cs", 0)]:
        folder = tmp_path / "fsts_l015" / ref
        folder.mkdir(parents=True)
        (folder / "Strut1.csv").write_text(
            f"time,Vessel End Effective\n0,0\n0.1,{peak}\n0.2,0\n", encoding="utf-8")
    table = tmp_path / "input/tension_range_to_stress_range_function.csv"
    table.parent.mkdir()
    table.write_text("Tension Range (kN),Stress Range (Mpa)\n0,0\n400,100\n", encoding="utf-8")

    def run(*options, condition="10,0.1,2,100"):
        (tmp_path / "conditions.csv").write_text(
            f"Wind Speed (m/s),Hs (m),Tp (s),Occurrence (%)\n{condition}\n", encoding="utf-8")
        monkeypatch.setattr(sys, "argv", [
            "prog", "-d", ".", "-o", "out", "--conditions", "conditions.csv",
            "--configs", "fsts_l015", "--struts", "1", "--stress-table", str(table), *options])
        args = cli.parse_arguments()
        return cli.validate_inputs(args) and cli.run_analysis(args)

    return run


@pytest.mark.parametrize("flag,value", [
    ("--scf", "0"), ("--scf", "nan"), ("--scf", "-1"), ("--design-life", "-1"),
    ("--timesteps", "-1"), ("--timesteps", "1"), ("--struts", "1,1"),
    ("--configs", "fsts_l015,unknown"),
])
def test_reject_invalid_run(cli_case, flag, value, tmp_path):
    assert not cli_case(flag, value)
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize("condition", [
    "-10,0.1,2,100", "10,-1,2,100", "10,0.1,-1,100", "10,0.1,2,-10",
    "10,0.1,2,NaN", "10,0.1,2,True", "10,0.1,2,110", "10,0.1,2,70\n10,0.1,2,50",
])
def test_reject_invalid_environment(cli_case, condition):
    assert not cli_case(condition=condition)


def test_weights_applied_to_summary(cli_case, tmp_path):
    (tmp_path / "weights.csv").write_text("configuration,weight_pct\nfsts_l015,100\n", encoding="utf-8")
    assert cli_case("--weights", "weights.csv")
    data = json.loads((tmp_path / "out/configuration_summary.json").read_text(encoding="utf-8"))
    # One 100 MPa cycle in the 0.2 s between the first and last timestamps (0 to 0.2 s).
    assert data["fsts_l015"]["min_fatigue_life"] == pytest.approx(1040000 * 0.2 / 31557600)
    assert data["fsts_l015"]["weight_pct"] == 100


@pytest.mark.parametrize("values", ["-5\n105", "70\n50", "100\nNaN"])
def test_invalid_load_scaling_occurrences(tmp_path, monkeypatch, values):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "ref.csv").write_text("Row\n1\n", encoding="utf-8")
    (tmp_path / "data.csv").write_text(f"Occurrence (%)\n{values}\n", encoding="utf-8")
    args = Namespace(reference_seastates="ref.csv", fatigue_conditions="data.csv",
                     validate=True, output_dir="out", data_dir=".", verbose=False)
    assert not cli_load_scaling.LoadScalingCLI(args).validate_inputs()


@pytest.mark.parametrize("flag", ["--struts", "--conditions"])
def test_invalid_selection_text(monkeypatch, flag):
    monkeypatch.setattr(sys, "argv", ["prog", "--dry-run", flag, "bad"])
    with pytest.raises(SystemExit) as error:
        cli_load_scaling.main()
    assert error.value.code == 2


@pytest.mark.parametrize("seconds,occurrence", [(0, 100), (200, 150)])
def test_empty_histogram_still_checks_exposure(calc, tmp_path, seconds, occurrence):
    path = tmp_path / "empty.csv"
    path.write_text("stress_mpa,cycles\n", encoding="utf-8")
    with pytest.raises(ValueError):
        calc.process_stress_file(path, occurrence, seconds)


@pytest.mark.parametrize("row", [1.8, True])
def test_critical_condition_requires_integer_id(calc, row):
    data = _rows()
    data["condition_id"] = [1, row]
    with pytest.raises(ValueError, match="condition_id"):
        calc.aggregate_damage(data)


def test_condition_aliases(cli_case, tmp_path):
    path = tmp_path / "custom.csv"
    path.write_text("condition_id,Wind Speed (m/s),occurrence_pct\n2,10,100\n", encoding="utf-8")
    assert cli_case("--conditions", str(path))
    row = pd.read_csv(tmp_path / "out/fatigue_analysis_results.csv").iloc[0]
    assert row.annual_damage == pytest.approx(31557600 / 0.2 / 1040000)  # 0 to 0.2 s elapsed
    assert row.condition_id == 2


@pytest.mark.parametrize("csv", [
    "Row,Wind Speed (m/s),Occurrence (%)\n1.8,10,100\n",
    "Row,Wind Speed (m/s)\n1,10\n",
])
def test_no_invented_condition_or_exposure(cli_case, tmp_path, csv):
    path = tmp_path / "custom.csv"
    path.write_text(csv, encoding="utf-8")
    assert not cli_case("--conditions", str(path))


DOCUMENTED = "condition_id,wind_speed,wind_direction,hs,tp,wave_direction,occurrence_pct\n"


def test_documented_condition_headings(cli_case, tmp_path):
    path = tmp_path / "documented.csv"
    path.write_text(DOCUMENTED + "2,10,0,0.1,2,0,0.1\n", encoding="utf-8")
    assert cli_case("--conditions", str(path))
    row = pd.read_csv(tmp_path / "out/fatigue_analysis_results.csv").iloc[0]
    # 10 m/s keeps the 100 MPa range: 31557600 / 0.2 / 1040000 * 0.001 per year.
    assert row.annual_damage == pytest.approx(31557600 / 0.2 / 1040000 * 0.001)
    assert row.condition_id == 2


@pytest.mark.parametrize("csv", [
    DOCUMENTED + "1,10,0,0.1,2,0,50\n1,10,0,0.1,2,0,50\n",
    "condition_id,occurrence_pct,occurrence_pct,Wind Speed (m/s)\n1,0,100,10\n",
    "Row,condition_id,occurrence_pct\n1,2,100\n",
    "condition_id,Wind Speed (m/s),wind_speed,occurrence_pct\n1,10,5,100\n",
])
def test_reject_repeated_condition_ids_or_headings(cli_case, tmp_path, csv):
    path = tmp_path / "custom.csv"
    path.write_text(csv, encoding="utf-8")
    assert not cli_case("--conditions", str(path))
    assert not (tmp_path / "out/fatigue_analysis_results.csv").exists()


@pytest.mark.parametrize("csv", [
    "configuration,weight_pct,weight_pct\nfsts_l015,0,100\n",
    "configuration,configuration,weight_pct\nfsts_l015,fsts_l015,100\n",
])
def test_reject_repeated_weight_headings(cli_case, tmp_path, csv):
    (tmp_path / "weights.csv").write_text(csv, encoding="utf-8")
    assert not cli_case("--weights", "weights.csv")
    assert not (tmp_path / "out/configuration_summary.json").exists()


@pytest.fixture
def two_level_dir(tmp_path):
    for i, stress in ((1, 50), (2, 100)):
        (tmp_path / f"FC00{i}_Strut1_stress.csv").write_text(
            f"stress_mpa,cycles\n{stress},1\n", encoding="utf-8")
    return tmp_path


@pytest.mark.parametrize("ids", [[1, 1], np.array([1, 1], dtype=np.int32), [1.0, 1.0]])
def test_reject_repeated_condition_ids(calc, two_level_dir, ids):
    conditions = pd.DataFrame({"Row": ids, "Occurrence (%)": [50, 50]})
    with pytest.raises(ValueError, match="condition_id"):
        calc.process_configuration(two_level_dir, conditions, "A", 100)


@pytest.mark.parametrize("ids", [
    [1, np.nan], [1, None], [1, True], np.array([1, 2], dtype="timedelta64[s]"),
    [1, 2 + 0j], [1, "2"],
])
def test_reject_unusual_condition_ids(calc, two_level_dir, ids):
    conditions = pd.DataFrame({"condition_id": ids, "occurrence_pct": [50, 50]})
    with pytest.raises((TypeError, ValueError), match="condition_id"):
        calc.process_configuration(two_level_dir, conditions, "A", 100)


def test_int32_ids_and_unnamed_conditions_select_both_files(calc, two_level_dir):
    named = pd.DataFrame({"condition_id": np.array([1, 2], dtype=np.int32),
                          "occurrence_pct": np.array([50, 50], dtype=np.int32)})
    unnamed = named.drop(columns="condition_id").iloc[::-1]
    for conditions, ids in ((named, [1, 2]), (unnamed, [2, 1])):
        rows = calc.process_configuration(two_level_dir, conditions, "A", np.int32(100))
        assert list(rows.condition_id) == ids
        # One cycle each, N = 1.04e12 / S**3 for both stress ranges.
        damage = {1: 1 / 8_320_000, 2: 1 / 1_040_000}
        assert rows.damage.tolist() == pytest.approx([damage[i] for i in ids])


def test_filtered_condition_keeps_original_stress_file(calc, two_level_dir):
    conditions = pd.DataFrame({"occurrence_pct": [0, 100]}, index=np.array([0, 1], dtype=np.int32))
    for frame in (conditions, conditions[conditions.occurrence_pct > 0]):
        rows = calc.process_configuration(two_level_dir, frame, "A", 100)
        result = calc.aggregate_damage(rows)
        strut = result["A"]["Strut1"]
        assert strut["critical_condition"] == 2
        assert strut["fatigue_life"] == pytest.approx(1_040_000 * 200 / 31_557_600)
        assert "Overall Status: FAIL" in calc.generate_fatigue_report(result)


@pytest.mark.parametrize("index", [
    [0, 0], [-1, 0], [0, 0.5], [0, np.nan], [None, None], [False, True],
    [np.bool_(False), np.bool_(True)], pd.Index([0, np.ma.masked], dtype=object), ["0", "bad"],
    [0, 1 + 0j], np.arange(2).astype("timedelta64[s]"), np.arange(2).astype("datetime64[D]"),
])
def test_ambiguous_index_requires_condition_id(calc, two_level_dir, index):
    conditions = pd.DataFrame({"occurrence_pct": [50, 50]}, index=index)
    with pytest.raises(ValueError, match="condition_id"):
        calc.process_configuration(two_level_dir, conditions, "A", 100)


def test_signed_directions_normalized_before_selection(cli_case, tmp_path):
    for direction, peak in ((270, 400), (315, 200)):
        folder = tmp_path / "fsts_l015" / f"wind_{direction}deg"
        folder.mkdir()
        (folder / "Strut1.csv").write_text(
            f"time,Vessel End Effective\n0,0\n0.1,{peak}\n0.2,0\n", encoding="utf-8")
    path = tmp_path / "signed.csv"
    path.write_text(DOCUMENTED + "1,10,-90,0.1,2,-450,0.1\n2,10,270,0.1,2,270,0.1\n",
                    encoding="utf-8")
    with patch.object(cli, "IntegratedFatigueCondition", wraps=cli.IntegratedFatigueCondition) as make:
        assert cli_case("--conditions", str(path))
    rows = pd.read_csv(tmp_path / "out/fatigue_analysis_results.csv")
    assert rows.max_stress_range.tolist() == pytest.approx([100, 100])
    life = 1_040_000 * 0.2 / (31_557_600 * 0.001)  # 0.2 s elapsed
    assert rows.fatigue_life_years.tolist() == pytest.approx([life, life])
    assert [(c.kwargs["wind_dir"], c.kwargs["wave_dir"]) for c in make.call_args_list] == [
        (270, 270), (270, 270)]


@pytest.mark.parametrize("csv", [
    "condition_id,wind_speed,occurrence_pct\n1,10,5,0\n",
    "condition_id,wind_speed,occurrence_pct\n1,10,5\n2,10\n",
    "configuration,weight_pct\n1,fsts_l015,0\n",
    "configuration,weight_pct\nfsts_l015\n",
])
def test_reader_rejects_uneven_records(tmp_path, csv):
    path = tmp_path / "input.csv"
    path.write_text(csv, encoding="utf-8")
    with pytest.raises(ValueError, match="fields"):
        read_csv_unique_headings(path)


@pytest.mark.parametrize("field", ["timesteps", "parallel"])
@pytest.mark.parametrize("value", [np.nan, 2.5, np.timedelta64(3, "s"), np.bool_(True), None])
def test_invalid_run_counts(tmp_path, monkeypatch, field, value):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(sys, "argv", ["prog", "-d", ".", "--dry-run"])
    args = cli.parse_arguments()
    setattr(args, field, value)
    assert not cli.run_analysis(args)


def test_missing_configuration_name(calc, two_level_dir):
    with pytest.raises(ValueError, match="config_name"):
        calc.process_configuration(two_level_dir, pd.DataFrame({"occurrence_pct": [100]}), None, 100)


@pytest.mark.parametrize("values", ["", "1,\n2,\n"])
def test_preview_refuses_missing_occurrences(cli_case, tmp_path, values):
    path = tmp_path / "missing.csv"
    path.write_text("condition_id,occurrence_pct\n" + values, encoding="utf-8")
    assert not cli_case("--dry-run", "--conditions", str(path))


@pytest.mark.parametrize("source", ["wind", "wave"])
def test_signed_reference_directories(cli_case, tmp_path, source):
    suffix = "_Tp193cs" if source == "wave" else ""
    for direction, peak in ((0, 400), (-90, 400), (-135, 200)):
        folder = tmp_path / "fsts_l015" / f"{source}_{direction:03d}deg{suffix}"
        folder.mkdir(exist_ok=True)
        (folder / "Strut1.csv").write_text(
            f"time,Vessel End Effective\n0,0\n0.1,{peak}\n0.2,0\n", encoding="utf-8")
    path = tmp_path / "signed.csv"
    condition = "10,{},0.1,2,0" if source == "wind" else "0,0,0.5,1.93,{}"
    path.write_text(
        "Row,Wind Speed (m/s),Wind Dir (°),Hs (m),Tp (s),Wave Dir (°),Occurrence (%)\n"
        f"1,{condition.format(-90)},0.1\n2,{condition.format(270)},0.1\n", encoding="utf-8")
    assert cli_case("--conditions", str(path))
    rows = pd.read_csv(tmp_path / "out/fatigue_analysis_results.csv")
    # Each request gives one 100 MPa cycle in 0.2 s (timestamps 0 to 0.2 s) at unit scaling.
    annual = 31_557_600 / 0.2 * 0.001 / 1_040_000
    assert rows.max_stress_range.tolist() == pytest.approx([100, 100])
    assert rows.annual_damage.tolist() == pytest.approx([annual, annual])
    assert rows.fatigue_life_years.tolist() == pytest.approx([1 / annual, 1 / annual])
    assert (rows.fatigue_life_years < 25).all()


@pytest.mark.parametrize("heading", ["occurrence_pct", "Occurrence (%)"])
@pytest.mark.parametrize("values", [[0.0, None], [0.1, None, 0.05]], ids=["last", "middle"])
@pytest.mark.parametrize("options", [("--dry-run",), ()], ids=["preview", "analysis"])
def test_quoted_missing_occurrence(cli_case, tmp_path, heading, values, options):
    path = tmp_path / "occurrences.csv"
    pd.DataFrame({heading: values}).to_csv(path, index=False)
    assert not cli_case("--conditions", str(path), *options)
    assert not (tmp_path / "out").exists()
    column = read_csv_unique_headings(path)[heading]
    assert column.isna().tolist() == [value is None for value in values]
