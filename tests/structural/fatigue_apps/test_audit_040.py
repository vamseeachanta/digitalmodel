"""Hand checks for the fatigue application calculators and both batch paths."""

import gzip
import logging
from dataclasses import replace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import integrated_processor as batch
from digitalmodel.structural.fatigue_apps import reference_seastate_processor as reference
from digitalmodel.structural.fatigue_apps import strut_foundation_processor as strut
from digitalmodel.structural.fatigue_apps.fatigue_damage_calculator import (
    FatigueDamageCalculator, SNCurveParameters, calculate_combined_damage,
)
from digitalmodel.structural.fatigue_apps.file_namer import FatigueFileNamer
from digitalmodel.structural.fatigue_apps.rainflow_counting import RainflowCounter, _check_report_path
from digitalmodel.structural.fatigue_apps.integrated_processor_with_naming import (
    IntegratedFatigueProcessorWithNaming, _strut_summary,
)

YEAR = 31_557_600  # 365.25 days in seconds
CURVE = SNCurveParameters("Synthetic", 12, 3)  # N = 10^12 / S^3, S in MPa
CASE = batch.FatigueCondition(1, 10, 0, 0.5, 2.7, 0, 100)


def test_zero_range_and_integer_power():
    life = FatigueDamageCalculator(CURVE, scf=1).cycles_to_failure
    assert life(0) == float("inf")
    assert life(np.int64(100)) == pytest.approx(1_000_000)


@pytest.mark.parametrize("stress", [-1, np.nan, True, None, "100"])
def test_invalid_range(stress):
    with pytest.raises((ValueError, TypeError), match="stress_range"):
        FatigueDamageCalculator(CURVE).cycles_to_failure(stress)


@pytest.mark.parametrize("kwargs", [
    {"scf": -1}, {"scf": np.nan}, {"scf": 0}, {"scf": True},
    {"design_life_years": 0}, {"design_life_years": True},
    {"design_life_years": -1}, {"design_life_years": np.nan},
])
def test_invalid_design_basis(kwargs):
    with pytest.raises((ValueError, TypeError), match=next(iter(kwargs))):
        FatigueDamageCalculator(CURVE, **kwargs).calculate_fatigue_life([100], [100_000], YEAR)


@pytest.mark.parametrize("curve", [
    False, replace(CURVE, m1=-3), replace(CURVE, log_a1=np.nan),
    replace(CURVE, log_a2=16, m2=5),  # missing knee
    replace(CURVE, log_a1=30, stress_units="Pa"),
])
def test_invalid_curve_cannot_pass(curve):
    # 10^30 / (10^8 Pa)^3 = 10^6 cycles. The API takes MPa.
    with pytest.raises((TypeError, ValueError)):
        FatigueDamageCalculator(curve).calculate_fatigue_life([100], [100_000], YEAR)


@pytest.mark.parametrize("ranges,counts", [([100], []), ([], [1]), ([100, 200], [1])])
def test_missing_bins_do_not_pass(ranges, counts):
    with pytest.raises(ValueError):
        FatigueDamageCalculator(CURVE).calculate_fatigue_life(ranges, counts)


def test_empty_history_clears_previous_damage():
    calc = FatigueDamageCalculator(CURVE)
    result = calc.calculate_fatigue_life([100], [100_000], YEAR)
    assert result["fatigue_life_years"] == pytest.approx(10)
    assert not result["passes_check"]  # 10 years < 20 years
    assert calc.calculate_damage([], []) == 0
    assert calc.get_damage_histogram().empty


def test_occurrence_is_a_fraction():
    with pytest.raises(ValueError):
        FatigueDamageCalculator(CURVE).calculate_fatigue_life([100], [100_000], YEAR, 2)


def test_partial_configuration_weights():
    damages = {"a": {"annual_damage": 0.01}, "b": {"annual_damage": 0.03}}
    # Equal weights give 1/(0.005 + 0.015) = 50 years.
    assert calculate_combined_damage(damages)["combined_fatigue_life"] == pytest.approx(50)
    with pytest.raises(ValueError):
        calculate_combined_damage(damages, {"a": 0.5})


@pytest.mark.parametrize("method,mean,expected", [
    ("goodman", 100, 12.5), ("gerber", 100, 10 / 0.96), ("soderberg", 71, 12.5),
])
def test_integer_range_keeps_fraction(method, mean, expected):
    # Goodman and Soderberg denominators 1 - 0.2, Gerber 1 - 0.2^2.
    result = FatigueDamageCalculator(CURVE).mean_stress_correction(
        np.array([10]), np.array([mean]), method)
    assert result[0] == pytest.approx(expected)


@pytest.mark.parametrize("ranges,means,method", [
    ([10, 20], [100], "goodman"), ([10], [100], "typo"),
    ([10], [500], "goodman"), ([10], [600], "gerber"), ([10], [355], "soderberg"),
    ([10.0], [np.nan], "goodman"), ([10], [True], "goodman"), ([-10], [100], "gerber"),
])
def test_invalid_mean_correction(ranges, means, method):
    with pytest.raises(ValueError):
        FatigueDamageCalculator(CURVE).mean_stress_correction(np.array(ranges), np.array(means), method)


def test_scale_label(tmp_path):
    name = FatigueFileNamer("cfg", tmp_path).get_scaled_ref_filename
    assert "_s029_" in name(1, "wind", 0.29, 1).name
    assert "_s028_" in name(1, "wind", 0.28, 1).name


@pytest.mark.parametrize("scale", [-0.29, True, np.nan])
def test_invalid_scale(tmp_path, scale):
    with pytest.raises((ValueError, TypeError), match="scale_factor"):
        FatigueFileNamer("cfg", tmp_path).get_scaled_ref_filename(1, "wind", scale, 1)


@pytest.fixture
def processors(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    table = tmp_path / "input" / "tension_range_to_stress_range_function.csv"
    table.parent.mkdir()
    table.write_text("Tension Range (kN),Stress Range (Mpa)\n0,0\n500,500\n")
    handler = batch.ProductionDataHandler(tmp_path)
    handler.configurations = {k: batch.Configuration(k, 50, k) for k in "ab"}
    for name in handler.configurations:
        (tmp_path / name).mkdir()
    handler.get_reference_dirs = lambda name: ["wind_0deg", "wave_0deg"]
    handler.get_reference_files = lambda name: {"wind": ["wind01"], "wave": ["wave01"]}
    handler.parse_reference_name = lambda ref: dict(type=ref[:-2], direction=0, tp=2.7)
    signal = np.array([0., 100., 0., 200., 0.])
    handler.load_strut_data = lambda name, ref, i: (
        np.arange(5) * 0.1, signal if ref.startswith("wind") else signal * 0)
    plain = batch.IntegratedFatigueProcessor(handler, CURVE, stress_table_path=str(table))
    named = IntegratedFatigueProcessorWithNaming(handler, stress_table_path=str(table))
    named.fatigue_calculator = FatigueDamageCalculator(CURVE)
    return plain, named


def test_damage_per_cycle_by_range(processors):
    _, files = processors
    result = files.process_single_condition("a", CASE, 1)
    assert result["annual_damage"] == pytest.approx(9e-6 * YEAR / 0.4)
    rows = pd.read_csv(files.namers["a"].get_damage_filename(1, 1))
    rows = rows.sort_values("Stress_Range_MPa")
    np.testing.assert_allclose(rows.Damage_Per_Cycle, [1e-6, 8e-6])
    assert rows.Damage_Per_Cycle @ rows.Cycle_Count == pytest.approx(9e-6)


@pytest.mark.parametrize("named", [False, True])
@pytest.mark.parametrize("bad", [
    {"occurrence": -1}, {"occurrence": np.nan}, {"occurrence": True}, {"occurrence": 101},
    {"wind_speed": -10}, {"hs": -0.5}, {"tp": -1}, {"wave_dir": np.nan},
])
def test_invalid_load_case(processors, named, bad):
    plain, files = processors
    run = files.process_single_condition if named else plain.process_fatigue_condition
    with pytest.raises((ValueError, TypeError), match=next(iter(bad))):
        run("a", replace(CASE, **bad), 1)


@pytest.mark.parametrize("bad", [np.nan, -1])
def test_invalid_summary_damage(bad):
    with pytest.raises(ValueError):
        batch.summarize_struts(100, {"Strut1": bad})
    with pytest.raises(ValueError):
        _strut_summary(pd.DataFrame({"strut": [1, 1], "annual_damage": [0.02, bad]}))


def test_negative_configuration_weight():
    with pytest.raises(ValueError):
        batch.summarize_struts(-1, {"Strut1": 0.1})


def test_overall_life_tracks_each_strut(processors, caplog):
    plain, files = processors
    plain.fatigue_conditions = files.fatigue_conditions = [CASE]

    def one(name, condition, strut, *args):
        damage = 0.02 if (name == "a") == (strut == 1) else 0.0
        return dict(strut=strut, annual_damage=damage)

    plain.process_fatigue_condition = files.process_single_condition = one
    files.run_complete_analysis()
    overall = pd.read_csv(files.namers["overall"].get_overall_summary_filename())
    # Each strut spends half the year at D=0.02 and half at D=0.
    assert overall.Overall_Fatigue_Life_Years.iloc[0] == pytest.approx(100)
    with caplog.at_level(logging.INFO):
        batch.main(processor=plain)
    assert "Weighted Overall Fatigue Life: 100.0 years" in caplog.text


def _strut_traces(handler, drop=None):
    """[0,5,0,10,0] kN on a1, b1 and b2, half amplitude on a2, zero wave; drop one wind trace."""
    trace = np.array([0., 5., 0., 10., 0.])

    def load(name, ref, strut):
        if (name, strut) == drop and ref.startswith("wind"):
            return np.array([]), np.array([])
        wind = trace / 2 if (name, strut) == ("a", 2) else trace
        return np.arange(5) * 0.1, wind if ref.startswith("wind") else trace * 0

    handler.load_strut_data = load


# (5^3 + 10^3) MPa^3 / 10^12 over 0.4 s (five samples at 0.1 s), annualised.
ANNUAL = (5**3 + 10**3) * 1e-12 * YEAR / 0.4  # 0.08875575 per year


@pytest.mark.parametrize("drop", [None, ("b", 1)])
def test_missing_strut_data_withholds_overall_life(processors, caplog, drop):
    plain, files = processors
    plain.fatigue_conditions = files.fatigue_conditions = [replace(CASE, hs=0)]
    _strut_traces(plain.data_handler, drop)
    files.run_complete_analysis()
    overall = pd.read_csv(files.namers["overall"].get_overall_summary_filename())
    with caplog.at_level(logging.INFO):
        _, summary = batch.main(processor=plain)
    if drop is None:
        # Strut 1: 0.5 * ANNUAL + 0.5 * ANNUAL; half amplitude gives one eighth of the damage on a2.
        assert overall.Overall_Fatigue_Life_Years.iloc[0] == pytest.approx(1 / ANNUAL)
        assert 1 / ANNUAL == pytest.approx(11.2669, abs=1e-4)
        assert overall.Missing_Contributions.iloc[0] == 0
        assert summary["a"]["strut_lives"]["Strut2"] == pytest.approx(8 / ANNUAL)
        assert f"Weighted Overall Fatigue Life: {1 / ANNUAL:.1f} years" in caplog.text
    else:
        # An absent b1 cannot be treated as a measured zero.
        assert overall.Overall_Fatigue_Life_Years.isna().iloc[0]
        assert overall.Missing_Contributions.iloc[0] == 1
        assert summary["b"]["missing_contributions"] == ["b FC001 Strut1"]
        assert "Weighted Overall Fatigue Life: withheld" in caplog.text
        assert "22.5 years" not in caplog.text


def test_skipped_configuration_withholds_overall_life(processors, tmp_path, caplog):
    plain, files = processors
    plain.fatigue_conditions = files.fatigue_conditions = [replace(CASE, hs=0)]
    _strut_traces(plain.data_handler)
    (tmp_path / "b").rmdir()
    files.run_complete_analysis()
    overall = pd.read_csv(files.namers["overall"].get_overall_summary_filename())
    assert overall.Overall_Fatigue_Life_Years.isna().iloc[0]
    with caplog.at_level(logging.INFO):
        batch.main(processor=plain)
    assert "Weighted Overall Fatigue Life: withheld" in caplog.text


@pytest.mark.parametrize("weight", [np.nan, True, None, np.int32(150)])
def test_overall_life_rejects_bad_weight(weight):
    with pytest.raises((ValueError, TypeError)):
        batch._overall_life({"a": {"weight_pct": weight, "strut_lives": {"Strut1": 10.0}}})


def test_overall_life_int32_weight_and_zero_damage():
    lives = {"a": {"weight_pct": np.int32(50), "strut_lives": {"Strut1": 10.0, "Strut2": float("inf")}},
             "b": {"weight_pct": np.int32(50), "strut_lives": {"Strut1": float("inf"), "Strut2": float("inf")}}}
    assert batch._overall_life(lives) == pytest.approx(20)  # 1 / (0.5 / 10)
    assert batch._overall_life(lives, ["b FC001 Strut1"]) is None


def _same_quote_nested_fstrings(path):
    """Return lines where an f-string nests one with the same quotes (PEP 701, 3.12+ only)."""
    import tokenize
    if not hasattr(tokenize, "FSTRING_START"):  # Python 3.11: compile() is the check
        compile(path.read_text(encoding="utf-8"), str(path), "exec")
        return []
    open_quotes, bad = [], []
    with path.open("rb") as handle:
        for tok in tokenize.tokenize(handle.readline):
            if tok.type == tokenize.FSTRING_START:
                quote = tok.string.lstrip("rRbBfF")
                if quote in open_quotes:
                    bad.append(tok.start[0])
                open_quotes.append(quote)
            elif tok.type == tokenize.FSTRING_END:
                open_quotes.pop()
    return bad


def test_changed_sources_parse_on_python_311():
    """pyproject declares Python >= 3.11; nested same-quote f-strings need 3.12."""
    from pathlib import Path
    package = Path(batch.__file__).resolve().parent
    for name in ("fatigue_damage_calculator", "file_namer", "integrated_processor",
                 "integrated_processor_with_naming"):
        path = package / f"{name}.py"
        assert _same_quote_nested_fstrings(path) == [], path.name


def test_gzip_conditions(tmp_path):
    path = tmp_path / "conditions.csv.gz"
    csv = ("Row,Wind Speed (m/s),Wind Dir (°),Hs (m),Tp (s),Wave Dir (°),Occurrence (%)\n"
           "7,10,90,0.5,2.7,90,100\n")
    path.write_bytes(gzip.compress(csv.encode()))
    processor = reference.ReferenceSeaStateProcessor(tmp_path)
    assert processor.load_fatigue_conditions(str(path)) == [
        reference.FatigueCondition(7, 10, 90, 0.5, 2.7, 90, 100)
    ]


def test_gzip_duplicate_occurrence(tmp_path):
    path = tmp_path / "conditions.csv.gz"
    csv = "\nRow,Occurrence (%),Occurrence (%)\n7,0,100\n"
    path.write_bytes(gzip.compress(csv.encode("utf-8-sig")))
    processor = reference.ReferenceSeaStateProcessor(tmp_path)
    with pytest.raises(ValueError, match="Repeated CSV columns.*Occurrence"):
        processor.load_fatigue_conditions(path)


@pytest.mark.parametrize("reader", ["reference", "strut", "integrated"])
def test_blank_condition_headers(tmp_path, monkeypatch, reader):
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/fatigue_conditions.csv"
    path.parent.mkdir()
    # All seven condition columns: a missing one is refused, not defaulted.
    path.write_text("Row,Wind Speed (m/s),Wind Dir (°),Hs (m),Tp (s),Wave Dir (°),Occurrence (%),,\n"
                    "7,10,90,0.5,2.7,90,100,,\n", encoding="utf-8")
    if reader == "reference":
        conditions = reference.ReferenceSeaStateProcessor(tmp_path).load_fatigue_conditions(path)
    elif reader == "strut":
        conditions = strut.LoadScaler(strut.ProductionDataHandler(tmp_path)).fatigue_conditions
    else:
        conditions = batch.IntegratedFatigueProcessor(batch.ProductionDataHandler(tmp_path)).fatigue_conditions
    assert [(c.id, c.occurrence) for c in conditions] == [(7, 100)]


@pytest.mark.parametrize("reader", ["reference", "strut", "integrated"])
def test_blank_history_headers(tmp_path, reader):
    if reader == "strut":
        path = tmp_path / "a_mwl_wind_Strut1.csv"
        processor = strut.ProductionDataHandler(tmp_path)
    else:
        path = tmp_path / "a/wind/Strut1.csv"
        path.parent.mkdir(parents=True)
        processor = (reference.ReferenceSeaStateProcessor(tmp_path) if reader == "reference"
                     else batch.ProductionDataHandler(tmp_path))
    path.write_text("time,Effective Vessel End,,\n0,0,,\n10,100,,\n20,0,,\n")
    times, tensions = processor.load_strut_data("a", "wind", np.int32(1))
    np.testing.assert_array_equal(times, [0, 10, 20])
    np.testing.assert_array_equal(tensions, [0, 100, 0])
    path.write_text("time, ,time ,,Effective Vessel End\n0,,1,,100\n")
    with pytest.raises(ValueError, match=r"Repeated CSV columns \['time'\]"):
        processor.load_strut_data("a", "wind", 1)


@pytest.mark.parametrize("reader", ["reference", "strut", "integrated"])
@pytest.mark.parametrize("column", ["occurrence_pct", "Occurrence (%)"])
def test_blank_line_before_duplicate_occurrence(tmp_path, monkeypatch, reader, column):
    monkeypatch.chdir(tmp_path)
    path = tmp_path / "input/fatigue_conditions.csv"
    path.parent.mkdir()
    path.write_text("\ncondition_id,wind_speed,wind_direction,hs,tp,wave_direction,"
                    f"{column},{column}\n7,10,90,0.5,2.7,90,0,100\n")
    with pytest.raises(ValueError, match="Repeated"):
        if reader == "reference":
            reference.ReferenceSeaStateProcessor(tmp_path).load_fatigue_conditions(path)
        elif reader == "strut":
            strut.LoadScaler(strut.ProductionDataHandler(tmp_path))
        else:
            batch.IntegratedFatigueProcessor(batch.ProductionDataHandler(tmp_path))


@pytest.mark.parametrize("reader", ["reference", "strut", "integrated"])
def test_blank_line_before_duplicate_time(tmp_path, reader):
    if reader != "strut":
        path = tmp_path / "a/wind/Strut1.csv"
        path.parent.mkdir(parents=True)
        processor = (reference.ReferenceSeaStateProcessor(tmp_path) if reader == "reference"
                     else batch.ProductionDataHandler(tmp_path))
    else:
        path = tmp_path / "a_mwl_wind_Strut1.csv"
        processor = strut.ProductionDataHandler(tmp_path)
    path.write_text("\ntime,time,Effective Vessel End\n0,0,0\n10,1,100\n20,2,0\n")
    with pytest.raises(ValueError, match="Repeated"):
        processor.load_strut_data("a", "wind", 1)


@pytest.mark.parametrize("filename", ["unit_cycles.csv", "rainflow_summary.csv"])
def test_default_batch_preserves_excluded_history(tmp_path, filename):
    # Without metadata the cycle report takes the archive stem.
    np.savez(tmp_path / "unit.npz", combined_loads=[0, 20, 0])
    history = tmp_path / filename
    original = b"time,load\n0,0\n1,30\n2,0\n"
    history.write_bytes(original)
    with pytest.raises(ValueError, match="overwrite"):
        RainflowCounter(output_dir=tmp_path).process_batch(tmp_path)
    assert history.read_bytes() == original


def test_default_batch_can_refresh_its_own_reports(tmp_path):
    counter = RainflowCounter(output_dir=tmp_path)
    for peak in (20, 30):
        np.savez(tmp_path / "unit.npz", combined_loads=[0, peak, 0])
        counter.process_batch(tmp_path)
        summary = pd.read_csv(tmp_path / "rainflow_summary.csv")
        assert summary["max_range"].item() == peak


@pytest.mark.parametrize("blank", [b"", b"\n", b"\r\n"])
def test_batch_can_refresh_blank_summary(tmp_path, blank):
    summary = tmp_path / "rainflow_summary.csv"
    np.savez(tmp_path / "unit.npz", combined_loads=[0, 20, 0])
    counter = RainflowCounter(output_dir=tmp_path)
    summary.write_bytes(blank)
    counter.process_batch(tmp_path)
    assert pd.read_csv(summary)["max_range"].item() == 20

    history = blank + b"time,load\n0,0\n1,30\n2,0\n"
    summary.write_bytes(history)
    with pytest.raises(ValueError, match="overwrite"):
        counter.process_batch(tmp_path)
    assert summary.read_bytes() == history


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1j, np.int32(1), "", "file,label\nextra",
])
def test_report_path_requires_path_and_single_header(tmp_path, bad):
    with pytest.raises((TypeError, ValueError)):
        _check_report_path(tmp_path / "rainflow_summary.csv", bad)
    with pytest.raises(TypeError):
        _check_report_path(bad, "file,label")
