"""OrcaFlex time-trace fatigue: duration scaling, units and failed traces (#4968)."""

from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.solvers.orcaflex.time_trace_processor import (
    OrcaFlexTimeTraceProcessor,
    TimeTraceConfig,
    create_default_config,
)

# [0, 100] MPa 50 times: 99 half cycles of range 100 MPa = 49.5 cycles.
SQUARE = np.tile([0.0, 100.0], 50)
# Class D at 100 MPa, above the knee: N = 10^12.164 / 100^3 = 1,458,814 in air
# (Table 2-1) and 10^11.764 / 100^3 = 580,764 with cathodic protection (Table 2-2).
D_AIR = 49.5 / 1_458_814
D_CP = 49.5 / 580_764
BASE = {"sn_class": "D", "stress_unit": "MPa", "environment": "air", "design_life_years": 20}


def analyse(tmp_path, traces, preprocessing=None, parallel=False, **fatigue):
    config = TimeTraceConfig(
        output_dir=tmp_path, preprocessing=preprocessing or {},
        fatigue_analysis={**BASE, **fatigue}, parallel_processing=parallel, n_workers=2,
    )
    return OrcaFlexTimeTraceProcessor(config)._perform_fatigue_analysis(traces)


def history(hours=3.0, **columns):
    columns = columns or {"A": SQUARE}
    return pd.DataFrame({"Time": np.linspace(0.0, hours * 3600.0, 100), **columns})


def test_three_hour_history_by_hand(tmp_path):
    result = analyse(tmp_path, history())["A"]
    # 3.3932e-5 in 3 h is 1.13106e-5 per hour and 0.099149 per year of 8,766 h:
    # 1.98297 in 20 years and a life of 10.086 years.
    assert result["damage_history"] == pytest.approx(D_AIR, rel=1e-5)
    assert result["damage_per_hour"] == pytest.approx(D_AIR / 3.0, rel=1e-5)
    assert result["damage_design_life"] == pytest.approx(1.98297, rel=1e-4)
    assert result["life_years"] == pytest.approx(10.086, rel=1e-4)
    assert result["life_years"] * result["damage_design_life"] == pytest.approx(20.0)


def test_twice_the_length_at_the_same_rate_gives_the_same_life(tmp_path):
    long = pd.DataFrame({"Time": np.linspace(0, 6 * 3600, 199), "A": np.tile([0.0, 100.0], 100)[:199]})
    # 198 half cycles in 6 h, against 99 in 3 h.
    assert analyse(tmp_path, long)["A"]["life_years"] == pytest.approx(
        analyse(tmp_path, history())["A"]["life_years"]
    )


def test_stress_unit_environment_and_scf(tmp_path):
    kpa = analyse(tmp_path, history(A=SQUARE * 1000.0), stress_unit="kPa")["A"]
    assert kpa["damage_history"] == pytest.approx(D_AIR, rel=1e-5)
    cp = analyse(tmp_path, history(), environment="seawater_cp")["A"]
    assert cp["damage_history"] == pytest.approx(D_CP, rel=1e-5)
    assert "Table 2-2, class D" in cp["parameters"]["sn_curve"]
    scf = analyse(tmp_path, history(A=SQUARE / 2.0), scf=2.0)["A"]
    assert scf["damage_history"] == pytest.approx(D_AIR, rel=1e-5)


def test_range_below_the_knee_uses_the_second_slope(tmp_path):
    # 20 MPa, class D in air: N = 10^15.606 / 20^5 = 1.26139e9.
    result = analyse(tmp_path, history(A=SQUARE / 5.0))["A"]
    assert result["damage_history"] == pytest.approx(49.5 * 20.0**5 / 10**15.606, rel=1e-6)


def test_goodman_needs_the_strength_and_the_mean(tmp_path):
    # Mean 50 MPa, ultimate strength 400 MPa: range 100 / (1 - 50/400) = 114.286 MPa.
    fixed = analyse(tmp_path, history(), mean_stress_correction="goodman", ultimate_strength=400)
    assert fixed["A"]["damage_history"] == pytest.approx(D_AIR / 0.875**3, rel=1e-5)
    with pytest.raises(ValueError, match="ultimate_strength"):
        analyse(tmp_path, history(), mean_stress_correction="goodman")
    with pytest.raises(ValueError, match="detrend"):
        analyse(tmp_path, history(), preprocessing={"detrend": True},
                mean_stress_correction="goodman", ultimate_strength=400)


@pytest.mark.parametrize(
    "fatigue, match",
    [
        ({"stress_unit": None}, "stress_unit"),
        ({"stress_unit": "kN"}, "stress_unit"),
        ({"environment": None}, "environment"),
        ({"sn_class": "X"}, "sn_class"),
        ({"sn_standard": "API"}, "no confirmed source"),
        ({"scf": 0}, "scf"),
        ({"design_life_years": float("nan")}, "design_life_years"),
        ({"mean_stress_correction": "walker"}, "mean_stress_correction"),
    ],
)
def test_unusable_input_is_refused(tmp_path, fatigue, match):
    with pytest.raises(ValueError, match=match):
        analyse(tmp_path, history(), **fatigue)


def test_history_without_a_usable_length_is_refused(tmp_path):
    with pytest.raises(ValueError, match="'Time' column"):
        analyse(tmp_path, pd.DataFrame({"A": SQUARE}))
    with pytest.raises(ValueError, match="increasing"):
        analyse(tmp_path, pd.DataFrame({"Time": np.zeros(100), "A": SQUARE}))


@pytest.mark.parametrize("parallel", [False, True])
def test_a_failed_trace_stops_the_run_by_name(tmp_path, parallel):
    bad = SQUARE.copy()
    bad[3] = np.nan
    with pytest.raises(RuntimeError, match="1 of 2 traces: B: trace B holds a missing"):
        analyse(tmp_path, history(A=SQUARE, B=bad), parallel=parallel)


def test_parallel_and_sequential_runs_agree(tmp_path):
    traces = history(A=SQUARE, B=SQUARE / 2.0, C=np.full(100, 7.0))
    one, two = (analyse(tmp_path, traces, parallel=flag) for flag in (False, True))
    assert list(one) == list(two) == ["A", "B", "C"]
    for name in one:
        assert one[name]["life_years"] == two[name]["life_years"]
    assert one["C"]["life_years"] == float("inf")


def test_process_writes_the_yearly_damage_to_the_report(tmp_path):
    source = tmp_path / "traces.csv"
    history().to_csv(source, index=False)
    config = TimeTraceConfig(
        source_type="csv", file_path=source, output_dir=tmp_path, fatigue_analysis=BASE
    )
    OrcaFlexTimeTraceProcessor(config).process()
    summary = pd.read_excel(tmp_path / "analysis_report.xlsx", sheet_name="Summary")
    assert summary.loc[0, "damage_per_year"] == pytest.approx(0.099149, rel=1e-4)


def test_default_config_keeps_peaks_and_asks_for_unit_and_environment():
    config = create_default_config(Path("run.sim"), ["Line1"], ["Max von Mises Stress"])
    assert "remove_outliers" not in config.preprocessing
    assert not {"stress_unit", "environment", "mean_stress_correction"} & set(config.fatigue_analysis)
