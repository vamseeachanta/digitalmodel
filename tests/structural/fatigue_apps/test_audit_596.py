"""Synthetic fatigue histories and hand checks of the batch exposure basis."""

from dataclasses import replace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue_apps import integrated_processor as batch
from digitalmodel.structural.fatigue_apps.integrated_processor_with_naming import (
    IntegratedFatigueProcessorWithNaming,
    SeaState,
)

CASE = batch.FatigueCondition(1, 10, 0, 0.5, 2.7, 0, 100)
SEA = SeaState("SS001", 10, 0, 0.5, 2.7, 0, 100)
PHYSICAL_FIELDS = {
    "Wind Speed (m/s)": 10, "Wind Dir (°)": 0, "Hs (m)": 0.5,
    "Tp (s)": 2.7, "Wave Dir (°)": 0, "Occurrence (%)": 100,
}


def history(folder, unit, values):
    folder.mkdir(exist_ok=True)
    (folder / "Strut1.csv").write_text(
        f"Time (s),Vessel End Effective Tension ({unit})\n"
        + "".join(f"{i / 10},{value}\n" for i, value in enumerate(values))
    )


@pytest.fixture
def processors(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "input").mkdir()
    table = tmp_path / "table.csv"
    table.write_text("Tension Range (kN),Stress Range (Mpa)\n0,0\n500,500\n")
    handler = batch.ProductionDataHandler(tmp_path)
    handler.configurations = {"cfg": batch.Configuration("cfg", 100, "synthetic")}
    (tmp_path / "cfg").mkdir()
    history(tmp_path / "cfg/wind_0deg", "kN", [0, 100, 0])
    history(tmp_path / "cfg/wave_0deg", "kN", [0, 0, 0])
    handler.get_reference_files = lambda name: {"wind": ["wind_0deg"], "wave": ["wave_0deg"]}
    handler.parse_reference_name = handler.parse_reference_dir
    curve = batch.SNCurveParameters("Synthetic", 12, 3)
    plain = batch.IntegratedFatigueProcessor(handler, curve, stress_table_path=table)
    named = IntegratedFatigueProcessorWithNaming(handler, stress_table_path=table)
    named.fatigue_calculator = plain.fatigue_calculator
    plain.fatigue_conditions = named.fatigue_conditions = [CASE]
    return plain, named


def test_one_cycle_and_split_exposure(processors):
    plain, named = processors
    # One cycle at 100 kN x 1 MPa/kN gives D = 100^3 / 10^12.
    assert plain.process_fatigue_condition("cfg", CASE, 1)["damage"] == pytest.approx(1e-6)
    cases = [replace(CASE, occurrence=40), replace(CASE, id=2, occurrence=60)]
    rows, summary = named.process_configuration("cfg", [1], cases, False)
    assert sum(row["weighted_damage"] for row in rows) == pytest.approx(1e-6)
    assert summary["min_fatigue_life"] == pytest.approx(1 / rows[0]["annual_damage"] * 0.4)


@pytest.mark.parametrize("unit,peak", [("MN", 0.1), ("N", 100)])
def test_tension_must_be_in_kn(processors, tmp_path, unit, peak):
    # 0.1 MN = 100 kN and 100 N = 0.1 kN. Both raw numbers fit the table.
    history(tmp_path / "cfg/wind_0deg", unit, [0, peak, 0])
    with pytest.raises(ValueError, match="kN"):
        processors[0].process_fatigue_condition("cfg", CASE, 1)


@pytest.mark.parametrize("values", [[False, True, False], [0, "bad", 0]])
def test_tension_must_be_numeric(processors, tmp_path, values):
    history(tmp_path / "cfg/wind_0deg", "kN", values)
    with pytest.raises(ValueError, match="tension"):
        processors[0].process_fatigue_condition("cfg", CASE, 1)


@pytest.mark.parametrize("header", [
    "Effective Tension (MN) at Vessel End", "Effective Tension [MN] at Vessel End",
    "MN Vessel End Effective Tension", "Effective Tension_N_Vessel End",
    "Effective Tension lbf at Vessel End", "Effective Tension (MN) at Vessel End (kN)",
    "FST Vessel [MN] tension", "Vessel End Effective Tension (kN) / MN",
    "Effective Tension daN at Vessel End", "Vessel End Effective Tension tf",
    "Vessel End Effective Tension tef", "Effective Tension tonnes-force at Vessel End",
    "Vessel End Effective Tension kilograms-force", "Vessel End Effective Tension kp",
    "Effective Tension pound-force at Vessel End", "Vessel End Effective Tension ton-force",
    "Vessel End Effective Tension kN/m", "Vessel End Effective Tension (unknown)",
    "Effective Tension kN / m at Vessel End",
    "Vessel End Effective Tension kN / 1000",
    "Vessel End Effective Tension kN / End A (MN)",
    "Vessel End Effective Tension kN / klbf",
    "Vessel End Effective Tension kN / m Vessel End",
    "Vessel End Effective Tension kN / Pa",
    "Vessel End Effective Tension kN / Mid",
    "Vessel End Effective Tension kN / Mid Deck (MN)",
])
def test_incompatible_unit_anywhere_in_selected_header(processors, tmp_path, header):
    path = tmp_path / "cfg/wind_0deg/Strut1.csv"
    path.write_text(f"Time (s),{header}\n0,0\n0.1,0.1\n0.2,0\n")
    with pytest.raises(ValueError, match="kN"):
        processors[0].process_fatigue_condition("cfg", CASE, np.int32(1))


@pytest.mark.parametrize("header", [
    "Vessel End Effective Tension kpf",
    "Vessel End Effective Tension klbf",
    "Vessel End Effective Tension kipf",
    "Vessel End Effective Tension lb",
    "Effective Tension_KPF at Vessel End (kN)",
    "FST Vessel tension [kN] / KLBF",
    "Vessel End Effective Tension kN (End A kpf)",
])
def test_us_force_units_are_not_kn(processors, tmp_path, header):
    # Orcina FF uses kpf in US units. NIST SP 811 B.9 gives 10 kip = 44.48222 kN.
    path = tmp_path / "cfg/wind_0deg/Strut1.csv"
    path.write_text(f"Time (s),{header}\n0,0\n0.1,10\n0.2,0\n")
    with pytest.raises(ValueError, match="kN"):
        processors[0].process_fatigue_condition("cfg", CASE, np.int32(1))


@pytest.mark.parametrize("label", [
    "tonne", "tonnes", "TONNES (kN)", "ton", "tons", "[metric tons]",
    "(metric ton)", "short tons", "long ton", "METRIC_TONS (kN)",
    "(kilonewtons) [metric tons]", "(kiloNewtons) (MN)", "kilonewtons/m",
])
def test_incompatible_tension_labels_are_not_kn(processors, tmp_path, label):
    path = tmp_path / "cfg/wind_0deg/Strut1.csv"
    path.write_text(f"Time (s),Vessel End Effective Tension {label}\n0,0\n0.1,10\n0.2,0\n")
    with pytest.raises(ValueError, match="kN"):
        processors[0].process_fatigue_condition("cfg", CASE, np.int32(1))


@pytest.mark.parametrize("header", [
    "Effective Tension (kN) at Vessel End", "Effective Tension [kN] at Vessel End",
    "Effective Tension kN at Vessel End", "Effective Tension at Vessel End",
    "Effective Tension (Vessel End) (kN)",
    "Effective Tension (FST Vessel End) (kN)",
    "Vessel End Effective Tension kN (End A)",
    "Vessel End Effective Tension [End B]",
    "Vessel End Effective Tension (Bow) [kN]",
    "Vessel End Effective Tension (Forward) (kN)",
    "Vessel End Effective Tension (kN) (Midships)",
    "Vessel End Effective Tension (Fwd) (kN)",
    "Vessel End Effective Tension (kN) (Strut 1)",
    "Vessel End Effective Tension (kilonewton)",
    "Vessel End Effective Tension (kilonewtons)",
    "Vessel End Effective Tension (kiloNewtons)",
    "Vessel End Effective Tension (Forward) [KILONEWTON]",
])
def test_valid_csv_one_cycle(processors, tmp_path, header):
    path = tmp_path / "cfg/wind_0deg/Strut1.csv"
    path.write_text(f"Time (s),{header}\n0,0\n0.1,100\n0.2,0\n")
    pd.DataFrame([PHYSICAL_FIELDS]).to_csv("input/fatigue_conditions.csv", index=False)
    plain, _ = processors
    condition, = plain.load_fatigue_conditions()
    assert condition == CASE
    row = plain.process_fatigue_condition("cfg", condition, np.int32(1))
    assert row["damage"] == pytest.approx(100**3 / 10**12)
    assert row["fatigue_life_years"] == pytest.approx(0.2 * 10**6 / (365.25 * 86400))


@pytest.mark.parametrize("header", [
    "Effective Tension kN / Vessel End",
    "Vessel End Effective Tension kN / End A",
    "Vessel End Effective Tension kN / Strut 1",
    # Pint reads Mid, A and B as units; the whole phrase is a location.
    "Vessel End Effective Tension kN / Mid Deck",
    "Vessel End Effective Tension kN / A End",
    "Vessel End Effective Tension kN / B End",
    "Vessel End Effective Tension kN / Mid Ship",
])
def test_slash_separates_batch_label(processors, tmp_path, header):
    path = tmp_path / "cfg/wind_0deg/Strut1.csv"
    path.write_text(f"Time (s),{header}\n0,0\n0.1,100\n0.2,0\n")
    (row,), summary = batch.main(processor=processors[0], strut_nums=[np.int32(1)])
    damage = 100**3 / 10**12
    annual = damage * (365.25 * 86400) / (0.2 - 0.0)
    assert row["damage"] == pytest.approx(damage)
    assert row["annual_damage"] == pytest.approx(annual)
    assert summary["cfg"]["strut_lives"]["Strut1"] == pytest.approx(1 / annual)


@pytest.mark.parametrize("field", PHYSICAL_FIELDS)
def test_missing_physical_column(processors, field):
    row = PHYSICAL_FIELDS.copy()
    del row[field]
    pd.DataFrame([row]).to_csv("input/fatigue_conditions.csv", index=False)
    with pytest.raises(ValueError) as error:
        processors[0].load_fatigue_conditions()
    assert field in str(error.value)


@pytest.mark.parametrize("field", [*PHYSICAL_FIELDS, "Row"])
@pytest.mark.parametrize("value", [False, np.nan, "", "bad", "1j", "2026-01-01", "01:00"])
def test_invalid_condition_cell(processors, field, value):
    row = {**PHYSICAL_FIELDS, field: value}
    pd.DataFrame([row]).to_csv("input/fatigue_conditions.csv", index=False)
    with pytest.raises((ValueError, TypeError), match=field.split()[0]):
        processors[0].load_fatigue_conditions()


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(3, "s"),
    np.datetime64("2026-01-01"), 1j, "bad", 1.5, 0, -1,
])
def test_invalid_strut_number(processors, bad):
    with pytest.raises((TypeError, ValueError), match="strut_num"):
        processors[0].data_handler.load_strut_data("cfg", "wind_0deg", bad)


@pytest.mark.parametrize("field, value", [
    ("config_name", " "), ("ref_dir", ""), ("use_sample", np.nan),
    ("config_name", "cfg\0"), ("ref_dir", "wind\0_0deg"),
])
def test_bad_history_arguments(processors, field, value):
    arguments = dict(config_name="cfg", ref_dir="wind_0deg", strut_num=1)
    arguments[field] = value
    with pytest.raises((ValueError, TypeError), match=field):
        processors[0].data_handler.load_strut_data(**arguments)


@pytest.mark.parametrize("column", ["time", "tension"])
def test_blank_history_column(processors, tmp_path, column):
    path = tmp_path / "cfg/wind_0deg/Strut1.csv"
    samples = ",0\n,100\n,0\n" if column == "time" else "0,\n0.1,\n0.2,\n"
    path.write_text("Time (s),Vessel End Effective Tension (kN)\n" + samples)
    with pytest.raises(ValueError, match=column):
        processors[0].process_fatigue_condition("cfg", CASE, 1)


@pytest.mark.parametrize("bad", [np.timedelta64(3, "s"), np.bool_(True), np.ma.masked, np.nan, 3j])
def test_non_numeric_limits(tmp_path, bad):
    with pytest.raises((TypeError, ValueError), match="sample_timesteps"):
        batch.ProductionDataHandler(tmp_path, sample_timesteps=bad)
    with pytest.raises((TypeError, ValueError), match="max_conditions"):
        batch._select_conditions([CASE], bad)


def test_numpy_integer_limits(processors):
    handler = batch.ProductionDataHandler(".", sample_timesteps=np.int32(2))
    _, tension = handler.load_strut_data("cfg", "wind_0deg", np.int32(1))
    np.testing.assert_array_equal(tension, [0, 100])
    assert batch._select_conditions([CASE, CASE], np.int32(1)) == [CASE]


@pytest.mark.parametrize("limit", [True, 0, -1, 1, None, "1"])
def test_sample_limit(tmp_path, limit):
    with pytest.raises(ValueError, match="sample_timesteps"):
        batch.ProductionDataHandler(tmp_path, sample_timesteps=limit)


@pytest.mark.parametrize("driver", ["plain", "named", "sea"])
@pytest.mark.parametrize("duplicate", [False, True])
def test_exposure_counted_once(processors, driver, duplicate):
    plain, named = processors
    case = SEA if driver == "sea" else CASE
    struts = [1, 1] if duplicate else [1]
    cases = [case] if duplicate else [case, replace(case, id="SS002" if driver == "sea" else 2)]
    # Either error doubles damage for one physical strut and halves its life.
    with pytest.raises(ValueError, match="strut" if duplicate else "occurrence"):
        if driver == "plain":
            plain.fatigue_conditions = cases
            batch.main(processor=plain, strut_nums=struts)
        elif driver == "sea":
            named.process_configuration_with_sea_states("cfg", struts, cases, False)
        else:
            named.process_configuration("cfg", struts, cases, False)


@pytest.mark.parametrize("named", [False, True])
@pytest.mark.parametrize("limit", [0, -1, True])
def test_condition_limit(processors, named, limit):
    with pytest.raises(ValueError, match="max_conditions"):
        if named:
            processors[1].run_complete_analysis([1], limit, False)
        else:
            batch.main(processor=processors[0], strut_nums=[1], max_conditions=limit)


def test_empty_conditions_cannot_establish_infinite_life(processors):
    processors[0].fatigue_conditions = []
    with pytest.raises(ValueError, match="conditions"):
        batch.main(processor=processors[0], strut_nums=[1])


def summary(weight, life, strut="Strut1"):
    return {"weight_pct": weight, "strut_lives": {strut: life}}


@pytest.mark.parametrize("bad", [0, -10, True, np.nan, None, "10"])
def test_invalid_life_cannot_cancel_damage(bad):
    with pytest.raises((ValueError, TypeError), match="life"):
        batch._overall_life({"a": summary(50, 10), "b": summary(50, bad)})


def test_overall_requires_a_full_distribution():
    for weight in (0, 50):
        assert batch._overall_life({"a": summary(weight, 10)}) is None
    with pytest.raises(ValueError, match="weight"):
        batch._overall_life({"a": summary(100, 10), "b": summary(100, 10)})


def test_missing_lives_are_not_zero_damage():
    assert batch._overall_life({}) is None
    assert batch._overall_life({"a": summary(50, 10), "b": summary(50, 10, "Strut2")}) is None
    # Measured zero damage on the same strut does count. 1 / (0.5 / 10 + 0) = 20.
    assert batch._overall_life({"a": summary(50, 10), "b": summary(50, np.inf)}) == 20
