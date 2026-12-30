"""Synthetic fatigue histories and hand checks of the batch exposure basis."""

from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.structural.fatigue_apps import integrated_processor as batch
from digitalmodel.structural.fatigue_apps.integrated_processor_with_naming import (
    IntegratedFatigueProcessorWithNaming,
    SeaState,
)

CASE = batch.FatigueCondition(1, 10, 0, 0.5, 2.7, 0, 100)
SEA = SeaState("SS001", 10, 0, 0.5, 2.7, 0, 100)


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


@pytest.mark.parametrize("field", ["Occurrence (%)", "Wind Speed (m/s)"])
def test_condition_csv_cannot_turn_false_into_zero(processors, tmp_path, field):
    (tmp_path / "input/fatigue_conditions.csv").write_text(f"Row,{field}\n1,False\n")
    with pytest.raises((ValueError, TypeError), match="Occurrence|Wind Speed"):
        processors[0].load_fatigue_conditions()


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
