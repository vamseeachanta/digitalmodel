"""Coverage, hand checks and repeatability of the two-point map."""

from datetime import date
from pathlib import Path

import pytest
import yaml

from scripts.sensitivity import class_sweep as sweep


@pytest.fixture(scope="module")
def mapping():
    return yaml.safe_load(sweep.MAP.read_text(encoding="utf-8"))


def numeric_paths(data, prefix=""):
    for key, value in data.items():
        if isinstance(value, dict):
            yield from numeric_paths(value, prefix + key + ".")
        elif isinstance(value, (float, int)):
            yield prefix + key


def test_map_covers_every_class_input_and_only_class_tools(mapping):
    run = mapping["class_sweep"]
    assert date.fromisoformat(run["run_date"])
    assert Path(sweep.__file__).resolve() == sweep.MAP.parents[2] / run["script"]
    assert run["input_change_pct"] == [-10, 10]
    assert run["past_case_evidence"] == "not established"
    tools = mapping["tools"]
    names = {name for name, tool in tools.items() if tool["sensitivity"] == "class"}
    assert len(names) == 27
    assert names == {name for name, tool in tools.items() if "two_point" in tool}
    assert names == sweep.CALCULATIONS.keys()
    counts = {"changed": 0, "flat": 0, "unavailable": 0}
    for name in names:
        tool = tools[name]
        record = tool["two_point"]
        case = record["case"]
        assert set(case) == set(tool["inputs"])
        for group, keys in tool.get("subfields", {}).items():
            assert set(case[group]) == set(tool.get("code_fields", keys))
        assert set(record["change_pct"]) == set(numeric_paths(case))
        for driver, outputs in record["change_pct"].items():
            assert outputs and outputs.keys() <= record["baseline"].keys()
            numbers = []
            for pair in outputs.values():
                assert len(pair) == 2
                if pair == ["not established", "not established"]:
                    assert name in {"cost_scope_crosscheck", "cost_escalation_factor"}
                else:
                    assert all(isinstance(value, (int, float)) for value in pair)
                    numbers.extend(pair)
            if not numbers:
                assert driver.endswith("_year") or driver in {
                    "quantities.risers",
                    "quotes.opex_per_boe.value",
                }
            counts[
                "changed" if any(numbers) else "flat" if numbers else "unavailable"
            ] += 1
    assert counts == {"changed": 170, "flat": 3, "unavailable": 12}


def test_nested_steps_hold_other_fields_fixed():
    case = {"mode": "test", "count": 10, "block": {"x": 0.5, "y": 2}}
    pairs = dict(sweep.variations(case))
    assert set(pairs) == {"count", "block.x", "block.y"}
    assert pairs["block.x"] == [
        {"mode": "test", "count": 10, "block": {"x": 0.45, "y": 2}},
        {"mode": "test", "count": 10, "block": {"x": 0.55, "y": 2}},
    ]
    assert [point["count"] for point in pairs["count"]] == [9, 11]
    assert case["block"]["x"] == 0.5
    assert sweep.percent(0, 0) == "not established"
    assert sweep.percent(None, 1) == "not established"


def test_hand_worked_responses(mapping):
    cases = {
        name: tool["two_point"]
        for name, tool in mapping["tools"].items()
        if "two_point" in tool
    }
    # 1000 m x 12 microstrain per degree x 50 degrees = 0.6 m.
    thermal = cases["thermal_growth"]
    assert thermal["baseline"]["growth_m"] == 0.6
    for row in thermal["change_pct"].values():
        assert row["growth_m"] == [-10, 10]

    # 0.5 x 1025 x 1 x 1 x 2^2 = 2050 N/m. Speed ratios square to 0.81 and 1.21.
    drag = cases["current_drag"]
    assert drag["baseline"]["supplied_n_per_m"] == 2050
    speed = drag["change_pct"]["current_speed_m_s"]
    assert speed["supplied_n_per_m"] == speed["roughness_n_per_m"] == [-19, 21]
    assert speed["reynolds"] == [-10, 10]

    # 1000 x 9.81 x 100 Pa plus a 100000 Pa datum.
    assert cases["seabed_pressure"]["baseline"]["pressure_pa"] == 1081000
    # Two legs, each with half of its tension acting vertically at 60 degrees.
    assert cases["sling_tension"]["baseline"]["tension_kn"] == 100
    # 0.10 and 0.025 contribute 80% and 20%. Energy ratios invert to 10/9 and 10/11.
    wind = cases["wind_lcoe"]["change_pct"]
    assert wind["capex_usd_per_kw"]["lcoe_index"] == [-8, 8]
    assert wind["opex_usd_per_kw_yr"]["lcoe_index"] == [-2, 2]
    assert wind["net_energy_mwh_per_mw_yr"]["lcoe_index"] == pytest.approx(
        [100 / 9, -100 / 11], abs=1e-6
    )
    # At 400 MPa and 0.6 x 0.9, nominal wall = 8 x 500 / (2 x 216) + 2 mm.
    wall = cases["pipe_wall_thickness"]
    assert wall["baseline"]["B31.4_mm"] == 11.259
    assert wall["change_pct"]["b31_4.design_factor"]["B31.8_mm"] == [0, 0]
    # A fixed year pair multiplies both amounts by the same factor.
    escalation = cases["cost_escalation_factor"]["change_pct"]
    assert escalation["amount_usd"] == {"factor": [0, 0], "converted_index": [-10, 10]}


def test_replay_local_measurements_preserves_map_and_factors():
    text = sweep.MAP.read_text(encoding="utf-8")
    original = sweep.pipe.GAMMA_SC
    assert sweep.render(text, digitalmodel_only=True) == text
    assert sweep.pipe.GAMMA_SC is original
