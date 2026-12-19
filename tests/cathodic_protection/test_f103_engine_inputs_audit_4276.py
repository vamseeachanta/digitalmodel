"""F103 package-engine regressions for audit items 19 and 20."""

import math

import pytest

from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection


def _inputs(edition="2019"):
    """Engine schema for the 10 km Appendix A3 fixture in test_dnv_rp_f103.py."""
    return {
        "calculation_type": "DNV_RP_F103",
        "design_data": {"edition": edition, "design_life": 25},
        "pipeline": {
            "outer_diameter_m": 0.3239,
            "wall_thickness_m": 0.0127,
            "length_m": 10000,
            "internal_fluid_temperature_C": 20,
            "coating_type": "FBE",
            "burial_condition": "non_buried",
        },
        "anode": {
            "material": "aluminium",
            "individual_anode_mass_kg": 40,
            "length_m": 0.30,
            "thickness_m": 0.04,
        },
    }


def _run(inputs):
    return run_cathodic_protection({"inputs": inputs})["results"]


@pytest.mark.parametrize("concrete,factor,mass,count", [
    (False, 0.04250, 2959.674, 74),
    (True, 0.03375, 2350.329, 59),
])
def test_table_a1_fbe(concrete, factor, mass, count):
    inputs = _inputs()
    inputs["pipeline"]["concrete_weight_coating"] = concrete
    results = _run(inputs)
    assert results["coating_breakdown_factors"]["mean_factor"] == factor
    req = results["anode_requirements"]
    assert (req["anode_capacity_Ah_kg"], req["total_anode_mass_kg"], req["anode_count"]) == (
        2000, mass, count,
    )


@pytest.mark.parametrize("key", ["surface_temperature_C", "anode_surface_temperature_C",
                                 "anode_surface_temperature_c"])
def test_table_6_3_hot_aluminium(key):
    inputs = _inputs()
    inputs["anode"][key] = 80
    req = _run(inputs)["anode_requirements"]
    assert (req["anode_capacity_Ah_kg"], req["total_anode_mass_kg"], req["anode_count"]) == (
        720, 8221.317, 206,
    )
    assert req["anode_surface_temperature_C"] == 80
    assert req["driving_voltage_V"] == pytest.approx(0.2)


@pytest.mark.parametrize("edition,temp", [
    ("2010", 80), ("2019", 81), ("2010", float("nan")), ("2019", -math.inf),
    ("2019", None), ("2019", True),
])
def test_rejects_invalid_or_untabulated_temperature(edition, temp):
    inputs = _inputs(edition)
    inputs["anode"]["surface_temperature_C"] = temp
    with pytest.raises(ValueError, match="temperature|°C"):
        _run(inputs)


def test_rejects_conflicting_temperature_keys():
    inputs = _inputs()
    inputs["anode"].update(surface_temperature_C=80, anode_surface_temperature_c=30)
    with pytest.raises(ValueError, match="temperature"):
        _run(inputs)


@pytest.mark.parametrize("margin,current,mass,count", [
    (1.0, 6.9957, 957.54, 24), (1.1, 7.6953, 1053.29, 27),
])
def test_project_margin_sizes_mean_charge_only(margin, current, mass, count):
    inputs = _inputs("2010")
    inputs["design"] = {"design_margin": margin}
    results = _run(inputs)
    demand = results["current_demand_A"]
    req = results["anode_requirements"]
    assert demand["design_current_demand_A"] == current
    assert demand["design_margin"] == margin
    assert demand["design_margin_source"] == "inputs.design.design_margin"
    assert demand["mean_current_demand_A"] == 6.9957
    assert demand["final_current_demand_A"] == 8.9037
    # The audit quotes two decimals. The adapter reports three from unrounded demand.
    assert req["total_anode_mass_kg"] == pytest.approx(mass, abs=0.01)
    assert req["total_anode_mass_kg"] == round(
        math.pi * 0.3239 * 10000 * 0.05 * 0.01375 * margin * 25 * 8760 / (0.8 * 2000), 3
    )
    assert req["anode_count"] == req["anode_count_by_mass"] == count
    assert req["anode_count_by_final_current"] == 7
    assert results["anode_spacing_m"]["spacing_m"] == round(10000 / count, 3)
    assert "Table 10-8" in req["utilization_factor_source"]
    assert any("Table 10-8" in citation for citation in results["citations"])


def test_margin_and_project_utilization_apply_once_each():
    inputs = _inputs("2010")
    inputs["design"] = {"design_margin": 1.1}
    inputs["anode"]["utilization_factor"] = 0.90
    req = _run(inputs)["anode_requirements"]
    mass = math.pi * 0.3239 * 10000 * 0.05 * 0.01375 * 1.1 * 25 * 8760 / (0.90 * 2000)
    assert req["total_anode_mass_kg"] == round(mass, 3)
    assert req["anode_count"] == math.ceil(mass / 40)
    assert (req["total_anode_mass_kg"], req["anode_count"]) == (936.263, 24)  # hand value
    assert req["utilization_factor_source"] == "input"


@pytest.mark.parametrize("margin", [0, -1, 0.9, math.nan, math.inf, None, True, "invalid"])
def test_invalid_project_margin(margin):
    inputs = _inputs("2010")
    inputs["design"] = {"design_margin": margin}
    with pytest.raises(ValueError, match="design_margin"):
        _run(inputs)


@pytest.mark.parametrize("overrides", [
    {"coating_breakdown_a": 0.0003, "coating_breakdown_b": 0.00001},
    {"coating_breakdown_a": 0}, {"coating_breakdown_b": None},
])
def test_package_rejects_explicit_coating_overrides(overrides):
    inputs = _inputs("2010")
    inputs["pipeline"].update(overrides)
    with pytest.raises(ValueError, match="coating_breakdown"):
        _run(inputs)


@pytest.mark.parametrize("use_override", [False, True])
def test_final_current_governs_with_project_margin(use_override):
    inputs = _inputs()
    inputs["design"] = {"design_margin": 1.1}
    inputs["anode"]["individual_anode_mass_kg"] = 1000
    if use_override:
        inputs["anode"]["utilization_factor"] = 0.9
    results = _run(inputs)
    req = results["anode_requirements"]
    assert "[6.4.2]" in req["utilization_factor_source"] if not use_override else (
        req["utilization_factor_source"] == "input"
    )
    assert any("[6.4.2]" in c for c in results["citations"]) == (not use_override)
    assert req["anode_count"] == req["anode_count_by_final_current"] > req["anode_count_by_mass"]
    assert results["status"]["governing_case"] == "final"
    assert results["anode_spacing_m"]["spacing_m"] == round(10000 / req["anode_count"], 3)


# #4404 review: buried anodes default to the fluid temperature (F103 2019 [6.4.4]).
# A3 buried, 80 C fluid: I_cm 17.2986 A; Al sediment rows 1500 / 680 / 320 Ah/kg
# at <=30 / <=60 / <=80 C; mass = I_cm * 25 * 8760 / (0.80 * capacity).
def _buried(fluid_C, edition="2019"):
    inputs = _inputs(edition)
    inputs["pipeline"].update(burial_condition="buried", internal_fluid_temperature_C=fluid_C)
    return inputs


def test_buried_anode_defaults_to_fluid_temperature():
    req = _run(_buried(80))["anode_requirements"]
    assert (req["anode_capacity_Ah_kg"], req["total_anode_mass_kg"], req["anode_count"]) == (
        320, 14798.370, 370,
    )
    assert req["anode_surface_temperature_C"] == 80
    assert req["anode_surface_temperature_source"] == "fluid_temperature_default"


def test_buried_60_C_boundary_takes_its_own_sediment_row():
    req = _run(_buried(60))["anode_requirements"]
    mass = 14798.370 * 320 / 680
    assert req["anode_capacity_Ah_kg"] == 680
    assert req["total_anode_mass_kg"] == pytest.approx(mass, abs=2e-3)
    assert req["anode_count"] == math.ceil(mass / 40)


def test_explicit_temperature_overrides_fluid_default():
    inputs = _buried(80)
    inputs["anode"]["anode_surface_temperature_C"] = 20
    req = _run(inputs)["anode_requirements"]
    assert req["anode_capacity_Ah_kg"] == 1500
    assert req["anode_surface_temperature_source"] == "input"


def test_non_buried_keeps_ambient_default():
    req = _run(_inputs())["anode_requirements"]
    assert req["anode_surface_temperature_C"] == 30
    assert req["anode_surface_temperature_source"] == "ambient_default"


def test_2010_buried_fluid_above_ambient_raises_naming_the_fluid_input():
    # 2010 holds ambient-temperature (<= 30 C) capacities only; the fluid default
    # must not fall back silently to 30 C (1500 Ah/kg, 638.361 kg / 16).
    with pytest.raises(ValueError, match=r"inputs\.pipeline\.internal_fluid_temperature_C.*80"):
        _run(_buried(80, "2010"))


def test_2010_buried_fluid_at_ambient_runs():
    req = _run(_buried(20, "2010"))["anode_requirements"]
    assert req["anode_surface_temperature_C"] == 20
    assert req["anode_surface_temperature_source"] == "fluid_temperature_default"


@pytest.mark.parametrize("material,fluid_C", [("aluminium", 85), ("zinc", 55)])
def test_2019_buried_fluid_above_table_raises_naming_the_fluid_input(material, fluid_C):
    inputs = _buried(fluid_C)
    inputs["anode"]["material"] = material
    with pytest.raises(ValueError, match=r"inputs\.pipeline\.internal_fluid_temperature_C"):
        _run(inputs)


def test_explicit_temperature_above_table_keeps_its_own_message():
    inputs = _buried(20)
    inputs["anode"]["anode_surface_temperature_C"] = 85
    with pytest.raises(ValueError) as excinfo:
        _run(inputs)
    assert "internal_fluid_temperature_C" not in str(excinfo.value)


@pytest.mark.parametrize("value", [True, False])
def test_boolean_utilization_factor_rejected(value):
    inputs = _inputs("2010")
    inputs["anode"]["utilization_factor"] = value
    with pytest.raises(ValueError, match="utilization_factor"):
        _run(inputs)


# #4349 leftover of #4404: pin the 2010 buried fluid-default limit at 30 C.
# Buried-case hand calculation: review of d7532613 on #4404, comment 7433687656
# (density, coating, capacity and utilisation rows); Appendix A3 is non-buried.
@pytest.mark.parametrize("fluid_C,expected", [
    (30, (510.689, 13)),
    (30.0000001, None),
    (31, None),
])
def test_2010_buried_fluid_default_limit(fluid_C, expected):
    if expected is None:
        with pytest.raises(ValueError, match=r"inputs\.pipeline\.internal_fluid_temperature_C"):
            _run(_buried(fluid_C, "2010"))
        return
    req = _run(_buried(fluid_C, "2010"))["anode_requirements"]
    assert (req["total_anode_mass_kg"], req["anode_count"]) == expected
    assert req["anode_capacity_Ah_kg"] == 1500
    assert req["anode_surface_temperature_source"] == "fluid_temperature_default"


def test_fluid_default_error_shows_the_value_given():
    # The message printed 30.0000001 as "30 °C", hiding why it failed.
    with pytest.raises(ValueError, match=r"internal_fluid_temperature_C \(30\.0000001 °C\)"):
        _run(_buried(30.0000001, "2010"))
