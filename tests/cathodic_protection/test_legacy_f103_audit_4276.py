"""Legacy DNV-RP-F103 (2010) route, issue #4276 items 26, 27, 29 and 31.

Expected values come from the F103 (2010) table rows the route itself
transcribes, from unit arithmetic, or from the geometry of the inputs.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.infrastructure.common.cathodic_protection import CathodicProtection


def _cfg(*, coating="3LPE", burial="buried", length=10000.0, anode_mass=400.0):
    return {
        "inputs": {
            "pipeline": {
                "outer_diameter_m": 0.610, "wall_thickness_m": 0.025,
                "length_m": length, "coating_type": coating,
                "burial_condition": burial, "internal_fluid_temperature_C": 20.0,
            },
            "coating": {"resistivity_ohm_m": 1.0},
            "design_data": {"design_life": 25.0},
            "design": {"utilization_factor": 0.80},
            "anode": {"material": "aluminium", "individual_anode_mass_kg": anode_mass},
        }
    }


def _run(cfg):
    return CathodicProtection().DNV_RP_F103_2010(cfg)["results"]


@pytest.mark.parametrize("coating", ["3LPE ", " 3lpe", "3LPE\t"])
def test_padded_or_cased_coating_token_selects_its_own_row(coating):
    # Item 26: Table A.1 3LPE a=0.001, b=0.00003; 25-yr mean 0.001+0.5*0.00003*25
    # = 0.001375. Falling back to FBE gave 0.01375.
    breakdown = _run(_cfg(coating=coating))["coating_breakdown_factors"]
    assert breakdown["mean_factor"] == pytest.approx(0.001375)


def test_padded_burial_token_selects_its_own_row():
    # Item 26: Table 5-1 buried, fluid <= 50 C: 0.020 A/m2 (not 0.050 non-buried).
    densities = _run(_cfg(burial="buried "))["current_densities_A_m2"]
    assert densities["mean_current_density_A_m2"] == pytest.approx(0.020)


@pytest.mark.parametrize("field, value", [("coating_type", "epoxy-ish"),
                                          ("burial_condition", "half-buried")])
def test_unknown_table_token_is_rejected(field, value):
    cfg = _cfg()
    cfg["inputs"]["pipeline"][field] = value
    with pytest.raises(ValueError, match=field):
        _run(cfg)


def test_density_container_label_matches_its_unit():
    # Item 27: 0.020 A/m2 is 20 mA/m2. The A/m2 values sit under an A/m2
    # container; the old mA/m2 key is kept as a deprecated alias.
    results = _run(_cfg())
    assert results["current_densities_A_m2"]["mean_current_density_A_m2"] == pytest.approx(0.020)
    assert results["current_densities_mA_m2"] is results["current_densities_A_m2"]
    assert "current_densities_mA_m2" in results["deprecated_keys"]


def test_enhanced_attenuation_factor_is_withdrawn():
    # Item 29: final_factor is already a bare fraction (3LPE 25 yr:
    # 0.00175), so final_factor - 1 is negative and the value collapsed to 0.
    attenuation = _run(_cfg())["attenuation_analysis"]
    assert attenuation["attenuation_factor_enhanced_per_m"] is None
    assert "withdrawn" in attenuation["attenuation_factor_enhanced_status"].lower()


def test_single_anode_line_is_checked_at_the_far_end():
    # Item 31: one anode at 0 m on a 1,000 m line. The furthest protected
    # point is the far end, 1,000 m away, not the anode itself.
    results = _run(_cfg(length=1000.0, anode_mass=1.0e7))
    assert results["anode_spacing_m"]["anode_count"] == 1
    att = results["attenuation_analysis"]
    la = att["attenuation_length_m"]
    assert att["governing_distance_m"] == pytest.approx(1000.0)
    assert att["potential_decay_factor"] == pytest.approx(math.exp(-1000.0 / la), rel=1e-4)
    assert att["potential_decay_factor"] < att["protection_threshold"]
    assert att["protection_adequate"] is False


def test_evenly_spaced_anodes_still_govern_at_the_midpoint():
    # End-to-end anodes: terminal gaps are zero; the governing distance is
    # half the pitch.
    results = _run(_cfg(anode_mass=20.0))
    spacing = results["anode_spacing_m"]
    assert spacing["anode_count"] > 2
    att = results["attenuation_analysis"]
    assert att["governing_distance_m"] == pytest.approx(spacing["spacing_m"] / 2.0, abs=1e-3)


@pytest.mark.parametrize("burial, capacity", [("buried", 1500.0), ("non_buried", 2000.0)])
def test_one_capacity_is_reported_and_used_for_mass(burial, capacity):
    # Item 28: F103 (2010) defers to DNV-RP-B401 (2010) Table 10-6 (fixture
    # dnv-rp-b401 2011 table-005): Al-Zn-In 2,000 Ah/kg in seawater, 1,500
    # Ah/kg in sediments. The route reported 1,730 Ah/kg (an ABS
    # temperature formula) and sized with a fixed 2,000 Ah/kg.
    results = _run(_cfg(burial=burial))
    req = results["anode_requirements"]
    assert results["anode_current_capacity_Ah_kg"] == capacity
    assert req["anode_capacity_Ah_kg"] == capacity
    charge = results["current_demand_A"]["total_charge_Ah"]
    assert req["total_anode_mass_kg"] == pytest.approx(charge / (capacity * 0.85), abs=1e-3)
    assert "Table 10-6" in req["anode_capacity_source"]


def test_capacity_input_overrides_and_untabulated_alloy_is_rejected():
    cfg = _cfg()
    cfg["inputs"]["anode"]["anode_capacity_Ah_kg"] = 1800.0
    req = _run(cfg)["anode_requirements"]
    assert req["anode_capacity_Ah_kg"] == 1800.0
    assert req["anode_capacity_source"] == "inputs.anode.anode_capacity_Ah_kg"
    cfg = _cfg()
    cfg["inputs"]["anode"]["material"] = "magnesium"
    with pytest.raises(ValueError, match="anode_capacity_Ah_kg"):
        _run(cfg)
