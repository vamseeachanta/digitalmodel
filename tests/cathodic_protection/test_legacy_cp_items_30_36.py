"""Audit #4276 items 30 and 36 on the legacy CP solver (PRO-75), worked by hand."""

import math

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.cathodic_protection import (
    CathodicProtection,
)

D, T = 0.5, 0.015          # pipe OD and wall, m; inner diameter 0.47 m
LN = math.log(0.5 / 0.47)  # ln(D/d) = 0.0618754...


def _attenuation(coating, pipeline=None):
    inputs = {"coating": coating, "pipeline": pipeline or {},
              "environment": {"free_corrosion_potential_V": -0.630, "anode_potential_V": -0.950}}
    geometry = {"outer_diameter_m": D, "wall_thickness_m": T,
                "longitudinal_resistance_ohm_per_m": 1.0e-5}
    return CathodicProtection()._dnv_attenuation(
        inputs, geometry, {"mean_current_density_A_m2": 0.06}, {"final_factor": 1.05},
        {"spacing_m": 100.0, "positions_m": [0.0, 100.0], "anode_count": 2})


def _la(rho_coating, rho_steel):
    # La = sqrt(D t rho_c / (4 rho_s ln(D/d)))
    return math.sqrt(D * T * rho_coating / (4.0 * rho_steel * LN))


# ---- item 30: coating dimension and steel resistivity ----


def test_area_specific_resistance_is_converted_with_the_thickness():
    # 1 ohm-m^2 over a 1 mm layer is 1,000 ohm-m bulk resistivity. Main read the
    # 1 as ohm-m, so its length was shorter by sqrt(1000) = 31.62.
    steel = {"resistivity_ohm_m": 0.2e-6}
    area = _attenuation({"resistance_ohm_m2": 1.0, "thickness_m": 0.001}, steel)
    bulk = _attenuation({"resistivity_ohm_m": 1.0}, steel)
    assert area["coating_resistivity_ohm_m"] == pytest.approx(1000.0)
    assert area["attenuation_length_m"] == pytest.approx(_la(1000.0, 0.2e-6), abs=1e-3)
    assert area["attenuation_length_m"] / bulk["attenuation_length_m"] == pytest.approx(
        math.sqrt(1000.0), rel=1e-6)
    # Hand value: sqrt(0.5 x 0.015 x 1000 / (4 x 0.2e-6 x 0.0618754)) = sqrt(1.51514e8) = 12,309.1 m
    assert area["attenuation_length_m"] == pytest.approx(12_309.1, abs=0.1)


def test_area_specific_resistance_without_thickness_is_refused():
    with pytest.raises(ValueError, match="thickness"):
        _attenuation({"resistance_ohm_m2": 1.0})


def test_pipeline_coating_thickness_is_used_for_the_conversion():
    result = _attenuation({"resistance_ohm_m2": 2.0}, {"coating_thickness_m": 0.004})
    assert result["coating_resistivity_ohm_m"] == pytest.approx(500.0)


def test_both_coating_forms_are_refused():
    with pytest.raises(ValueError, match="not both"):
        _attenuation({"resistance_ohm_m2": 1.0, "resistivity_ohm_m": 1.0, "thickness_m": 0.001})


def test_supplied_steel_resistivity_is_used():
    # Main fixed rho_steel at 1.7e-7; 2.0e-7 supplied shortens La by sqrt(1.7/2.0).
    result = _attenuation({"resistivity_ohm_m": 1.0}, {"resistivity_ohm_m": 2.0e-7})
    assert result["steel_resistivity_ohm_m"] == 2.0e-7
    assert result["attenuation_length_m"] == pytest.approx(_la(1.0, 2.0e-7), abs=1e-3)


# ---- item 36: bare area in every phase, disbondment on the coated area ----


def _ship_demand(coverage_pct):
    cp = CathodicProtection()
    inputs = {
        "structure": {"steel_total_area": 100.0, "area_coverage": coverage_pct,
                      "coating_initial_breakdown_factor": 0.0,
                      "coating_initial_breakdown_duration": 0.0,
                      "coating_yearly_breakdown_factor": 10.0,
                      "coating_breakdown_factor_max": 2.0},
        "design_current": {"coated_steel_mA_m2": 13.5, "uncoated_steel_mA_m2": 200.0},
    }
    # 2 years at 10 %/year: f_cf = 1.1^2 = 1.21, f_cm = (1.1 + 1.21)/2 = 1.155
    factors = cp._abs_breakdown_factors(inputs, 2.0)
    assert factors["final_factor"] == pytest.approx(1.21)
    assert factors["mean_factor"] == pytest.approx(1.155)
    return cp._abs_current_demand(inputs, cp._abs_current_densities(inputs, factors))


def test_bare_area_draws_its_current_in_every_phase():
    # 0 % coverage: 100 m^2 bare x 200 mA/m^2 = 20 A initial, mean and final.
    totals = _ship_demand(0.0)["totals"]
    assert (totals["initial"], totals["mean"], totals["final"]) == pytest.approx((20.0, 20.0, 20.0))


def test_disbondment_applies_to_the_coated_area():
    # 80 % coverage: coated 80 m^2, bare 20 m^2.
    #   coated  13.5 x 80 = 1.08 A;  x 1.155 = 1.2474 A;  x 1.21 = 1.3068 A
    #   bare    200 x 20 = 4.0 A in every phase
    #   disbond 200 x 0.155 x 80 = 2.48 A (mean); 200 x 0.21 x 80 = 3.36 A (final)
    # Main applied disbondment to the 20 m^2 bare area: 0.62 A and 0.84 A.
    result = _ship_demand(80.0)
    assert result["disbonding"]["mean"] == pytest.approx(2.48)
    assert result["disbonding"]["final"] == pytest.approx(3.36)
    totals = result["totals"]
    assert totals["initial"] == pytest.approx(5.08)
    assert totals["mean"] == pytest.approx(1.2474 + 4.0 + 2.48)
    assert totals["final"] == pytest.approx(1.3068 + 4.0 + 3.36)
