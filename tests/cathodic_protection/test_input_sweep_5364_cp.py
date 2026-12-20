"""cathodic_protection inputs refused after the 20 Dec 2026 input sweep (#5364, PRO-63).

Each case in ``BAD`` returned a number on main for a NaN or a negative input
with no physical meaning; each must now raise and name the input. ``VALID``
pins valid results to the values main returned. Signed inputs (potentials,
temperatures, leakage current) are left alone.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.cathodic_protection import (
    anode_sizing,
    api_rp_1632,
    corrosion_rate,
    dnv_rp_b401,
    fuel_system_cp,
    pipeline_cp,
)

NAN = math.nan

BAD = {
    "fresh_short_flush_area": (
        lambda: anode_sizing.fresh_short_flush_area(-1.0, 0.2, 0.05),
        "length_m",
    ),
    "anode_life_years": (
        lambda: api_rp_1632.anode_life_years(-20.0, "zinc", 0.5),
        "W_anode_kg",
    ),
    "anode_resistance_vertical_rod": (
        lambda: api_rp_1632.anode_resistance_vertical_rod(-30.0, 1.5, 0.1),
        "rho",
    ),
    "current_demand": (
        lambda: api_rp_1632.current_demand(-100.0, 20.0),
        "surface_area_m2",
    ),
    "current_per_anode": (
        lambda: api_rp_1632.current_per_anode("zinc", -30.0, 1.5, 0.1),
        "rho",
    ),
    "number_of_anodes": (
        lambda: api_rp_1632.number_of_anodes(100.0, -20.0, "zinc", 30.0, 1.5, 0.1),
        "current_density_mA_m2",
    ),
    "faraday_rate_factor": (
        lambda: corrosion_rate.faraday_rate_factor(55.85, 2, -7850.0),
        "density_kg_m3",
    ),
    "oxygen_limiting_current_density": (
        lambda: corrosion_rate.oxygen_limiting_current_density(
            2e-9, 0.25, 1e-4, electrons=-4
        ),
        "electrons",
    ),
    "pitting_rate_estimate": (
        lambda: corrosion_rate.pitting_rate_estimate(-0.1),
        "general_corrosion_rate_mm_yr",
    ),
    "flush_anode_resistance": (
        lambda: dnv_rp_b401.flush_anode_resistance(30.0, 20.0, 4.0, NAN, 2.0),
        "H_in",
    ),
    "design_ground_bed": (
        lambda: fuel_system_cp.design_ground_bed(5.0, 50.0, NAN, 0.1),
        "anode_length_m",
    ),
    "soil_resistivity_correction": (
        lambda: pipeline_cp.soil_resistivity_correction(-50.0),
        "resistivity_ohm_m",
    ),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises(ValueError, match=input_name):
        call()


VALID = {
    "current_demand": lambda: api_rp_1632.current_demand(100.0, 20.0),
    "faraday_rate_factor": lambda: corrosion_rate.faraday_rate_factor(55.85, 2, 7850.0),
    "pitting_rate_estimate_zero": lambda: corrosion_rate.pitting_rate_estimate(0.0),
}

# Values main returned for the VALID inputs.
EXPECTED = {
    "current_demand": 2.0,
    "faraday_rate_factor": 0.0011634994866917647,
    "pitting_rate_estimate_zero": 0.0,
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    assert VALID[name]() == pytest.approx(EXPECTED[name], rel=1e-12, abs=1e-12)
