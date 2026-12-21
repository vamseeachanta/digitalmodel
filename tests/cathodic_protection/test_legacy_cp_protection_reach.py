"""Legacy DNV-RP-F103 2010 solver: protection reach must honour the design potential.

Model used by the solver (exponential attenuation from an anode):

    E(x) = Ecorr + (Ea - Ecorr) * exp(-x / La)

Reach to the design protective potential Ep (-0.80 V Ag/AgCl/seawater,
DNV-RP-F103 2010 deferring to DNV-RP-B401 Sec. 5.4.1):

    x_p = La * ln((Ea - Ecorr) / (Ep - Ecorr))        (0 when Ea >= Ep)

The solver also keeps its 70 % decay screen, x_s = -La * ln(0.70). The
reported reach is min(x_p, x_s).

Hand check, Ecorr = -0.630 V, Ea = -0.801 V, La = 422.2 m:
    x_p = 422.2 * ln(0.171 / 0.170) = 422.2 * 0.0058651 = 2.476 m
    x_s = 422.2 * 0.356675 = 150.588 m          (the value reported before the fix)
"""

import math

import pytest

from digitalmodel.infrastructure.base_solvers.hydrodynamics.cathodic_protection import (
    CathodicProtection,
)

STEEL_RHO = 1.7e-7  # ohm m, supplied as pipeline.resistivity_ohm_m (#4276 item 30)
D = 0.3239
T = 0.0159
TARGET_LA = 422.2


def _coating_rho_for(la):
    d = D - 2 * T
    return la**2 * 4 * STEEL_RHO * math.log(D / d) / (D * T)


def _attenuation(anode_potential_V, spacing_m=100.0, **extra):
    inputs = {
        "coating": {"resistivity_ohm_m": _coating_rho_for(TARGET_LA)},
        "pipeline": {"resistivity_ohm_m": STEEL_RHO},
        "environment": {
            "free_corrosion_potential_V": -0.630,
            "anode_potential_V": anode_potential_V,
        },
    }
    inputs.update(extra)
    geometry = {
        "outer_diameter_m": D,
        "wall_thickness_m": T,
        "longitudinal_resistance_ohm_per_m": 1.0e-5,
    }
    current_densities = {"mean_current_density_A_m2": 0.06}
    coating_breakdown = {"final_factor": 1.05}
    anode_spacing = {"spacing_m": spacing_m, "positions_m": [0.0, spacing_m], "anode_count": 2}
    return CathodicProtection()._dnv_attenuation(
        inputs, geometry, current_densities, coating_breakdown, anode_spacing
    )


def test_fixture_attenuation_length_is_422_2_m():
    assert _attenuation(-0.950)["attenuation_length_m"] == pytest.approx(TARGET_LA, abs=1e-3)


def test_reach_for_minus_0_801_V_source_is_2_476_m():
    result = _attenuation(-0.801)
    expected = TARGET_LA * math.log(0.171 / 0.170)
    assert expected == pytest.approx(2.476, abs=5e-4)
    assert result["protection_reach_m"] == pytest.approx(expected, abs=1e-3)
    assert result["protection_reach_potential_m"] == pytest.approx(expected, abs=1e-3)
    assert result["protection_reach_screen_m"] == pytest.approx(150.588, abs=1e-3)
    assert result["design_protective_potential_V"] == pytest.approx(-0.80)
    assert result["protection_reach_governing"] == "design_potential"


def test_midpoint_beyond_potential_reach_is_not_adequate():
    # 10 m spacing: midpoint 5 m > 2.476 m. Decay factor exp(-5/422.2) = 0.988 passes
    # the 70 % screen, but E(5 m) = -0.630 - 0.171 * 0.988 = -0.799 V, above -0.80 V.
    result = _attenuation(-0.801, spacing_m=10.0)
    assert result["potential_decay_factor"] > 0.70
    expected_mid = -0.630 + (-0.801 + 0.630) * math.exp(-5.0 / TARGET_LA)
    assert result["midpoint_potential_V"] == pytest.approx(expected_mid, abs=1e-6)
    assert result["midpoint_potential_V"] > -0.80
    assert result["protection_adequate"] is False


def test_default_anode_potential_screen_governs():
    # Ea = -0.950: x_p = La * ln(0.320 / 0.170) = 422.2 * 0.632523 = 267.05 m > x_s.
    result = _attenuation(-0.950)
    x_p = TARGET_LA * math.log(0.320 / 0.170)
    x_s = -TARGET_LA * math.log(0.70)
    assert result["protection_reach_potential_m"] == pytest.approx(x_p, abs=1e-3)
    assert result["protection_reach_m"] == pytest.approx(x_s, abs=1e-3)
    assert result["protection_reach_governing"] == "decay_screen"
    assert result["protection_adequate"] is True


@pytest.mark.parametrize("anode_potential_V", [-0.80, -0.75, -0.63, -0.50])
def test_source_not_more_negative_than_design_potential_has_zero_reach(anode_potential_V):
    result = _attenuation(anode_potential_V)
    assert result["protection_reach_m"] == 0.0
    assert result["protection_reach_potential_m"] == 0.0
    assert result["protection_adequate"] is False


def test_configured_design_potential_is_used():
    # Ep = -0.90 V (e.g. high-strength steel limit chosen by the user):
    # x_p = La * ln(0.320 / 0.270) = 422.2 * 0.169899 = 71.73 m.
    result = _attenuation(-0.950, protection={"min_potential_V": -0.90})
    assert result["design_protective_potential_V"] == pytest.approx(-0.90)
    assert result["protection_reach_m"] == pytest.approx(
        TARGET_LA * math.log(0.320 / 0.270), abs=1e-3
    )
