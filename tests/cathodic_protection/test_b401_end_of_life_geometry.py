"""End-of-life anode geometry per DNV-RP-B401 (2010, amended 2011) 7.9.2-7.9.6.

Clause text read from the October 2010 edition (amended April 2011), printed
pages 22-23. The 2017 and 2021 clause numbering was not checked.

- 7.9.3 remaining net mass ``m_f = m_a (1 - u)`` (Eq. 8); final volume from
  ``m_f``, the alloy density and the insert volume (neglected when unknown).
- 7.9.4 long and short slender stand-off: 10 % length reduction, cylinder,
  radius from the reduced length and the final volume.
- 7.9.5 long flush-mounted: semi-cylinder, length as 7.9.4, radius = width/2.
- 7.9.6 short flush-mounted, bracelet and other flush shapes: final exposed
  area = initial area facing the surface to be protected.

Hand calculations use alloy density 2750 kg/m3, seawater resistivity
0.30 ohm m and driving voltage 0.25 V. Every expected value below is written
out from the clause and Table 10-7, not copied from program output.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.cathodic_protection.anode_sizing import (
    FINAL_LENGTH_FRACTION,
    AnodeSizingInput,
    AnodeType,
    design_cp_system,
    final_anode_geometry,
)
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.marine_structure_cp import standoff_anode_design_loop
from digitalmodel.cathodic_protection.report_verification import _model_outputs

RHO = 0.30
DENSITY = 2750.0


def _design(**overrides):
    base = dict(
        surface_area_m2=100.0, coating_breakdown_factor=1.0, current_density_mA_m2=100.0,
        design_life_years=20.0, resistivity_ohm_m=RHO, anode_density_kg_m3=DENSITY,
    )
    base.update(overrides)
    return design_cp_system(AnodeSizingInput(**base), edition="2010")


# ---------------------------------------------------------------------------
# Independent implementation for cross-checks (plain math, no package code).
# ---------------------------------------------------------------------------

def _independent_long_standoff_final(mass, length, u, rho=RHO, density=DENSITY):
    volume = (1.0 - u) * mass / density
    final_length = 0.9 * length
    radius = math.sqrt(volume / (math.pi * final_length))
    assert final_length >= 4.0 * radius
    return rho / (2.0 * math.pi * final_length) * (math.log(4.0 * final_length / radius) - 1.0)


def _independent_old_full_length_final(mass, length, u, rho=RHO, density=DENSITY):
    radius = math.sqrt((1.0 - u) * mass / (density * math.pi * length))
    return rho / (2.0 * math.pi * length) * (math.log(4.0 * length / radius) - 1.0)


# ---------------------------------------------------------------------------
# Hand-calculated cases, one per clause row.
# ---------------------------------------------------------------------------

def test_long_slender_standoff_hand_calculation():
    """7.9.4, long slender stand-off.

    m_a = 200 kg, L = 2.0 m, u = 0.90.
    m_f = 200 x (1 - 0.90) = 20 kg; V_f = 20 / 2750 = 0.0072727 m3.
    L_f = 0.9 x 2.0 = 1.8 m.
    r_f = sqrt(0.0072727 / (pi x 1.8)) = sqrt(0.0012861) = 0.035862 m.
    L_f / r_f = 50.19 >= 4, long slender formula.
    R_f = 0.30 / (2 pi 1.8) x (ln(7.2 / 0.035862) - 1)
        = 0.026526 x (5.302151 - 1) = 0.114118 ohm.
    """
    geometry = final_anode_geometry(AnodeType.STAND_OFF, 2.0, 0.1076, 200.0, 0.90, DENSITY)
    assert geometry.length_m == pytest.approx(1.8, rel=1e-12)
    assert geometry.radius_m == pytest.approx(0.035862, abs=5e-7)
    assert geometry.warning is None
    result = _design(anode_type=AnodeType.STAND_OFF, anode_length_m=2.0, anode_radius_m=0.1076,
                     anode_net_mass_kg=200.0, utilization_factor=0.90)
    assert result.final_anode_resistance_ohm == pytest.approx(0.114118, abs=1e-6)
    assert "7.9.4" in result.final_geometry_basis
    assert result.final_geometry_warning is None


def test_short_slender_standoff_hand_calculation():
    """7.9.4, short slender stand-off.

    m_a = 100 kg, L = 0.20 m, u = 0.80.
    m_f = 100 x 0.20 = 20 kg; V_f = 20 / 2750 = 0.0072727 m3.
    L_f = 0.9 x 0.20 = 0.18 m.
    r_f = sqrt(0.0072727 / (pi x 0.18)) = sqrt(0.012861) = 0.113406 m.
    L_f / r_f = 1.587 < 4, short slender formula:
    a = r_f / (2 L_f) = 0.315018; s = sqrt(1 + a^2) = 1.048445.
    ln(2 L_f / r_f x (1 + s)) = ln(3.174424 x 2.048445) = ln(6.502633) = 1.872207.
    R_f = 0.30 / (2 pi 0.18) x (1.872207 + 0.315018 - 1.048445)
        = 0.265258 x 1.138780 = 0.302071 ohm.
    The earlier full-length rule gave r = 0.107587 m at L = 0.20 m and
    R_f = 0.300171 ohm (lower).
    """
    result = _design(anode_type=AnodeType.STAND_OFF, anode_length_m=0.20, anode_radius_m=0.25,
                     anode_net_mass_kg=100.0, utilization_factor=0.80)
    assert result.final_anode_resistance_ohm == pytest.approx(0.302071, abs=1e-6)
    assert result.final_geometry_warning is None


def test_standoff_radius_that_cannot_hold_the_mass_is_flagged():
    """200 kg declared in a 1.0 m x 0.05 m cylinder (pi 0.05^2 1.0 2750 = 21.6 kg).

    The final radius still follows 7.9.3 from the remaining mass:
    V_f = 0.15 x 200 / 2750 = 0.0109091 m3, L_f = 0.9 m,
    r_f = sqrt(0.0109091 / (pi 0.9)) = 0.062115 m (above the declared 0.05 m).
    """
    with pytest.warns(UserWarning, match="inconsistent"):
        geometry = final_anode_geometry(AnodeType.STAND_OFF, 1.0, 0.05, 200.0, 0.85, DENSITY)
    assert geometry.radius_m == pytest.approx(0.062115, abs=5e-7)
    assert "inconsistent" in geometry.warning


def test_long_flush_semi_cylinder_hand_calculation():
    """7.9.5, long flush-mounted, semi-cylinder.

    L = 1.2 m, W = 0.15 m, T = 0.06 m (L >= 4W and L >= 4T: long flush),
    m_a = 25 kg, u = 0.85.
    m_f = 25 x 0.15 = 3.75 kg; V_f = 3.75 / 2750 = 0.00136364 m3.
    L_f = 0.9 x 1.2 = 1.08 m.
    Semi-cylinder V = pi r^2 L / 2, so r_f = sqrt(2 x 0.00136364 / (pi x 1.08))
        = sqrt(0.00080381) = 0.028352 m; W_f = 2 r_f = 0.056703 m.
    Long flush R = rho / (2S), S = (L_f + W_f) / 2:
    R_f = 0.30 / (1.08 + 0.056703) = 0.30 / 1.136703 = 0.263921 ohm.
    """
    result = _design(anode_type=AnodeType.FLUSH_MOUNT, anode_length_m=1.2, anode_radius_m=0.075,
                     anode_width_m=0.15, anode_thickness_m=0.06, anode_net_mass_kg=25.0,
                     utilization_factor=0.85)
    assert result.final_anode_resistance_ohm == pytest.approx(0.263921, abs=1e-6)
    assert "7.9.5" in result.final_geometry_basis


def test_short_flush_keeps_initial_footprint_hand_calculation():
    """7.9.6, short flush-mounted: final area = initial area facing the surface.

    L = 0.5 m, W = 0.20 m, T = 0.05 m (L < 4W: short flush), m_a = 10 kg, u = 0.80.
    A_f = L x W = 0.5 x 0.20 = 0.10 m2.
    R_f = 0.315 x 0.30 / sqrt(0.10) = 0.0945 / 0.316228 = 0.298835 ohm.
    The earlier rule turned the remaining 2 kg into a 0.5 m cylinder,
    r = 0.021517 m, classed it as long flush and gave
    R_f = 0.30 / (0.5 + 0.043035) = 0.552451 ohm; that is not a 7.9.6 shape.
    """
    result = _design(anode_type=AnodeType.FLUSH_MOUNT, anode_length_m=0.5, anode_radius_m=0.10,
                     anode_width_m=0.20, anode_thickness_m=0.05, anode_net_mass_kg=10.0,
                     utilization_factor=0.80)
    assert result.final_anode_resistance_ohm == pytest.approx(0.298835, abs=1e-6)
    assert "7.9.6" in result.final_geometry_basis


def test_bracelet_uses_inner_face_area_hand_calculation():
    """7.9.6, bracelet: final area = inner face (facing the pipe).

    L = 0.40 m, outer radius 0.20 m, inner radius 0.17 m, m_a = 38 kg, u = 0.80.
    A_f = 2 pi x 0.17 x 0.40 = 0.427257 m2.
    R_f = 0.315 x 0.30 / sqrt(0.427257) = 0.0945 / 0.653649 = 0.144573 ohm.
    Fresh outer area 2 pi x 0.20 x 0.40 = 0.502655 m2, R = 0.133290 ohm.
    """
    result = _design(anode_type=AnodeType.BRACELET, anode_length_m=0.40, anode_radius_m=0.20,
                     bracelet_inner_radius_m=0.17, anode_net_mass_kg=38.0,
                     utilization_factor=0.80)
    assert result.anode_resistance_ohm == pytest.approx(0.133290, abs=1e-6)
    assert result.final_anode_resistance_ohm == pytest.approx(0.144573, abs=1e-6)
    assert "7.9.6" in result.final_geometry_basis
    assert result.final_geometry_warning is None


def test_bracelet_explicit_final_area_takes_precedence():
    """A supplied final area of 0.30 m2: R_f = 0.0945 / sqrt(0.30) = 0.172533 ohm."""
    result = _design(anode_type=AnodeType.BRACELET, anode_length_m=0.40, anode_radius_m=0.20,
                     bracelet_inner_radius_m=0.17, anode_final_exposed_area_m2=0.30,
                     anode_net_mass_kg=38.0, utilization_factor=0.80)
    assert result.final_anode_resistance_ohm == pytest.approx(0.172533, abs=1e-6)
    assert result.final_geometry_warning is None


def test_bracelet_without_inner_radius_is_flagged():
    """Without the inner radius or a final area the 7.9.6 area is not established.

    The result keeps the earlier remaining-mass cylinder at full length
    (r = sqrt(7.6 / (2750 pi 0.40)) = 0.046896 m, A = 0.117862 m2,
    R_f = 0.0945 / sqrt(0.117862) = 0.275261 ohm) and names it as a
    non-clause estimate.
    """
    with pytest.warns(UserWarning, match="7.9.6"):
        result = _design(anode_type=AnodeType.BRACELET, anode_length_m=0.40,
                         anode_radius_m=0.20, anode_net_mass_kg=38.0, utilization_factor=0.80)
    assert result.final_anode_resistance_ohm == pytest.approx(0.275261, abs=1e-6)
    assert result.final_geometry_warning is not None
    assert "inner" in result.final_geometry_warning


def test_insert_volume_enlarges_final_cylinder():
    """7.9.3 insert volume. Long stand-off above with a 0.001 m3 insert:
    V_f = 0.0072727 + 0.001 = 0.0082727 m3; r_f = sqrt(0.0082727 / (pi 1.8)) = 0.038248 m.
    R_f = 0.026526 x (ln(7.2 / 0.038248) - 1) = 0.026526 x 4.237735 = 0.112409 ohm.
    """
    result = _design(anode_type=AnodeType.STAND_OFF, anode_length_m=2.0, anode_radius_m=0.1076,
                     anode_net_mass_kg=200.0, utilization_factor=0.90,
                     anode_insert_volume_m3=0.001)
    assert result.final_anode_resistance_ohm == pytest.approx(0.112409, abs=1e-6)


@pytest.mark.parametrize("kind", list(AnodeType))
def test_full_consumption_still_raises(kind):
    with pytest.raises(ValueError, match="utilization"):
        final_anode_geometry(kind, 1.0, 0.1, 100.0, 1.0, DENSITY, width_m=0.2, thickness_m=0.2)


def test_length_reduction_constant_is_ten_percent():
    assert FINAL_LENGTH_FRACTION == 0.9


# ---------------------------------------------------------------------------
# Cross-checks against aceengineer-website issue #302 (independent maths).
# ---------------------------------------------------------------------------

def test_issue_302_reference_final_resistance():
    """Reference anode 200 kg, 2.0 m, u = 0.90, 0.30 ohm m.

    Earlier full-length rule: 0.106479 ohm. Clause 7.9.4: 0.114118 ohm.
    """
    old = _independent_old_full_length_final(200.0, 2.0, 0.90)
    new = _independent_long_standoff_final(200.0, 2.0, 0.90)
    assert old == pytest.approx(0.106479, abs=1e-6)
    assert new == pytest.approx(0.114118, abs=1e-6)
    result = _design(anode_type=AnodeType.STAND_OFF, anode_length_m=2.0, anode_radius_m=0.1076,
                     anode_net_mass_kg=200.0, utilization_factor=0.90)
    assert result.final_anode_resistance_ohm == pytest.approx(new, abs=1e-6)


def test_issue_302_anode_count_57_against_61():
    """Final-governed count, same anode, final demand 132.0 A.

    Old output 0.25 / 0.106479 = 2.347875 A -> ceil(132.0 / 2.347875) = 57.
    7.9.4 output 0.25 / 0.114118 = 2.190713 A -> ceil(132.0 / 2.190713) = 61.
    The issue's own demand is not held in this repository; any final demand
    in (131.481, 133.634] A gives the same 57/61 pair.
    """
    final_demand = 132.0
    old = math.ceil(final_demand / (0.25 / _independent_old_full_length_final(200.0, 2.0, 0.90)))
    new = math.ceil(final_demand / (0.25 / _independent_long_standoff_final(200.0, 2.0, 0.90)))
    assert (old, new) == (57, 61)
    loop = standoff_anode_design_loop(
        total_mass_kg=200.0, initial_current_A=1.0, final_current_A=final_demand,
        anode_net_mass_kg=200.0, anode_length_m=2.0, utilization_factor=0.90,
        seawater_resistivity_ohm_m=RHO,
    )
    assert loop.number_of_anodes_final == 61
    assert loop.number_of_anodes == 61
    assert loop.governing_case == "final"


# ---------------------------------------------------------------------------
# Engine route and report recalculation stay consistent; inputs win.
# ---------------------------------------------------------------------------

def _engine_config(kind="stand_off", **anode):
    return {"inputs": {
        "calculation_type": "DNV_RP_B401_offshore",
        "design_data": {"edition": "2010", "design_life": 1},
        "environment": {"seawater_resistivity_ohm_m": RHO},
        "structure": {"zones": [{"zone": "submerged", "area_m2": 10, "coating_category": "bare"}]},
        "anode": {"type": kind, "length_m": 2.0, "utilization_factor": 0.90,
                  "individual_anode_mass_kg": 200.0, "count": 1, **anode},
    }}


def test_engine_and_report_apply_7_9_4():
    cfg = _engine_config()
    ver = run_cathodic_protection(cfg)["results"]["current_output_verification"]
    assert ver["anode_resistance_final_ohm"] == pytest.approx(0.114118, abs=1e-6)
    assert "7.9.4" in ver["final_geometry_basis"]
    assert _model_outputs(cfg["inputs"], cfg["results"])[1] == pytest.approx(0.25 / 0.114118, rel=1e-5)


def test_engine_user_final_length_takes_precedence():
    """final_length_m = 2.0 m restores the full length: R_f = 0.106479 ohm."""
    cfg = _engine_config(final_length_m=2.0)
    ver = run_cathodic_protection(cfg)["results"]["current_output_verification"]
    assert ver["anode_resistance_final_ohm"] == pytest.approx(0.106479, abs=1e-6)
    assert "supplied" in ver["final_geometry_basis"]


def test_engine_bracelet_inner_radius():
    cfg = _engine_config("bracelet", length_m=0.40, radius_m=0.20, inner_radius_m=0.17,
                         individual_anode_mass_kg=38.0, utilization_factor=0.80)
    ver = run_cathodic_protection(cfg)["results"]["current_output_verification"]
    assert ver["anode_resistance_final_ohm"] == pytest.approx(0.144573, abs=1e-6)
    assert ver["final_geometry_warning"] is None
    assert _model_outputs(cfg["inputs"], cfg["results"])[1] == pytest.approx(0.25 / 0.144573, rel=1e-5)


@pytest.mark.parametrize(("final_radius", "expected"), [(0.04, 0.625), (0.02, 0.681818)])
def test_engine_short_flush_supplied_final_radius_takes_precedence(final_radius, expected):
    """Fresh short flush L/W/T = 0.5/0.2/0.05 m with final length 0.4 m and a supplied
    final radius. The radius sets the final width 2 r, thickness defaulting to the width:
    r = 0.04: W_f = 0.08 m, 0.4 >= 4 x 0.08, long flush R = 0.30 / (0.4 + 0.08) = 0.625 ohm.
    r = 0.02: W_f = 0.04 m, R = 0.30 / (0.4 + 0.04) = 0.681818 ohm.
    """
    cfg = _engine_config("flush_mounted", length_m=0.5, width_m=0.2, thickness_m=0.05,
                         individual_anode_mass_kg=10.0, utilization_factor=0.80,
                         final_length_m=0.4, final_radius_m=final_radius)
    ver = run_cathodic_protection(cfg)["results"]["current_output_verification"]
    assert ver["anode_resistance_final_ohm"] == pytest.approx(expected, abs=1e-6)


def test_engine_accepts_explicit_zero_insert_volume():
    """insert_volume_m3: 0 is the 7.9.3 default (insert neglected): R_f = 0.114118 ohm."""
    ver = run_cathodic_protection(_engine_config(insert_volume_m3=0.0))["results"][
        "current_output_verification"]
    assert ver["anode_resistance_final_ohm"] == pytest.approx(0.114118, abs=1e-6)


@pytest.mark.parametrize("value", [-0.001, float("nan"), True])
def test_engine_rejects_invalid_insert_volume(value):
    with pytest.raises(ValueError, match="insert_volume_m3"):
        run_cathodic_protection(_engine_config(insert_volume_m3=value))
