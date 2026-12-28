"""Synthetic pile checks against hand calculations and independent equilibrium."""
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pipe_soil_inputs import TracedValue
from digitalmodel.geotechnical import (
    pile_axial_cases as cases,
    pile_axial_soil as soil,
    pile_capacity as capacity,
    pile_drivability as drive,
    pile_group,
    pile_load_displacement as settlement,
    pile_load_transfer as transfer,
    piles,
)


def _cases(thicknesses):
    layers = [dict(type="clay", thickness_m=h, submerged_unit_weight_kn_m3=9,
                   su_top_kpa=20 if i < 5 else 100, su_gradient_kpa_per_m=0)
              for i, h in enumerate(thicknesses)]
    profile = dict(type="layered", name="clay", basis="test", status="synthetic", layers=layers)
    return cases.expand_cases(water_depths_m=[100], diameters_m=[.5, 1], penetrations_m=[10],
                              soil_profiles=[profile], tip_condition="closed")


def test_tip_at_float32_interface():
    case = _cases(np.array([1.7, 1.2, 2.8, 3.1, 1.2, 5], dtype=np.float32))[1]
    result = cases.evaluate_case(case)
    assert result["end_bearing_kn"] == pytest.approx(9 * 20 * math.pi / 4)
    assert result["total_capacity_kn"] == pytest.approx(592.98, abs=.01)


def test_float32_rounding_shortfall_at_clay_toe():
    thicknesses = np.array([1, 1, 1, 1.8, 5.2, 5], dtype=np.float32)
    case = _cases(thicknesses)[1]
    result = cases.evaluate_case(case)
    # Ten equal slices per layer. Sum pi h Su min(1, 0.5 (9 z / Su)^n)
    # at their midpoints, with n = 1/4 above z = 20/9 m and 1/2 below.
    shaft = 451.555499756
    toe = 9 * 20 * math.pi / 4
    assert result["end_bearing_kn"] == pytest.approx(toe)
    assert result["skin_friction_kn"] == pytest.approx(shaft, abs=1e-5)
    assert result["total_capacity_kn"] == pytest.approx(shaft + toe, abs=1e-5)

    # One float32 step shorter lies outside the sum of half-step errors.
    thicknesses[4] = np.nextafter(thicknesses[4], np.float32(0))
    deeper = cases.evaluate_case(_cases(thicknesses)[1])
    assert deeper["end_bearing_kn"] == pytest.approx(9 * 100 * math.pi / 4)


def test_cases_own_their_layers():
    first, second = _cases([10])
    first["soil"]["layers"][0]["su_top_kpa"] = 100
    assert cases.evaluate_case(second)["total_capacity_kn"] == pytest.approx(594.08, abs=.01)


def test_half_precision_thickness():
    # Alpha capped at unity. Midpoint integration of 2z gives L squared.
    layers = [(np.float16(1 / 32), 2 * z, 8 * z) for z in ((i + .5) / 32 for i in range(1000))]
    result = capacity.alpha_method_capacity_multilayer(1, layers, tip_condition="closed")
    assert result.total_capacity_kn == pytest.approx(math.pi * ((1000 / 32)**2 + 9 * 62.46875 / 4))


def test_integer_tip_pressure():
    one = capacity.alpha_method_capacity(1, 20, np.int8(60), 100, 9, tip_condition="closed")
    many = capacity.alpha_method_capacity_multilayer(
        1, [(20, np.int8(60), 100)], 9, tip_condition="closed")
    for result in (one, many):
        assert result.end_bearing_kn == pytest.approx(540 * math.pi / 4)
        assert result.total_capacity_kn == pytest.approx(2857.58, abs=.01)


@pytest.mark.parametrize("length,nc", [(True, 9), ("20", 9), (20, True)])
def test_real_dimensions_and_factors(length, nc):
    with pytest.raises(ValueError):
        capacity.alpha_method_capacity(1, length, 50, 100, nc, tip_condition="closed")
    with pytest.raises(ValueError):
        capacity.alpha_method_capacity_multilayer(1, [(length, 50, 100)], nc, tip_condition="closed")


@pytest.mark.parametrize("su,gradient", [(-3830, 1571), (3830, math.nan), (3830, -1)])
def test_invalid_strength_rows(su, gradient):
    def row(value, unit):
        return TracedValue(value, unit, "test", "row", "test", "test", "0-1", "test")

    profile = soil.PileAxialSoilProfile("test", "synthetic", {
        "su_mudline_pa": row(su, "Pa"), "su_gradient_pa_per_m": row(gradient, "Pa/m")})
    with pytest.raises(soil.PileAxialSoilError, match="su_"):
        soil.pile_axial_soil_profile("test", submerged_unit_weight_kn_m3=6,
                                    submerged_unit_weight_source="test", soils={"test": profile})


def test_documented_alpha_cap():
    # JacketSE Eq. 2.4.
    result = capacity.alpha_method_capacity(1, 20, 16, 100, tip_condition="closed")
    assert result.alpha == 1
    assert result.total_capacity_kn == pytest.approx(1118.41, abs=.01)
    assert "alpha <= 1" in capacity.alpha_method_capacity.__doc__


def test_sand_rising_branch():
    # OPILE t-z normalisation, z_peak = 0.01 D.
    curve = transfer.tz_curve("sand", 1, 100)
    assert transfer.mobilised(curve, .0016) == pytest.approx(30)
    assert transfer.mobilised(curve, .02) == 100


@pytest.mark.parametrize("mass,energy", [(1000, np.uint16(40000)), (np.float32(1000), 40000)])
def test_impact_energy(mass, energy):
    result = drive.simulate(drive.uniform_pile(10, .05, 2e11, 7850, 2),
                            hammer=drive.Hammer(mass, energy, 1e8),
                            time_step_s=1e-5, duration_s=.002)
    assert result.initial_energy_j == pytest.approx(40000)
    assert result.hammer_velocity_m_s[0] == pytest.approx(math.sqrt(80))
    assert max(result.max_compressive_stress_pa) == pytest.approx(25.473e6, abs=1000)


def test_first_crossing_before_softening():
    segment = dict(thickness_m=2, perimeter_m=3, tz_kpa=transfer.tz_curve("clay", 1, 100, .7))
    trace = settlement.load_displacement_curve([segment], transfer.qz_curve(1, 600),
                                                1e7, [.005, .02, .1])
    answer = settlement.head_displacement_at_load(trace, 840)
    # Tip 252.613 kN + shaft 540 + 30(9.57957 - 8) kN at the first crossing.
    assert answer["head_displacement_m"] == pytest.approx(.0096342, abs=1e-7)
    assert answer["tip_kn"] == pytest.approx(252.613, abs=.001)
    # Both sampled endpoints can fall below the load.
    short = settlement.load_displacement_curve([segment], transfer.qz_curve(1, 600),
                                                1e7, [.005, .02])
    assert short["peak_head_load_kn"] < 840
    assert settlement.head_displacement_at_load(short, 840)["head_displacement_m"] == pytest.approx(
        .0096342, abs=1e-7)


def test_block_efficiency():
    result = pile_group.pile_group_capacity(10, 10, .75, .3, 200, "clay", embedded_length_m=10,
                                            su_shaft_kpa=20, su_base_kpa=20, cap_in_contact=True)
    # FHWA GEC 12, Eq. 7-35
    assert result.efficiency == pytest.approx(13296.3 / 20000)
    assert result.spacing_factor == 1


@pytest.mark.parametrize("curve", [[], [(0, 0), (.01, 1000), (.005, 500)],
                                   [(0, 0), (1, math.nan)], [(0, 1)], [(1, 0)],
                                   [(0, 0), (1, -1)], [(0, 0), (True, 2)], [(0,)]])
def test_invalid_spring(curve):
    with pytest.raises(ValueError, match="curve"):
        transfer.mobilised(curve, .01)


def test_terminal_clay_is_residual():
    curve = transfer.tz_curve("clay", 1, 100, .7)
    assert transfer.mobilised(curve, .02) == 70
    assert "peak shaft" in transfer.__doc__ and "residual shaft" in transfer.__doc__


def test_dense_sand_float16():
    layers = [dict(type="sand", thickness_m=np.float16(1), sigma_v_kpa=10 * i,
                   relative_density="very dense") for i in range(1, 51)]
    result = piles.axial_capacity(2, 50, layers, tip_condition="plugged")
    # API RP 2GEO Table 1, beta = .56 and f_lim = 115 kPa.
    assert math.isfinite(result.total_capacity_kn)
    assert result.total_capacity_kn == pytest.approx(math.pi * (2 * (5.6 * 210 + 30 * 115) + 12000))


def test_boolean_diameter():
    with pytest.raises(ValueError, match="pile_diameter_m"):
        piles.validate_pile_inputs(pile_diameter_m=True)


@pytest.mark.parametrize("function", [piles.skin_friction_sand, piles.end_bearing_sand])
def test_missing_sand_data(function):
    with pytest.raises(ValueError, match="parameters"):
        function(100, None)


def test_incomplete_layer_parameters():
    with pytest.raises(ValueError, match="sand_parameters"):
        piles.axial_capacity(1, 20, [dict(type="sand", thickness_m=20, sigma_v_kpa=100,
                                         sand_parameters={})], tip_condition="closed")


def test_missing_profile():
    with pytest.raises(ValueError, match="layers"):
        piles.axial_capacity(1, 20, math.nan, tip_condition="closed")
