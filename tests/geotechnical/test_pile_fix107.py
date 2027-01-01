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


def test_float32_penetration_and_layer_rounding():
    layers = [dict(type="clay", thickness_m=h, submerged_unit_weight_kn_m3=9,
                   su_top_kpa=su, su_gradient_kpa_per_m=0)
              for h, su in zip(np.array([2.4, 7.7, 5], dtype=np.float32), [20, 20, 100])]
    profile = dict(type="layered", name="clay", basis="test", status="synthetic", layers=layers)
    tip = np.float32(10.1)
    for depths in (np.array([tip]), [tip]):
        case, = cases.expand_cases(water_depths_m=[100], diameters_m=[np.int32(1)],
                                   penetrations_m=depths, soil_profiles=[profile],
                                   tip_condition="closed")
        result = cases.evaluate_case(case)
        # Ten midpoints per clay layer, stopping at the stored penetration.
        # A spurious slice in the strong clay also changes shaft resistance.
        toe = 9 * 20 * math.pi / 4
        assert result["end_bearing_kn"] == pytest.approx(toe)
        assert result["skin_friction_kn"] == pytest.approx(458.21849343, abs=1e-7)
        assert result["total_capacity_kn"] == pytest.approx(458.21849343 + toe, abs=1e-7)

    # The same stored value supplied in double precision has no float32
    # uncertainty. The next float32 penetration also clears the interface.
    for depth in (float(tip), np.nextafter(tip, np.float32(11))):
        case, = cases.expand_cases(water_depths_m=[100], diameters_m=[1],
                                   penetrations_m=[depth], soil_profiles=[profile],
                                   tip_condition="closed")
        assert cases.evaluate_case(case)["end_bearing_kn"] == pytest.approx(9 * 100 * math.pi / 4)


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
    # The multilayer entry point follows common.validate (#8754): TypeError for a
    # wrong type, ValueError for a value outside its domain.
    with pytest.raises((TypeError, ValueError)):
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
    # API RP 2A-WSD 21st ed. Fig. 6.7.2-1 (the older linear curve, not the
    # nonlinear API RP 2GEO 2011 sand curve): sand t rises linearly to tmax at
    # z = 0.1 in = 2.54 mm, whatever the diameter, then stays at tmax.
    # The combined PR keeps this curve; #9131 had moved the peak to 0.01 D.
    assert "2A-WSD" in transfer.SAND_TZ_SOURCE and "not" in transfer.SAND_TZ_SOURCE
    assert "not RP 2GEO" in transfer.SOURCE
    curve = transfer.tz_curve("sand", 1, 100)
    assert transfer.mobilised(curve, .00127) == pytest.approx(50)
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
    # The full shaft is on t = 50 + 5000 z. Invert the linear bar solution
    # with Q = 150 + 150 (z_tip - .002)/.011 to find the first crossing.
    assert answer["head_displacement_m"] == pytest.approx(.009640901671, abs=1e-11)
    assert answer["tip_kn"] == pytest.approx(252.704806270, abs=1e-6)
    # Both sampled endpoints can fall below the load.
    short = settlement.load_displacement_curve([segment], transfer.qz_curve(1, 600),
                                                1e7, [.005, .02])
    assert short["peak_head_load_kn"] < 840
    assert settlement.head_displacement_at_load(short, 840)["head_displacement_m"] == pytest.approx(
        .009640901671, abs=1e-11)


@pytest.mark.parametrize("load,tip_mm,head_mm,toe_kn", [
    (np.int32(731), 2.374339914, 5.634757892, 134.546891657),
    (731.468664795, 2.398805853, 5.667619799, 135.195609742),
    (np.int32(734), 2.583260637, 5.909703808, 140.086456290),
])
@pytest.mark.parametrize("n_clay,n_sand", [(1, 1), (2, 3), (4, 6), (8, 12), (80, 120)])
def test_first_crossing_inside_mixed_soil_interval(load, tip_mm, head_mm, toe_kn, n_clay, n_sand):
    # Independent DOP853 integration of z' = F/EA, F' = p t(z) through
    # 3 m of sand and 4 m of clay, solving for toe motion below the first
    # maximum. Midpoint clay on a 2 m mesh missed the 734 kN crossing.
    p = .3 * math.pi
    clay = dict(thickness_m=4 / n_clay, perimeter_m=p, tz_kpa=transfer.tz_curve("clay", .3, 100, .7))
    # The DOP853 reference used a six-point spring peaking at 0.01 D = 3 mm; it is
    # given explicitly so the solver check does not depend on the sand t-z law.
    sand = dict(thickness_m=3 / n_sand, perimeter_m=p, tz_kpa=[(0, 0), (.00048, 30), (.00093, 50), (.00171, 75), (.0024, 90), (.003, 100)])
    segments = [clay] * n_clay + [sand] * n_sand
    tip = transfer.qz_curve(.3, 350)
    trace = settlement.load_displacement_curve(segments, tip, 950000)
    samples = [point["tip_displacement_m"] for point in trace["points"]]
    refined = settlement.load_displacement_curve(segments, tip, 950000, sorted(samples + [.0027]))
    for curve in (trace, refined):
        answer = settlement.head_displacement_at_load(curve, load)
        assert answer["status"] == "established"
        assert answer["head_displacement_m"] * 1000 == pytest.approx(head_mm, abs=1e-7)
        assert answer["tip_displacement_m"] * 1000 == pytest.approx(tip_mm, abs=1e-7)
        assert answer["tip_kn"] == pytest.approx(toe_kn, abs=1e-6)
        assert answer["shaft_kn"] == pytest.approx(load - toe_kn, abs=1e-6)


def test_falling_spring_reaches_residual_inside_element():
    # From rest at peak, z = .002 - .001 cos(x), F = sin(x). The spring
    # reaches .5 kPa after pi/3 m, leaving half a metre at constant friction.
    segment = dict(thickness_m=math.pi / 3 + .5, perimeter_m=np.int32(1),
                   tz_kpa=[(0, 0), (.001, 1), (.0015, .5), (.003, .5)])
    trace = settlement.load_displacement_curve([segment], [(0, 0), (.01, 0)], 1000, [.001])
    point, = trace["points"]
    force = math.sqrt(3) / 2
    assert point["head_load_kn"] == pytest.approx(force + .25, abs=1e-12)
    assert point["head_displacement_m"] == pytest.approx(.0015 + (force + .125) * .5 / 1000, abs=1e-14)


@pytest.mark.parametrize("count", [1, 60])
def test_compressible_clay_at_small_toe_motion(count):
    # DOP853 integration over 60 m of uniform clay, starting at
    # z_tip = 3.021450127e-9 m with Q = 87.5 z_tip / .0006.
    segment = dict(thickness_m=60 / count, perimeter_m=.3 * math.pi,
                   tz_kpa=transfer.tz_curve("clay", .3, 80, .7))
    trace = settlement.load_displacement_curve([segment] * count, transfer.qz_curve(.3, 350), 950000)
    answer = settlement.head_displacement_at_load(trace, np.int32(300))
    assert answer["status"] == "established"
    assert answer["tip_displacement_m"] == pytest.approx(3.021450127e-9, abs=1e-17)
    assert answer["head_displacement_m"] == pytest.approx(.001556631552, abs=1e-12)


def test_mixed_pile_with_long_bilinear_element():
    p = .3 * math.pi
    segments = [
        dict(thickness_m=2, perimeter_m=p, tz_kpa=transfer.tz_curve("clay", .3, 50, .7)),
        dict(thickness_m=10, perimeter_m=p, tz_kpa=[(0, 0), (.00254, 115)]),
    ]
    trace = settlement.load_displacement_curve(segments, transfer.qz_curve(.3, 350), 950000)
    answer = settlement.head_displacement_at_load(trace, np.int32(1400))
    # Both terminal shaft tractions apply. Invert the 50%-75% toe branch
    # and add the elastic shortening from each segment's mean force.
    upper, lower = p * 2 * 35, p * 10 * 115
    toe = 1400 - upper - lower
    tip = .3 * (.013 + (.042 - .013) * (toe / 350 - .5) / .25)
    shortening = (10 * (toe + lower / 2) + 2 * (1400 - upper / 2)) / 950000
    assert answer["status"] == "established"
    assert answer["tip_kn"] == pytest.approx(toe)
    assert answer["head_displacement_m"] == pytest.approx(tip + shortening, abs=1e-11)


@pytest.mark.parametrize("lower,knot,load,tip_mm,head_mm,above_peak", [
    ([(0, 0), (.00254, 115)], .005581510408873036, 1874.97, 1.210536795, 7.841209731, 1875),
    ([(0, 0), (.00048, 30), (.00093, 50), (.00171, 75), (.0024, 90), (.003, 100)], .008765017988016018, 2049.699,
     2.783778065, 10.869291588, 2050),
])
def test_softening_peak_above_partially_yielded_sand(lower, knot, load, tip_mm, head_mm, above_peak):
    # Independent DOP853 integration through both soils gives peaks of
    # 1874.970067 and 2049.699875 kN between the two toe samples. A
    # midpoint spring incorrectly puts the entire upper layer at peak.
    p = .3 * math.pi
    segments = [
        dict(thickness_m=2, perimeter_m=p, tz_kpa=[(0, 0), (knot, 650), (2 * knot, 0)]),
        dict(thickness_m=10, perimeter_m=p, tz_kpa=lower),
    ]
    trace = settlement.load_displacement_curve(segments, [(0, 0), (.03, 0)], 950000, [.0001, .03])
    assert trace["peak_head_load_kn"] < load
    answer = settlement.head_displacement_at_load(trace, load)
    assert answer["status"] == "established"
    assert answer["tip_displacement_m"] * 1000 == pytest.approx(tip_mm, abs=1e-7)
    assert answer["head_displacement_m"] * 1000 == pytest.approx(head_mm, abs=1e-7)
    assert settlement.head_displacement_at_load(trace, above_peak)["status"] == "not established"


def test_refuse_invalid_values_when_reusing_a_trace():
    segment = dict(thickness_m=2, perimeter_m=3, tz_kpa=transfer.tz_curve("clay", 1, 100, .7))
    trace = settlement.load_displacement_curve([segment], transfer.qz_curve(1, 600), 1e7)
    for bad in (math.nan, True, np.bool_(True), np.ma.masked, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1 + 0j, "bad"):
        model = {**trace["model"], "free_length_m": bad}
        with pytest.raises((ValueError, TypeError), match="free_length_m"):
            settlement.head_displacement_at_load({**trace, "model": model}, 840)
    for key in ("tip_qz_kn", "tz_kpa"):
        model = {**trace["model"], "segments": [segment.copy()]}
        table = model if key == "tip_qz_kn" else model["segments"][0]
        table[key] = np.ma.array(table[key], mask=False)
        table[key][:, 1] = np.ma.masked
        with pytest.raises((ValueError, TypeError), match=key):
            settlement.head_displacement_at_load({**trace, "model": model}, 840)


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
    assert "residual shaft" in transfer.__doc__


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
