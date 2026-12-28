"""Plate anchor in two-layer clay: su,mean of DNV-RP-E302 (December 2002) Sec. 3.2.4 (#7320).

Hand values below follow Eq. (3.5) for the profile, Eq. (3.8) for the slice sums
(a1..a6 = 0.216, 0.210, 0.197, 0.175, 0.141, 0.061; b = 8 for z_plate > z1 and
b = 24 for z_plate < z1, pp. 7-8) and Eq. (3.7) for the mean.
"""

import math

import pytest

from digitalmodel.geotechnical.plate_anchors import (
    SLICE_WEIGHTS,
    layered_su_mean,
    plate_anchor_static_resistance,
    plate_anchor_static_resistance_layered,
    two_layer_su,
)

# Soft clay su = 2 + 1.5 z over stiff clay with a 10 kPa step at z1 = 5 m and k2 = 2 kPa/m.
PROFILE = dict(su_seabed_kpa=2.0, su_gradient_upper_kpa_per_m=1.5, layer_boundary_depth_m=5.0,
               su_step_kpa=10.0, su_gradient_lower_kpa_per_m=2.0)


def test_slice_weights_are_the_published_six_and_sum_to_one():
    assert SLICE_WEIGHTS == (0.216, 0.210, 0.197, 0.175, 0.141, 0.061)
    assert math.fsum(SLICE_WEIGHTS) == pytest.approx(1.0, abs=1e-12)


def test_two_layer_profile_follows_eq_3_5():
    # Above z1: 2 + 1.5 * 4 = 8 kPa. Below: 2 + 1.5 * 5 + 10 + 2 * (6 - 5) = 21.5 kPa.
    assert two_layer_su(4.0, **PROFILE) == pytest.approx(8.0, abs=1e-12)
    assert two_layer_su(6.0, **PROFILE) == pytest.approx(21.5, abs=1e-12)


def test_plate_below_boundary_uses_b_8_over_1_5_wf():
    # WF = 2 m, z_plate = 6 m > z1. Zone I centres 6 - 0.25 (2i - 1): 5.75, 5.25 (stiff:
    # 21.0, 20.0) then 4.75, 4.25, 3.75, 3.25 (soft: 9.125, 8.375, 7.625, 6.875).
    # su_I = 0.216*21 + 0.210*20 + 0.197*9.125 + 0.175*8.375 + 0.141*7.625 + 0.061*6.875 = 13.49375.
    # Zone III centres 6.25 .. 8.75: su 22 .. 27; su_III = 23.998. su,mean = 18.745875.
    result = layered_su_mean(plate_depth_m=6.0, plate_width_m=2.0, **PROFILE)
    assert result.b == 8.0
    assert result.zone_extent_m == pytest.approx(3.0, abs=1e-12)
    assert result.su_zone_i_kpa == pytest.approx(13.49375, abs=1e-9)
    assert result.su_zone_iii_kpa == pytest.approx(23.998, abs=1e-9)
    assert result.su_mean_kpa == pytest.approx(18.745875, abs=1e-9)
    assert result.su_at_plate_kpa == pytest.approx(21.5, abs=1e-12)


def test_plate_above_boundary_uses_b_24_over_0_5_wf():
    # WF = 2 m, z_plate = 4.9 m < z1. Zone I centres 4.9 - (2i - 1)/12: su 9.225 .. 7.975,
    # su_I = 8.7255. Zone III: 4.98333 (soft, 9.475) then 5.15 .. 5.81667 (stiff, 19.8 ..
    # 21.13333), su_III = 17.9744667. su,mean = 13.3499833.
    result = layered_su_mean(plate_depth_m=4.9, plate_width_m=2.0, **PROFILE)
    assert result.b == 24.0
    assert result.zone_extent_m == pytest.approx(1.0, abs=1e-12)
    assert result.su_zone_i_kpa == pytest.approx(8.7255, abs=1e-9)
    assert result.su_zone_iii_kpa == pytest.approx(17.97446667, abs=1e-7)
    assert result.su_mean_kpa == pytest.approx(13.34998333, abs=1e-7)


def test_deep_in_stiff_layer_mean_equals_su_at_plate():
    # Sec. 3.2.4: more than 1.5 WF into a linear stiff layer, su,mean = su(z_plate).
    result = layered_su_mean(plate_depth_m=12.0, plate_width_m=2.0, **PROFILE)
    assert result.su_mean_kpa == pytest.approx(two_layer_su(12.0, **PROFILE), abs=1e-9)


def test_layered_resistance_matches_eq_3_2_with_su_mean():
    # Rs = Nc sc eta su,mean A; z/WF = 3 (shallow): Nc = 5.14 (1 + 0.987 atan 3);
    # sc = 1 + 0.2 * 2/4 = 1.1; eta = 0.75; A = 2 * 4 = 8 m2; su,mean = 18.745875 kPa.
    nc = 5.14 * (1 + 0.987 * math.atan(3.0))
    expected = nc * 1.1 * 0.75 * 18.745875 * 8.0
    result = plate_anchor_static_resistance_layered(
        plate_width_m=2.0, plate_length_m=4.0, plate_depth_m=6.0, **PROFILE)
    assert result.static_resistance_kn == pytest.approx(expected, rel=1e-12)
    assert result.su_at_plate_kpa == pytest.approx(18.745875, abs=1e-9)
    assert "Eq. (3.7)" in result.locator and "Eq. (3.8)" in result.locator


def test_layered_with_one_linear_layer_matches_single_layer_function():
    single = plate_anchor_static_resistance(
        plate_width_m=3.0, plate_length_m=6.0, plate_depth_m=20.0,
        su_seabed_kpa=2.0, su_gradient_kpa_per_m=1.5)
    layered = plate_anchor_static_resistance_layered(
        plate_width_m=3.0, plate_length_m=6.0, plate_depth_m=20.0, su_seabed_kpa=2.0,
        su_gradient_upper_kpa_per_m=1.5, layer_boundary_depth_m=5.0, su_step_kpa=0.0,
        su_gradient_lower_kpa_per_m=1.5)
    assert layered.static_resistance_kn == pytest.approx(single.static_resistance_kn, rel=1e-12)


def test_zone_above_seabed_is_not_established():
    # Above z1, b = 24: Zone I spans 0.5 WF = 1 m, so a plate at 0.5 m reaches 0.5 m above.
    with pytest.raises(ValueError, match="not established"):
        layered_su_mean(plate_depth_m=0.5, plate_width_m=2.0, **PROFILE)
    # A plate exactly 0.5 WF deep is accepted (Zone I ends at the seabed).
    assert layered_su_mean(plate_depth_m=1.0, plate_width_m=2.0, **PROFILE).b == 24.0


def test_plate_on_the_boundary_is_not_established():
    with pytest.raises(ValueError, match="not established"):
        layered_su_mean(plate_depth_m=5.0, plate_width_m=2.0, **PROFILE)


@pytest.mark.parametrize("bad", [dict(plate_width_m=0.0), dict(plate_depth_m=float("nan")),
                                 dict(su_step_kpa=True), dict(layer_boundary_depth_m=-1.0)])
def test_invalid_inputs_are_refused(bad):
    kwargs = dict(plate_depth_m=6.0, plate_width_m=2.0, **PROFILE)
    kwargs.update(bad)
    with pytest.raises((ValueError, TypeError)):
        layered_su_mean(**kwargs)


def test_decimal_slice_on_boundary_uses_lower_layer():
    # 4.1 - 1.6/8 = 3.9 m. Only the first upper slice has the lower strength.
    args = dict(plate_depth_m=4.1, plate_width_m=1.6, layer_boundary_depth_m=3.9,
                su_seabed_kpa=20, su_step_kpa=-10, su_gradient_upper_kpa_per_m=0,
                su_gradient_lower_kpa_per_m=0)
    mean = layered_su_mean(**args)
    assert mean.su_zone_i_kpa == pytest.approx(20 - 0.216 * 10)
    assert mean.su_mean_kpa == pytest.approx(13.92)
    result = plate_anchor_static_resistance_layered(plate_length_m=4, **args)
    assert result.static_resistance_kn == pytest.approx(809.748, abs=0.001)


def test_negative_strength_between_slices_invalidates_profile():
    # At the boundary su = 2 + 1.5 * 5 - 10 = -0.5 kPa, at the plate -0.3.
    profile = dict(PROFILE, su_step_kpa=-10)
    plate = dict(profile, plate_depth_m=5.1, plate_width_m=2)
    with pytest.raises(ValueError, match="su_step_kpa"):
        plate_anchor_static_resistance_layered(plate_length_m=4, **plate)
    with pytest.raises(ValueError, match="su_step_kpa"):
        layered_su_mean(**plate)
    with pytest.raises(ValueError, match="su_step_kpa"):
        two_layer_su(5.1, **profile)


@pytest.mark.parametrize("layered", [False, True])
def test_plate_area_cannot_exceed_rectangle(layered):
    geometry = dict(plate_width_m=2, plate_length_m=3, plate_depth_m=10, su_seabed_kpa=20)
    if layered:
        resistance = plate_anchor_static_resistance_layered
        geometry.update(su_gradient_upper_kpa_per_m=0, su_gradient_lower_kpa_per_m=0,
                        layer_boundary_depth_m=5, su_step_kpa=0)
    else:
        resistance = plate_anchor_static_resistance
        geometry.update(su_gradient_kpa_per_m=0)
    # Eq. (3.2), full area, Nc = 12 and sc = 1 + 0.2 * 2/3.
    assert resistance(**geometry, plate_area_m2=6).static_resistance_kn == pytest.approx(1224)
    with pytest.raises(ValueError, match="plate_area_m2"):
        resistance(**geometry, plate_area_m2=12)
