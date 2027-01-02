"""Ice stringers, Finnish-Swedish Ice Class Rules 2021 section 4.5 (#619)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture.ice_stringers import fsicr_stringer_scantlings

# Ship of the section 4.2 tests: 10 000 t, 8 000 kW, k = 8.944272 (k <= 12).
SHIP = (10_000.0, 8_000.0)


def test_within_ice_belt_bow_ia_worked_example():
    # la = l = 3.0 m -> ca = sqrt(0.6/3.0) = 0.447214; cd = 0.498328;
    # p = 0.498328*1.0*0.447214*5.6 = 1.248011 MPa; h = 0.30 m; p*h = 0.374403 MN/m.
    # Z = 0.9*1.8*0.374403*3.0^2/(13.3*235)*1e6 = 1746.5367 cm3        (4.11)
    # A = sqrt(3)*0.9*1.8*1.2*0.374403*3.0/(2*235)*1e4 = 80.46740 cm2 (4.12)
    r = fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0)
    assert r.location == "within"
    assert r.pressure.ca == pytest.approx(0.447214, rel=1e-6)
    assert r.pressure.pressure_MPa == pytest.approx(1.248011, rel=1e-6)
    assert r.load_per_length_MN_per_m == pytest.approx(0.374403, rel=1e-6)
    assert r.boundary_factor == 13.3
    assert r.outside_factor is None
    assert r.section_modulus_cm3 == pytest.approx(1746.5367, rel=1e-6)
    assert r.shear_area_cm2 == pytest.approx(80.46740, rel=1e-6)


def test_outside_ice_belt_worked_example():
    # hs = 1.0 m, ls = 2.5 m -> 1 - hs/ls = 0.6; f9 = 0.80, f10 = 1.8, f11 = 1.2.
    # Z = 0.80*1.8*0.374403*9/(13.3*235)*1e6*0.6 = 931.4863 cm3        (4.13)
    # A = sqrt(3)*0.80*1.8*1.2*0.374403*3/(2*235)*1e4*0.6 = 42.91595 cm2 (4.14)
    r = fsicr_stringer_scantlings(
        "IA", "bow", *SHIP, 3.0, distance_to_ice_belt_m=1.0, distance_to_adjacent_stringer_m=2.5)
    assert r.location == "outside"
    assert r.outside_factor == pytest.approx(0.6, rel=1e-12)
    assert r.section_modulus_cm3 == pytest.approx(931.4863, rel=1e-6)
    assert r.shear_area_cm2 == pytest.approx(42.91595, rel=1e-6)


def test_ph_floor_0_15_applies():
    # IC midbody, l = 6 m: ca = 0.35 (floor), p = 0.285554*0.5*0.35*5.6 = 0.279843 MPa,
    # p*h = 0.279843*0.22 = 0.061565 < 0.15, so 0.15 MN/m is used.
    # Z = 0.9*1.8*0.15*36/(13.3*235)*1e6 = 2798.912 cm3; A = sqrt(3)*0.9*1.8*1.2*0.15*6/470*1e4 = 64.47651 cm2
    r = fsicr_stringer_scantlings("IC", "midbody", *SHIP, 6.0)
    assert r.pressure.ca == 0.35
    assert r.pressure.pressure_MPa * r.pressure.load_height_m == pytest.approx(0.061565, rel=1e-5)
    assert r.load_per_length_MN_per_m == 0.15
    assert r.section_modulus_cm3 == pytest.approx(2798.912, rel=1e-6)
    assert r.shear_area_cm2 == pytest.approx(64.47651, rel=1e-6)


def test_deck_strip_floor_down_to_0_10():
    # 4.5.3: a very long hatch may be permitted a p*h floor below 0.15, never below 0.10.
    r = fsicr_stringer_scantlings("IC", "midbody", *SHIP, 6.0, min_load_per_length_MN_per_m=0.10)
    assert r.load_per_length_MN_per_m == 0.10
    assert r.section_modulus_cm3 == pytest.approx(2798.912 * 0.10 / 0.15, rel=1e-6)
    # Edges built from decimal steps: 0.05 + 0.05 and 0.1 + 0.05 count as on the limits.
    for floor in (0.05 + 0.05, 0.1 + 0.05, 0.15):
        fsicr_stringer_scantlings("IC", "midbody", *SHIP, 6.0, min_load_per_length_MN_per_m=floor)
    for floor in (0.099, 0.151, 0.0, math.nan, True, None, "0.1"):
        with pytest.raises((TypeError, ValueError)):
            fsicr_stringer_scantlings(
                "IC", "midbody", *SHIP, 6.0, min_load_per_length_MN_per_m=floor)


def test_outside_factor_edge_hs_equal_ls_refused():
    # 1 - hs/ls reaches zero at hs = ls; hs = 0.7 - 0.4 against ls = 0.3 gives
    # hs/ls = 0.9999999999999998, within rounding of the edge.
    for hs, ls in ((2.5, 2.5), (0.7 - 0.4, 0.3), (3.0, 2.5)):
        with pytest.raises(ValueError, match="hs"):
            fsicr_stringer_scantlings(
                "IA", "bow", *SHIP, 3.0, distance_to_ice_belt_m=hs,
                distance_to_adjacent_stringer_m=ls)
    r = fsicr_stringer_scantlings(
        "IA", "bow", *SHIP, 3.0, distance_to_ice_belt_m=0.29, distance_to_adjacent_stringer_m=0.3)
    assert r.outside_factor == pytest.approx(1 / 30, rel=1e-9)


def test_outside_needs_both_distances():
    with pytest.raises(ValueError, match="both"):
        fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0, distance_to_ice_belt_m=1.0)
    with pytest.raises(ValueError, match="both"):
        fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0, distance_to_adjacent_stringer_m=2.5)


def test_boundary_factor_smaller_accepted_larger_refused():
    base = fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0)
    end = fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0, boundary_factor=10.0)
    assert end.section_modulus_cm3 == pytest.approx(base.section_modulus_cm3 * 1.33)
    assert end.shear_area_cm2 == base.shear_area_cm2
    fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0, boundary_factor=13.3)
    with pytest.raises(ValueError, match="13.3"):
        fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0, boundary_factor=13.4)


def test_numpy_integer_inputs():
    r = fsicr_stringer_scantlings(
        "IA", "bow", np.int32(10_000), np.int64(8_000), np.int32(3),
        boundary_factor=np.int64(13), yield_stress_MPa=np.int32(235))
    assert r.section_modulus_cm3 == pytest.approx(1746.5367 * 13.3 / 13, rel=1e-6)
    # m on the 13.3 limit built from decimal steps counts as on it.
    fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0, boundary_factor=13 + 0.1 + 0.1 + 0.1)


BAD = [math.nan, math.inf, -1.0, 0.0, True, np.bool_(True), None, 1 + 2j, "3.0",
       timedelta(1), datetime(2021, 7, 1), np.ma.masked]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("index", range(3))
def test_bad_positional_scalars_refused(bad, index):
    args = [10_000.0, 8_000.0, 3.0]
    args[index] = bad
    with pytest.raises((TypeError, ValueError)):
        fsicr_stringer_scantlings("IA", "bow", *args)


@pytest.mark.parametrize("bad", BAD)
def test_bad_keyword_scalars_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0, yield_stress_MPa=bad)
    if bad is not None:  # None selects the default m = 13.3 and the within-belt case
        with pytest.raises((TypeError, ValueError)):
            fsicr_stringer_scantlings("IA", "bow", *SHIP, 3.0, boundary_factor=bad)
        with pytest.raises((TypeError, ValueError)):
            fsicr_stringer_scantlings(
                "IA", "bow", *SHIP, 3.0, distance_to_ice_belt_m=bad,
                distance_to_adjacent_stringer_m=2.5)
        with pytest.raises((TypeError, ValueError)):
            fsicr_stringer_scantlings(
                "IA", "bow", *SHIP, 3.0, distance_to_ice_belt_m=1.0,
                distance_to_adjacent_stringer_m=bad)


@pytest.mark.parametrize("ice_class, region", [("IA", "aft"), ("II", "bow"), (1, "bow"), ("IA", None)])
def test_bad_class_or_region_refused(ice_class, region):
    with pytest.raises((TypeError, ValueError)):
        fsicr_stringer_scantlings(ice_class, region, *SHIP, 3.0)
