"""Review findings on the pad bearing and rack floor screens (#8061).

Hand checks by statics of a rigid pad and by ACI 318-19 7.3.1.1 scope.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.structural import equipment_support as es
from digitalmodel.structural.equipment_support import (
    PSF_TO_KPA,
    equipment_pad_bearing_check,
    presumptive_soil_values,
    rack_floor_load_screen,
)

FP = 100.0 / 7.0  # 0.7 Fp x 6 m = 60 kN m


def _class5_pad(**kw):
    args = dict(equipment_weight_kn=100.0, pad_dims_m=(3.0, 2.0), soil_class=5,
                lateral_force_kn=FP, lateral_load="seismic", sds=1.0, force_height_m=6.0)
    args.update(kw)
    return equipment_pad_bearing_check(**args)


def test_bearing_envelope_includes_reduced_dead_load_combination():
    # (0.6 - 0.14) 100 = 46 kN, M = 60 kN m, e = 60 / 46 = 1.304 m > L / 6;
    # q_max = 2 P / (3 B (L / 2 - e)) = 78.37 kPa > 1500 psf = 71.82 kPa.
    # (1.0 + 0.14) 100 = 114 kN gives only 39.0 kPa.
    r = _class5_pad()
    b = r["bearing"]
    e = 60.0 / 46.0
    assert b["q_max_kpa"] == pytest.approx(2 * 46.0 / (3 * 2.0 * (1.5 - e)), rel=1e-9)
    assert b["combination"].startswith("ASCE 7-16 2.4.5, reduced D")
    assert b["vertical_kn"] == pytest.approx(46.0)
    assert b["utilisation"] == pytest.approx(b["q_max_kpa"] / (1500.0 * PSF_TO_KPA))
    assert "bearing" in r["failed_checks"]


def test_wind_bearing_envelope_includes_0p6d_0p6w():
    # 0.6 D + 0.6 W: P = 60 kN, M = 0.6 x 50 x 2 = 60 kN m, e = 1.0 m > L / 6;
    # q_max = 2 x 60 / (3 x 2 x 0.5) = 40 kPa; D + 0.6 W: e = 0.6 m, q = 100 / (6 x 0.9) = 37.04 kPa.
    r = equipment_pad_bearing_check(100.0, (3.0, 2.0), soil_allowable_bearing_kpa=150.0,
                                    lateral_force_kn=50.0, lateral_load="wind", force_height_m=2.0)
    assert r["bearing"]["q_max_kpa"] == pytest.approx(40.0, rel=1e-9)
    assert r["bearing"]["combination"].startswith("ASCE 7-16 2.4.1 (7)")


def test_net_uplift_in_stability_combination_fails_bearing():
    # SDS = 5: 0.6 - 0.7 < 0, so the pad is lifted: no soil contact, bearing not resisted.
    r = _class5_pad(sds=5.0, lateral_force_kn=1.0, force_height_m=0.1)
    assert r["bearing"]["q_max_kpa"] is None
    assert r["sliding"]["resistance_kn"] == 0.0
    assert r["passes"] is False


def test_cohesive_sliding_uses_contact_area_of_stability_combination():
    # Contact length 3 (L / 2 - e) = 3 (1.5 - 1.304) = 0.587 m; cohesion 130 psf x 2 m x 0.587 m
    # = 7.31 kN, below half the dead load 23 kN (1806.3.2).
    r = _class5_pad()
    c = 3.0 * (1.5 - 60.0 / 46.0)
    assert r["sliding"]["resistance_kn"] == pytest.approx(130.0 * PSF_TO_KPA * 2.0 * c, rel=1e-9)
    assert r["sliding"]["contact_area_m2"] == pytest.approx(2.0 * c, rel=1e-9)


def test_partition_supporting_slab_needs_computed_deflection():
    # 0.35 m >= l / 20 = 0.30 m, but 7.3.1.1 does not cover slabs supporting partitions.
    base = dict(slab_thickness_m=0.35, concentrated_load_allowance_kn=4.45)
    free = rack_floor_load_screen(12.0, (0.6, 1.2), 3.0, 6.0, 12.0, **base)
    assert free["deflection_check_needed"] is False
    assert free["supports_partitions"] is False
    part = rack_floor_load_screen(12.0, (0.6, 1.2), 3.0, 6.0, 12.0, supports_partitions=True, **base)
    assert part["deflection_check_needed"] is True
    assert part["detailed_analysis_needed"] is True
    assert rack_floor_load_screen(12.0, (0.6, 1.2), 3.0, 6.0, 12.0, supports_partitions=np.bool_(True),
                                  **base)["deflection_check_needed"] is True


@pytest.mark.parametrize("bad", [1, 0.0, None, "yes", float("nan")])
def test_partition_flag_must_be_boolean(bad):
    with pytest.raises((TypeError, ValueError)):
        rack_floor_load_screen(12.0, (0.6, 1.2), 3.0, 6.0, 12.0, supports_partitions=bad)


def test_missing_inputs_leave_detailed_analysis_not_established():
    r = rack_floor_load_screen(12.0, (0.6, 1.2), 3.0, 6.0, 12.0)
    assert r["detailed_analysis_needed"] is None
    r = rack_floor_load_screen(12.0, (0.6, 1.2), 3.0, 6.0, 12.0, slab_thickness_m=0.35)
    assert r["detailed_analysis_needed"] is None
    # a failing check still decides it
    r = rack_floor_load_screen(30.0, (0.6, 1.2), 3.0, 6.0, 12.0)
    assert r["detailed_analysis_needed"] is True


def test_values_on_limits_count_as_on_them():
    # Inputs built from decimal steps land one rounding step past each limit.
    # Span 3 x 0.1 m: l / 20 = 0.015000000000000003 m against 0.015 m given.
    r = rack_floor_load_screen(0.3, (0.1, 0.1), 0.5, 0.1 * 3, 1.0, slab_thickness_m=0.015,
                               concentrated_load_allowance_kn=1.0)
    assert r["deflection_check_needed"] is False
    # 3 x 0.1 kN over 0.6 m x 0.5 m against 1.0 kPa: utilisation 1.0000000000000002
    r = rack_floor_load_screen(0.1 * 3, (0.6, 0.5), 0.5, 6.0, 1.0, slab_thickness_m=0.35,
                               concentrated_load_allowance_kn=1.0)
    assert r["uniform_utilisation"] == pytest.approx(1.0)
    assert r["detailed_analysis_needed"] is False
    # Overturning 0.6 x 500 x (3 x 0.1) = 90.00000000000001 kN m against 0.6 x 100 x 1.5 = 90 kN m
    r = equipment_pad_bearing_check(100.0, (3.0, 2.0), soil_allowable_bearing_kpa=1e6,
                                    lateral_force_kn=500.0, lateral_load="wind",
                                    force_height_m=0.1 * 3)
    assert r["overturning"]["ratio"] == pytest.approx(1.0)
    assert "overturning" not in r["failed_checks"]


# Round 2 of the second reader.


def test_seismic_combinations_cite_asce_7_16_2_4_5():
    r = _class5_pad()
    names = {r["bearing"]["combination"], r["overturning"]["combination"]}
    assert "ASCE 7-16 2.4.5, reduced D: (0.6 - 0.14 SDS) D + 0.7 Eh" in names
    assert all("12.4.2.3" not in n for n in names)
    assert "2.4.5" in es.EDITION_BASIS["load_combinations"]
    assert "12.4.2.3" not in es.EDITION_BASIS["load_combinations"]


def test_wind_partial_contact_can_be_governed_by_d_plus_0p6w():
    # L = 3, B = 2, D = 100 kN, M = 0.6 x (55 / 1.2) x 2 = 55 kN m.
    # D + 0.6 W: e = 0.55 m > L / 6 = 0.5, q = 200 / (6 x 0.95) = 35.088 kPa.
    # 0.6 D + 0.6 W: e = 0.9167 m, q = 120 / (6 x 0.5833) = 34.286 kPa.
    r = equipment_pad_bearing_check(100.0, (3.0, 2.0), soil_allowable_bearing_kpa=35.0,
                                    lateral_force_kn=55.0 / 1.2, lateral_load="wind",
                                    force_height_m=2.0)
    b = r["bearing"]
    assert b["combination"] == "ASCE 7-16 2.4.1 (5): D + 0.6 W"
    assert b["full_contact"] is False
    assert b["q_max_kpa"] == pytest.approx(200.0 / 5.7, rel=1e-9)
    assert "can give the higher peak" in es.__doc__
    assert "gives the higher peak" not in es.__doc__.replace("can give the higher peak", "")


def test_partition_scope_marked_assumed():
    assert "assumed" in rack_floor_load_screen.__doc__


def test_numpy_integer_inputs_accepted():
    a = _class5_pad(equipment_weight_kn=np.int32(100), pad_dims_m=(np.int32(3), np.int64(2)),
                    soil_class=np.int32(5), sds=np.int16(1), force_height_m=np.int32(6))
    b = _class5_pad()
    assert a["bearing"]["q_max_kpa"] == pytest.approx(b["bearing"]["q_max_kpa"], rel=1e-12)
    assert presumptive_soil_values(np.int32(5))["soil_class"] == 5


@pytest.mark.parametrize("bad", [np.timedelta64(5), np.bool_(True), True, 5.5, 0, 6,
                                 float("nan"), None, "5", 5 + 0j, np.ma.masked])
def test_soil_class_refused(bad):
    with pytest.raises(ValueError):
        presumptive_soil_values(bad)


@pytest.mark.parametrize("bad", [np.timedelta64(100), np.bool_(True), np.ma.masked,
                                 np.ma.array(100.0, mask=True), datetime.timedelta(1),
                                 100 + 0j, "100", None, float("nan")])
def test_pad_numeric_inputs_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        _class5_pad(equipment_weight_kn=bad)
    with pytest.raises((TypeError, ValueError)):
        _class5_pad(pad_dims_m=(3.0, bad))
    with pytest.raises((TypeError, ValueError)):
        _class5_pad(sds=bad)

