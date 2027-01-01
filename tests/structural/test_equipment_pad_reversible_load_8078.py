"""After-merge read of #8078: the pad check takes a reversible lateral load.

Seismic Fp and wind act in either direction, so a signed eccentricity must give
the same verdict for +e and -e: the check uses |e| (the adverse direction).
"""

import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.structural.equipment_support import (
    PSF_TO_KPA,
    equipment_pad_bearing_check,
    presumptive_soil_values,
)

# Repro from the read: W 100 kN, pad 3 m x 2 m, allowable 35 kPa, Fp 30 kN at 1 m, SDS 1.0.
REPRO = dict(
    soil_allowable_bearing_kpa=35.0, soil_class=1, lateral_force_kn=30.0,
    lateral_load="seismic", sds=1.0, force_height_m=1.0,
)


def _pad(**kwargs):
    kw = dict(REPRO)
    kw.update(kwargs)
    return equipment_pad_bearing_check(100.0, (3.0, 2.0), **kw)


@pytest.mark.parametrize("ecc", [0.4, -0.4])
def test_negative_eccentricity_checks_the_adverse_direction(ecc):
    # P = 1.14 x 100 = 114 kN, M = 0.7 x 30 x 1 + 1.14 x 100 x 0.4 = 21 + 45.6 = 66.6 kN m.
    # e = 66.6 / 114 = 0.58421 m > L/6 = 0.5 m, so q_max = 2 x 114 / (3 x 2 x (1.5 - 0.58421))
    # = 228 / 5.49474 = 41.494 kPa > 35 kPa: bearing fails in either direction.
    r = _pad(eccentricity_m=ecc)
    q = 2.0 * 114.0 / (3.0 * 2.0 * (1.5 - 66.6 / 114.0))
    assert q == pytest.approx(41.494, abs=5e-4)
    assert r["bearing"]["q_max_kpa"] == pytest.approx(q, rel=1e-12)
    assert r["bearing"]["full_contact"] is False
    assert r["passes"] is False
    assert r["failed_checks"] == ["bearing"]
    # Overturning, 0.6D + 0.7E: P = 0.46 x 100 = 46 kN; resisting 46 x 1.5 - 0.46 x 100 x 0.4
    # = 69 - 18.4 = 50.6 kN m against 21 kN m: ratio 2.40952.
    assert r["overturning"]["resisting_moment_knm"] == pytest.approx(50.6, rel=1e-12)
    assert r["overturning"]["ratio"] == pytest.approx(50.6 / 21.0, rel=1e-12)


@pytest.mark.parametrize("lateral_load, sds", [("seismic", 0.5), ("wind", None)])
@pytest.mark.parametrize("ecc", [0.0, 0.2, 0.7, 1.4])
def test_plus_and_minus_eccentricity_give_the_same_result(lateral_load, sds, ecc):
    kw = dict(soil_class=4, lateral_force_kn=20.0, lateral_load=lateral_load, sds=sds,
              force_height_m=1.5, pad_weight_kn=30.0, anchor_spacing_m=1.0)
    plus = equipment_pad_bearing_check(80.0, (3.0, 2.0), eccentricity_m=ecc, **kw)
    minus = equipment_pad_bearing_check(80.0, (3.0, 2.0), eccentricity_m=-ecc, **kw)
    assert plus == minus


@pytest.mark.parametrize(
    "arg",
    ["equipment_weight_kn", "soil_allowable_bearing_kpa", "soil_class", "lateral_force_kn",
     "sds", "force_height_m", "eccentricity_m", "pad_weight_kn", "anchor_spacing_m"],
)
@pytest.mark.parametrize(
    "bad",
    [True, False, np.True_, np.bool_(False), np.timedelta64(4), np.datetime64("2026-01-01"),
     np.ma.masked, np.ma.array(4.0, mask=True), 4 + 0j, np.complex128(4), "4", "four",
     float("nan"), np.nan, float("inf")],
    ids=repr,
)
def test_scalar_inputs_refuse_non_real_values(arg, bad):
    kw = dict(REPRO, anchor_spacing_m=1.0)
    kw[arg] = bad
    with pytest.raises((TypeError, ValueError)):
        equipment_pad_bearing_check(**{"equipment_weight_kn": 100.0, "pad_dims_m": (3.0, 2.0), **kw})


def test_sds_is_checked_even_when_wind_governs():
    with pytest.raises(TypeError):
        equipment_pad_bearing_check(100.0, (3.0, 2.0), soil_class=4, lateral_load="wind", sds=np.True_)


@pytest.mark.parametrize(
    "dims",
    [None, (), (3.0,), (3.0, 2.0, 1.0), "32", b"32", (3.0, float("nan")), (3.0, None),
     (True, 2.0), [np.True_, 2.0], (np.timedelta64(3), 2.0), (3.0, 2 + 0j),
     np.ma.array([3.0, 2.0], mask=[False, True]), np.array([[3.0, 2.0]]),
     (0.0, 2.0), (3.0, -2.0), ("3", "2")],
    ids=repr,
)
def test_pad_dims_refuse_malformed_values(dims):
    with pytest.raises(ValueError):
        equipment_pad_bearing_check(100.0, dims, soil_class=4, sds=1.0)


@pytest.mark.parametrize("lateral_load", [None, "", "Seismic", b"seismic", 1, float("nan")])
def test_lateral_load_must_be_one_of_two_names(lateral_load):
    with pytest.raises(ValueError):
        equipment_pad_bearing_check(100.0, (3.0, 2.0), soil_class=4, lateral_load=lateral_load, sds=1.0)


@pytest.mark.parametrize(
    "soil_class",
    [0, 6, 4.5, np.True_, np.bool_(False), True, np.timedelta64(4), "4", 4 + 0j, float("nan"), np.ma.masked],
    ids=repr,
)
def test_soil_class_refuses_non_class_values(soil_class):
    with pytest.raises((TypeError, ValueError)):
        presumptive_soil_values(soil_class)
    with pytest.raises((TypeError, ValueError)):
        equipment_pad_bearing_check(100.0, (3.0, 2.0), soil_class=soil_class, sds=1.0)


@pytest.mark.parametrize("soil_class", [4, 4.0, np.int64(4), np.int32(4), np.uint8(4), np.float32(4), Decimal(4)],
                         ids=repr)
def test_soil_class_accepts_whole_numbers(soil_class):
    row = presumptive_soil_values(soil_class)
    assert row["soil_class"] == 4 and type(row["soil_class"]) is int
    assert row["vertical_kpa"] == pytest.approx(2000.0 * PSF_TO_KPA, rel=1e-12)


def test_numpy_integer_and_float_inputs_match_python_floats():
    # Full-contact hand check of test_pad_seismic_full_contact_hand_check: q_max = 19 + 35/3 kPa.
    ref = equipment_pad_bearing_check(100.0, (3.0, 2.0), soil_class=4, lateral_force_kn=50.0,
                                      sds=1.0, force_height_m=1.0)
    alt = equipment_pad_bearing_check(np.int64(100), np.array([3, 2]), soil_class=np.int64(4),
                                      lateral_force_kn=np.float32(50.0), sds=np.int32(1),
                                      force_height_m=np.float64(1.0), eccentricity_m=np.int64(0))
    assert ref["bearing"]["q_max_kpa"] == pytest.approx(19.0 + 35.0 / 3.0, rel=1e-12)
    assert alt == ref
    assert math.isfinite(alt["bearing"]["q_max_kpa"])
