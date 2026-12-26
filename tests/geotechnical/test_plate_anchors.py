"""Plate anchor static resistance in clay, DNV-RP-E302 (December 2002) Sec. 3.2 (#7320)."""

import datetime
import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.geotechnical.anchor_cases import load_anchor_methods
from digitalmodel.geotechnical.plate_anchors import (
    plate_anchor_bearing_factor,
    plate_anchor_static_resistance,
)

BASE = dict(plate_width_m=3.0, plate_length_m=6.0, plate_depth_m=9.0,
            su_seabed_kpa=2.0, su_gradient_kpa_per_m=1.5)


def _eq_3_4(ratio):
    # Sec. 3.2.2, Eq. (3.4): (Nc)shallow = 5.14 * (1 + 0.987 * arctan(z / WF)).
    return 5.14 * (1 + 0.987 * math.atan(ratio))


def test_shallow_bearing_factor_follows_eq_3_4():
    # z / WF = 1: 5.14 * (1 + 0.987 * pi / 4) = 9.1245.
    assert plate_anchor_bearing_factor(2.0, 2.0) == pytest.approx(9.1245, abs=1e-4)
    # z / WF = 3: 5.14 * (1 + 0.987 * 1.24905) = 11.4766.
    assert plate_anchor_bearing_factor(9.0, 3.0) == pytest.approx(11.4766, abs=1e-4)


def test_deep_bearing_factor_is_12():
    # Sec. 3.2.2: deeper than 4.5 WF, (Nc)deep = 12.
    assert plate_anchor_bearing_factor(12.0, 2.0) == 12.0
    assert plate_anchor_bearing_factor(4.6, 1.0) == 12.0


@pytest.mark.parametrize("depth, width", [
    (13.5, 3.0), (4.5 * 0.3, 0.1 * 3),
    (sum([0.1] * 27), 0.6),  # 27 steps of 0.1 m over 0.6 m: 4.500000000000001
])
def test_depth_exactly_4_5_widths_uses_eq_3_4(depth, width):
    # Eq. (3.4) holds for z <= 4.5 WF; a ratio one rounding step off 4.5 is on the limit.
    assert plate_anchor_bearing_factor(depth, width) == pytest.approx(_eq_3_4(4.5), rel=1e-12)
    assert plate_anchor_bearing_factor(depth, width) < 12.0


def test_static_resistance_spot_values():
    r = plate_anchor_static_resistance(**BASE)
    # su = 2.0 + 1.5 * 9.0 = 15.5 kPa; sc = 1 + 0.2 * 3/6 = 1.1; A = 18 m2.
    # Rs = 0.75 * 11.47663 * 1.1 * 15.5 * 18 = 2641.6 kN.
    assert r.su_at_plate_kpa == pytest.approx(15.5)
    assert r.shape_factor == pytest.approx(1.1)
    assert r.plate_area_m2 == pytest.approx(18.0)
    assert r.static_resistance_kn == pytest.approx(2641.6, abs=0.1)
    assert r.zone == "shallow"
    deep = plate_anchor_static_resistance(plate_width_m=2.0, plate_length_m=4.0, plate_depth_m=12.0,
                                          su_seabed_kpa=0.0, su_gradient_kpa_per_m=1.6)
    # 0.75 * 12 * 1.1 * 19.2 * 8 = 1520.64 kN.
    assert deep.static_resistance_kn == pytest.approx(1520.64, rel=1e-12)
    assert deep.zone == "deep" and deep.bearing_capacity_factor == 12.0


def test_area_and_eta_override():
    r = plate_anchor_static_resistance(**BASE, plate_area_m2=15.0, eta=1.0)
    assert r.static_resistance_kn == pytest.approx(11.476634 * 1.1 * 15.5 * 15.0, rel=1e-6)
    assert r.eta == 1.0


def test_square_plate_on_the_width_limit():
    # WF = LF built from decimals: 0.1 * 3 is one rounding step above 0.3.
    r = plate_anchor_static_resistance(**{**BASE, "plate_width_m": 0.1 * 3, "plate_length_m": 0.3,
                                          "plate_depth_m": 1.0})
    assert r.shape_factor == 1.2


def test_numpy_and_decimal_inputs_match_floats():
    ref = plate_anchor_static_resistance(**BASE).static_resistance_kn
    as_int32 = {k: np.int32(v) if float(v).is_integer() else v for k, v in BASE.items()}
    assert plate_anchor_static_resistance(**as_int32).static_resistance_kn == pytest.approx(ref)
    as_decimal = {k: Decimal(str(v)) for k, v in BASE.items()}
    assert plate_anchor_static_resistance(**as_decimal).static_resistance_kn == pytest.approx(ref)


BAD = [True, np.bool_(True), math.nan, math.inf, None, "3.0", 3 + 0j,
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked, np.array([3.0]), 10**400]


@pytest.mark.parametrize("name", [*BASE, "plate_area_m2", "eta"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_every_input_refuses_non_numbers(name, bad):
    if name == "plate_area_m2" and bad is None:
        pytest.skip("None is the default: the area is then WF * LF")
    with pytest.raises((TypeError, ValueError)):
        plate_anchor_static_resistance(**{**BASE, name: bad})


@pytest.mark.parametrize("change", [
    {"plate_width_m": 0.0}, {"plate_length_m": -1.0}, {"plate_depth_m": 0.0},
    {"su_seabed_kpa": -1.0}, {"su_gradient_kpa_per_m": -0.1}, {"plate_area_m2": 0.0},
    {"eta": 0.0}, {"eta": 1.01},
    {"plate_width_m": 6.5},  # wider than long: WF is the smaller plate dimension
    {"su_seabed_kpa": 0.0, "su_gradient_kpa_per_m": 0.0},  # no strength at the plate
])
def test_out_of_domain_inputs_are_refused(change):
    with pytest.raises(ValueError):
        plate_anchor_static_resistance(**{**BASE, **change})


def test_overflow_is_refused():
    with pytest.raises(ValueError, match="finite"):
        plate_anchor_static_resistance(**{**BASE, "su_seabed_kpa": 1e300, "plate_area_m2": 1e300})


def test_bearing_factor_refuses_bad_inputs():
    for args in [(True, 1.0), (1.0, math.nan), (0.0, 1.0), (1.0, -1.0)]:
        with pytest.raises((TypeError, ValueError)):
            plate_anchor_bearing_factor(*args)


def test_register_lists_the_plate_method():
    plate = load_anchor_methods()["vertically_loaded_plate"]
    assert plate["status"] == "implemented"
    assert plate["implementation"] == "digitalmodel.geotechnical.plate_anchors.plate_anchor_static_resistance"
    assert "Eq. (3.4)" in plate["locator"] and "keying" in plate["gap"]


def test_keying_text_cites_appendix_i():
    # Appendix I2 Eq. (I-2) gives a tentative keying distance; the text must not say the RP has none.
    import digitalmodel.geotechnical.plate_anchors as module

    gap = load_anchor_methods()["vertically_loaded_plate"]["gap"]
    note = [n for n in plate_anchor_static_resistance(**BASE).notes if "keying" in n]
    for text in (gap, note[0], module.__doc__):
        assert "Eq. (I-2)" in text and "(0.60 +/- 0.20) WF" in text
        assert "no formula" not in text and "keying loss not established" not in text
