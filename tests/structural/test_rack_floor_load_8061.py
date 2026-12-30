"""Rack floor load screen (#8061).

Hand checks by statics and ACI 318-19 Table 7.3.1.1 span-to-depth ratios.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.structural.rack_floor_load import rack_floor_load_screen

BASE = dict(rack_weight_kn=12.0, footprint_m=(1.2, 0.6), aisle_pitch_m=3.0,
            slab_span_m=6.0, live_load_allowance_kpa=7.2, slab_thickness_m=0.3)


def test_three_racks_overload_span_despite_individual_checks_passing():
    r = rack_floor_load_screen(10, (1.2, 0.8), 2.4, 2.4, 5.4, 0.15)
    assert r["uniform_utilisation"] < 1 and r["concentrated_utilisation"] < 1
    # Centres at 0.4, 1.2, 2.0 m. Each reaction is 15 kN.
    assert r["row_utilisation"] == pytest.approx((15 * 1.2 - 10 * 0.8) / 9.3312)
    assert r["detailed_analysis_required"] is True
    assert r["reasons"] == ["rack row moment above allowance moment"]


def test_even_row_peak_can_be_off_centre():
    # Two 10 kN racks at 0.75 and 1.75 m on a 2.5 m span. Each rack
    # fits fully and the left reaction is 10 kN at this centred placement.
    r = rack_floor_load_screen(10, (1, 1), 2, 2.5, 5, 0.15)
    # Moving both 0.25 m right gives 8 kN at the left and 8 kN m at x=1.
    assert r["row_utilisation"] == pytest.approx(8 / 7.8125)
    assert r["detailed_analysis_required"] is True


def test_hand_checked_case():
    r = rack_floor_load_screen(**BASE)
    assert r["equivalent_uniform_kpa"] == pytest.approx(12.0 / 1.8, rel=1e-12)
    assert r["uniform_utilisation"] == pytest.approx(0.925925925925926, rel=1e-12)
    # 2 P / (q b L) = 24 / 129.6
    assert r["concentrated_utilisation"] == pytest.approx(0.185185185185185, rel=1e-12)
    assert r["footprint_pressure_kpa"] == pytest.approx(12.0 / 0.72, rel=1e-12)
    # l / 20 = 0.3 m, thickness exactly on the limit passes
    assert r["deflection"]["h_min_m"] == pytest.approx(0.3, rel=1e-12)
    assert r["deflection"]["passes"] is True
    assert r["detailed_analysis_required"] is False


@pytest.mark.parametrize("support,divisor", [("simply_supported", 20.0),
                                             ("one_end_continuous", 24.0),
                                             ("both_ends_continuous", 28.0),
                                             ("cantilever", 10.0)])
def test_span_depth_divisors(support, divisor):
    r = rack_floor_load_screen(**{**BASE, "support": support})
    assert r["deflection"]["h_min_m"] == pytest.approx(6.0 / divisor, rel=1e-12)


def test_fy_factor():
    # 280 MPa = 40 610.57 psi; 0.4 + 0.4061057 = 0.8061057
    r = rack_floor_load_screen(**{**BASE, "fy_mpa": 280.0})
    assert r["deflection"]["fy_factor"] == pytest.approx(0.8061057, rel=1e-6)
    assert r["deflection"]["h_min_m"] == pytest.approx(0.3 * 0.8061057, rel=1e-6)


def test_flags_overload_thin_slab_and_missing_thickness():
    r = rack_floor_load_screen(**{**BASE, "rack_weight_kn": 70.0, "slab_thickness_m": 0.25})
    assert r["uniform_utilisation"] > 1.0 and r["concentrated_utilisation"] > 1.0
    assert r["deflection"]["passes"] is False
    assert len(r["reasons"]) == 3
    r = rack_floor_load_screen(**{**BASE, "slab_thickness_m": None})
    assert r["deflection"]["passes"] is None
    assert r["reasons"] == ["deflection not established"]


def test_edges_built_from_decimals_count_as_on_the_limit():
    # q_eq = 1.8 * 7.2 / (0.6 * 3.0) == 7.2 up to rounding: utilisation 1 passes
    r = rack_floor_load_screen(**{**BASE, "rack_weight_kn": 1.8 * 7.2})
    assert math.isclose(r["uniform_utilisation"], 1.0, rel_tol=1e-9)
    assert r["detailed_analysis_required"] is False
    # depth 0.1 * 3 equals a pitch of 0.3
    rack_floor_load_screen(**{**BASE, "footprint_m": (0.1 * 3, 0.6), "aisle_pitch_m": 0.3})
    # thickness 15 * 0.02 on l / 20 for l = 6
    r = rack_floor_load_screen(**{**BASE, "slab_thickness_m": 15 * 0.02})
    assert r["deflection"]["passes"] is True
    with pytest.raises(ValueError):
        rack_floor_load_screen(**{**BASE, "footprint_m": (3.01, 0.6)})


def test_numpy_inputs_accepted():
    r = rack_floor_load_screen(**{**BASE, "rack_weight_kn": np.int32(12),
                                  "footprint_m": np.array([1.2, 0.6]),
                                  "aisle_pitch_m": np.float64(3.0)})
    assert r["uniform_utilisation"] == pytest.approx(0.925925925925926, rel=1e-12)


BAD = [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j, "12",
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked, 0.0, -1.0]


@pytest.mark.parametrize("key", ["rack_weight_kn", "aisle_pitch_m", "slab_span_m",
                                 "live_load_allowance_kpa", "slab_thickness_m", "fy_mpa",
                                 "depth", "width"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_refuses_bad_numbers(key, bad):
    if bad is None and key in ("slab_thickness_m", "fy_mpa"):
        return  # None is the documented "not given"
    kw = dict(BASE)
    if key in ("depth", "width"):
        kw["footprint_m"] = (bad, 0.6) if key == "depth" else (1.2, bad)
    else:
        kw[key] = bad
    with pytest.raises((TypeError, ValueError)):
        rack_floor_load_screen(**kw)


@pytest.mark.parametrize("fp", ["1.2,0.6", (1.2,), (1.2, 0.6, 1.0), 1.2])
def test_refuses_malformed_footprint(fp):
    with pytest.raises((TypeError, ValueError)):
        rack_floor_load_screen(**{**BASE, "footprint_m": fp})


@pytest.mark.parametrize("support", ["Simply_supported", "", 1, None])
def test_refuses_unknown_support(support):
    with pytest.raises(ValueError):
        rack_floor_load_screen(**{**BASE, "support": support})


def test_row_requires_space_for_one_complete_rack():
    # floor(1.0 / 1.2) = 0 racks. At exact fit, 2P/(q b L) = 2/10.
    with pytest.raises(ValueError, match="width"):
        rack_floor_load_screen(1, (1, 1.2), 2, 1, 5, 0.15)
    assert rack_floor_load_screen(1, (1, 1), 2, 1, 5, 0.15)["row_utilisation"] == 0.2
