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


@pytest.mark.parametrize("support,divisor", [
    ("one_end_continuous", 24),
    ("both_ends_continuous", 28),
    ("cantilever", 10),
])
def test_simple_span_moments_cannot_clear_other_supports(support, divisor):
    # One centred rack per span. With simple supports the rack and allowance
    # give 6.5 * 1.5 / 4 and 10 * 1.5**2 / 8 kN m respectively.
    # For identical spans continuous at both ends, symmetry fixes rotation.
    # Subtracting PL/8 and wL²/12 (Anam, Structural Engineering II, p. 37)
    # gives a positive moment ratio of 1.21875 / 0.9375 = 1.30.
    r = rack_floor_load_screen(6.5, (1, 1.5), 2, 1.5, 5, 0.15, support)
    assert r["uniform_utilisation"] == pytest.approx(6.5 / 15)
    assert r["concentrated_moment_utilisation"] == pytest.approx(2.4375 / 2.8125)
    assert r["row_utilisation"] == pytest.approx(2.4375 / 2.8125)
    assert r["deflection"]["h_min_m"] == pytest.approx(1.5 / divisor)
    assert r["deflection"]["passes"] is True
    assert r["detailed_analysis_required"] is True
    assert r["reasons"] == ["concentrated and row moments assume a simply supported slab"]


def test_support_limitation_preserves_other_reasons():
    # Uniform utilisation is 16 / 20, but 8 kN m exceeds 5 kN m on a simple span.
    r = rack_floor_load_screen(np.int32(16), np.array([1, 2], dtype=np.uint16),
                               np.int64(2), np.uint32(2), np.int16(5), support="cantilever")
    assert r["detailed_analysis_required"] is True
    assert r["reasons"] == [
        "concentrated and row moments assume a simply supported slab",
        "concentrated moment above allowance moment",
        "deflection not established",
    ]


def test_three_racks_overload_span_despite_individual_checks_passing():
    r = rack_floor_load_screen(10, (1.2, 0.8), 2.4, 2.4, 5.4, 0.15)
    assert r["uniform_utilisation"] < 1 and r["concentrated_moment_utilisation"] < 1
    # Centres at 0.4, 1.2, 2.0 m. Each reaction is 15 kN.
    assert r["row_utilisation"] == pytest.approx((15 * 1.2 - 10 * 0.8) / 9.3312)
    assert r["detailed_analysis_required"] is True
    assert r["reasons"] == ["rack row moment above allowance moment"]


@pytest.mark.parametrize("span", [2.399999, 2.39, 2.3])
def test_rack_centres_still_on_shortened_span(span):
    r = rack_floor_load_screen(10, (1.2, 0.8), 2.4, span, 5.4, 0.15)
    # Three centred 10 kN loads give 15 kN per reaction. The left load
    # acts 0.8 m from the middle one even where the footprint overhangs.
    moment = 15 * span / 2 - 10 * 0.8
    allowance = 5.4 * 2.4 * span**2 / 8
    assert r["row_utilisation"] == pytest.approx(moment / allowance, rel=1e-12)
    assert r["uniform_utilisation"] < 1 and r["concentrated_moment_utilisation"] < 1
    assert r["detailed_analysis_required"] is True
    assert r["reasons"] == ["rack row moment above allowance moment"]


def test_even_row_peak_can_be_off_centre():
    # Centres at 0.75 and 1.75 m on a 2 m span give a left reaction
    # of 7.5 kN. M = 7.5 * 0.75 = 5.625 kN m versus 5 kN m uniform.
    r = rack_floor_load_screen(np.int32(10), np.array([1, 1], dtype=np.uint16),
                               np.int64(2), np.uint32(2), np.int16(5), np.int8(1))
    assert r["row_utilisation"] == pytest.approx(1.125 * r["uniform_utilisation"])
    assert r["reasons"] == ["rack row moment above allowance moment"]


def test_three_centres_govern_over_two_shifted_racks():
    r = rack_floor_load_screen(10, (1, 1), 2, 2.5, 5, 0.15)
    # Centres at 0.25, 1.25 and 2.25 m give 15 * 1.25 - 10 * 1 = 8.75
    # kN m, above the peak of 8 kN m for just two racks.
    assert r["row_utilisation"] == pytest.approx(8.75 / 7.8125)
    assert r["detailed_analysis_required"] is True


def test_row_matches_direct_moments_at_every_rack():
    # Unit weight and spacing. The 0.05 m phase grid includes midspan
    # and both quarter-width offsets for each 0.1 m span increment.
    for length in range(10, 121, 2):
        span = length / 20
        peak = 0.0
        for phase in range(1, 21):
            centres = [i / 20 for i in range(phase, length, 20)]
            reaction = sum((span - x) / span for x in centres)
            for x in centres:
                moment = reaction * x - sum(x - y for y in centres if y < x)
                peak = max(peak, moment)
        r = rack_floor_load_screen(1, (1, 1), 1, span, 1, 1)
        assert r["row_utilisation"] == pytest.approx(peak / (span**2 / 8), rel=1e-12), span


def test_hand_checked_case():
    r = rack_floor_load_screen(**BASE)
    assert r["equivalent_uniform_kpa"] == pytest.approx(12.0 / 1.8, rel=1e-12)
    assert r["uniform_utilisation"] == pytest.approx(0.925925925925926, rel=1e-12)
    # 2 P / (q b L) = 24 / 129.6
    assert r["concentrated_moment_utilisation"] == pytest.approx(0.185185185185185, rel=1e-12)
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
    assert r["uniform_utilisation"] > 1.0 and r["concentrated_moment_utilisation"] > 1.0
    assert r["deflection"]["passes"] is False
    assert len(r["reasons"]) == 3
    without_thickness = BASE.copy()
    without_thickness.pop("slab_thickness_m")
    r = rack_floor_load_screen(**without_thickness)
    assert r["deflection"]["passes"] is None
    assert r["reasons"] == ["deflection not established"]
    with pytest.raises((TypeError, ValueError), match="slab_thickness_m"):
        rack_floor_load_screen(**{**BASE, "slab_thickness_m": None})


def test_edges_built_from_decimals_count_as_on_the_limit():
    # q_eq = 1.8 * 7.2 / (0.6 * 3.0) == 7.2 up to rounding: utilisation 1 passes
    r = rack_floor_load_screen(**{**BASE, "rack_weight_kn": 1.8 * 7.2})
    assert math.isclose(r["uniform_utilisation"], 1.0, rel_tol=1e-9)
    # Ten racks shifted 0.15 m give R = 61.56 kN at the left support.
    # M = 61.56 * 2.85 - 12.96 * 0.6 * (1+2+3+4) = 97.686 kN m.
    assert r["row_utilisation"] == pytest.approx(97.686 / 97.2)
    assert r["reasons"] == ["rack row moment above allowance moment"]
    on_limit = rack_floor_load_screen(**{**BASE, "rack_weight_kn": 1.8 * 7.2,
                                         "live_load_allowance_kpa": 7.2 * 1.005})
    assert on_limit["row_utilisation"] == pytest.approx(1.0)
    assert on_limit["detailed_analysis_required"] is False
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


BAD = [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j, "12", "1x",
       datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked, 0.0, -1.0,
       np.timedelta64(1, "D"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("key", ["rack_weight_kn", "aisle_pitch_m", "slab_span_m",
                                 "live_load_allowance_kpa", "slab_thickness_m", "fy_mpa",
                                 "depth", "width"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_refuses_bad_numbers(key, bad):
    kw = dict(BASE)
    if key in ("depth", "width"):
        kw["footprint_m"] = (bad, 0.6) if key == "depth" else (1.2, bad)
    else:
        kw[key] = bad
    with pytest.raises((TypeError, ValueError)):
        rack_floor_load_screen(**kw)


@pytest.mark.parametrize("fp", ["1.2,0.6", (1.2,), (1.2, 0.6, 1.0), 1.2, None,
                               np.full(2, np.nan), np.ma.masked_all(2),
                               np.ma.array([1, 1], mask=[False, True]),
                               bytearray(b"\x01\x01")])
def test_refuses_malformed_footprint(fp):
    with pytest.raises((TypeError, ValueError)):
        rack_floor_load_screen(**{**BASE, "footprint_m": fp})


@pytest.mark.parametrize("support", ["Simply_supported", "", 1, None])
def test_refuses_unknown_support(support):
    with pytest.raises(ValueError):
        rack_floor_load_screen(**{**BASE, "support": support})
