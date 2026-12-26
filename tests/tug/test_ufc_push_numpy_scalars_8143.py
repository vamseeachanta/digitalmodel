"""NumPy scalars, refused types and edges for the UFC helpers, the push screen
and the Figure 5.05 thrust reader (issue 8143).

Comparators: the same call with Python floats gives the same result; the
Eq. 4-3 shape function is (sin 90 - 0.05 sin 450)/0.95 = 1 at 90 deg; Eq. 4-10
gives Cyc = C1 = 3.2 at T/d = 1 for any chi.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.tug import push_alongside as pa
from digitalmodel.tug import rom31_speed_thrust as st
from digitalmodel.tug import ufc_beam_coefficients as ufc

FFG7 = dict(waterline_length_m=124.36, beam_m=11.58, draft_m=4.389,
            midship_coefficient=0.78, displaced_volume_m3=3555.7)
DDG = dict(superstructure_height_m=23.9, hull_height_m=6.43,
           superstructure_area_m2=1203.0, hull_area_m2=1036.1,
           longitudinal_area_m2=2239.0)
PUSH = dict(ship_length_m=200.0, wind_speed_m_s=20.0, wind_lateral_area_m2=3000.0,
            wind_lateral_coefficient=0.9, wind_yaw_moment_coefficient=0.05,
            current_speed_m_s=0.5, current_lateral_area_m2=2000.0,
            current_lateral_coefficient=0.6, current_yaw_moment_coefficient=0.0,
            tug_forward_position_m=60.0, tug_aft_position_m=-60.0,
            tug_bollard_pull_tf=50.0, push_fraction_of_bollard_pull=0.8)

BAD = [True, np.bool_(True), np.array(True), None, float("nan"), float("inf"), "1.0",
       1 + 0j, np.complex128(1), np.ma.masked_array(1.0, mask=True), np.array([1.0, 2.0]),
       datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1),
       np.datetime64("2026-01-01"), np.timedelta64(1, "s")]


@pytest.mark.parametrize("cast", [np.int32, np.int64, np.float32, np.float64])
def test_numpy_scalars_match_python_floats(cast):
    assert ufc.transverse_wind_shape(cast(90)) == pytest.approx(1.0)
    chi = ufc.ship_parameter_chi(**{k: cast(v) if cast in (np.float32, np.float64) else v
                                    for k, v in FFG7.items()})
    assert chi == pytest.approx(ufc.ship_parameter_chi(**FFG7), rel=1e-6)
    assert ufc.ship_parameter_chi(**{**FFG7, "waterline_length_m": cast(124)}) == pytest.approx(
        ufc.ship_parameter_chi(**{**FFG7, "waterline_length_m": 124.0}))
    assert ufc.transverse_current_coefficient(cast(1), chi=10.0) == pytest.approx(3.2)
    assert ufc.current_eccentricity_ratio(cast(90), hull="ffg") == pytest.approx(-0.201 + 0.00221 * 90)
    assert ufc.wind_yaw_coefficient(cast(45), zero_moment_angle_deg=cast(90), a1=cast(1),
                                    a2=0.1) == pytest.approx(-1.0)
    assert ufc.transverse_wind_coefficient(empirical_c=cast(1), **DDG) == pytest.approx(
        ufc.transverse_wind_coefficient(empirical_c=1.0, **DDG))
    assert ufc.screen_yaw_moment_coefficient(
        ufc_yaw_coefficient=cast(0), ufc_lateral_coefficient=cast(1), tug_side="starboard",
        about="centre_of_gravity", cg_forward_of_midships_m=cast(10),
        ship_length_m=cast(100)) == pytest.approx(0.1)
    out = pa.tug_push_alongside(**{**PUSH, "wind_speed_m_s": cast(20)}, tugs_forward=np.int32(2),
                                tugs_aft=np.int64(2))
    ref = pa.tug_push_alongside(**PUSH, tugs_forward=2, tugs_aft=2)
    assert out["lateral_force_kn"] == pytest.approx(ref["lateral_force_kn"])
    assert out["positions"]["forward"]["tugs_available"] == 2
    assert type(out["positions"]["forward"]["tugs_available"]) is int
    t = st.ahead_thrust_at_speed(propeller="fixed_pitch", speed_fraction=cast(0),
                                 bollard_pull_t=cast(50))
    assert t["thrust_t"] == pytest.approx(50.0)


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_refused_inputs_are_value_errors(bad):
    calls = [
        lambda: ufc.transverse_wind_shape(bad),
        lambda: ufc.ship_parameter_chi(**{**FFG7, "beam_m": bad}),
        lambda: ufc.transverse_current_coefficient(bad, chi=10.0),
        lambda: ufc.transverse_current_coefficient(0.5, chi=bad),
        lambda: ufc.wind_yaw_coefficient(90.0, zero_moment_angle_deg=90.0, a1=bad, a2=0.1),
        lambda: ufc.screen_yaw_moment_coefficient(
            ufc_yaw_coefficient=bad, ufc_lateral_coefficient=1.0, tug_side="starboard",
            about="midships", cg_forward_of_midships_m=0.0, ship_length_m=100.0),
        lambda: pa.tug_push_alongside(**{**PUSH, "wind_lateral_coefficient": bad}),
        lambda: pa.tug_push_alongside(**PUSH, tugs_forward=bad if bad is not None else 2.0),
        lambda: st.ahead_thrust_at_speed(propeller="schottel", speed_fraction=bad),
        lambda: st.ahead_thrust_at_speed(propeller="schottel", speed_fraction=0.5,
                                         bollard_pull_t=bad if bad is not None else 0.0),
    ]
    for call in calls:
        with pytest.raises(ValueError):
            call()


@pytest.mark.parametrize("bad", [np.int32(-1), np.int64(-3), 2.0, np.float64(2.0), np.array(2)])
def test_tug_counts_must_be_non_negative_integers(bad):
    with pytest.raises(ValueError, match="tugs_aft must be a non-negative integer"):
        pa.tug_push_alongside(**PUSH, tugs_forward=2, tugs_aft=bad)


def test_overflow_is_a_value_error():
    with pytest.raises(ValueError, match="not finite"):
        ufc.ship_parameter_chi(**{**FFG7, "waterline_length_m": 1e200})
    with pytest.raises(ValueError, match="not finite"):
        ufc.transverse_wind_coefficient(**{**DDG, "empirical_c": 1e300, "longitudinal_area_m2": 1e-300})


def test_edges_built_from_decimal_inputs_count_as_on_them():
    # Draft equal to depth built as 0.1 * 3 against 0.3: T/d = 1.0000000000000002.
    t = 0.1 * 3
    assert t / 0.3 > 1.0
    beam = ufc.beam_coefficients(
        wind_ship_type="typical", wind_yaw_row="others_midships_superstructure",
        current_hull="series_60", water_depth_m=0.3, **DDG, **{**FFG7, "draft_m": t})
    assert beam["current"]["t_over_d"] == 1.0
    assert beam["current"]["lateral_coefficient"] == pytest.approx(3.2)
    assert ufc.transverse_current_coefficient(t / 0.3, chi=10.0) == pytest.approx(3.2)
    assert ufc.transverse_current_coefficient(0.0, chi=10.0) == pytest.approx(0.22 * math.sqrt(10.0))
    with pytest.raises(ValueError):
        ufc.transverse_current_coefficient(1.000001, chi=10.0)
    with pytest.raises(ValueError):
        ufc.transverse_current_coefficient(-1e-12, chi=10.0)
    # Speed fraction 1 built as ten 0.1 steps (0.9999999999999999) and as 1 + 2e-16.
    total = sum([0.1] * 10)
    for s in (total, 1.0000000000000002, 1.0):
        out = st.ahead_thrust_at_speed(propeller="schottel", speed_fraction=s)
        assert out["status"] == "common" and out["thrust_percent"] == pytest.approx(0.0, abs=1e-9)
    with pytest.raises(ValueError):
        st.ahead_thrust_at_speed(propeller="schottel", speed_fraction=1.000001)
    # Push fraction 1 built as 0.7 + 0.3 (exactly 1.0) and 1 + 2e-16 is on the limit.
    for frac in (0.7 + 0.3, 1.0000000000000002):
        pa.tug_push_alongside(**{**PUSH, "push_fraction_of_bollard_pull": frac})
    with pytest.raises(ValueError):
        pa.tug_push_alongside(**{**PUSH, "push_fraction_of_bollard_pull": 1.000001})


def test_fleet_exactly_at_capacity_passes():
    # Bollard pull set so that two tugs at 0.8 give exactly the forward push:
    # the quotient rounds to 1.0000000000000002 and counts as on the limit.
    case = {**PUSH, "wind_speed_m_s": 10 + 0.1 * 39}
    req = pa.tug_push_alongside(**case)["positions"]["forward"]["push_required_tf"]
    out = pa.tug_push_alongside(**{**case, "tug_bollard_pull_tf": req / (2 * 0.8)},
                                tugs_forward=2, tugs_aft=10)
    row = out["positions"]["forward"]
    assert row["utilisation"] > 1.0 and row["status"] == "pass"
