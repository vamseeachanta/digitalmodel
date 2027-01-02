"""Power generation screens: load-step frequency response and capacity reliability (#8065).

Hand values
-----------
- Initial rate of change of frequency, swing equation (Kundur, Power System
  Stability and Control, 1994, section 3.9). A 10 MW load increase on
  100 MVA gives p = 10/100 = 0.1 pu. At 60 Hz with H = 5 s,
  RoCoF = -60p / (2 * 5) = -0.6 Hz/s.
- Steady-state deviation, composite regulating characteristic (Kundur 1994,
  section 11.1). With R = 0.05 and D = 0, df = -60p / (0 + 1/0.05) = -0.3 Hz.
- Capacity outage table of two 50 MW units, forced outage rate 0.02 each, by
  hand (Billinton and Allan, Reliability Evaluation of Power Systems, 2nd ed.,
  1996, chapter 2, two-state unit model): P(0 out) = 0.98^2 = 0.9604,
  P(50 out) = 2 * 0.98 * 0.02 = 0.0392, P(100 out) = 0.02^2 = 0.0004.
The nadir is checked against an independent RK4 integration of the same
two-state model (swing equation plus first-order governor with droop).
"""

from __future__ import annotations

import math
from itertools import permutations

import numpy as np
import pytest

from digitalmodel.power import generation_screens
from digitalmodel.power.generation_screens import (
    capacity_outage_table,
    generation_capacity_reliability,
    microgrid_load_step_screen,
)


def _rk4_nadir(h, r, d, tg, p, t_end=60.0, dt=1e-3):
    """Integrate 2H x' = -D x + m - p, Tg m' = -m - x / R; return min x (pu)."""

    def f(x, m):
        return (-d * x + m - p) / (2 * h), (-m - x / r) / tg

    x = m = 0.0
    lo = 0.0
    for _ in range(int(t_end / dt)):
        k1 = f(x, m)
        k2 = f(x + dt / 2 * k1[0], m + dt / 2 * k1[1])
        k3 = f(x + dt / 2 * k2[0], m + dt / 2 * k2[1])
        k4 = f(x + dt * k3[0], m + dt * k3[1])
        x += dt / 6 * (k1[0] + 2 * k2[0] + 2 * k3[0] + k4[0])
        m += dt / 6 * (k1[1] + 2 * k2[1] + 2 * k3[1] + k4[1])
        lo = min(lo, x)
    return lo


def test_initial_rocof_hand_value():
    out = microgrid_load_step_screen(5.0, 5.0, 100.0, 10.0, 20.0)
    assert out["rocof_hz_per_s"] == pytest.approx(-0.6, abs=1e-12)


def test_steady_state_deviation_hand_value():
    out = microgrid_load_step_screen(5.0, 5.0, 100.0, 10.0, 20.0)
    assert out["steady_state_deviation_hz"] == pytest.approx(-0.3, abs=1e-12)
    assert out["steady_state_frequency_hz"] == pytest.approx(59.7, abs=1e-12)


def test_nadir_not_established_without_governor_time_constant():
    out = microgrid_load_step_screen(5.0, 5.0, 100.0, 10.0, 20.0)
    assert out["frequency_nadir_hz"] is None
    assert any("not established" in w for w in out["warnings"])


@pytest.mark.parametrize(
    "h, droop, d, tg",
    [(5.0, 5.0, 0.0, 0.5), (3.0, 4.0, 1.0, 2.0), (2.0, 5.0, 0.0, 8.0), (6.0, 5.0, 2.0, 0.05)],
)
def test_nadir_matches_integration_of_the_swing_equation(h, droop, d, tg):
    out = microgrid_load_step_screen(
        h, droop, 100.0, 10.0, 20.0,
        governor_time_constant_s=tg, load_damping_pu=d, nominal_frequency_hz=50.0,
    )
    nadir_pu = _rk4_nadir(h, droop / 100.0, d, tg, 0.1)
    assert out["frequency_nadir_deviation_hz"] == pytest.approx(nadir_pu * 50.0, rel=1e-6, abs=1e-9)
    assert out["frequency_nadir_deviation_hz"] <= out["steady_state_deviation_hz"] + 1e-12


def test_underdamped_nadir_closed_form():
    # D = 0: 2H Tg s^2 + 2H s + 1/R; sigma = 1/(2 Tg), wd^2 = 1/(2 H Tg R) - sigma^2.
    h, r, tg, p = 5.0, 0.05, 0.5, 0.1
    out = microgrid_load_step_screen(h, 100 * r, 100.0, 10.0, 20.0, governor_time_constant_s=tg)
    sigma = 1 / (2 * tg)
    wd = math.sqrt(1 / (2 * h * tg * r) - sigma**2)
    x_ss = -p * r
    a = -x_ss
    b = (-p / (2 * h) + sigma * a) / wd
    t_n = (math.atan2(wd * b - sigma * a, sigma * b + wd * a) % math.pi) / wd
    x_n = x_ss + math.exp(-sigma * t_n) * (a * math.cos(wd * t_n) + b * math.sin(wd * t_n))
    assert out["frequency_nadir_deviation_hz"] == pytest.approx(x_n * 60.0, rel=1e-9)
    assert out["time_to_nadir_s"] == pytest.approx(t_n, rel=1e-9)
    assert out["damping_ratio"] < 1.0


def test_step_beyond_spinning_reserve_needs_load_shed():
    out = microgrid_load_step_screen(5.0, 5.0, 100.0, 30.0, 20.0, governor_time_constant_s=0.5)
    assert out["load_shed_required_mw"] == pytest.approx(10.0)
    assert any("spinning reserve" in w for w in out["warnings"])


def test_user_nadir_limit_sets_shed_by_linearity():
    base = microgrid_load_step_screen(5.0, 5.0, 100.0, 10.0, 20.0, governor_time_constant_s=0.5)
    limit = 60.0 + base["frequency_nadir_deviation_hz"] / 2
    out = microgrid_load_step_screen(
        5.0, 5.0, 100.0, 10.0, 20.0, governor_time_constant_s=0.5, nadir_limit_hz=limit
    )
    assert out["load_shed_required_mw"] == pytest.approx(5.0, rel=1e-9)
    assert out["nadir_within_limit"] is False


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(inertia_constant_h_s=0.0),
        dict(droop_pct=-1.0),
        dict(system_mva=float("nan")),
        dict(step_load_mw=0.0),
        dict(spinning_reserve_mw=-1.0),
    ],
)
def test_load_step_rejects_bad_inputs(kwargs):
    args = dict(
        inertia_constant_h_s=5.0, droop_pct=5.0, system_mva=100.0,
        step_load_mw=10.0, spinning_reserve_mw=20.0,
    )
    args.update(kwargs)
    with pytest.raises(ValueError):
        microgrid_load_step_screen(**args)


def test_two_unit_outage_table_by_hand():
    table = capacity_outage_table([50.0, 50.0], [0.02, 0.02])
    assert [row["capacity_out_mw"] for row in table] == [0.0, 50.0, 100.0]
    assert [row["probability"] for row in table] == pytest.approx([0.9604, 0.0392, 0.0004], abs=1e-12)
    assert [row["cumulative_probability"] for row in table] == pytest.approx([1.0, 0.0396, 0.0004], abs=1e-12)


def test_unequal_units_outage_table_by_hand():
    table = capacity_outage_table([20.0, 30.0], [0.1, 0.05])
    probs = {row["capacity_out_mw"]: row["probability"] for row in table}
    assert probs == pytest.approx({0.0: 0.855, 20.0: 0.095, 30.0: 0.045, 50.0: 0.005}, abs=1e-12)


def test_lolp_and_n_plus_k():
    out = generation_capacity_reliability([50.0, 50.0, 50.0], [0.02] * 3, 90.0, n_plus_k=1)
    # Load 90 MW is lost when two or more units are out: 3 q^2 p + q^3.
    q, p = 0.02, 0.98
    assert out["loss_of_load_probability"] == pytest.approx(3 * q**2 * p + q**3, abs=1e-15)
    assert out["expected_available_capacity_mw"] == pytest.approx(150.0 * 0.98)
    assert out["n_plus_k"]["passes"] is True
    assert out["n_plus_k"]["capacity_after_outage_mw"] == pytest.approx(100.0)
    fail = generation_capacity_reliability([50.0, 50.0, 50.0], [0.02] * 3, 90.0, n_plus_k=2)
    assert fail["n_plus_k"]["passes"] is False


@pytest.mark.parametrize(
    "ratings, fors",
    [([], []), ([50.0], [0.02, 0.02]), ([50.0], [1.5]), ([-5.0], [0.1])],
)
def test_reliability_rejects_bad_inputs(ratings, fors):
    with pytest.raises(ValueError):
        generation_capacity_reliability(ratings, fors, 10.0, n_plus_k=0)


# --- Review findings on PR #8071 (settling envelope, nadir beyond the reserve) ---


def _exact_deviation(h, r, d, tg, p, t):
    """x(t) of the underdamped swing-plus-governor step response (pu)."""
    a2, a1, a0 = 2 * h * tg, 2 * h + d * tg, d + 1 / r
    wn = math.sqrt(a0 / a2)
    sigma = a1 / (2 * a2)
    wd = wn * math.sqrt(1 - (sigma / wn) ** 2)
    x_ss = -p / a0
    a = -x_ss
    b = (-p / (2 * h) + sigma * a) / wd
    return x_ss + math.exp(-sigma * t) * (a * math.cos(wd * t) + b * math.sin(wd * t))


def test_settling_time_covers_the_2_percent_band():
    """The response shall be inside the 2 % band from the settling time onward."""
    h, droop, tg, p = 2.0, 5.0, 8.0, 0.1
    out = microgrid_load_step_screen(h, droop, 100.0, 10.0, 20.0, governor_time_constant_s=tg)
    ts = out["settling_time_s"]
    x_ss = out["steady_state_deviation_hz"] / 60.0
    assert _exact_deviation(h, droop / 100, 0.0, tg, p, 66.0) != pytest.approx(x_ss, rel=0.02)
    # rel 0.0201 at ts itself: the settling time is the exact band edge.
    assert _exact_deviation(h, droop / 100, 0.0, tg, p, ts) == pytest.approx(x_ss, rel=0.0201)
    for t in (ts + 1e-6, ts + 5.0, ts + 25.0, 2 * ts):
        assert _exact_deviation(h, droop / 100, 0.0, tg, p, t) == pytest.approx(x_ss, rel=0.02)


def test_settling_time_is_not_far_beyond_the_last_crossing():
    h, droop, tg, p = 2.0, 5.0, 8.0, 0.1
    out = microgrid_load_step_screen(h, droop, 100.0, 10.0, 20.0, governor_time_constant_s=tg)
    x_ss = out["steady_state_deviation_hz"] / 60.0
    # The settling time is the exact last exit (90.466 s), so the response is
    # outside the band just before it.
    before = out["settling_time_s"] - 1e-3
    assert _exact_deviation(h, droop / 100, 0.0, tg, p, before) != pytest.approx(x_ss, rel=0.02)


@pytest.mark.parametrize("tg, d", [(0.5, 0.0), (2.0, 1.0), (8.0, 0.0), (0.05, 2.0), (40.0, 0.0)])
def test_settling_time_band_holds_over_cases(tg, d):
    h, droop, p = 3.0, 4.0, 0.1
    out = microgrid_load_step_screen(
        h, droop, 100.0, 10.0, 20.0, governor_time_constant_s=tg, load_damping_pu=d
    )
    ts, x_ss = out["settling_time_s"], out["steady_state_deviation_hz"] / 60.0
    if out["damping_ratio"] < 1.0:
        # rel 0.0201 at ts itself: the settling time is the exact band edge.
        assert _exact_deviation(h, droop / 100, d, tg, p, ts) == pytest.approx(x_ss, rel=0.0201)
        for t in (ts + 1e-6, ts + 3.0, ts + 30.0):
            assert _exact_deviation(h, droop / 100, d, tg, p, t) == pytest.approx(x_ss, rel=0.02)
    # Only the monotonic case in this sweep reaches its minimum at steady state.
    if out["time_to_nadir_s"] is None:
        assert out["frequency_nadir_deviation_hz"] == pytest.approx(out["steady_state_deviation_hz"])
    else:
        assert ts > out["time_to_nadir_s"]


def test_nadir_check_unresolved_when_the_step_exceeds_the_reserve():
    out = microgrid_load_step_screen(
        5.0, 5.0, 100.0, 10.0, 0.0, governor_time_constant_s=0.5, nadir_limit_hz=59.0
    )
    assert out["nadir_within_limit"] is None
    assert out["load_shed_required_mw"] == pytest.approx(10.0)
    assert any("not resolved" in w for w in out["warnings"])


def test_nadir_check_still_resolved_within_the_reserve():
    out = microgrid_load_step_screen(
        5.0, 5.0, 100.0, 10.0, 20.0, governor_time_constant_s=0.5, nadir_limit_hz=59.0
    )
    assert out["nadir_within_limit"] is True


# --- Review findings on PR #8087 (critically damped envelope, RoCoF shed) ---


def _critical_deviation(h, r, d, tg, p, t):
    a2, a1, a0 = 2 * h * tg, 2 * h + d * tg, d + 1 / r
    rr = -a1 / (2 * a2)
    x_ss = -p / a0
    c1 = -x_ss
    c2 = -p / (2 * h) - rr * c1
    return x_ss + (c1 + c2 * t) * math.exp(rr * t)


def test_critically_damped_settling_passes_the_later_transient_peak():
    """|x - x_ss| crosses zero and grows again; the band shall hold from ts onward."""
    h, droop, d, tg, p = 5.0, 5.0, 60.0, 0.5, 0.1
    out = microgrid_load_step_screen(
        h, droop, 100.0, 10.0, 20.0, governor_time_constant_s=tg, load_damping_pu=d
    )
    assert out["damping_ratio"] == pytest.approx(1.0, abs=1e-9)
    ts = out["settling_time_s"]
    x_ss = out["steady_state_deviation_hz"] / 60.0
    assert _critical_deviation(h, droop / 100, d, tg, p, 0.5) != pytest.approx(x_ss, rel=0.02)
    # rel 0.0201 at ts itself: the reported time is the band edge to bisection precision.
    for t in (ts, ts + 0.5, ts + 2.0, ts + 10.0):
        assert _critical_deviation(h, droop / 100, d, tg, p, t) == pytest.approx(x_ss, rel=0.0201)


def test_rocof_shed_survives_a_reserve_shortfall():
    out = microgrid_load_step_screen(
        5.0, 5.0, 100.0, 10.0, 9.0, governor_time_constant_s=0.5, rocof_limit_hz_per_s=0.1
    )
    assert out["rocof_hz_per_s"] == pytest.approx(-0.6)
    assert out["rocof_within_limit"] is False
    # 10 MW * (1 - 0.1 / 0.6): the RoCoF needs the step cut to 1/6 of its size.
    assert out["load_shed_required_mw"] == pytest.approx(10.0 * (1.0 - 0.1 / 0.6))
    assert out["load_shed_required_mw"] > 1.0  # above the 1 MW reserve shortfall


# --- N+k at zero margin with decimal ratings (review of aceengineer-website#611) ---


def test_n_plus_k_passes_at_zero_margin_with_decimal_ratings():
    # 10.1 + 20.2 + 60.7 - 60.7 = 30.299999999999997 in binary floating point;
    # the two remaining units carry exactly the 30.3 MW load.
    r = generation_capacity_reliability([10.1, 20.2, 60.7], [0.02, 0.02, 0.02], 30.3, 1)
    assert r["n_plus_k"]["capacity_after_outage_mw"] == pytest.approx(30.3, abs=1e-12)
    assert r["n_plus_k"]["passes"] is True


def test_n_plus_k_still_fails_beyond_the_tolerance():
    r = generation_capacity_reliability([10.1, 20.2, 60.7], [0.02, 0.02, 0.02], 30.300001, 1)
    assert r["n_plus_k"]["passes"] is False


def test_fractional_unit_ratings_carry_exact_load_with_four_outages():
    r = generation_capacity_reliability([20 / 3] * 7, [0.1] * 7, 20)
    # Three units carry the load. Only five, six or seven outages lose it.
    tail = sum(math.comb(7, k) * 0.1**k * 0.9 ** (7 - k) for k in range(5, 8))
    assert r["loss_of_load_probability"] == pytest.approx(tail)
    assert r["loss_of_load_expectation_h_per_yr_constant_load"] == pytest.approx(
        1.54614
    )
    assert r["capacity_outage_table"][4]["capacity_available_mw"] == pytest.approx(
        20, abs=1e-12
    )


def test_peak_load_bounds_shortfall_hours_at_unchanged_availability():
    def hours(load):
        r = generation_capacity_reliability([50, 50], [0.02, 0.02], load)
        return r["loss_of_load_expectation_h_per_yr_constant_load"]

    # Half a year at each load has the same mean as 50 MW all year.
    varying = (hours(40) + hours(60)) / 2
    assert varying == pytest.approx(175.2)
    assert hours(50) < varying <= hours(60)
    doc = generation_capacity_reliability.__doc__
    assert "peak load" in doc and "upper bound" in doc and "unchanged" in doc


def test_shared_outages_can_lower_loss_probability():
    r = generation_capacity_reliability([50, 50], [0.02, 0.02], 90)
    # Either outage loses load. Perfectly shared outages lose it only 2% of the time.
    assert r["loss_of_load_probability"] == pytest.approx(0.0396)
    assert r["loss_of_load_probability"] > 0.02
    warning = " ".join(r["warnings"])
    assert "common-cause" in warning and "raises" not in warning


def test_added_load_example_uses_signed_per_unit_response():
    assert "p = 10/100 = 0.1 pu" in __doc__
    assert "-60p / (2 * 5) = -0.6 Hz/s" in __doc__
    assert "-60p / (0 + 1/0.05) = -0.3 Hz" in __doc__


def test_fractional_outages_share_one_row_before_accumulating():
    table = capacity_outage_table([10 / 3, 20 / 3, 10], [0.1] * 3)
    # Either the large unit alone or both smaller units lose exactly 10 MW.
    exact = 0.1 * 0.9**2 + 0.1**2 * 0.9
    # Larger outages require the large unit and at least one smaller unit.
    tail = exact + 0.1 * (1 - 0.9**2)
    assert len(table) == 7
    row, = [r for r in table if r["capacity_out_mw"] == 10]
    assert row["capacity_available_mw"] == 10
    assert row["probability"] == pytest.approx(exact)
    assert row["cumulative_probability"] == pytest.approx(tail)


@pytest.mark.parametrize(
    "ratings, half_mw",
    [
        ([1 / 3, 2 / 3, 1], 1.0),
        ([mva * 0.8 for mva in (1, 2, 3)], 2.4),
    ],
)
def test_equivalent_outages_from_thirds_and_power_factor(ratings, half_mw):
    # The largest unit alone or the smaller pair removes half the capacity.
    # The three larger outages also lose the load at half capacity.
    half = 0.1 * 0.9**2 + 0.1**2 * 0.9
    larger = 2 * 0.1**2 * 0.9 + 0.1**3
    for order in permutations(ratings):
        rows = capacity_outage_table(order, [0.1] * 3)
        assert len(rows) == 7
        assert rows[3]["capacity_out_mw"] == half_mw
        assert rows[3]["capacity_available_mw"] == half_mw
        assert rows[3]["probability"] == pytest.approx(half)
        assert rows[3]["cumulative_probability"] == pytest.approx(half + larger)
        result = generation_capacity_reliability(order, [0.1] * 3, half_mw)
        assert result["loss_of_load_probability"] == pytest.approx(larger)


def test_outage_tolerance_does_not_chain_or_decide_load_loss():
    # Adjacent single outages differ by 0.75e-9 MW, the extremes by 1.5e-9.
    # Only the largest single outage and the four multi-unit outages lose load.
    result = generation_capacity_reliability(
        [1, 1.00000000075, 1.0000000015], [0.5] * 3, load_mw=2.000000002
    )
    singles = [r for r in result["capacity_outage_table"] if 0 < r["capacity_out_mw"] < 2]
    assert [r["probability"] for r in singles] == [1 / 8, 2 / 8]
    assert result["loss_of_load_probability"] == 5 / 8


def test_sub_tolerance_outages_remain_distinct_from_no_outage():
    rows = capacity_outage_table([1e-12, 2e-12], [0.5, 0.5])
    # Three of four states lose some capacity. Only the intact state loses none.
    assert [r["capacity_out_mw"] for r in rows] == [0, 3e-12]
    assert [r["probability"] for r in rows] == [1 / 4, 3 / 4]


def test_four_unit_outages_combine_with_the_fourth_unit_up_or_down():
    ratings = [10 / 3, 20 / 3, 10, 3.2]
    rates = [0.1] * 4
    table = capacity_outage_table(ratings, rates)
    # Among the first three units, losing the 10 MW unit alone or losing
    # both fractional units removes 10 MW. Losing it with either removes more.
    ten = 0.1 * 0.9**2 + 0.1**2 * 0.9
    larger = 0.1 * (1 - 0.9**2)
    # Losing the fourth unit moves one tenth of these 10 MW outages to
    # 13.2 MW. Losing it with just one smaller unit still loses < 10 MW.
    ten_rows = [row for row in table if row["capacity_out_mw"] == 10]
    assert len(ten_rows) == 1
    assert ten_rows[0]["capacity_available_mw"] == 13.2
    assert ten_rows[0]["probability"] == pytest.approx(ten * 0.9)
    assert ten_rows[0]["cumulative_probability"] == pytest.approx(ten + larger)
    (other,) = [row for row in table if row["capacity_available_mw"] == 10]
    assert other["capacity_out_mw"] == 13.2
    assert other["probability"] == pytest.approx(ten * 0.1)
    assert other["cumulative_probability"] == pytest.approx(ten * 0.1 + larger)
    assert table[0]["cumulative_probability"] == 1
    result = generation_capacity_reliability(ratings, rates, load_mw=12)
    assert result["loss_of_load_probability"] == pytest.approx(ten * 0.1 + larger)


def test_outage_table_refuses_unreportable_installed_capacity():
    with pytest.raises(ValueError, match="unit_ratings_mw"):
        capacity_outage_table([1e308, 1e308], [0.1, 0.2])


@pytest.mark.parametrize("large", [1e16, 1e30])
def test_load_is_checked_before_rounding_outages_for_display(large):
    # The two largest outage totals round to the same float. The smaller
    # unit can still serve 1 MW, so only losing both units loses the load.
    result = generation_capacity_reliability([large, 1], [0.1, 0.2], load_mw=1)
    table = result["capacity_outage_table"]
    assert [row["capacity_out_mw"] for row in table] == [0, 1, large]
    assert table[-1]["probability"] == pytest.approx(0.1)
    assert result["n_plus_k"]["capacity_after_outage_mw"] == 1
    assert result["n_plus_k"]["passes"] is True
    assert result["loss_of_load_probability"] == pytest.approx(0.1 * 0.2)


def test_reliability_accepts_numpy_integers_and_checks_all_inputs():
    ratings = np.array([10, 20], dtype=np.int32)
    rates = np.array([1, 0], dtype=np.int32)
    result = generation_capacity_reliability(ratings, rates, np.int32(20), np.int32(1))
    assert result["loss_of_load_probability"] == 0
    assert result["n_plus_k"]["passes"] is False
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1),
                np.datetime64("2025"), 1 + 0j, "invalid"):
        with pytest.raises(ValueError, match="unit_ratings_mw"):
            capacity_outage_table([10, bad], rates)
        with pytest.raises(ValueError, match="forced_outage_rates"):
            capacity_outage_table(ratings, [bad, 0])
        with pytest.raises(ValueError, match="load_mw"):
            generation_capacity_reliability(ratings, rates, bad)
        with pytest.raises(ValueError, match="n_plus_k"):
            generation_capacity_reliability(ratings, rates, 20, bad)
    with pytest.raises(ValueError, match="forced_outage_rates"):
        capacity_outage_table(ratings, np.ma.masked_all(2))


def test_equal_decimal_outages_still_share_one_probability_row():
    table = capacity_outage_table([0.1, 0.2, 0.3], [0.5] * 3)
    # Two of eight equally likely states lose 0.3 MW.
    assert [row["probability"] for row in table if row["capacity_out_mw"] == 0.3] == [
        0.25
    ]
    assert len(table) == 7


def test_critical_envelope_takes_the_absolute_value_after_summing():
    # For the repeated pole at -4 the normalized error is |1 - 4t| exp(-4t).
    out = microgrid_load_step_screen(
        5, 5, 100, 10, 20, governor_time_constant_s=0.5, load_damping_pu=60
    )
    t = out["settling_time_s"]
    assert t == pytest.approx(1.347938, abs=1e-6)
    assert abs(1 - 4 * t) * math.exp(-4 * t) == pytest.approx(0.02)
    assert "found on the exact transient, not on a bound of it" in generation_screens.__doc__


def test_overdamped_step_can_have_an_interior_nadir():
    # Stationary point for 40s² + 62s + 23 = 0, checked against the two-state ODE.
    out = microgrid_load_step_screen(
        1, 5, 100, 10, 20, governor_time_constant_s=20, load_damping_pu=3
    )
    assert out["damping_ratio"] > 1
    assert out["time_to_nadir_s"] == pytest.approx(1.402404, abs=1e-6)
    nadir = 60 * (1 + _rk4_nadir(1, 0.05, 3, 20, 0.1, t_end=3))
    assert out["frequency_nadir_hz"] == pytest.approx(nadir, abs=1e-6)
    assert nadir < 60 * (1 - 0.1 / 23)
    assert "interior nadir" in generation_screens.__doc__


# --- After-merge read of PR #8087 (nadir shed beyond the reserve, exact settling) ---


def _brute_last_exit(h, r, d, tg, t_end, n=200_000, band=0.02):
    """Last band exit of the exact x(t), by exact discrete propagation (matrix exponential).

    State z = (x, m) for 2H x' = -D x + m - p, Tg m' = -m - x / R, unit step p = 1,
    sampled at n + 1 points on [0, t_end]; returns (last time outside, step).
    """
    from scipy.linalg import expm

    a = np.array([[-d / (2 * h), 1 / (2 * h)], [-1 / (r * tg), -1 / tg]])
    x_ss = -1.0 / (d + 1 / r)
    z_ss = np.array([x_ss, -x_ss / r])
    dt = t_end / n
    phi = expm(a * dt)
    e = -z_ss
    last = 0.0
    for k in range(1, n + 1):
        e = phi @ e
        if abs(e[0]) > band * abs(x_ss):
            last = k * dt
    return last, dt


def test_nadir_shed_kept_when_the_step_exceeds_the_reserve():
    # Nadir of the full 10 MW step: -1.96466 Hz; limit 59.5 Hz allows -0.5 Hz, so the
    # step shall fall to 10 x 0.5 / 1.96466 = 2.545 MW: shed 10 x (1 - 0.5 / 1.96466).
    out = microgrid_load_step_screen(2, 5, 100, 10, 5, governor_time_constant_s=8, nadir_limit_hz=59.5)
    assert out["frequency_nadir_deviation_hz"] == pytest.approx(-1.96466, abs=1e-5)
    assert out["load_shed_required_mw"] == pytest.approx(7.455025, abs=1e-6)
    assert out["nadir_within_limit"] is None
    # The post-shed step (2.545 MW, within the 5 MW reserve) has its nadir at the limit.
    post = microgrid_load_step_screen(
        2, 5, 100, 10 - out["load_shed_required_mw"], 5,
        governor_time_constant_s=8, nadir_limit_hz=59.5,
    )
    assert post["frequency_nadir_hz"] == pytest.approx(59.5, abs=1e-9)
    assert post["load_shed_required_mw"] == pytest.approx(0.0, abs=1e-9)


@pytest.mark.parametrize("reserve", [10.0 - 1e-12, 10.0, 10.0 + 1e-12, math.nextafter(10.0, 0.0)])
def test_nadir_shed_has_no_jump_at_the_reserve_threshold(reserve):
    out = microgrid_load_step_screen(
        2, 5, 100, 10, reserve, governor_time_constant_s=8, nadir_limit_hz=59.5
    )
    assert out["load_shed_required_mw"] == pytest.approx(7.455025, abs=1e-6)


def test_reserve_shed_governs_when_the_nadir_shed_is_smaller():
    # Reserve 1 MW: shortfall 9 MW exceeds the 7.455 MW nadir shed.
    out = microgrid_load_step_screen(2, 5, 100, 10, 1, governor_time_constant_s=8, nadir_limit_hz=59.5)
    assert out["load_shed_required_mw"] == pytest.approx(9.0)


@pytest.mark.parametrize(
    "h, droop, d, tg",
    [
        (5.0, 5.0, 0.0, 0.1249),  # zeta 1.0004
        (5.0, 5.0, 0.0, 0.1250),  # zeta 1 (critical branch)
        (5.0, 5.0, 0.0, 0.1251),  # zeta 0.9996
        (5.0, 5.0, 0.0, 0.1240),  # zeta 1.004
        (5.0, 5.0, 0.0, 0.12488),  # zeta 1.00096
        (5.0, 5.0, 0.0, 0.12512),  # zeta 0.99904
        (5.0, 5.0, 60.0 + 1e-6, 0.5),  # zeta 1 + 6e-9
        (5.0, 5.0, 60.0 - 1e-6, 0.5),  # zeta 1 - 6e-9
        (3.0, 4.0, 0.0, 40.0),  # zeta 0.0387
        (3.0, 4.0, 2.0, 0.05),  # zeta 1.072
        (5.0, 5.0, 2.0, 0.05),  # zeta 1.52
        (2.0, 5.0, 0.0, 8.0),  # zeta 0.25
    ],
)
def test_settling_time_is_the_exact_last_band_exit(h, droop, d, tg):
    out = microgrid_load_step_screen(
        h, droop, 100.0, 10.0, 20.0, governor_time_constant_s=tg, load_damping_pu=d
    )
    ts = out["settling_time_s"]
    # 2.1 ts: no sample falls exactly on ts, where rounding decides the side.
    last, dt = _brute_last_exit(h, droop / 100, d, tg, t_end=2.1 * ts)
    assert last <= ts <= last + dt + 1e-9 * ts


def test_near_critical_response_is_outside_the_band_just_before_ts():
    # Tg 0.1251 s, H 5 s, 5 % droop: zeta 0.9996; the true exit is 1.29720 s.
    h, r, tg, p = 5.0, 0.05, 0.1251, 0.1
    out = microgrid_load_step_screen(h, 5.0, 100.0, 10.0, 20.0, governor_time_constant_s=tg)
    ts = out["settling_time_s"]
    assert ts == pytest.approx(1.29720, abs=1e-5)
    x_ss = out["steady_state_deviation_hz"] / 60.0
    assert _exact_deviation(h, r, 0.0, tg, p, ts - 1e-3) != pytest.approx(x_ss, rel=0.02)
    assert _exact_deviation(h, r, 0.0, tg, p, ts + 1e-3) == pytest.approx(x_ss, rel=0.02)


def test_settling_time_does_not_depend_on_the_step_size():
    base = microgrid_load_step_screen(2, 5, 100, 10, 20, governor_time_constant_s=8)
    tiny = microgrid_load_step_screen(2, 5, 100, 1e-300, 20, governor_time_constant_s=8)
    assert base["settling_time_s"] == pytest.approx(90.46553, abs=1e-5)
    assert tiny["settling_time_s"] == base["settling_time_s"]


_LOAD_STEP_ARGS = dict(
    inertia_constant_h_s=5.0, droop_pct=5.0, system_mva=100.0, step_load_mw=10.0,
    spinning_reserve_mw=20.0, governor_time_constant_s=0.5, load_damping_pu=0.0,
    nominal_frequency_hz=60.0, nadir_limit_hz=59.0, rocof_limit_hz_per_s=1.0,
)


@pytest.mark.parametrize("name", list(_LOAD_STEP_ARGS))
@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(False),
        np.timedelta64(5, "s"),
        np.datetime64("2026-01-01"),
        np.ma.masked,
        np.ma.array(5.0, mask=True),
        1 + 0j,
        "5",
        "five",
        __import__("datetime").timedelta(seconds=5),
        __import__("datetime").datetime(2026, 1, 1),
    ],
    ids=lambda v: type(v).__name__,
)
def test_load_step_refuses_non_real_inputs(name, bad):
    with pytest.raises(TypeError):
        microgrid_load_step_screen(**{**_LOAD_STEP_ARGS, name: bad})


@pytest.mark.parametrize("name", list(_LOAD_STEP_ARGS))
@pytest.mark.parametrize("bad", [float("nan"), np.float64("nan"), float("inf"), -float("inf")])
def test_load_step_refuses_non_finite_inputs(name, bad):
    with pytest.raises(ValueError, match="finite"):
        microgrid_load_step_screen(**{**_LOAD_STEP_ARGS, name: bad})


@pytest.mark.parametrize(
    "name", ["inertia_constant_h_s", "droop_pct", "system_mva", "step_load_mw", "spinning_reserve_mw"]
)
def test_load_step_refuses_none_for_required_inputs(name):
    with pytest.raises(TypeError):
        microgrid_load_step_screen(**{**_LOAD_STEP_ARGS, name: None})


@pytest.mark.parametrize("limit", [0.0, -1.0, 60.0, 61.0])
def test_nadir_limit_outside_zero_to_nominal_is_refused(limit):
    with pytest.raises(ValueError):
        microgrid_load_step_screen(**{**_LOAD_STEP_ARGS, "nadir_limit_hz": limit})


def test_load_step_accepts_numpy_integers_and_floats():
    ints = {k: np.int64(round(v)) if float(v).is_integer() else np.float32(v) for k, v in _LOAD_STEP_ARGS.items()}
    ints["governor_time_constant_s"] = np.float64(0.5)
    out = microgrid_load_step_screen(**ints)
    ref = microgrid_load_step_screen(**_LOAD_STEP_ARGS)
    assert out["frequency_nadir_deviation_hz"] == ref["frequency_nadir_deviation_hz"]
    assert out["settling_time_s"] == ref["settling_time_s"]
