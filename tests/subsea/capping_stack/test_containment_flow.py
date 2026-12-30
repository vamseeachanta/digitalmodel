# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Hand-solvable operating points and explicit staged transient bounds."""

import math

import numpy as np
import pytest


def case_inputs():
    """Construct a PI/vertical-lift/choke case entirely in SI units."""
    from digitalmodel.subsea.capping_stack.containment_flow import linear_inflow

    # Head=1000 Pa; p_res=11000 Pa; q=1e-4*(11000-p_bottom).
    # Choke q=0.01*sqrt(p_wh); q=0.5 gives p_wh=2500 Pa,
    # but q=0.5 implies p_bottom=6000 Pa. Actual root is evaluated below.
    return dict(inflow=lambda p: linear_inflow(p, 11000, 1e-4),
                reservoir_pressure=11000.0, column_density=1000.0,
                vertical_depth=1.0, gravity=1.0,
                bore_length=1.0, bore_diameter=1.0, friction_factor=0.0,
                outlet_pressure=0.0, choke_capacity=lambda p: 0.01*math.sqrt(p))


def test_linear_vogel_and_gas_inflow_numerical_behaviour():
    from digitalmodel.subsea.capping_stack.containment_flow import (
        linear_inflow, vogel_inflow, gas_backpressure_inflow,
    )

    assert linear_inflow(5e6, 10e6, 1e-8) == 0.05
    assert vogel_inflow(5e6, 10e6, 0.1) == pytest.approx(0.07)
    assert gas_backpressure_inflow(5e6, 10e6, 1e-15, 1.0) == pytest.approx(0.075)
    assert linear_inflow(11e6, 10e6, 1e-8) == 0
    assert vogel_inflow(10e6, 10e6, 0.1) == 0
    with pytest.raises(ValueError):
        gas_backpressure_inflow(5e6, 10e6, 1e-15, 0.1)


def test_ipr_vlp_choke_intersection_by_hand():
    from digitalmodel.subsea.capping_stack.containment_flow import solve_operating_point

    result = solve_operating_point(opening=1.0, **case_inputs())
    # q=1-1e-4*p_wh and p_wh=(q/0.01)^2 -> q^2+q-1=0.
    expected = (math.sqrt(5) - 1) / 2
    assert result.flow_rate_m3_s == pytest.approx(expected, abs=1e-10)
    assert result.wellhead_pressure_pa == pytest.approx((expected / 0.01)**2)
    assert result.bottomhole_pressure_pa == pytest.approx(result.wellhead_pressure_pa+1000)
    assert result.ipr_residual_m3_s == pytest.approx(0, abs=1e-10)
    assert result.choke_residual_m3_s == pytest.approx(0, abs=1e-10)


def test_bore_friction_reduces_rate_and_has_expected_darcy_drop():
    from digitalmodel.subsea.capping_stack.containment_flow import solve_operating_point

    inputs = case_inputs()
    free = solve_operating_point(opening=1.0, **inputs)
    inputs["friction_factor"] = 0.1
    resisted = solve_operating_point(opening=1.0, **inputs)
    area = math.pi / 4
    expected_drop = 0.1 * 1000 * (resisted.flow_rate_m3_s / area)**2 / 2
    assert resisted.flow_rate_m3_s < free.flow_rate_m3_s
    assert resisted.bottomhole_pressure_pa - resisted.wellhead_pressure_pa == pytest.approx(
        1000+expected_drop
    )


def test_choked_valve_relation_composes_with_operating_point():
    from digitalmodel.subsea.capping_stack.containment_flow import solve_operating_point
    from digitalmodel.subsea.hipps.valve_sizing import liquid_capacity

    inputs = case_inputs()
    inputs["choke_capacity"] = lambda p: liquid_capacity(
        coefficient=0.01, p_upstream=p, p_downstream=0,
        specific_gravity=1, unit_constant=1, piping_factor=1,
        recovery_factor=0.5, critical_pressure_ratio=1, vapor_pressure=0,
    ).rate
    result = solve_operating_point(opening=1.0, **inputs)
    # Choked q=0.005*sqrt(p_wh), so 4*q^2+q-1=0.
    expected = (math.sqrt(17)-1)/8
    assert result.flow_rate_m3_s == pytest.approx(expected, abs=1e-10)


def test_staged_peak_not_terminal_pressure_feeds_containment():
    from digitalmodel.subsea.capping_stack.containment_flow import staged_shut_in

    result = staged_shut_in(
        time_s=[0, 1, 2], openings=[1, 0.5, 0],
        transient_pressure_allowance_pa=[0, 20000, 0],
        rated_working_pressure=15000, **case_inputs(),
    )
    assert result.stages[-1].flow_rate_m3_s == 0
    assert result.stages[-1].wellhead_pressure_pa == pytest.approx(10000)
    assert result.terminal_containment.is_contained
    assert result.peak_pressure_pa > 20000
    assert result.peak_containment.siwhp == pytest.approx(result.peak_pressure_pa)
    assert not result.peak_containment.is_contained
    assert result.peak_time_s == 1


def test_staging_requires_actual_shut_in_and_ordered_history():
    from digitalmodel.subsea.capping_stack.containment_flow import staged_shut_in

    with pytest.raises(ValueError):
        staged_shut_in(time_s=[0, 1], openings=[1, 0.5],
                      transient_pressure_allowance_pa=[0, 0],
                      rated_working_pressure=15000, **case_inputs())
    with pytest.raises(ValueError):
        staged_shut_in(time_s=[1, 0], openings=[1, 0],
                      transient_pressure_allowance_pa=[0, 0],
                      rated_working_pressure=15000, **case_inputs())


@pytest.mark.parametrize("field,value", [("column_density", float("nan")),
                                         ("friction_factor", -1.0),
                                         ("opening", 1.1)])
def test_operating_point_rejects_invalid_inputs(field, value):
    from digitalmodel.subsea.capping_stack.containment_flow import solve_operating_point

    inputs = dict(case_inputs(), opening=1.0)
    inputs[field] = value
    with pytest.raises(ValueError):
        solve_operating_point(**inputs)


def test_outlet_above_static_wellhead_prevents_forward_flow():
    from digitalmodel.subsea.capping_stack.containment_flow import solve_operating_point

    inputs = case_inputs()
    inputs["outlet_pressure"] = 12000.0
    result = solve_operating_point(opening=1.0, **inputs)
    assert result.flow_rate_m3_s == 0
    assert result.wellhead_pressure_pa == 10000


def test_nonfinite_capacity_fails_closed():
    from digitalmodel.subsea.capping_stack.containment_flow import solve_operating_point

    inputs = case_inputs()
    inputs["choke_capacity"] = lambda p: float("nan")
    with pytest.raises(ValueError):
        solve_operating_point(opening=1.0, **inputs)


def transient_case():
    """Construct an elastic single-density well with a measured-input form."""
    from digitalmodel.subsea.capping_stack.containment_flow import linear_inflow
    from digitalmodel.subsea.capping_stack.containment_capacity import G

    reservoir = 10e6 + 1000 * G * 1000
    return dict(inflow=lambda p: linear_inflow(p, reservoir, 1e-6),
                reservoir_pressure=reservoir, column_density=1000.0,
                vertical_depth=1000.0, gravity=G,
                bore_length=1000.0, bore_diameter=0.2, friction_factor=0.0,
                outlet_pressure=1e6,
                choke_capacity=lambda p: 1e-5*math.sqrt(max(p-1e6, 0)))


def test_native_shut_in_computes_peak_and_feeds_pressure_check():
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    result = transient_shut_in(
        time_s=[0, 0.01], openings=[1, 0], acoustic_speed=1000,
        cells=20, duration=8, reverse_productivity=1e-6,
        rated_working_pressure=10.5e6, **transient_case(),
    )
    assert result.peak_pressure_pa > 10.5e6
    assert result.peak_containment.siwhp == pytest.approx(result.peak_pressure_pa)
    assert not result.peak_containment.is_contained
    assert result.terminal_containment.siwhp == pytest.approx(10e6)
    assert result.terminal_containment.is_contained
    assert result.flow_rate_m3_s[0] > 0
    assert result.flow_rate_m3_s[-1] == 0


def test_native_first_step_matches_joukowsky_at_valve():
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    inputs = transient_case()
    result = transient_shut_in(
        time_s=[0, 0.01], openings=[1, 0], acoustic_speed=1000,
        cells=20, duration=2, reverse_productivity=1e-6,
        rated_working_pressure=20e6, **inputs,
    )
    velocity = result.flow_rate_m3_s[0] / (math.pi * inputs["bore_diameter"]**2 / 4)
    expected_rise = inputs["column_density"] * 1000 * velocity
    # Full closure at 0.01 s, well before the 2L/a = 2 s reflection.
    closed = min(range(len(result.time_s)), key=lambda i: abs(result.time_s[i] - 0.01))
    assert result.time_s[closed] == pytest.approx(0.01)
    assert result.wellhead_pressure_pa[closed] - result.wellhead_pressure_pa[0] == pytest.approx(
        expected_rise, rel=0.05
    )


def test_native_finite_closure_and_grid_refinement():
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    common = dict(time_s=[0, 4, 8], openings=[1, 0.5, 0],
                  acoustic_speed=1000, duration=10, reverse_productivity=1e-6,
                  rated_working_pressure=20e6, **transient_case())
    coarse = transient_shut_in(cells=20, **common)
    fine = transient_shut_in(cells=40, **common)
    assert fine.peak_pressure_pa == pytest.approx(coarse.peak_pressure_pa, rel=0.02)
    assert coarse.flow_rate_m3_s[-1] == 0
    assert 9e6 < coarse.wellhead_pressure_pa[-1] < 11e6


def test_native_open_state_preserves_steady_friction_solution():
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    inputs = transient_case()
    inputs["friction_factor"] = 0.02
    result = transient_shut_in(
        time_s=[0, 2, 4], openings=[1, 1, 0], acoustic_speed=1000,
        cells=20, duration=6, reverse_productivity=1e-6,
        rated_working_pressure=20e6, **inputs,
    )
    # The first two seconds hold the valve fully open.
    assert result.wellhead_pressure_pa[:40] == pytest.approx(
        [result.wellhead_pressure_pa[0]]*40, rel=1e-8
    )
    assert result.flow_rate_m3_s[:40] == pytest.approx(
        [result.flow_rate_m3_s[0]]*40, rel=1e-8
    )


@pytest.mark.parametrize("key,value", [("cells", 1), ("reverse_productivity", -1),
                                      ("duration", 0.001)])
def test_native_transient_rejects_invalid_grid_or_boundary(key, value):
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    inputs = dict(time_s=[0, 0.01], openings=[1, 0], acoustic_speed=1000,
                  cells=20, duration=2, reverse_productivity=1e-6,
                  rated_working_pressure=20e6, **transient_case())
    inputs[key] = value
    with pytest.raises(ValueError):
        transient_shut_in(**inputs)


def _linear_well(length, reservoir, outlet, gain, **history):
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    area = math.pi * 0.1**2 / 4
    pi = 9 * area / 1e6
    return transient_shut_in(
        **history, reservoir_pressure=reservoir, column_density=1000, gravity=9.80665,
        vertical_depth=length, bore_length=length, bore_diameter=0.1, friction_factor=0,
        acoustic_speed=1000, rated_working_pressure=34.5e6, outlet_pressure=outlet,
        reverse_productivity=pi, inflow=lambda p: pi * max(reservoir - p, 0),
        choke_capacity=lambda p: gain * area * (p - outlet) / 1e6,
    )


def test_closure_knot_captures_reflected_peak():
    result = _linear_well(1000, 37.80665e6, 18e6, 1, time_s=[0, 2.25],
                          openings=[1, 0], cells=2, duration=3)
    # Return at 2L/a = 2 s, reflection (1-9)/(1+9), valve opening 8/9 at 0.25 s.
    assert result.peak_time_s == 2.25
    assert result.peak_pressure_pa == pytest.approx((27 + 9 - 1.6 * 9 / 17) * 1e6)
    assert not result.peak_containment.is_contained


def test_positive_formation_intersection_with_negative_zero_flow_trial():
    result = _linear_well(200, 7.96133e6, 0.5e6, 2, time_s=[0, 0.1, 0.2],
                          openings=[1, 1, 0], cells=20, duration=0.2)
    # PI times 1 MPa drawdown equals choke flow at 4.5 MPa differential.
    assert result.flow_rate_m3_s[:11] == pytest.approx([9 * math.pi * 0.1**2 / 4] * 11)
    assert result.wellhead_pressure_pa[:11] == pytest.approx([5e6] * 11)


def test_unresolved_knot_withholds_peak():
    with pytest.raises(ValueError, match="closure knot"):
        _linear_well(1000, 37.80665e6, 18e6, 1, time_s=[0, 2.251],
                     openings=[1, 0], cells=2, duration=3)


def _peak_between_knots(cells):
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    area = math.pi * 0.1**2 / 4
    pi = 3 * area / 1e6
    return transient_shut_in(
        time_s=[0, 0.1, 0.5], openings=[1, 0.2, 0], acoustic_speed=1000, cells=cells,
        duration=0.5, reverse_productivity=pi, rated_working_pressure=10e6,
        reservoir_pressure=8661330, outlet_pressure=3e6, vertical_depth=200,
        bore_length=200, bore_diameter=0.1, column_density=1000, gravity=9.80665,
        friction_factor=0, inflow=lambda p: pi * max(8661330 - p, 0),
        choke_capacity=lambda p: 8 * area * (p - 3e6) / 1e6,
    )


@pytest.mark.parametrize("cells", [2, 4, 20])
def test_peak_between_knots_is_grid_resolved(cells):
    result = _peak_between_knots(cells)
    # Characteristic value at 0.47 s: 3 + 8.08165728 / 1.12 = 10.215765 MPa.
    # The 2-cell grid alone samples 9.598 MPa at 0.5 s and would pass.
    assert result.peak_pressure_pa == pytest.approx(10.215765e6, rel=2e-4)
    assert 0.46 < result.peak_time_s < 0.48
    assert not result.peak_containment.is_contained


def _closing_peak(cells, *, time_s=(0, 0.1, 0.5), openings=(1, 0.12, 0), rating=11.25e6):
    """Lossless well with dimensionless productivity 3 and choke gain 25."""
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    area = math.pi * 0.1**2 / 4
    pi = 3 * area / 1e6
    return transient_shut_in(
        time_s=time_s, openings=openings, acoustic_speed=1000, cells=cells,
        duration=time_s[-1], reverse_productivity=pi, rated_working_pressure=rating,
        reservoir_pressure=8661330, outlet_pressure=3e6, vertical_depth=200,
        bore_length=200, bore_diameter=0.1, column_density=1000, gravity=9.80665,
        friction_factor=0, inflow=lambda p: pi * max(8661330 - p, 0),
        choke_capacity=lambda p: 25 * area * (p - 3e6) / 1e6,
    )


@pytest.mark.parametrize("cells", [2, 4, 8, np.int32(2), 20])
def test_coarse_grids_that_agree_cannot_pass_a_missed_peak(cells):
    result = _closing_peak(cells)
    # Characteristic value at 0.491 s: 3 + 8.979969 / 1.0675 = 11.412149 MPa.
    assert result.peak_pressure_pa == pytest.approx(11.412149e6, rel=1e-4)
    assert 0.489 < result.peak_time_s < 0.493
    assert not result.peak_containment.is_contained


def test_hold_and_close_withholds_unresolved_reflected_peak():
    # At 0.4056875 s the opening is 0.0027. One round trip (0.4 s)
    # earlier it was 0.1992. Work in MPa above the 3 MPa outlet.
    incident = (1 + 25) * 3 * (6.7 - 3) / (3 + 25)
    reflected = incident * (1 - 25 * 0.1992) / (1 + 25 * 0.1992)
    returning = (2 * 3 * (6.7 - 3) + (1 - 3) * reflected) / (1 + 3)
    assert 3 + returning / (1 + 25 * 0.0027) > 11.25
    # The first three grids all report the same lower peak at full closure.
    with pytest.raises(ValueError, match="not grid-resolved"):
        _closing_peak(32, time_s=[0, 0.00625, 0.38125, 0.40625],
                      openings=[1, 0.12, 0.12, 0])


def test_peak_agreement_inside_tolerance_cannot_hide_a_rating_crossing():
    # At 0.491 s the same pair of openings gives 11.412149 MPa. The
    # 256-cell peak of 11.411958 MPa still falls below this test rating.
    result = _closing_peak(np.int32(2), rating=11.412e6)
    assert result.peak_pressure_pa > 11.412e6
    assert not result.peak_containment.is_contained


def test_transient_withholds_pass_inside_remaining_grid_change():
    # The 512-cell grid samples 11.412144 MPa, still below the value at 0.491 s.
    with pytest.raises(ValueError, match="not grid-resolved"):
        _closing_peak(2, rating=11.412145e6)


@pytest.mark.parametrize("rating,contained", [(7e6, False), (7.03e6, True)])
def test_reflected_inflow_slope_change_between_samples(rating, contained):
    """The synthetic lossless well changes productivity between closure knots."""
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    area = math.pi * 0.1**2 / 4
    result = transient_shut_in(
        time_s=[0, 0.1, 0.4, 0.5], openings=[1, 0.6, 0.12, 0],
        cells=np.int32(32), duration=0.5, acoustic_speed=1000,
        reverse_productivity=9 * area / 1e6, rated_working_pressure=rating,
        reservoir_pressure=5704330, outlet_pressure=1e6, vertical_depth=200,
        bore_length=200, bore_diameter=0.1, column_density=1000, gravity=9.80665,
        friction_factor=0,
        inflow=lambda p: area * max(0, min(9 * (5704330 - p), 9264330 - p)) / 1e6,
        choke_capacity=lambda p: 5 * area * max(0, min(1, (p - 1e6) / 1e6)),
    )
    # Ghidaoui et al. (2005), eqs. 63–72, with zero loss. In MPa, the
    # branches meet at (9*5.70433 - 9.26433)/8 = 5.25933, Zq = 4.005.
    # Opening 4.005/5 occurs at 0.04975 s. One round trip later the
    # opening is 1.2*(0.5 - 0.44975) = 0.0603 and p = 7.303 - 5*0.0603.
    # Just before the turn p rises at 6 MPa/s. At the preceding 512-cell
    # sample (0.449609375 s) it already exceeds the lower rating.
    assert result.peak_containment.is_contained is contained
    assert result.peak_time_s == pytest.approx(0.449609375)
    expected = 7_001_500 - 6e6 * (0.44975 - 0.449609375)
    assert result.peak_pressure_pa == pytest.approx(expected, rel=1e-12)


def test_transient_accepts_paired_numpy_histories():
    result = _linear_well(1000, 37.80665e6, 18e6, 1, time_s=np.array([0, 2.25]),
                          openings=np.array([1, 0], dtype=np.int32), cells=2, duration=3)
    assert result.peak_pressure_pa == pytest.approx((27 + 9 - 1.6 * 9 / 17) * 1e6)


@pytest.mark.parametrize("callback", ["inflow", "choke_capacity"])
def test_transient_refuses_boolean_callback_rates(callback):
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    inputs = transient_case()
    inflow = inputs["inflow"]
    if callback == "inflow":
        inputs[callback] = lambda p: False if p == inputs["reservoir_pressure"] else inflow(p)
    else:
        inputs[callback] = lambda p: np.bool_(True)
    with pytest.raises(TypeError, match="callback_rate"):
        transient_shut_in(time_s=[0, 0.01], openings=[1, 0], acoustic_speed=1000,
                          cells=20, duration=2, reverse_productivity=1e-6,
                          rated_working_pressure=20e6, **inputs)


def test_staged_shut_in_refuses_boolean_well_input():
    from digitalmodel.subsea.capping_stack.containment_flow import staged_shut_in

    inputs = transient_case()
    inputs["bore_diameter"] = True
    with pytest.raises(TypeError):
        staged_shut_in(time_s=[0, 1], openings=[1, 0],
                       transient_pressure_allowance_pa=[0, 0],
                       rated_working_pressure=20e6, **inputs)


def test_unconverged_peak_is_withheld(monkeypatch):
    from digitalmodel.subsea.capping_stack import containment_flow

    monkeypatch.setattr(containment_flow, "PEAK_GRID_HALVINGS", 2)
    monkeypatch.setattr(containment_flow, "PEAK_MIN_CELLS", 2)
    with pytest.raises(ValueError, match="not grid-resolved"):
        _peak_between_knots(2)


@pytest.mark.parametrize("key,value", [
    ("cells", True), ("cells", np.bool_(True)), ("cells", np.timedelta64(20)),
    ("cells", 20.5), ("cells", "20"), ("cells", None),
    ("acoustic_speed", float("nan")), ("acoustic_speed", np.timedelta64(1000)),
    ("acoustic_speed", 1000 + 0j), ("duration", None), ("duration", np.ma.masked),
    ("reverse_productivity", True), ("rated_working_pressure", np.datetime64("2026")),
    ("time_s", [0, True]), ("time_s", [0, float("nan")]), ("openings", [1, np.bool_(False)]),
    ("openings", [1.5, 0]), ("openings", [None, 0]),
    ("openings", [np.ma.array(1, mask=True), 0]),
    ("bore_diameter", True), ("gravity", True), ("column_density", np.bool_(True)),
    ("vertical_depth", True), ("bore_length", np.timedelta64(1000)),
    ("reservoir_pressure", None), ("outlet_pressure", "1e6"), ("friction_factor", 0j),
])
def test_transient_input_domain(key, value):
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    inputs = dict(time_s=[0, 0.01], openings=[1, 0], acoustic_speed=1000,
                  cells=20, duration=2, reverse_productivity=1e-6,
                  rated_working_pressure=20e6, **transient_case())
    inputs[key] = value
    with pytest.raises((TypeError, ValueError)):
        transient_shut_in(**inputs)


def test_numpy_integer_cells_accepted():
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    common = dict(time_s=[0, 0.01], openings=[1, 0], acoustic_speed=1000,
                  duration=2, reverse_productivity=1e-6,
                  rated_working_pressure=20e6, **transient_case())
    assert transient_shut_in(cells=np.int32(20), **common).peak_pressure_pa == (
        transient_shut_in(cells=20, **common).peak_pressure_pa)


@pytest.mark.parametrize("rating", [7e6, 11e6])
def test_unresolved_three_segment_reflection_is_withheld_at_any_rating(rating):
    from digitalmodel.subsea.capping_stack.containment_flow import transient_shut_in

    area = math.pi * 0.1**2 / 4

    def supply(p):
        x = (p - 1_961_330) / 1e6
        rate = min((17.5 - x) / 3, 3 * (5 - x)) if x < 3.75 else 7.5 - x
        return area * max(0, rate)

    # Lossless characteristics in MPa. With p + Zq = 2.5 + 5, opening
    # 7/8 sends 7.5 - 2*5*7/8 = -1.25 to the formation. At the turn,
    # x = (9*5 - 17.5)/8 and Zq = x + 1.25. Their sum reaches the
    # closed wellhead at 2L/a + (1/32)/8 = 2 + 1/256 seconds.
    x = (9 * 5 - 17.5) / 8
    expected = (2 * x + 1.25) * 1e6
    inputs = dict(
        time_s=[0, 1 / 32], openings=[1, 0], duration=2.125, acoustic_speed=1000,
        reverse_productivity=area / 1e6, rated_working_pressure=rating,
        reservoir_pressure=9_461_330, outlet_pressure=1e6, vertical_depth=200,
        bore_length=1000, bore_diameter=0.1, column_density=1000,
        gravity=9.80665, friction_factor=0, inflow=supply,
        choke_capacity=lambda p: 5 * area * min(1, max(0, (p - 1e6) / 1e6)),
    )
    with pytest.raises(ValueError, match="not grid-resolved"):
        transient_shut_in(cells=np.int32(32), **inputs)
    result = transient_shut_in(cells=64, **inputs)
    assert result.peak_pressure_pa == pytest.approx(expected)
    assert result.peak_time_s == pytest.approx(2 + 1 / 256)
