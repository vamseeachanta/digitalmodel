"""Hand checks for a single-tug tow. Inputs are synthetic and in SI units."""

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.marine_operations.towing import (
    Flow,
    DriftForce,
    Towline,
    TowEquipment,
    assess_configuration,
    check_bollard_pull,
    check_towing_gear,
    drift_force,
    optimize_tow,
    simulate_tow,
    solve_towline,
)

EQUIPMENT = TowEquipment(
    continuous_bp_n=200_000,
    efficiency=0.8,
    towline_mbl_n=650_000,
    bridle_leg_ulc_n=800_000,
)
NO_DRAG = Flow((0, 0), 0, 0)


def test_river_tow_worked_example():
    loads = drift_force(
        current=Flow((-2, 0), 60, 1),
        wind=Flow((-10, 0), 100, 1),
        water_density_kg_m3=1000,
    )
    assert loads.current_n == (-120_000, 0)
    # Default air 1.222 kg/m3: 0.5 x 1.222 x 10^2 x 100 = 6,110 N.
    assert loads.wind_n == (-6_110, 0)
    pull = check_bollard_pull(
        continuous_bp_n=EQUIPMENT.continuous_bp_n,
        efficiency=EQUIPMENT.efficiency,
        required_pull_n=loads.resultant_n,
    )
    assert pull.adequate
    assert pull.required_bp_n == pytest.approx(157_637.5)
    assert pull.margin_n == pytest.approx(33_890)

    # 100 m cannot span 140 m. 200 m sags too far. 70° is outside the
    # normal range. Of the remaining angles, 60° uses the shortest legs.
    best = optimize_tow(
        equipment=EQUIPMENT,
        horizontal_pull_n=loads.resultant_n,
        weight_n_m=200,
        lengths_m=[200, 100, 150],
        apex_angles_deg=iter([45, 60, 70, 50]),
        padeye_spacing_m=12,
        min_span_m=140,
        max_sag_m=7,
        minimum_safety_factor=3,
        dynamic_factor=1.3,
    )
    assert best.towline.length_m == 150
    assert best.apex_angle_deg == 60
    assert best.total_length_m == pytest.approx(174)
    assert best.towline.span_m == pytest.approx(149.648542)
    assert best.towline.sag_m == pytest.approx(4.444726)
    # Each support carries 15 kN of line weight.
    design = 1.3 * math.hypot(126_110, 15_000)
    assert best.design_line_tension_n == pytest.approx(design)
    assert best.design_leg_tension_n == pytest.approx(design / math.sqrt(3))
    assert best.line_safety_factor == pytest.approx(650_000 / design)
    assert best.leg_safety_factor == pytest.approx(800_000 * math.sqrt(3) / design)

    # Losing 20% of the line rating fails the gear rule even though the
    # project safety factor against this particular load still exceeds 3.
    smaller = replace(EQUIPMENT, towline_mbl_n=520_000)
    assert smaller.towline_mbl_n / design > 3
    assert not check_towing_gear(smaller).towline_ok

    stronger_current = drift_force(
        current=Flow((-2.5, 0), 60, 1),
        wind=Flow((-10, 0), 100, 1),
        water_density_kg_m3=1000,
    )
    overload = check_bollard_pull(
        continuous_bp_n=EQUIPMENT.continuous_bp_n,
        efficiency=EQUIPMENT.efficiency,
        required_pull_n=stronger_current.resultant_n,
    )
    assert not overload.adequate
    assert overload.margin_n == pytest.approx(-33_610)


def test_axial_drag_agrees_with_existing_hull_load_model():
    from digitalmodel.hydrodynamics.models import VesselProperties
    from digitalmodel.hydrodynamics.ocimf_loading import OCIMFLoading

    barge = VesselProperties("Barge", 80, 24, 2.5, 4000, frontal_wind_area=100)
    model = OCIMFLoading()
    # Use the same axial coefficient assumptions and positive force axis.
    load = drift_force(
        current=Flow((2, 0), 60, 0.55),
        wind=Flow((10, 0), 100, 0.85),
        air_density_kg_m3=1.225,
    )
    assert load.wind_n[0] == pytest.approx(model.wind_load(barge, 10)["Fx_surge_N"])
    assert load.current_n[0] == pytest.approx(
        model.current_load(barge, 2)["Fx_surge_N"]
    )


def test_signed_loads_use_relative_velocity_and_vector_sum():
    loads = drift_force(
        current=Flow((4, -4), 2, 1),
        wind=Flow((-9, 0), 10, 1),
        water_density_kg_m3=1000,
        air_density_kg_m3=1,
        tow_velocity_m_s=(1, 0),
        wave_drift_n=(-11_500, 16_000),
    )
    assert loads.current_n == (15_000, -20_000)
    assert loads.wind_n == (-500, 0)
    assert loads.total_n == (3000, -4000)
    assert loads.resultant_n == 5000


@pytest.mark.parametrize("demand, adequate", [(0, True), (80, True), (81, False)])
def test_effective_pull_limit(demand, adequate):
    check = check_bollard_pull(
        continuous_bp_n=100, efficiency=0.8, required_pull_n=demand
    )
    assert check.adequate is adequate
    assert check.margin_n == 80 - demand


def test_level_catenary_from_pull_and_span():
    # 5-12-13 kN end-force triangle. a = 120 m, exp(span / 2a) = 3/2.
    span = 240 * math.log(1.5)
    for boundary in ({"horizontal_pull_n": 12_000}, {"span_m": span}):
        line = solve_towline(length_m=100, weight_n_m=100, **boundary)
        assert line.span_m == pytest.approx(span)
        assert line.horizontal_pull_n == pytest.approx(12_000)
        assert line.sag_m == pytest.approx(10)
        assert line.apex_tension_n == pytest.approx(13_000)
        assert line.tug_tension_n == pytest.approx(13_000)
        assert line.point_at(50) == pytest.approx((span / 2, -10))


@pytest.mark.parametrize("rise", [4, -4, 35, -35, 40, -40])
def test_unequal_supports_close_force_and_geometry(rise):
    line = solve_towline(
        length_m=100, weight_n_m=100, rise_m=rise, horizontal_pull_n=12_000
    )
    assert line.apex_vertical_n + line.tug_vertical_n == pytest.approx(10_000)
    assert line.point_at(0) == (0, 0)
    assert line.point_at(100) == pytest.approx((line.span_m, rise))
    assert line.tug_tension_n - line.apex_tension_n == pytest.approx(100 * rise)
    assert line.span_m == pytest.approx(
        120
        * (
            math.asinh(line.tug_vertical_n / 12_000)
            + math.asinh(line.apex_vertical_n / 12_000)
        )
    )
    # The low point crosses the lower end at sqrt(120² + 100²) - 120 m.
    if abs(rise) > math.hypot(120, 100) - 120:
        assert line.sag_m == 0
    else:
        assert line.sag_m == pytest.approx(
            (min(line.apex_tension_n, line.tug_tension_n) - 12_000) / 100
        )


@pytest.mark.parametrize(
    "boundary",
    [
        {},
        {"span_m": 100},
        {"span_m": 99, "rise_m": 20},
        {"horizontal_pull_n": 0},
        {"horizontal_pull_n": 10, "span_m": 90},
        {"horizontal_pull_n": 10, "rise_m": -100},
        {"span_m": math.nan},
    ],
)
def test_invalid_towline(boundary):
    with pytest.raises(ValueError):
        solve_towline(length_m=100, weight_n_m=100, **boundary)


@pytest.mark.parametrize(
    "bp, benign, rtbl, leg",
    [
        (30, False, 90, 112.5),
        (40, False, 120, 150),
        (60, False, 160, 200),
        (70, False, 175, 215),
        (100, False, 200, 240),
        (120, False, 240, 280),
        (30, True, 60, 75),
        (70, True, 140, 175),
    ],
)
def test_n001_actual_bp_thresholds_in_tonnes_force(bp, benign, rtbl, leg):
    tf = 9806.65
    equipment = TowEquipment(bp * tf, 0.5, rtbl * tf, leg * tf)
    check = check_towing_gear(equipment, benign_area=benign)
    assert check.required_mbl_n == pytest.approx(rtbl * tf)
    assert check.required_leg_ulc_n == pytest.approx(leg * tf)
    assert check.towline_ok and check.bridle_ok


def test_short_line_requirement_carries_through_to_each_leg():
    check = check_towing_gear(EQUIPMENT, short_line_rtbl_n=650_000)
    assert check.required_leg_ulc_n == 812_500
    assert check.towline_ok and not check.bridle_ok
    assert not check_towing_gear(EQUIPMENT, short_line_rtbl_n=660_000).towline_ok


def test_strength_reports_overload_and_uses_correct_end():
    line = solve_towline(
        length_m=100, weight_n_m=100, rise_m=10, horizontal_pull_n=12_000
    )
    result = assess_configuration(
        equipment=replace(EQUIPMENT, towline_mbl_n=12_000),
        towline=line,
        padeye_spacing_m=12,
        apex_angle_deg=60,
    )
    assert result.line_safety_factor == pytest.approx(12_000 / line.tug_tension_n)
    assert result.line_safety_factor < 1
    assert result.design_leg_tension_n == pytest.approx(
        line.apex_tension_n / math.sqrt(3)
    )


def _search(**overrides):
    inputs = dict(
        equipment=EQUIPMENT,
        horizontal_pull_n=100_000,
        weight_n_m=100,
        lengths_m=[120, 100],
        apex_angles_deg=[60, 45],
        padeye_spacing_m=12,
        min_span_m=90,
        max_sag_m=5,
        minimum_safety_factor=2,
    )
    return optimize_tow(**(inputs | overrides))


def test_optimization_can_be_governed_by_leg_strength():
    # A stronger main line leaves the legs governing. Only 45° achieves 14.
    result = _search(
        equipment=replace(EQUIPMENT, towline_mbl_n=2e6), minimum_safety_factor=14
    )
    assert result.apex_angle_deg == 45
    assert result.towline.length_m == 100


@pytest.mark.parametrize(
    "override, reason",
    [
        ({"horizontal_pull_n": 160_001}, "bollard pull"),
        ({"equipment": replace(EQUIPMENT, towline_mbl_n=599_999)}, "strength"),
        ({"equipment": replace(EQUIPMENT, bridle_leg_ulc_n=749_999)}, "strength"),
        ({"max_sag_m": 1}, "no feasible"),
        ({"minimum_safety_factor": 7}, "no feasible"),
        ({"apex_angles_deg": [44, 61]}, "no feasible"),
        ({"lengths_m": []}, "no feasible"),
    ],
)
def test_optimizer_refuses_infeasible_tows(override, reason):
    with pytest.raises(ValueError, match=reason):
        _search(**override)


def _simulate(**overrides):
    inputs = dict(
        tug_mass_kg=200_000,
        barge_mass_kg=2_000_000,
        tug_force_n=0,
        current=NO_DRAG,
        wind=NO_DRAG,
        water_density_kg_m3=1000,
        initial_gap_m=40,
        slack_gap_m=40,
        stiffness_n_m=200_000,
        duration_s=70,
    )
    return simulate_tow(**(inputs | overrides))


def test_following_current_closes_gap_without_line_compression():
    history = _simulate(current=Flow((3, 0), 60, 1))
    assert history.contact
    assert history.peak_tension_n == 0
    last = history.samples[-1]
    assert last.gap_m == pytest.approx(0, abs=1e-8)
    # Integrating dv/dt = c (U-v)^2 gives x = Ut - log(1 + cUt)/c.
    c = 30_000 / 2_000_000
    travel = 3 * last.time_s - math.log1p(3 * c * last.time_s) / c
    assert travel == pytest.approx(40)
    assert last.tug_speed_m_s == 0


def test_contact_between_positive_gap_samples_stops_at_first_touch():
    # Gap = 0.4999 - t + t²/2. The tug accelerates past the barge speed
    # at 1 s, so both roots fit inside one nominal time step.
    history = _simulate(
        tug_force_n=200_000, barge_speed_m_s=1, initial_gap_m=0.4999, duration_s=1.5
    )
    assert history.contact
    assert history.samples[-1].time_s == pytest.approx(1 - math.sqrt(0.0002))
    assert history.samples[-1].gap_m == 0


def test_surge_transfer_matches_two_mass_oscillator_until_release():
    # Initial relative velocity of 1 m/s, extension = sin(omega*t)/omega.
    omega = math.sqrt(1.1)
    history = _simulate(tug_speed_m_s=1, duration_s=math.pi / omega)
    assert not history.contact
    assert history.peak_tension_n == pytest.approx(200_000 / omega)
    for sample in history.samples:
        assert sample.tug_speed_m_s + 10 * sample.barge_speed_m_s == pytest.approx(1)
        assert sample.gap_m == pytest.approx(
            40 + math.sin(omega * sample.time_s) / omega
        )


def test_stationary_tow_balances_thrust_line_and_drag():
    history = _simulate(
        current=Flow((-2, 0), 60, 1),
        tug_force_n=120_000,
        initial_gap_m=40.6,
        duration_s=10,
    )
    assert not history.contact
    assert history.peak_tension_n == pytest.approx(120_000)
    assert history.samples[-1].gap_m == pytest.approx(40.6)


@pytest.mark.parametrize(
    "invalid",
    [
        lambda: Flow((math.nan, 0), 1, 1),
        lambda: Flow((1, 0), -1, 1),
        lambda: drift_force(wind=NO_DRAG, current=NO_DRAG, air_density_kg_m3=0),
        lambda: check_bollard_pull(
            continuous_bp_n=100, efficiency=1.01, required_pull_n=50
        ),
        lambda: check_towing_gear(EQUIPMENT, benign_area="false"),
        lambda: _search(dynamic_factor=0.99),
        lambda: _search(lengths_m=[math.inf]),
        lambda: _simulate(current=Flow((1, 2), 1, 1)),
        lambda: _simulate(barge_mass_kg=0),
        lambda: _simulate(max_step_s=math.nan),
    ],
)
def test_invalid_physical_inputs(invalid):
    with pytest.raises(ValueError):
        invalid()


def test_integer_line_clearance():
    # Level catenary, V=wL/2 and sag=(hypot(H,V)-H)/w.
    line = solve_towline(length_m=np.int16(150), weight_n_m=np.int16(300), horizontal_pull_n=100000)
    assert line.tug_vertical_n == line.apex_vertical_n == 22500
    assert line.sag_m == pytest.approx(25 / 3)


@pytest.mark.parametrize("duration", [10, 15])
def test_grazing_contact(duration):
    # Free surge: gap = 5 - t + 0.05 t² = 0.05 (t - 10)².
    history = simulate_tow(tug_mass_kg=200000, barge_mass_kg=2000000, tug_force_n=20000,
                           wind=NO_DRAG, current=NO_DRAG, initial_gap_m=5, slack_gap_m=40,
                           stiffness_n_m=200000, duration_s=duration, barge_speed_m_s=1,
                           max_step_s=.1)
    assert history.contact
    assert history.samples[-1].time_s == pytest.approx(10)
    assert history.samples[-1].gap_m == 0


def test_signed_vector_sum():
    loads = DriftForce((np.int16(30000), 0), (np.int16(20000), 0), (0, 0))
    assert loads.total_n == (50000, 0)


def test_prescribed_span_precision():
    # H*sinh(149.99989318847656/H) = 150 for w=2 N/m.
    line = solve_towline(length_m=150, weight_n_m=2, span_m=np.float32(149.9999))
    assert line.horizontal_pull_n == pytest.approx(72569.11)


def test_integer_arc_endpoint():
    line = solve_towline(length_m=150, weight_n_m=300, horizontal_pull_n=100000)
    span = 2 * 100000 / 300 * math.asinh(.225)
    assert line.point_at(np.int16(150)) == pytest.approx((span, 0))


def test_boolean_rise():
    with pytest.raises(ValueError, match="rise_m"):
        solve_towline(length_m=150, weight_n_m=200, horizontal_pull_n=100000, rise_m=True)
    with pytest.raises(ValueError, match="rise_m"):
        optimize_tow(equipment=EQUIPMENT, horizontal_pull_n=100000, weight_n_m=200,
                     lengths_m=[150], apex_angles_deg=[60], padeye_spacing_m=12,
                     min_span_m=140, max_sag_m=5.2, minimum_safety_factor=3, rise_m=True)


@pytest.mark.parametrize("field", ["barge_speed_m_s", "tug_speed_m_s", "tug_force_n"])
def test_boolean_surge(field):
    inputs = dict(tug_force_n=0)
    inputs[field] = True
    with pytest.raises(ValueError, match=field):
        simulate_tow(tug_mass_kg=200000, barge_mass_kg=2000000, wind=NO_DRAG, current=NO_DRAG,
                     initial_gap_m=40, slack_gap_m=40, stiffness_n_m=200000, duration_s=70, **inputs)


def test_missing_reaction():
    with pytest.raises(ValueError, match="tug_vertical_n"):
        Towline(150, 200, 149, 5, 100000, 15000, math.nan)
