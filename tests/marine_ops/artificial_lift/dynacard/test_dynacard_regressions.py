"""Synthetic regression cases for dynacard calculations and safety checks."""

import json
import math

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.marine_ops.artificial_lift.dynacard import (
    calculations,
    card_generators,
    poc_settings,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.cli import cli
from digitalmodel.marine_ops.artificial_lift.dynacard.comparison import compare_cards
from digitalmodel.marine_ops.artificial_lift.dynacard.corners import CornerDetector
from digitalmodel.marine_ops.artificial_lift.dynacard.data_loader import (
    parse_legacy_json,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.diagnostics import PumpDiagnostics
from digitalmodel.marine_ops.artificial_lift.dynacard.exceptions import ValidationError
from digitalmodel.marine_ops.artificial_lift.dynacard.finite_difference import (
    FiniteDifferenceSolver,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.gear_box_loading import (
    GearBoxLoadingCalculator,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.geometry import (
    calculate_card_area,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.ideal_card import (
    generate_ideal_card,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.lift_capacity import (
    LiftCapacityCalculator,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.load_analysis import (
    LoadRatioCalculator,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.models import (
    AnalysisResults,
    CardData,
    DynacardAnalysisContext,
    InputParameters,
    PumpProperties,
    RodSection,
    SurfaceUnit,
    SurveyData,
    WellTestData,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.physics import (
    DynacardPhysicsSolver,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.power_consumption import (
    PowerConsumptionCalculator,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.pump_efficiency import (
    calculate_efficiency_from_rates,
    calculate_pump_efficiency,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.report_sections import (
    _kpi_section,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.rod_buckling import (
    calculate_critical_buckling_load,
    calculate_rod_buckling,
)


def rectangle(loads):
    return CardData(position=[0, 100, 100, 0], load=loads)


@pytest.fixture
def ctx():
    return DynacardAnalysisContext(
        api14="synthetic",
        spm=6,
        fluid_density=62.4,
        pump=PumpProperties(diameter=1.75, depth=3000),
        rod_string=[RodSection(diameter=1, length=3000)],
        surface_card=rectangle([12000, 12000, 6000, 6000]),
    )


def test_terminal_taper_needs_a_full_cell(ctx):
    ctx.rod_string = [
        RodSection(diameter=0.75, length=4975),
        RodSection(diameter=1, length=25),
    ]
    card = CardData(position=[0] * 5, load=[3000] * 5)
    with pytest.raises(ValueError, match="taper"):
        card_generators.surface_card_from_pump_card(card, ctx)
    resolved = card_generators.surface_card_from_pump_card(card, ctx, n_nodes=401)
    expected = 3000 + (490 - 62.4) * math.pi * (4975 * 0.75**2 + 25) / 576
    np.testing.assert_allclose(resolved.load, expected, atol=0.05)


def well(runtime):
    return {
        "InputParameters": {"RunTime": runtime, "StrokesPerMinute": 6},
        "equipmentData": {
            "Rods": [{"Diameter": 1, "TotalLength": 3000}],
            "Pump": {"Depth": 3000, "Diameter": 1.75},
        },
        "cardData": {
            "Position": [0, 12, 88, 100, 45, 0],
            "Load": [8000, 12000, 12000, 8000, 7500, 8000],
        },
    }


def test_cli_preserves_input_and_alias(tmp_path):
    path = tmp_path / "well.json"
    original = json.dumps(well(6))
    path.write_text(original)
    alias = tmp_path / "alias.json"
    alias.hardlink_to(path)
    for output in (path, alias):
        result = CliRunner().invoke(cli, [str(path), "-o", str(output)])
        assert result.exit_code and "input" in result.output
        assert path.read_text() == original


def test_stopped_pump(tmp_path):
    path = tmp_path / "well.json"
    path.write_text(json.dumps(well(0)))
    result = CliRunner().invoke(cli, [str(path)])
    assert result.exit_code == 0, result.output
    assert (
        result.output.split("Theoretical Production:")[1]
        .strip()
        .startswith("0.0 bbl/day")
    )


def test_closed_rectangle_phase():
    a = CardData(position=[0, 100, 100, 0, 0], load=[10000, 10000, 5000, 5000, 10000])
    b = CardData(position=[100, 0, 0, 100, 100], load=[5000, 5000, 10000, 10000, 5000])
    score = compare_cards(a, b)
    assert score.load_nrmse_pct == score.position_nrmse_pct == 0


def test_unique_last_sample(ctx):
    def surface(last):
        card = CardData(position=[0, 50, 100, 50], load=[10000, 14000, 10000, last])
        return card_generators.surface_card_from_pump_card(card, ctx)

    first, second = surface(1000), surface(6000)
    assert first.load != second.load
    assert len(first.load) == 5 and first.load[0] == first.load[-1]


def test_forward_vertical_only(ctx):
    ctx.survey = SurveyData(
        measured_depth=[0, 3000], inclination=[60, 60], azimuth=[0, 0]
    )
    with pytest.raises(ValueError, match="vertical"):
        card_generators.surface_card_from_pump_card(ctx.surface_card, ctx)


def test_coupling_clearance(ctx):
    with pytest.raises(ValueError, match="coupling"):
        card_generators.surface_card_from_pump_card(
            ctx.surface_card, ctx, tubing_id_in=1.4
        )


def test_drop_location():
    generate = card_generators.generate_fluid_pound_card
    assert generate(0, 0.11).load != generate(0, 0.15).load
    with pytest.raises(ValueError):
        generate(0, np.nan)


@pytest.mark.parametrize(
    "mode,seed,shift,reverse",
    [
        ("PUMP_TAGGING_DOWN", 711, 34, True),
        ("NORMAL", 0, 50, False),
    ],
)
def test_diagnosis_phase(mode, seed, shift, reverse):
    card = card_generators.ALL_GENERATORS[mode](seed=seed)

    def transform(axis):
        return np.roll(axis[::-1] if reverse else axis, shift)

    moved = CardData(position=transform(card.position), load=transform(card.load))
    diag = PumpDiagnostics()
    assert diag.classify_card(moved) == diag.classify_card(card) == mode
    if mode == "NORMAL":
        from digitalmodel.marine_ops.artificial_lift.dynacard.feature_extraction import (
            FeatureExtractor,
        )

        assert FeatureExtractor.extract_classifier_vector(moved)[4] == pytest.approx(
            0.9501, abs=0.0001
        )
    assert (
        diag.classify_with_context(AnalysisResults(downhole_card=moved)).classification
        == mode
    )


def test_unavailable_diagnosis():
    diag = PumpDiagnostics()
    assert "UNAVAILABLE" in diag.generate_troubleshooting_report(AnalysisResults())
    with pytest.raises(ValueError):
        diag.classify_card(CardData(position=[], load=[]))


def polygon(vertices, samples=20):
    points = np.concatenate(
        [
            np.linspace(a, b, samples, endpoint=False)
            for a, b in zip(vertices, vertices[1:] + vertices[:1])
        ]
    )
    return CardData(position=points[:, 0], load=points[:, 1])


def test_transfer_endpoint():
    card = polygon([(0, 3000), (0, 13000), (100, 13000), (90, 8000), (20, 3000)])
    assert calculations.calculate_pump_fillage(card).fillage == 20


def test_no_load_transfer():
    with pytest.raises(ValueError, match="load span"):
        calculations.calculate_pump_fillage(rectangle([3000] * 4))


def test_rate_derived_water_cut():
    data = {
        "WellTestData": {"OilRate": 10, "WaterRate": 90},
        "equipmentData": {"WellBore": {"OilApi": 35, "WaterGravity": 1.03}},
    }
    assert parse_legacy_json(data).fluid_density == pytest.approx(
        62.4 * (0.9 * 1.03 + 0.1 * 141.5 / 166.5)
    )
    data["WellTestData"]["WaterCut"] = 101
    with pytest.raises(ValueError):
        parse_legacy_json(data)


@pytest.mark.parametrize("runtime", [36, -1, True, np.nan])
def test_daily_runtime(runtime):
    with pytest.raises(ValueError):
        parse_legacy_json(well(runtime))


def test_trapezoid():
    card = polygon([(0, 3000), (5, 9000), (100, 9000), (95, 3000)])
    assert CornerDetector(card).detect_corners() == [0, 20, 40, 60]
    assert calculations.calculate_fluid_load(card).fluid_load == 6000


def test_valve_timing():
    # Echometer pumping cycle, Figure 1.
    assert "Start of upstroke, traveling valve closes" in CornerDetector.__doc__
    assert "start of downstroke, standing valve closes" in CornerDetector.__doc__


@pytest.fixture
def gearbox(ctx):
    ctx.surface_card = CardData(
        position=[0, 30, 60, 90, 120, 90, 60, 30],
        load=[10000, 15000, 15000, 15000, 10000, 6000, 6000, 6000],
    )
    ctx.surface_unit = SurfaceUnit(
        geometry="CW",
        dimensional_a=150,
        dimensional_c=100,
        dimensional_i=90,
        dimensional_k=150,
        dimensional_p=120,
        radius=40,
        gear_box_rating=640000,
    )
    return GearBoxLoadingCalculator(ctx)


def test_gearbox_units(gearbox):
    assert gearbox.calculate().actual_to_rated_percent.max_torque == round(
        972300 / 640000 * 100, 1
    )
    raw = {"equipmentData": {"SurfaceUnit": {"GearBoxRating": 640}}}
    assert parse_legacy_json(raw).surface_unit.gear_box_rating == 640000


@pytest.fixture
def fd(ctx):
    theta = np.linspace(0, 2 * np.pi, 21)
    ctx.surface_card = CardData(
        position=60 * (1 - np.cos(theta)), load=10000 + 2000 * np.sin(theta)
    )
    ctx.rod_string[0].modulus_of_elasticity = 30e6
    ctx.fluid_density = 60
    ctx.calc_params.num_finite_difference_nodes = 100
    return FiniteDifferenceSolver(ctx)


def test_harmonic_inertia(fd):
    # Uniform undamped wave equation, independent harmonic transfer.
    k = 0.2 * np.pi / np.sqrt(30e6 * 386.088 * 1728 / 490)
    amplitude = np.hypot(
        2000 * np.cos(k * 36000), 60 * 30e6 * np.pi / 4 * k * np.sin(k * 36000)
    )
    loads = fd.solve().downhole_card.load
    assert np.ptp(loads) / 2 == pytest.approx(amplitude, rel=0.01)
    assert min(loads) == pytest.approx(2964.14 - amplitude, abs=10)
    assert not fd.detect_buckling()


def test_buoyant_weight_once(fd):
    fd.ctx.surface_card = CardData(position=[0] * 21, load=[10000] * 21)
    loads = np.array(fd.solve().downhole_card.load)
    np.testing.assert_allclose(loads, 10000 - 430 * np.pi * 3000 / 576, atol=0.001)
    fd.ctx.fluid_density = 50
    np.testing.assert_allclose(
        loads - fd.solve().downhole_card.load, 10 * np.pi * 3000 / 576, atol=0.001
    )


@pytest.mark.parametrize("rating", [0, np.nan])
def test_missing_rating(gearbox, rating):
    gearbox.ctx.surface_unit.gear_box_rating = rating
    with pytest.raises((ValidationError, ValueError)):
        gearbox.calculate()


def test_torque_datum(gearbox):
    gearbox.ctx.surface_card.position = [
        x + 30 for x in gearbox.ctx.surface_card.position
    ]
    result = gearbox.calculate()
    assert result.actual_torque.max_torque == 972.3
    assert result.actual_torque_curve[0] == pytest.approx(0, abs=.001)


def test_first_reversal(gearbox):
    gearbox.ctx.surface_card.load[1:4] = [10000, 10000, 16000]
    result = gearbox.calculate()
    moment = (760.956 + 310.286) / (0.960329 + 0.904436)
    assert result.optimal_counterbalance_moment == pytest.approx(moment, abs=0.1)
    assert result.balanced_torque.max_torque == pytest.approx(209.28, abs=0.1)


def test_integer_work():
    x = np.array([0, 120, 120, 0], dtype=np.int16)
    f = np.array([5000, 5000, 15000, 15000], dtype=np.int16)
    assert calculate_card_area(x, f) == 120 * 10000


@pytest.fixture
def lift(ctx):
    ctx.spm = 10
    ctx.pump.diameter = 2
    ctx.input_params = InputParameters(strokes_per_minute=10)
    ctx.surface_unit.stroke_length = 100
    return LiftCapacityCalculator(ctx)


def test_efficiency_selection(lift):
    lift.ctx.pump.efficiency = 0.8
    assert lift.calculate().lift_capacity == round(
        np.pi * 100 * 10 * 1440 / 9702 * 0.8, 2
    )
    lift.ctx.input_params.assumed_pump_efficiency = 0
    assert lift.calculate().lift_capacity == 0
    lift.ctx.input_params.assumed_pump_efficiency = 85
    with pytest.raises((ValueError, ValidationError)):
        lift.calculate()


def test_zero_daily_speed(lift):
    lift.ctx.input_params.spm_24hr_avg = 0
    with pytest.raises(ValidationError):
        lift.calculate()


@pytest.mark.parametrize("stroke", [-1, np.nan, True])
def test_invalid_supplied_travel(lift, stroke):
    with pytest.raises(ValidationError):
        lift.calculate(stroke)


def test_stationary_plunger(lift):
    assert lift.calculate(0).lift_capacity == 0


@pytest.mark.parametrize("fillage", [0, 0.5, 1])
def test_ideal_energy(ctx, fillage):
    card = generate_ideal_card(ctx, fillage, 4000)
    assert card.ideal_surface_card_area == pytest.approx(4000 * 100 * fillage)


@pytest.mark.parametrize("fillage", [0.5, 0.37, np.float32(0.25), np.int32(1)])
def test_ideal_partial_fillage_keeps_fluid_load(ctx, fillage):
    # Submerged rod weight (490 - 62.4) * pi * 3000 / 576 = 6,996.59 lbf.
    # Partial fillage moves the transfer to fillage * 100 in; the plunger
    # still lifts the full 4,000 lbf, so the polished-rod peak is 10,996.59.
    card = generate_ideal_card(ctx, fillage, 4000, raise_on_error=True)
    weight = (490 - 62.4) * math.pi * 3000 / 576
    assert card.ideal_peak_load == pytest.approx(4000)
    assert card.ideal_surface_peak_load == pytest.approx(weight + 4000)
    assert card.ideal_surface_card_area == pytest.approx(4000 * 100 * float(fillage))
    loads = np.asarray(card.ideal_pump_load)
    positions = np.asarray(card.ideal_pump_position)
    downstroke = slice(len(loads) // 2, None)
    unloaded = positions[downstroke][loads[downstroke] == 0]
    assert unloaded.max() == pytest.approx(100 * float(fillage))


@pytest.mark.parametrize(
    "fillage",
    [-0.1, 1.1, np.nan, None, True, np.bool_(True), "0.5", 0.5 + 0j,
     np.timedelta64(1), np.ma.masked],
)
def test_ideal_fillage_domain(ctx, fillage):
    with pytest.raises(ValidationError):
        generate_ideal_card(ctx, fillage, 4000, raise_on_error=True)


@pytest.mark.parametrize("fluid_load", [-1, np.nan, np.inf, True, "4000"])
def test_ideal_fluid_load_domain(ctx, fluid_load):
    with pytest.raises(ValidationError):
        generate_ideal_card(ctx, 0.5, fluid_load, raise_on_error=True)


def test_fiberglass_weight(ctx):
    ctx.rod_string = [RodSection(diameter=1, length=4000, density=125)]
    weight = np.pi * 4000 * (125 - 62.4) / 576
    assert generate_ideal_card(ctx).ideal_surface_min_load == pytest.approx(weight)


@pytest.fixture
def ratios(ctx):
    ctx.input_params = InputParameters(
        strokes_per_minute=6, normal_peak_load=10000, normal_min_load=5000
    )
    return LoadRatioCalculator(ctx)


def test_missing_peak(ratios):
    with pytest.raises(ValueError):
        ratios.calculate(rectangle([9000, np.nan, 6000, 6000]))


def test_stale_ratio(ratios):
    previous = ratios.calculate()
    with pytest.raises(ValueError):
        ratios.calculate(CardData(position=[], load=[]))
    assert previous.peak_load_ratio == 1.2
    assert ratios.result is not previous


def test_missing_shutdown_sample():
    with pytest.raises(ValueError):
        poc_settings.evaluate_alarms(
            rectangle([25000, np.nan, 10000, 7000]),
            poc_settings.recommend_setpoints(20000, 10000),
        )


@pytest.mark.parametrize(
    "peak,minimum,rating", [(np.nan, 10000, None), (10, 20, None), (20, 10, np.inf)]
)
def test_invalid_reference(peak, minimum, rating):
    with pytest.raises(ValueError):
        poc_settings.recommend_setpoints(peak, minimum, rating)


def test_text_flags():
    with pytest.raises(ValueError):
        poc_settings.recommend_setpoints(
            20000, 10000, gassy_well="false", low_speed_lube="false"
        )


@pytest.mark.parametrize("stroke,speed", [(216, 6.66), (120, 11.99)])
def test_strict_rod_speed(stroke, speed):
    settings = poc_settings.recommend_setpoints(20000, 10000, stroke_length_in=stroke)
    assert settings.vsd_max_spm == speed
    assert speed * stroke < 1440 <= (speed + 0.01) * stroke


def test_exact_structure_cap():
    settings = poc_settings.recommend_setpoints(20000, 10000, 21357.6)
    events = poc_settings.evaluate_alarms(
        rectangle([21357.8, 20000, 10000, 10000]), settings
    )
    assert any(e.severity == "shutdown" and e.threshold == 21357.6 for e in events)


def test_undefined_reference_change(ctx):
    with pytest.raises(ValueError):
        poc_settings.card_area_change_pct(
            ctx.surface_card, rectangle([10000, 20000, 20000, 10000])
        )


def test_fresh_buckling(ctx):
    ctx.rod_string = [RodSection(diameter=1, length=4000)]
    ctx.pump.depth = 4000
    theta = np.arange(64) * np.pi / 32
    ctx.surface_card = CardData(
        position=50 - 50 * np.cos(theta),
        load=11000 + 1000 * np.sin(theta) + 1800 * np.sin(3 * theta),
    )
    solver = DynacardPhysicsSolver(ctx)
    previous = solver.solve_wave_equation(harmonic_count=3)
    assert solver.detect_buckling()
    solver.solve_wave_equation(harmonic_count=1)
    assert not solver.detect_buckling()
    assert previous.buckling_detected


@pytest.mark.parametrize("diameter", [-1.5, 0, True, np.nan, np.inf])
def test_invalid_diameter(diameter):
    with pytest.raises(ValueError):
        PumpProperties(diameter=diameter, depth=4000)


def buckling(ctx, compression=1200, angle=90):
    return calculate_rod_buckling(
        ctx,
        rectangle([-compression, 1000, 1000, 0]),
        inclination_deg=angle,
        tubing_id=2.5,
        load_datum="net_pump_load",
        raise_on_error=True,
    )


def test_helical_threshold(ctx):
    # Chen, Lin & Cheatham (1990), helical onset relative to sinusoidal onset.
    ctx.rod_string = [RodSection(diameter=0.75, length=3000)]
    result = buckling(ctx)
    assert result.helical_buckling_detected
    assert result.helical_critical_load == pytest.approx(688.10, abs=0.01)
    sine, helix = calculate_critical_buckling_load(
        0.75, inclination_deg=90, tubing_id=2.5
    )
    assert helix == pytest.approx(np.sqrt(2) * sine)


def test_invalid_buoyancy(ctx):
    ctx.fluid_density = np.nan
    with pytest.raises(ValidationError):
        buckling(ctx)


def test_fiberglass_buckling(ctx):
    ctx.rod_string = [
        RodSection(diameter=0.75, length=3000, density=125, modulus_of_elasticity=7e6)
    ]
    result = buckling(ctx, 100)
    assert result.sinusoidal_critical_load == pytest.approx(89.19, abs=0.01)
    assert result.sinusoidal_buckling_detected


def test_report_buckling(ctx):
    ctx.rod_string = [RodSection(diameter=0.75, length=3000)]
    result = AnalysisResults(rod_buckling=buckling(ctx, 400, 30))
    row = next(line for line in _kpi_section(result) if "Buckling detected" in line)
    assert "True" in row
    result.rod_buckling.sinusoidal_buckling_detected = None
    assert "not established" in "".join(_kpi_section(result))


@pytest.fixture
def motor(ctx):
    ctx.spm = 10
    ctx.surface_card = CardData(
        position=[0, 120, 120, 0], load=[9300, 9300, 6000, 6000]
    )
    ctx.motor.model = "NEMA B"
    ctx.runtime = 12
    ctx.calc_params.efficiency_prime_mover = 0.85
    ctx.calc_params.efficiency_pumping_unit = 0.90
    return PowerConsumptionCalculator(ctx)


def test_average_energy(motor):
    # 120 in x 3300 lbf x 10/min = 10 hp.
    assert motor.calculate().daily_energy_consumption == round(
        10 * 0.7457 * 12 / 0.765, 2
    )


def test_nema_letter(motor):
    motor.ctx.motor.model = "NEMA Design B"
    result = motor.calculate()
    assert result.nema_code == "NEMA B"
    assert result.prime_mover_horsepower == round(1.897 * 10 / 0.765, 3)


@pytest.mark.parametrize(
    "runtime,eff", [(-1, 0.85), (30, 0.85), (12, 85), (12, np.nan)]
)
def test_power_inputs(motor, runtime, eff):
    motor.ctx.runtime = runtime
    motor.ctx.calc_params.efficiency_prime_mover = eff
    with pytest.raises((ValueError, ValidationError)):
        motor.calculate()


@pytest.mark.parametrize("oil,theoretical", [(-20, 100), (40, 0), (40, np.nan)])
def test_efficiency_rates(ctx, oil, theoretical):
    ctx.well_test = WellTestData(oil_rate=oil, water_rate=60)
    with pytest.raises(ValueError):
        calculate_pump_efficiency(ctx, theoretical)
    with pytest.raises(ValueError):
        calculate_efficiency_from_rates(oil, 60, theoretical)


# Second-reader round 2.


def reversal(gearbox, dip, moment=None):
    gearbox.ctx.surface_card = CardData(
        position=[0, 15, dip, 30, 60, 90, 120, 90, 60, 30],
        load=[9000, 9900, 9900, 13500, 13500, 13500, 9000, 5400, 5400, 5400],
    )
    gearbox.ctx.surface_unit.gear_box_rating = 320000
    if moment is not None:
        gearbox.ctx.surface_unit.counterbalance_moment = moment
    return GearBoxLoadingCalculator(gearbox.ctx).calculate()


def test_gearbox_upstroke_dip(gearbox):
    # The stroke turns at 120 in; a 0.1 in dip at 15 in is still upstroke.
    dipped, monotone = reversal(gearbox, 14.9), reversal(gearbox, 15.1)
    assert dipped.optimal_counterbalance_moment == monotone.optimal_counterbalance_moment
    balanced = dipped.balanced_to_rated_percent.abs_max_torque
    assert balanced == monotone.balanced_to_rated_percent.abs_max_torque > 100
    applied = reversal(gearbox, 15.1, dipped.optimal_counterbalance_moment)
    assert applied.actual_to_rated_percent.abs_max_torque == balanced


def test_transfer_stops_before_lower_branch():
    # Transfer 13,000 -> 5,500 lbf ends at 50 in; the branch below drifts
    # 125 lbf a sample to the bottom of the stroke. Fillage 50 / 100 in.
    card = polygon([(0, 3000), (0, 13000), (100, 13000), (55, 13000), (50, 5500)])
    assert CornerDetector(card).detect_corners() == [0, 20, 40, 80]
    assert calculations.calculate_pump_fillage(card).fillage == pytest.approx(50)


@pytest.mark.parametrize("step", [50, -50, 150, -150])
def test_transfer_ignores_interrupted_drift(step):
    # The second reader's case: a 75 lbf step two samples from the bottom
    # stopped the old search at 5 in (5% fillage). Transfer still ends at
    # 50 in, so fillage stays 50 / 100 in.
    card = polygon([(0, 3000), (0, 13000), (100, 13000), (55, 13000), (50, 5500)])
    load = np.asarray(card.load, dtype=float)
    load[-1] += step
    card = CardData(position=card.position, load=load)
    assert CornerDetector(card).detect_corners() == [0, 20, 40, 80]
    assert calculations.calculate_pump_fillage(card).fillage == pytest.approx(50)


@pytest.mark.parametrize(
    "drop",
    [0, 0.01, 0.1, 0.9, 1, np.nan, True, np.bool_(True), None, "0.5",
     np.timedelta64(1), 0.5 + 0j, np.ma.masked],
)
def test_pound_drop_domain(drop):
    with pytest.raises((TypeError, ValueError)):
        card_generators.generate_fluid_pound_card(seed=0, drop_position=drop)


def test_pound_fillage_follows_drop():
    fillage = [
        calculations.calculate_pump_fillage(
            card_generators.generate_fluid_pound_card(seed=0, drop_position=drop)
        ).fillage
        for drop in (0.105, np.float32(0.35), 0.895)
    ]
    assert fillage[0] < 10 < fillage[1] < 50 < fillage[2]


@pytest.mark.parametrize(
    "model,code",
    [
        ("NEMA Design: D", "NEMA D"),
        ("NEMA Type D", "NEMA D"),
        ("NEMA Class D", "NEMA D"),
        ("NEMA (D)", "NEMA D"),
        ("NEMA-D", "NEMA D"),
        ("NEMAD", "NEMA D"),
        ("NEMA Design B", "NEMA B"),
        ("NEMA B D300 frame", "NEMA B"),
    ],
)
def test_nema_designations(motor, model, code):
    motor.ctx.motor.model = model
    assert motor.calculate().nema_code == code


@pytest.mark.parametrize("rating", [0, -1, np.nan, np.inf])
def test_gearbox_wrapper_reports(gearbox, rating):
    from digitalmodel.marine_ops.artificial_lift.dynacard.gear_box_loading import (
        calculate_gear_box_loading,
    )

    gearbox.ctx.surface_unit.gear_box_rating = rating
    result = calculate_gear_box_loading(gearbox.ctx)
    assert result.counterbalance_status.startswith("error")
    with pytest.raises(ValidationError):
        calculate_gear_box_loading(gearbox.ctx, raise_on_error=True)


def test_gearbox_int32_rating(gearbox):
    gearbox.ctx.surface_unit.gear_box_rating = np.int32(640000)
    assert gearbox.calculate().gear_box_rating == 640


@pytest.mark.parametrize(
    "field,value",
    [("efficiency_prime_mover", 85), ("efficiency_prime_mover", 0),
     ("efficiency_pumping_unit", np.nan), ("runtime", 30)],
)
def test_power_wrapper_reports(motor, field, value):
    from digitalmodel.marine_ops.artificial_lift.dynacard.power_consumption import (
        calculate_power_consumption,
    )

    target = motor.ctx if field == "runtime" else motor.ctx.calc_params
    setattr(target, field, value)
    result = calculate_power_consumption(motor.ctx)
    assert result.motor_design.startswith("error")
    with pytest.raises(ValidationError):
        calculate_power_consumption(motor.ctx, raise_on_error=True)


def well_test(rates):
    return {
        "WellTestData": rates,
        "equipmentData": {"WellBore": {"OilApi": 35, "WaterGravity": 1.03}},
    }


@pytest.mark.parametrize(
    "rates",
    [{"WaterRate": 90}, {"OilRate": 90}, {"OilRate": None, "WaterRate": 90},
     {"OilRate": 90, "WaterRate": np.nan}, {"OilRate": -1, "WaterRate": 90},
     {"OilRate": True, "WaterRate": 90}, {"OilRate": "90", "WaterRate": 90},
     {"OilRate": np.timedelta64(1), "WaterRate": 90}],
)
def test_water_cut_needs_both_rates(rates):
    with pytest.raises((TypeError, ValueError)):
        parse_legacy_json(well_test(rates))


def test_water_cut_from_rates():
    # 90 / (90 + 90) = 50 %; int32 rates are accepted.
    ctx = parse_legacy_json(
        well_test({"OilRate": np.int32(90), "WaterRate": np.int32(90)})
    )
    assert ctx.well_test.water_cut == 50
    assert ctx.fluid_density == pytest.approx(62.4 * (0.5 * 1.03 + 0.5 * 141.5 / 166.5))
    explicit = parse_legacy_json(well_test({"WaterRate": 90, "WaterCut": 40}))
    assert explicit.well_test.water_cut == 40


@pytest.mark.parametrize("disturbance", ["curvature", "step", "late_plateau"])
def test_transfer_ignores_lower_branch_drift(ctx, disturbance):
    card = polygon([(0, 3000), (0, 13000), (100, 13000), (55, 13000), (50, 5500)])
    if disturbance == "curvature":
        for i in range(80, 100):
            u = (i - 80) / 20
            card.load[i] -= 1200 * u * (1 - u)
    elif disturbance == "step":
        card.load[-1] += 170
    else:
        card.load[-2:] = [3000, 3000]

    result = calculations.calculate_pump_fillage(card)
    assert result.corners == [0, 20, 40, 80]
    assert result.fillage == 50
    production = calculations.calculate_theoretical_production(ctx, result)
    # Swept volume per stroke times daily strokes, in 42 US gallons per barrel.
    expected = math.pi * (1.75 / 2) ** 2 * 50 * 6 * 60 * 24 / (42 * 231)
    assert production.theoretical_production == pytest.approx(expected)


@pytest.mark.parametrize("sample,step", [(17, 0), (17, -1), (17, 1), (18, -1), (18, 1)])
def test_transfer_reaches_flat_branch(ctx, sample, step):
    card = CardData(
        position=np.array(
            [0, 0, 25, 50, 75, 100, 90, 80, 70, 60] + list(range(50, 0, -5)),
            dtype=np.int32,
        ),
        load=np.array(
            [3000] + [13000] * 10 + [11000, 9000, 7000, 5000, 3140] + [3000] * 4,
            dtype=np.int32,
        ),
    )
    card.load[sample] += step
    result = calculations.calculate_pump_fillage(card)
    assert result.corners == [0, 1, 5, 16]
    assert result.fillage == 20
    production = calculations.calculate_theoretical_production(ctx, result)
    expected = math.pi * (1.75 / 2) ** 2 * 20 * 6 * 60 * 24 / (42 * 231)
    assert production.theoretical_production == pytest.approx(expected)


@pytest.mark.parametrize("samples", [21, 60])
def test_transfer_endpoint_at_finer_sampling(samples):
    vertices = [(0, 3000), (0, 13000), (100, 13000), (90, 8000), (20, 3000)]
    card = polygon(vertices, samples=samples)
    assert calculations.calculate_pump_fillage(card).fillage == 20


@pytest.mark.parametrize("field", ["position", "load"])
def test_corner_samples_require_paired_finite_numbers(field):
    for invalid in (
        True,
        np.bool_(True),
        np.ma.masked,
        np.nan,
        None,
        np.timedelta64(1),
        np.datetime64("2026-12-27"),
        1j,
        "1",
        "bad",
    ):
        data = dict(position=[0, 0, 100, 100], load=[3000, 13000, 13000, 3000])
        data[field][1] = invalid
        with pytest.raises((TypeError, ValueError)):
            CornerDetector(CardData(**data))

    # The lists are mutable after model construction.
    card = rectangle([13000, 13000, 3000, 3000])
    for column in (
        [],
        [None] * 4,
        [np.nan] * 4,
        [1, 2, 3],
        np.ma.array([1, 2, 3, 4], mask=[0, 1, 0, 0]),
    ):
        setattr(card, field, column)
        with pytest.raises(ValueError):
            CornerDetector(card)


@pytest.mark.parametrize("letter,factor", [("D", 1.375), ("B", 1.897)])
def test_nema_design_letter_precedes_fallback(motor, letter, factor):
    # DOE motor guide, printed page 4-6, distinguishes design and code letters.
    suffix = "" if letter == "D" else " High efficiency D300 frame"
    motor.ctx.motor.model = f"NEMA Design Letter: {letter}{suffix}"
    result = motor.calculate()
    assert result.nema_code == f"NEMA {letter}"
    assert result.prime_mover_horsepower == round(factor * 10 / (0.85 * 0.90), 3)


@pytest.mark.parametrize(
    "model,letter,factor",
    [
        ("NEMA D high slip, oilfield design", "D", 1.375),
        ("NEMA D design", "D", 1.375),
        ("NEMA D - severe duty design", "D", 1.375),
        ("NEMA B energy efficient design", "B", 1.897),
        ("Premium efficiency design", "B", 1.897),
        ("NEMA D design for continuous duty", "D", 1.375),
    ],
)
def test_motor_design_in_vendor_prose(motor, model, letter, factor):
    from digitalmodel.marine_ops.artificial_lift.dynacard.power_consumption import (
        calculate_power_consumption,
    )

    motor.ctx.motor.model = model
    if "NEMA" not in model:
        motor.ctx.motor.prime_mover_type = "electric"
    result = calculate_power_consumption(motor.ctx)
    assert result.nema_code == f"NEMA {letter}"
    assert result.prime_mover_horsepower == round(factor * 10 / (0.85 * 0.90), 3)


def test_invalid_motor_design_is_not_a_default(motor):
    for invalid in (
        "NEMA Design",
        "NEMA Design C",
        "NEMA frame 286T, Design Letter:",
        "NEMA Design Letter: D300",
        "NEMA Design Letter:",
        None,
        True,
        np.bool_(True),
        np.ma.masked,
        np.nan,
        1j,
        np.timedelta64(1),
        np.datetime64("2026-12-27"),
    ):
        motor.ctx.motor.model = invalid
        with pytest.raises(ValidationError):
            motor.calculate()


def test_fd_cycle_closure_preserves_compression(fd):
    from digitalmodel.marine_ops.artificial_lift.dynacard.solver import DynacardWorkflow

    theta = 2 * np.pi * np.arange(24) / 24
    position = 60 * (1 - np.cos(theta))
    load = 9000 + 1800 * np.sin(theta) + 1300 * np.sin(3 * theta)
    # Uniform undamped rod. Each load harmonic propagates by cos(n*k*L).
    k = 2 * np.pi / 10 / np.sqrt(30e6 * 386.088 * 1728 / 490)
    phase = k * 36000
    reference = (
        9000 - (490 - 60) * np.pi * 3000 / 576
        + 1800 * np.sin(theta) * np.cos(phase)
        + 1300 * np.sin(3 * theta) * np.cos(3 * phase)
        - 60 * 30e6 * np.pi / 4 * k * np.sin(phase) * np.cos(theta)
    )
    assert min(reference) < -500
    fd.ctx.surface_card = CardData(position=position, load=load)
    workflow = DynacardWorkflow(fd.ctx, solver_method="finite_difference")
    original = workflow.run_full_analysis()
    assert original.buckling_detected
    assert min(original.downhole_card.load) == pytest.approx(min(reference), rel=0.01)
    fd.ctx.surface_card = CardData(
        position=np.append(position, position[0]), load=np.append(load, load[0])
    )
    closed = workflow.run_full_analysis()
    assert min(closed.downhole_card.load) == pytest.approx(min(original.downhole_card.load))
    assert closed.buckling_detected
    for field in ("position", "load"):
        samples = getattr(original.downhole_card, field)
        np.testing.assert_array_equal(getattr(closed.downhole_card, field), samples + samples[:1])
    fd.savgol_window = np.int32(0)
    assert min(fd.solve().downhole_card.load) == pytest.approx(min(reference), rel=0.01)


@pytest.mark.parametrize("samples,window,damping", [
    (24, 21, None),  # Default window would erase the third harmonic.
    (96, 21, None),  # A short window still crosses the cycle boundary.
    (24, 0, (0.1, 0.2)),  # Stroke direction must also be periodic.
])
def test_fd_compression_at_every_start(fd, samples, window, damping):
    theta = 2 * np.pi * np.arange(samples) / samples
    position = 60 * (1 - np.cos(theta))
    load = 9000 + 1800 * np.sin(theta) + 1300 * np.sin(3 * theta)
    fd.savgol_window = np.int32(window)
    fd.fluid_damping = damping
    for start in range(samples):
        for closed in (False, True):
            indices = (start + np.arange(samples + closed)) % samples
            fd.ctx.surface_card = CardData(position=position[indices], load=load[indices])
            loads = fd.solve().downhole_card.load
            assert fd.detect_buckling(), (start, closed, min(loads))
            if start == 0 and not closed:
                baseline = np.asarray(loads)
            np.testing.assert_allclose(loads, baseline[indices], atol=1e-7)


INVALID_FD_VALUES = (
    True, np.bool_(False), np.ma.masked, np.nan, None, 1j,
    np.timedelta64(1), np.datetime64("2026-12-27"), "bad", "1",
)


@pytest.mark.parametrize("field", ["position", "load"])
def test_fd_rejects_invalid_measurements(fd, field):
    card = fd.ctx.surface_card
    values = np.asarray(getattr(card, field), dtype=np.int32)
    setattr(card, field, values)
    fd.solve()
    for bad in INVALID_FD_VALUES:
        setattr(card, field, [bad, *values[1:]])
        with pytest.raises((ValueError, TypeError)):
            fd.solve()
    for missing in ([], [None] * len(values), [np.nan] * len(values),
                    np.ma.masked_all(values.shape), values[:-1]):
        setattr(card, field, missing)
        with pytest.raises((ValueError, TypeError)):
            fd.solve()


@pytest.mark.parametrize("prefix", ["NEMA frame 286T,", "NEMA MG 1"])
def test_design_after_frame(motor, prefix):
    motor.ctx.motor.model = f"{prefix} Design D"
    result = motor.calculate()
    assert result.nema_code == "NEMA D"
    assert result.prime_mover_horsepower == round(1.375 * 10 / (0.85 * 0.90), 3)
    motor.ctx.motor.model = f"{prefix} Design Letter: D300"
    with pytest.raises(ValidationError):
        motor.calculate()


@pytest.mark.parametrize(
    "field",
    [
        "spm", "fluid_density", "num_nodes", "savgol_window", "savgol_polyorder",
        "fluid_damping", "length", "diameter", "density", "weight_per_foot",
        "modulus_of_elasticity", "damping_factor",
    ],
)
def test_fd_rejects_invalid_settings(fd, field):
    if field in ("spm", "fluid_density"):
        target = fd.ctx
    elif hasattr(fd, field):
        target = fd
    else:
        target = fd.ctx.rod_string[0]
    for bad in INVALID_FD_VALUES:
        setattr(target, field, (bad, 0) if field == "fluid_damping" else bad)
        with pytest.raises((TypeError, ValueError), match=field):
            fd.solve()


def test_frame_and_descriptive_text_do_not_declare_motor_design(motor):
    motor.ctx.motor.model = "NEMA frame D300, high efficiency, designed for continuous duty"
    assert motor.calculate().nema_code == "NEMA B"


@pytest.mark.parametrize("closed", [False, True])
def test_fd_eighth_harmonic_compression(fd, closed):
    from digitalmodel.marine_ops.artificial_lift.dynacard.solver import DynacardWorkflow

    for samples in (96, 192):
        theta = 2 * np.pi * np.arange(samples) / samples
        position = 60 * (1 - np.cos(theta))
        load = 9000 + 1800 * np.sin(theta) + 1300 * np.sin(8 * theta)
        indices = np.arange(samples + closed) % samples
        fd.ctx.surface_card = CardData(position=position[indices], load=load[indices])

        # Bower §4.3.3, undamped uniform bar. Propagate each harmonic separately.
        k = 2 * np.pi / 10 / np.sqrt(30e6 * 386.088 * 1728 / 490)
        phase = k * 36000
        reference = (
            9000 - (490 - 60) * np.pi * 3000 / 576
            + 1800 * np.sin(theta) * np.cos(phase)
            + 1300 * np.sin(8 * theta) * np.cos(8 * phase)
            - 60 * 30e6 * np.pi / 4 * k * np.sin(phase) * np.cos(theta)
        )
        assert min(reference) < -500
        workflow = DynacardWorkflow(fd.ctx, solver_method="finite_difference")
        result = workflow.run_full_analysis()
        assert result.buckling_detected
        assert min(result.downhole_card.load) == pytest.approx(min(reference), rel=0.02)

        # Explicit smoothing must not clear the warning or latch it on reuse.
        fd.savgol_window = np.int32(21)
        filtered = fd.solve()
        if samples == 96:
            assert min(filtered.downhole_card.load) > -500
        assert fd.detect_buckling()
        fd.ctx.surface_card.load = (load[indices] + 2000).tolist()
        fd.solve()
        assert not fd.detect_buckling()


def test_transfer_reaches_sloping_branch(ctx):
    for drop in (20, 15, 69, 70):
        # After the 140 lbf transfer step, four equal steps reach bottom.
        card = CardData(
            position=np.array(
                [0, 0, 25, 50, 75, 100, 90, 80, 70, 60] + list(range(50, 0, -5)),
                dtype=np.int32,
            ),
            load=np.array(
                [3000 - 4 * drop] + [13000] * 10 + [11000, 9000, 7000, 5000, 3140]
                + [3000 - i * drop for i in range(4)],
                dtype=np.int32,
            ),
        )
        result = calculations.calculate_pump_fillage(card)
        # Equality at 2 * 70 does not establish a separate transfer step.
        stroke = 25 if drop == 70 else 20
        assert result.corners == [0, 1, 5, 15 if drop == 70 else 16]
        assert result.fillage == stroke
        production = calculations.calculate_theoretical_production(ctx, result)
        expected = math.pi * (1.75 / 2) ** 2 * stroke * 6 * 60 * 24 / (42 * 231)
        assert production.theoretical_production == pytest.approx(expected)


@pytest.mark.parametrize("designation", ["NEMA D", "NEMA-D high slip", "NEMA Type D"])
def test_motor_design_precedes_insulation_class(motor, designation):
    from digitalmodel.marine_ops.artificial_lift.dynacard.power_consumption import (
        calculate_power_consumption,
    )

    insulation = "NEMA Class B insulation"
    for parts in ((insulation, designation), (designation, insulation)):
        motor.ctx.motor.model = ", ".join(parts)
        result = calculate_power_consumption(motor.ctx)
        assert result.nema_code == "NEMA D"
        assert result.prime_mover_horsepower == round(1.375 * 10 / (0.85 * 0.90), 3)
