"""Review of alt_fuel_ship_sizing.trade_study and F8 of the fuel chain (#7115)."""

import math

import pytest

import digitalmodel.alt_fuel_ship_sizing as af

TANK = af.TankParameters(ullage_fraction=0.08, length_to_diameter=5.0,
                         insulation_heat_flux_w_per_m2=5.0)


def _inputs(**overrides):
    kwargs = dict(
        distance_nm=200.0, reference_speed_kn=10.0, reference_shaft_power_kw=950.0,
        hotel_load_kw=100.0, eta_electric_drivetrain=0.95, eta_fuel_cell_lhv=0.5,
        tank=TANK, fuel=af.lh2_fuel_properties(),
    )
    kwargs.update(overrides)
    return af.TradeStudyInputs(**kwargs)


def _chain(**overrides):
    kwargs = dict(distance_nm=200.0, speed_kn=10.0, shaft_power_kw=950.0, hotel_load_kw=100.0,
                  eta_electric_drivetrain=0.95, eta_fuel_cell_lhv=0.5, tank=TANK,
                  fuel=af.lh2_fuel_properties())
    kwargs.update(overrides)
    return af.size_fuel_chain(**kwargs)


@pytest.mark.parametrize(
    ("name", "value"),
    [
        ("max_iterations", 0),
        ("max_iterations", -3),
        ("max_iterations", 2.5),
        ("max_iterations", True),
        ("tolerance_kg", -1e-6),
        ("tolerance_kg", 0.0),
        ("tolerance_kg", math.nan),
    ],
)
def test_fuel_chain_refuses_bad_iteration_settings(name, value):
    """F8: zero iterations raised 'did not converge'; a negative tolerance
    could never be met; a NaN tolerance was never met either."""
    with pytest.raises(ValueError, match=name):
        _chain(**{name: value})


@pytest.mark.parametrize(
    ("name", "value"),
    [
        ("reference_speed_kn", 0.0),
        ("reference_speed_kn", math.nan),
        ("reference_shaft_power_kw", -950.0),
        ("reference_shaft_power_kw", math.inf),
        ("power_speed_exponent", math.nan),
        ("power_speed_exponent", 0.0),
    ],
)
def test_cube_law_refuses_bad_reference_inputs(name, value):
    """F9: reference speed 0 raised ZeroDivisionError, a negative reference
    power gave a negative shaft power and NaN gave NaN, all unnamed."""
    with pytest.raises(ValueError, match=name):
        af.shaft_power_at_speed(_inputs(**{name: value}), 12.0)


def test_cube_law_hand_value():
    """950 (12/10)^3 = 950 x 1.728 = 1641.6 kW."""
    assert af.shaft_power_at_speed(_inputs(), 12.0) == pytest.approx(1641.6, rel=1e-12)


def test_saving_without_a_no_wind_baseline_is_not_reported_as_zero():
    """F10: with only wind-assist cases, the saving column read 0.0 %, as if
    wind assist saved nothing; no baseline was run, so it is not evaluated."""
    matrix = af.ThrustMatrix(tws_mps=(5.0, 10.0), twa_deg=(90.0, 180.0),
                             thrust_kn=((10.0, 5.0), (40.0, 20.0)))
    wind = af.WindAssistInputs(matrix=matrix, wind_rose=[af.WindRoseBin(10.0, 90.0, 1.0)],
                               propulsive_efficiency=0.7)
    (row,) = af.run_trade_study(_inputs(wind=wind), [10.0], [True])
    assert row["wind_power_saving_kw"] > 0.0
    assert row["fuel_saving_vs_no_wind_percent"] is None
    both = af.run_trade_study(_inputs(wind=wind), [10.0], [False, True])
    assert both[0]["fuel_saving_vs_no_wind_percent"] == 0.0
    assert both[1]["fuel_saving_vs_no_wind_percent"] > 0.0


@pytest.mark.parametrize("curve", [
    [], [(8, 200), (math.nan, 300), (12, 400)], [(8, 200), (8, 300), (12, 400)],
    [(8, -5), (12, 400)], [(8, 200), (12, math.inf)],
])
def test_invalid_power_curve_refused(curve):
    with pytest.raises(ValueError, match="speed_power_curve"):
        af.shaft_power_at_speed(_inputs(speed_power_curve=curve), 10)


def test_text_cannot_enable_wind():
    matrix = af.ThrustMatrix((5, 10), (90, 180), ((20, 20), (20, 20)))
    wind = af.WindAssistInputs(matrix, [af.WindRoseBin(10, 180, 1)], .65)
    with pytest.raises(ValueError, match="wind_assist_options"):
        af.run_trade_study(_inputs(wind=wind), [10], ["False"])


def test_excess_boil_off_is_lost():
    result = af.size_fuel_chain_voyage(
        [af.SeaLeg(1000, 10, 1000), af.SeaLeg(240, 5, 10)], 1000, 0, 1, .5, TANK,
        fuel_margin_fraction=0,
    )
    # Burn + q A(M) t / h_vap - slow-leg burn, without reliquefaction.
    slow = result.legs[1]
    assert slow.bog_consumed_kg == pytest.approx(10 * 48 * 3.6 / .5 / 119.96)
    assert result.bog_lost_kg == pytest.approx(slow.bog_generated_kg - slow.fuel_burned_kg)
    assert result.required_fuel_mass_kg == pytest.approx(6284.77, abs=.01)


def test_invalid_volume_cannot_give_zero_bor():
    with pytest.raises(ValueError, match="gross_volume"):
        af.boil_off(af.TankGeometry(math.nan, 3, 15, 155), TANK)


def test_small_integer_passenger_counts():
    import numpy as np

    result = af.tonnage(10000, 6000, 7, 10, np.uint8(200), np.uint8(60))
    assert result.passenger_term == pytest.approx(1.6 * (200 + 60 / 10))
    assert result.net_tonnage == pytest.approx(1769.876, abs=.001)


def test_ambient_methanol_carries_no_excess_vent():
    # Ambient liquid makes no boil-off, so only the burn is carried:
    # 5125 kWh x 3.6 MJ/kWh / (0.5 x 19.9 MJ/kg) = 1854.2714 kg. Without the
    # ambient-liquid guard the excess-gas term added 50.0747 kg (1904.3460 kg).
    result = af.size_fuel_chain_voyage(
        [af.SeaLeg(500, 10, 100), af.SeaLeg(1000, 5, 0)], 100, .5, 1, .5,
        af.TankParameters(insulation_heat_flux_w_per_m2=10),
        fuel=af.fuel_preset("methanol"), fuel_margin_fraction=0,
    )
    assert result.required_fuel_mass_kg == pytest.approx(5125 * 3.6 / (0.5 * 19.9), rel=1e-9)
    assert result.required_fuel_mass_kg == pytest.approx(1854.2714, abs=1e-4)
    assert result.bog_lost_kg == 0.0
