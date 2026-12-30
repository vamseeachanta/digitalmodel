"""Inputs refused after the 20 Dec 2026 input sweep (#5364), group A of PRO-73.

Covers production engineering, power, reservoir, economics, alternative-fuel
ship sizing, foam system, materials, corrosion and corrosion allowance.
Each case in ``BAD`` returned a number, a zero or a pass on main for a NaN or a
negative input with no physical meaning; each must now raise and name the input.
``VALID`` pins the results of valid inputs to the values main returned, so the
checks do not move a valid answer. Signed inputs (temperatures in degC/degF,
wind angles, cash flows, elevation changes, heat loads) are left alone; their
rows are marked harmless in ``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import importlib
import math
import warnings

import pytest

from digitalmodel.alt_fuel_ship_sizing import lh2_fuel_chain as lh2
from digitalmodel.corrosion import galvanic_screening as gs
from digitalmodel.corrosion_allowance import allowance as ca
from digitalmodel.corrosion_allowance import remaining_life as rl
from digitalmodel.economics import lng_export_economics as lng
from digitalmodel.foam_system import sizing as fs
from digitalmodel.materials import ffs_material_library as ffs
from digitalmodel.power.datacenter import campus_cost as cc
from digitalmodel.power.microgrid import droop_control as dc
from digitalmodel.production_engineering import esp_pump_hydraulics as esp
from digitalmodel.production_engineering import marginal_well_economics as mwe
from digitalmodel.production_engineering import vlp_correlations as vlp
from digitalmodel.reservoir import volumetrics as vol

# The package re-exports a function named ``tonnage`` over the module name.
ton = importlib.import_module("digitalmodel.alt_fuel_ship_sizing.tonnage")

NAN = math.nan

FLOW = vlp.FlowConditions(1000.0, 0.3, 500.0)
TUBING = vlp.TubingConfig(8000.0, 2.441)
FLUID = vlp.FluidProperties()
ESP = dict(
    flow_rate_m3_per_day=1200.0, dynamic_fluid_level_m=1800.0,
    pump_setting_depth_m=2500.0, wellhead_pressure_kpa=2000.0,
    specific_gravity=0.85, tubing_inner_diameter_m=0.076,
    head_per_stage_m=15.0, bhp_per_stage_hp=4.0, max_stages=140,
    motor_rating_hp=250.0, min_rate_m3_per_day=600.0,
    max_rate_m3_per_day=2000.0, hazen_williams_c=120.0,
)
TANK = lh2.TankParameters(u_value_w_per_m2_k=0.05)
PROP = fs.Proportioner(
    500.0, 4000.0, max_concentrate_flow_lpm=150.0, rated_concentration_percent=3.0
)
GOV = dc.GovernorDroop(1000.0, 5.0)
AVR = dc.AVRDroop(500.0, 5.0)
VOL = dict(
    area_acres=640.0, net_pay_ft=50.0, porosity=0.2, oil_saturation=0.75,
    formation_volume_factor=1.2,
)


def _pwf(fn=vlp.simplified_homogeneous_pwf, flow=FLOW, tubing=TUBING, fluid=FLUID, whp=200.0):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        return fn(flow, tubing, fluid, whp)


def _curve(rates=(0.0, 500.0, 1000.0), watercut=0.3, gor=500.0, tubing=TUBING,
           fluid=FLUID, whp=200.0):
    return vlp.vlp_curve(list(rates), watercut, gor, tubing, fluid, whp)


def _fuel_chain(tank=TANK, fuel=None):
    fuel = lh2.FuelProperties() if fuel is None else fuel
    return lh2.size_fuel_chain(500.0, 12.0, 3000.0, 300.0, 0.95, 0.5, tank, fuel)


def _droop_gov(**kw):
    """A governor whose fields are changed after construction."""
    gov = dc.GovernorDroop(1000.0, 5.0)
    for name, value in kw.items():
        setattr(gov, name, value)
    return gov


def _droop_avr(**kw):
    avr = dc.AVRDroop(500.0, 5.0)
    for name, value in kw.items():
        setattr(avr, name, value)
    return avr


BAD = {
    # production_engineering.vlp_correlations
    "simplified_homogeneous_pwf whp": (lambda: _pwf(whp=-200.0), "whp_psi"),
    "simplified_homogeneous_pwf depth": (
        lambda: _pwf(tubing=vlp.TubingConfig(-8000.0, 2.441)), "tubing.depth_ft"),
    "simplified_homogeneous_pwf id": (
        lambda: _pwf(tubing=vlp.TubingConfig(8000.0, NAN)), "tubing.tubing_id_in"),
    "simplified_homogeneous_pwf roughness": (
        lambda: _pwf(tubing=vlp.TubingConfig(8000.0, 2.441, -0.0006)),
        "tubing.roughness_in"),
    "simplified_homogeneous_pwf rate": (
        lambda: _pwf(flow=vlp.FlowConditions(-1000.0, 0.3, 500.0)), "flow.q_l_bopd"),
    "simplified_homogeneous_pwf watercut": (
        lambda: _pwf(flow=vlp.FlowConditions(1000.0, NAN, 500.0)), "flow.watercut"),
    "simplified_homogeneous_pwf gor": (
        lambda: _pwf(flow=vlp.FlowConditions(1000.0, 0.3, -500.0)),
        "flow.gor_scf_per_bbl"),
    "simplified_homogeneous_pwf api NaN": (
        lambda: _pwf(fluid=vlp.FluidProperties(oil_api=NAN)), "fluid.oil_api"),
    "simplified_homogeneous_pwf api at -131.5": (
        lambda: _pwf(fluid=vlp.FluidProperties(oil_api=-131.5)), "fluid.oil_api"),
    "simplified_homogeneous_pwf gas gravity": (
        lambda: _pwf(fluid=vlp.FluidProperties(gas_gravity=NAN)), "fluid.gas_gravity"),
    "simplified_homogeneous_pwf temperature": (
        lambda: _pwf(fluid=vlp.FluidProperties(temperature_f=NAN)),
        "fluid.temperature_f"),
    "hagedorn_brown_pwf": (
        lambda: _pwf(vlp.hagedorn_brown_pwf, whp=-200.0), "whp_psi"),
    "beggs_brill_pwf": (
        lambda: _pwf(vlp.beggs_brill_pwf, tubing=vlp.TubingConfig(NAN, 2.441)),
        "tubing.depth_ft"),
    "vlp_curve rate": (lambda: _curve(rates=(0.0, -500.0, 1000.0)), r"rates_bopd\[1\]"),
    "vlp_curve rate nan": (lambda: _curve(rates=(NAN, 500.0)), r"rates_bopd\[0\]"),
    "vlp_curve watercut": (lambda: _curve(watercut=-0.3), "watercut"),
    "vlp_curve gor": (lambda: _curve(gor=NAN), "gor_scf_per_bbl"),
    "vlp_curve whp": (lambda: _curve(whp=-200.0), "whp_psi"),
    # production_engineering.esp_pump_hydraulics
    "size_esp max_stages": (lambda: esp.size_esp(**{**ESP, "max_stages": NAN}), "max_stages"),
    # production_engineering.marginal_well_economics
    "monthly_rate initial_rate": (lambda: mwe.monthly_rate(-100.0, 0.3, 0.5, 12), "initial_rate"),
    "monthly_rate decline": (
        lambda: mwe.monthly_rate(100.0, -0.3, 0.5, 12), "decline_rate_per_yr"),
    "monthly_rate b_factor": (lambda: mwe.monthly_rate(100.0, 0.3, NAN, 12), "b_factor"),
    "monthly_rate month": (lambda: mwe.monthly_rate(100.0, 0.3, 0.5, -12), "month"),
    # alt_fuel_ship_sizing
    "size_fuel_chain density": (
        lambda: _fuel_chain(fuel=lh2.FuelProperties(density_kg_per_m3=NAN)),
        "density_kg_per_m3"),
    "size_fuel_chain storage temperature": (
        lambda: _fuel_chain(fuel=lh2.FuelProperties(storage_temperature_k=NAN)),
        "storage_temperature_k"),
    "size_fuel_chain ambient": (
        lambda: _fuel_chain(tank=lh2.TankParameters(
            insulation_heat_flux_w_per_m2=1.0, ambient_temperature_k=-293.15)),
        "ambient_temperature_k"),
    "size_fuel_chain ambient nan": (
        lambda: _fuel_chain(tank=lh2.TankParameters(
            u_value_w_per_m2_k=0.05, ambient_temperature_k=NAN)),
        "ambient_temperature_k"),
    "tonnage": (lambda: ton.tonnage(NAN, 8000.0, 8.0, 12.0), "total_enclosed_volume_m3"),
    # corrosion.galvanic_screening
    "screen_couple allowable": (
        lambda: gs.screen_couple(
            "carbon_steel", "aluminum_alloy",
            environments={**gs.ENVIRONMENTS, "harsh_marine": -0.15}),
        "harsh_marine"),
    "screen_couple band": (
        lambda: gs.screen_couple("carbon_steel", "aluminum_alloy", marginal_band_v=NAN),
        "marginal_band_v"),
    # corrosion_allowance
    "allowance_table life": (
        lambda: ca.allowance_table("splash", "riser", -50.0), "design_life_yr"),
    "allowance_table credit": (
        lambda: ca.allowance_table("splash", "riser", 25.0, NAN), "coating_credit_yr"),
    "reference_spread": (lambda: ca.reference_spread(wall_mm=-40.0), "wall_mm"),
    "rate_from_readings actual": (
        lambda: rl.rate_from_readings(10.0, -9.7, 4.0), "t_actual_mm"),
    "rate_from_readings previous": (
        lambda: rl.rate_from_readings(-10.0, 9.7, 4.0), "t_previous_mm"),
    # economics.lng_export_economics
    "simple_payback_years": (
        lambda: lng.simple_payback_years(capex_usd=-10e9, annual_cash_usd=1e9), "capex_usd"),
    "discounted_payback_years capex": (
        lambda: lng.discounted_payback_years(
            capex_usd=-10e9, annual_cash_usd=1e9, rate=0.08), "capex_usd"),
    "discounted_payback_years rate": (
        lambda: lng.discounted_payback_years(
            capex_usd=10e9, annual_cash_usd=1e9, rate=-0.08), "rate"),
    "discounted_payback_years horizon": (
        lambda: lng.discounted_payback_years(
            capex_usd=10e9, annual_cash_usd=1e9, rate=0.0, horizon=-60), "horizon"),
    "breakeven_fee capex": (
        lambda: lng.breakeven_fee_usd_per_mmbtu(
            capex_usd=-12e9, contracted_mmbtu_per_year=500e6,
            fixed_opex_usd_per_year=250e6, rate=0.08, years=20), "capex_usd"),
    "breakeven_fee opex": (
        lambda: lng.breakeven_fee_usd_per_mmbtu(
            capex_usd=12e9, contracted_mmbtu_per_year=500e6,
            fixed_opex_usd_per_year=-250e6, rate=0.08, years=20),
        "fixed_opex_usd_per_year"),
    "breakeven_fee rate": (
        lambda: lng.breakeven_fee_usd_per_mmbtu(
            capex_usd=12e9, contracted_mmbtu_per_year=500e6,
            fixed_opex_usd_per_year=250e6, rate=-0.08, years=20), "rate"),
    # foam_system.sizing
    "darcy_weisbach_headloss_m": (
        lambda: fs.darcy_weisbach_headloss_m(3400.0, 100.0, 200.0, roughness_mm=NAN),
        "roughness_mm"),
    "pipe_velocity_m_s": (lambda: fs.pipe_velocity_m_s(-3400.0, 200.0), "flow_lpm"),
    "proportioner_check flow": (
        lambda: fs.proportioner_check(PROP, -4500.0, 135.0, 3.0), "design_solution_flow_lpm"),
    "proportioner_check injection": (
        lambda: fs.proportioner_check(PROP, 3400.0, NAN, 3.0), "injection_rate_lpm"),
    "proportioner_check concentration": (
        lambda: fs.proportioner_check(PROP, 3400.0, 102.0, -3.0), "concentration_percent"),
    "proportioner_check max concentrate": (
        lambda: fs.proportioner_check(
            fs.Proportioner(500.0, 4000.0, max_concentrate_flow_lpm=NAN), 3400.0, 102.0),
        "max_concentrate_flow_lpm"),
    "proportioner_check rated concentration": (
        lambda: fs.proportioner_check(
            fs.Proportioner(500.0, 4000.0, rated_concentration_percent=-3.0),
            3400.0, 102.0, 3.0),
        "rated_concentration_percent"),
    # materials.ffs_material_library
    "lower_bound_toughness fractile": (
        lambda: ffs.lower_bound_toughness(cvn_j=40.0, fractile=NAN), "fractile"),
    "lower_bound_toughness max sigma": (
        lambda: ffs.lower_bound_toughness(cvn_j=40.0, max_sigma_y_mpa=-620.0),
        "max_sigma_y_mpa"),
    # power
    "annual_energy_twh it_mw": (lambda: cc.annual_energy_twh(-1000.0, 1.2, 0.8), "it_mw"),
    "annual_energy_twh pue": (lambda: cc.annual_energy_twh(1000.0, -1.2, 0.8), "pue"),
    "power_at_frequency frequency": (
        lambda: dc.power_at_frequency(GOV, NAN), "frequency_hz"),
    "power_at_frequency droop": (
        lambda: dc.power_at_frequency(_droop_gov(droop_percent=NAN), 59.7), "droop_percent"),
    "power_at_frequency nominal": (
        lambda: dc.power_at_frequency(_droop_gov(nominal_freq_hz=-60.0), 59.7),
        "nominal_freq_hz"),
    "power_at_frequency rated": (
        lambda: dc.power_at_frequency(_droop_gov(rated_power_kw=NAN), 59.7), "rated_power_kw"),
    "GovernorDroop droop": (lambda: dc.GovernorDroop(1000.0, NAN), "droop_percent"),
    "reactive_at_voltage voltage": (
        lambda: dc.reactive_at_voltage(AVR, -470.0), "voltage_v"),
    "reactive_at_voltage droop": (
        lambda: dc.reactive_at_voltage(_droop_avr(droop_percent=NAN), 470.0), "droop_percent"),
    "reactive_at_voltage nominal": (
        lambda: dc.reactive_at_voltage(_droop_avr(nominal_voltage_v=NAN), 470.0),
        "nominal_voltage_v"),
    "reactive_at_voltage rated": (
        lambda: dc.reactive_at_voltage(_droop_avr(rated_reactive_kvar=-500.0), 470.0),
        "rated_reactive_kvar"),
    # reservoir.volumetrics
    **{
        f"ooip_stb {name}": (
            lambda name=name: vol.ooip_stb(vol.VolumetricInputs(**{**VOL, name: -VOL[name]})),
            name,
        )
        for name in VOL
    },
    "recoverable_stb ooip": (lambda: vol.recoverable_stb(-1e7, 0.25), "ooip"),
    "recoverable_stb factor": (lambda: vol.recoverable_stb(1e7, -0.25), "recovery_factor"),
    "incremental_recovery_stb ooip": (
        lambda: vol.incremental_recovery_stb(-1e7, 0.2, 0.35), "ooip"),
    "incremental_recovery_stb from": (
        lambda: vol.incremental_recovery_stb(1e7, -0.2, 0.35), "rf_from"),
    "incremental_recovery_stb to": (
        lambda: vol.incremental_recovery_stb(1e7, 0.2, -0.35), "rf_to"),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises(ValueError, match=input_name):
        call()


VALID = {
    "simplified_homogeneous_pwf": (lambda: _pwf(), 2513.0765254504336),
    "hagedorn_brown_pwf": (lambda: _pwf(vlp.hagedorn_brown_pwf), 2513.0765254504336),
    # Extra-heavy oil: API -5 gives SG 141.5 / 126.5 = 1.119 (Codex review, #5400).
    "simplified_homogeneous_pwf api -5": (
        lambda: _pwf(fluid=vlp.FluidProperties(oil_api=-5.0)), 3104.7413940661986),
    "vlp_curve": (
        lambda: _curve(),
        # At zero flow the static column is 70% API 35 oil and 30% water.
        [200 + (0.7 * 141.5 / 166.5 + 0.3) * 62.4 * 8000 / 144,
         2482.827444448706, 2513.0765254504336],
    ),
    "vlp_curve cold zero whp": (
        lambda: _curve(rates=(800.0,), watercut=0.0, gor=300.0,
                       fluid=vlp.FluidProperties(temperature_f=-10.0), whp=0.0),
        [2341.3175699427243],
    ),
    "vlp zero depth": (
        lambda: _pwf(flow=vlp.FlowConditions(100, 1, 0), tubing=vlp.TubingConfig(0, 2, 0),
                     whp=100),
        100.0,
    ),
    "size_esp": (lambda: esp.size_esp(**ESP).total_dynamic_head_m, 2425.435095346255),
    "monthly_rate hyperbolic": (lambda: mwe.monthly_rate(100.0, 0.3, 0.5, 12), 75.61436672967865),
    "monthly_rate exponential": (lambda: mwe.monthly_rate(100.0, 0.3, 0.0, 12), 74.08182206817179),
    "monthly_rate zero rate": (lambda: mwe.monthly_rate(0.0, 0.3, 0.5, 1), 0.0),
    "monthly_rate flat": (lambda: mwe.monthly_rate(50.0, 0.0, 0.0, 3), 50.0),
    "size_fuel_chain": (lambda: _fuel_chain().gross_tank_volume_m3, 145.93570801891863),
    "tonnage": (lambda: ton.tonnage(20000.0, 8000.0, 8.0, 12.0).net_tonnage, 1757.6252032937966),
    "allowance_table": (
        lambda: [r.allowance_mm for r in ca.allowance_table("splash", "riser", 25.0, 5.0)],
        [3.0],
    ),
    "reference_spread": (
        lambda: [s.wall_after_mm for s in ca.reference_spread() if s.wall_after_mm is not None],
        [9.7, 12.7, 9.7],
    ),
    "rate_from_readings": (lambda: rl.rate_from_readings(10.0, 9.7, 4.0), 0.07500000000000018),
    "simple_payback_years": (
        lambda: lng.simple_payback_years(capex_usd=10e9, annual_cash_usd=1e9), 10.0),
    "discounted_payback_years": (
        lambda: lng.discounted_payback_years(capex_usd=10e9, annual_cash_usd=1.5e9, rate=0.08),
        9.90627084924208,
    ),
    "breakeven_fee": (
        lambda: lng.breakeven_fee_usd_per_mmbtu(
            capex_usd=12e9, contracted_mmbtu_per_year=500e6,
            fixed_opex_usd_per_year=250e6, rate=0.08, years=20),
        2.9444530117556145,
    ),
    "darcy_weisbach_headloss_m": (
        lambda: fs.darcy_weisbach_headloss_m(3400.0, 100.0, 200.0), 1.3438715832020027),
    "pipe_velocity_m_s": (lambda: fs.pipe_velocity_m_s(3400.0, 200.0), 1.803756021708147),
    "proportioner_check": (
        lambda: fs.proportioner_check(PROP, 3400.0, 102.0, 3.0).utilization_percent, 85.0),
    "lower_bound_toughness charpy": (
        lambda: ffs.lower_bound_toughness(cvn_j=40.0).k_mat_mpa_sqrt_m, 75.8946638440411),
    "lower_bound_toughness master curve": (
        lambda: ffs.lower_bound_toughness(
            temperature_degc=-20.0, t0_degc=-40.0, sigma_y_mpa=450.0).k_mat_mpa_sqrt_m,
        78.81921980928634,
    ),
    "annual_energy_twh": (lambda: cc.annual_energy_twh(100.0, 1.2, 0.8), 0.84096),
    "power_at_frequency": (lambda: dc.power_at_frequency(GOV, 59.7), 99.99999999999905),
    "reactive_at_voltage": (lambda: dc.reactive_at_voltage(AVR, 470.0), 208.33333333333334),
    "ooip_stb": (lambda: vol.ooip_stb(vol.VolumetricInputs(**VOL)), 31032000.0),
    "recoverable_stb": (lambda: vol.recoverable_stb(1e7, 0.25), 2500000.0),
    "incremental_recovery_stb": (
        lambda: vol.incremental_recovery_stb(1e7, 0.2, 0.35), 1499999.9999999998),
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    call, expected = VALID[name]
    assert call() == pytest.approx(expected, rel=1e-12, abs=1e-12)


def test_signed_and_unread_inputs_still_accepted():
    """Signed quantities and unselected fields stay valid."""
    # A galvanic screen does not read the allowable of an unselected environment.
    assert gs.screen_couple(
        "carbon_steel", "aluminum_alloy",
        environments={**gs.ENVIRONMENTS, "controlled_indoor": NAN},
    ).verdict == "OK"
    # A lower target recovery factor gives a signed, negative increment.
    assert vol.incremental_recovery_stb(1e7, 0.35, 0.2) == pytest.approx(-1.5e6)
    # A negative yearly cash flow gives an infinite payback, as on main.
    assert lng.simple_payback_years(capex_usd=10e9, annual_cash_usd=-1e9) == math.inf
