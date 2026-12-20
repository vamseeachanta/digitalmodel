"""Inputs refused after the 20 Dec 2026 input sweep (#5364), PRO-73 group B.

Covers current_loads, floating_wind, marine_operations towing, orcaflex,
orcawave, riser_results, viv_screening, wave_loads, wind and wind_propulsion.
Each case in ``BAD`` returned a number, a zero or a pass on main for a NaN or a
negative input with no physical meaning; each must now raise and name the input.
``VALID`` pins the results of valid inputs to the values main returned, so the
checks do not move a valid answer. Signed inputs (rotation and wind angles,
force and velocity vectors, metacentric heights, force coefficients, seabed
clearance) are left alone; their rows are marked harmless in
``docs/audits/input-sweep-2026-12-20.csv``. The weather_window rows were already
refused on main or are missing Hs readings that end a window (#5369).
"""

from __future__ import annotations

import importlib
import math

import numpy as np
import pytest

from digitalmodel.current_loads import codes as cc, loads as cl
from digitalmodel.floating_wind import fowt_static_checks as fw
from digitalmodel.marine_operations.towing import config_optimizer as co
from digitalmodel.marine_operations.towing.design_checks import TowEquipment
from digitalmodel.marine_operations.towing.towline_analysis import Towline, solve_towline
from digitalmodel.orcaflex import model_builder as mb, mooring_design as md, riser_config as rc
from digitalmodel.orcawave import hydro_coefficients as hc, wave_spectrum as ws
from digitalmodel.riser_results import native
from digitalmodel.viv_screening import in_line_f105 as il
from digitalmodel.wave_loads import codes as wcodes, coefficients as wc
from digitalmodel.wind import coefficients as wco, gust, vortex
from digitalmodel.wind_propulsion import aero, performance as perf

# ``digitalmodel.orcaflex.viv_screening`` is shadowed by a function of that name.
ov = importlib.import_module("digitalmodel.orcaflex.viv_screening")

NAN = math.nan

OMEGA = np.array([0.0, 0.5, 1.0, 1.5])
EXPOSURE = dict(alpha_bar=1 / 6.5, b_bar=0.65, c=0.20, l_ft=500.0, eps_bar=1 / 5.0, z_min_ft=15.0)
EQUIPMENT = TowEquipment(
    continuous_bp_n=1e6, efficiency=0.8, towline_mbl_n=3e6, bridle_leg_ulc_n=3e6
)
TOWLINE = solve_towline(length_m=600.0, weight_n_m=500.0, horizontal_pull_n=5e5)
TOWLINE_FIELDS = dict(
    length_m=600.0, weight_n_m=500.0, span_m=591.3460951268448, sag_m=44.03065089105502,
    horizontal_pull_n=5e5, apex_vertical_n=1.5e5, tug_vertical_n=1.5e5,
)


def _tow(**changes):
    towline = Towline(**{**TOWLINE_FIELDS, **changes})
    return co.assess_configuration(
        equipment=EQUIPMENT, towline=towline, padeye_spacing_m=20.0, apex_angle_deg=50.0
    )


def _cat(**changes):
    args = dict(h=1e5, v=2e5, length=500.0, w=1000.0, ea=1e9)
    return fw.catenary_endpoint(**{**args, **changes})


def _gf(exposure=None, **changes):
    args = dict(gust_speed=40.0, height=100.0, width=20.0, depth=20.0,
                natural_frequency=0.5, damping_ratio=0.01)
    return gust.asce7_flexible_gust_factor(
        **{**args, **changes}, exposure={**EXPOSURE, **(exposure or {})}
    )


def _dec(**changes):
    args = dict(cf=1.0, rho=1.25, width=2.0, mean_speed=20.0,
                natural_frequency=1.0, mass_per_length=500.0)
    return gust.en1991_aerodynamic_decrement(**{**args, **changes})


def _vortex(**changes):
    args = dict(speed=5.0, diameter=1.0, natural_frequency=1.0, mass_per_length=200.0,
                rho=1.25, strouhal=0.2, lock_in_band=(0.8, 1.2), log_decrement=0.05)
    return vortex.vortex_check(**{**args, **changes})


def _wiw(**changes):
    args = dict(outer_diameter=0.273, wall_thickness=0.02, coating_thickness=0.003,
                contents_density=800.0)
    return rc.calculate_weight_in_water(**{**args, **changes})


BAD = [
    # current_loads
    ("reynolds speed", lambda: cl.reynolds_number(-1.0, 1.0), "speed"),
    ("reynolds speed nan", lambda: cl.reynolds_number(NAN, 1.0), "speed"),
    ("reynolds diameter", lambda: cl.reynolds_number(1.0, -1.0), "diameter"),
    ("reynolds nu", lambda: cl.reynolds_number(1.0, 1.0, nu=-1.19e-6), "nu"),
    ("re check diameter", lambda: cc.dnv_cd_reynolds_check(-1.0, 1.0), "diameter"),
    ("re check speed", lambda: cc.dnv_cd_reynolds_check(1.0, -1.0), "speed"),
    ("current bases cd_2sk", lambda: cc.reference_bases(-0.65), "cd_2sk"),
    ("current bases cd_2sk nan", lambda: cc.reference_bases(NAN), "cd_2sk"),
    # floating_wind
    ("catenary h", lambda: _cat(h=-1e5), "^h must"),
    ("catenary v", lambda: _cat(v=-2e5), "^v must"),
    ("catenary length", lambda: _cat(length=-500.0), "length"),
    ("catenary w", lambda: _cat(w=-1000.0), "^w must"),
    ("catenary ea", lambda: _cat(ea=-1e9), "^ea must"),
    ("catenary w nan", lambda: _cat(w=NAN), "^w must"),
    # marine_operations towing
    ("tow length", lambda: _tow(length_m=-1.0), "length_m"),
    ("tow weight", lambda: _tow(weight_n_m=-1.0), "weight_n_m"),
    ("tow span", lambda: _tow(span_m=-1.0), "span_m"),
    ("tow sag", lambda: _tow(sag_m=-1.0), "sag_m"),
    ("tow pull", lambda: _tow(horizontal_pull_n=-1.0), "horizontal_pull_n"),
    ("tow apex vertical nan", lambda: _tow(apex_vertical_n=NAN), "apex_vertical_n"),
    # orcaflex
    ("mooring line depth", lambda: mb.build_mooring_line(water_depth=-1000.0), "water_depth"),
    ("mooring line depth nan", lambda: mb.build_mooring_line(water_depth=NAN), "water_depth"),
    ("pretension H", lambda: md.calculate_pretension(-1000.0, 1500.0, 1000.0, 2000.0),
     "horizontal_tension"),
    ("pretension length", lambda: md.calculate_pretension(1000.0, 1500.0, 1000.0, -2000.0),
     "suspended_length"),
    ("pretension weight nan", lambda: md.calculate_pretension(1000.0, 1500.0, NAN, 2000.0),
     "submerged_weight_per_m"),
    ("line length depth", lambda: md.estimate_line_length(-1000.0), "water_depth"),
    ("line length scope", lambda: md.estimate_line_length(1000.0, -3.0), "scope_ratio"),
    ("wiw od", lambda: _wiw(outer_diameter=-0.273), "outer_diameter"),
    ("wiw wt", lambda: _wiw(wall_thickness=-0.02), "wall_thickness"),
    ("wiw coating t", lambda: _wiw(coating_thickness=-0.003), "coating_thickness"),
    ("wiw steel rho", lambda: _wiw(steel_density=-7850.0), "steel_density"),
    ("wiw sea rho", lambda: _wiw(seawater_density=-1025.0), "seawater_density"),
    ("wiw coating rho", lambda: _wiw(coating_density=-900.0), "coating_density"),
    ("wiw contents rho", lambda: _wiw(contents_density=-800.0), "contents_density"),
    ("viv amplitude decimals", lambda: ov.estimate_response_amplitude(6.0, 0.3, 1.0, decimals=-1),
     "decimals"),
    ("viv amplitude decimals nan",
     lambda: ov.estimate_response_amplitude(2.0, 0.3, 1.0, decimals=NAN), "decimals"),
    # orcawave
    ("restoring volume", lambda: hc.create_hydrostatic_restoring(-1e4, 2000.0, 2.0, 100.0),
     "displaced_volume_m3"),
    ("restoring area", lambda: hc.create_hydrostatic_restoring(1e4, -2000.0, 2.0, 100.0),
     "waterplane_area_m2"),
    ("restoring rho", lambda: hc.create_hydrostatic_restoring(1e4, 2000.0, 2.0, 100.0, rho=-1025.0),
     "rho"),
    ("restoring g", lambda: hc.create_hydrostatic_restoring(1e4, 2000.0, 2.0, 100.0, g=-9.81), "^g must"),
    ("restoring gm_t nan", lambda: hc.create_hydrostatic_restoring(1e4, 2000.0, NAN, 100.0), "gm_t"),
    ("issc hs", lambda: ws.issc_spectrum(OMEGA, -3.0, 7.0), "hs"),
    ("issc tz", lambda: ws.issc_spectrum(OMEGA, 3.0, -7.0), "tz"),
    ("issc omega", lambda: ws.issc_spectrum(-OMEGA, 3.0, 7.0), "omega"),
    ("issc omega nan", lambda: ws.issc_spectrum(np.array([NAN, 0.5]), 3.0, 7.0), "omega"),
    ("ochi hs1", lambda: ws.ochi_hubble(OMEGA, -3.0, 8.0, 1.0, 2.0, 14.0, 2.0), "hs1"),
    ("ochi tp1", lambda: ws.ochi_hubble(OMEGA, 3.0, -8.0, 1.0, 2.0, 14.0, 2.0), "tp1"),
    ("ochi hs2", lambda: ws.ochi_hubble(OMEGA, 3.0, 8.0, 1.0, -2.0, 14.0, 2.0), "hs2"),
    ("ochi tp2", lambda: ws.ochi_hubble(OMEGA, 3.0, 8.0, 1.0, 2.0, -14.0, 2.0), "tp2"),
    ("ochi omega", lambda: ws.ochi_hubble(-OMEGA, 3.0, 8.0, 1.0, 2.0, 14.0, 2.0), "omega"),
    ("ochi omega nan",
     lambda: ws.ochi_hubble(np.array([NAN, 0.5]), 3.0, 8.0, 1.0, 2.0, 14.0, 2.0), "omega"),
    # riser_results
    ("touchdown arc negative", lambda: native.final_touchdown([0, 10, 20, -30, 40], [5, 0, 5, 0, 0], 0),
     "arcs"),
    ("touchdown arc first", lambda: native.final_touchdown([-1, 10, 20, 30, 40], [5, 0, 5, 0, 0], 0),
     "arcs"),
    # viv_screening
    ("ks mass ratio", lambda: il.stability_parameter(-2.0, 0.05), "mass_ratio"),
    ("ks damping ratio", lambda: il.stability_parameter(2.0, -0.05), "damping_ratio"),
    ("ks damping nan", lambda: il.stability_parameter(2.0, NAN), "damping_ratio"),
    ("build mass ratio", lambda: il.build("normal", "well_defined", -2.0, 0.05), "mass_ratio"),
    ("build damping ratio", lambda: il.build("normal", "well_defined", 2.0, -0.05), "damping_ratio"),
    ("reduction turbulence", lambda: il.reduction_factors(-0.1, 30.0), "turbulence"),
    ("reduction angle", lambda: il.reduction_factors(0.1, -30.0), "flow_angle_deg"),
    # wave_loads
    ("dnv_cm cds", lambda: wc.dnv_cm(10.0, -0.65), "cds"),
    ("dnv_cm cds nan", lambda: wc.dnv_cm(2.0, NAN), "cds"),
    ("dnv_cm kc", lambda: wc.dnv_cm(-10.0, 0.65), "kc"),
    ("wake cds", lambda: wc.dnv_wake_amplification(5.0, -0.65), "cds"),
    ("wave bases psi", lambda: wcodes.reference_bases(-1.0), "psi_high_kc"),
    # wind
    ("slenderness length", lambda: wco.en1991_effective_slenderness(-25.0, 1.0), "length"),
    ("slenderness width", lambda: wco.en1991_effective_slenderness(25.0, -1.0), "width"),
    ("gust depth", lambda: _gf(depth=-20.0), "depth"),
    ("gust width", lambda: _gf(width=-20.0), "width"),
    ("gust alpha_bar", lambda: _gf({"alpha_bar": -0.15}), "alpha_bar"),
    ("gust c", lambda: _gf({"c": -0.2}), "exposure.c must"),
    ("gust eps_bar", lambda: _gf({"eps_bar": -0.2}), "eps_bar"),
    ("gust z_min nan", lambda: _gf({"z_min_ft": NAN}), "z_min_ft"),
    ("gust z_min", lambda: _gf({"z_min_ft": -15.0}), "z_min_ft"),
    ("decrement cf", lambda: _dec(cf=-1.0), "cf"),
    ("decrement rho", lambda: _dec(rho=-1.25), "rho"),
    ("decrement width", lambda: _dec(width=-2.0), "width"),
    ("decrement speed", lambda: _dec(mean_speed=-20.0), "mean_speed"),
    ("decrement frequency", lambda: _dec(natural_frequency=-1.0), "natural_frequency"),
    ("decrement mass", lambda: _dec(mass_per_length=-500.0), "mass_per_length"),
    ("vortex speed", lambda: _vortex(speed=-5.0), "speed"),
    ("vortex speed nan", lambda: _vortex(speed=NAN), "speed"),
    # wind_propulsion
    ("apparent ship speed nan", lambda: aero.apparent_wind(NAN, 10.0, 90.0), "ship_speed_mps"),
    ("apparent tws nan", lambda: aero.apparent_wind(5.0, NAN, 90.0), "tws_mps"),
    ("apparent twa nan", lambda: aero.apparent_wind(5.0, 10.0, NAN), "twa_deg"),
    ("heel g", lambda: aero.heel_angle_deg(1e6, 1e4, 2.0, g=-9.80665), "^g must"),
    ("heel moment nan", lambda: aero.heel_angle_deg(NAN, 1e4, 2.0), "heel_moment_nm"),
    ("wind height v10", lambda: aero.wind_at_height(-10.0, 30.0), "v10_mps"),
    ("wind height alpha", lambda: aero.wind_at_height(10.0, 30.0, alpha=-0.1), "alpha"),
    ("wind height cap nan", lambda: aero.wind_at_height(10.0, 30.0, z_cap_m=NAN), "z_cap_m"),
    ("unit table aws", lambda: perf.unit_coefficient_table([-5.0], [60.0]), "aws_mps"),
    ("unit table rho", lambda: perf.unit_coefficient_table([5.0], [60.0], rho=-1.225), "rho"),
    ("unit table awa nan", lambda: perf.unit_coefficient_table([5.0], [NAN]), "awa_deg"),
]


@pytest.mark.parametrize(("call", "name"), [(c, n) for _, c, n in BAD], ids=[i for i, _, _ in BAD])
def test_bad_input_is_refused(call, name):
    with pytest.raises(ValueError, match=name):
        call()


VALID = [
    ("reynolds", lambda: cl.reynolds_number(1.0, 1.0), 840336.1344537815),
    ("re check", lambda: cc.dnv_cd_reynolds_check(1.0, 1.0)["reynolds"], 840336.1344537815),
    ("current bases", lambda: cc.reference_bases(0.65)[8].cd, 0.65),
    ("catenary", lambda: _cat(), (444.413547517881, 123.62679774997898)),
    ("tow", lambda: co.assess_configuration(
        equipment=EQUIPMENT, towline=TOWLINE, padeye_spacing_m=20.0, apex_angle_deg=50.0
    ).leg_safety_factor, 10.417025051091802),
    ("tow signed vertical", lambda: _tow(apex_vertical_n=-1.5e5).leg_safety_factor,
     10.417025051091802),
    ("mooring line", lambda: mb.build_mooring_line(water_depth=1000.0)["objects"]["line"]["EndBX"],
     2291.28784747792),
    ("pretension", lambda: md.calculate_pretension(1000.0, 1500.0, 1000.0, 2000.0),
     2236.06797749979),
    ("line length", lambda: md.estimate_line_length(1000.0, 3.0), 3300.0),
    ("weight in water", lambda: _wiw(), 966.685801405709),
    ("viv amplitude", lambda: ov.estimate_response_amplitude(6.0, 0.3, 1.0, decimals=4), 0.8607),
    ("viv amplitude 0", lambda: ov.estimate_response_amplitude(6.0, 0.3, 1.0, decimals=0), 1.0),
    ("viv amplitude none", lambda: ov.estimate_response_amplitude(5.0, 0.3, 1.0, decimals=None),
     0.6455309823187934),
    ("restoring", lambda: [hc.create_hydrostatic_restoring(1e4, 2000.0, 2.0, 100.0)[i][i]
                           for i in (2, 3, 4)], [20110500.0, 201105000.0, 10055250000.0]),
    ("issc", lambda: ws.issc_spectrum(OMEGA, 3.0, 7.0).tolist(),
     [0.0, 0.5454441872136094, 0.37811593700158136, 0.05877305098889232]),
    ("ochi", lambda: ws.ochi_hubble(OMEGA, 3.0, 8.0, 1.0, 2.0, 14.0, 2.0).tolist(),
     [0.0, 1.0072290331902836, 0.6727079139827017, 0.12850295453078775]),
    ("touchdown", lambda: native.final_touchdown([0, 10, 20, 30, 40], [5, 0, 5, 0, 0], 0)[0], 30.0),
    ("ks", lambda: il.stability_parameter(2.0, 0.05), 0.9869604401089358),
    ("reduction", lambda: il.reduction_factors(0.1, 30.0), (0.426357781189187, 0.588235294117647)),
    ("build", lambda: il.build("normal", "well_defined", 2.0, 0.05, 0.1, 30.0).k_s,
     0.9869604401089358),
    ("dnv_cm", lambda: wc.dnv_cm(10.0, 0.65), 1.692),
    ("wake", lambda: wc.dnv_wake_amplification(5.0, 0.65), 0.5969230769230768),
    ("wave bases", lambda: wcodes.reference_bases(1.0)[0].psi_high_kc, 1.0),
    ("slenderness", lambda: wco.en1991_effective_slenderness(25.0, 1.0), 22.857142857142858),
    ("gust factor", lambda: _gf().value, 0.9439456902430785),
    ("decrement", lambda: _dec(), 0.05),
    ("vortex", lambda: _vortex().reduced_velocity, 5.0),
    ("apparent wind", lambda: (aero.apparent_wind(5.0, 10.0, 90.0).speed_mps,
                               aero.apparent_wind(5.0, 10.0, 90.0).angle_deg),
     (11.180339887498949, 63.43494882292201)),
    ("heel", lambda: aero.heel_angle_deg(1e6, 1e4, 2.0), 0.2921284422050414),
    ("wind at height", lambda: aero.wind_at_height(10.0, 30.0), 11.29830963909753),
    ("unit table", lambda: perf.unit_coefficient_table([5.0], [60.0])[0]["thrust_per_cl_n_m2"],
     13.261013995449217),
]


@pytest.mark.parametrize(("call", "expected"), [(c, e) for _, c, e in VALID],
                         ids=[i for i, _, _ in VALID])
def test_valid_result_unchanged(call, expected):
    assert call() == pytest.approx(expected, rel=1e-12)
