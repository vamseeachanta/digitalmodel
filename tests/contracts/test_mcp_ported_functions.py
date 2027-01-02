"""Contract for the digitalmodel functions that the aceengineer.com MCP tools port.

The table is ``tests/contracts/mcp_ported_functions.yaml`` (issue #5044). For
each function the test checks that it imports, that its parameter names are
unchanged, and that one reference call returns the pinned value to a relative
tolerance of 1e-9. A rename, a reordered parameter or a changed result fails
here, in the pull request gate, before the website parity suite sees it.
"""

from __future__ import annotations

import importlib
import inspect
import math
import warnings
from datetime import datetime
from pathlib import Path

import pytest
import yaml

TABLE = Path(__file__).with_name("mcp_ported_functions.yaml")
ENTRIES = yaml.safe_load(TABLE.read_text(encoding="utf-8"))["functions"]
REL_TOL = 1e-9


def test_printed_ttr_weight_reproduces_base_tension():
    entry = next(e for e in ENTRIES if e["tool"] == "ttr_static_screen")
    weight = entry["source"].split("w = ")[1].split()[0]
    assert f"0.4 x {weight} x 1500 = {0.4 * float(weight) * 1500:.3f} N" in entry["source"]
    assert 0.4 * float(weight) * 1500 == pytest.approx(entry["expected"], rel=REL_TOL)


def test_preheat_method_attribution_is_assumed():
    entry = next(e for e in ENTRIES if e["tool"] == "weld_preheat")
    assert "EN 1011-2 method B, CET, assumed" in entry["source"]


def barge_table_row(path_tail):
    return next(e for e in ENTRIES if e["path"].endswith(path_tail))


def test_barge_wave_rows_agree_with_the_cosine_wave_closed_form():
    # Uniform box barge, L = 100 m, B = 20 m, rho 1.025 t/m3, H = 5 m, wave of hull
    # length (aceengineer-website parity cases 10 and 11). Net load rho B a cos(k u),
    # a = H / 2, k = 2 pi / L, gives M(u) = (rho B a / k^2)(1 + cos k u): midship
    # M = rho B H L^2 / (4 pi^2); EI w'' = -M g measured from the end chord gives
    # w(mid) = g rho B a (L^2 / 8 + 2 / k^2) / (k^2 E I). The engine integrates the
    # stations by the trapezoidal rule (400 per strip), so 1e-4 covers the difference.
    length, rho, breadth, amp = 100.0, 1.025, 20.0, 2.5
    k = 2.0 * math.pi / length
    moment = rho * breadth * 5.0 * length**2 / (4.0 * math.pi**2)
    assert barge_table_row("box_barge_wave_bending")["expected"] == pytest.approx(moment, rel=1e-4)
    w = 9.81e3 * rho * breadth * amp * (length**2 / 8.0 + 2.0 / k**2) / (k**2 * 200e9 * 13.65)
    assert barge_table_row("hull_girder_deflection")["expected"] == pytest.approx(-w, rel=1e-4)


# portedFrom of aceengineer-website mcp-server/tools/barge-longitudinal-strength.js
# (website main, 30 Dec 2026): every function the tool ports has a row here.
BARGE_PORTED_FROM = [
    "digitalmodel.naval_architecture.barge_longitudinal_strength.check_barge_strength",
    "digitalmodel.naval_architecture.hull_girder_screening.section_properties",
    "digitalmodel.naval_architecture.hull_girder_screening.still_water_from_strips",
    "digitalmodel.naval_architecture.hull_girder_strength.bending_stress_mpa",
    "digitalmodel.naval_architecture.hull_girder_deflection.hull_girder_deflection",
    "digitalmodel.naval_architecture.box_barge_wave_bending.box_barge_wave_bending",
    "digitalmodel.structural.weld_strength_aisc.utilization",
]


def test_every_barge_tool_ported_function_has_a_row():
    paths = {e["path"] for e in ENTRIES if e["tool"] == "barge_longitudinal_strength"}
    assert sorted(set(BARGE_PORTED_FROM) - paths) == []


def test_barge_fig_51_3_rows_agree_with_the_hand_integration():
    # Barrass and Derrett Fig. 51.3 loading (website parity case 1): net load
    # w - b = -5, +7, +1, -3 t/m over four 8 m holds; shear -40 t at 8 m, zero at
    # 8 + 40 / 7 m; M there = -(40 x 8 / 2) - (40 x (40 / 7) / 2) = -1920 / 7 t m.
    # Section: 0.1 m2 at 0 and 4 m, 0.06 m2 at 2 m with 0.08 m4 own: I = 0.88 m4,
    # Z = 0.44 m3; stress = (1920 / 7) x 9.81 / (0.44 x 1000) MPa.
    moment = 1920.0 / 7.0
    stress = moment * 9.81 / 440.0
    assert barge_table_row("still_water_from_strips")["expected"] == pytest.approx(-moment, rel=1e-12)
    assert barge_table_row("section_properties")["expected"] == pytest.approx(0.88, rel=1e-12)
    assert barge_table_row("check_barge_strength")["expected"] == pytest.approx(0.44, rel=1e-12)
    assert barge_table_row("bending_stress_mpa")["expected"] == pytest.approx(stress, rel=1e-12)
    assert barge_table_row("weld_strength_aisc.utilization")["expected"] == pytest.approx(stress / 10.0, rel=1e-12)


# portedFrom of aceengineer-website mcp-server/tools/padeye-check.js (website
# #890, merged 31 Dec 2026): every function the tool ports has a row here.
PADEYE_PORTED_FROM = [
    "digitalmodel.lifting_lug.padeye_checks.padeye_bearing_stress",
    "digitalmodel.lifting_lug.padeye_checks.padeye_pullout_shear_area",
    "digitalmodel.lifting_lug.padeye_checks.padeye_net_tension_area",
    "digitalmodel.lifting_lug.padeye_checks.cheek_plate_load",
]


def test_every_padeye_tool_ported_function_has_a_row():
    paths = [e["path"] for e in ENTRIES if e["tool"] == "padeye_check"]
    assert sorted(paths) == sorted(PADEYE_PORTED_FROM), "one row per ported function, none beyond the tool's list"


def test_padeye_rows_agree_with_the_hand_check():
    # aceengineer-website #837 tool example: 500 kN, 90 mm pin, 94 mm hole, one
    # main plate R 180 x 40 mm, two cheek plates R 150 x 20 mm (N, mm).
    # T = 40 + 2 x 20 = 80 mm; f_p = 500000 / (90 x 80) = 69.444 MPa;
    # A_s = 2 [(180 - 47) 40 + 2 (150 - 47) 20] = 2 (5320 + 4120) = 18880 mm2;
    # A_n = (360 - 94) 40 + 2 (300 - 94) 20 = 10640 + 8240 = 18880 mm2;
    # one cheek plate carries 500000 x 20 / 80 = 125000 N.
    rows = {e["path"].rsplit(".", 1)[1]: e["expected"] for e in ENTRIES if e["tool"] == "padeye_check"}
    assert rows["padeye_bearing_stress"] == pytest.approx(500000.0 / (90.0 * 80.0), rel=1e-12)
    assert rows["padeye_pullout_shear_area"] == pytest.approx(2.0 * (133.0 * 40.0 + 2.0 * 103.0 * 20.0), rel=1e-12)
    assert rows["padeye_net_tension_area"] == pytest.approx(266.0 * 40.0 + 2.0 * 206.0 * 20.0, rel=1e-12)
    assert rows["cheek_plate_load"] == pytest.approx(500000.0 * 20.0 / 80.0, rel=1e-12)


# portedFrom of aceengineer-website mcp-server/tools/surface-pressure-masp.js
# (website #884, merged 30 Dec 2026; aceengineer-website#835).
MASP_PORTED_FROM = ["digitalmodel.well.drilling.masp.masp_screen"]


def test_every_masp_tool_ported_function_has_a_row():
    paths = [e["path"] for e in ENTRIES if e["tool"] == "surface_pressure_masp"]
    assert sorted(paths) == sorted(MASP_PORTED_FROM), "one row per ported function, none beyond the tool's list"


def test_masp_row_agrees_with_the_hand_check():
    # aceengineer-website #835 tool example (made up): WD 5000 ft, TD 20000 ft,
    # shoe 15000 ft, MW 14 ppg, overbalance 0.5 ppg, influx 1000 ft of 3 ppg.
    # P_bh = 0.052 x 13.5 x 20000 = 14040 psi; full evacuation to 3 ppg gas
    # leaves 14040 - 0.052 x 3 x 20000 = 10920 psi at surface, the largest of
    # shut-in 52, partial 3255.2 and full 10920 psi.
    [row] = [e for e in ENTRIES if e["tool"] == "surface_pressure_masp"]
    assert row["output"] == "masp_psi"
    assert row["expected"] == pytest.approx(0.052 * 13.5 * 20000.0 - 0.052 * 3.0 * 20000.0, rel=1e-12)


def test_masp_reference_call_is_governed_by_full_evacuation():
    # The pinned masp_psi is the full-evacuation case of the tool example, not
    # shut-in (52 psi) or partial evacuation (3255.2 psi).
    result = CALLS["masp_screen"](resolve("digitalmodel.well.drilling.masp.masp_screen"))
    assert result.governing_case == "full_evacuation"
    assert result.masp_psi == result.masp_full_psi
    assert result.shut_in_surface_psi == pytest.approx(0.052 * ((14.0 - 3.0) * 1000.0 - 0.5 * 20000.0), rel=1e-12)


WIND_ASSIST_PORTED_FROM = ["digitalmodel.wind_propulsion.thrust_heel.thrust_and_heel_screen"]


def test_every_wind_assist_tool_ported_function_has_a_row():
    paths = [e["path"] for e in ENTRIES if e["tool"] == "wind_assist_thrust_and_heel"]
    assert sorted(paths) == sorted(WIND_ASSIST_PORTED_FROM), "one row per ported function, none beyond the tool's list"


def test_wind_assist_row_agrees_with_the_hand_check():
    # q A = 0.5 x 1.225 x 10^2 x 500 = 30,625 N. In a beam wind thrust = L and side force = D,
    # so spin ratio 2 gives the most thrust, 8 x 30,625 = 245,000 N, and spin ratio 3 the
    # worst heeling moment, 6 x 30,625 x 15 = 2,756,250 N m.
    [row] = [e for e in ENTRIES if e["tool"] == "wind_assist_thrust_and_heel"]
    qa = 0.5 * 1.225 * 10.0**2 * 500.0
    assert row["output"] == "thrust_n"
    assert row["expected"] == pytest.approx(8.0 * qa, rel=1e-12)
    fn = resolve(row["path"])
    result = fn(**WIND_ASSIST_EXAMPLE)
    assert result["best_thrust"]["setting"] == 2.0
    assert result["worst_heel"]["setting"] == 3.0
    assert result["worst_heel"]["heel_moment_nm"] == pytest.approx(6.0 * qa * 15.0, rel=1e-12)


# portedFrom of aceengineer-website mcp-server/tools/cement-volumes.js
# (website #887, merged 1 Jan 2027; aceengineer-website#834). The tool names the
# class; its result comes from two methods, one row each.
CEMENT_PORTED_FROM = "digitalmodel.well.drilling.cementing.PrimaryCementing"
CEMENT_EXAMPLE = dict(
    # aceengineer-website #834 tool example (made up): 9-5/8 in casing, 8.681 in
    # bore, in a 12.25 in hole; shoe 10000 ft, collar 9920 ft, 20 % excess.
    hole_diameter_in=12.25, casing_od_in=9.625, casing_id_in=8.681,
    shoe_depth_ft=10000.0, float_collar_depth_ft=9920.0, annular_excess_fraction=0.2,
)


def test_every_cement_tool_method_has_a_row():
    paths = [e["path"] for e in ENTRIES if e["tool"] == "cement_volumes"]
    assert sorted(paths) == [f"{CEMENT_PORTED_FROM}.plan", f"{CEMENT_PORTED_FROM}.top_of_cement_ft"]


def test_cement_rows_agree_with_the_hand_check():
    # Capacity (pi / 4) d^2 x 12 / 9702 bbl/ft, d in inches (42 gal x 231 in^3 = 9702 in^3).
    # Annulus (12.25 - 9.625)(12.25 + 9.625) = 57.421875 in^2 over 2000 ft with 20 % excess,
    # plus the 80 ft shoe track of 8.681^2 = 75.359761 in^2:
    # slurry = c (1.2 x 57.421875 x 2000 + 75.359761 x 80), c = 3 pi / 9702 = 9.71411e-4.
    c = 3.0 * math.pi / 9702.0
    rows = {e["path"].rsplit(".", 1)[1]: e for e in ENTRIES if e["tool"] == "cement_volumes"}
    assert rows["plan"]["output"] == "total_slurry_bbl"
    assert rows["plan"]["expected"] == pytest.approx(
        c * (1.2 * 57.421875 * 2000.0 + 8.681**2 * 80.0), rel=1e-12)
    assert rows["plan"]["expected"] == pytest.approx(139.731, abs=5e-4)
    # 139.7 bbl placed: top = 10000 - (139.7 - track) / (1.2 x annular) ft.
    track, annulus = c * 8.681**2 * 80.0, 1.2 * c * 57.421875
    assert rows["top_of_cement_ft"]["expected"] == pytest.approx(
        10000.0 - (139.7 - track) / annulus, rel=1e-12)


def resolve(path: str):
    """Import ``path``; the tail may be ``Class.method``."""
    parts = path.split(".")
    for i in range(len(parts), 0, -1):
        try:
            obj = importlib.import_module(".".join(parts[:i]))
        except ModuleNotFoundError:
            continue
        for name in parts[i:]:
            obj = getattr(obj, name)
        return obj
    raise ImportError(path)


# ---------------------------------------------------------------------------
# Reference calls, one per table entry, keyed by call or the function's last name.
# Inputs are the cases cited in the table's ``source`` field.
# ---------------------------------------------------------------------------


def _weld_fatigue_quickcheck(fn):
    from digitalmodel.fatigue.weld_fatigue_quickcheck import StressBin

    return fn(
        [StressBin(90.0, 10000)],
        "F",
        environment="air",
        thickness_mm=25,
        design_life_years=25,
        block_years=1,
        allowable_damage=1,
    )


_HS_SERIES = [1, 1, 2.5, 1, 1.5, 1, 1, 3]


def _assess_weather_window(fn):
    return fn(_HS_SERIES, 1.5, 12, 3, None)


def _analyse_persistence(fn):
    import numpy as np

    return fn(np.array(_HS_SERIES, dtype=float), 1.5, 3.0)


def _design_cp_system(fn):
    from digitalmodel.cathodic_protection.anode_sizing import AnodeSizingInput, AnodeType

    inp = AnodeSizingInput(
        surface_area_m2=8000,
        coating_breakdown_factor=1,
        current_density_mA_m2=100,
        initial_breakdown_factor=1,
        final_breakdown_factor=1,
        initial_current_density_mA_m2=200,
        final_current_density_mA_m2=130,
        design_life_years=25,
        anode_type=AnodeType("stand_off"),
        anode_length_m=2,
        anode_radius_m=0.1076,
        anode_net_mass_kg=200,
        resistivity_ohm_m=0.3,
        anode_capacity_Ah_kg=2000.0,
        utilization_factor=0.9,
        driving_voltage_V=0.25,
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return fn(inp, edition="2010")


def _anode_capacity(fn):
    from digitalmodel.cathodic_protection.b401_tables import AnodeEnvironment, AnodeMaterial

    return fn(AnodeMaterial.ALUMINIUM, AnodeEnvironment.SEAWATER, "2010")


def _design_driving_voltage(fn):
    from digitalmodel.cathodic_protection.b401_tables import AnodeMaterial

    return fn(AnodeMaterial.ALUMINIUM, "2010")


def _equivalent_radius_from_mass(fn):
    return fn(200.0, 2.0, 2700.0, "2010")


def _arps_decline_analysis(fn):
    from digitalmodel.marine_ops.reservoir.modeling import ProductionData, ProductionForecast

    # 24 months declining 3 % a month from 1000 bopd, starting January 2020.
    rates = [1000.0 * 0.97**i for i in range(24)]
    pf = ProductionForecast()
    pf.add_production_data(
        [ProductionData("w", datetime(2020 + i // 12, i % 12 + 1, 1), oil_rate=q) for i, q in enumerate(rates)]
    )
    return pf.arps_decline_analysis("exponential")


def _monthly_rate(fn):
    return fn(1000.0, 0.4, 0.5, 12)


_X65 = dict(D=0.32385, t=0.0127)


def _api_burst_pressure(fn):
    from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial

    return fn(_X65["D"], _X65["t"], PipeMaterial("x", 448.16, 530.9))


def _api_collapse_pressure(fn):
    return fn(_X65["D"], _X65["t"], 448.16, 207000, 0.3)


def _api_elastic_collapse_pressure(fn):
    return fn(_X65["D"], _X65["t"], 207000, 0.3)


def _dnv_f101_single_defect(fn):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return fn(30, 0.375, 0.15, 8, 66700)


def _submerged_weight_per_meter(fn):
    return fn(_X65["D"], _X65["t"], 7850, 2400, 0.04, 0, 1025)


def _absolute_stability_margin(fn):
    return fn(600, 200, 100, 0.5, 1.25)


def _hydrodynamic_loads(fn):
    return fn(0.4239, 1, 0.5, 1025, 0.7, 3.29, 0.9)


def _solve_catenary(fn):
    from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
    from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties

    # Diameter, MBL and EA do not enter the inextensible solution.
    line = MooringLineProperties(
        line_type=list(LineType)[0], length=500, diameter=1.0, mbl=1.0, weight_water=1000, ea=1.0
    )
    analyzer = CatenaryAnalyzer(water_depth=100)
    return fn.__get__(analyzer)(line, 981, 100)


def _weather_window_operability(fn):
    import numpy as np
    from digitalmodel.marine_ops.installation.models import OperabilityResult

    op = OperabilityResult(0.0, np.array([1, 2, 1.5], float), "", 0.0, {"tp_range_s": np.array([6, 8, 10], float)})
    return fn(op, np.array([1, 2], float), np.array([6, 8, 10], float), np.array([[12, 3, 5], [1, 7, 2]], float))


def _calculate_two_leg_sling_forces(fn):
    return fn(100, 0)


def _api_internal_pressure_check(fn):
    from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial

    return fn(25, 0, _X65["D"], _X65["t"], PipeMaterial("x", 448.16, 530.9), 0.9, "design")


def _slay_bending_check(fn):
    return fn(
        0.508, 200, 150, t=0.0127, SMYS=448.16, sagbend_depth=300, overbend_depth=0, ovality=0.005,
        manufacturing="seamless", strain_amplification=1, bending_safety_factor=2,
    )


def _dnv_maop(fn):
    from digitalmodel.subsea.pipeline.pipeline_pressure import PipeMaterial

    return fn(0.5, 0.02, PipeMaterial("x", 450, 500), "low")


def _api_arrestor_limit(fn):
    return fn(_X65["D"], _X65["t"], 448.16)


def _drift_to_hazard(fn):
    from digitalmodel.data_systems.drift_trajectory import ConstantDriftCase

    # Constant velocity is independent of the origin, epoch and step duration.
    flow = ConstantDriftCase(
        longitude_deg=0, latitude_deg=0, release_time=datetime(2000, 1, 1),
        duration_s=1, time_step_s=1,
        current_east_m_s=0.5, current_north_m_s=0,
        wind_east_m_s=15, wind_north_m_s=0, wind_drift_factor=0.02,
    )
    return fn(flow, wave_east_m_s=0.2, wave_north_m_s=0, hazard_distance_m=1800)


def _screen_ttr(fn):
    # 1500 m riser, 10.75 in x 0.797 in casing with 4.5 in tubing, oil contents, TF 1.4
    # (tests/subsea/riser/test_ttr_screening.py CASE). Base tension = (TF - 1) w L.
    return fn(
        length_m=1500.0, outer_diameter_m=0.27305, wall_thickness_m=0.020244,
        inner_strings=((0.1143, 0.00688),), steel_density_kg_m3=7850.0, youngs_modulus_pa=207.0e9,
        contents_density_kg_m3=800.0, seawater_density_kg_m3=1025.0, top_offset_m=0.0,
        current_load_n_per_m=0.0, minimum_tension_factor=1.3, stroke_capacity_m=7.5, tension_factor=1.4,
    )


def _solve_static_response(fn):
    # Constant tension, kL = 100: y'(0) = X/L + wL/(2T) - kC = 0.059 rad
    # (closed form in the docstring of digitalmodel/drilling_riser/riser_response.py).
    return fn(
        length_m=1000.0, top_offset_m=10.0, tension_n=1.0e6, ei_nm2=1.0e8,
        current_load_n_per_m=100.0, constant_tension=True,
    )


def _solve_static_response_base_spring(fn):
    # Varying tension 1.2e6 to 0.8e6 N, stress-joint spring 1e8 N.m/rad at the base.
    from digitalmodel.drilling_riser.riser_response import solve_static_response

    case = dict(length_m=1000.0, top_offset_m=10.0, tension_n=1.2e6, bottom_tension_n=0.8e6, ei_nm2=1.0e8)
    response, base_moment = fn(line_load_n_per_m=100.0, base_rotational_stiffness_nm_per_rad=1.0e8, **case)
    assert math.isclose(base_moment, 1.0e8 * response.angle_lower_rad, rel_tol=REL_TOL)
    pinned, pinned_moment = fn(line_load_n_per_m=100.0, base_rotational_stiffness_nm_per_rad=0.0, **case)
    reference = solve_static_response(current_load_n_per_m=100.0, **case)
    assert pinned_moment == 0.0
    assert math.isclose(pinned.angle_lower_rad, reference.angle_lower_rad, rel_tol=REL_TOL)
    return base_moment


def _hole_stress_concentration(fn):
    # Ellipse a/b = 2, load normal to the a-axis: Kt = 1 + 2a/b = 5 (Inglis 1913).
    return fn("ellipse", 20.0, 10.0, 90.0, 100.0)


def _nonstructural_seismic_force(fn):
    # Tool example: 100 kN flexible component at mid-height, ap 2.5, Rp 6, Ip 1.5, SDS 1.0 g.
    return fn(100.0, 1.0, 2.5, 6.0, 1.5, 5.0, 10.0)


def _equipment_pad_bearing_check(fn):
    # Tool example: 200 kN skid on a 4 m x 3 m, 72 kN pad on IBC class 4 sand; the bearing entry is pinned.
    return fn(
        200.0,
        (4.0, 3.0),
        soil_class=4,
        lateral_force_kn=40.0,
        lateral_load="seismic",
        sds=1.0,
        force_height_m=1.5,
        pad_weight_kn=72.0,
        anchor_spacing_m=2.0,
    )["bearing"]


def _weld_preheat(fn):
    # C-Mn steel, CET 0.302, d 30 mm, Q 1.5 kJ/mm, HD 5 ml/100 g (EN 1011-2 method B, CET).
    composition = {"C": 0.15, "Mn": 1.40, "Cr": 0.05, "Mo": 0.02, "V": 0.01, "Ni": 0.10, "Cu": 0.10, "Si": 0.30}
    return fn(composition, 30.0, 1.5, 5.0)


def _hull_resistance_holtrop(fn):
    # Holtrop and Mennen (1982) p. 170 numerical example at 25 kn; the 25 kn row is compared.
    return fn(
        length_waterline_m=205.0, beam_m=32.0, draft_m=10.0, draft_forward_m=10.0,
        displacement_volume_m3=37500.0, midship_coefficient=0.98, waterplane_coefficient=0.75,
        lcb_percent_lwl_forward=-0.75, stern_shape_cstern=10, bulb_transverse_area_m2=20.0,
        bulb_centre_height_m=4.0, transom_area_m2=16.0, appendage_areas_m2=[50.0],
        appendage_form_factors=[1.5], speeds_knots=[25.0],
    )["rows"][0]


def _hs_persistence(fn):
    # Issue #7835 golden case 1: Weibull k = 1.8, lam = 2.0 m, Hs limit 2.5 m.
    return fn(1.8, 2.0, 2.5, x=[0.5, 1.0, 1.5])


def _cooling_redundancy_screen(fn):
    # Issue #8044: 2-out-of-3 chillers, unit A = 990 / (990 + 10) = 0.99.
    return fn(
        1000.0,
        [
            {
                "name": "chillers",
                "unit_capacity_kw": 500.0,
                "configuration": {"n": 3, "k": 2},
                "mtbf_h": 990.0,
                "mttr_h": 10.0,
            }
        ],
        header="looped",
    )


def _fire_water_demand_screen(fn):
    path = {"length_ft": 250, "equivalent_length_ft": 60, "diameter_in": 4.026, "c_factor": 120, "elevation_ft": 20}
    return fn("ordinary_1", sprinkler_k=5.6, sprinkler_coverage_ft2=130, path=path)


def _critical_power_capacity_screen(fn):
    # Tool example: four 500 kW modules in N+1 at 0.95 ambient derating, 1350 kW load.
    return fn(1350.0, "N+1", [500.0] * 4, {"ambient": 0.95})


def _box_hydro_coefficients(fn):
    # Tool example, golden case 1: 6 x 4 x 0.5 m solid box; the heave added mass.
    result = fn(weight_air_te=6.0, weight_water_te=5.2, length_m=6.0, width_m=4.0,
                height_m=0.5, perforation_pct=0.0, xg_m=0.0, yg_m=0.0, zg_m=0.25)
    return result["added_mass"]["A"]


def _chilled_water_plant_screen(fn):
    # Issue #8043 tool example: 1 MW, 7 to 13 degC, 350 kW chillers N+1, f = 0.02 on a 200 m main.
    result = fn(
        it_load_kw=1000.0, supply_c=7.0, return_c=13.0, chiller_capacity_kw=350.0,
        redundancy="N+1", pump_capacity_m3_s=0.025, velocity_limit_m_s=2.0,
        candidate_bores_m=[0.15, 0.2, 0.25],
        main={"length_m": 200.0, "friction_factor": 0.02, "minor_loss_k": 10.0},
        fixed_head_m=15.0, pump_efficiency=0.75,
    )
    assert (result["chillers"]["required"], result["chillers"]["installed"]) == (3, 4)
    assert result["main"]["bore_m"] == 0.2
    assert math.isclose(result["pump_power"]["shaft_power_w"], 9063.457146974608, rel_tol=REL_TOL)
    return result

def _buried_pipe_cover_screen(fn):
    # Tool example (#7717 test case): 0.8 m sand and 1.0 m rock over a 0.5 m pipe.
    layers = [
        {"name": "sand backfill", "material": "sand", "thickness_m": 0.8, "submerged_unit_weight_n_per_m3": 9000},
        {"name": "rock cover", "material": "rock", "thickness_m": 1.0, "submerged_unit_weight_n_per_m3": 11000},
    ]
    return fn(
        pipe_outer_diameter_m=0.5,
        pipe_submerged_weight_n_per_m=1500,
        pipe_specific_gravity=2.2,
        trench_depth_m=2.0,
        trench_bottom_width_m=1.0,
        trench_side_slope_h_per_v=1.5,
        bedding_thickness_m=0.2,
        layers=layers,
        flotation_safety_factor=1.0,
        required_download_n_per_m=6000,
    )


def _tolerance_stackup_1d(fn):
    # Tool example: housing 30.5 +/- 0.2 less spacer 10 +/- 0.1 and shaft 20 +/- 0.2, RSS.
    chain = [
        {"name": "housing", "nominal": 30.5, "tol": 0.2},
        {"name": "spacer", "nominal": 10, "tol": 0.1, "direction": -1},
        {"name": "shaft", "nominal": 20, "tol": 0.2, "direction": -1},
    ]
    return fn(chain, method="rss", lower_spec=0, upper_spec=1)["rss"]


# Insert new entries below in alphabetical order by reference call name.


def _ahead_thrust_at_speed(fn):
    # Tool example: fixed pitch, 30 t bollard pull, 25 % speed.
    return fn(propeller="fixed_pitch", speed_fraction=0.25, bollard_pull_t=30.0)


def _arc_flash_incident_energy_lee(fn):
    # Issue #8056 tool example: Lee method, 34.5 kV, 20 kA, 0.1 s at 914.4 mm.
    result = fn(system_voltage_kv=34.5, bolted_fault_current_ka=20.0, clearing_time_s=0.1,
                working_distance_mm=914.4)
    assert math.isclose(result.arc_flash_boundary_mm, 5425.60056504308, rel_tol=REL_TOL)
    assert result.within_ieee_1584_voltage_range is False
    return result


# Issue #7322 tool example: soft clay at the branch edge z/D = 0.05/0.5 = 0.1.
_SEABED = dict(contact_diameter_m=0.5, su_mudline_kpa=1.0, su_gradient_kpa_per_m=1.5, a=6.0, b=0.25)


def _bearing_factor(fn):
    return fn(0.05 / 0.5, a=6.0, b=0.25)


def _bollard_pull_from_brake_power(fn):
    # Tool example: 1500 CV (1103.248125 kW) fixed-pitch tug; the ROM 3.1-99 range is pinned.
    return fn(brake_power_kw=1103.248125, propeller="fixed_pitch")["bollard_pull_t"]


def _cad_feature_feasibility_check(fn):
    # Tool example: 1.5 mm sheet-metal bracket; violation 1 is the 5 mm flange
    # against the minimum flange length of 4 x stock thickness.
    features = [
        {"type": "hole", "diameter": 1.0, "thickness": 1.5, "edge_distance": 4.0},
        {"type": "flange", "length": 5.0, "thickness": 1.5},
        {"type": "tab", "width": 4.0, "length": 12.0, "thickness": 1.5},
    ]
    violation = fn(features, "sheet_metal")["violations"][1]
    assert violation["rule"] == "flange_length_min"
    return violation



def _energy_tech_screen(fn):
    # Issue #8068 tool example: synthetic plant, 1000 USD/kW, CF 0.40, 7 % over 30 years.
    return fn("onshore wind (synthetic)", 0.4, 1000.0, 20.0, 2.0, 0.0, 0.07, 30)


def _equipment_support_load_screen(fn):
    # Tool example: 100 kN skid on two 4 m beams 1.5 m apart, SDS 1.0 g at grade; the governing entry is pinned.
    catalog = Path(__file__).resolve().parents[2] / "data" / "aisc_shapes.yaml"
    return fn(
        100.0, (2.0, 1.5), 4.0, 1.0, 1.0, 0.0, 0.0, ap=1.0, rp=2.5, cg_height_m=1.0, catalog_path=catalog,
    )["governing"]


def _generator_sizing_screen(fn):
    # Issue #8065 tool example: 1800 kW peak at 1500 m and 40 C, 1000 kW units, n+1.
    result = fn(
        [900, 1800, 1200], 400.0, 600.0, 0.8, 1500.0, 40.0, "n+1",
        unit_rating_kw=1000.0, unit_rating_kva=1250.0,
        altitude_derate_pct_per_100m=1.0, derate_above_altitude_m=1000.0,
        temp_derate_pct_per_c=0.5, derate_above_temp_c=25.0, xd_subtransient_pu=0.15,
    )
    assert (result["units_running"], result["units_total"]) == (3, 4)
    assert math.isclose(result["voltage_dip_pct"], 100.0 * 165.0 / 3915.0, rel_tol=REL_TOL)
    return result


def _microgrid_load_step_screen(fn):
    # Issue #8065 tool example: 100 MVA island, H 5 s, 5 % droop, Tg 0.5 s, 10 MW step, 20 MW reserve.
    result = fn(5.0, 5.0, 100.0, 10.0, 20.0, governor_time_constant_s=0.5)
    t_nadir = 2.0 * math.pi / (3.0 * math.sqrt(3.0))
    assert math.isclose(result["time_to_nadir_s"], t_nadir, rel_tol=REL_TOL)
    assert math.isclose(
        result["frequency_nadir_deviation_hz"], -0.02 * 0.25 * (1.0 + math.exp(-t_nadir)) * 60.0, rel_tol=REL_TOL
    )
    assert math.isclose(result["rocof_hz_per_s"], -0.6, rel_tol=REL_TOL)
    assert math.isclose(result["steady_state_deviation_hz"], -0.3, rel_tol=REL_TOL)
    assert (result["damping_ratio"], result["natural_frequency_rad_s"]) == pytest.approx((0.5, 2.0), rel=REL_TOL)
    assert result["load_shed_required_mw"] == 0.0
    return result


def _generation_capacity_reliability(fn):
    # Issue #8065 tool example: two 50 MW units at q = 0.02, constant 60 MW load, N+1.
    result = fn([50.0, 50.0], [0.02, 0.02], 60.0, n_plus_k=1)
    assert result["n_plus_k"]["passes"] is False
    assert math.isclose(result["n_plus_k"]["margin_mw"], -10.0, rel_tol=REL_TOL)
    assert math.isclose(result["expected_available_capacity_mw"], 98.0, rel_tol=REL_TOL)
    return result




# Issue #7322 tool example: soft clay at the branch edge z/D = 0.05/0.5 = 0.1.
_SEABED = dict(contact_diameter_m=0.5, su_mudline_kpa=1.0, su_gradient_kpa_per_m=1.5, a=6.0, b=0.25)


def _bearing_factor(fn):
    return fn(0.05 / 0.5, a=6.0, b=0.25)


def _spudcan_punch_through(fn):
    # Issue #7321 tool example: Hossain et al. (2019) Site 3, 35,600 kN preload.
    result = fn(
        diameter_m=12.1, area_m2=114.7, sand_thickness_m=4.9, interface_su_kpa=22.13,
        clay_gradient_kpa_m=0.93, sand_submerged_weight_kn_m3=9.4, clay_submerged_weight_kn_m3=7.3,
        relative_density=0.637, preload_kn=35600.0,
    )
    peak, interface = result["peak_load_kn"], result["interface_load_kn"]
    assert math.isclose(result["post_peak_drop_kn"], peak - interface, rel_tol=REL_TOL)
    assert math.isclose(result["preload_utilisation_of_peak"], 35600.0 / peak, rel_tol=REL_TOL)
    assert (result["preload_reaches_peak"], result["punch_through_flag"]) == (False, False)
    return result


def _ultimate_penetration_resistance_kn_per_m(fn):
    return fn(penetration_m=0.05, **_SEABED)


def _initial_penetration_curve(fn):
    curve = fn(penetrations_m=[0.05], k_max=200.0, **_SEABED)
    resistance = float(curve["resistance_kn_per_m"][0])
    assert math.isclose(float(curve["secant_stiffness_kpa"][0]), resistance / 0.05, rel_tol=REL_TOL)
    assert math.isclose(float(curve["secant_stiffness_kpa"][0]), 34.54382426169287, rel_tol=REL_TOL)
    return resistance


def _line_pressure_drop(fn):
    # Issue #7720 tool example: made-up 200 mm seawater line, 360 m3/h, 12 m rise.
    result = fn(
        flow_m3_h=360.0, inner_diameter_m=0.2, length_m=150.0, roughness_m=0.000045,
        density_kg_m3=1025.0, kinematic_viscosity_m2_s=1.05e-6, minor_loss_k=4.5,
        elevation_change_m=12.0, velocity_limit_m_s=3.5,
    )
    assert math.isclose(result["velocity_m_s"], 0.1 / (math.pi * 0.01), rel_tol=REL_TOL)
    assert math.isclose(result["total_head_m"], result["head_loss_m"] + 12.0, rel_tol=REL_TOL)
    assert result["velocity_check"]["status"] == "within"
    return result


def _ballast_list_trim(fn):
    # Issue #7720 tool example (aceengineer-website#808): made-up box barge, one full 200 m3 seawater tank.
    result = fn(
        hydrostatics={
            "displacement_t": 10250.0, "kg_m": 6.0, "tcg_m": 0.0, "km_t_m": 9.166666666666668,
            "lcf_m": 50.0, "mct_t_m_per_m": 16724.583333333332,
            "tonnes_per_m_immersion": 2050.0, "lbp_m": 100.0,
        },
        tanks=[{"name": "fwd stbd", "capacity_m3": 200.0, "density_t_m3": 1.025,
                "x_m": 80.0, "y_m": 5.0, "z_m": 2.0}],
        fill_fractions=[1.0],
    )
    (step,) = result["steps"]
    assert math.isclose(step["sinkage_m"], 205.0 / 2050.0, rel_tol=REL_TOL)
    assert math.isclose(step["kg_m"], (10250.0 * 6.0 + 205.0 * 2.0) / 10455.0, rel_tol=REL_TOL)
    assert math.isclose(step["tcg_m"], 205.0 * 5.0 / 10455.0, rel_tol=REL_TOL)
    assert math.isclose(step["gm_t_m"], 9.166666666666668 - 61910.0 / 10455.0, rel_tol=REL_TOL)
    assert step["free_surface_correction_m"] == 0.0
    assert math.isclose(step["trim_change_m"], -205.0 * 30.0 / 16724.583333333332, rel_tol=REL_TOL)
    return step


def _plane_stress_state(fn):
    # Issue aceengineer-website#649 check case 2: 80, 20 and 40 MPa give sigma_1 = 50 + sqrt(30^2 + 40^2) = 100 MPa.
    return fn(80.0, 20.0, 40.0)


def _power_path_availability(fn):
    # Tool example: three 600 kW units at q = 0.02 carrying 1000 kW, N+1.
    return fn([600.0, 600.0, 600.0], [0.02, 0.02, 0.02], 1000.0, n_plus_k=1)

def _energy_tech_screen(fn):
    # Issue #8068 tool example: synthetic plant, 1000 USD/kW, CF 0.40, 7 % over 30 years.
    return fn("onshore wind (synthetic)", 0.4, 1000.0, 20.0, 2.0, 0.0, 0.07, 30)


def _ppa_vs_grid_cost_screen(fn):
    # Issue #8068 tool example: 3-year contract, 50 USD/MWh at 2 %, four hours.
    result = fn(
        50.0, 3, 2.0, [10, 10, 10, 10], "synthetic region",
        carbon_free_shape_mwh=[0, 5, 10, 20], discount_rate=0.07,
        grid_price_per_mwh=55.0, emission_factor_t_per_mwh=0.4,
    )
    assert math.isclose(result["match_pct"], 62.5, rel_tol=REL_TOL)
    assert math.isclose(result["avoided_tco2e"], 10.0, rel_tol=REL_TOL)
    return result


def _rom31_beam_coefficients(fn):
    # Tool example: the same ship by ROM 3.1-99 Tables 4.1 to 4.3, deep water (C_CT 1.00), CG not given.
    return fn(
        wind_lateral_area_m2=2239.0, ship_length_overall_m=135.6, superstructure="centred", loading="full_load",
        current_transverse_factor=1.0, length_between_perpendiculars_m=124.36, beam_m=11.58, draft_m=4.389,
    )["current"]


def _run_lateral_pile_case(fn):
    # Tool example (digitalmodel#7317): 1 m pile, 30 m embedded, EI 2e6 kN m2, 100 kN at the mudline,
    # one Matlock (1970) soft-clay layer su 20 kPa, gamma' 6 kN/m3, eps50 0.02, J 0.5.
    result = fn(
        {
            "geometry": {"diameter_m": 1.0, "embedded_length_m": 30.0, "ei_kn_m2": 2.0e6},
            "soil": {
                "method": "matlock_1970_soft_clay",
                "layers": [
                    {"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 20.0, "effective_unit_weight_kn_m3": 6.0,
                     "eps50": 0.02, "j": 0.5}
                ],
            },
            "load_case": {"head_shear_kn": 100.0, "head_moment_kn_m": 0.0, "cyclic": False},
        }
    )
    assert math.isclose(result["head_displacement_m"], 0.005521512137519518, rel_tol=REL_TOL)
    assert abs(result["force_balance_kn"]) < 1e-3 and abs(result["moment_balance_kn_m"]) < 1e-3
    return result


def _suction_caisson_installation(fn):
    # Tool example and engine hand case: 5 m caisson, 0.025 m wall, 10 m penetration.
    return fn(5.0, 0.025, 10.0, 20.0, 30.0, 0.5, 7.5, 9.0, 6.0, 500.0)


def _tug_push_alongside(fn):
    # Tool example (digitalmodel#7718): 200 m ship, 20 m/s wind, 0.5 m/s current, tugs 60 m
    # forward and aft of midships, 50 tf bollard pull at 0.8 push. The forward position is pinned.
    return fn(
        ship_length_m=200.0, wind_speed_m_s=20.0, wind_lateral_area_m2=3000.0, wind_lateral_coefficient=0.9,
        wind_yaw_moment_coefficient=0.05, current_speed_m_s=0.5, current_lateral_area_m2=2000.0,
        current_lateral_coefficient=0.6, current_yaw_moment_coefficient=0.0, tug_forward_position_m=60.0,
        tug_aft_position_m=-60.0, tug_bollard_pull_tf=50.0, push_fraction_of_bollard_pull=0.8,
    )["positions"]["forward"]


def _ufc_beam_coefficients(fn):
    # Tool example: UFC 4-159-03 Figure 4-5 destroyer windage, Figure 4-11 FFG-7 hull in 15 m.
    return fn(
        wind_ship_type="typical", wind_yaw_row="others_midships_superstructure", current_hull="series_60",
        water_depth_m=15.0, superstructure_height_m=23.9, hull_height_m=6.43, superstructure_area_m2=1203.0,
        hull_area_m2=1036.1, longitudinal_area_m2=2239.0, waterline_length_m=124.36, beam_m=11.58,
        draft_m=4.389, midship_coefficient=0.78, displaced_volume_m3=3555.7,
    )["current"]


def _ultimate_penetration_resistance_kn_per_m(fn):
    return fn(penetration_m=0.05, **_SEABED)


def _unified_axial_capacity(fn):
    # Issue #7316 tool example: uniform sand, qc 10 MPa, s_v 10 kPa/m, closed-ended 1 m pile at 20 m.
    depths = list(range(23))
    result = fn(
        depths, [10000.0] * 23, [10.0 * z for z in depths],
        outer_diameter_m=1.0, inner_diameter_m=0.0, penetration_m=20.0,
    )
    assert (result.effective_area_ratio, result.plug_length_ratio) == (1.0, 0.0)
    # Lehane et al. (2020) Table 5: q_b0.1 = (0.12 + 0.38 Are) qp, Are = 1.
    assert math.isclose(result.base_kn, 0.5 * 10000.0 * math.pi / 4.0, rel_tol=REL_TOL)
    return result


def _icp05_axial_capacity(fn):
    # Issue #7316 tool example: uniform sand, qc 10 MPa, s_v 10 kPa/m, closed-ended 1 m pile at 20 m.
    depths = list(range(23))
    result = fn(
        depths, [10000.0] * 23, [10.0 * z for z in depths],
        outer_diameter_m=1.0, inner_diameter_m=0.0, penetration_m=20.0, delta_f_deg=29.0,
    )
    assert (result.qc_avg_kpa, result.equivalent_radius_m, result.plugged) == (10000.0, 0.5, None)
    # Gandina (2018) Table 2.2, closed-ended: max(1 - 0.5 log10(D / D_CPT), 0.3) = 0.3 at D = 1 m.
    assert 1.0 - 0.5 * math.log10(1.0 / 0.036) < 0.3
    assert math.isclose(result.base_kn, 0.3 * 10000.0 * math.pi / 4.0, rel_tol=REL_TOL)
    return result


def _package_thermal_resistance_stack(fn):
    # Issue #8060 tool example: 100 W die (0.5 mm, k 100) under a 0.05 mm TIM (k 5), 100 mm2, 0.5 K/W sink.
    result = fn(
        100.0,
        [
            {"name": "die", "thickness_mm": 0.5, "conductivity_w_mk": 100.0, "area_mm2": 100.0},
            {"name": "TIM", "thickness_mm": 0.05, "conductivity_w_mk": 5.0, "area_mm2": 100.0},
        ],
        {"rth_k_w": 0.5},
        25.0,
        105.0,
    )
    # R = t / (k A): 0.05 + 0.10 K/W junction to case.
    assert math.isclose(result["theta_jc_k_w"], 0.5e-3 / (100.0 * 100e-6) + 0.05e-3 / (5.0 * 100e-6),
                        rel_tol=REL_TOL)
    assert math.isclose(result["junction_temp_c"], 25.0 + 100.0 * 0.65, rel_tol=REL_TOL)
    assert math.isclose(result["margin_k"], 15.0, rel_tol=REL_TOL)
    return result


def _package_warpage_screen(fn):
    # Issue #8060 tool example: two equal 0.5 mm layers, 100 GPa, CTE 3 and 17 ppm/K, heated 200 K.
    result = fn([10.0, 10.0], [40.0, 30.0], [3.0, 17.0], [100.0, 100.0], [0.5, 0.5], 200.0)
    assert math.isclose(result["cte_mismatch_strain"], 14e-6 * 200.0, rel_tol=REL_TOL)
    radius = 1.0 / 4.2
    sagitta_um = (radius - math.sqrt(radius**2 - 0.025**2)) * 1e6
    assert math.isclose(result["warpage"]["substrate"]["warpage_um"], sagitta_um, rel_tol=REL_TOL)
    return result


def _fault_current_point_to_point(fn):
    # Issue #8056 tool example (IAEI Magazine, July/August 2018): 1500 kVA, 5.75 %Z, 480 V on 13200 V at 6740 A.
    result = fn(transformer_kva=1500.0, transformer_percent_z=5.75, secondary_volts_ll=480.0,
                primary_volts_ll=13200.0, primary_short_circuit_a=6740.0)
    fla = 1500e3 / (math.sqrt(3.0) * 480.0)
    assert math.isclose(result.full_load_current_a, fla, rel_tol=REL_TOL)
    assert math.isclose(result.fault_current_infinite_source_a, fla * 100.0 / 5.75, rel_tol=REL_TOL)
    assert result.x_over_r is None
    return result


def _stiff_over_soft_clay_screen(fn):
    # Issue #7713 tool example: 12 m spudcan, 3 m crust of 80 kPa over 15 kPa, 30000 kN preload.
    result = fn(diameter_m=12.0, crust_thickness_m=3.0, su_crust_kpa=80.0, su_soft_kpa=15.0,
                soft_bottom_m=24.0, crust_weight_kn_m3=7.0, soft_weight_kn_m3=6.0, preload_kn=30000.0)
    area_m2 = math.pi * 12.0**2 / 4.0
    # Cylindrical punching at the seabed: N su_soft + 3 su_crust t / D, N = 6.05 and 6.34.
    assert math.isclose(result["peak_load_kn"], (6.05 * 15.0 + 3.0 * 80.0 * 3.0 / 12.0) * area_m2,
                        rel_tol=REL_TOL)
    assert math.isclose(result["methods"]["punching_6.34"]["peak_load_kn"],
                        (6.34 * 15.0 + 60.0) * area_m2, rel_tol=REL_TOL)
    assert result["governing_method"] == "punching_6.05"
    assert result["punch_through_flag"] is True
    return result


def _zheng_2016_peak_screen(fn):
    # Issue #7713 tool example: Lee et al. (2022) Table 2 test T1 geometry, 36 kPa over 14 kPa, t / D = 1.
    result = fn(diameter_m=12.0, crust_thickness_m=12.0, su_crust_kpa=36.0, su_soft_kpa=14.0)
    assert math.isclose(result["peak_load_kn"], result["q_peak_kpa"] * math.pi * 12.0**2 / 4.0,
                        rel_tol=REL_TOL)
    assert result["normalised_inputs"] == {"strength_ratio": 14.0 / 36.0, "thickness_ratio": 1.0,
                                           "gradient_ratio": 0.0}
    return result


def _alpha_method_capacity(fn):
    # Issue #7316 tool example of pile_axial_capacity_clay: open-ended 1 m pile, wall 25 mm, 30 m in
    # Su 60 kPa clay with sigma_v' 150 kPa.
    result = fn(1.0, 30.0, 60.0, 150.0, wall_thickness_m=0.025)
    # API RP 2GEO Sec. 8.1.3: psi = 60 / 150 = 0.4 <= 1, alpha = 0.5 psi^-0.5; Nc = 9 on the gross tip.
    assert math.isclose(result.alpha, 0.5 * 0.4 ** -0.5, rel_tol=REL_TOL)
    assert math.isclose(result.end_bearing_kn, 9.0 * 60.0 * math.pi / 4.0, rel_tol=REL_TOL)
    assert result.tip_condition == "plugged"
    return result


def _mudmat_bearing_capacity(fn):
    # Issue #7319 tool example of mudmat_bearing_capacity: 4 m x 8 m mudmat 0.5 m deep in
    # undrained clay, su 10 kPa, gamma' 6 kN/m3, V 800 kN, H 100 kN, M 200 kN m about B.
    result = fn(4.0, 8.0, 0.5, "undrained", 6.0, 800.0, moment_knm=200.0,
                undrained_shear_strength_kpa=10.0, horizontal_load_kn=100.0)
    b_eff = 4.0 - 2.0 * 200.0 / 800.0
    area = b_eff * 8.0
    assert math.isclose(result.effective_width_m, b_eff, rel_tol=REL_TOL)
    assert math.isclose(result.effective_area_m2, area, rel_tol=REL_TOL)
    # Undrained sliding resistance su A'.
    assert math.isclose(result.sliding_capacity_kn, 10.0 * area, rel_tol=REL_TOL)
    sc, dc = 1.0 + 0.2 * b_eff / 8.0, 1.0 + 0.4 * 0.5 / b_eff
    ic = 0.5 + 0.5 * math.sqrt(1.0 - 100.0 / (area * 10.0))
    assert math.isclose(result.Nc, math.pi + 2.0, rel_tol=REL_TOL)
    assert math.isclose(result.shape_factors["sc"], sc, rel_tol=REL_TOL)
    assert math.isclose(result.depth_factors["dc"], dc, rel_tol=REL_TOL)
    assert math.isclose(result.inclination_factors["ic"], ic, rel_tol=REL_TOL)
    q_ult = 10.0 * (math.pi + 2.0) * sc * dc * ic + 6.0 * 0.5
    assert math.isclose(result.q_ult_kpa, q_ult, rel_tol=REL_TOL)
    return result


def _evaluate_case(fn):
    # Issue #7319 tool example of mudmat_vhm_capacity: 6 m x 10 m mudmat at the mudline on clay
    # with su 5 kPa rising 1.5 kPa/m; V 800 kN, H 120 kN, M 300 kN m about B and 200 kN m about L.
    from digitalmodel.geotechnical.mudmat_vhm import expand_cases

    case = expand_cases(
        widths_m=[6.0], lengths_m=[10.0], embedments_m=[0.0],
        soil_profiles=[{"name": "gradient", "condition": "undrained", "su_mudline_kpa": 5.0,
                        "su_gradient_kpa_per_m": 1.5}],
        load_cases=[{"name": "example", "vertical_kn": 800.0, "horizontal_kn": 120.0,
                     "moment_knm": 300.0, "moment_other_axis_knm": 200.0}],
    )[0]
    result = fn(case)
    assert math.isclose(result["eccentricity_ratio"], 300.0 / 800.0 / 6.0, rel_tol=REL_TOL)
    assert math.isclose(result["eccentricity_ratio_l"], 200.0 / 800.0 / 10.0, rel_tol=REL_TOL)
    # Sliding on the mudline su over B' L' = (6 - 0.75) x (10 - 0.5).
    area = (6.0 - 2.0 * 300.0 / 800.0) * (10.0 - 2.0 * 200.0 / 800.0)
    assert math.isclose(result["sliding_utilisation"], 120.0 / (5.0 * area), rel_tol=REL_TOL)
    assert result["governing"] == "bearing" and result["status"] == "pass"
    return result


def _mudmat_vhm_capacity(fn):
    # Issue #7319 hand case of mudmat_vhm_capacity: 5 m x 5 m mudmat at the mudline on uniform
    # clay, su 20 kPa, central V 1000 kN; q = su Nc sc with sc = 1 + 0.2 B/L.
    result = fn({"width_b_m": 5.0, "length_l_m": 5.0, "embedment_depth_m": 0.0},
                {"condition": "undrained", "submerged_unit_weight_kn_m3": 6.0,
                 "undrained_shear_strength_kpa": 20.0}, 1000.0, 0.0, 0.0)
    assert math.isclose(result.vertical_capacity_kn, 20.0 * (math.pi + 2.0) * 1.2 * 25.0,
                        rel_tol=REL_TOL)
    assert math.isclose(result.sliding_capacity_kn, 20.0 * 25.0, rel_tol=REL_TOL)
    return result


def _minimum_curvature_survey(fn):
    # aceengineer-website well_path tool example (#767): build, turn and hold.
    rows = [(0, 0, 0), (500, 0, 90), (800, 30, 90), (1100, 30, 120), (2000, 30, 120)]
    stations = [
        {"measured_depth_m": md, "inclination_deg": inc, "azimuth_deg": azi}
        for md, inc, azi in rows
    ]
    result = fn(stations, vertical_section_azimuth_deg=100.0)
    # By hand, USGS WRI 83-4275 Eqs. 1 to 5: the build is a 30 deg arc over 300 m.
    radius = 300.0 / (math.pi / 6.0)
    build = result["stations"][2]
    assert math.isclose(build["tvd"], 500.0 + radius * 0.5, rel_tol=REL_TOL)
    assert math.isclose(build["east"], radius * (1.0 - math.cos(math.pi / 6.0)), rel_tol=REL_TOL)
    assert math.isclose(result["max_dls"], 3.0, rel_tol=REL_TOL)
    assert result["max_dls_depth"] == 800.0
    # The turn at 30 deg inclination from azimuth 90 to 120 deg.
    c30 = math.cos(math.radians(30.0))
    dogleg = math.acos(c30**2 + 0.25 * c30)
    rf = 2.0 / dogleg * math.tan(dogleg / 2.0)
    assert math.isclose(result["stations"][3]["dls"], math.degrees(dogleg) / 10.0, rel_tol=REL_TOL)
    hand_tvd = 500.0 + radius * 0.5 + 150.0 * 2.0 * c30 * rf + 900.0 * c30
    assert math.isclose(result["total_tvd"], hand_tvd, rel_tol=REL_TOL)
    # Engine value from the website parity case (digitalmodel 07f575f8).
    assert math.isclose(result["horizontal_displacement"], 661.610885273695, rel_tol=REL_TOL)
    return result


def _mattress_restraint_spacing(fn):
    # aceengineer-website#684: line 400 N/m horizontal, 200 N/m lift, 500 N/m submerged,
    # friction 0.5; mattress 50 kN, friction 0.5; SF 1.5.
    case1 = fn(400.0, 200.0, 500.0, 0.5, 50.0, 0.0, 0.0, 0.5, 1.5)
    assert math.isclose(case1["unrestrained_line_load_n_per_m"], 250.0, rel_tol=REL_TOL)
    assert math.isclose(case1["mattress_restraint_kn"], 25.0, rel_tol=REL_TOL)
    assert math.isclose(case1["max_spacing_m"], 25000.0 / 375.0, rel_tol=REL_TOL)
    case2 = fn(400.0, 200.0, 500.0, 0.5, 50.0, 5.0, 10.0, 0.5, 1.5)
    assert math.isclose(case2["mattress_restraint_kn"], 15.0, rel_tol=REL_TOL)
    assert math.isclose(case2["max_spacing_m"], 40.0, rel_tol=REL_TOL)
    # Follow-up: lift 2500 N/m above the weight; the net uplift 2000 N/m loads the mattress.
    result = fn(400.0, 2500.0, 500.0, 0.5, 50.0, 0.0, 0.0, 0.5, 1.5, spacing_m=40.0)
    assert math.isclose(result["utilisation"], 2.56, rel_tol=REL_TOL)
    assert math.isclose(result["mattress_normal_force_kn"], -30.0, rel_tol=REL_TOL)
    assert math.isclose(result["uplift_spacing_limit_m"], 25.0, rel_tol=REL_TOL)
    return result


def _soft_string_torque_drag(fn):
    # aceengineer-website soft_string_torque_drag tool example (digitalmodel#9329):
    # build-and-hold well, 200 m of 730 N/m pipe at the bit below 2300 m of 284.7 N/m.
    section = {"od_m": 0.127, "tool_joint_od_m": 0.1683}
    result = fn(
        [(0.0, 0.0, 0.0), (500.0, 0.0, 0.0), (950.0, 45.0, 90.0), (2500.0, 45.0, 90.0)],
        [
            {"length_m": 200.0, "weight_in_air_n_per_m": 730.0, **section},
            {"length_m": 2300.0, "weight_in_air_n_per_m": 284.7, **section},
        ],
        mud_density_kg_m3=1200.0,
        friction_cased=0.2,
        friction_open=0.3,
        casing_shoe_md_m=1200.0,
        bit_weight_kn=100.0,
        bit_torque_knm=5.0,
    )
    # By hand: rotating off bottom carries no axial friction, so the hook load is the
    # buoyed weight times the TVD projection of each section.
    bf = 1.0 - 1200.0 / 7850.0
    radius = 450.0 / (math.pi / 4.0)
    tvd_950 = 500.0 + radius * math.sin(math.pi / 4.0)
    tvd_2300 = tvd_950 + 1350.0 * math.cos(math.pi / 4.0)
    tvd_2500 = tvd_950 + 1550.0 * math.cos(math.pi / 4.0)
    hand = bf * (284.7 * tvd_2300 + 730.0 * (tvd_2500 - tvd_2300)) / 1.0e3
    assert math.isclose(result["hook_load_rotate_off_bottom_kn"], hand, rel_tol=REL_TOL)
    assert math.isclose(result["hook_load_rotate_on_bottom_kn"], hand - 100.0, rel_tol=REL_TOL)
    assert math.isclose(result["buoyancy_factor"], bf, rel_tol=REL_TOL)
    # Engine values from the website parity case (digitalmodel d433f5e4).
    assert math.isclose(result["hook_load_pull_out_kn"], 695.1976170306398, rel_tol=REL_TOL)
    assert math.isclose(result["hook_load_run_in_kn"], 412.40034811057023, rel_tol=REL_TOL)
    assert math.isclose(result["surface_torque_off_bottom_knm"], 11.789638952889327, rel_tol=REL_TOL)
    assert math.isclose(result["surface_torque_on_bottom_knm"], 15.467813843892069, rel_tol=REL_TOL)
    assert result["element_count"] == 250
    return result


def _box_barge_wave_bending(fn):
    from digitalmodel.naval_architecture.box_barge_wave_bending import WeightStrip

    result = fn(
        [WeightStrip(100.0, 82.0)],
        breadth_m=20.0,
        depth_m=8.0,
        water_density_t_m3=1.025,
        wave_height_m=5.0,
        wave_length_m=100.0,
        case="hogging",
    )
    assert math.isclose(result.equilibrium["mean_draft_m"], 4.0, rel_tol=REL_TOL)
    assert math.isclose(result.equilibrium["min_draft_m"], 1.5, rel_tol=REL_TOL)
    assert math.isclose(result.equilibrium["max_draft_m"], 6.5, rel_tol=REL_TOL)
    assert result.x_max_hogging_m == 50.0
    return result


def _hull_girder_deflection(fn):
    # The tool's section: 0.4 m2 bottom and deck 4 m from the neutral axis, 0.16 m2
    # sides with 0.85 m4 own inertia: I = 2 x 0.4 x 16 + 0.85 = 13.65 m4.
    inertia = 2 * 0.4 * 4.0**2 + 0.85
    from digitalmodel.naval_architecture.box_barge_wave_bending import (
        WeightStrip,
        box_barge_wave_bending,
    )

    sagging = box_barge_wave_bending(
        [WeightStrip(100.0, 82.0)],
        breadth_m=20.0,
        depth_m=8.0,
        water_density_t_m3=1.025,
        wave_height_m=5.0,
        wave_length_m=100.0,
        case="sagging",
    )
    assert math.isclose(inertia, 13.65, rel_tol=REL_TOL)
    return fn(sagging, youngs_modulus_pa=200e9, second_moment_m4=inertia)


def fig_51_3_case():
    # Website parity case 1: Barrass and Derrett Fig. 51.3 holds, illustrative section.
    from digitalmodel.naval_architecture.hull_girder_screening import LoadStrip, SectionElement

    elements = [
        SectionElement("bottom", z_m=0.0, area_m2=0.1),
        SectionElement("deck", z_m=4.0, area_m2=0.1),
        SectionElement("sides", z_m=2.0, area_m2=0.06, i_self_m4=0.08),
    ]
    strips = [
        LoadStrip(8.0, 33.0, 38.0),
        LoadStrip(16.0, 45.0, 38.0),
        LoadStrip(24.0, 39.0, 38.0),
        LoadStrip(32.0, 35.0, 38.0),
    ]
    return elements, strips


def _check_barge_strength(fn):
    from digitalmodel.naval_architecture.barge_longitudinal_strength import BargeDimensions

    elements, strips = fig_51_3_case()
    result = fn(BargeDimensions(32.0, 12.0, 4.0, 1.0), elements, {"fig_51_3": strips})
    condition = result.conditions["fig_51_3"]
    assert result.governing_condition == "fig_51_3"
    # B / D = 12 / 4 = 3, not above the four of ABS 3-2-1/1.
    assert result.special_consideration is False
    assert math.isclose(condition.max_sagging_t_m, -1920.0 / 7.0, rel_tol=REL_TOL)
    assert math.isclose(condition.x_max_sagging_m, 96.0 / 7.0, rel_tol=REL_TOL)
    assert math.isclose(result.section.inertia_m4, 0.88, rel_tol=REL_TOL)
    return result.section


def _section_properties(fn):
    elements, _ = fig_51_3_case()
    result = fn(elements, depth_m=4.0)
    assert math.isclose(result["neutral_axis_m"], 2.0, rel_tol=REL_TOL)
    assert math.isclose(result["sm_deck_m3"], 0.44, rel_tol=REL_TOL)
    assert math.isclose(result["sm_keel_m3"], 0.44, rel_tol=REL_TOL)
    return result


def _still_water_from_strips(fn):
    _, strips = fig_51_3_case()
    result = fn(strips)
    assert math.isclose(result.max_shear_t, -40.0, rel_tol=REL_TOL)
    assert result.x_max_shear_m == 8.0
    assert math.isclose(result.displacement_t, 1216.0, rel_tol=REL_TOL)
    assert math.isclose(result.x_max_sagging_m, 96.0 / 7.0, rel_tol=REL_TOL)
    return result


def _bending_stress_mpa(fn):
    from digitalmodel.naval_architecture.hull_girder_screening import G_M_S2

    assert G_M_S2 == 9.81
    return fn(1920.0 / 7.0 * G_M_S2, 0.44)


def _utilization(fn):
    return fn(1920.0 / 7.0 * 9.81 / 440.0, 10.0)


def padeye_example_layers():
    from digitalmodel.lifting_lug.padeye_checks import PlateLayer

    # aceengineer-website #837 tool example: main plate R 180 x 40, two cheeks R 150 x 20 (mm).
    return [PlateLayer(180.0, 40.0, 1), PlateLayer(150.0, 20.0, 2)]


def _padeye_bearing_stress(fn):
    return fn(500000.0, 90.0, padeye_example_layers())


def _padeye_pullout_shear_area(fn):
    return fn(94.0, padeye_example_layers())


def _padeye_net_tension_area(fn):
    return fn(94.0, padeye_example_layers())


def _cheek_plate_load(fn):
    return fn(500000.0, 20.0, padeye_example_layers())

def _masp_screen(fn):
    # aceengineer-website #835 tool example (made up): ft, ppg, in, psi.
    return fn(
        WD=5000.0, TD=20000.0, D_shoe=15000.0, MW=14.0, FG=15.0, h_i=1000.0,
        D_h=12.25, D_p=5.0, rho_i=3.0, rho_sw=8.5, dMW_ob=0.5, dFG=0.0,
        f_hc=0.33, P_app=0.0, air_gap_ft=0.0,
    )


# portedFrom of aceengineer-website mcp-server/tools/wellbore-hydraulics.js
# (website #904, merged 2 Jan 2027; aceengineer-website#831). The tool names the
# class; its four results come from four methods, one row each.
HYDRAULICS_PORTED_FROM = "digitalmodel.well.drilling.hydraulics.WellboreHydraulics"
HYDRAULICS_EXAMPLE = dict(
    # aceengineer-website #831 tool example (made up): 5 in pipe in an 8.5 in hole,
    # 10 ppg, PV 20 cp, YP 15 lbf/100 ft2, vertical 10000 ft. The website parity
    # adapter passes pipe_id = OD / 2, which enters none of these results.
    pipe_od=5.0, pipe_id=2.5, hole_diameter=8.5, mud_weight=10.0, flow_rate=400.0,
    tvd=10000.0, plastic_viscosity=20.0, yield_point=15.0, measured_depth=10000.0,
)


def test_every_hydraulics_tool_method_has_a_row():
    paths = [e["path"] for e in ENTRIES if e["tool"] == "wellbore_hydraulics"]
    assert sorted(paths) == sorted(
        f"{HYDRAULICS_PORTED_FROM}.{m}"
        for m in ("annular_velocity", "pressure_drop_annulus", "ecd", "cuttings_transport_ratio")
    )


def test_hydraulics_rows_agree_with_the_hand_check():
    rows = {e["path"].rsplit(".", 1)[1]: e for e in ENTRIES if e["tool"] == "wellbore_hydraulics"}
    # AV = 24.51 q / (Dh^2 - Dp^2) = 24.51 x 400 / (72.25 - 25) ft/min.
    av = 24.51 * 400.0 / 47.25
    assert rows["annular_velocity"]["expected"] == pytest.approx(av, rel=1e-12)
    # dp = (PV AV / (59850 d^2) + YP / (200 d)) x MD, d = 8.5 - 5 = 3.5 in.
    dp = (20.0 * av / (59850.0 * 3.5**2) + 15.0 / (200.0 * 3.5)) * 10000.0
    assert rows["pressure_drop_annulus"]["expected"] == pytest.approx(dp, rel=1e-12)
    assert rows["pressure_drop_annulus"]["expected"] == pytest.approx(270.888, abs=5e-4)
    # ECD = MW + dp / (0.052 TVD).
    assert rows["ecd"]["expected"] == pytest.approx(10.0 + dp / (0.052 * 10000.0), rel=1e-12)
    assert rows["ecd"]["expected"] == pytest.approx(10.521, abs=5e-4)
    # At 150 gpm, AV / 120 ft/min is below the cap of 1.
    assert rows["cuttings_transport_ratio"]["expected"] == pytest.approx(
        24.51 * 150.0 / 47.25 / 120.0, rel=1e-12)


def cement_string():
    from digitalmodel.well.drilling.cementing import PrimaryCementing

    return PrimaryCementing(**CEMENT_EXAMPLE)


def _plan(fn):
    # aceengineer-website #834 tool example: cement top 8000 ft, 500 ft of spacer.
    return fn(cement_string(), target_top_of_cement_ft=8000.0, spacer_length_ft=500.0)


def _top_of_cement_ft(fn):
    # The same string with 139.7 bbl of slurry placed (website parity case 2).
    return fn(cement_string(), 139.7)


def hydraulics_section(**changes):
    from digitalmodel.well.drilling.hydraulics import WellboreHydraulics

    return WellboreHydraulics(**{**HYDRAULICS_EXAMPLE, **changes})


def _annular_velocity(fn):
    return fn(hydraulics_section())


def _pressure_drop_annulus(fn):
    return fn(hydraulics_section())


def _ecd(fn):
    # The tool passes the section's own annular loss (website parity adapter).
    section = hydraulics_section()
    return fn(section, section.pressure_drop_annulus())


def _cuttings_transport_ratio(fn):
    # Website parity case 3, the slow pump: 150 gpm, so the ratio is below its cap of 1.
    return fn(hydraulics_section(flow_rate=150.0))


WIND_ASSIST_EXAMPLE = dict(
    # aceengineer-website #901 tool example (made-up table): two rotors of 250 m2 in a
    # 10 m/s apparent beam wind, side force 15 m above the heel reference.
    rig_type="rotor_sail", area_m2=250.0, count=2, heel_lever_m=15.0,
    table=[
        {"setting": 1.0, "cl": 2.0, "cd": 0.5},
        {"setting": 2.0, "cl": 8.0, "cd": 2.0},
        {"setting": 3.0, "cl": 7.0, "cd": 6.0},
    ],
    table_source="hand-calculation table (made up)", table_locator="tool example",
    ship_speed_mps=0.0, wind_reference="apparent", wind_speed_mps=10.0, wind_angle_deg=90.0,
)


def _thrust_and_heel_screen(fn):
    # The row with the most thrust; the nested result is checked field by field below.
    return fn(**WIND_ASSIST_EXAMPLE)["best_thrust"]


def _damaged_ship_roll(fn):
    # Tool example of aceengineer-website damaged_ship_roll_screen (GM-only branch).
    floodwater = resolve("digitalmodel.naval_architecture.damaged_ship_roll.Floodwater")
    return fn(
        displacement_t=12000.0, damping=0.1, wave_height_m=1.0, wave_period_s=16.0,
        heading_deg=90.0, speed_m_s=0.0,
        floodwater=floodwater(
            length_m=20.0, breadth_m=10.0, depth_m=2.0, permeability=0.95,
            density_kg_m3=1025.0, slosh_damping_ratio=0.1,
        ),
        effective_radius_m=9.5, damaged_gm_m=3.2, linear_limit_deg=8.0, limit_angle_deg=12.0,
    )


CALLS = {
    name[1:]: call
    for name, call in list(globals().items())
    if name.startswith("_") and not name.startswith("__") and inspect.isfunction(call)
}


def _id(entry):
    # ``call`` names the reference call when two ported functions share a last name.
    return entry.get("call", entry["path"].rsplit(".", 1)[1])


def _output(result, output):
    if output == "return":
        value = result
    elif isinstance(result, dict):
        value = result[output]
    else:
        value = getattr(result, output)
    return float(getattr(value, "value", value))


# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------


@pytest.mark.contracts
def test_table_and_calls_cover_the_same_functions():
    names = [_id(e) for e in ENTRIES]
    assert len(names) == len(set(names)), "duplicate function names in the table"
    assert set(names) == set(CALLS), "every table entry needs exactly one reference call"


@pytest.mark.contracts
@pytest.mark.parametrize("entry", ENTRIES, ids=_id)
def test_parameter_names_are_unchanged(entry):
    fn = resolve(entry["path"])
    assert list(inspect.signature(fn).parameters) == entry["parameters"], (
        f"{entry['path']} changed its parameters; the MCP tool {entry['tool']} "
        f"({entry['tool_file']} on aceengineer.com) ports it. Update the website and "
        f"tests/contracts/mcp_ported_functions.yaml together."
    )


@pytest.mark.contracts
@pytest.mark.parametrize("entry", ENTRIES, ids=_id)
def test_reference_value_is_unchanged(entry):
    fn = resolve(entry["path"])
    got = _output(CALLS[_id(entry)](fn), entry["output"])
    assert math.isclose(got, entry["expected"], rel_tol=REL_TOL, abs_tol=0.0), (
        f"{entry['path']} returned {entry['output']} = {got!r}, pinned {entry['expected']!r} "
        f"({entry['source']}). The MCP tool {entry['tool']} ports it."
    )


# Source readings and clause attributions that no official source has yet
# confirmed. Each must say so in its source note (the after-merge read of #8508).
ASSUMED_ATTRIBUTIONS = {
    "digitalmodel.geotechnical.suction_caisson_installation.suction_caisson_installation": [
        "DNV-RP-E303 (2005) Eqs. (A-1) and (A-2) (assumed; clauses not independently confirmed)",
    ],
    "digitalmodel.structural.equipment_support.equipment_support_load_screen": [
        "ASCE 7-16 Eq. 13.3-3, assumed pending confirmation",
        "per beam, by 12.4.2.3 (5) (assumed pending confirmation)",
    ],
    "digitalmodel.tug.rom31_speed_thrust.ahead_thrust_at_speed": [
        "99.7 % at zero speed and 92.1 % at 25 % speed (readings assumed pending confirmation)",
    ],
    "digitalmodel.tug.rom31_bollard_pull.bollard_pull_from_brake_power": [
        "500-2000 CV band, K_PF mid 10.5 (band and midpoint assumed pending confirmation)",
    ],
    "digitalmodel.tug.rom31_beam_coefficients.beam_coefficients": [
        "C_CT 1.00 in deep water (ROM 3.1-99 Table 4.2, p. 133-135; reading assumed pending confirmation)",
    ],
}


@pytest.mark.contracts
@pytest.mark.parametrize("path", sorted(ASSUMED_ATTRIBUTIONS))
def test_unconfirmed_source_readings_are_marked_assumed(path):
    sources = [e["source"] for e in ENTRIES if e["path"] == path]
    assert len(sources) == 1, f"{path} must appear once in the table"
    missing = [m for m in ASSUMED_ATTRIBUTIONS[path] if m not in sources[0]]
    assert missing == [], f"{path} source note lacks the assumed marking: {missing}"


# After-merge read of #8394: the pad row's clause locator and its lateral input.
PAD_PATH = "digitalmodel.structural.equipment_support.equipment_pad_bearing_check"
SEISMIC_PATH = "digitalmodel.structural.equipment_support.nonstructural_seismic_force"


def _pad_source():
    sources = [e["source"] for e in ENTRIES if e["path"] == PAD_PATH]
    assert len(sources) == 1, f"{PAD_PATH} must appear once in the table"
    return sources[0]


@pytest.mark.contracts
def test_pad_row_cites_the_asce_7_16_asd_seismic_combination():
    # ASCE 7-16 moved the ASD seismic combinations to 2.4.5; (1.0 + 0.14 SDS) D
    # + 0.7 Eh is combination 8 there (WoodWorks cantilever diaphragm example, p. 15).
    source = _pad_source()
    assert "12.4.2.3" not in source
    assert "ASCE 7-16 2.4.5 combination 8" in source


@pytest.mark.contracts
def test_pad_row_lateral_input_below_the_chapter_13_minimum_is_marked_synthetic():
    pad = resolve(PAD_PATH)
    seen = {}

    def spy(*args, **kwargs):
        seen.update(kwargs)
        return pad(*args, **kwargs)

    CALLS["equipment_pad_bearing_check"](spy)
    # Eq. 13.3-3 minimum for the example's 200 kN skid at SDS 1.0 g, Ip 1.0:
    # 0.3 x 1.0 x 1.0 x 200 = 60 kN (Eq. 13.3-1 gives 0.4 x 1 x 1 x 200 / 2.5 = 32 kN).
    fp_min = resolve(SEISMIC_PATH)(200.0, seen["sds"], 1.0, 2.5, 1.0, 0.0, 10.0)
    assert fp_min["fp_kn"] == pytest.approx(60.0, rel=REL_TOL)
    assert fp_min["governing"] == "Eq. 13.3-3 (lower bound)"
    assert seen["lateral_force_kn"] < fp_min["fp_kn"]
    source = _pad_source()
    assert "Fp 40" not in source, "a lateral input below Eq. 13.3-3 is not a calculated Fp"
    assert "assumed synthetic lateral input of 40 kN" in source
    assert "below the ASCE 7-16 Eq. 13.3-3 minimum of 60 kN" in source


@pytest.mark.contracts
def test_pad_example_at_the_chapter_13_minimum_fails_sliding():
    # Same example with Fp = 60 kN: M = 0.7 x 60 x 1.5 = 63 kN m,
    # q_max = 310.08 / 12 + 6 x 63 / (3 x 16) = 25.84 + 7.875 = 33.715 kPa;
    # sliding 0.25 x (0.6 - 0.14) x 272 / (0.7 x 60) = 31.28 / 42 = 0.744762 < 1.
    result = resolve(PAD_PATH)(
        200.0, (4.0, 3.0), soil_class=4, lateral_force_kn=60.0, lateral_load="seismic",
        sds=1.0, force_height_m=1.5, pad_weight_kn=72.0, anchor_spacing_m=2.0,
    )
    assert result["bearing"]["q_max_kpa"] == pytest.approx(33.715, rel=REL_TOL)
    assert result["sliding"]["ratio"] == pytest.approx(31.28 / 42.0, rel=REL_TOL)
    assert result["passes"] is False


# portedFrom of aceengineer-website mcp-server/tools/damaged-ship-roll-screen.js
# (website main after aceengineer-website#963, 1 Jan 2027).
DAMAGED_ROLL_PORTED_FROM = [
    "digitalmodel.naval_architecture.damaged_ship_roll.damaged_ship_roll",
]


@pytest.mark.contracts
def test_every_damaged_roll_tool_ported_function_has_a_row():
    paths = {e["path"] for e in ENTRIES if e["tool"] == "damaged_ship_roll_screen"}
    assert sorted(set(DAMAGED_ROLL_PORTED_FROM) - paths) == []


@pytest.mark.contracts
def test_damaged_roll_example_natural_period_agrees_with_the_closed_form():
    # Tool example: GM 3.2 m, roll radius 9.5 m, g = 9.81 m/s2 (issue #9478).
    # T = 2 pi k / sqrt(g GM) = 2 pi x 9.5 / sqrt(31.392) = 10.6535 s.
    fn = resolve(DAMAGED_ROLL_PORTED_FROM[0])
    result = CALLS["damaged_ship_roll"](fn)
    assert result.natural_period_s == pytest.approx(
        2.0 * math.pi * 9.5 / math.sqrt(9.81 * 3.2), rel=REL_TOL
    )
    assert result.linear_valid is True
