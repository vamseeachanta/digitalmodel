"""Input sweep #5364, structural group (PRO-60): NaN and meaningless negatives are refused.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.structural import buckling_parametric, load_balance, spectral_fatigue
from digitalmodel.structural.analysis import wall_thickness_phases
from digitalmodel.structural.fatigue.analysis import quick_frequency_domain_analysis
from digitalmodel.structural.fatigue.skill import FatigueAssessmentInput, fatigue_assessment
from digitalmodel.structural.flange_analysis.factors import hub_factors
from digitalmodel.structural.jacket_topside import hydrostatic_checks as hc
from digitalmodel.structural.offshore_container import dnv_2_7_1 as box
from digitalmodel.structural.parachute import chute_assessment as chute
from digitalmodel.structural.parachute import member_check as mc
from digitalmodel.structural.parachute.frame_geometry_3d import build_gt1r_frame_3d
from digitalmodel.structural.parachute.parachute_drag import calculate_drag_force
from digitalmodel.structural.parachute.stroud_sizing import recommend_stroud_chute
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201 import dnv_os_f201_lrfd_wsd as f201
from digitalmodel.structural.pipe_cross_section.visualization import create_circle_points
from digitalmodel.structural.stress.stress_strain import fit_stress_strain_data
from digitalmodel.structural.structural_analysis.abs_panel_buckling import plate_buckling
from digitalmodel.structural.structural_analysis.connection_scf import junction_hotspot_stress
from digitalmodel.structural.structural_analysis.corrugated_bulkhead import (
    CorrugatedBulkheadGeometry,
)
from digitalmodel.structural.structural_analysis.girder_web_frame import (
    web_shear_buckling_coefficient,
)
from digitalmodel.structural.structural_analysis.models import STEEL_AH36, PlateGeometry
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry,
    StiffenerGeometry,
)

NAN = math.nan
LIFT = 0.5 * math.hypot(6.0, 2.5)
F = np.linspace(0.01, 10, 100)
PSD = 500 * np.exp(-F) + 100.0
INPUT = dict(stress_ranges=[100.0, 60.0, 40.0], cycle_counts=[1000.0, 10000.0, 100000.0],
             sn_curve_name="D", design_code="DNV", output_formats=["summary"])

CASES = {
    "compute_hydrostatic_pressure": (wall_thickness_phases.compute_hydrostatic_pressure,
                                     dict(water_depth=100.0, rho=1025.0, g=9.81),
                                     [dict(rho=-1025.0), dict(g=-9.81), dict(rho=NAN)]),
    "slenderness_beta": (buckling_parametric.slenderness_beta,
                         dict(width=800.0, thickness=12.0, fy=355.0, E=206000.0),
                         [dict(width=-800.0), dict(thickness=-12.0), dict(thickness=NAN)]),
    "quick_frequency_domain_analysis": (quick_frequency_domain_analysis,
                                        dict(stress_psd=PSD, frequency=F, duration=3600.0),
                                        [dict(duration=-3600.0), dict(duration=NAN)]),
    "fatigue_assessment": (lambda **k: fatigue_assessment(FatigueAssessmentInput(**k)), INPUT,
                           [dict(stress_ranges=[-100.0, 60.0, 40.0]), dict(cycle_counts=[NAN, 1.0, 1.0])]),
    "hub_factors": (hub_factors, dict(g0=0.125, g1=0.5, h=1.125, h0=(18.25 * 0.125) ** 0.5),
                    [dict(g0=-0.125), dict(g1=-0.5), dict(h=NAN), dict(h0=-1.5)]),
    "critical_hoop_stress": (hc.critical_hoop_stress, dict(Fhe=20.0, Fy=50.0),
                             [dict(Fhe=-20.0), dict(Fhe=NAN), dict(Fy=-50.0)]),
    "geometric_parameter_m": (hc.geometric_parameter_m, dict(D=48.0, t=1.0, L=600.0), [dict(L=-600.0)]),
    "hoop_buckling_coefficient": (hc.hoop_buckling_coefficient, dict(M=50.0, dt=48.0),
                                  [dict(M=-50.0), dict(dt=NAN)]),
    "lrfd_1993_hoop_buckling_coefficient": (hc.lrfd_1993_hoop_buckling_coefficient, dict(M=50.0, dt=48.0),
                                            [dict(M=-50.0), dict(dt=-48.0)]),
    "hoop_buckling_uc": (hc.hoop_buckling_uc,
                         dict(D=48.0, t=1.0, Fy=50.0, E=29000.0, pressure=0.05, unstiffened_length=600.0),
                         [dict(pressure=-0.05)]),
    "hoop_stress": (hc.hoop_stress, dict(p=0.1, D=48.0, t=1.0), [dict(p=-0.1), dict(D=-48.0), dict(t=-1.0)]),
    "local_buckling_stresses": (hc.local_buckling_stresses, dict(D=48.0, t=1.0, Fy=50.0, E=29000.0),
                                [dict(D=-48.0), dict(t=-1.0), dict(Fy=-50.0), dict(E=-29000.0)]),
    "tension_pressure_uc": (hc.tension_pressure_uc, dict(fa=10.0, fb=5.0, fh=8.0, Fy=50.0, Fhc=20.0),
                            [dict(fh=-8.0), dict(Fy=-50.0), dict(Fhc=-20.0), dict(fa=NAN)]),
    "within_print_precision": (load_balance.within_print_precision,
                               dict(value=1.23456, printed=1.2346, significant=5), [dict(significant=-5)]),
    "allowable_stress": (box.allowable_stress, dict(fy=355.0, factors=box.DesignFactors()),
                         [dict(fy=-355.0)]),
    "DesignFactors": (box.DesignFactors, {},
                      [dict(padeye_load_factor=-3.0), dict(padeye_load_factor=NAN),
                       dict(usage_factor=-0.85), dict(default_sling_angle_to_vertical_deg=NAN),
                       dict(structure_load_factor=-2.5), dict(single_padeye_load_factor=-5.0)]),
    "sling_angle_to_vertical": (box.sling_angle_to_vertical, dict(length=6.0, width=2.5, lift_height=LIFT),
                                [dict(length=-6.0), dict(width=-2.5), dict(lift_height=-LIFT)]),
    "utilization": (box.utilization,
                    dict(length=6.0, width=2.5, lift_height=LIFT, rating_kg=25_000.0,
                         section=box.SHS.from_mm(250, 12)),
                    [dict(rating_kg=-25_000.0), dict(fy=-355e6), dict(n_padeyes=-4), dict(n_padeyes=NAN),
                     dict(padeye_area_m2=-1e-3), dict(padeye_area_m2=NAN)]),
    "SHS": (box.SHS, dict(b=0.25, t=0.012), [dict(b=-0.25), dict(t=-0.012), dict(t=NAN)]),
    "assess_all_load_cases": (chute.assess_all_load_cases,
                              dict(vehicle_weight_lbs=3600.0, single_chute_diameter_ft=12.0, cd_single=1.4,
                                   cx=1.5, rho=0.0023769),
                              [dict(single_chute_diameter_ft=-12.0), dict(single_chute_diameter_ft=NAN),
                               dict(rho=-0.0023769), dict(mu=-0.9), dict(vehicle_weight_lbs=-3600.0)]),
    "calculate_aero_lift": (chute.calculate_aero_lift,
                            dict(speed_mph=200.0, cl=0.3, frontal_area_ft2=22.0, rho=0.0023769),
                            [dict(frontal_area_ft2=-22.0), dict(rho=-0.0023769), dict(speed_mph=-200.0)]),
    "calculate_dual_chute_drag": (chute.calculate_dual_chute_drag,
                                  dict(speed_mph=250.0, chute1_diameter_ft=10.0, chute2_diameter_ft=10.0,
                                       cd1=1.4, cd2=1.4, cx=1.5, rho=0.0023769),
                                  [dict(chute1_diameter_ft=-10.0), dict(chute2_diameter_ft=NAN),
                                   dict(cd1=-1.4), dict(cx=-1.5)]),
    "calculate_tire_traction": (chute.calculate_tire_traction,
                                dict(vehicle_weight_lbs=3600.0, aero_lift_lbs=100.0, downforce_lbs=0.0, mu=0.9),
                                [dict(vehicle_weight_lbs=-3600.0), dict(mu=-0.9), dict(downforce_lbs=-100.0)]),
    "build_gt1r_frame_3d": (build_gt1r_frame_3d, {}, [dict(bend_clr=-5.25), dict(bend_clr=NAN)]),
    "bolt_shear_check": (mc.bolt_shear_check,
                         dict(shear_force=1000.0, bolt_diameter=0.5, n_bolts=4, fv_allowable=30_000.0),
                         [dict(bolt_diameter=-0.5), dict(n_bolts=-4), dict(fv_allowable=-30_000.0)]),
    "pin_shear_check": (mc.pin_shear_check,
                        dict(shear_force=1000.0, pin_diameter=0.5, n_shear_planes=2, fv_allowable=30_000.0),
                        [dict(pin_diameter=-0.5), dict(n_shear_planes=-2), dict(fv_allowable=-30_000.0)]),
    "tube_stress": (mc.tube_stress, dict(axial=1000.0, shear=100.0, moment=500.0, A=2.0, I=1.0, od=2.0),
                    [dict(A=-2.0), dict(A=NAN), dict(I=-1.0), dict(od=-2.0)]),
    "weld_throat_check": (mc.weld_throat_check,
                          dict(force=1000.0, weld_length=10.0, throat=0.1, fw_allowable=21_000.0),
                          [dict(weld_length=-10.0), dict(throat=-0.1), dict(fw_allowable=-21_000.0)]),
    "calculate_drag_force": (calculate_drag_force,
                             dict(speed_mph=200.0, chute_diameter_ft=12.0, cd=1.4, cx=1.5, rho=0.0023769),
                             [dict(chute_diameter_ft=-12.0), dict(chute_diameter_ft=NAN), dict(cd=-1.4),
                              dict(cx=-1.5), dict(rho=-0.0023769)]),
    "recommend_stroud_chute": (recommend_stroud_chute, dict(vehicle_weight_lbs=3600.0, speed_mph=200.0),
                               [dict(vehicle_weight_lbs=-3600.0), dict(speed_mph=-200.0)]),
    "factored_load_effect": (f201.factored_load_effect,
                             dict(functional=100.0, environmental=50.0, accidental=0.0, gamma_f=1.1,
                                  gamma_e=1.3, gamma_a=0.0),
                             [dict(gamma_f=-1.1), dict(gamma_e=-1.3), dict(gamma_a=-1.0)]),
    "flow_stress_coefficient": (f201.flow_stress_coefficient,
                                dict(diameter=0.3, t2=0.02, f_y=450.0, f_u=535.0, p_internal=30.0,
                                     p_external=10.0, bursting_resistance_value=60.0),
                                [dict(diameter=NAN), dict(t2=-0.02), dict(f_y=-450.0), dict(f_u=-535.0),
                                 dict(p_internal=NAN), dict(bursting_resistance_value=-60.0)]),
    "plastic_axial_resistance": (f201.plastic_axial_resistance,
                                 dict(diameter=0.3, t2=0.02, f_y=450.0, alpha_c=1.05),
                                 [dict(diameter=-0.3), dict(t2=-0.02), dict(f_y=-450.0), dict(alpha_c=-1.05)]),
    "plastic_moment_resistance": (f201.plastic_moment_resistance,
                                  dict(diameter=0.3, t2=0.02, f_y=450.0, alpha_c=1.05),
                                  [dict(diameter=-0.3), dict(t2=-0.02), dict(f_y=-450.0), dict(alpha_c=-1.05)]),
    "tensile_strength": (f201.tensile_strength, dict(smts=535.0, f_u_temp_derating=0.0, alpha_u=0.96),
                         [dict(smts=-535.0), dict(f_u_temp_derating=-10.0), dict(alpha_u=-0.96)]),
    "yield_strength": (f201.yield_strength, dict(smys=450.0, f_y_temp_derating=0.0, alpha_u=0.96),
                       [dict(smys=-450.0), dict(f_y_temp_derating=-10.0), dict(alpha_u=-0.96)]),
    "create_circle_points": (create_circle_points, dict(radius=1.0, center=(0.0, 0.0)), [dict(radius=-1.0)]),
    "bandwidth_parameter": (spectral_fatigue.bandwidth_parameter, dict(m0=1.0, m2=2.0, m4=5.0),
                            [dict(m0=-1.0), dict(m2=-2.0), dict(m4=-5.0)]),
    "narrow_band_damage": (spectral_fatigue.narrow_band_damage,
                           dict(m0=2500.0, tz_seconds=8.0, duration_seconds=3.15e7, sn_log_a=12.164, sn_m=3.0),
                           [dict(m0=-2500.0), dict(tz_seconds=-8.0), dict(duration_seconds=-3.15e7),
                            dict(sn_m=-3.0)]),
    "spectral_moment": (spectral_fatigue.spectral_moment,
                        dict(freqs=[0.1, 0.2, 0.3], spectrum=[1.0, 2.0, 1.0], n=2),
                        [dict(freqs=[0.1, -0.2, 0.3]), dict(spectrum=[1.0, -2.0, 1.0]), dict(n=-2)]),
    "fit_stress_strain_data": (fit_stress_strain_data,
                               dict(strains=[0.0, 0.001, 0.002, 0.005, 0.01],
                                    stresses=[0.0, 200.0, 300.0, 350.0, 380.0]),
                               [dict(stresses=[0.0, NAN, 300.0, 350.0, 380.0])]),
    "junction_hotspot_stress": (junction_hotspot_stress,
                                dict(plate_thickness_mm=20.0, stress_at_04t_mpa=120.0, stress_at_10t_mpa=100.0),
                                [dict(plate_thickness_mm=-20.0), dict(plate_thickness_mm=NAN)]),
    "web_shear_buckling_coefficient": (web_shear_buckling_coefficient, dict(depth_mm=1000.0, length_mm=2000.0),
                                       [dict(depth_mm=-1000.0), dict(length_mm=-2000.0)]),
    # Shared models: every structural_analysis buckling check builds on them.
    "MaterialProperties": (lambda **k: replace(STEEL_AH36, **k), {},
                           [dict(density=-7850.0), dict(density=NAN), dict(ultimate_strength=-490.0),
                            dict(ultimate_strength=NAN), dict(poissons_ratio=NAN), dict(youngs_modulus=-206000.0),
                            dict(yield_strength=-355.0)]),
    "PlateGeometry": (PlateGeometry, dict(length=2400.0, width=800.0, thickness=12.0),
                      [dict(length=NAN), dict(width=-800.0), dict(thickness=-12.0)]),
    "StiffenerGeometry": (StiffenerGeometry,
                          dict(web_height=250.0, web_thickness=10.0, flange_width=90.0, flange_thickness=12.0,
                               spacing=800.0),
                          [dict(web_height=NAN), dict(spacing=-800.0), dict(flange_width=-90.0),
                           dict(flange_thickness=NAN)]),
    "StiffenedPanelGeometry": (
        StiffenedPanelGeometry,
        dict(plate_length=2400.0, plate_thickness=12.0,
             stiffener=StiffenerGeometry(250.0, 10.0, 90.0, 12.0, 800.0)),
        [dict(plate_length=NAN), dict(plate_length=-2400.0), dict(plate_thickness=-12.0),
         dict(torsional_restraint_spacing=-800.0)]),
    "CorrugatedBulkheadGeometry": (
        CorrugatedBulkheadGeometry,
        dict(flange_width_mm=300.0, web_width_mm=200.0, thickness_mm=10.0, corrugation_angle_deg=30.0,
             span_mm=3000.0),
        [dict(web_width_mm=NAN), dict(thickness_mm=NAN), dict(web_thickness_mm=NAN)]),
    "plate_buckling": (lambda **k: plate_buckling(PlateGeometry(2400.0, 800.0, 12.0), replace(STEEL_AH36, **k)),
                       {}, [dict(density=NAN), dict(ultimate_strength=-490.0)]),
}


@pytest.mark.parametrize("name", sorted(CASES))
def test_valid_call_runs(name):
    function, kwargs, _ = CASES[name]
    function(**kwargs)


@pytest.mark.parametrize("name, bad", [(n, b) for n in sorted(CASES) for b in CASES[n][2]],
                         ids=lambda v: v if isinstance(v, str) else ",".join(f"{k}={x}" for k, x in v.items())[:40])
def test_bad_input_is_refused(name, bad):
    function, kwargs, _ = CASES[name]
    with pytest.raises(ValueError):
        function(**dict(kwargs, **bad))
