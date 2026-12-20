"""Input sweep #5364 (PRO-70): geotechnical, field_development, tug, cad and motion_forecast.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math

import numpy as np
import pytest

from digitalmodel.cad.generators import families as cad
from digitalmodel.field_development.concept_selection import concept_selection
from digitalmodel.field_development.rig_capability import resolve_rig
from digitalmodel.field_development.schematics.elements.seabed import compute_water_column_height
from digitalmodel.field_development.screening import voltage_drop_three_phase_v
from digitalmodel.geotechnical import liquefaction, mudmat, pile_capacity, piles
from digitalmodel.geotechnical.lateral_soil_response import linear_property_at_depth
from digitalmodel.motion_forecast import reconstruct, wave_forecast, wave_source
from digitalmodel.tug import bollard_pull, emissions, stability_girting as girting, towline

NAN = math.nan
OMEGA = np.linspace(0.2, 2.0, 10)
GZ = [(0, 0.0), (10, 0.18), (20, 0.35), (30, 0.44), (40, 0.43), (50, 0.30), (60, 0.09), (65, -0.03)]
MUDMAT = dict(width_b_m=6.0, length_l_m=10.0, embedment_depth_m=0.0, condition="undrained",
              submerged_unit_weight_kn_m3=8.0, vertical_load_kn=1200.0, undrained_shear_strength_kpa=20.0)

CASES = {
    "clamp_segment_volume": (cad.clamp_segment_volume,
                             dict(inner_d=100.0, outer_d=140.0, length=50.0, lug_width=30.0, lug_thickness=10.0),
                             [dict(outer_d=-140.0), dict(length=-50.0), dict(lug_width=NAN), dict(lug_thickness=-10.0)]),
    "hex_bolt_volume": (cad.hex_bolt_volume,
                        dict(d=10.0, length=40.0, head_across_flats=16.0, head_height=6.4, chamfer_d=15.0,
                             chamfer_angle=30.0, tip_chamfer=1.0),
                        [dict(length=-40.0), dict(head_height=-6.4), dict(tip_chamfer=-1.0)]),
    "hex_nut_volume": (cad.hex_nut_volume,
                       dict(across_flats=16.0, thickness=8.0, thread_d=10.0, chamfer_d=15.0, chamfer_angle=30.0),
                       [dict(thickness=-8.0), dict(thread_d=-10.0), dict(csk_d=-12.0, csk_angle=90.0),
                        dict(csk_d=12.0, csk_angle=NAN)]),
    "padeye_volume": (cad.padeye_volume, dict(base_width=100.0, hole_height=80.0, thickness=20.0, hole_d=30.0),
                      [dict(base_width=-100.0), dict(hole_height=-80.0), dict(thickness=NAN)]),
    "pin_volume": (cad.pin_volume, dict(d=20.0, length=100.0, chamfer=1.0), [dict(length=-100.0)]),
    "plate_flange_volume": (cad.plate_flange_volume,
                            dict(od=200.0, bore=100.0, thickness=20.0, bolt_circle=160.0, n_bolts=4, bolt_hole_d=18.0),
                            [dict(thickness=-20.0), dict(n_bolts=-4)]),
    "stud_bolt_volume": (cad.stud_bolt_volume, dict(d=10.0, length=60.0, chamfer=1.0), [dict(length=-60.0)]),
    "weld_neck_flange_volume": (cad.weld_neck_flange_volume,
                                dict(od=200.0, thickness=20.0, hub_base_d=130.0, hub_weld_d=110.0, length_thru_hub=60.0,
                                     bolt_circle=160.0, n_bolts=4, bolt_hole_d=18.0, bore=100.0),
                                [dict(thickness=-20.0), dict(hub_base_d=-130.0), dict(hub_weld_d=NAN), dict(n_bolts=-4)]),
    "concept_selection": (concept_selection, dict(water_depth=1200.0, reservoir_size_mmbbl=500.0, distance_to_infra_km=30.0, fluid_type="oil"),
                          [dict(water_depth=NAN), dict(reservoir_size_mmbbl=NAN), dict(distance_to_infra_km=NAN),
                           dict(distance_to_infra_km=-30.0)]),
    "resolve_rig": (resolve_rig, dict(spec={}), [dict(spec={"overrides": {"ht_track_record": -3}})]),
    "compute_water_column_height": (compute_water_column_height,
                                    dict(water_depth_m=100.0, fig_height_m=10.0, min_frac=0.2, max_frac=0.8),
                                    [dict(water_depth_m=-100.0), dict(fig_height_m=-10.0), dict(min_frac=-0.2),
                                     dict(max_frac=1.5)]),
    "voltage_drop_three_phase_v": (voltage_drop_three_phase_v,
                                   dict(current_a=100.0, length_m=1000.0, resistance_ohm_per_m=1e-4,
                                        reactance_ohm_per_m=1e-4, power_factor=0.9),
                                   [dict(resistance_ohm_per_m=-1e-4), dict(reactance_ohm_per_m=NAN)]),
    "linear_property_at_depth": (linear_property_at_depth,
                                 dict(depth_m=5.0, start_depth_m=0.0, end_depth_m=10.0, start_value_si=10.0, end_value_si=20.0,
                                      allow_extrapolation=False),
                                 [dict(start_value_si=-10.0), dict(end_value_si=-20.0)]),
    "cyclic_stress_ratio": (liquefaction.cyclic_stress_ratio,
                            dict(pga_g=0.3, sigma_v_kpa=100.0, sigma_v_eff_kpa=60.0, rd=0.95),
                            [dict(pga_g=-0.3), dict(rd=-0.95), dict(sigma_v_kpa=-100.0)]),
    "stress_reduction_factor": (liquefaction.stress_reduction_factor, dict(depth_m=5.0), [dict(depth_m=NAN)]),
    "mudmat_bearing_capacity": (mudmat.mudmat_bearing_capacity, MUDMAT, [dict(submerged_unit_weight_kn_m3=-8.0)]),
    "alpha_method_capacity": (pile_capacity.alpha_method_capacity, dict(D=1.0, L=30.0, Su=50.0, sigma_v=200.0, tip_condition="plugged"),
                              [dict(L=-30.0), dict(L=NAN), dict(Nc=-9.0), dict(sigma_v=NAN)]),
    "end_bearing_clay": (piles.end_bearing_clay, dict(undrained_shear_strength_kpa=50.0, nc=9.0),
                         [dict(nc=-9.0), dict(undrained_shear_strength_kpa=-50.0)]),
    "wavenumber": (reconstruct.wavenumber, dict(omega=0.6, water_depth=100.0), [dict(omega=-0.6)]),
    "directional_spread": (wave_forecast.directional_spread,
                           dict(headings=[0.0, 15.0, 30.0], mean_heading=0.0, s=10.0),
                           [dict(headings=[0.0, NAN, 30.0]), dict(s=-10.0)]),
    "synthesize_directional_forecast": (wave_forecast.synthesize_directional_forecast,
                                        dict(hs=2.5, tp=10.0, gamma=3.3, n_dir=3),
                                        [dict(hs=NAN), dict(hs=-2.5), dict(gamma=-3.3), dict(n_dir=-3),
                                         dict(dir_halfwidth=-30.0)]),
    "jonswap_spectrum": (wave_source.jonswap_spectrum, dict(omega=OMEGA, hs=2.5, tp=10.0),
                         [dict(hs=NAN), dict(tp=-10.0), dict(gamma=-3.3), dict(omega=-OMEGA)]),
    "bin_spectrum": (wave_source.bin_spectrum, dict(omega=OMEGA, d_omega=np.full(10, 0.2), hs=2.5, tp=10.0),
                     [dict(d_omega=np.full(10, -0.2)), dict(hs=-2.5)]),
    "synthesize_forecast": (wave_source.synthesize_forecast, dict(hs=2.5, tp=10.0, n_components=50, horizon=90.0),
                            [dict(hs=NAN), dict(tp=-10.0), dict(gamma=NAN), dict(horizon=-90.0)]),
    "escort_force": (bollard_pull.escort_force, dict(speed_kn=8.0, lateral_area_m2=60.0, bp_ahead_t=58.0),
                     [dict(drag_coefficient=-1.0), dict(lift_coefficient=NAN)]),
    "imo_tier_iii_nox_limit": (emissions.imo_tier_iii_nox_limit, dict(rated_rpm=750.0), [dict(rated_rpm=NAN)]),
    "assess_girting": (girting.assess_girting,
                       dict(gz_curve=GZ, towline_force_t=10.0, tow_point_lever_m=4.0, displacement_t=400.0,
                            deck_edge_angle_deg=40.0),
                       [dict(displacement_t=NAN), dict(deck_edge_angle_deg=-40.0), dict(deck_edge_angle_deg=NAN)]),
    "critical_towline_force": (girting.critical_towline_force,
                               dict(gz_curve=GZ, tow_point_lever_m=4.0, displacement_t=400.0, deck_edge_angle_deg=40.0),
                               [dict(displacement_t=NAN), dict(deck_edge_angle_deg=-40.0)]),
    "heeling_arm_curve": (girting.heeling_arm_curve,
                          dict(towline_force_t=10.0, tow_point_lever_m=4.0, displacement_t=400.0),
                          [dict(towline_force_t=-10.0), dict(tow_point_lever_m=-4.0)]),
    "speed_amplification_factor": (towline.speed_amplification_factor,
                                   dict(assist_speed_kn=6.0, reference_speed_kn=4.0),
                                   [dict(assist_speed_kn=NAN), dict(reference_speed_kn=NAN), dict(exponent=NAN),
                                    dict(exponent=-2.0), dict(cap=-2.0)]),
}


@pytest.mark.parametrize("name", sorted(CASES))
def test_valid_call_runs(name):
    function, kwargs, _ = CASES[name]
    function(**kwargs)


@pytest.mark.parametrize("name, bad", [(n, b) for n in sorted(CASES) for b in CASES[n][2]],
                         ids=lambda v: v if isinstance(v, str) else ",".join(f"{k}" for k in v))
def test_bad_input_is_refused(name, bad):
    function, kwargs, _ = CASES[name]
    with pytest.raises(ValueError):
        function(**dict(kwargs, **bad))
