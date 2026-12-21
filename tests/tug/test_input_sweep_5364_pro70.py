"""Input sweep #5364 (PRO-70), tug: NaN and meaningless negatives are refused.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math

import pytest

from digitalmodel.tug import bollard_pull, emissions, stability_girting as girting, towline

NAN = math.nan
GZ = [(0, 0.0), (10, 0.18), (20, 0.35), (30, 0.44), (40, 0.43), (50, 0.30), (60, 0.09), (65, -0.03)]

CASES = {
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
