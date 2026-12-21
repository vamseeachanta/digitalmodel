"""Input sweep #5364 (PRO-70), geotechnical: NaN and meaningless negatives are refused.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math

import pytest

from digitalmodel.geotechnical import liquefaction, mudmat, pile_capacity, piles
from digitalmodel.geotechnical.lateral_soil_response import linear_property_at_depth

NAN = math.nan
MUDMAT = dict(width_b_m=6.0, length_l_m=10.0, embedment_depth_m=0.0, condition="undrained",
              submerged_unit_weight_kn_m3=8.0, vertical_load_kn=1200.0, undrained_shear_strength_kpa=20.0)

CASES = {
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
