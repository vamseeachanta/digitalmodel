"""Input sweep #5364 (PRO-70), CAD part volumes: NaN and meaningless negatives are refused.

Each case gives a valid call (it must not raise) and the inputs the sweep
showed returning a number. Each bad input must now raise ValueError.
"""

import math

import pytest

from digitalmodel.cad.generators import families as cad

NAN = math.nan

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
