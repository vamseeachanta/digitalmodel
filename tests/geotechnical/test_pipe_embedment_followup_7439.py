"""After-merge read of #7439: input refusals in pipe_embedment.

1. A drained friction angle above the stated upper bound (50 degrees, assumed:
   the range groundhog 0.15.0 ``embedment_drained`` validates) is refused with
   PipeEmbedmentError, not an OverflowError from exp(pi tan phi).
2. NumPy booleans, timedelta/datetime, complex, masked, text and array inputs
   are refused through ``digitalmodel.common.validate``.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pipe_embedment import (
    PipeEmbedmentError,
    contact_width_m,
    drained_penetration_resistance_kn_per_m,
    penetrated_area_m2,
    static_embedment,
    touchdown_embedment,
    undrained_penetration_resistance_kn_per_m,
)

UNDRAINED = dict(diameter_m=0.5, submerged_weight_kn_per_m=2.0, drainage="undrained",
                 su_mudline_kpa=1.0, su_gradient_kpa_per_m=1.5,
                 gamma_submerged_kn_per_m3=6.0)
DRAINED = dict(diameter_m=0.5, submerged_weight_kn_per_m=15.0, drainage="drained",
               friction_angle_deg=35.0, gamma_submerged_kn_per_m3=10.0)

BAD = [
    True, np.bool_(True), np.bool_(False), float("nan"), np.float64("nan"),
    float("inf"), None, "2.0", "abc", 1 + 0j, np.complex128(1.0),
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"),
    datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1),
    np.ma.masked, np.array([1.0]), [],
]


@pytest.mark.parametrize("phi", [50.0001, 60.0, 89.746, 89.999, 89.9999999])
def test_drained_friction_angle_above_bound_is_refused(phi):
    with pytest.raises(PipeEmbedmentError, match="friction_angle_deg"):
        drained_penetration_resistance_kn_per_m(0.5, 0.1, 10.0, phi)
    with pytest.raises(PipeEmbedmentError, match="friction_angle_deg"):
        static_embedment(**{**DRAINED, "friction_angle_deg": phi})
    with pytest.raises(PipeEmbedmentError, match="friction_angle_deg"):
        touchdown_embedment(**{**DRAINED, "friction_angle_deg": phi},
                            bending_stiffness_knm2=30000.0, lay_tension_kn=2000.0)


def test_drained_friction_angle_at_bound_is_accepted():
    # Nq(50) = exp(pi tan 50) tan^2 70 = 319.06; the form is finite at the bound.
    q = drained_penetration_resistance_kn_per_m(0.5, 0.1, 10.0, 50.0)
    assert math.isfinite(q) and q > 0
    assert drained_penetration_resistance_kn_per_m(0.5, 0.1, 10.0, np.int64(50)) == q


def test_numpy_bool_weight_is_refused():
    with pytest.raises(PipeEmbedmentError, match="submerged_weight_kn_per_m"):
        static_embedment(**{**UNDRAINED, "submerged_weight_kn_per_m": np.bool_(True)})


@pytest.mark.parametrize("name", ["diameter_m", "submerged_weight_kn_per_m",
                                  "su_mudline_kpa", "su_gradient_kpa_per_m",
                                  "gamma_submerged_kn_per_m3"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_static_embedment_undrained_refuses(name, bad):
    with pytest.raises(PipeEmbedmentError):
        static_embedment(**{**UNDRAINED, name: bad})


@pytest.mark.parametrize("name", ["diameter_m", "submerged_weight_kn_per_m",
                                  "friction_angle_deg", "gamma_submerged_kn_per_m3"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_static_embedment_drained_refuses(name, bad):
    with pytest.raises(PipeEmbedmentError):
        static_embedment(**{**DRAINED, name: bad})


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("call", [
    lambda v: contact_width_m(v, 0.05), lambda v: contact_width_m(0.5, v),
    lambda v: penetrated_area_m2(v, 0.05), lambda v: penetrated_area_m2(0.5, v),
    lambda v: undrained_penetration_resistance_kn_per_m(v, 0.1, 3.0, 6.0),
    lambda v: undrained_penetration_resistance_kn_per_m(0.5, v, 3.0, 6.0),
    lambda v: undrained_penetration_resistance_kn_per_m(0.5, 0.1, v, 6.0),
    lambda v: undrained_penetration_resistance_kn_per_m(0.5, 0.1, 3.0, v),
    lambda v: drained_penetration_resistance_kn_per_m(v, 0.1, 10.0, 35.0),
    lambda v: drained_penetration_resistance_kn_per_m(0.5, v, 10.0, 35.0),
    lambda v: drained_penetration_resistance_kn_per_m(0.5, 0.1, v, 35.0),
    lambda v: drained_penetration_resistance_kn_per_m(0.5, 0.1, 10.0, v),
], ids=["B.D", "B.z", "A.D", "A.z", "U.D", "U.z", "U.su", "U.g",
        "Dr.D", "Dr.z", "Dr.g", "Dr.phi"])
def test_resistance_functions_refuse(call, bad):
    with pytest.raises(PipeEmbedmentError):
        call(bad)


def test_numpy_scalars_give_the_same_values():
    # Unchanged numbers: NumPy integer and float scalars are accepted as before.
    ref = static_embedment(**UNDRAINED)
    np_in = static_embedment(**{**UNDRAINED, "diameter_m": np.float32(0.5),
                                "submerged_weight_kn_per_m": np.int64(2),
                                "gamma_submerged_kn_per_m3": np.int32(6)})
    assert np_in.penetration_m == ref.penetration_m
    assert ref.penetration_m == pytest.approx(0.05673272689978148, rel=1e-12)
    assert static_embedment(**DRAINED).penetration_m == pytest.approx(
        0.033472039820880005, rel=1e-7)
