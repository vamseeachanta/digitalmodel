"""Fix forward for #7464: the as-laid root in the lay-factor window, and input domain.

At the static depth k_lay = 1 gives the static root. Beyond it Qv > W, so
flooring k_lay at 1 cannot create a deeper root. The secant stiffness Qv/z
can increase with depth in clay with a strength gradient. For the
worked soft clay (D 0.5 m, W 2 kN/m, su 1 + 1.5 z kPa, gamma' 6 kN/m3,
EI 30000 kN m2) the window is T0 between sqrt(EI Qv(D/2)/(D/2)) = 722.7 kN and
sqrt(EI W / z_static) = 1028.4 kN.

Reference roots: an independent script (own segment-area Qv, the same lay-factor
form, regula falsi rather than bisection), the second reader's table for #7464,
reproduced in this round to 1e-9 m. Same equations, not an independent
validation: the DNV-RP-F114 clause locator is not established.
"""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pipe_embedment import (
    PipeEmbedmentError,
    static_embedment,
    touchdown_embedment,
    touchdown_lay_factor,
    undrained_penetration_resistance_kn_per_m,
)

SOFT_CLAY = dict(
    diameter_m=0.5, submerged_weight_kn_per_m=2.0, drainage="undrained",
    su_mudline_kpa=1.0, su_gradient_kpa_per_m=1.5, gamma_submerged_kn_per_m3=6.0,
    bending_stiffness_knm2=30000.0)
DRAINED = dict(
    diameter_m=0.5, submerged_weight_kn_per_m=2.0, drainage="drained",
    friction_angle_deg=30.0, gamma_submerged_kn_per_m3=8.0,
    bending_stiffness_knm2=30000.0)


@pytest.mark.parametrize("t0, z_ref, k_ref", [
    (723.407, 0.066467, 1.0658),
    (875.538, 0.060955, 1.0288),
    (1027.364, 0.056758, 1.0002),
])
def test_root_in_lay_factor_window_is_computed(t0, z_ref, k_ref):
    r = touchdown_embedment(**SOFT_CLAY, lay_tension_kn=t0)
    assert r.penetration_m == pytest.approx(z_ref, abs=1e-6)
    assert r.lay_factor == pytest.approx(k_ref, abs=1e-4)
    # The root satisfies the form itself, with k_lay above 1 there.
    k_form = touchdown_lay_factor(
        bending_stiffness_knm2=30000.0,
        secant_stiffness_kpa=r.resistance_kn_per_m / r.penetration_m,
        lay_tension_kn=t0, submerged_weight_kn_per_m=2.0)
    assert k_form == pytest.approx(r.lay_factor, rel=1e-9)
    assert k_form > 1.0
    assert r.penetration_m > r.static_penetration_m


def test_window_case_pinned():
    r = touchdown_embedment(**SOFT_CLAY, lay_tension_kn=875.538)
    assert r.penetration_m == pytest.approx(0.060955, abs=1e-6)
    assert r.lay_factor == pytest.approx(1.02884, abs=1e-5)


def test_factor_below_one_at_static_is_still_refused():
    # T0 above sqrt(EI W / z_static) = 1028.4 kN: k_lay < 1 at the static embedment.
    with pytest.raises(PipeEmbedmentError, match="at the static embedment"):
        touchdown_embedment(**SOFT_CLAY, lay_tension_kn=1100.0)
    with pytest.raises(PipeEmbedmentError, match="at the static embedment"):
        touchdown_embedment(**DRAINED, lay_tension_kn=3000.0)


@pytest.mark.parametrize("t0, z_ref, k_ref", [
    (200.0, 0.122394912, 1.416477860),
    (500.0, 0.078888384, 1.146661294),
])
def test_cases_outside_window_unchanged(t0, z_ref, k_ref):
    r = touchdown_embedment(**SOFT_CLAY, lay_tension_kn=t0)
    assert r.penetration_m == pytest.approx(z_ref, abs=1e-9)
    assert r.lay_factor == pytest.approx(k_ref, abs=1e-9)


def test_numpy_scalars_give_the_same_result():
    base = touchdown_embedment(**SOFT_CLAY, lay_tension_kn=200.0)
    r = touchdown_embedment(**{**SOFT_CLAY, "diameter_m": np.float64(0.5),
                               "bending_stiffness_knm2": np.int64(30000)},
                            lay_tension_kn=np.int32(200))
    assert r.penetration_m == base.penetration_m
    assert r.lay_factor == base.lay_factor


BAD = [
    True, np.bool_(True), np.timedelta64(200, "s"), np.datetime64("2026-01-01"),
    datetime.timedelta(seconds=200), datetime.datetime(2026, 1, 1), complex(200, 0),
    np.ma.masked, None, "200", "x", "", float("nan"), math.inf, -1.0,
]
INPUTS = ["diameter_m", "submerged_weight_kn_per_m", "gamma_submerged_kn_per_m3",
          "bending_stiffness_knm2", "lay_tension_kn", "su_mudline_kpa",
          "su_gradient_kpa_per_m"]


@pytest.mark.parametrize("name", INPUTS)
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_touchdown_embedment_refuses_bad_input(name, bad):
    kw = {**SOFT_CLAY, "lay_tension_kn": 200.0, name: bad}
    with pytest.raises(PipeEmbedmentError, match=name):
        touchdown_embedment(**kw)


@pytest.mark.parametrize("bad", BAD + [0.0, 90.0], ids=repr)
def test_touchdown_embedment_refuses_bad_friction_angle(bad):
    with pytest.raises(PipeEmbedmentError, match="friction_angle_deg"):
        touchdown_embedment(**{**DRAINED, "friction_angle_deg": bad}, lay_tension_kn=200.0)


@pytest.mark.parametrize("bad", [None, "", "Undrained", 1, b"drained"], ids=repr)
def test_touchdown_embedment_refuses_bad_drainage(bad):
    with pytest.raises(PipeEmbedmentError, match="drainage"):
        touchdown_embedment(**{**SOFT_CLAY, "drainage": bad}, lay_tension_kn=200.0)


LAY = dict(bending_stiffness_knm2=50000.0, secant_stiffness_kpa=20.0,
           lay_tension_kn=150.0, submerged_weight_kn_per_m=2.0)


@pytest.mark.parametrize("name", list(LAY))
@pytest.mark.parametrize("bad", BAD + [0.0], ids=repr)
def test_lay_factor_refuses_bad_input(name, bad):
    with pytest.raises(PipeEmbedmentError, match=name):
        touchdown_lay_factor(**{**LAY, name: bad})


def test_lay_factor_numpy_integers_accepted():
    k = touchdown_lay_factor(
        bending_stiffness_knm2=np.int64(50000), secant_stiffness_kpa=np.int16(20),
        lay_tension_kn=np.uint16(150), submerged_weight_kn_per_m=np.float32(2.0))
    assert k == pytest.approx(0.6 + 0.4 * (50000.0 * 20.0 / 150.0**2) ** 0.25, rel=1e-15)


@pytest.mark.parametrize("solve, extra", [
    (touchdown_lay_factor, dict(secant_stiffness_kpa=40.0)),
    (touchdown_embedment, dict(diameter_m=1.0, drainage="undrained",
                               gamma_submerged_kn_per_m3=6.0, su_mudline_kpa=2.0,
                               su_gradient_kpa_per_m=1.0)),
])
def test_strict_minimum_tension_and_adjacent_floats(solve, extra):
    # T^3 = 9 EI W^2 = 46656 at exactly 36 kN.
    args = dict(bending_stiffness_knm2=36.0, submerged_weight_kn_per_m=12.0, **extra)
    for tension in (math.nextafter(36.0, 0.0), 36.0):
        with pytest.raises(PipeEmbedmentError, match="not above the minimum"):
            solve(lay_tension_kn=tension, **args)
    result = solve(lay_tension_kn=math.nextafter(36.0, math.inf), **args)
    if solve is touchdown_embedment:
        assert result.penetration_m == pytest.approx(0.305680, abs=1e-6)
    else:
        assert result == pytest.approx(0.6 + 0.4 * (40 / 36) ** 0.25)


def test_touchdown_floor_does_not_require_falling_secant_stiffness():
    # Synthetic clay, su = 0.2 + 5z. Both secant stiffness and factor rise.
    factors = []
    for z in (0.125, 0.25):
        q = undrained_penetration_resistance_kn_per_m(0.5, z, 0.2 + 5 * z, 6.0)
        factors.append(touchdown_lay_factor(
            bending_stiffness_knm2=30000.0, secant_stiffness_kpa=q / z,
            lay_tension_kn=500.0, submerged_weight_kn_per_m=2.0))
    assert factors == pytest.approx([1.07638, 1.08604], abs=1e-5)


def test_touchdown_floor_allows_the_static_root():
    soil = SOFT_CLAY.copy()
    ei = soil.pop("bending_stiffness_knm2")
    static = static_embedment(**soil)
    tension = math.sqrt(ei * static.resistance_kn_per_m / static.penetration_m)
    result = touchdown_embedment(**SOFT_CLAY, lay_tension_kn=tension)
    assert result.penetration_m == pytest.approx(static.penetration_m, abs=1e-12)
    assert result.lay_factor == pytest.approx(1.0, abs=1e-10)
    assert "k_lay = 1" in touchdown_embedment.__doc__
