# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""gravity_anchor_sliding worked by hand, and finding F37 (#7103, revision S).

Synthetic deadweight anchor (not a site or a published case):
  mass 200 t, displaced volume 50 m3, water 1.025 t/m3, g 9.80665 m/s2
  W' = (200 - 1.025 x 50) x 9.80665 = 148.75 x 9.80665 = 1,458.739 kN
  line 500 kN at 10 deg above horizontal: H = 500 cos 10, V = 500 sin 10
  drained, phi' 30 deg: H_f = (W' - V) tan 30; K_p = 3, K_rd = 3 - 1/3 = 8/3;
  front face D 1 m, B 5 m, gamma' 9 kN/m3: H_s = 0.5 x 8/3 x 9 x 1 x 5 = 60 kN
  undrained, s_u 10 kPa on A' 25 m2: H_u = 250 kN;
  bearing with caller N_c 5.14 and K_c 1.0: Q_u = 1,285 kN

F37: every public check read a boolean as a number (True as phi' 1 deg gave
K_p 1.036; True as s_u gave 20 kN), raised OverflowError for an integer too
large for a float, and submerged_weight, line_load_components and
factor_of_safety checked nothing: a NaN mass or tension gave NaN, and a NaN or
negative load gave a NaN or negative factor of safety. Each is now ValueError.
Text and complex inputs keep the module's TypeError.
"""

import math

import pytest

from digitalmodel.geotechnical import gravity_anchor_sliding as G

NAN, INF, BIG = math.nan, math.inf, 10**400
W_SUB = 148.75 * 9.80665
H_LINE = 500.0 * math.cos(math.radians(10.0))
V_LINE = 500.0 * math.sin(math.radians(10.0))


def test_worked_anchor_drained_by_hand():
    w = G.submerged_weight(200.0, 50.0, 1.025, 9.80665)
    assert w == pytest.approx(W_SUB, rel=1e-12)
    assert w == pytest.approx(1458.739, abs=5e-4)
    h, v = G.line_load_components(500.0, 10.0)
    assert (h, v) == pytest.approx((H_LINE, V_LINE), rel=1e-12)
    assert h == pytest.approx(492.404, abs=5e-4)
    assert v == pytest.approx(86.824, abs=5e-4)
    hf = G.base_friction_resistance(w, v, 30.0)
    assert hf == pytest.approx((W_SUB - V_LINE) / math.sqrt(3.0), rel=1e-12)
    assert hf == pytest.approx(792.076, abs=5e-4)
    krd = G.drained_reaction_factor(30.0)
    assert krd == pytest.approx(8.0 / 3.0, rel=1e-12)
    hs = G.drained_front_resistance(krd, 9.0, 1.0, 5.0)
    assert hs == pytest.approx(60.0, rel=1e-12)
    fs = G.factor_of_safety(hf + hs, h)
    assert fs == pytest.approx(((W_SUB - V_LINE) / math.sqrt(3.0) + 60.0) / H_LINE, rel=1e-12)
    assert fs == pytest.approx(1.730, abs=5e-4)


def test_worked_anchor_undrained_by_hand():
    hu = G.undrained_sliding_resistance(10.0, 25.0)
    assert hu == 250.0
    assert G.factor_of_safety(hu, H_LINE) == pytest.approx(250.0 / H_LINE, rel=1e-12)
    assert G.factor_of_safety(hu, H_LINE) == pytest.approx(0.508, abs=5e-4)
    assert G.undrained_bearing_capacity(10.0, 5.14, 1.0, 25.0) == pytest.approx(1285.0, rel=1e-12)


@pytest.mark.parametrize("call", [
    lambda: G.passive_earth_coefficient(True),
    lambda: G.drained_reaction_factor(True),
    lambda: G.base_friction_resistance(1000.0, 0.0, True),
    lambda: G.base_friction_resistance(True, 0.0, 30.0),
    lambda: G.drained_front_resistance(True, 9.0, 1.0, 5.0),
    lambda: G.drained_front_resistance(8 / 3, 9.0, True, 5.0),
    lambda: G.undrained_sliding_resistance(True, 20.0),
    lambda: G.undrained_bearing_capacity(10.0, True, 1.0, 25.0),
    lambda: G.submerged_weight(True, 50.0, 1.025),
    lambda: G.line_load_components(True, 10.0),
    lambda: G.line_load_components(500.0, True),
    lambda: G.factor_of_safety(True, 100.0),
    lambda: G.factor_of_safety(100.0, True),
], ids=[
    "phi_kp", "phi_krd", "phi_friction", "weight_friction", "krd_front", "depth_front",
    "su_sliding", "nc_bearing", "mass_weight", "tension_line", "angle_line",
    "resistance_fos", "load_fos",
])
def test_booleans_refused(call):
    with pytest.raises(ValueError):
        call()


@pytest.mark.parametrize("call", [
    lambda: G.passive_earth_coefficient(BIG),
    lambda: G.base_friction_resistance(BIG, 0.0, 30.0),
    lambda: G.drained_front_resistance(8 / 3, BIG, 1.0, 5.0),
    lambda: G.drained_front_resistance(BIG, 9.0, 1.0, 5.0),
    lambda: G.undrained_sliding_resistance(BIG, 1.0),
    lambda: G.undrained_bearing_capacity(10.0, 5.14, BIG, 25.0),
    lambda: G.submerged_weight(BIG, 50.0, 1.025),
    lambda: G.line_load_components(BIG, 10.0),
    lambda: G.factor_of_safety(BIG, 100.0),
])
def test_integer_too_large_for_a_float_refused(call):
    with pytest.raises(ValueError):
        call()


@pytest.mark.parametrize("bad", [NAN, INF, -1.0])
@pytest.mark.parametrize("position", range(4))
def test_submerged_weight_refuses_bad_input(bad, position):
    args = [200.0, 50.0, 1.025, 9.80665]
    args[position] = bad
    with pytest.raises(ValueError):
        G.submerged_weight(*args)


def test_submerged_weight_may_be_negative_for_a_buoyant_body():
    # (10 - 1.025 x 20) x 1 = -10.5: net buoyancy is a result, not an input error.
    assert G.submerged_weight(10.0, 20.0, 1.025) == pytest.approx(-10.5, rel=1e-12)


@pytest.mark.parametrize("args", [(NAN, 10.0), (INF, 10.0), (-1.0, 10.0), (500.0, NAN), (500.0, INF)])
def test_line_load_refuses_bad_input(args):
    with pytest.raises(ValueError):
        G.line_load_components(*args)


@pytest.mark.parametrize("args", [(1.0, NAN), (1.0, INF), (1.0, -2.0), (NAN, 1.0), (INF, 1.0), (-1.0, 1.0)])
def test_factor_of_safety_refuses_bad_input(args):
    with pytest.raises(ValueError):
        G.factor_of_safety(*args)


def test_text_and_complex_keep_type_error():
    with pytest.raises(TypeError):
        G.submerged_weight("200", 50.0, 1.025)
    with pytest.raises(TypeError):
        G.factor_of_safety(1.0, 2 + 0j)
    with pytest.raises(TypeError):
        G.passive_earth_coefficient("30")
