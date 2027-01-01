# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""anchors worked by hand, and finding F38 (#7103, revision T).

Drag anchor, H = m W^b in kips. NAVFAC SP-2209-OCN Eq. 7-2, Table 7.5-1
and coefficient pairs are assumed pending publisher verification.
  stevpris_mk3 of 10 kips (44.482 kN) in soft clay, (m, b) = (22.7, 0.92):
  H = 22.7 x 10^0.92 = 188.810 kips = 839.870 kN
  the hard group (assumed: sand or very stiff to hard clay; API key stiff_clay), (m, b) = (24.1, 0.94):
  H = 24.1 x 10^0.94 = 209.902 kips = 933.692 kN
Suction caisson in uniform clay (synthetic, not a site or a published case):
  D 5 m, L 10 m, s_u 10 kPa, alpha 0.65, N_c 9, t 0.04 m, D_i 4.92 m
  plug uplift  = 0.65 x 10 x pi x 5 x 10 + 9 x 10 x pi/4 x 25        = 2,788.163 kN
  wall pullout = 0.65 x 10 x pi x (5 + 4.92) x 10
                 + 9 x 10 x pi/4 x (25 - 4.92^2)                     = 2,081.795 kN
  wall pull-out governs.

F38: drag_anchor_capacity read a boolean (Python or NumPy) as a 1 kN anchor
weight, suction_anchor_capacity accepted a NumPy bool and check_anchor_fos any
boolean; each raised OverflowError for an integer too large for a float;
suction_anchor_capacity raised OverflowError for a diameter of 1e200; and
check_anchor_fos returned an infinite ratio for finite inputs. A soil or anchor
type that is not text raised TypeError (unhashable list). Each is now
ValueError. Text in a numeric argument keeps the module's TypeError.
"""

import math

import numpy as np
import pytest

from digitalmodel.geotechnical import anchors as A

BIG = 10**400
KIP = A.KN_PER_KIP


def test_drag_anchor_soft_and_stiff_clay_by_hand():
    soft = A.drag_anchor_capacity(10.0 * KIP, "soft_clay", "stevpris_mk3")
    assert soft.holding_capacity_kn == pytest.approx(22.7 * 10**0.92 * KIP, rel=1e-12)
    assert soft.holding_capacity_kn == pytest.approx(839.870, abs=5e-4)
    assert soft.efficiency == pytest.approx(22.7 * 10**0.92 / 10.0, rel=1e-12)
    stiff = A.drag_anchor_capacity(10.0 * KIP, "stiff_clay", "stevpris_mk3")
    assert stiff.holding_capacity_kn == pytest.approx(24.1 * 10**0.94 * KIP, rel=1e-12)
    assert stiff.holding_capacity_kn == pytest.approx(933.692, abs=5e-4)


def test_suction_caisson_by_hand():
    r = A.suction_anchor_capacity(5.0, 10.0, 10.0)
    di = 5.0 - 2 * 0.04
    plug = 0.65 * 10 * math.pi * 5 * 10 + 9 * 10 * math.pi / 4 * 25
    wall = 0.65 * 10 * math.pi * (5 + di) * 10 + 9 * 10 * math.pi / 4 * (25 - di**2)
    assert r.plug_uplift_capacity_kn == pytest.approx(plug, rel=1e-12)
    assert r.wall_pullout_capacity_kn == pytest.approx(wall, rel=1e-12)
    assert r.plug_uplift_capacity_kn == pytest.approx(2788.163, abs=5e-4)
    assert r.wall_pullout_capacity_kn == pytest.approx(2081.795, abs=5e-4)
    assert r.governing_mechanism == "wall_pullout"
    assert r.total_capacity_kn == pytest.approx(wall, rel=1e-12)


@pytest.mark.parametrize("weight", [True, np.bool_(True), BIG, -BIG])
def test_drag_anchor_refuses_bad_weight(weight):
    with pytest.raises(ValueError):
        A.drag_anchor_capacity(weight, "soft_clay", "boss")


@pytest.mark.parametrize("soil, anchor", [(["soft_clay"], "boss"), ("soft_clay", ["boss"]),
                                          (None, "boss"), ("soft_clay", None)])
def test_drag_anchor_refuses_type_names_that_are_not_text(soil, anchor):
    with pytest.raises(ValueError):
        A.drag_anchor_capacity(10.0, soil, anchor)


@pytest.mark.parametrize("name", ["diameter_m", "length_m", "su_kpa", "alpha", "nc",
                                  "wall_thickness_m"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), BIG])
def test_suction_refuses_booleans_and_huge_integers(name, bad):
    kwargs = {"diameter_m": 5.0, "length_m": 10.0, "su_kpa": 10.0}
    kwargs[name] = bad
    with pytest.raises(ValueError):
        A.suction_anchor_capacity(**kwargs)


def test_suction_refuses_overflowing_result():
    with pytest.raises(ValueError):
        A.suction_anchor_capacity(1e200, 10.0, 10.0)


@pytest.mark.parametrize("args", [(True, 1.0, 1.0), (1.0, True, 1.0), (1.0, 1.0, True),
                                  (np.bool_(True), 1.0, 1.0), (BIG, 1.0, 1.0),
                                  (1.0, BIG, 1.0), (1.0, 1.0, BIG), (1e308, 1e-300, 1.0)])
def test_fos_refuses_booleans_huge_integers_and_infinite_ratio(args):
    with pytest.raises(ValueError):
        A.check_anchor_fos(*args)


def test_text_keeps_type_error():
    with pytest.raises(TypeError):
        A.suction_anchor_capacity("5", 10.0, 10.0)
    with pytest.raises(TypeError):
        A.drag_anchor_capacity("10", "soft_clay", "boss")


@pytest.mark.parametrize("imaginary", [1, math.nan])
def test_fos_rejects_complex_capacity(imaginary):
    with pytest.raises(ValueError, match="capacity_kn"):
        A.check_anchor_fos(np.complex128(complex(3, imaginary)), 1, 1)
