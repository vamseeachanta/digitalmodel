"""Depth quadrature of waves.morison_pile_load against Airy closed forms (issue #6375).

Linear (Airy) wave, rigid vertical pile from the seabed to the surface. With
s = z + d measured up from the seabed and u, a proportional to cosh(k s) / sinh(k d):

* inertia, at phase 90 degrees (surface at still water level):
  shear  = rho Cm A omega^2 (H/2) / sinh(kd) * sinh(kd) / k = rho Cm A g (H/2) tanh(kd)
  moment = rho Cm A omega^2 (H/2) / sinh(kd) * [d sinh(kd) / k - (cosh(kd) - 1) / k^2]
* drag, at the crest, integrated to still water level (stretching='none'):
  shear  = 0.5 rho Cd D (omega H/2)^2 / sinh^2(kd) * [sinh(2kd) / (4k) + d/2]
  moment = 0.5 rho Cd D (omega H/2)^2 / sinh^2(kd)
           * 0.5 [d sinh(2kd) / (2k) - (cosh(2kd) - 1) / (4k^2) + d^2/2]
* Wheeler stretching maps [-d, eta] onto [-d, 0] linearly, so the crest drag
  shear is the 'none' value times (d + eta) / d, with eta = H/2.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.wind_energy import waves

RHO, D = 1025.0, 1.0
# kd 50.3, 25.2, 6.29, 2.08 and 447; then 755 and 1006, above kd 710 where
# cosh(kd) and sinh(kd) overflow a float (second review round); then 0.020
CASES = [
    (1.0, 4.0, 200.0),
    (1.0, 4.0, 100.0),
    (2.0, 8.0, 100.0),
    (6.0, 10.0, 50.0),
    (2.0, 3.0, 1000.0),
    (1.0, 4.0, 3000.0),
    (0.1, 2.0, 1000.0),
    (0.1, 100.0, 1.0),
]


def _closed(h, t, d):
    k = waves.wave_number(t, d)
    w = 2.0 * math.pi / t
    area = math.pi * D**2 / 4.0
    # Forms rewritten so no cosh or sinh of a large kd overflows:
    # sinh(kd) / sinh(kd) = 1 and (cosh(kd) - 1) / sinh(kd) = tanh(kd / 2)
    ci = RHO * 2.0 * area * w**2 * h / 2.0
    th = math.tanh(k * d)
    inertia_shear = ci / k  # = rho Cm A g (H/2) tanh(kd)
    inertia_moment = ci * (d / k - math.tanh(k * d / 2.0) / k**2)
    cdg = 0.5 * RHO * 1.0 * D * (w * h / 2.0) ** 2
    # sinh(2kd) / sinh^2(kd) = 2 / tanh(kd); (cosh(2kd) - 1) / sinh^2(kd) = 2; 1 / sinh^2 -> 0 at large kd
    inv_s2 = 1.0 / math.sinh(k * d) ** 2 if k * d < 300 else 0.0
    drag_shear = cdg * (1.0 / (2.0 * k * th) + d / 2.0 * inv_s2)
    drag_moment = cdg * 0.5 * (d / (k * th) - 2.0 / (4.0 * k**2) + d**2 / 2.0 * inv_s2)
    return inertia_shear, inertia_moment, drag_shear, drag_moment


@pytest.mark.parametrize("h,t,d", CASES)
def test_inertia_matches_closed_form(h, t, d):
    r = waves.morison_pile_load(h, t, d, D, cd=0.0, cm=2.0, stretching="none")
    shear, moment, _, _ = _closed(h, t, d)
    assert r["phase_deg"] == pytest.approx(90.0)
    assert r["base_shear_kn"] == pytest.approx(shear / 1e3, rel=1e-6)
    assert r["mudline_moment_knm"] == pytest.approx(moment / 1e3, rel=1e-6)


@pytest.mark.parametrize("h,t,d", CASES)
def test_drag_matches_closed_form(h, t, d):
    r = waves.morison_pile_load(h, t, d, D, cd=1.0, cm=0.0, stretching="none")
    _, _, shear, moment = _closed(h, t, d)
    assert r["phase_deg"] == pytest.approx(0.0)
    assert r["base_shear_kn"] == pytest.approx(shear / 1e3, rel=1e-6)
    assert r["mudline_moment_knm"] == pytest.approx(moment / 1e3, rel=1e-6)


@pytest.mark.parametrize("h,t,d", CASES)
def test_wheeler_crest_drag_shear_is_stretched_closed_form(h, t, d):
    r = waves.morison_pile_load(h, t, d, D, cd=1.0, cm=0.0, stretching="wheeler")
    _, _, shear, _ = _closed(h, t, d)
    assert r["phase_deg"] == pytest.approx(0.0)
    assert r["base_shear_kn"] == pytest.approx(shear * (d + h / 2.0) / d / 1e3, rel=1e-6)


# (T s, d m): kd 0.0063, 50.3, 2.08, 447, 709.5, 755 and 1006
SHAPE_CASES = [(100.0, 0.1), (4.0, 200.0), (10.0, 50.0), (3.0, 1000.0), (2.0, 705.0), (4.0, 3000.0), (2.0, 1000.0)]


@pytest.mark.parametrize("t,d", SHAPE_CASES)
def test_kinematics_shape_has_no_overflow(t, d):
    """u = omega (H/2) cosh(k(z+d)) / sinh(kd) at the crest: finite and exact above kd 710."""
    k = waves.wave_number(t, d)
    w = 2.0 * math.pi / t
    z = [0.0, max(-0.5 / k, -0.75 * d), -d / 2.0, -d]
    u, _ = waves.kinematics(2.0, t, d, z, 0.0)  # H/2 = 1, phase 0: u = omega * shape
    _, a = waves.kinematics(2.0, t, d, z, math.pi / 2.0)  # a = omega^2 * shape
    for zi, ui, ai in zip(z, u, a):
        x, y = k * (zi + d), k * d
        if y < 700.0:  # direct form, inside the float range of cosh and sinh
            ref = math.cosh(x) / math.sinh(y)
        else:  # cosh(x) / sinh(y) = exp(x - y) (1 + exp(-2x)) / (1 - exp(-2y))
            ref = math.exp(x - y) * (1.0 + math.exp(-2.0 * x)) / (1.0 - math.exp(-2.0 * y))
        assert math.isfinite(ui) and math.isfinite(ai)
        assert ui == pytest.approx(w * ref, rel=1e-12, abs=1e-300)
        assert ai == pytest.approx(w**2 * ref, rel=1e-12, abs=1e-300)


@pytest.mark.parametrize("k", [math.inf, -1.0, 0.0, math.nan])
def test_depth_nodes_refuses_k_that_would_never_reach_the_seabed(k):
    with pytest.raises(ValueError, match="wave number k"):
        waves._depth_nodes(k, 30.0, 16)
