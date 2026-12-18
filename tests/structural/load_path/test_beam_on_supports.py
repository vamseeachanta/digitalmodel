# ABOUTME: Tests for the beam-on-point-supports concept model against closed-form beam results
"""Synthetic checks: statics, continuous-beam reactions, spring supports, deflection.

Reactions come from K u - F at restrained freedoms, so round-off of ~1e-8 relative is
expected; tests use 1e-6 relative.
"""

import numpy as np
import pytest

from digitalmodel.structural.beam_on_supports import (
    Strip, Support, solve_beam_on_supports, two_support_reactions,
)


def udl(length, w_total, n=10):
    dx = length / n
    return [Strip(i * dx, (i + 1) * dx, -w_total / n) for i in range(n)]


def test_simply_supported_udl_reactions_moment_deflection():
    L, W, EI = 10.0, 100.0, 2.0e5
    r = solve_beam_on_supports(udl(L, W), [Support(0.0), Support(L)], ei=EI, n_elements=100)
    assert r.reactions == pytest.approx([50.0, 50.0], rel=1e-6)
    assert abs(r.residual) < 1e-6 * W
    q = W / L
    assert r.max_abs_moment == pytest.approx(q * L**2 / 8, rel=1e-3)
    assert -r.w.min() == pytest.approx(5 * q * L**4 / (384 * EI), rel=1e-6)


def test_two_span_continuous_beam_middle_support_takes_five_eighths():
    L, W = 10.0, 200.0  # two spans of 10, uniform load over 20
    r = solve_beam_on_supports(udl(2 * L, W, 20), [Support(0.0), Support(L), Support(2 * L)],
                               ei=1.0e6, n_elements=200)
    q = W / (2 * L)
    assert r.reactions[1] == pytest.approx(1.25 * q * L, rel=1e-6)
    assert r.reactions[0] == pytest.approx(0.375 * q * L, rel=1e-6)


def test_two_supports_independent_of_stiffness_and_matches_closed_form():
    strips = [Strip(0, 3, -30.0), Strip(3, 4, -5.0), Strip(4, 9, -60.0)]
    closed = two_support_reactions(strips, 1.0, 8.0)
    for ei in (1.0e3, 1.0e9):
        r = solve_beam_on_supports(strips, [Support(1.0), Support(8.0)], ei=ei)
        assert r.reactions == pytest.approx(list(closed), rel=1e-6)


def test_soft_middle_spring_sheds_load_to_rigid_ends():
    strips = udl(20.0, 200.0, 20)
    stiff = solve_beam_on_supports(strips, [Support(0), Support(10, k=1e9), Support(20)], ei=1e6)
    soft = solve_beam_on_supports(strips, [Support(0), Support(10, k=1.0), Support(20)], ei=1e6)
    assert soft.reactions[1] < 0.01 * stiff.reactions[1]
    assert sum(soft.reactions) == pytest.approx(200.0, rel=1e-6)


def test_settlement_and_variable_ei_keep_equilibrium():
    strips = udl(12.0, 120.0, 12)
    r = solve_beam_on_supports(
        strips, [Support(0), Support(6, settlement=-0.01), Support(12)],
        ei=lambda x: 1e5 if x < 6 else 4e5, n_elements=120)
    assert abs(r.residual) < 1e-6 * 120.0
    assert np.all(np.isfinite(r.moment))


def test_invalid_inputs():
    with pytest.raises(ValueError):
        Strip(1.0, 1.0, -1.0)
    with pytest.raises(ValueError):
        solve_beam_on_supports(udl(1.0, 1.0), [Support(0.5)], ei=1.0)


@pytest.mark.parametrize("ei", [1e19, 1e22, 1e25])
def test_stiff_beam_on_soft_springs_keeps_equilibrium_and_tends_to_rigid(ei):
    """A very stiff beam on soft springs: reactions must still balance the load and approach the
    rigid-body split (linear in x) as EI grows."""
    strips = [Strip(i * 500.0, (i + 1) * 500.0, -1.0e6 * (1.0 + 0.5 * (i % 7))) for i in range(160)]
    xs = np.linspace(250.0, 79000.0, 25)
    sup = [Support(float(x), k=2.0e4) for x in xs]
    r = solve_beam_on_supports(strips, sup, ei=ei, n_elements=400)
    w = -sum(s.fz for s in strips)
    assert sum(r.reactions) == pytest.approx(w, rel=1e-6)
    if ei >= 1e25:
        # rigid body on equal springs: R_i = a + b x_i, from force and moment balance
        xc = sum(-s.fz * 0.5 * (s.x_start + s.x_end) for s in strips) / w
        n, xm = len(xs), xs.mean()
        b = w * (xc - xm) / np.sum((xs - xm) ** 2)
        rigid = w / n + b * (xs - xm)
        assert np.allclose(r.reactions, rigid, rtol=1e-3)
