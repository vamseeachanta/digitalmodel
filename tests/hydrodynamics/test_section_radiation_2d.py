"""Tests for the 2-D section radiation solver (Frank close-fit source method)."""

from __future__ import annotations

import math

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.hydrodynamics.section_radiation_2d import (
    SectionRadiationError,
    first_irregular_wavenumber,
    pv_wave_integral,
    solve_section_radiation,
)

G = 9.80665
RHO = 1025.0


def semicircle(radius: float, panels: int) -> np.ndarray:
    th = np.linspace(0.0, math.pi, panels + 1)
    return np.column_stack([radius * np.cos(th), -radius * np.sin(th)])


def box(beam: float, draft: float, panels: int) -> np.ndarray:
    ns = max(2, int(panels * draft / (2 * draft + beam)))
    nb = panels - 2 * ns
    side = np.column_stack([np.full(ns + 1, beam / 2), np.linspace(0, -draft, ns + 1)])
    bottom = np.column_stack([np.linspace(beam / 2, -beam / 2, nb + 1)[1:], np.full(nb, -draft)])
    port = np.column_stack([np.full(ns, -beam / 2), np.linspace(-draft, 0, ns + 1)[1:]])
    return np.vstack([side, bottom, port])


@pytest.mark.parametrize("x,y", [(1.3, -0.4), (-2.1, -0.9), (0.4, -0.05), (5.0, -1.0)])
def test_pv_integral_matches_quadrature(x, y):
    k = 0.7
    f = lambda q: math.exp(q * y) * math.cos(q * x)  # noqa: E731
    near = quad(f, 0.0, 2 * k, weight="cauchy", wvar=k, limit=400)[0]
    far = quad(lambda q: f(q) / (k - q), 2 * k, np.inf, limit=400)[0]
    assert pv_wave_integral(x, y, k) == pytest.approx(far - near, rel=1e-6, abs=1e-9)


def test_semicircle_heave_coefficients_and_zero_roll():
    r = solve_section_radiation(semicircle(1.0, 160), math.sqrt(G), (0.0, 0.0), RHO)
    a33 = r.added_mass[1, 1] / (RHO * math.pi / 2)
    b33 = r.damping[1, 1] / (RHO * r.omega * math.pi / 2)
    # Ka = 1: regression values (160 panels give 0.608 and 0.395), close to the
    # published curves from Ursell (1949); the energy test below is independent.
    assert a33 == pytest.approx(0.61, abs=0.02)
    assert b33 == pytest.approx(0.40, abs=0.02)
    # A circle rolling about its centre displaces no water.
    assert abs(r.added_mass[2, 2]) < 1e-6
    assert abs(r.damping[2, 2]) < 1e-6


@pytest.mark.parametrize("panels", [120, 240])
def test_energy_identity_and_reciprocity_on_a_box(panels):
    r = solve_section_radiation(box(30.0, 5.0, panels), 0.8644, (0.0, 2.0), RHO)
    ratio = r.energy_damping() / np.diag(r.damping)
    np.testing.assert_allclose(ratio, 1.0, rtol=0.01)
    assert r.damping[0, 2] == pytest.approx(r.damping[2, 0], rel=0.01)
    assert r.added_mass[0, 2] == pytest.approx(r.added_mass[2, 0], rel=0.01)
    assert np.all(np.diag(r.damping) > 0.0)
    assert r.flags == ()


def test_box_roll_coefficients_converge():
    coarse = solve_section_radiation(box(30.0, 5.0, 120), 0.8644, (0.0, 2.0), RHO)
    fine = solve_section_radiation(box(30.0, 5.0, 240), 0.8644, (0.0, 2.0), RHO)
    assert coarse.a44() == pytest.approx(fine.a44(), rel=0.005)
    assert coarse.b44() == pytest.approx(fine.b44(), rel=0.005)


def test_slip_velocity_peaks_at_box_corner():
    r = solve_section_radiation(box(30.0, 5.0, 240), 0.8644, (0.0, 0.0), RHO)
    slip = np.abs(r.slip_velocity("roll"))
    corner = np.argmin(np.hypot(r.panel_midpoints[:, 0] - 15.0, r.panel_midpoints[:, 1] + 5.0))
    assert abs(np.argmax(slip[: len(slip) // 2]) - corner) <= 2


def test_irregular_frequency_flag():
    k_irr = first_irregular_wavenumber(30.0, 5.0)
    r = solve_section_radiation(box(30.0, 5.0, 60), math.sqrt(0.9 * k_irr * G), (0, 0), RHO)
    assert "near_irregular_frequency" in r.flags


@pytest.mark.parametrize(
    "contour",
    [
        [[1, 0], [1, -1], [-1, -1]],
        [[1, 0], [1, -1], [0, -1.2], [-1, -1], [-1, 0.5]],
        [[-1, 0], [-1, -1], [0, -1.2], [1, -1], [1, 0]],
    ],
)
def test_bad_contours_raise(contour):
    with pytest.raises(SectionRadiationError):
        solve_section_radiation(contour, 1.0)


def test_bad_frequency_raises():
    with pytest.raises(SectionRadiationError):
        solve_section_radiation(box(2.0, 1.0, 40), 0.0)


def test_roll_resolution_and_far_field_disagreement():
    r = solve_section_radiation(box(20, 4, 56), 1.2, (0, 2))
    # The coarse midpoint pressure integral disagrees with outgoing wave energy.
    assert r.b44() == pytest.approx(2220.63, rel=.001)
    assert abs(r.b44() / r.energy_damping()[2] - 1) > .09
    assert "roll_energy_mismatch" in r.flags


def test_three_panel_box_cannot_resolve_roll():
    with pytest.raises(SectionRadiationError, match="roll"):
        solve_section_radiation([(10, 0), (10, -4), (-10, -4), (-10, 0)], .8, (0, -2))


def test_crossing_section_rejected():
    with pytest.raises(SectionRadiationError, match="intersect"):
        solve_section_radiation([(10, 0), (-10, -4), (10, -4), (-10, 0)], .8)


@pytest.mark.parametrize("fluid", [{"rho": -1025}, {"rho": 0}, {"gravity": 0}])
def test_invalid_fluid(fluid):
    with pytest.raises(SectionRadiationError):
        solve_section_radiation(box(20, 4, 56), 1.2, **fluid)
