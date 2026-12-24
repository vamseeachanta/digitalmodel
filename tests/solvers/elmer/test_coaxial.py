"""Elmer concentric-cylinder check against the closed-form Laplace solution."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.solvers.elmer.coaxial import (
    coaxial_current_density,
    coaxial_current_per_length,
    coaxial_potential,
    elmer_available,
    solve_coaxial,
)

# r_i = 0.1 m, r_o = 1.0 m, V_i = 1 V, V_o = 0 V, sigma = 4 S/m.
CASE = (0.1, 1.0, 1.0, 0.0)
SIGMA = 4.0


def test_closed_form_values_by_hand():
    # V = 1 - ln(r/0.1)/ln(10): 1 at r_i, 0.5 at sqrt(0.1) m, 0 at r_o.
    radii = [0.1, math.sqrt(0.1), 1.0]
    assert coaxial_potential(radii, *CASE) == pytest.approx([1.0, 0.5, 0.0], abs=1e-12)
    # J_r(1 m) = 4 / ln(10) = 1.737177927 A/m^2; ten times that at r_i.
    j = coaxial_current_density([0.1, 1.0], *CASE, SIGMA)
    assert j == pytest.approx([17.37177927, 1.737177927], rel=1e-9)
    # I' = 2 pi 4 / ln(10) = 10.91501083 A/m, equal to 2 pi r J_r at every r.
    assert coaxial_current_per_length(*CASE, SIGMA) == pytest.approx(10.91501083, rel=1e-9)
    assert 2 * math.pi * 0.1 * j[0] == pytest.approx(10.91501083, rel=1e-9)


def test_numpy_integer_and_empty_inputs():
    r = np.array([1, 2], dtype=np.int32)
    v = coaxial_potential(r, np.int32(1), np.int64(2), np.int32(5), 0)
    assert v == pytest.approx([5.0, 0.0])
    assert coaxial_potential([], *CASE).size == 0


BAD_SCALARS = [
    math.nan, math.inf, True, np.bool_(False), None, 1 + 0j, "1.0",
    datetime.timedelta(1), datetime.datetime(2026, 1, 1),
]


@pytest.mark.parametrize("bad", BAD_SCALARS)
@pytest.mark.parametrize("slot", range(5))
def test_every_scalar_input_refuses_bad_values(bad, slot):
    args = [*CASE, SIGMA]
    args[slot] = bad
    with pytest.raises((TypeError, ValueError)):
        coaxial_current_density(0.5, *args)
    if slot < 4:
        with pytest.raises((TypeError, ValueError)):
            coaxial_potential(0.5, *args[:4])


@pytest.mark.parametrize("bad", [
    [0.5, math.nan], [0.5, True], [0.5, None], [0.5 + 1j], ["0.5"],
    np.array([1], dtype="timedelta64[s]"), np.ma.masked_array([0.5, 0.6], mask=[0, 1]),
    [0.05], [1.5],
])
def test_radii_refuse_bad_or_out_of_range_values(bad):
    with pytest.raises((TypeError, ValueError)):
        coaxial_potential(bad, *CASE)
    with pytest.raises((TypeError, ValueError)):
        coaxial_current_density(bad, *CASE, SIGMA)


@pytest.mark.parametrize("r_i, r_o, sigma", [(1.0, 1.0, 4.0), (2.0, 1.0, 4.0),
                                             (0.0, 1.0, 4.0), (0.1, 1.0, 0.0),
                                             (0.1, 1.0, -4.0)])
def test_domain_limits(r_i, r_o, sigma):
    with pytest.raises(ValueError):
        coaxial_current_per_length(r_i, r_o, 1.0, 0.0, sigma)


@pytest.mark.parametrize("kwargs", [
    {"mesh_size": 0.2}, {"mesh_size": 0.0}, {"mesh_size": math.nan},
    {"mesh_size": True}, {"divisions": True}, {"divisions": 2.0},
    {"divisions": 0}, {"conductivity": None},
])
def test_solver_refuses_bad_inputs_before_running(kwargs, tmp_path):
    args = dict(conductivity=SIGMA, workdir=tmp_path, mesh_size=0.02, divisions=10)
    args.update(kwargs)
    with pytest.raises((TypeError, ValueError)):
        solve_coaxial(*CASE, **args)
    assert not any(tmp_path.iterdir())


@pytest.mark.skipif(not elmer_available(), reason="Elmer FEM or gmsh not installed")
def test_elmer_matches_closed_form_within_two_percent(tmp_path):
    result = solve_coaxial(*CASE, SIGMA, tmp_path, mesh_size=0.02, divisions=20)
    r = result["r"]
    assert r[0] == pytest.approx(0.1) and r[-1] == pytest.approx(1.0) and r.size == 21
    exact_v = coaxial_potential(r, *CASE)
    # Potential error relative to the 1 V drop.
    assert np.max(np.abs(result["potential"] - exact_v)) < 0.02 * 1.0
    # Interior current density; the electrode nodes carry gradient-averaging error.
    exact_j = coaxial_current_density(r[1:-1], *CASE, SIGMA)
    assert np.max(np.abs(result["current_density"][1:-1] / exact_j - 1)) < 0.02
    exact_i = coaxial_current_per_length(*CASE, SIGMA)
    assert result["current_per_length"] == pytest.approx(exact_i, rel=0.02)


# Inputs the scalar guards accept but whose ln(r_o/r_i), V_o - V_i or
# sigma (V_i - V_o) overflow a float; before the fix these returned 0.0 or NaN.
@pytest.mark.parametrize("call", [
    lambda: coaxial_current_per_length(5e-324, 1.0, 1, 0, 4),
    lambda: coaxial_current_per_length(0.1, 1e308, 1, 0, 4),
    lambda: coaxial_current_per_length(0.1, 1.0, 1, 0, 1e308),
    lambda: coaxial_current_per_length(0.1, 1.0, 1e308, -1e308, 4),
    lambda: coaxial_current_density(0.5, 1e-300, 1e10, 1, 0, 4),
    lambda: coaxial_current_density(0.1, 0.1, 1.0, 1, 0, 1e308),
    lambda: coaxial_potential([0.5, 1.0], 5e-324, 1.0, 1, 0),
    lambda: coaxial_potential([0.5, 1e308], 0.1, 1e308, 1, 0),
    lambda: coaxial_potential([0.1, 1.0], 0.1, 1.0, 1e308, -1e308),
    lambda: solve_coaxial(5e-324, 1.0, 1, 0, 4, "unused", 5e-324),
])
def test_overflowing_inputs_are_refused(call):
    with pytest.raises(ValueError, match="fit in a float"):
        call()


def test_large_but_representable_values_stay_finite():
    # V span 1e308 V with ln(r_o/r_i) = 700: V = V_i + span * fraction, no overflow.
    r_o = 0.1 * math.exp(700.0)
    v = coaxial_potential([0.1, 0.1 * math.exp(350.0), r_o], 0.1, r_o, 1e308, 0.0)
    assert v == pytest.approx([1e308, 0.5e308, 0.0], rel=1e-12)
    # Smallest gap: r_o = nextafter(r_i); I' = 2 pi 4 / ln(1 + 2.22e-16) = 1.13e17 A/m.
    r_o = np.nextafter(1.0, 2.0)
    assert coaxial_current_per_length(1.0, r_o, 1, 0, 4) == pytest.approx(
        2 * math.pi * 4 / math.log1p(2.0**-52), rel=1e-12)
