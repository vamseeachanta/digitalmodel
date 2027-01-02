"""F41: the natural-period result states that its yaw is uncoupled (#7105, revision X).

``natural_periods`` reports yaw from K66 = omega^2 (M66 + A66(omega)) alone.
The result now carries ``yaw_coupling``: the yaw column of M + A(omega) and of
K at the yaw frequency, and a note when any of them couples yaw to another
degree of freedom. Hull: the revision V (H29) synthetic hull, centre of mass
(3, 0, -8) m, so the rigid mass matrix has M26 = m c_x and M46 = -m c_x c_z.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.floating_wind.fowt_static_checks import natural_periods
from tests.floating_wind.test_fowt_natural_periods_7105 import MASS
from tests.floating_wind.test_fowt_natural_periods_frequency_7105 import (
    hand_periods,
    model_and_data,
)


def test_offset_centre_gives_a_coupling_note():
    model, data, _ = model_and_data()
    out = natural_periods(model, data, np.zeros(6))
    yc = out["yaw_coupling"]
    assert yc["basis"] == "uncoupled"
    # Rigid terms with c = (3, 0, -8) m; the H29 table has no yaw added-mass coupling.
    assert yc["mass_terms"]["M26"] == pytest.approx(MASS * 3.0, rel=1e-12)
    assert yc["mass_terms"]["M46"] == pytest.approx(-MASS * 3.0 * -8.0, rel=1e-12)
    assert yc["mass_terms"]["M16"] == 0.0
    assert yc["coupled_terms"] == ["M26", "M46"]
    assert "uncoupled" in yc["note"] and "M26" in yc["note"]
    # The note names the size of what is left out on this hull (0.085 %, H29 comparator).
    gap = hand_periods()["yaw_coupled"] / out["periods"]["yaw"] - 1.0
    assert gap == pytest.approx(8.47e-4, abs=5e-6)


def test_centred_hull_has_no_coupling_note():
    model, data, _ = model_and_data(cog=(0.0, 0.0, -8.0))
    yc = natural_periods(model, data, np.zeros(6))["yaw_coupling"]
    assert yc["coupled_terms"] == []
    assert yc["note"] is None
    assert all(math.isfinite(v) for v in yc["stiffness_terms"].values())


@pytest.mark.parametrize("i,j", [(0, 5), (1, 1)])
def test_missing_yaw_term_or_reference_cannot_pass_as_uncoupled(i, j):
    model, data, _ = model_and_data(cog=(0.0, 0.0, -8.0))
    zero = data["hydrodynamics"]["added_mass_zero_frequency_nondimensional"]["value"]
    zero[i][j] = zero[j][i] = math.nan
    with pytest.raises(ValueError, match="finite"):
        natural_periods(model, data, np.zeros(6))


def test_periods_are_unchanged_by_the_note():
    model, data, _ = model_and_data()
    got = natural_periods(model, data, np.zeros(6))["periods"]
    assert got["yaw"] == pytest.approx(128.155639, rel=1e-6)  # H29 pinned value


def _cancelling_model():
    """H29 with the lines shifted 0.5 m in x, and the centre of mass and Izz set so
    that the sway, roll and yaw entries of the yaw column of K - w^2 (M + A) are
    zero at 128 s: M26 = m c_x = K26 / w^2, M46 = -m c_x c_z = K46 / w^2 and
    w^2 (M66 + A66) = K66. The H29 table has A26 = A46 = 0 (the second reader's
    cancellation case for #8210)."""
    from digitalmodel.floating_wind import fowt_static_checks as fs

    model, data, _ = model_and_data()
    model.fairleads[:, 0] += 0.5
    model.anchors[:, 0] += 0.5
    k = fs.mooring_stiffness(model, np.zeros(6))
    omega = 2 * math.pi / 128.0
    a = fs.added_mass_function(data, model.rho)(omega)
    x = k[1, 5] / (omega**2 * model.mass)
    model.cog = np.array([x, 0.0, -k[3, 5] / k[1, 5]])
    model.inertia_cg[2, 2] = k[5, 5] / omega**2 - a[5, 5] - model.mass * x**2
    return model, data, omega


def test_listed_terms_can_cancel_so_the_note_says_may_differ():
    from digitalmodel.floating_wind import fowt_static_checks as fs

    model, data, omega = _cancelling_model()
    out = natural_periods(model, data, np.zeros(6))
    yc = out["yaw_coupling"]
    assert yc["coupled_terms"] == ["M26", "M46", "K26", "K46"]
    # The lateral yaw column of the dynamic stiffness is zero to round-off ...
    k = out["mooring_stiffness"] + fs._hydro6(model)
    dynamic = k - omega**2 * (fs.rigid_mass_matrix(model)
                              + fs.added_mass_function(data, model.rho)(omega))
    assert np.max(np.abs(dynamic[[1, 3, 5], 5])) < 1e-6 * abs(k[5, 5])
    # ... so pure yaw is a sway-roll-yaw mode and the periods agree.
    assert out["periods"]["yaw"] == pytest.approx(128.0, abs=1e-9)
    assert yc["coupled_periods"]["yaw"] == pytest.approx(out["periods"]["yaw"], abs=1e-9)
    assert "may differ" in yc["note"]
    assert "mode differs" not in yc["note"]


def test_offset_note_says_may_differ():
    model, data, _ = model_and_data()
    note = natural_periods(model, data, np.zeros(6))["yaw_coupling"]["note"]
    assert "coupled mode may differ" in note


@pytest.mark.parametrize("iterations", [
    np.timedelta64(50), np.bool_(True), np.float64(math.nan), 50 + 0j, 50.0, np.int64(0),
])
def test_iterations_domain_is_a_positive_integer(iterations):
    model, data, _ = model_and_data()
    with pytest.raises(ValueError, match="iterations"):
        natural_periods(model, data, np.zeros(6), iterations=iterations)


def test_numpy_integer_iterations_accepted():
    model, data, _ = model_and_data()
    got = natural_periods(model, data, np.zeros(6), iterations=np.int32(50))["periods"]
    assert got["yaw"] == pytest.approx(128.155639, rel=1e-6)


@pytest.mark.parametrize("q0", [
    [np.timedelta64(0)] + [0.0] * 5,
    [np.bool_(False)] + [0.0] * 5,
    [math.nan] + [0.0] * 5,
    [None] * 6,
    [0j] * 6,
    ["0"] * 6,
    np.ma.masked_array(np.zeros(6), mask=[1, 0, 0, 0, 0, 0]),
    np.zeros(5),
])
def test_q0_domain_is_six_finite_reals(q0):
    model, data, _ = model_and_data()
    with pytest.raises(ValueError, match="q0"):
        natural_periods(model, data, q0)


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_yaw_coupling_names_a_non_finite_entry(bad):
    from digitalmodel.floating_wind.fowt_static_checks import _yaw_coupling

    mass = np.eye(6)
    mass[1, 5] = bad
    with pytest.raises(ValueError, match="M26 must be finite"):
        _yaw_coupling(mass, np.eye(6))


@pytest.mark.parametrize("matrix", [
    np.eye(6, dtype=bool), np.eye(6) + 0j, np.eye(6).astype("m8[s]"), np.eye(5),
    np.ma.masked_array(np.eye(6), mask=np.eye(6, dtype=bool)),
])
def test_yaw_coupling_refuses_non_real_matrices(matrix):
    from digitalmodel.floating_wind.fowt_static_checks import _yaw_coupling

    with pytest.raises((TypeError, ValueError)):
        _yaw_coupling(matrix, np.eye(6))
