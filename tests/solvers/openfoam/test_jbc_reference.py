"""JBC reference data and reductions: the published values are carried
verbatim, and every derived value reproduces from them."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.solvers.openfoam import jbc_reference as jr


def test_condition_is_self_consistent():
    u, lpp = jr.CONDITION["velocity_m_s"], jr.HULL["lpp_m"]
    assert u / math.sqrt(jr.CONDITION["g_m_s2"] * lpp) == pytest.approx(0.142, abs=5e-4)
    assert u * lpp / jr.CONDITION["nu_m2_s"] == pytest.approx(7.46e6, rel=2e-3)
    assert jr.HULL["wetted_surface_m2"] == pytest.approx(12.2206, rel=1e-4)
    # Cb from the published volume and the model particulars
    cb = jr.HULL["displacement_m3"] / (lpp * jr.HULL["beam_m"] * jr.HULL["draft_m"])
    assert cb == pytest.approx(jr.HULL["cb"], abs=5e-4)


def test_ittc57_split_of_the_measured_total():
    comp = jr.reference_components()
    assert comp["cf0"] == pytest.approx(0.075 / (math.log10(7.46e6) - 2) ** 2)
    assert comp["cv"] == pytest.approx(1.314 * comp["cf0"])
    assert comp["ct"] == pytest.approx(comp["cv"] + comp["cw"])
    assert comp["cr"] == pytest.approx(comp["ct"] - comp["cf0"])
    assert 0 < comp["cw"] < 0.1 * comp["ct"]  # low Froude, full form


def test_percent_difference_sign():
    assert jr.percent_difference(0.95, 1.0) == pytest.approx(-5.0)
    with pytest.raises(ValueError):
        jr.percent_difference(1.0, 0.0)


def test_thrust_identity_hits_table_points_and_interpolates():
    assert jr.thrust_identity_j(0.2214) == pytest.approx(0.40)
    j = jr.thrust_identity_j(0.217)
    assert 0.40 < j < 0.45
    with pytest.raises(ValueError):
        jr.thrust_identity_j(0.5)


def test_derived_self_propulsion_balances_and_is_plausible():
    d = jr.derived_self_propulsion()
    # The published point satisfies T = R_T(SP) - SFC to within 1 %.
    assert abs(d["balance_residual_n"]) / d["thrust_n"] < 0.015
    assert 0.1 < d["t"] < 0.3
    assert 0.3 < d["w_t"] < 0.6


def test_attitude_reproduces_nmri_dippings():
    lpp, draft = jr.HULL["lpp_m"], jr.HULL["draft_m"]
    # FP and AP on the waterline plus a keel point at midship
    pts = np.array([[lpp, 0.0, draft], [0.0, 0.0, draft], [lpp / 2, 0.0, 0.0]])
    moved, att = jr.attitude_transform(pts)
    wl_static = draft + att.lift_m
    dip_fp = wl_static - moved[0, 2]
    dip_ap = wl_static - moved[1, 2]
    assert dip_fp == pytest.approx(0.0123, abs=2e-4)   # 12.3 mm
    assert dip_ap == pytest.approx(-0.0003, abs=2e-4)  # -0.3 mm
    assert att.waterline_z_m == pytest.approx(wl_static)
    assert moved[:, 2].min() == pytest.approx(0.0)


def test_workshop_frame_follows_the_hull():
    pts = np.array([[jr.HULL["lpp_m"] * (1 - 0.9843), 0.0, 0.1]])
    _, att = jr.attitude_transform(np.vstack([pts, [[jr.HULL["lpp_m"], 0, 0]]]))
    z_wl = (0.1 - jr.HULL["draft_m"]) / jr.HULL["lpp_m"]
    via_frame = jr.workshop_to_case([0.9843], [0.0], [z_wl], att)
    moved, _ = jr.attitude_transform(np.vstack([pts, [[jr.HULL["lpp_m"], 0, 0]]]))
    assert via_frame[0] == pytest.approx(moved[0], abs=1e-12)


def test_circumferential_mean_of_a_radial_field():
    g = np.linspace(-1, 1, 81)
    y, z = np.meshgrid(g, g)
    u = np.hypot(y, z) ** 2
    m = jr.circumferential_mean(y.ravel(), z.ravel(), u.ravel(), (0.0, 0.0), [0.25, 0.5, 1.5])
    assert m[0] == pytest.approx(0.0625, rel=0.03)
    assert m[1] == pytest.approx(0.25, rel=0.02)
    assert math.isnan(m[2])  # outside the sampled plane
