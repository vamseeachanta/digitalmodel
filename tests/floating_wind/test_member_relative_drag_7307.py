"""Relative-velocity member drag with surge-pitch coupling (#7307).

Comparators are closed-form strip-theory integrals, by hand, on a synthetic
uniform column (diameter D, draft L, k = 0.5 rho Cd), and the diagonal
damping already pinned for the OC3, barge and TLP members. A brute-force
midpoint sum over the OC3 members is an independent second integration.

Closed forms for the uniform column over z in [-L, 0], v_r = U - (u + q z):
  surge only:           F = -k D L u|u|,          M = +k D u|u| L^2 / 2
  pitch only:           F = +k D q|q| L^3 / 3,    M = -k D q|q| L^4 / 4
  uniform current U:    F = +k D L U|U|,          M = -k D U|U| L^2 / 2
  u = 1, q = 0.1, L = 20: v_r = -(1 + 0.1 z) changes sign at z = -10;
                        F = 0 (odd in w = 1 + 0.1 z), M = -k D / (2 q^2) = -50 k D
"""

import copy

import pytest

from digitalmodel.floating_wind import iti_barge_orcaflex_spec as barge
from digitalmodel.floating_wind import mit_nrel_tlp_orcaflex_spec as tlp
from digitalmodel.floating_wind import oc3_orcaflex_spec as oc3
from digitalmodel.floating_wind.member_relative_drag import member_relative_drag_load
from digitalmodel.floating_wind.oc3_orcaflex_spec import member_quadratic_damping

RHO, CD, D, L = 1.025, 0.6, 10.0, 20.0
K = 0.5 * RHO * CD


def _column(cd=CD, d=D, draft=L, top=10.0):
    return {"hydrodynamics": {
        "member_simple_coefficients": {"value": {"SimplCd": cd, "SimplAxCd": 0.0, "SimplCdMG": 0.0}},
        "member_joints": {"value": [[1, 0.0, 0.0, -draft], [2, 0.0, 0.0, top]]},
        "member_property_sets": {"value": [[1, d]]},
        "members": {"value": [[1, 1, 2, 1, 1]]},
    }}


def _load(data=None, **kw):
    return member_relative_drag_load(data or _column(), RHO, **kw)


def test_surge_only_matches_closed_form_and_diagonal_damping():
    r = _load(surge_velocity=1.5)
    assert r["surge_force_kN"] == pytest.approx(-K * D * L * 2.25, rel=1e-12)
    assert r["pitch_moment_kNm"] == pytest.approx(K * D * 2.25 * L ** 2 / 2, rel=1e-12)
    assert r["departure_kN"] == pytest.approx(0.0, abs=1e-9)
    # the diagonal form drops the moment a surge velocity makes about the origin
    assert r["diagonal_pitch_moment_kNm"] == 0.0
    assert r["departure_kNm"] == pytest.approx(K * D * 2.25 * L ** 2 / 2, rel=1e-12)


def test_pitch_only_matches_closed_form_and_diagonal_damping():
    r = _load(pitch_rate=0.05)
    qq = 0.05 * 0.05
    assert r["pitch_moment_kNm"] == pytest.approx(-K * D * qq * L ** 4 / 4, rel=1e-12)
    assert r["departure_kNm"] == pytest.approx(0.0, abs=1e-6)
    assert r["surge_force_kN"] == pytest.approx(K * D * qq * L ** 3 / 3, rel=1e-12)
    assert r["diagonal_surge_force_kN"] == 0.0


def test_uniform_current_on_fixed_hull_matches_closed_form():
    r = _load(fluid_velocity=-0.8)
    assert r["surge_force_kN"] == pytest.approx(-K * D * L * 0.64, rel=1e-12)
    assert r["pitch_moment_kNm"] == pytest.approx(K * D * 0.64 * L ** 2 / 2, rel=1e-12)
    # the diagonal form gives no load on a hull at rest in a current
    assert r["diagonal_surge_force_kN"] == 0.0 and r["diagonal_pitch_moment_kNm"] == 0.0


def test_sign_change_inside_the_column_matches_closed_form():
    r = _load(surge_velocity=1.0, pitch_rate=0.1)
    assert r["surge_force_kN"] == pytest.approx(0.0, abs=1e-9)
    assert r["pitch_moment_kNm"] == pytest.approx(-50.0 * K * D, rel=1e-12)
    # diagonal: -B11 u|u| = -k D L and -B55 q|q| = -k D L^4 / 4 x 0.01
    assert r["diagonal_surge_force_kN"] == pytest.approx(-K * D * L, rel=1e-12)
    assert r["diagonal_pitch_moment_kNm"] == pytest.approx(-K * D * L ** 4 / 4 * 0.01, rel=1e-12)


def test_hull_moving_with_the_current_carries_no_drag():
    r = _load(surge_velocity=0.7, fluid_velocity=0.7)
    assert r["surge_force_kN"] == 0.0 and r["pitch_moment_kNm"] == 0.0


def test_reversing_every_velocity_reverses_the_load():
    profile = [(-30.0, 0.2), (-5.0, 0.9), (0.0, 1.1)]
    a = _load(surge_velocity=0.4, pitch_rate=-0.03, fluid_velocity=profile)
    b = _load(surge_velocity=-0.4, pitch_rate=0.03,
              fluid_velocity=[(z, -v) for z, v in profile])
    assert b["surge_force_kN"] == pytest.approx(-a["surge_force_kN"], rel=1e-12)
    assert b["pitch_moment_kNm"] == pytest.approx(-a["pitch_moment_kNm"], rel=1e-12)


def test_linear_shear_profile_matches_closed_form():
    # U = 1 + 0.02 z (1.0 at z = 0, 0.6 at z = -20), hull at rest: v_r > 0 throughout
    # F = k D int (1 + 0.02 z)^2 dz = k D [L - 0.02 L^2 + 0.0004 L^3 / 3]
    r = _load(fluid_velocity=[(-L, 0.6), (0.0, 1.0)])
    exact = K * D * (L - 0.02 * L ** 2 + 0.0004 * L ** 3 / 3)
    assert r["surge_force_kN"] == pytest.approx(exact, rel=1e-12)


def _midpoint(data, rho, u, q, fluid, n=4000):
    k, segments = oc3.vertical_member_segments(data, rho)
    force = moment = 0.0
    for z1, d1, z2, d2 in segments:
        if z2 < z1:
            z1, d1, z2, d2 = z2, d2, z1, d1
        top = min(z2, 0.0)
        if top <= z1:
            continue
        h = (top - z1) / n
        for i in range(n):
            z = z1 + (i + 0.5) * h
            d = d1 + (d2 - d1) * (z - z1) / (z2 - z1)
            v = fluid - (u + q * z)
            f = k * d * abs(v) * v * h
            force += f
            moment += z * f
    return force, moment


def test_oc3_coupled_load_agrees_with_an_independent_midpoint_sum():
    basis, data = oc3.load_sources()
    rho = basis["environment"]["water_density"]["value"] / 1000.0
    r = member_relative_drag_load(data, rho, surge_velocity=0.5, pitch_rate=0.01,
                                  fluid_velocity=0.3)
    force, moment = _midpoint(data, rho, 0.5, 0.01, 0.3)
    assert r["surge_force_kN"] == pytest.approx(force, rel=1e-5)
    assert r["pitch_moment_kNm"] == pytest.approx(moment, rel=1e-5)


def test_oc3_surge_only_force_equals_the_spec_damping_term():
    basis, data = oc3.load_sources()
    rho = basis["environment"]["water_density"]["value"] / 1000.0
    b = member_quadratic_damping(data, rho)
    r = member_relative_drag_load(data, rho, surge_velocity=-0.6)
    assert r["surge_force_kN"] == pytest.approx(b[0] * 0.36, rel=1e-12)
    # and pitch only gives the spec's B55 term
    r = member_relative_drag_load(data, rho, pitch_rate=0.02)
    assert r["pitch_moment_kNm"] == pytest.approx(-b[4] * 0.0004, rel=1e-10)


@pytest.mark.parametrize("module, cd, d, h", [
    (barge, 1.0, 45.1352, 4.0),
    (tlp, 0.6, 18.0, 47.89),
])
def test_barge_and_tlp_current_load_matches_hand_value(module, cd, d, h):
    # single vertical member, bottom joint at -h, to still water: F = k D h U|U|
    _, data = module.load_sources()
    r = member_relative_drag_load(data, 1.025, fluid_velocity=0.5,
                                  axial_drag="omit", marine_growth_depths=0)
    k = 0.5 * 1.025 * cd
    assert r["surge_force_kN"] == pytest.approx(k * d * h * 0.25, rel=1e-12)
    assert r["pitch_moment_kNm"] == pytest.approx(-k * d * 0.25 * h ** 2 / 2, rel=1e-12)


def test_inputs_are_checked():
    with pytest.raises(ValueError, match="does not cover"):
        _load(fluid_velocity=[(-10.0, 0.5), (0.0, 0.5)])
    with pytest.raises(ValueError, match="strictly increasing"):
        _load(fluid_velocity=[(0.0, 0.5), (-30.0, 0.5)])
    with pytest.raises(ValueError):
        _load(surge_velocity=float("nan"))
    with pytest.raises(ValueError, match="number or a list"):
        _load(fluid_velocity="fast")
    data = _column()
    data["hydrodynamics"]["member_joints"]["value"][0][1] = 3.0
    with pytest.raises(ValueError, match="not on the vertical hull axis"):
        _load(data)


def test_dry_member_part_adds_nothing():
    a = _load(_column(top=10.0), surge_velocity=0.5, pitch_rate=0.01)
    b = _load(_column(top=40.0), surge_velocity=0.5, pitch_rate=0.01)
    assert a["surge_force_kN"] == b["surge_force_kN"]
    assert a["pitch_moment_kNm"] == b["pitch_moment_kNm"]


def test_shared_parser_keeps_the_diagonal_damping_unchanged():
    basis, data = oc3.load_sources()
    rho = basis["environment"]["water_density"]["value"] / 1000.0
    k, segments = oc3.vertical_member_segments(copy.deepcopy(data), rho)
    assert k == pytest.approx(0.5 * rho * data["hydrodynamics"]["member_simple_coefficients"]
                              ["value"]["SimplCd"], rel=1e-15)
    assert len(segments) == len(data["hydrodynamics"]["members"]["value"])


def test_oc3_worked_example_surge_and_pitch_together():
    """OC3 members, hull at u = 0.5 m/s and q = 0.01 rad/s in still water.

    Engine values, cross-checked by the midpoint sum above (rel 1e-5). The
    coupled surge force is +22.498 kN against -84.931 kN from the diagonal
    damping: the pitch rate reverses the relative velocity on the deep part of
    the spar, so the diagonal form has the wrong sign for this motion.
    """
    basis, data = oc3.load_sources()
    rho = basis["environment"]["water_density"]["value"] / 1000.0
    r = member_relative_drag_load(data, rho, surge_velocity=0.5, pitch_rate=0.01)
    assert r["surge_force_kN"] == pytest.approx(22.497684, rel=1e-6)
    assert r["pitch_moment_kNm"] == pytest.approx(-3242.842464, rel=1e-6)
    assert r["diagonal_surge_force_kN"] == pytest.approx(-84.9315, rel=1e-9)
    assert r["diagonal_pitch_moment_kNm"] == pytest.approx(-14984.213886, rel=1e-9)
    force, moment = _midpoint(data, rho, 0.5, 0.01, 0.0)
    assert r["surge_force_kN"] == pytest.approx(force, rel=1e-5)
    assert r["pitch_moment_kNm"] == pytest.approx(moment, rel=1e-5)
