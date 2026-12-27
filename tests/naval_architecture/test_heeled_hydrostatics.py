# ABOUTME: Validation of heeled hydrostatics (#4925): box barge closed form and exact 2-D sections,
# ABOUTME: Wigley parabolic hull analytic hydrostatics, KCS published particulars, screener wiring
"""Known-answer cases for :mod:`digitalmodel.naval_architecture.heeled_hydrostatics`.

Cases and their references:

* Box barge: KM = T/2 + B^2/(12 T); wall-sided KN = sin(phi) (KM + BM tan^2(phi) / 2) up to
  deck-edge immersion or bilge emergence (e.g. Rawson & Tupper, Basic Ship Theory, 5th ed.,
  ch. 4); beyond that an exact 2-D submerged polygon computed in this file independently of the
  production code (rotate the section, clip at a horizontal waterline, bisect the area).
  Acceptance (issue #4925): KN and KM within 0.1 % of beam.
* Wigley parabolic hull y = (B/2)(1 - xi^2)(1 - zeta^2) with L/B = 10, B/T = 1.6, the ITTC
  cooperative-test form (Kajitani et al. 1983, "The summary of the cooperative experiment on
  Wigley parabolic model in Japan", 2nd DTNSRDC Workshop on Ship Wave Resistance Computations).
  Published coefficients C_B = 0.444, C_WP = 0.667, C_M = 0.667; KB = 5T/8,
  I_T = 4 L B^3 / 105, I_L = B L^3 / 30 are hand integrations of the same equation.
* KCS (KRISO container ship), Gothenburg 2000 / Tokyo 2005 workshop grid committed in
  docs/api/cfd/cases/kcs_resistance/geometry: published L_pp = 230 m, B = 32.2 m, T = 10.8 m,
  displacement 52 030 m^3, C_B = 0.6505, LCB = -1.48 % L_pp (forward positive) at full scale.

Every test here is fast (the whole file runs in a few seconds on one core).
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture import heeled_hydrostatics as hh
from digitalmodel.naval_architecture.mesh_hydrostatics import (MeshContractError, TriMesh,
                                                               box_mesh, wigley_mesh)
from digitalmodel.naval_architecture.vessel_stability_screening import (
    HydrostaticTable, WeightItem, build_loading_condition, imo_intact_criteria,
    kn_at_displacement, solve_equilibrium)

AXES = ("forward", "port", "up")
L, B, D, T = 20.0, 10.0, 6.0, 3.0          # box: bilge emergence and deck edge both at 30.96 deg
WALL_SIDED_LIMIT_DEG = math.degrees(math.atan(min(T, D - T) / (B / 2)))


def _box(length=L, beam=B, depth=D):
    v, f = box_mesh(length, beam, depth)
    return TriMesh(v, f, units="m", axes=AXES)


@pytest.fixture(scope="module")
def box():
    return _box()


# -- independent reference: exact 2-D rectangle section at heel ------------------------------


def _clip_below(poly, h):
    """Sutherland-Hodgman: part of polygon [(Y, Z)] with Z <= h."""
    out = []
    for i, p in enumerate(poly):
        q = poly[(i + 1) % len(poly)]
        pin, qin = p[1] <= h, q[1] <= h
        if pin:
            out.append(p)
        if pin != qin:
            t = (h - p[1]) / (q[1] - p[1])
            out.append((p[0] + t * (q[0] - p[0]), h))
    return out


def _area_centroid(poly):
    a = cx = 0.0
    for i, (x0, y0) in enumerate(poly):
        x1, y1 = poly[(i + 1) % len(poly)]
        c = x0 * y1 - x1 * y0
        a += c
        cx += (x0 + x1) * c
    return a / 2.0, cx / (3.0 * a)


def _box_kn_exact(beam, depth, draft, heel_deg):
    """KN of a rectangular section, starboard-down heel, keel point K at (0, 0)."""
    phi = math.radians(heel_deg)
    s, c = math.sin(phi), math.cos(phi)
    # body (y port, z up) -> earth (Y to starboard, Z up)
    corners = [(-beam / 2, 0.0), (beam / 2, 0.0), (beam / 2, depth), (-beam / 2, depth)]
    earth = [(-y * c + z * s, y * s + z * c) for y, z in corners]
    lo, hi = min(p[1] for p in earth), max(p[1] for p in earth)
    target = beam * draft
    for _ in range(200):
        h = 0.5 * (lo + hi)
        a, _ = _area_centroid(_clip_below(earth, h))
        lo, hi = (h, hi) if abs(a) < target else (lo, h)   # the mapping reverses orientation
    return _area_centroid(_clip_below(earth, 0.5 * (lo + hi)))[1]


# -- box barge -------------------------------------------------------------------------------


def test_box_upright_row_matches_closed_form(box):
    (row,) = hh.upright_hydrostatics(box, [T], rho_t_m3=1.025)
    vol = L * B * T
    assert row.displacement_t == pytest.approx(1.025 * vol, rel=1e-12)
    km = T / 2 + B**2 / (12 * T)
    assert abs(row.km_m - km) <= 1e-3 * B          # acceptance: 0.1 % of beam
    assert row.km_m == pytest.approx(km, rel=1e-12)
    assert row.lcb_m == pytest.approx(L / 2, rel=1e-12)
    assert row.lcf_m == pytest.approx(L / 2, rel=1e-12)
    bml = L**2 / (12 * T)
    assert row.mct_t_m_per_cm == pytest.approx(1.025 * vol * bml / (100 * L), rel=1e-12)
    assert row.tpc_t_per_cm == pytest.approx(1.025 * L * B / 100, rel=1e-12)


@pytest.mark.parametrize("heel", [0.0, 2.0, 5.0, 10.0, 15.0, 20.0, 25.0, 30.0])
def test_box_kn_matches_wall_sided_formula(box, heel):
    assert heel <= WALL_SIDED_LIMIT_DEG
    p = hh.float_at(box, L * B * T, heel, lcg_m=L / 2, rho_t_m3=1.0)
    phi = math.radians(heel)
    bm = B**2 / (12 * T)
    kn = math.sin(phi) * (T / 2 + bm + 0.5 * bm * math.tan(phi) ** 2)
    assert abs(p.kn_m - kn) <= 1e-3 * B
    assert p.kn_m == pytest.approx(kn, abs=1e-9)
    assert p.trim_angle_deg == pytest.approx(0.0, abs=1e-9)


@pytest.mark.parametrize("draft", [1.5, 3.0, 4.5])
def test_box_kn_matches_exact_section_to_ninety_degrees(draft):
    box = _box()
    heels = list(range(0, 91, 5))
    table = hh.cross_curves(box, [L * B * draft], heels, rho_t_m3=1.0)
    for heel, kn in zip(heels, table.kn_m[0]):
        ref = _box_kn_exact(B, D, draft, heel)
        assert abs(kn - ref) <= 1e-3 * B, (draft, heel, kn, ref)
        assert kn == pytest.approx(ref, abs=1e-8)


def test_box_free_trim_puts_buoyancy_under_gravity():
    box = _box()
    disp = L * B * T
    lcg = L / 2 - 0.5
    (row,) = hh.upright_hydrostatics(box, [T], rho_t_m3=1.0)
    for heel in (0.0, 20.0, 45.0):
        p = hh.float_at(box, disp, heel, lcg_m=lcg, vcg_m=4.0, rho_t_m3=1.0)
        g = np.array([-L / 2 + lcg, 0.0, 4.0])
        exh = np.array([1.0, 0.0, 0.0]) - p.plane_normal[0] * p.plane_normal
        exh /= np.linalg.norm(exh)
        assert abs((p.buoyancy_centre - g) @ exh) <= 1e-9
        assert p.volume_m3 == pytest.approx(disp, rel=1e-10)
        assert p.trim_by_stern_m > 0.0          # G aft of the upright LCB: trims by the stern
    # small-angle check against the screener formula trim = W (LCB - LCG) / MCT, which takes
    # GM_L = BM_L: exact when G is at B's height (VCG = KB), scaled by BM_L / GM_L otherwise
    linear = disp * (row.lcb_m - lcg) / row.mct_t_m_per_cm / 100.0
    at_kb = hh.float_at(box, disp, 0.0, lcg_m=lcg, vcg_m=T / 2, rho_t_m3=1.0)
    assert at_kb.trim_by_stern_m == pytest.approx(linear, rel=0.01)
    bml = L**2 / (12 * T)
    high_g = hh.float_at(box, disp, 0.0, lcg_m=lcg, vcg_m=4.0, rho_t_m3=1.0)
    assert high_g.trim_by_stern_m == pytest.approx(linear * bml / (bml - (4.0 - T / 2)), rel=0.01)


def test_fixed_trim_and_port_heel_symmetry(box):
    starboard = hh.float_at(box, L * B * T, 35.0, lcg_m=L / 2, free_trim=False, rho_t_m3=1.0)
    port = hh.float_at(box, L * B * T, -35.0, lcg_m=L / 2, free_trim=False, rho_t_m3=1.0)
    assert port.kn_m == pytest.approx(-starboard.kn_m, abs=1e-10)
    assert starboard.kn_m == pytest.approx(_box_kn_exact(B, D, T, 35.0), abs=1e-8)


# -- Wigley parabolic hull -------------------------------------------------------------------

WL, WB, WT = 3.0, 0.3, 0.1875             # L/B = 10, B/T = 1.6


@pytest.fixture(scope="module")
def wigley_fine():
    v, f = wigley_mesh(WL, WB, WT, nx=120, nz=30, spacing="cosine")
    return TriMesh(v, f, units="m", axes=AXES)


@pytest.fixture(scope="module")
def wigley_coarse():
    v, f = wigley_mesh(WL, WB, WT, nx=48, nz=12, spacing="cosine")
    return TriMesh(v, f, units="m", axes=AXES)


def test_wigley_upright_matches_published_and_analytic(wigley_fine):
    (row,) = hh.upright_hydrostatics(wigley_fine, [WT], rho_t_m3=1.0)
    vol = 4.0 / 9.0 * WL * WB * WT
    i_t = 4.0 * WL * WB**3 / 105.0
    i_l = WB * WL**3 / 30.0
    rel = 2e-3                                    # stated tolerance for this tessellation
    assert row.displacement_t / (WL * WB * WT) == pytest.approx(0.444, abs=1e-3)   # C_B
    assert 100 * row.tpc_t_per_cm / (WL * WB) == pytest.approx(0.667, abs=1e-3)    # C_WP
    assert row.displacement_t == pytest.approx(vol, rel=rel)
    assert row.km_m == pytest.approx(5.0 * WT / 8.0 + i_t / vol, rel=rel)
    assert row.mct_t_m_per_cm == pytest.approx(vol * (i_l / vol) / (100 * WL), rel=rel)
    # the quad diagonals make the tessellation slightly fore-aft asymmetric
    assert row.lcb_m == pytest.approx(WL / 2, abs=2e-4 * WL)
    assert row.lcf_m == pytest.approx(WL / 2, abs=2e-4 * WL)


def test_wigley_kn_slope_at_upright_is_km(wigley_fine):
    (row,) = hh.upright_hydrostatics(wigley_fine, [WT], rho_t_m3=1.0)
    p = hh.float_at(wigley_fine, row.displacement_t, 1.0, lcg_m=WL / 2, rho_t_m3=1.0)
    assert p.kn_m / math.sin(math.radians(1.0)) == pytest.approx(row.km_m, rel=1e-3)


def test_wigley_kn_converges_with_tessellation(wigley_fine, wigley_coarse):
    vol = 4.0 / 9.0 * WL * WB * WT
    heels = [10.0, 30.0, 50.0]
    fine = hh.cross_curves(wigley_fine, [vol], heels, rho_t_m3=1.0)
    coarse = hh.cross_curves(wigley_coarse, [vol], heels, rho_t_m3=1.0)
    for a, b in zip(fine.kn_m[0], coarse.kn_m[0]):
        assert abs(a - b) <= 1e-3 * WB              # 0.1 % of beam between tessellations
    assert all(b > a for a, b in zip(fine.kn_m[0], fine.kn_m[0][1:]))


# -- KCS published hull ----------------------------------------------------------------------


@pytest.fixture(scope="module")
def kcs():
    from digitalmodel.naval_architecture.kcs_geometry import (KCS_MODEL_LPP,
                                                              build_kcs_model_surface)

    surface = build_kcs_model_surface()
    index: dict = {}
    faces = [[index.setdefault(p, len(index)) for p in tri] for tri in surface.triangles]
    v = np.array(list(index), float)
    draft = -float(v[:, 2].min())                # grid origin is on the design waterline
    v[:, 2] += draft
    # grid axes: X aft, Y starboard, Z up; midship at X = 0
    return TriMesh(v, np.array(faces), units="m", axes=("aft", "starboard", "up")), \
        draft, KCS_MODEL_LPP


def test_kcs_matches_published_displacement_and_lcb(kcs):
    from digitalmodel.naval_architecture.kcs_geometry import KCS_SCALE_RATIO

    mesh, draft, lpp = kcs
    (row,) = hh.upright_hydrostatics(mesh, [draft], x_ap=-lpp / 2, lpp=lpp, rho_t_m3=1.0)
    published_volume = 52030.0 / KCS_SCALE_RATIO**3
    assert row.displacement_t == pytest.approx(published_volume, rel=1e-3)
    assert 100 * (row.lcb_m - lpp / 2) / lpp == pytest.approx(-1.48, abs=0.01)
    assert row.displacement_t / (lpp * (32.2 / KCS_SCALE_RATIO) * draft) == \
        pytest.approx(0.6505, abs=5e-4)
    # free-trim heel: G at the upright LCB, so the upright condition is level keel
    p = hh.float_at(mesh, row.displacement_t, 10.0, lcg_m=row.lcb_m, x_ap=-lpp / 2, lpp=lpp,
                    rho_t_m3=1.0)
    assert p.kn_m / math.sin(math.radians(10.0)) == pytest.approx(row.km_m, rel=0.02)


# -- screener wiring -------------------------------------------------------------------------


def test_outputs_feed_the_stability_screener(box):
    drafts = [1.0, 2.0, 3.0, 4.0]
    table = hh.hydrostatic_table(box, drafts, lpp=L)
    assert isinstance(table, HydrostaticTable)
    disps = [r.displacement_t for r in table.rows]
    heels = [0.0, 10.0, 20.0, 30.0, 40.0, 50.0, 60.0]
    kn = hh.cross_curves(box, disps, heels)
    assert kn.kn_at(disps[1]) == kn_at_displacement(list(kn.heel_deg), list(kn.displacements_t),
                                                    [list(r) for r in kn.kn_m], disps[1])
    cond = build_loading_condition("box", [WeightItem("lightship", 500.0, 2.5, L / 2)])
    eq = solve_equilibrium(cond, table, lbp_m=L)
    assert eq.trim_m == pytest.approx(0.0, abs=1e-9)
    curve = kn.gz_curve(cond.displacement_t, cond.kg_fluid_m)
    results = imo_intact_criteria(curve, eq.gm_fluid_m)
    assert len(results) == 6
    # GZ slope at the origin equals GM from the table
    assert curve.gz_at(10.0) / math.sin(math.radians(10.0)) == pytest.approx(
        eq.gm_fluid_m + 0.5 * (eq.km_m - eq.draft_m / 2) * math.tan(math.radians(10.0))**2,
        rel=1e-6)                                   # wall-sided box, linear KN between rows
    exported = kn.to_dict()
    assert exported["kn_m"] == [list(r) for r in kn.kn_m]


# -- fail closed -----------------------------------------------------------------------------


def test_open_and_inverted_meshes_are_refused():
    v, f = box_mesh(L, B, D)
    with pytest.raises(MeshContractError):
        TriMesh(v, f[:-1], units="m", axes=AXES)          # open: one face missing
    with pytest.raises(MeshContractError):
        TriMesh(v, f[:, ::-1], units="m", axes=AXES)      # inverted normals
    with pytest.raises(MeshContractError):
        hh.section_at((v, f), [0.0, 0.0, 1.0], T)         # not a validated TriMesh


def test_bad_conditions_are_refused(box):
    with pytest.raises(MeshContractError, match="enclosed volume"):
        hh.float_at(box, L * B * D, 0.0, lcg_m=L / 2, rho_t_m3=1.0)
    with pytest.raises(MeshContractError):
        hh.float_at(box, L * B * T, 95.0, lcg_m=L / 2)
    with pytest.raises(MeshContractError):
        hh.float_at(box, -1.0, 0.0, lcg_m=L / 2)
    with pytest.raises(MeshContractError):
        hh.upright_hydrostatics(box, [D + 1.0])            # does not cut the hull
    with pytest.raises(MeshContractError):
        hh.cross_curves(box, [400.0, 300.0], [0.0, 10.0])  # not increasing


def test_level_trim_needs_restoring_slope():
    # KB + BM_L - KG = 1.5 + 100/36 - 5 = -0.7222 m.
    with pytest.raises(MeshContractError, match="stable"):
        hh.float_at(_box(10, 12, 6), 360, 0, lcg_m=5, vcg_m=5, rho_t_m3=1)


def test_cut_between_pontoons_retains_only_one_closed_body():
    v, f = box_mesh(20, 2, 4)
    mesh = TriMesh(np.vstack((v - [0, 4, 0], v + [0, 4, 0])),
                   np.vstack((f, f + len(v))), units="m", axes=AXES)
    sec = hh.section_at(mesh, [0, 1, 0], 0)
    assert sec.volume_m3 == pytest.approx(20 * 2 * 4)
    assert sec.buoyancy_centre == pytest.approx([0, -4, 2])


def test_trim_is_difference_of_keel_drafts(box):
    def fixed(heel):
        return hh.float_at(box, 600, heel, lcg_m=10, rho_t_m3=1,
                           free_trim=False, trim_angle_deg=2)

    # Solve z(x) at the two perpendiculars on the inclined plane.
    assert fixed(30).trim_by_stern_m == pytest.approx(-20 * math.tan(math.radians(2))
                                                     / math.cos(math.radians(30)))
    assert math.isinf(fixed(90).trim_by_stern_m)


@pytest.mark.parametrize("kg", [True, math.nan])
def test_gz_requires_real_finite_kg(box, kg):
    table = hh.cross_curves(box, [600], [0, 30], lcg_m=10, rho_t_m3=1)
    pos = table.positions[0][1]
    assert pos.gz_m(5) == pytest.approx(-0.12962963)
    with pytest.raises(ValueError, match="kg"):
        pos.gz_m(kg)
    with pytest.raises(ValueError, match="kg"):
        table.gz_curve(600, kg)


def test_free_trim_requires_boolean(box):
    with pytest.raises(ValueError, match="free_trim"):
        hh.cross_curves(box, [600], [0], lcg_m=9.5, rho_t_m3=1, free_trim="false")
