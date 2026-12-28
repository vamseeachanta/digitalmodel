# ABOUTME: Validation of lost-buoyancy compartment flooding (#4929): box barge closed forms, exact
# ABOUTME: prism references for end and wing damage, a published bilging example, added-weight check
"""Known-answer cases for :mod:`digitalmodel.naval_architecture.compartment_flooding`.

* Box barge, full-breadth midship compartment, permeability mu: lost buoyancy gives
  T' = T L / (L - mu l), KB' = T' / 2, BM' = (L - mu l) B^3 / (12 L B T) = B^2 / (12 T'),
  no trim (e.g. Rawson & Tupper, Basic Ship Theory, 5th ed., ch. 5, "lost buoyancy").
  Within the wall-sided range GZ = sin(phi) (GM' + BM' tan^2(phi) / 2).
* Published worked example (knowledgeofsea.com, "Damage stability", box-shaped vessel):
  L = 120 m, B = 15 m, T = 6 m, KG = 4.2 m, 18 m full-breadth compartment bilged.
  Printed answers: sinkage 1.059 m, new draft 7.059 m, KB 3.529 m, BM 2.656 m, KM 6.185 m,
  GM 1.985 m (three decimals). Depth is not printed; 12 m is used, which keeps the deck dry.
  No public worked example of a damaged GZ curve was found; the GZ checks use the wall-sided
  closed form and the exact references below.
* End and wing compartments: the damaged body is a vertical prism over the intact plan
  region, so volume and centroid at any planar waterline are exact polynomial integrals.
  They are evaluated here with Gauss-Legendre quadrature (exact for these degrees) and the
  equilibrium (volume, B and G on one vertical) is solved with scipy, independently of the
  production clipper.
* Added weight versus lost buoyancy: same final waterplane; GM differs and
  W GM_lb = W' GM_aw (equal righting moment).
"""

from __future__ import annotations

import math
import warnings

import numpy as np
import pytest
from scipy.optimize import fsolve

from digitalmodel.naval_architecture import compartment_flooding as cf
from digitalmodel.naval_architecture import heeled_hydrostatics as hh
from digitalmodel.naval_architecture.damage_stability_screening import (
    DamageCriteria, added_weight_equilibrium)
from digitalmodel.naval_architecture.mesh_hydrostatics import (MeshContractError, TriMesh,
                                                               box_mesh, wigley_mesh)
from digitalmodel.naval_architecture.vessel_stability_screening import (
    Citation, WeightItem, build_loading_condition)

AXES = ("forward", "port", "up")
RHO = 1.025
L, B, D, T, KG = 120.0, 15.0, 12.0, 6.0, 4.2
W = RHO * L * B * T


@pytest.fixture(scope="module")
def hull():
    v, f = box_mesh(L, B, D)
    return TriMesh(v, f, units="m", axes=AXES)


def _mid(hull, length=18.0, mu=1.0):
    return cf.Compartment("mid", cf.hull_trimmed_box(hull, x=(-length / 2, length / 2)), mu)


def _criteria(**kw):
    return DamageCriteria(citation=Citation("46 CFR Part 174", "2024", "subpart C"), **kw)


# -- published example and closed form -------------------------------------------------------


def test_published_box_bilging_example(hull):
    r = cf.damaged_stability(hull, [_mid(hull)], W, lcg_m=L / 2, kg_fluid_m=KG, rho_t_m3=RHO)
    eq = r.equilibrium
    assert r.equilibrium_heel_deg == 0.0
    assert r.sinkage_m == pytest.approx(1.059, abs=5e-4)
    assert eq.draft_mid_m == pytest.approx(7.059, abs=5e-4)
    kb = eq.buoyancy_centre[2]
    bm = eq.i_trans_m4 / eq.volume_m3
    assert kb == pytest.approx(3.529, abs=5e-4)
    assert bm == pytest.approx(2.656, abs=5e-4)
    # KM and GM are printed as sums of the rounded KB and BM (exact 6.18566 / 1.98566)
    assert kb + bm == pytest.approx(6.185, abs=1e-3)
    assert r.gm_m == pytest.approx(1.985, abs=1e-3)
    assert eq.volume_m3 == pytest.approx(L * B * T, rel=1e-10)   # lost buoyancy keeps V


@pytest.mark.parametrize("mu", [1.0, 0.85, 0.6])
@pytest.mark.parametrize("length", [12.0, 30.0])
def test_midship_compartment_closed_form(hull, mu, length):
    r = cf.damaged_stability(hull, [_mid(hull, length, mu)], W, lcg_m=L / 2, kg_fluid_m=KG,
                             rho_t_m3=RHO, heel_deg=[0, 5, 10, 20, 30])
    t2 = T * L / (L - mu * length)
    gm = t2 / 2 + B**2 / (12 * t2) - KG
    eq = r.equilibrium
    assert eq.draft_mid_m == pytest.approx(t2, rel=1e-10)
    assert eq.trim_by_stern_m == pytest.approx(0.0, abs=1e-9)
    assert r.sinkage_m == pytest.approx(t2 - T, rel=1e-9)
    assert r.gm_m == pytest.approx(gm, rel=1e-10)
    assert dict(eq.flooded_m3)["mid"] == pytest.approx(mu * length * B * t2, rel=1e-10)
    bm = B**2 / (12 * t2)
    deck_edge = math.degrees(math.atan((D - t2) / (B / 2)))
    for h, gz in zip(r.heel_deg, r.gz_m):
        if h > deck_edge:                        # wall-sided only below deck-edge immersion
            continue
        phi = math.radians(h)
        assert gz == pytest.approx(math.sin(phi) * (gm + 0.5 * bm * math.tan(phi) ** 2),
                                   abs=1e-9)


def test_downflooding_angle_wall_sided(hull):
    vent = cf.DownfloodingPoint("vent", 0.0, -B / 2, 10.0)
    r = cf.damaged_stability(hull, [_mid(hull)], W, lcg_m=L / 2, kg_fluid_m=KG, rho_t_m3=RHO,
                             downflooding_points=[vent,
                                                  cf.DownfloodingPoint("high", 0.0, 0.0, 11.9)])
    t2 = T * L / (L - 18.0)
    expect = math.degrees(math.atan((10.0 - t2) / (B / 2)))
    assert r.downflooding_angle_deg == pytest.approx(expect, abs=1e-5)
    assert r.downflooding_opening == "vent"
    high = dict((o.name, o) for o in r.openings)["high"]
    assert high.immersion_deg is None                       # stays dry to 60 deg
    assert high.freeboard_at_equilibrium_m == pytest.approx(11.9 - t2, rel=1e-10)


# -- exact prism references ------------------------------------------------------------------

_GX, _GW = np.polynomial.legendre.leggauss(3)


def _rect_moments(x0, x1, y0, y1, zfun):
    xs = 0.5 * (x1 - x0) * _GX + 0.5 * (x0 + x1)
    ys = 0.5 * (y1 - y0) * _GX + 0.5 * (y0 + y1)
    w = np.outer(_GW, _GW) * 0.25 * (x1 - x0) * (y1 - y0)
    X, Y = np.meshgrid(xs, ys, indexing="ij")
    z = zfun(X, Y)
    return np.array([(w * z).sum(), (w * X * z).sum(), (w * Y * z).sum(),
                     (w * z * z / 2).sum()])


def _prism_equilibrium(lost_rect, kg, lcg_x, guess):
    """(offset, heel, trim) of the intact plan region = hull rectangle minus ``lost_rect``."""
    def residual(u):
        d, phi, th = u
        n = np.array([-math.sin(th), math.sin(phi) * math.cos(th),
                      math.cos(phi) * math.cos(th)])

        def zf(x, y):
            return (d - n[0] * x - n[1] * y) / n[2]

        m = _rect_moments(-L / 2, L / 2, -B / 2, B / 2, zf) - _rect_moments(*lost_rect, zf)
        b = m[1:] / m[0]
        g = np.array([lcg_x, 0.0, kg])
        ex = np.array([1.0, 0.0, 0.0])
        exh = ex - (ex @ n) * n
        exh /= np.linalg.norm(exh)
        et = np.array([0.0, -math.cos(phi), math.sin(phi)])
        return [m[0] - L * B * T, (b - g) @ exh, (b - g) @ et]

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)     # "xtol too small" on some BLAS
        sol = fsolve(residual, guess, xtol=1e-14)
    # judge the reference by its residuals, not the solver status (BLAS-dependent at this xtol)
    res = residual(sol)
    assert abs(res[0]) <= 1e-8 * L * B * T and max(abs(res[1]), abs(res[2])) <= 1e-11 * L, res
    return sol


def test_end_compartment_trim_matches_exact_prism(hull):
    comp = cf.Compartment("aft", cf.hull_trimmed_box(hull, x=(-L / 2, -L / 2 + 10.0)))
    r = cf.damaged_stability(hull, [comp], W, lcg_m=L / 2, kg_fluid_m=KG, rho_t_m3=RHO,
                             heel_deg=[0, 5, 10])
    d, phi, th = _prism_equilibrium((-L / 2, -L / 2 + 10.0, -B / 2, B / 2), KG, 0.0,
                                    [6.5, 0.0, 0.0])
    eq = r.equilibrium
    assert abs(phi) < 1e-12 and r.equilibrium_heel_deg == 0.0
    assert eq.plane_offset_m == pytest.approx(d, abs=1e-8)
    assert math.radians(eq.trim_angle_deg) == pytest.approx(th, abs=1e-10)
    assert eq.trim_by_stern_m > 0.0                       # aft damage trims by the stern
    assert eq.draft_aft_m > eq.draft_mid_m > eq.draft_fwd_m


def test_wing_compartment_heel_matches_exact_prism(hull):
    x0, x1 = 10.0, 28.0
    comp = cf.Compartment("wing", cf.hull_trimmed_box(hull, x=(x0, x1), y=(-B, 0.0)))
    r = cf.damaged_stability(hull, [comp], W, lcg_m=L / 2, kg_fluid_m=KG, rho_t_m3=RHO)
    d, phi, th = _prism_equilibrium((x0, x1, -B / 2, 0.0), KG, 0.0, [6.5, 0.1, -0.01])
    assert r.side == 1                                     # starboard wing: lists to starboard
    assert phi > 0.0
    assert r.equilibrium_heel_deg == pytest.approx(math.degrees(phi), abs=1e-5)
    eq = r.equilibrium
    assert eq.plane_offset_m == pytest.approx(d, abs=1e-6)
    assert math.radians(eq.trim_angle_deg) == pytest.approx(th, abs=1e-8)
    # curve: negative at upright, zero at the inserted equilibrium, positive after
    assert r.gz_m[0] < 0.0
    k = r.heel_deg.index(r.equilibrium_heel_deg)
    assert abs(r.gz_m[k]) < 1e-8 and r.gz_m[k + 1] > 0.0


def test_port_wing_mirrors_starboard(hull):
    stbd = cf.Compartment("s", cf.hull_trimmed_box(hull, x=(10.0, 28.0), y=(-B, 0.0)))
    port = cf.Compartment("p", cf.hull_trimmed_box(hull, x=(10.0, 28.0), y=(0.0, B)))
    kw = dict(lcg_m=L / 2, kg_fluid_m=KG, rho_t_m3=RHO, heel_deg=[0, 5, 10, 15])
    rs = cf.damaged_stability(hull, [stbd], W, **kw)
    rp = cf.damaged_stability(hull, [port], W, **kw)
    assert (rs.side, rp.side) == (1, -1)
    assert rp.equilibrium_heel_deg == pytest.approx(rs.equilibrium_heel_deg, abs=1e-7)
    assert rp.gz_m == pytest.approx(rs.gz_m, abs=1e-9)


# -- feeding the survival criteria -----------------------------------------------------------


def test_lost_buoyancy_case_feeds_survival_criteria(hull):
    comp = cf.Compartment("wing", cf.hull_trimmed_box(hull, x=(10.0, 28.0), y=(-B, 0.0)))
    vent = cf.DownfloodingPoint("vent", 20.0, -B / 2, 9.0)
    r = cf.damaged_stability(hull, [comp], W, lcg_m=L / 2, kg_fluid_m=KG, rho_t_m3=RHO,
                             downflooding_points=[vent])
    crit = _criteria(max_equilibrium_heel_deg=15.0, min_gm_m=0.05,
                     min_downflooding_margin_deg=7.0, min_range_beyond_equilibrium_deg=7.0,
                     min_residual_area_m_rad=0.015)
    case, analysis = cf.evaluate_lost_buoyancy_case("wing", r, crit)
    assert case.method == "lost_buoyancy"
    assert case.heel_deg == pytest.approx(r.equilibrium_heel_deg)
    assert case.limit_angle_deg == pytest.approx(r.downflooding_angle_deg)
    assert case.downflooding_margin_deg == pytest.approx(
        r.downflooding_angle_deg - r.equilibrium_heel_deg)
    # the range runs from equilibrium to the downflooding angle (GZ still positive there)
    assert analysis.range_end_deg == pytest.approx(r.downflooding_angle_deg, abs=1e-3)
    assert analysis.residual_area_m_rad == pytest.approx(
        r.gz_curve.area_m_rad(r.equilibrium_heel_deg, r.downflooding_angle_deg), rel=2e-3)
    assert case.passed
    strict = _criteria(max_equilibrium_heel_deg=r.equilibrium_heel_deg * 0.9)
    assert not cf.evaluate_lost_buoyancy_case("wing", r, strict)[0].passed


def test_opening_immersed_upright_leaves_no_range(hull):
    low = cf.DownfloodingPoint("low", 0.0, -B / 2, 6.5)        # below the damaged waterline
    r = cf.damaged_stability(hull, [_mid(hull)], W, lcg_m=L / 2, kg_fluid_m=KG, rho_t_m3=RHO,
                             heel_deg=[0, 5, 10], downflooding_points=[low])
    assert r.downflooding_angle_deg == 0.0
    case, analysis = cf.evaluate_lost_buoyancy_case(
        "mid", r, _criteria(min_downflooding_margin_deg=1.0, min_range_beyond_equilibrium_deg=1.0))
    assert analysis.range_beyond_equilibrium_deg == 0.0
    assert not case.passed


def test_capsize_reports_no_equilibrium_and_fails(hull):
    comp = cf.Compartment("wing", cf.hull_trimmed_box(hull, x=(-40.0, 40.0), y=(-B, 0.0)))
    r = cf.damaged_stability(hull, [comp], W, lcg_m=L / 2, kg_fluid_m=9.0, rho_t_m3=RHO,
                             heel_deg=[0, 10, 20, 30, 40])
    assert r.equilibrium is None and r.equilibrium_heel_deg is None and r.sinkage_m is None
    case, _ = cf.evaluate_lost_buoyancy_case("big wing", r, _criteria(max_equilibrium_heel_deg=15))
    assert not case.passed


# -- added weight versus lost buoyancy -------------------------------------------------------


@pytest.mark.parametrize("mu", [1.0, 0.85])
def test_added_weight_gives_same_waterline_and_righting_moment(hull, mu):
    comp = _mid(hull, 18.0, mu)
    c = cf.added_weight_equilibrium_from_geometry(hull, [comp], W, lcg_m=L / 2, kg_fluid_m=KG,
                                                  rho_t_m3=RHO)
    lb, aw = c.lost_buoyancy, c.added_weight
    t2 = T * L / (L - mu * 18.0)
    assert aw.plane_offset_m == pytest.approx(lb.plane_offset_m, abs=1e-9)
    assert aw.plane_offset_m == pytest.approx(t2, rel=1e-10)
    assert np.allclose(aw.plane_normal, lb.plane_normal, atol=1e-12)
    # method difference: GM differs, W GM does not
    w2 = W + RHO * mu * 18.0 * B * t2
    gm_aw = t2 / 2 + B**2 / (12 * t2) - (W * KG + (w2 - W) * t2 / 2) / w2 \
        - RHO * mu * 18.0 * B**3 / 12 / w2
    assert c.displacement_aw_t == pytest.approx(w2, rel=1e-10)
    assert c.gm_added_weight_m == pytest.approx(gm_aw, rel=1e-9)
    assert c.gm_added_weight_m < c.gm_lost_buoyancy_m
    assert c.righting_moment_aw_t_m == pytest.approx(c.righting_moment_lb_t_m, rel=1e-9)


def test_geometry_floodwater_feeds_existing_added_weight_screen(hull):
    """Floodwater from geometry at the final waterline + the mesh hydrostatic table reproduce
    the lost-buoyancy draft through the existing added-weight screener."""
    comp = _mid(hull)
    c = cf.added_weight_equilibrium_from_geometry(hull, [comp], W, lcg_m=L / 2, kg_fluid_m=KG,
                                                  rho_t_m3=RHO)
    table = hh.hydrostatic_table(hull, [5.0, 6.0, 7.0, 7.5, 8.0], rho_t_m3=RHO)
    cond = build_loading_condition("intact", [WeightItem("ship", W, KG, L / 2)])
    eq = added_weight_equilibrium(cond, table, list(c.floodwater), RHO, lbp_m=L)
    assert eq.draft_m == pytest.approx(c.lost_buoyancy.draft_mid_m, abs=1e-9)
    # KM interpolated linearly between table rows: GM agrees to the table's resolution
    assert eq.gm_fluid_m == pytest.approx(c.gm_added_weight_m, abs=2e-3)


# -- geometry helpers and refusals -----------------------------------------------------------


def test_hull_trimmed_box_on_wigley():
    v, f = wigley_mesh(50.0, 5.0, 3.125, depth=5.0, nx=40, nz=16)
    hull = TriMesh(v, f, units="m", axes=AXES)
    whole = cf.ClosedBody.from_trimesh(hull)
    fwd = cf.hull_trimmed_box(hull, x=(0.0, 100.0))
    aft = cf.hull_trimmed_box(hull, x=(-100.0, 0.0))
    assert fwd.volume_m3 + aft.volume_m3 == pytest.approx(whole.volume_m3, rel=1e-12)
    assert fwd.volume_m3 == pytest.approx(whole.volume_m3 / 2, rel=1e-3)   # facet asymmetry
    db = cf.hull_trimmed_box(hull, z=(0.0, 1.0))
    sec = hh.section_at(hull, [0.0, 0.0, 1.0], 1.0)
    assert db.volume_m3 == pytest.approx(sec.volume_m3, rel=1e-10)
    assert np.allclose(db.centroid, sec.buoyancy_centre, atol=1e-10)
    box = dict(x=(-5.0, 5.0), z=(0.5, 2.0))
    stbd = cf.hull_trimmed_box(hull, y=(-10.0, 0.0), **box)
    port = cf.hull_trimmed_box(hull, y=(0.0, 10.0), **box)
    both = cf.hull_trimmed_box(hull, **box)
    assert stbd.volume_m3 + port.volume_m3 == pytest.approx(both.volume_m3, rel=1e-12)
    assert stbd.centroid[1] < 0.0 < port.centroid[1]


def test_closed_body_from_mesh_off_baseline():
    v, f = box_mesh(4.0, 2.0, 1.0)
    body = cf.closed_body(v + [10.0, 1.0, 3.0], f, units="m", axes=AXES)
    assert body.volume_m3 == pytest.approx(8.0, rel=1e-12)
    assert np.allclose(body.centroid, [10.0, 1.0, 3.5])
    with pytest.raises(MeshContractError):
        cf.closed_body(v, f[:, ::-1][:-2], units="m", axes=AXES)       # open mesh
    with pytest.raises(MeshContractError):
        cf.closed_body(v, f, units=None, axes=AXES)


def test_refusals(hull):
    with pytest.raises(MeshContractError, match="permeability"):
        cf.Compartment("x", cf.box_body((0, 1), (0, 1), (0, 1)), 0.0)
    with pytest.raises(MeshContractError, match="outside the hull"):
        cf.float_damaged(hull, [cf.Compartment("x", cf.box_body((0, 1), (0, 1), (0, 20)))],
                         W, 0.0, lcg_m=L / 2)
    with pytest.raises(MeshContractError, match="sinks"):
        cf.float_damaged(hull, [_mid(hull, 100.0)], W, 0.0, lcg_m=L / 2, rho_t_m3=RHO)
    with pytest.raises(MeshContractError, match="misses the hull"):
        cf.hull_trimmed_box(hull, x=(100.0, 110.0))
    with pytest.raises(MeshContractError, match="heel_deg"):
        cf.damaged_stability(hull, [_mid(hull)], W, lcg_m=L / 2, kg_fluid_m=KG,
                             heel_deg=[5, 10, 20])
    with pytest.raises(MeshContractError, match="at least one compartment"):
        cf.damaged_stability(hull, [], W, lcg_m=L / 2, kg_fluid_m=KG)
    with pytest.raises(MeshContractError, match="duplicate"):
        cf.float_damaged(hull, [_mid(hull), _mid(hull)], W, 0.0, lcg_m=L / 2)


def test_no_compartments_reduces_to_intact_float(hull):
    a = cf.float_damaged(hull, (), W, 12.0, lcg_m=L / 2, vcg_m=KG, rho_t_m3=RHO)
    b = hh.float_at(hull, W, 12.0, lcg_m=L / 2, vcg_m=KG, rho_t_m3=RHO)
    assert a.kn_m == pytest.approx(b.kn_m, abs=1e-10)
    assert a.plane_offset_m == pytest.approx(b.plane_offset_m, abs=1e-10)


@pytest.fixture
def barge():
    return cf.box_body((-50, 50), (-10, 10), (0, 10))


def _damage(barge, mass=8200, kg=6, openings=(), **kw):
    return cf.damaged_stability(barge, [_mid(barge, 20)], mass, lcg_m=50, kg_fluid_m=kg,
                                heel_deg=[0, 10, 20, 30, 40], downflooding_points=openings, **kw)


ASSUMED_RANGE = DamageCriteria(
    citation=Citation("Assumed", "synthetic regression", "positive stability range"),
    min_range_beyond_equilibrium_deg=25,
)


def test_immersion_between_dry_endpoints(barge):
    vent = cf.DownfloodingPoint("vent", 50, -2, 3.72)
    result = _damage(barge, 4920, openings=[vent])
    # First root of sqrt(120 tan(phi)) - 8 tan(phi) = 3.72.
    assert result.downflooding_angle_deg == pytest.approx(21.23849, abs=1e-5)
    case, _ = cf.evaluate_lost_buoyancy_case("vent", result, ASSUMED_RANGE)
    assert "assumed" in case.criteria[0].citation.lower()
    assert not case.passed


def test_free_communication_of_wings(barge):
    wings = [cf.Compartment(name, cf.box_body((-10, 10), y, (0, 10)))
             for name, y in [("port", (5, 10)), ("starboard", (-10, -5))]]
    result = cf.added_weight_equilibrium_from_geometry(barge, wings, 9225, lcg_m=50, kg_fluid_m=6)
    # Parallel axes add 2 * 100 * 7.5^2 = 11250 m4.
    assert result.gm_added_weight_m == pytest.approx(3.475 - 11250 / 10000)
    assert result.righting_moment_aw_t_m == pytest.approx(24087.5)
    assert result.righting_moment_aw_t_m == pytest.approx(result.righting_moment_lb_t_m)


@pytest.mark.parametrize("shift", [0, 10])
def test_overlapping_tanks(barge, shift):
    tanks = [cf.Compartment(name, cf.box_body((-20+x, 20+x), (-10, 10), (0, 2)))
             for name, x in [("A", 0), ("B", shift)]]
    with pytest.raises(MeshContractError, match="overlap"):
        cf.float_damaged(barge, tanks, 8200, 0, lcg_m=50, vcg_m=9)


def test_trim_flag_cannot_be_null(barge):
    with pytest.raises(MeshContractError, match="free_trim"):
        _damage(barge, free_trim=None)


def test_loll_inside_first_interval(barge):
    result = _damage(barge, kg=9.2)
    # GM = -1/30 m, BM = 20/3 m, tan²(phi) = -2 GM/BM.
    assert result.equilibrium_heel_deg == pytest.approx(math.degrees(math.atan(.1)), abs=1e-5)


def test_scaled_plane_and_invalid_coefficients(barge):
    wp = cf.body_below(barge, [0, 0, 2], 10).waterplane
    assert wp.area_m2 == pytest.approx(2000)
    assert wp.i_trans_m4 == pytest.approx(100 * 20**3 / 12)
    for normal, offset in [([0, 0, 1], np.nan), ([0, np.inf, 1], 5), ([0, 0, 0], 5)]:
        with pytest.raises(MeshContractError):
            cf.body_below(barge, normal, offset)


def test_nonfinite_margin_limit(barge):
    result = _damage(barge, openings=[cf.DownfloodingPoint("vent", 50, -5, 9)])
    assert result.downflooding_angle_deg == pytest.approx(38.65981, abs=1e-5)
    assert "assumed" in ASSUMED_RANGE.citation.label().lower()
    with pytest.raises(MeshContractError, match="limit_angle_deg"):
        cf.evaluate_lost_buoyancy_case("vent", result, ASSUMED_RANGE, limit_angle_deg=np.nan)
